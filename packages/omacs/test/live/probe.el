;;; probe.el --- Observe the live acceptance frames  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Antoine Tremblay
;; SPDX-License-Identifier: GPL-3.0-or-later

;; This file is free software: you can redistribute it and/or modify it
;; under the terms of the GNU General Public License as published by the
;; Free Software Foundation, either version 3 of the License, or (at your
;; option) any later version.
;;
;; This file is distributed in the hope that it will be useful, but
;; WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU
;; General Public License for more details.
;; You should have received a copy of the GNU General Public License
;; along with this file.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Loaded only by test/live/run.py.  It records the actual RPC traffic and
;; selected frame's state and exposes commands to position point and stage keys.
;; The driver exercises user actions through the normal command loop.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'server)
(require 'omacs)

(defconst omacs-live--work (file-name-as-directory (getenv "OMACS_LIVE_WORK")))
(defconst omacs-live--evidence (file-name-as-directory (getenv "OMACS_LIVE_EVIDENCE")))
(defvar omacs-live--last-command nil)
(defvar omacs-live--command-count 0)
(defconst omacs-live--depth-config (getenv "OMACS_LIVE_DEPTH_CONFIG"))

(setq omacs-default-model "openai-codex/gpt-6.1-sol"
      omacs-default-thinking "low"
      omacs-omp-extra-args '("--max-cost" "0.50")
      omacs-history-file (expand-file-name "prompt-history" omacs-live--evidence)
      ;; Never the user's own record: Emacs would re-open a scratch session.
      omacs-last-session-file (expand-file-name "last-session" omacs-live--evidence)
      omacs-approval-mode 'yolo
      make-backup-files nil
      auto-save-default nil
      create-lockfiles nil
      confirm-kill-emacs nil
      inhibit-startup-screen t
      default-directory omacs-live--work)

(when omacs-live--depth-config
  (setq omacs-save-before-send nil
        ;; Keep Ediff and its control panel in the one capture frame.
        ediff-window-setup-function #'ediff-setup-windows-plain
        omacs-omp-extra-args
        (append omacs-omp-extra-args
                (list "--config" omacs-live--depth-config
                      "--session-dir" (expand-file-name "sessions" omacs-live--evidence)
                      "--no-extensions" "--no-skills" "--no-rules" "--no-context-files" "-e"
                      (expand-file-name "depth-ask.ts"
                                        (file-name-directory load-file-name)))))
  (load (expand-file-name "depth-probe.el" (file-name-directory load-file-name)) nil t))

(when (getenv "OMACS_LIVE_LOCAL_PREDICTION")
  ;; Startup still selects a model, but this isolated process makes no model
  ;; call and must neither consult nor receive the user's credentials.
  (setq omacs-omp-extra-args
        (append omacs-omp-extra-args '("--offline" "--api-key" "test-only-not-a-key"))))

(when (equal (getenv "OMACS_LIVE_PROFILE") "bare")
  (keymap-global-set "C-c j" 'omacs-command-map))

(defun omacs-live--object (&rest pairs)
  (let ((result (make-hash-table :test #'equal)))
    (while pairs (puthash (pop pairs) (pop pairs) result))
    result))

(defun omacs-live--log (direction frame &optional process)
  (let ((coding-system-for-write 'utf-8-unix))
    (write-region
     (concat (json-serialize
              (omacs-live--object "t" (float-time) "pid" (and process (process-id process))
                                  "dir" direction "frame" frame)
              :null-object nil)
             "\n")
     nil (expand-file-name "rpc.jsonl" omacs-live--evidence) t 'silent)))

(defun omacs-live--receive (connection frame _bytes)
  (unless (or (member (gethash "type" frame) '("host_tool_result" "host_uri_result" "login_event"))
              (equal (gethash "command" frame) "parse")
              (and (equal (gethash "command" frame) "login")
                   (or (not omacs-live--depth-config) (gethash "success" frame))))
    (omacs-live--log "in" frame (omacs-rpc--connection-process connection))))

(defun omacs-live--sent (process text)
  (when (and (processp process) (member "rpc-ui" (process-command process)))
    (let ((frame (json-parse-string text :object-type 'hash-table :null-object nil)))
      (unless (and (not omacs-live--depth-config)
                   (member (gethash "type" frame) '("host_tool_result" "host_uri_result" "login" "logout")))
        (omacs-live--log "out" frame process)))))

(defun omacs-live--launch (_session args _attach)
  (omacs-live--log "meta" (omacs-live--object "launch" (vconcat args))))

(defun omacs-live--activity (session what _data)
  (when (eq what 'activity)
    (let ((buffer (omacs-session-transcript-buffer session)))
      (when (buffer-live-p buffer)
        (with-current-buffer buffer
          (omacs-live--log
           "meta" (omacs-live--object "activity" (symbol-name (omacs-session-activity session))
                                      "header" (omacs-transcript--header))))))))

(defun omacs-live--keys (text literal)
  (setq unread-command-events
        (nconc unread-command-events
               (listify-key-sequence (if literal text (kbd text))))))

(defun omacs-live--command ()
  (unless (memq this-command '(ignore))
    (cl-incf omacs-live--command-count)
    (setq omacs-live--last-command
          (list (format "%S" this-command) (key-description (this-single-command-keys))
                (symbol-name omacs-buffer-kind)))))

(defun omacs-live--session ()
  (or (omacs-session-current omacs-live--work)
      ;; The registry lookup ignores stopped sessions; the visible pair
      ;; intentionally keeps that session so its Restart button can act on it.
      (seq-some (lambda (window)
                  (let ((session (buffer-local-value 'omacs-buffer-session (window-buffer window))))
                    (and session (equal (omacs-session-root session) omacs-live--work) session)))
                (window-list nil 'nomini))))

(defun omacs-live--window (kind)
  (let ((session (omacs-live--session)))
    (or (seq-find (lambda (window)
                    (with-current-buffer (window-buffer window)
                      (if (eq kind 'code) buffer-file-name
                        (and (eq omacs-buffer-kind kind) (eq omacs-buffer-session session)))))
                  (window-list nil 'nomini))
        (error "No visible %s window for the current session" kind))))

(defun omacs-live--select (kind)
  (select-window (omacs-live--window kind)))

(defun omacs-live--card (id)
  (omacs-live--select 'transcript)
  (goto-char (point-min))
  (let ((match (text-property-search-forward 'omacs-element id #'equal)))
    (unless match (error "No visible card %s" id))
    (goto-char (prop-match-beginning match))))

(defun omacs-live--find (text &optional button)
  (omacs-live--select 'transcript)
  (goto-char (point-min))
  (unless (search-forward text nil t) (error "Missing %s" text))
  (when button
    (unless (search-forward button (line-end-position) t)
      (error "Missing %s on row %s" button text)))
  (goto-char (- (point) (length (or button text)))))

(defun omacs-live--form-field (name)
  (omacs-live--select 'form)
  (let* ((view (seq-find
                (lambda (view)
                  (equal name (omacs-form--field-name (omacs-form--control-view-field view))))
                omacs-form--views))
         (widget (and view (omacs-form--control-view-entry view))))
    (unless widget (error "No editable field %s" name))
    (goto-char (widget-field-start widget))))

(defun omacs-live--display-span (kind text)
  "Return display rows and any clipped non-space offsets in TEXT."
  (let* ((window (omacs-live--window kind))
         (width (window-body-width window t))
         rows clipped)
    (with-current-buffer (window-buffer window)
      (save-excursion
        (goto-char (point-min))
        (when (search-forward text nil t)
          (let ((start (- (point) (length text))))
            (dotimes (offset (length text))
              (unless (eq (aref text offset) ?\s)
                (let* ((pos (+ start offset))
                       (visible (pos-visible-in-window-p pos window t))
                       (xy (and (pos-visible-in-window-p pos window)
                                visible)))
                  (if (and xy (<= 0 (car xy)) (< (car xy) width))
                      (cl-pushnew (cadr xy) rows)
                    (push offset clipped)))))
            (omacs-live--object "rows" (vconcat (sort rows #'<))
                                "clipped" (vconcat (nreverse clipped))
                                "bodyWidth" width)))))))

(defun omacs-live--display-span-json (kind text)
  (json-serialize (omacs-live--display-span kind text) :null-object nil))

(defun omacs-live--window-state (window)
  (with-current-buffer (window-buffer window)
    (omacs-live--object
     "buffer" (buffer-name) "kind" (symbol-name omacs-buffer-kind)
     "windowId" (sxhash-eq window) "lines" (window-total-height window)
     "mode" (symbol-name major-mode) "file" buffer-file-name
     "session" (and omacs-buffer-session (omacs-session-id omacs-buffer-session))
     "edges" (vconcat (window-pixel-edges window))
     "point" (window-point window) "modified" (and (buffer-modified-p) t)
     "selected" (eq window (selected-window))
     "header" (substring-no-properties (format-mode-line header-line-format nil window))
     "headerHeight" (window-header-line-height window)
     "bodyEdges" (vconcat (window-body-pixel-edges window))
     "popup" (and (or (window-parameter window 'popup)
                      (window-parameter window 'window-side)) t)
     "depth" (when omacs-live--depth-config (omacs-live--depth-window-state))
     "validation" (when (bound-and-true-p omacs-form--error)
                    (substring-no-properties (or (overlay-get omacs-form--error 'after-string) "")))
     "text" (buffer-substring-no-properties (point-min) (point-max)))))

(defun omacs-live--mini ()
  (when-let* ((window (active-minibuffer-window)))
    (with-current-buffer (window-buffer window)
      (let* ((contents (minibuffer-contents-no-properties))
             (meta (completion-metadata contents minibuffer-completion-table
                                        minibuffer-completion-predicate)))
        (omacs-live--object
         "prompt" (minibuffer-prompt) "text" contents
         "category" (symbol-name (completion-metadata-get meta 'category))
         "candidates" (vconcat (all-completions "" minibuffer-completion-table
                                                minibuffer-completion-predicate))
         "vertico" (and (boundp 'vertico--candidates) (vconcat vertico--candidates)))))))

(defun omacs-live--transcript-state (session)
  (when-let* ((buffer (omacs-session-transcript-buffer session))
              ((buffer-live-p buffer)))
    (with-current-buffer buffer
      (let ((cards (make-hash-table :test #'equal)))
        (let ((pos (point-min)))
          (while (< pos (point-max))
            (when-let* ((id (get-text-property pos 'omacs-element))
                        ((not (gethash id cards))))
              (puthash id t cards))
            (setq pos (next-single-property-change pos 'omacs-element nil (point-max)))))
        (vconcat (hash-table-keys cards))))))

(defun omacs-live--session-state ()
  (when-let* ((session (omacs-live--session)))
    (let* ((ledger (omacs-ledger session))
           (process (and (omacs-session-rpc session)
                         (omacs-rpc--connection-process (omacs-session-rpc session)))))
      (omacs-live--object
       "pid" (and process (process-live-p process) (process-id process))
       "activity" (symbol-name (omacs-session-activity session))
       "id" (omacs-session-id session) "file" (omacs-session-file session)
       "name" (omacs-session-name session) "turn" (omacs-session-turn session)
       "model" (omacs-get (omacs-session-model session) "id")
       "cost" (omacs-get (omacs-session-stats session) "cost")
       "draft" (omacs-composer-text session)
       "steering" (vconcat (omacs-session-queue-steering session))
       "followUp" (vconcat (omacs-session-queue-follow-up session))
       "requests" (vconcat (mapcar (lambda (r) (vconcat (omacs-dialog--options r)))
                                  (omacs-dialog-requests session)))
       "calls" (vconcat (mapcar
                         (lambda (call)
                           (omacs-live--object "id" (omacs-tool-call-id call)
                                               "name" (omacs-tool-call-name call)
                                               "status" (symbol-name (omacs-tool-call-status call))
                                               "agent" (omacs-tool-call-agent call)
                                               "turn" (omacs-tool-call-turn call)
                                               "args" (omacs-tool-call-args call)))
                         (omacs-session-tool-calls session)))
       "cards" (omacs-live--transcript-state session)
       "follow" (and (omacs-ledger-follow ledger) t)
       "ledger" (vconcat
                   (mapcar (lambda (entry)
                             (omacs-live--object "path" (omacs-ledger-entry-path entry)
                                                 "state" (symbol-name (omacs-ledger-entry-state entry))
                                                 "seen-absent" (if (omacs-ledger-entry-seen-absent entry)
                                                                   t :false)
                                                 "reviewed" (and (omacs-ledger-entry-reviewed-hash entry) t)
                                                 "conflict" (and (omacs-ledger-entry-conflict entry) t)))
                           (omacs-ledger-entries ledger)))))))

(defun omacs-live--snapshot ()
  (json-serialize
   (omacs-live--object
    "emacs" emacs-version "graphical" (and (display-graphic-p) t)
    "doom" (and (fboundp 'doom-version) (doom-version))
    "evil" (and (bound-and-true-p evil-mode) t)
    "popupCommand" (and (fboundp '+popup/toggle) t)
    "completions" (or (when-let* ((buffer (get-buffer "*Completions*")))
                        (when (get-buffer-window buffer)
                          (with-current-buffer buffer (buffer-substring-no-properties (point-min) (point-max)))))
                      (when (bound-and-true-p corfu--frame)
                        (when (frame-visible-p corfu--frame)
                          (vconcat corfu--candidates))))
    "corfuIndex" (and (bound-and-true-p corfu--frame)
                      (frame-visible-p corfu--frame) corfu--index)
    "lastCommand" (vconcat omacs-live--last-command)
    "commandCount" omacs-live--command-count
    "message" (current-message) "mini" (omacs-live--mini)
    "windows" (vconcat (mapcar #'omacs-live--window-state (window-list nil 'nomini)))
    "session" (omacs-live--session-state))
   :null-object nil))

(defun omacs-live--dump-log ()
  (when-let* ((buffer (get-buffer "*omacs-log*")))
    (with-current-buffer buffer
      (write-region (point-min) (point-max)
                    (expand-file-name "omacs.log" omacs-live--evidence) t 'silent))))

(advice-add 'omacs-rpc--dispatch :before #'omacs-live--receive)
(advice-add 'process-send-string :after #'omacs-live--sent)
(advice-add 'omacs-session--launch :before #'omacs-live--launch)
(add-hook 'omacs-session-change-functions #'omacs-live--activity)
(add-hook 'pre-command-hook #'omacs-live--command)
(add-hook 'kill-emacs-hook #'omacs-live--dump-log)
(setq server-name (or (getenv "OMACS_LIVE_SERVER")
                      (expand-file-name "server" omacs-live--evidence)))
(server-start)

;;; probe.el ends here
