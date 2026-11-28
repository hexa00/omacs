;;; sched-probe.el --- Observe a private live scheduler test frame -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Antoine Tremblay
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; Loaded only by sched.py.  Observe the actual displayed rows, view,
;; minibuffer and command loop; do not call scheduler user actions here.

;;; Code:
(require 'cl-lib)
(require 'json)
(require 'server)
(require 'tabulated-list)

(defvar omacs-live-sched--commands 0)
(defvar omacs-live-sched--setup-reads nil)

(defun omacs-live-sched--keys (text literal)
  (setq unread-command-events
        (append unread-command-events
                (mapcar (lambda (event) (cons t event))
                        (listify-key-sequence (if literal text (kbd text))))))
  t)

(defun omacs-live-sched--command ()
  (cl-incf omacs-live-sched--commands))

(defun omacs-live-sched--file-read (file &rest _)
  (when (equal (expand-file-name file) "/etc/hostname")
    (push (list (float-time) (buffer-name)) omacs-live-sched--setup-reads)))

(defun omacs-live-sched--object (&rest entries)
  (let ((object (make-hash-table :test #'equal)))
    (while entries (puthash (pop entries) (pop entries) object))
    object))

(defun omacs-live-sched--rows ()
  (when-let* ((list (get-buffer "*omacs-sched*")))
    (with-current-buffer list
      (save-excursion
        (goto-char (point-min))
        (let (rows)
          (while (not (eobp))
            (when-let* ((id (tabulated-list-get-id)))
              (push (vector id (tabulated-list-get-entry)) rows))
            (forward-line 1))
          (omacs-live-sched--object
           "rows" (vconcat (nreverse rows))
           "header" (and (boundp 'omacs-sched--header) omacs-sched--header)))))))

(defun omacs-live-sched--at-row (file)
  (unless (derived-mode-p 'omacs-sched-mode) (error "Not in the schedule list"))
  (goto-char (point-min))
  (while (and (not (eobp)) (not (equal file (tabulated-list-get-id))))
    (forward-line 1))
  (unless (equal file (tabulated-list-get-id)) (error "No displayed row for %s" file))
  t)

(defun omacs-live-sched--at (regexp &optional end)
  (goto-char (point-min))
  (unless (re-search-forward regexp nil t) (error "Not found: %s" regexp))
  (unless end (goto-char (match-beginning 0)))
  t)

(defun omacs-live-sched--paste (text)
  ;; Let the editor handle insertion through its ordinary yank binding.
  (let (interprogram-cut-function) (kill-new text))
  (omacs-live-sched--keys "C-y" nil))

(defun omacs-live-sched--headings ()
  (save-excursion
    (goto-char (point-min))
    (let (headings)
      (while (re-search-forward "^\\*+ .+$" nil t)
        (push (match-string-no-properties 0) headings))
      (vconcat (nreverse headings)))))

(defun omacs-live-sched--messages ()
  (when-let* ((buffer (get-buffer "*Messages*")))
    (with-current-buffer buffer
      (save-excursion
        (goto-char (point-max))
        (forward-line -25)
        (buffer-substring-no-properties (point) (point-max))))))

(defun omacs-live-sched--cards (session)
  (when-let* ((session)
              ((fboundp 'omacs-session-transcript-buffer))
              (buffer (omacs-session-transcript-buffer session))
              ((buffer-live-p buffer)))
    (with-current-buffer buffer
      (let ((position (point-min)) ids)
        (while (< position (point-max))
          (when-let* ((element (omacs-transcript-element-at position))
                      ((eq (omacs-element-kind element) 'tool)))
            (cl-pushnew (omacs-element-id element) ids :test #'equal))
          (setq position (next-single-property-change position 'omacs-element nil (point-max))))
        (vconcat ids)))))

(defun omacs-live-sched--snapshot ()
  (let ((minibuffer (active-minibuffer-window))
        (transient (and (boundp 'transient--prefix) transient--prefix))
        (transient-buffer (get-buffer " *transient*"))
        (session (bound-and-true-p omacs-buffer-session)))
    (omacs-live-sched--object
     "pid" (emacs-pid) "server" server-name "dir" default-directory
     "doom" (and (fboundp 'doom-version) (doom-version)) "graphical" (and (display-graphic-p) t)
     "buffer" (buffer-name) "mode" (symbol-name major-mode) "file" buffer-file-name
     "edit" (and (bound-and-true-p omacs-sched-edit-mode) t)
     "view" (and (bound-and-true-p omacs-sched-view-mode) t)
     "readonly" (and buffer-read-only t) "modified" (and (buffer-modified-p) t)
     "text" (buffer-substring-no-properties (point-min) (point-max))
     "headings" (omacs-live-sched--headings) "list" (omacs-live-sched--rows)
     "commands" omacs-live-sched--commands "echo" (current-message)
     "messages" (omacs-live-sched--messages)
     "mini" (when minibuffer
                (with-current-buffer (window-buffer minibuffer)
                  (omacs-live-sched--object
                   "prompt" (minibuffer-prompt) "text" (minibuffer-contents-no-properties)
                   "candidates" (and (boundp 'vertico--candidates) (vconcat vertico--candidates))
                   "candidateFiles" (when (boundp 'vertico--candidates)
                                      (vconcat
                                       (delq nil (mapcar (lambda (candidate)
                                                           (plist-get
                                                            (plist-get (get-text-property 0 'omacs-session-target candidate)
                                                                       :row)
                                                            :file))
                                                         vertico--candidates)))))))
     "transient" (and transient t)
     "popup" (when transient-buffer
               (with-current-buffer transient-buffer
                 (buffer-substring-no-properties (point-min) (point-max))))
     "calendar" (and (get-buffer-window "*Calendar*") t)
     "calendarChoice" (and (get-buffer-window "*Calendar*") (bound-and-true-p org-ans2))
     "setupReads" (vconcat omacs-live-sched--setup-reads)
     "hostnameBuffer" (and (get-file-buffer "/etc/hostname") t)
     "guardedOrg" (and (derived-mode-p 'org-mode)
                       (bound-and-true-p omacs-sched-untrusted)
                       (bound-and-true-p untrusted-content)
                       (eq org-confirm-babel-evaluate t))
     "orgKeywords" (and (derived-mode-p 'org-mode) (vconcat org-todo-keywords-1))
     "orgLinks" (and (derived-mode-p 'org-mode)
                     (prin1-to-string (list org-link-abbrev-alist org-link-abbrev-alist-local)))
     "windows" (vconcat (mapcar (lambda (window) (buffer-name (window-buffer window)))
                                (window-list nil 'nomini)))
     "sessionFile" (and session (omacs-session-file session))
     "cards" (omacs-live-sched--cards session))))

(add-hook 'pre-command-hook #'omacs-live-sched--command)
(advice-add 'insert-file-contents :before #'omacs-live-sched--file-read)
(advice-add 'insert-file-contents-literally :before #'omacs-live-sched--file-read)
(let ((name (or (getenv "OMACS_SCHED_PROBE_SOCKET") (error "No private test server name"))))
  (unless (and (file-name-absolute-p name)
               (string-prefix-p "omacs-accept-" (file-name-nondirectory name)))
    (error "Unsafe test server name: %s" name))
  (message "Starting acceptance probe server at %s" name)
  (setq server-name name)
  (unless (process-live-p server-process) (server-start)))

;;; sched-probe.el ends here
