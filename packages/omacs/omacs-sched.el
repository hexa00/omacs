;;; omacs-sched.el --- Manage scheduled omp runs  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Antoine Tremblay
;; SPDX-License-Identifier: GPL-3.0-or-later

;; This file is free software: you can redistribute it and/or modify it
;; under the terms of the GNU General Public License as published by the
;; Free Software Foundation, either version 3 of the License, or (at your
;; option) any later version.
;; This file is distributed in the hope that it will be useful, but
;; WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU
;; General Public License for more details.
;; You should have received a copy of the GNU General Public License
;; along with this file.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; List, manage and inspect scheduled tasks without loading the interactive
;; omp client.  The daemon owns runs; this interface reads their files and
;; sends explicit requests to the daemon's private Emacs server.
;; The task editor completes models and helps compose schedule rules.
;; The read-only Org view follows live output and shows finished runs.

;;; Code:

(require 'cl-lib)
(require 'filenotify)
(require 'json)
(require 'omacs-sched-store)
(require 'org)
(require 'org-element)
(require 'org-id)
(require 'project)
(require 'seq)
(require 'subr-x)
(require 'tabulated-list)
(require 'transient)

(declare-function omacs-show-conversation "omacs" (session &optional layout))
(declare-function omacs-sessions-reopen "omacs-sessions" (root file &rest keys))

(defvar omacs-omp-program)

;;; Shared constants and helpers

(defconst omacs-sched--start-command "systemctl --user start omacs-sched"
  "Command for starting the installed scheduler.")
(defconst omacs-sched--no-daemon
  (concat "Scheduler not running; start with " omacs-sched--start-command)
  "Message shown when no scheduler answers.")

(defun omacs-sched--run-field (run key)
  "Return the value of KEY from RUN's header, or nil."
  (omacs-sched-store-header-get (plist-get run :header) key))

;;; Org guards

(defvar-local omacs-sched-untrusted nil
  "Non-nil if this Org buffer contains an untrusted scheduled answer.")
(put 'omacs-sched-untrusted 'permanent-local t)

(defun omacs-sched--run-file-p ()
  "Return non-nil if this buffer visits a run file of the configured store."
  (and buffer-file-name
       (file-in-directory-p buffer-file-name
                            (expand-file-name "runs/" (omacs-sched-store-directory)))))

(defun omacs-sched-guard-buffer ()
  "Restore Org's execution confirmations and make run files read-only."
  (setq-local org-confirm-babel-evaluate t
              org-link-elisp-confirm-function #'yes-or-no-p
              org-link-shell-confirm-function #'yes-or-no-p
              org-link-elisp-skip-confirm-regexp ""
              org-link-shell-skip-confirm-regexp "")
  (when (or omacs-sched-untrusted (omacs-sched--run-file-p))
    (setq-local untrusted-content t
                local-enable-local-variables nil))
  (when (omacs-sched--run-file-p)
    (setq buffer-read-only t)))

;;;###autoload
(progn
  (defun omacs-sched-org-guard-h ()
    "Set up scheduled Org buffers without loading the scheduler elsewhere."
    (when (or (bound-and-true-p omacs-sched-untrusted)
              (and buffer-file-name
                   (not (file-remote-p buffer-file-name))
                   (file-in-directory-p buffer-file-name omacs-sched-directory)))
      (omacs-sched-org-buffer-setup)))
  (add-hook 'org-mode-hook #'omacs-sched-org-guard-h))

;;;###autoload
(defun omacs-sched-org-buffer-setup ()
  "Apply the guards and enable the scheduler's Org editor or view."
  (let ((in-store (and buffer-file-name
                       (not (file-remote-p buffer-file-name))
                       (file-in-directory-p buffer-file-name (omacs-sched-store-directory)))))
    (when (or omacs-sched-untrusted in-store)
      (omacs-sched-guard-buffer)
      (when (and in-store (not (omacs-sched--run-file-p)))
        (omacs-sched-edit-mode 1))
      (omacs-sched-view--enter-org))))

;;;###autoload
(defun omacs-sched-run-file-mode ()
  "Visit a scheduled run in Org without performing Org start-up actions."
  (if (not (omacs-sched--run-file-p))
      (org-mode)
    (setq-local omacs-sched-untrusted t
                untrusted-content t)
    (let ((org-inhibit-startup t)
          (org-startup-options nil))
      (org-mode))))

;;;###autoload
(add-to-list 'auto-mode-alist
             '("/runs/[^/]+/[0-9]\\{8\\}T[0-9]\\{6\\}Z-[^/]+\\.org\\'" . omacs-sched-run-file-mode))
;;;###autoload
(add-to-list 'inhibit-local-variables-regexps
             "/runs/[^/]+/[0-9]\\{8\\}T[0-9]\\{6\\}Z-[^/]+\\.org\\'")

;;; Task list

(defconst omacs-sched--status-faces
  '((running . success) (queued . warning) (invalid . error) (suspended . warning)
    (disabled . shadow) (ok . success) (denied . warning) (failed . error)
    (timeout . warning) (budget . warning) (aborted . warning)
    (interrupted . warning) (new . shadow))
  "Faces used alongside the task status words.")
(defconst omacs-sched--main-keys
  "c new · e edit · RET view · r run · k abort · d delete · t on/off · ? help"
  "Main task-list keys shown in the header line.")

(defvar-local omacs-sched--rows nil "Table of displayed rows keyed by definition file.")
(defvar-local omacs-sched--running nil "Rows whose elapsed time is changing.")
(defvar-local omacs-sched--header nil "Text of the scheduler header line.")
(defvar-local omacs-sched--width nil "Window width used to lay out the task list.")
(defvar-local omacs-sched--watches nil "Pairs of watched directories and descriptors.")
(defvar-local omacs-sched--refresh-timer nil "Timer for refreshing the task list each minute.")
(defvar-local omacs-sched--notify-timer nil "Timer for coalescing file notifications.")
(defvar-local omacs-sched--elapsed-timer nil "Timer for updating running task cells.")

(defun omacs-sched--duration (seconds)
  "Format SECONDS as minutes and seconds."
  (format "%d:%02d" (/ seconds 60) (% seconds 60)))

(defun omacs-sched--uptime (seconds)
  "Format SECONDS of scheduler uptime in its largest unit."
  (cond ((>= seconds 86400) (format "%d d" (/ seconds 86400)))
        ((>= seconds 3600) (format "%d h" (/ seconds 3600)))
        ((>= seconds 60) (format "%d min" (/ seconds 60)))
        (t (format "%d s" seconds))))

(defun omacs-sched--run-number (run key)
  "Return a nonnegative integer field KEY from RUN, or nil."
  (when-let* ((value (omacs-sched--run-field run key))
              ((string-match-p "\\`[0-9]+\\'" value)))
    (string-to-number value)))

(defun omacs-sched--clip (text width)
  "Clip TEXT to WIDTH columns, keeping the full text in a tooltip."
  (if (<= (string-width text) width)
      text
    (propertize (truncate-string-to-width text width nil nil "…") 'help-echo text)))

(defun omacs-sched--elapsed (since now)
  "Return the elapsed whole seconds from SINCE to NOW, or nil."
  (when since (max 0 (floor (- now since)))))

(defun omacs-sched--status-cell (row now)
  "Return the status text of ROW, measuring elapsed time at NOW."
  (let* ((status (plist-get row :status))
         (elapsed (omacs-sched--elapsed (plist-get row :since) now))
         (host (plist-get row :run-host)))
    (propertize (concat (symbol-name status)
                        (when elapsed (concat " " (omacs-sched--duration elapsed)))
                        (when host (concat " " host)))
                'face (alist-get status omacs-sched--status-faces))))

(defun omacs-sched--number-cell (value formatter &optional missing)
  "Render VALUE with FORMATTER or MISSING while retaining a numeric sort key."
  (propertize (if value (funcall formatter value) (or missing "—"))
              'omacs-sched-number (or value -1)))

(defun omacs-sched--number-less-p (column a b)
  "Compare numeric COLUMN values of entries A and B."
  (< (get-text-property 0 'omacs-sched-number (aref (cadr a) column))
     (get-text-property 0 'omacs-sched-number (aref (cadr b) column))))

(defun omacs-sched--date (time)
  "Format TIME for the task list in local time."
  (format-time-string "%m-%d %H:%M" time))

(defun omacs-sched--tokens (tokens)
  "Format TOKENS compactly for the task list."
  (cond ((>= tokens 1000000) (format "%.1fM" (/ tokens 1000000.0)))
        ((>= tokens 1000) (format "%.1fk" (/ tokens 1000.0)))
        (t (number-to-string tokens))))

(defun omacs-sched--entry (row now)
  "Return a tabulated list entry for ROW at time NOW."
  (let* ((task (plist-get row :task))
         (file (omacs-sched-task-file task))
         (problem (car (omacs-sched-task-problems task)))
         (model (omacs-sched-task-main-model task))
         (run (plist-get row :last))
         (start (omacs-sched-store-parse-iso (omacs-sched--run-field run "STARTED")))
         (next (plist-get row :next)))
    (list file
          (vector
           (omacs-sched--clip (if problem (file-name-nondirectory file)
                               (omacs-sched-task-title task))
                             (cadr (aref tabulated-list-format 0)))
           (omacs-sched--clip (or problem (omacs-sched-task-description task) "")
                             (cadr (aref tabulated-list-format 1)))
           (omacs-sched--status-cell row now)
           (omacs-sched--clip (if model (concat model (when (omacs-sched-task-roles task) "+")) "—")
                             (cadr (aref tabulated-list-format 3)))
           (omacs-sched--number-cell start #'omacs-sched--date)
           (omacs-sched--number-cell (omacs-sched--run-number run "DURATION") #'omacs-sched--duration)
           (omacs-sched--number-cell (omacs-sched--run-number run "TOKENS") #'omacs-sched--tokens)
           (omacs-sched--number-cell (and (numberp next) next) #'omacs-sched--date
                                     (when (eq next 'manual) "manual"))))))

(defun omacs-sched--header-text (heartbeat status conflicts now)
  "Describe HEARTBEAT and its STATUS, including CONFLICTS copies at NOW."
  (let ((budget (plist-get heartbeat :budget-left)))
    (concat
     (pcase status
       ('up (format "Scheduler %s · up %s · %d running · %d queued"
                    (plist-get heartbeat :host)
                    (omacs-sched--uptime (omacs-sched--elapsed (plist-get heartbeat :started) now))
                    (length (plist-get heartbeat :running))
                    (length (plist-get heartbeat :queue))))
       ('stalled (format "Scheduler not responding since %s; start with %s"
                         (format-time-string "%H:%M" (plist-get heartbeat :tick))
                         omacs-sched--start-command))
       ('down omacs-sched--no-daemon))
     (when (and (eq status 'up) budget (<= budget 0)) " · daily budget used up")
     (when (> conflicts 0)
       (format " · %d conflict %s" conflicts (if (= conflicts 1) "copy" "copies")))
     "   " omacs-sched--main-keys)))

(defun omacs-sched--window ()
  "Return a visible task-list window, preferring the selected one."
  (if (eq (window-buffer (selected-window)) (current-buffer))
      (selected-window)
    (get-buffer-window (current-buffer) 'visible)))

(defun omacs-sched--redraw (width now)
  "Render cached task rows to WIDTH columns at time NOW."
  (let ((task-width 16)
        (status-width 13)
        (model-width 32)
        (date-width 11)
        (took-width 5)
        (tokens-width 6)
        entries)
    (dolist (row omacs-sched--running)
      ;; Leave room for the counter until the next regular refresh.
      (setq status-width (max status-width
                              (string-width (omacs-sched--status-cell row (+ now 60))))))
    (let ((description-width
           (max 11 (- width (+ task-width status-width model-width (* 2 date-width)
                               took-width tokens-width 8)))))
      (setq tabulated-list-format
            (vector (list "Task" task-width t)
                    (list "Description" description-width t)
                    (list "Status" status-width t)
                    (list "Model" model-width t)
                    (list "Last run" date-width (apply-partially #'omacs-sched--number-less-p 4))
                    (list "Took" took-width (apply-partially #'omacs-sched--number-less-p 5) :right-align t)
                    (list "Tokens" tokens-width (apply-partially #'omacs-sched--number-less-p 6) :right-align t)
                    (list "Next" date-width (apply-partially #'omacs-sched--number-less-p 7)))))
    (maphash (lambda (_file row) (push (omacs-sched--entry row now) entries)) omacs-sched--rows)
    (setq omacs-sched--width width
          tabulated-list-entries entries)
    (tabulated-list-init-header)
    (tabulated-list-print t)
    (unless (tabulated-list-get-id)
      (goto-char (point-min))
      (forward-line 1))))

(defun omacs-sched--resize (_window)
  "Lay out the cached task list again if the display width changes."
  (when-let* ((window (omacs-sched--window))
              (width (window-body-width window))
              ((not (eql width omacs-sched--width))))
    (omacs-sched--redraw width (omacs-sched-now))))

(defun omacs-sched--tick-elapsed (buffer)
  "Update only the running status cells in visible BUFFER."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when (and omacs-sched--running (omacs-sched--window))
        (let ((now (omacs-sched-now)))
          (save-excursion
            (goto-char (point-min))
            (while (not (eobp))
              (let* ((id (tabulated-list-get-id))
                     (row (and id (gethash id omacs-sched--rows))))
                (when (eq (plist-get row :status) 'running)
                  (let ((cell (omacs-sched--status-cell row now)))
                    (unless (equal cell (aref (tabulated-list-get-entry) 2))
                      (tabulated-list-set-col 2 cell t)))))
              (forward-line 1))))))))

(defun omacs-sched--visible-refresh (buffer)
  "Refresh the task list when BUFFER is visible."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when (omacs-sched--window)
        (omacs-sched--refresh)))))

(defun omacs-sched--notification-refresh (buffer)
  "Forget the notification timer and refresh visible BUFFER."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (setq omacs-sched--notify-timer nil)
      (omacs-sched--visible-refresh buffer))))

(defun omacs-sched--file-event (buffer match event)
  "Schedule a refresh of BUFFER for changes in EVENT matching MATCH."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when (and (not omacs-sched--notify-timer)
                 (or (eq (cadr event) 'stopped)
                     (cl-some match (cddr event))))
        (setq omacs-sched--notify-timer
              (run-at-time 0.1 nil #'omacs-sched--notification-refresh buffer))))))

(defun omacs-sched--watch-store-file-p (path)
  "Return non-nil if PATH could change the definition list or its presets."
  (let ((name (file-name-nondirectory path)))
    (or (equal name "presets")
        (string-search ".sync-conflict-" name)
        (and (string-suffix-p ".org" name)
             (not (string-prefix-p "." name))
             (not (string-prefix-p "#" name))))))

(defun omacs-sched--watch (directory match)
  "Watch DIRECTORY for changes satisfying MATCH, if it is accessible."
  (when (and (file-directory-p directory)
             (not (assoc directory omacs-sched--watches)))
    (condition-case nil
        (push (cons directory
                    (file-notify-add-watch directory '(change attribute-change)
                                           (apply-partially #'omacs-sched--file-event
                                                            (current-buffer) match)))
              omacs-sched--watches)
      (file-notify-error nil))))

(defun omacs-sched--watch-directories ()
  "Keep the watches for the store, its presets and the heartbeat directory."
  (let* ((store (omacs-sched-store-directory))
         (presets (expand-file-name "presets/" store))
         (heartbeat (omacs-sched-store-heartbeat-file))
         (state (file-name-directory heartbeat)))
    (dolist (watch omacs-sched--watches)
      (unless (and (member (car watch) (list store presets state))
                   (file-notify-valid-p (cdr watch)))
        (file-notify-rm-watch (cdr watch))
        (setq omacs-sched--watches (delq watch omacs-sched--watches))))
    (omacs-sched--watch store #'omacs-sched--watch-store-file-p)
    (omacs-sched--watch presets #'omacs-sched--watch-store-file-p)
    (omacs-sched--watch state (lambda (path) (equal path heartbeat)))))

(defun omacs-sched--cleanup ()
  "Release the file watches and timers of the task list."
  (dolist (watch omacs-sched--watches)
    (file-notify-rm-watch (cdr watch)))
  (dolist (timer (list omacs-sched--refresh-timer omacs-sched--notify-timer omacs-sched--elapsed-timer))
    (when timer (cancel-timer timer)))
  (setq omacs-sched--watches nil
        omacs-sched--refresh-timer nil
        omacs-sched--notify-timer nil
        omacs-sched--elapsed-timer nil))

(defun omacs-sched--refresh ()
  "Read the scheduler heartbeat and the task store again."
  (interactive)
  (let* ((heartbeat (omacs-sched-store-read-heartbeat))
         (status (omacs-sched-store-heartbeat-status heartbeat))
         (now (omacs-sched-now))
         (window (omacs-sched--window)))
    (clrhash omacs-sched--rows)
    (setq omacs-sched--running nil)
    (dolist (task (omacs-sched-store-tasks))
      (let ((row (omacs-sched-store-row task heartbeat)))
        (puthash (omacs-sched-task-file task) row omacs-sched--rows)
        (when (eq (plist-get row :status) 'running)
          (push row omacs-sched--running))))
    (setq omacs-sched--header
          (omacs-sched--header-text heartbeat status (length (omacs-sched-store-conflict-copies)) now))
    (omacs-sched--redraw (if window (window-body-width window) (frame-width)) now)
    (omacs-sched--watch-directories)
    (cond
     ((and omacs-sched--running (not omacs-sched--elapsed-timer))
      (setq omacs-sched--elapsed-timer
            (run-at-time 1 1 #'omacs-sched--tick-elapsed (current-buffer))))
     ((and (not omacs-sched--running) omacs-sched--elapsed-timer)
      (cancel-timer omacs-sched--elapsed-timer)
      (setq omacs-sched--elapsed-timer nil)))
    (force-mode-line-update)))

(defun omacs-sched--row-at-point ()
  "Return the task row at point or explain that no row is selected."
  (or (when-let* ((id (tabulated-list-get-id)))
        (gethash id omacs-sched--rows))
      (user-error "No task on this line")))

(defun omacs-sched--task-at-point ()
  "Return the task at point."
  (plist-get (omacs-sched--row-at-point) :task))

(defun omacs-sched--edit-at-point ()
  "Edit the definition on this line."
  (interactive)
  (omacs-sched-edit-task (omacs-sched--task-at-point)))

(defun omacs-sched--view-at-point ()
  "Show the runs of the task on this line."
  (interactive)
  (omacs-sched-view-task (omacs-sched--task-at-point)))

(defun omacs-sched--help ()
  "Show the task-list key bindings."
  (interactive)
  (describe-mode))

(defvar-keymap omacs-sched-mode-map
  :doc "Keymap for the scheduled task list."
  "c" #'omacs-sched-edit-new
  "e" #'omacs-sched--edit-at-point
  "RET" #'omacs-sched--view-at-point
  "r" #'omacs-sched-run-task
  "k" #'omacs-sched-abort-task
  "t" #'omacs-sched-toggle-task
  "d" #'omacs-sched-delete-task
  "o" #'omacs-sched-open-conversation
  "g" #'omacs-sched--refresh
  "s" #'tabulated-list-sort
  "n" #'next-line
  "p" #'previous-line
  "?" #'omacs-sched--help
  "q" #'quit-window)

(define-derived-mode omacs-sched-mode tabulated-list-mode "Om Schedule"
  "List scheduled tasks, their latest runs and their next slots.

\\{omacs-sched-mode-map}"
  (setq tabulated-list-padding 1
        tabulated-list-use-header-line nil
        tabulated-list-sort-key '("Task" . nil)
        omacs-sched--rows (make-hash-table :test #'equal))
  (setq-local truncate-lines t
              header-line-format '(" " omacs-sched--header))
  (add-hook 'kill-buffer-hook #'omacs-sched--cleanup nil t)
  (add-hook 'change-major-mode-hook #'omacs-sched--cleanup nil t)
  (add-hook 'window-size-change-functions #'omacs-sched--resize nil t)
  (setq omacs-sched--refresh-timer
        (run-at-time 60 60 #'omacs-sched--visible-refresh (current-buffer))))

;;;###autoload
(defun omacs-sched ()
  "Show the scheduled task list in the selected window."
  (interactive)
  (let ((buffer (get-buffer-create "*omacs-sched*")))
    (switch-to-buffer buffer)
    (unless (derived-mode-p 'omacs-sched-mode)
      (omacs-sched-mode))
    (omacs-sched--refresh)))

;;; Requests and task actions

(defvar omacs-sched-request-timeout 5
  "Maximum number of seconds to wait for a scheduler reply.")

(defun omacs-sched--emacsclient ()
  "Find the executable emacsclient beside this Emacs."
  (let ((file (expand-file-name "emacsclient" invocation-directory)))
    (when (file-executable-p file) file)))

(defun omacs-sched--request-result (process)
  "Return the success flag and result of a finished emacsclient PROCESS."
  (let ((output (with-current-buffer (process-buffer process)
                  (string-trim (buffer-string)))))
    (cond
     ((= (process-exit-status process) 0)
      (condition-case nil
          (let ((result (let ((read-circle nil)
                              (read-symbol-shorthands nil))
                          (read-from-string output))))
            (if (string-blank-p (substring output (cdr result)))
                (list t (car result))
              (list nil "Scheduler returned an invalid reply")))
        (error (list nil "Scheduler returned an invalid reply"))))
     ((string-prefix-p "*ERROR*: " output)
      (list nil (substring output (length "*ERROR*: "))))
     (t (list nil (if (string-empty-p output) omacs-sched--no-daemon
                    (concat omacs-sched--no-daemon " (" output ")")))))))

(defun omacs-sched-request (form callback)
  "Send FORM to the scheduler, then call CALLBACK with OK and its reply.
If OK is nil, the reply is an error message.  Stop waiting after
`omacs-sched-request-timeout' seconds."
  (let* ((heartbeat (omacs-sched-store-read-heartbeat))
         (socket (plist-get heartbeat :socket))
         (client (omacs-sched--emacsclient)))
    (cond
     ((or (eq (omacs-sched-store-heartbeat-status heartbeat) 'down)
          (not (file-name-absolute-p socket)) (file-remote-p socket))
      (funcall callback nil omacs-sched--no-daemon))
     ((not client) (funcall callback nil "Cannot find this Emacs installation's emacsclient"))
     (t
      (let ((output (generate-new-buffer " *omacs-sched request*"))
            (process-environment (copy-sequence process-environment))
            (default-directory temporary-file-directory)
            timer done process)
        (setenv "ALTERNATE_EDITOR" nil)
        (cl-labels ((finish (ok value)
                      (unless done
                        (setq done t)
                        (when timer (cancel-timer timer))
                        (when (process-live-p process) (delete-process process))
                        (kill-buffer output)
                        (funcall callback ok value))))
          (condition-case err
              (setq process
                    (make-process
                     :name "omacs-sched request" :buffer output :noquery t
                     :connection-type 'pipe :coding 'utf-8-unix
                     :command (list client (concat "--socket-name=" socket) "--eval"
                                    (let ((print-length nil) (print-level nil))
                                      (prin1-to-string form)))
                     :sentinel (lambda (client _event)
                                 (when (and (not done) (memq (process-status client) '(exit signal)))
                                   (apply #'finish (omacs-sched--request-result client))))))
            (file-error (finish nil (error-message-string err))))
          (unless done
            (setq timer
                  (run-at-time omacs-sched-request-timeout nil #'finish nil
                               (format "Scheduler did not answer within %s seconds; start with %s"
                                       omacs-sched-request-timeout omacs-sched--start-command))))
          process))))))

(defun omacs-sched--report (ok reply success)
  "Report REPLY, formatting it with SUCCESS when OK is non-nil."
  (if ok
      (message "%s" (funcall success reply))
    (message "%s" reply)))

(defun omacs-sched-run-task (task)
  "Ask the scheduler to run TASK now."
  (interactive (list (omacs-sched--task-at-point)))
  (let ((id (or (omacs-sched-task-id task) (user-error "Task has no valid ID"))))
    (omacs-sched-request
     `(omacs-sched-daemon-run ,id ,(float-time))
     (lambda (ok reply)
       (omacs-sched--report ok reply
                            (lambda (run) (if (eq run 'queued) "Task queued"
                                            (format "Started run %s" run))))))))

(defun omacs-sched-abort-task (task)
  "Confirm and abort TASK's running job, or take it out of the queue."
  (interactive (list (omacs-sched--task-at-point)))
  (let* ((heartbeat (omacs-sched-store-read-heartbeat))
         (row (omacs-sched-store-row task heartbeat))
         (id (omacs-sched-task-id task)))
    (pcase (plist-get row :status)
      ('running
       (when-let* ((host (plist-get row :run-host)))
         (user-error "Task is running on %s, not this host" host))
       (when (yes-or-no-p (format "Abort the run of %s? " (omacs-sched-task-title task)))
         (omacs-sched-request
          `(omacs-sched-daemon-abort ,id ,(plist-get (plist-get row :run) :id) ,(float-time))
          (lambda (ok reply)
            (omacs-sched--report ok reply (lambda (_) "Abort requested"))))))
      ('queued
       (omacs-sched-request
        `(omacs-sched-daemon-unqueue ,id ,(float-time))
        (lambda (ok reply)
          (omacs-sched--report ok reply (lambda (_) "Task removed from queue")))))
      (_ (if (eq (omacs-sched-store-heartbeat-status heartbeat) 'down)
             (user-error "%s" omacs-sched--no-daemon)
           (user-error "Task is not running or queued"))))))

(defun omacs-sched--refresh-list ()
  "Refresh the open task list after a local change."
  (when-let* ((buffer (get-buffer "*omacs-sched*")))
    (with-current-buffer buffer
      (when (derived-mode-p 'omacs-sched-mode)
        (omacs-sched--refresh)))))

(defun omacs-sched--deleted (count note)
  "Report deleting a task and COUNT local runs, adding NOTE."
  (message "Task deleted; %d local %s removed%s" count (if (= count 1) "run" "runs") note))

(defun omacs-sched-delete-task (task)
  "Confirm deletion of TASK and purge its local runs, not its sessions.
Return non-nil when the definition was deleted."
  (interactive (list (omacs-sched--task-at-point)))
  (let* ((id (omacs-sched-task-id task))
         (file (omacs-sched-task-file task))
         (count (length (omacs-sched-store-runs id))))
    (when (yes-or-no-p (format "Delete %s (%d %s)? " (file-name-nondirectory file) count
                               (if (= count 1) "run" "runs")))
      (let* ((buffer (find-buffer-visiting file))
             (modified (and buffer (buffer-modified-p buffer)))
             (note (if modified "; modified task buffer left open" "")))
        (delete-file file)
        (when (and buffer (not modified))
          (kill-buffer buffer))
        (omacs-sched--refresh-list)
        (cond
         ((or (not id)
              (cl-find id (omacs-sched-store-tasks) :key #'omacs-sched-task-id :test #'equal))
          (message "Task definition deleted%s" note))
         ((eq (omacs-sched-store-heartbeat-status (omacs-sched-store-read-heartbeat)) 'down)
          (omacs-sched--deleted (omacs-sched-store-purge id) note))
         (t
          (omacs-sched-request
           `(omacs-sched-daemon-purge ,id ,(float-time))
           (lambda (ok reply)
             (if ok (omacs-sched--deleted reply note)
               (message "Task definition deleted; could not purge runs: %s%s" reply note)))))))
      t)))

(defun omacs-sched--toggle-enabled ()
  "Toggle the ENABLED property in the current definition and return its value."
  (save-excursion
    (save-restriction
      (widen)
      (goto-char (point-min))
      (let ((case-fold-search t))
        (unless (looking-at ":PROPERTIES:[ \t]*$")
          (user-error "Definition has no initial property drawer"))
        (let ((end (save-excursion (re-search-forward "^:END:[ \t]*$" nil t))))
          (unless (and end (re-search-forward "^:ENABLED:[ \t]*\\(yes\\|no\\)[ \t]*$" end t))
            (user-error "Definition has no ENABLED property set to yes or no"))
          (let ((value (if (equal (match-string 1) "yes") "no" "yes")))
            (replace-match value t t nil 1)
            value))))))

(defun omacs-sched-toggle-task (task)
  "Enable or disable TASK, without overwriting unsaved definition edits."
  (interactive (list (omacs-sched--task-at-point)))
  (let* ((file (omacs-sched-task-file task))
         (buffer (find-buffer-visiting file))
         (value
          (if buffer
              (with-current-buffer buffer
                (when (buffer-modified-p)
                  (user-error "Save the task definition before toggling it"))
                (unless (verify-visited-file-modtime buffer)
                  (user-error "Task definition changed on disk; revert its buffer first"))
                (prog1 (omacs-sched--toggle-enabled) (save-buffer)))
            (with-temp-buffer
              (let ((coding-system-for-read 'utf-8-unix)
                    (coding-system-for-write 'utf-8-unix))
                (insert-file-contents file)
                (prog1 (omacs-sched--toggle-enabled)
                  (write-region (point-min) (point-max) file nil 'silent)))))))
    (omacs-sched--refresh-list)
    (message "Task %s" (if (equal value "yes") "enabled" "disabled"))))

;;; Conversation

(defun omacs-sched-open-conversation (run)
  "Open the conversation of finished local RUN and select its composer."
  (interactive (let ((row (omacs-sched--row-at-point)))
                 (list (or (plist-get row :last) (plist-get row :run)))))
  (unless run (user-error "Task has no finished run"))
  (let ((status (omacs-sched--run-field run "STATUS"))
        (host (omacs-sched--run-field run "HOST"))
        (directory (omacs-sched--run-field run "DIRECTORY"))
        (session (omacs-sched--run-field run "SESSION")))
    (cond
     ((equal status "running") (user-error "Cannot open a run that has not finished"))
     ((not (equal host omacs-sched-host)) (user-error "Run was made on %s, not this host" host))
     ((not session) (user-error "Run did not write a session file"))
     ((or (not (file-name-absolute-p session)) (file-remote-p session)
          (not (file-regular-p session)))
      (user-error "Run's session file is missing: %s" session))
     ((or (not directory) (not (file-name-absolute-p directory))
          (file-remote-p directory) (not (file-directory-p directory)))
      (user-error "Run's working directory is not available: %s" directory))
     (t
      (require 'omacs)
      (require 'omacs-sessions)
      ;; `omacs-sessions-reopen' reports the specific lease or display refusal.
      (when-let* ((conversation (omacs-sessions-reopen directory session)))
        (select-window (cdr (omacs-show-conversation conversation))))))))

;;; Model completion

(cl-defstruct omacs-sched-edit--catalog
  "Hold the results of a pair of model and role queries."
  models roles entries (pending 0))

(defvar omacs-sched-edit--catalog nil
  "Latest model catalog, including in-flight or failed queries.")

(defvar omacs-sched-catalog-wait 10
  "Seconds to wait for omp's model list when choosing a thinking level.")

(defvar omacs-sched-edit--model-history nil
  "Model values entered when creating a task, newest first.")

(defvar omacs-sched-edit--thinking-history nil
  "Answers to the thinking level question, newest first.")

(add-to-list 'completion-category-defaults '(omacs-sched-model (styles flex)))

(defun omacs-sched-edit--parse-models (text)
  "Parse model catalog JSON TEXT into a level index and completion entries.
Return (LEVEL-INDEX . ENTRIES), with each model's levels in catalog order."
  (let* ((data (json-parse-string text :null-object nil :false-object nil))
         (models (gethash "models" data))
         (level-index (make-hash-table :test #'equal))
         entries)
    (unless (vectorp models)
      (error "Expected a model array"))
    (seq-doseq (model models)
      (let ((selector (gethash "selector" model)))
        (when (and (stringp selector) (not (string-empty-p selector)))
          (let* ((name (gethash "name" model))
                 (annotation (and (stringp name) name))
                 (thinking (gethash "thinking" model))
                 (levels (and (vectorp thinking) (seq-filter #'stringp thinking))))
            (puthash selector levels level-index)
            (push (cons selector annotation) entries)
            (dolist (level levels)
              (push (cons (concat selector ":" level) annotation) entries))))))
    (cons level-index (nreverse entries))))

(defun omacs-sched-edit--parse-roles (text)
  "Parse role candidates and their annotations from JSON TEXT.
Return (t . ENTRIES), even when there are no roles."
  (let* ((data (json-parse-string text :null-object nil :false-object nil))
         (roles (gethash "value" data))
         entries)
    (maphash (lambda (role model)
               (when (stringp model)
                 (push (cons (concat "@" role) model) entries)))
             roles)
    (cons t (nreverse entries))))

(defun omacs-sched-edit--query (program args parse callback)
  "Run PROGRAM with ARGS, using PARSE on stdout and passing the result to CALLBACK.
Pass nil on failure or the result of PARSE on success."
  (let ((stdout (generate-new-buffer " *omacs-sched catalog*"))
        (stderr (make-pipe-process :name "omacs-sched catalog stderr"
                                   :filter #'ignore :noquery t))
        (default-directory (expand-file-name "~/")))
    (condition-case nil
        (make-process
         :name "omacs-sched catalog" :buffer stdout :stderr stderr
         :command (cons program args) :connection-type 'pipe
         :coding 'utf-8-unix :noquery t
         :sentinel
         (lambda (process _event)
           (when (memq (process-status process) '(exit signal failed))
             (unwind-protect
                 (funcall callback
                          (and (zerop (process-exit-status process))
                               (with-current-buffer stdout
                                 (condition-case nil
                                     (funcall parse (buffer-string))
                                   (error nil)))))
               (delete-process stderr)
               (kill-buffer stdout)))))
      (file-error
       (delete-process stderr)
       (kill-buffer stdout)
       (funcall callback nil)))))

(defun omacs-sched-edit--fill-catalog (catalog)
  "Publish CATALOG entries once both its queries succeeded."
  (when (and (omacs-sched-edit--catalog-models catalog)
             (omacs-sched-edit--catalog-roles catalog))
    (setf (omacs-sched-edit--catalog-entries catalog)
          (append (cdr (omacs-sched-edit--catalog-models catalog))
                  (cdr (omacs-sched-edit--catalog-roles catalog))))))

(defun omacs-sched-refresh-models ()
  "Read the model catalog and user model roles again in the background."
  (interactive)
  (let ((catalog (make-omacs-sched-edit--catalog :pending 2))
        (program (or omacs-sched-omp-program
                     (progn (require 'omacs) omacs-omp-program))))
    (setq omacs-sched-edit--catalog catalog)
    (omacs-sched-edit--query
     program '("models" "--json") #'omacs-sched-edit--parse-models
     (lambda (result)
       (setf (omacs-sched-edit--catalog-models catalog) result)
       (cl-decf (omacs-sched-edit--catalog-pending catalog))
       (omacs-sched-edit--fill-catalog catalog)))
    (omacs-sched-edit--query
     program '("config" "get" "modelRoles" "--json") #'omacs-sched-edit--parse-roles
     (lambda (result)
       (setf (omacs-sched-edit--catalog-roles catalog) result)
       (cl-decf (omacs-sched-edit--catalog-pending catalog))
       (omacs-sched-edit--fill-catalog catalog)))))

(defun omacs-sched-edit-known-roles ()
  "Return the role names supplied by omp, or nil if not available."
  (when omacs-sched-edit--catalog
    (mapcar (lambda (entry) (substring (car entry) 1))
            (cdr (omacs-sched-edit--catalog-roles omacs-sched-edit--catalog)))))

(defun omacs-sched-edit--annotation (candidate)
  "Return the annotation for CANDIDATE in the current catalog."
  (when-let* ((catalog omacs-sched-edit--catalog)
              (annotation (cdr (assoc candidate (omacs-sched-edit--catalog-entries catalog)))))
    (concat "  " annotation)))

(defun omacs-sched-edit--match-span (input candidate)
  "Return the shortest stretch of CANDIDATE containing INPUT in order."
  (let ((start 0)
        (input-length (length input))
        (candidate-length (length candidate))
        (case-fold-search completion-ignore-case)
        best)
    (unless (zerop input-length)
      (while (and (< start candidate-length) (not (eq best input-length)))
        (when (char-equal (aref input 0) (aref candidate start))
          (let ((index 1)
                (end (1+ start)))
            (while (and (< index input-length) (< end candidate-length)
                        (or (not best) (< (- end start) best)))
              (when (char-equal (aref input index) (aref candidate end))
                (cl-incf index))
              (cl-incf end))
            (when (= index input-length)
              (setq best (- end start)))))
        (cl-incf start)))
    best))

(defun omacs-sched-edit--rank (input matches)
  "Sort MATCHES by their shortest span of INPUT, then by candidate length."
  (let ((scored (mapcar (lambda (candidate)
                         (cons (omacs-sched-edit--match-span input candidate) candidate))
                       matches)))
    (mapcar #'cdr
            (sort scored
                  (lambda (left right)
                    (let ((a (or (car left) most-positive-fixnum))
                          (b (or (car right) most-positive-fixnum)))
                      (if (= a b)
                          (< (length (cdr left)) (length (cdr right)))
                        (< a b))))))))

(defun omacs-sched-edit--model-table (input predicate action)
  "Complete model INPUT with PREDICATE according to ACTION."
  (if (eq action 'metadata)
      (let ((rank (lambda (matches) (omacs-sched-edit--rank input matches))))
        `(metadata (category . omacs-sched-model)
                   (annotation-function . omacs-sched-edit--annotation)
                   (display-sort-function . ,rank)
                   (cycle-sort-function . ,rank)))
    (complete-with-action action
                          (and omacs-sched-edit--catalog
                               (omacs-sched-edit--catalog-entries omacs-sched-edit--catalog))
                          input predicate)))

(defun omacs-sched-edit--catalog-loading-p ()
  "Return non-nil while the current catalog has pending queries."
  (and omacs-sched-edit--catalog
       (> (omacs-sched-edit--catalog-pending omacs-sched-edit--catalog) 0)))

(defun omacs-sched-edit--models-loading-p ()
  "Return non-nil while the catalog is loading and no models have arrived."
  (and (omacs-sched-edit--catalog-loading-p)
       (not (omacs-sched-edit--catalog-models omacs-sched-edit--catalog))))

(defun omacs-sched-edit--await-level-index ()
  "Wait for the models query and return its level index if available."
  (when (omacs-sched-edit--models-loading-p)
    (let ((deadline (+ (float-time) omacs-sched-catalog-wait)))
      (unwind-protect
          (progn
            (message "Waiting for omp's model list…")
            (while (and (omacs-sched-edit--models-loading-p)
                        (< (float-time) deadline))
              (accept-process-output nil 0.05)))
        (message nil))))
  (when-let* ((catalog omacs-sched-edit--catalog)
              (index (car (omacs-sched-edit--catalog-models catalog))))
    (unless (zerop (hash-table-count index))
      index)))

(defun omacs-sched-edit--split-model (value level-index)
  "Return (SELECTOR . LEVEL) for VALUE in LEVEL-INDEX, or nil if unknown."
  (when (and level-index (not (string-prefix-p "@" value)))
    (if (not (eq (gethash value level-index t) t))
        (cons value nil)
      (when-let* ((colon (cl-position ?: value :from-end t))
                  (selector (substring value 0 colon))
                  ((not (eq (gethash selector level-index t) t))))
        (cons selector (substring value (1+ colon)))))))

(defun omacs-sched-edit--read-thinking (levels &optional current new)
  "Read a level from LEVELS, marking CURRENT and returning nil for default.
For a NEW task, prefer the configured default or a previous answer."
  (let* ((candidates (cons "default" levels))
         (default (or (if new
                          (or (car (member omacs-sched-default-thinking levels))
                              (seq-find (lambda (answer) (member answer candidates))
                                        omacs-sched-edit--thinking-history))
                        (car (member current candidates)))
                      "default"))
         (annotation (lambda (level)
                       (cond
                        ((equal level "default") "  omp's own setting")
                        ((equal level current) "  Current"))))
         (answer
          (completing-read
           "Thinking level: "
           (lambda (input predicate action)
             (if (eq action 'metadata)
                 `(metadata (category . omacs-thinking)
                            (annotation-function . ,annotation)
                            (display-sort-function . identity)
                            (cycle-sort-function . identity))
               (complete-with-action action candidates input predicate)))
           nil t nil 'omacs-sched-edit--thinking-history default)))
    (unless (equal answer "default")
      answer)))

(defun omacs-sched-edit--model-value (selector level)
  "Return SELECTOR with the optional LEVEL suffix."
  (if level (concat selector ":" level) selector))

(defun omacs-sched-edit--drawer-end ()
  "Return the position of the first drawer's closing line, or nil."
  (save-excursion
    (goto-char (point-min))
    (let ((case-fold-search t))
      (when (looking-at-p ":PROPERTIES:[ \t]*$")
        (forward-line 1)
        (while (and (not (looking-at-p ":END:[ \t]*$"))
                    (looking-at-p ":[[:alpha:]_][[:alnum:]_+-]*:"))
          (forward-line 1))
        (when (looking-at-p ":END:[ \t]*$")
          (point))))))

(defun omacs-sched-edit--value-regexp (key)
  "Return a regexp matching a property with KEY and capturing its value."
  (concat "^:" key ":[ \t]*\\(.*?\\)[ \t]*$"))

(defconst omacs-sched-edit--model-line-regexp
  (omacs-sched-edit--value-regexp "\\(MODEL\\(?:_[[:alnum:]][[:alnum:]_-]*\\)?\\)")
  "Regexp capturing a model property key and its value.")

(defun omacs-sched-edit--property-bounds (key)
  "Return the value bounds for property KEY in the first drawer."
  (save-excursion
    (let ((end (omacs-sched-edit--drawer-end))
          (case-fold-search t))
      (when end
        (goto-char (point-min))
        (when (re-search-forward (omacs-sched-edit--value-regexp key) end t)
          (cons (match-beginning 1) (match-end 1)))))))

(defun omacs-sched-edit--property (key)
  "Return the value of property KEY in the first drawer, or nil."
  (when-let* ((bounds (omacs-sched-edit--property-bounds key)))
    (buffer-substring-no-properties (car bounds) (cdr bounds))))

(defun omacs-sched-edit--model-capf ()
  "Offer model completion on a model property in the first drawer."
  (save-match-data
    (let ((position (point)))
      (save-restriction
        (widen)
        (when-let* ((end (omacs-sched-edit--drawer-end)))
          (when (< position end)
            (save-excursion
              (beginning-of-line)
              (let ((case-fold-search t))
                (when (and (looking-at omacs-sched-edit--model-line-regexp)
                           (<= (match-beginning 2) position (match-end 2)))
                  (list (match-beginning 2) (match-end 2)
                        #'omacs-sched-edit--model-table :exclusive 'no))))))))))

;;; Task editing

(defun omacs-sched-edit--slug (title)
  "Make a file name stem from TITLE."
  (let ((slug (string-trim (replace-regexp-in-string "[^[:alnum:]]+" "-" (downcase title))
                           "-" "-")))
    (if (string-empty-p slug) "task" slug)))

(defun omacs-sched-edit--new-file (title)
  "Find an unused task file name based on TITLE."
  (let* ((stem (expand-file-name (omacs-sched-edit--slug title) (omacs-sched-store-directory)))
         (file (concat stem ".org"))
         (number 1))
    (while (or (file-exists-p file) (file-symlink-p file) (find-buffer-visiting file))
      (setq file (format "%s-%d.org" stem (cl-incf number))))
    file))

(defun omacs-sched-edit--visit (file)
  "Visit FILE in the scheduled task editor and return its buffer."
  (let ((buffer (find-file-noselect file)))
    (with-current-buffer buffer
      (unless (derived-mode-p 'org-mode)
        (org-mode))
      (omacs-sched-edit-mode 1))
    (pop-to-buffer-same-window buffer)))

(defun omacs-sched-edit--new-model-value (value index)
  "Using INDEX, ask for a level when VALUE is a known bare model with levels."
  (let ((model (omacs-sched-edit--split-model value index)))
    (if-let* ((model)
              ((not (cdr model)))
              (levels (gethash (car model) index)))
        (omacs-sched-edit--model-value (car model)
                                     (omacs-sched-edit--read-thinking levels nil t))
      value)))

(defun omacs-sched-edit-new ()
  "Ask for a title, model and applicable thinking level for a new task."
  (interactive)
  (unless omacs-sched-edit--catalog
    (omacs-sched-refresh-models))
  (let* ((directory (if-let* ((project (project-current))) (project-root project) default-directory))
         (title (string-trim (read-string "Task title: ")))
         (default (or omacs-sched-default-model (car omacs-sched-edit--model-history))))
    (when (string-empty-p title)
      (user-error "Title: enter a task title"))
    (let* ((prompt (if (omacs-sched-edit--catalog-loading-p)
                       "Model (loading the list…): "
                     "Model: "))
           (answer (string-trim (completing-read prompt #'omacs-sched-edit--model-table
                                                nil nil nil 'omacs-sched-edit--model-history default)))
           (needs-index (and (not (string-empty-p answer)) (not (string-prefix-p "@" answer))))
           (index (and needs-index (omacs-sched-edit--await-level-index)))
           (model (omacs-sched-edit--new-model-value answer index))
           (text (omacs-sched-store-template
                  (list :id (org-id-uuid) :title title :model model
                        :directory (abbreviate-file-name (directory-file-name directory))
                        :approval omacs-sched-default-approval :max-time omacs-sched-default-max-time
                        :max-cost omacs-sched-default-max-cost :host omacs-sched-host))))
      (add-to-history 'omacs-sched-edit--model-history answer)
      (make-directory (omacs-sched-store-directory) t)
      (let ((buffer (omacs-sched-edit--visit (omacs-sched-edit--new-file title))))
        (with-current-buffer buffer
          (insert text)
          (goto-char (point-min))
          (search-forward "\n* Prompt\n")))
      (when (and needs-index (not index))
        (message "omp's model list is not available; no thinking level was asked")))))

(defun omacs-sched-edit--target-model ()
  "Return (KEY BEGIN . END) for the model line to edit, or nil.
Prefer the model property at point in the first drawer to the main model."
  (or (save-excursion
        (let ((end (omacs-sched-edit--drawer-end))
              (case-fold-search t))
          (when (and end (< (point) end))
            (beginning-of-line)
            (when (looking-at omacs-sched-edit--model-line-regexp)
              (cons (upcase (match-string-no-properties 1))
                    (cons (match-beginning 2) (match-end 2)))))))
      (when-let* ((bounds (omacs-sched-edit--property-bounds "MODEL")))
        (cons "MODEL" bounds))))

(defun omacs-sched-set-thinking ()
  "Change the thinking level of a model in the first property drawer."
  (interactive)
  (save-restriction
    (widen)
    (pcase-let* ((`(,key ,begin . ,end)
                  (or (omacs-sched-edit--target-model)
                      (user-error "MODEL: no such property in the first drawer")))
                 (old (buffer-substring-no-properties begin end)))
      (when (string-prefix-p "@" old)
        (user-error "%s: thinking level belongs to the role's model" key))
      (let* ((index (or (omacs-sched-edit--await-level-index)
                        (user-error "%s: no model catalog; run M-x omacs-sched-refresh-models" key)))
             (model (or (omacs-sched-edit--split-model old index)
                        (user-error "%s: model is not in the catalog: %s" key old)))
             (selector (car model))
             (levels (or (gethash selector index)
                         (user-error "%s: model has no thinking levels: %s" key selector)))
             (level (omacs-sched-edit--read-thinking levels (cdr model)))
             (value (omacs-sched-edit--model-value selector level)))
        (unless (equal old value)
          (save-excursion
            (goto-char begin)
            (delete-region begin end)
            (insert value)))
        (message "%s: %s" key value)))))

(defun omacs-sched-edit-task (task)
  "Open the definition of TASK in the scheduled task editor."
  (omacs-sched-edit--visit (omacs-sched-task-file task)))

(defun omacs-sched-edit--preset-p ()
  "Return non-nil if the current buffer visits a scheduler preset."
  (and buffer-file-name
       (equal (file-name-directory buffer-file-name)
              (expand-file-name "presets/" (omacs-sched-store-directory)))))

(defun omacs-sched-edit--duplicate-id-p (task)
  "Return non-nil if another definition uses the ID of TASK."
  (let ((id (omacs-sched-task-id task))
        (file (omacs-sched-task-file task)))
    (cl-some (lambda (other)
               (and (not (equal file other))
                    (equal id (downcase (or (cdr (assoc "ID" (omacs-sched-store-read-header other))) "")))))
             (omacs-sched-store-task-files))))

(defun omacs-sched-edit--validate ()
  "Return the parsed task or preset and the first validation problem."
  (save-restriction
    (widen)
    (let ((text (buffer-substring-no-properties (point-min) (point-max))))
      (if (omacs-sched-edit--preset-p)
          (let ((preset (omacs-sched-store-parse-preset text (file-name-base buffer-file-name))))
            (cons preset (car (plist-get preset :problems))))
        (let* ((task (omacs-sched-store-parse text buffer-file-name))
               (problem (or (car (omacs-sched-task-problems task))
                            (when (omacs-sched-edit--duplicate-id-p task)
                              (format "ID: duplicate task ID %s" (omacs-sched-task-id task))))))
          (cons task problem))))))

(defun omacs-sched-edit--next-slots (schedule after)
  "Return text describing the next three slots of SCHEDULE strictly AFTER time."
  (if (eq (omacs-sched-time-schedule-kind schedule) 'manual)
      "Manual · runs on request"
    (let ((zone (omacs-sched-time-schedule-zone schedule))
          slots)
      (dotimes (_ 3)
        (when (setq after (and after (omacs-sched-time-next schedule after)))
          (push (format-time-string "%a %Y-%m-%d %H:%M" after zone) slots)))
      (when slots
        (concat "Next: " (string-join (nreverse slots) " · "))))))

(defun omacs-sched-edit--task-summary (task)
  "Describe when TASK runs on this host."
  (let ((schedule (omacs-sched-task-schedule task))
        (now (omacs-sched-now)))
    (cond
     ((eq (omacs-sched-time-schedule-kind schedule) 'manual)
      (omacs-sched-edit--next-slots schedule now))
     ((not (omacs-sched-task-enabled task)) "Disabled")
     ((not (omacs-sched-store-host-allowed-p task))
      (format "Will not run on %s" omacs-sched-host))
     (t
      (or (omacs-sched-edit--next-slots
           schedule (max now (or (omacs-sched-store-latest-slot (omacs-sched-task-id task)) now)))
          "Will not run · no upcoming slots")))))

(defun omacs-sched-edit--save ()
  "Validate and save the current definition or preset, then return to the list."
  (interactive)
  (pcase-let* ((`(,parsed . ,problem) (omacs-sched-edit--validate))
               (preset (omacs-sched-edit--preset-p)))
    (when problem
      (user-error "%s" problem))
    (let ((after-save-hook (remq #'omacs-sched-edit--after-save after-save-hook)))
      (save-buffer))
    (let* ((task (if preset
                     (make-omacs-sched-task :main-model (plist-get parsed :model)
                                           :roles (plist-get parsed :roles))
                   parsed))
           (warnings (omacs-sched-store-task-warnings task (omacs-sched-edit-known-roles)))
           (summary (if preset "Preset saved" (omacs-sched-edit--task-summary task))))
      (bury-buffer)
      (omacs-sched)
      (message "%s" (string-join (cons summary warnings) " · ")))))

(defun omacs-sched-edit--after-save ()
  "Report the first validation problem after an ordinary save."
  (when-let* ((problem (cdr (omacs-sched-edit--validate))))
    (message "%s" problem)))

(defun omacs-sched-edit--cancel ()
  "Abandon the current edit and return to the list."
  (interactive)
  (when (or (not (buffer-modified-p)) (yes-or-no-p "Discard changes to this file? "))
    (set-buffer-modified-p nil)
    (when (kill-buffer (current-buffer))
      (omacs-sched))))

(define-minor-mode omacs-sched-edit-mode
  "Edit an Org definition or preset for the scheduler."
  :lighter " Sched"
  :keymap (define-keymap "C-c C-c" #'omacs-sched-edit--save
                         "C-c C-k" #'omacs-sched-edit--cancel
                         "C-c C-s" #'omacs-sched-set-schedule
                         "C-c C-t" #'omacs-sched-set-thinking)
  (if omacs-sched-edit-mode
      (progn
        (add-hook 'completion-at-point-functions #'omacs-sched-edit--model-capf nil t)
        (add-hook 'after-save-hook #'omacs-sched-edit--after-save nil t)
        (unless omacs-sched-edit--catalog
          (omacs-sched-refresh-models)))
    (remove-hook 'completion-at-point-functions #'omacs-sched-edit--model-capf t)
    (remove-hook 'after-save-hook #'omacs-sched-edit--after-save t)))

;;; Schedule helper

(cl-defstruct omacs-sched-edit--schedule
  "Hold the schedule helper's fields without changing the definition."
  buffer title zone note
  (kind 'manual) date (hour 9) (minute 0) (days '(1 2 3 4 5))
  (month-day 1) (count 1) (unit 'h) (cron "*/15 * * * *"))

(defconst omacs-sched-edit--kinds '(manual once daily weekly monthly interval cron)
  "Schedule helper kinds, in the order they are selected.")

(defconst omacs-sched-edit--weekdays '("Mon" "Tue" "Wed" "Thu" "Fri" "Sat" "Sun")
  "Weekday names in the helper's Monday-first order.")

(defun omacs-sched-edit--day-ranges (days)
  "Format sorted weekday numbers DAYS as cron lists and ranges."
  (let (groups)
    (while days
      (let* ((first (pop days))
             (last first))
        (while (eq (car days) (1+ last))
          (setq last (pop days)))
        (push (if (= first last) (number-to-string first) (format "%d-%d" first last)) groups)))
    (string-join (nreverse groups) ",")))

(defun omacs-sched-edit--schedule-line (state)
  "Return the SCHEDULE value produced by helper STATE."
  (let ((hour (omacs-sched-edit--schedule-hour state))
        (minute (omacs-sched-edit--schedule-minute state))
        (date (omacs-sched-edit--schedule-date state)))
    (pcase (omacs-sched-edit--schedule-kind state)
      ('manual "manual")
      ('once (concat "once " date))
      ('daily (format "cron %d %d * * *" minute hour))
      ('weekly (format "cron %d %d * * %s" minute hour
                       (omacs-sched-edit--day-ranges (omacs-sched-edit--schedule-days state))))
      ('monthly (format "cron %d %d %s * *" minute hour (omacs-sched-edit--schedule-month-day state)))
      ('interval (format "every %s%s from %s" (omacs-sched-edit--schedule-count state)
                         (omacs-sched-edit--schedule-unit state) date))
      ('cron (concat "cron " (omacs-sched-edit--schedule-cron state))))))

(defun omacs-sched-edit--open-cron (state cron fields)
  "Set helper STATE from parsed CRON and the original cron FIELDS."
  (let* ((minutes (omacs-sched-time-cron-minutes cron))
         (hours (omacs-sched-time-cron-hours cron))
         (days (omacs-sched-time-cron-days cron))
         (weekdays (omacs-sched-time-cron-weekdays cron))
         (every-day (= (length days) 31))
         (every-weekday (= (length weekdays) 7))
         ;; With a starred field the day fields intersect; otherwise they unite.
         (intersection (or (omacs-sched-time-cron-dom-star cron)
                           (omacs-sched-time-cron-dow-star cron)))
         (single-time (and (null (cdr minutes)) (null (cdr hours))
                           (= (length (omacs-sched-time-cron-months cron)) 12))))
    (setf (omacs-sched-edit--schedule-cron state) fields)
    (when single-time
      (setf (omacs-sched-edit--schedule-hour state) (car hours)
            (omacs-sched-edit--schedule-minute state) (car minutes)))
    (setf (omacs-sched-edit--schedule-kind state)
          (cond
           ((not single-time) 'cron)
           ((if intersection (and every-day every-weekday) (or every-day every-weekday)) 'daily)
           ((and intersection every-day)
            (setf (omacs-sched-edit--schedule-days state)
                  (append (delq 0 (copy-sequence weekdays)) (when (memq 0 weekdays) '(7))))
            'weekly)
           ((and intersection every-weekday (null (cdr days)))
            (setf (omacs-sched-edit--schedule-month-day state) (car days))
            'monthly)
           (t 'cron)))))

(defun omacs-sched-edit--default-date (now zone)
  "Return a default date for a new schedule using NOW and ZONE."
  (let* ((wall (decode-time now (and (omacs-sched-time-zone-p zone) zone)))
         (today (list (decoded-time-month wall) (decoded-time-day wall) (decoded-time-year wall))))
    (pcase-let ((`(,month ,day ,year)
                 (calendar-gregorian-from-absolute (1+ (calendar-absolute-from-gregorian today)))))
      (format "%04d-%02d-%02d 09:00" year month day))))

(defun omacs-sched-edit--open-schedule (rule zone now)
  "Make helper state from RULE in ZONE, using NOW for unset dates."
  (let ((state (make-omacs-sched-edit--schedule
                :zone zone :date (omacs-sched-edit--default-date now zone))))
    (condition-case err
        (let* ((schedule (omacs-sched-time-parse (or rule "") zone))
               (kind (omacs-sched-time-schedule-kind schedule)))
          (setf (omacs-sched-edit--schedule-kind state) kind)
          (pcase kind
            ((or 'once 'interval)
             (setf (omacs-sched-edit--schedule-date state)
                   (format-time-string "%Y-%m-%d %H:%M" (omacs-sched-time-schedule-anchor schedule) zone))
             (when (eq kind 'interval)
               (setf (omacs-sched-edit--schedule-count state) (omacs-sched-time-schedule-n schedule)
                     (omacs-sched-edit--schedule-unit state) (omacs-sched-time-schedule-unit schedule))))
            ('cron (omacs-sched-edit--open-cron state (omacs-sched-time-schedule-cron schedule)
                                                (substring rule 5)))))
      (omacs-sched-time-error (setf (omacs-sched-edit--schedule-note state) (cadr err))))
    state))

(defun omacs-sched-edit--preview (state now)
  "Return (TEXT . PROBLEM) for helper STATE with the clock at NOW."
  (condition-case err
      (let* ((schedule (omacs-sched-time-parse (omacs-sched-edit--schedule-line state)
                                              (omacs-sched-edit--schedule-zone state)))
             (next (omacs-sched-edit--next-slots schedule now)))
        (if next (cons next nil) (cons nil "Schedule: no upcoming slots")))
    (omacs-sched-time-error (cons nil (cadr err)))))

(defun omacs-sched-edit--schedule-state ()
  "Return the state of the current schedule helper."
  (transient-scope))

(defun omacs-sched-edit--cycle-kind ()
  "Choose the next kind in the schedule helper."
  (interactive)
  (let* ((state (omacs-sched-edit--schedule-state))
         (kind (omacs-sched-edit--schedule-kind state)))
    (setf (omacs-sched-edit--schedule-note state) nil
          (omacs-sched-edit--schedule-kind state)
          (or (cadr (memq kind omacs-sched-edit--kinds)) (car omacs-sched-edit--kinds)))))

(defun omacs-sched-edit--choose-day (day)
  "Toggle weekday DAY in the schedule helper."
  (let* ((state (omacs-sched-edit--schedule-state))
         (days (omacs-sched-edit--schedule-days state)))
    (setf (omacs-sched-edit--schedule-days state)
          (if (memq day days) (remq day days) (sort (cons day (copy-sequence days)) #'<)))))

(defun omacs-sched-edit--read-clock ()
  "Set the helper's time of day from an H:MM input."
  (interactive)
  (let* ((state (omacs-sched-edit--schedule-state))
         (time (read-string "Time (H:MM): " (omacs-sched-edit--clock-label))))
    (unless (string-match "\\`\\([0-9]\\{1,2\\}\\):\\([0-9]\\{2\\}\\)\\'" time)
      (user-error "Time: expected H:MM"))
    (setf (omacs-sched-edit--schedule-hour state) (string-to-number (match-string 1 time))
          (omacs-sched-edit--schedule-minute state) (string-to-number (match-string 2 time)))))

(defun omacs-sched-edit--read-date ()
  "Set the helper's date and time with Org's calendar."
  (interactive)
  (let* ((state (omacs-sched-edit--schedule-state))
         (date (omacs-sched-edit--schedule-date state))
         (input (org-read-date t nil nil nil (org-time-string-to-time date))))
    (setf (omacs-sched-edit--schedule-date state)
          (if (= (length input) 10) (concat input " " (substring date 11)) input))))

(defun omacs-sched-edit--read-month-day ()
  "Set the monthly schedule's day of the month."
  (interactive)
  (let ((state (omacs-sched-edit--schedule-state)))
    (setf (omacs-sched-edit--schedule-month-day state)
          (read-number "Day of month (1–31): " (omacs-sched-edit--schedule-month-day state)))))

(defun omacs-sched-edit--read-count ()
  "Set the schedule's interval count."
  (interactive)
  (let ((state (omacs-sched-edit--schedule-state)))
    (setf (omacs-sched-edit--schedule-count state)
          (read-number "Interval count: " (omacs-sched-edit--schedule-count state)))))

(defun omacs-sched-edit--read-unit ()
  "Set the schedule's interval unit."
  (interactive)
  (let ((state (omacs-sched-edit--schedule-state)))
    (setf (omacs-sched-edit--schedule-unit state)
          (completing-read "Unit: " '("m" "h" "d" "w" "mo") nil t nil nil
                           (format "%s" (omacs-sched-edit--schedule-unit state))))))

(defun omacs-sched-edit--read-cron ()
  "Set the schedule's five cron fields."
  (interactive)
  (let ((state (omacs-sched-edit--schedule-state)))
    (setf (omacs-sched-edit--schedule-cron state)
          (string-trim (read-string "Cron (minute hour day month weekday): "
                                    (omacs-sched-edit--schedule-cron state))))))

(defun omacs-sched-edit--clock-label ()
  "Format the time of day in the helper."
  (let ((state (omacs-sched-edit--schedule-state)))
    (format "%02d:%02d" (omacs-sched-edit--schedule-hour state) (omacs-sched-edit--schedule-minute state))))

(defun omacs-sched-edit--replace-schedule (value)
  "Write VALUE as the first drawer's SCHEDULE property."
  (save-excursion
    (save-restriction
      (widen)
      (if-let* ((bounds (omacs-sched-edit--property-bounds "SCHEDULE")))
          (progn
            (goto-char (car bounds))
            (delete-region (car bounds) (cdr bounds))
            (when (eq (char-before) ?:)
              (insert " "))
            (insert value))
        (goto-char (or (omacs-sched-edit--drawer-end) (user-error "File: no property drawer")))
        (insert ":SCHEDULE: " value "\n")))))

(defun omacs-sched-edit--apply-schedule ()
  "Validate and write the helper's schedule to the definition."
  (interactive)
  (let ((state (omacs-sched-edit--schedule-state)))
    (with-current-buffer (omacs-sched-edit--schedule-buffer state)
      (when-let* ((problem (cdr (omacs-sched-edit--preview state (omacs-sched-now)))))
        (user-error "%s" problem))
      (omacs-sched-edit--replace-schedule (omacs-sched-edit--schedule-line state)))))

(defun omacs-sched-edit--kind-p (&rest kinds)
  "Return non-nil if the helper's selected kind is in KINDS."
  (memq (omacs-sched-edit--schedule-kind (omacs-sched-edit--schedule-state)) kinds))

(defun omacs-sched-edit--day-label (day)
  "Return the label for weekday DAY, highlighting it when selected."
  (let ((name (nth (1- day) omacs-sched-edit--weekdays)))
    (if (memq day (omacs-sched-edit--schedule-days (omacs-sched-edit--schedule-state)))
        (propertize name 'face 'transient-value)
      (propertize name 'face 'shadow))))

(defun omacs-sched-edit--preview-label ()
  "Return the schedule and its next slots or its validation problem."
  (let* ((state (omacs-sched-edit--schedule-state))
         (note (omacs-sched-edit--schedule-note state))
         (preview (omacs-sched-edit--preview state (omacs-sched-now))))
    (concat "SCHEDULE: " (omacs-sched-edit--schedule-line state) "\n"
            (or (car preview) (propertize (cdr preview) 'face 'error))
            (when note (concat "\nPrevious schedule: " note)))))

(transient-define-prefix omacs-sched-edit--schedule-popup ()
  "Compose an Org task's schedule without changing its other properties."
  :refresh-suffixes t
  [:description (lambda () (format "Schedule of \"%s\"" (omacs-sched-edit--schedule-title
                                                         (omacs-sched-edit--schedule-state))))
   ("k" (lambda () (format "Kind   %s   (%s)"
                           (omacs-sched-edit--schedule-kind (omacs-sched-edit--schedule-state))
                           (mapconcat #'symbol-name omacs-sched-edit--kinds " · ")))
    omacs-sched-edit--cycle-kind :transient t)]
  [:class transient-row
   :if (lambda () (omacs-sched-edit--kind-p 'weekly))
   ("1" (lambda () (omacs-sched-edit--day-label 1))
    (lambda () (interactive) (omacs-sched-edit--choose-day 1)) :transient t)
   ("2" (lambda () (omacs-sched-edit--day-label 2))
    (lambda () (interactive) (omacs-sched-edit--choose-day 2)) :transient t)
   ("3" (lambda () (omacs-sched-edit--day-label 3))
    (lambda () (interactive) (omacs-sched-edit--choose-day 3)) :transient t)
   ("4" (lambda () (omacs-sched-edit--day-label 4))
    (lambda () (interactive) (omacs-sched-edit--choose-day 4)) :transient t)
   ("5" (lambda () (omacs-sched-edit--day-label 5))
    (lambda () (interactive) (omacs-sched-edit--choose-day 5)) :transient t)
   ("6" (lambda () (omacs-sched-edit--day-label 6))
    (lambda () (interactive) (omacs-sched-edit--choose-day 6)) :transient t)
   ("7" (lambda () (omacs-sched-edit--day-label 7))
    (lambda () (interactive) (omacs-sched-edit--choose-day 7)) :transient t)]
  [("t" (lambda () (concat "Time   " (omacs-sched-edit--clock-label)))
    omacs-sched-edit--read-clock :transient t
    :if (lambda () (omacs-sched-edit--kind-p 'daily 'weekly 'monthly)))
   ("d" (lambda () (concat "Date   " (omacs-sched-edit--schedule-date (omacs-sched-edit--schedule-state))))
    omacs-sched-edit--read-date :transient t
    :if (lambda () (omacs-sched-edit--kind-p 'once 'interval)))
   ("m" (lambda () (format "Day    %s" (omacs-sched-edit--schedule-month-day (omacs-sched-edit--schedule-state))))
    omacs-sched-edit--read-month-day :transient t :if (lambda () (omacs-sched-edit--kind-p 'monthly)))
   ("n" (lambda () (format "Count  %s" (omacs-sched-edit--schedule-count (omacs-sched-edit--schedule-state))))
    omacs-sched-edit--read-count :transient t :if (lambda () (omacs-sched-edit--kind-p 'interval)))
   ("u" (lambda () (format "Unit   %s" (omacs-sched-edit--schedule-unit (omacs-sched-edit--schedule-state))))
    omacs-sched-edit--read-unit :transient t :if (lambda () (omacs-sched-edit--kind-p 'interval)))
   ("f" (lambda () (concat "Fields " (omacs-sched-edit--schedule-cron (omacs-sched-edit--schedule-state))))
    omacs-sched-edit--read-cron :transient t :if (lambda () (omacs-sched-edit--kind-p 'cron)))]
  [:description omacs-sched-edit--preview-label
   ("RET" "Apply" omacs-sched-edit--apply-schedule
    :inapt-if (lambda () (cdr (omacs-sched-edit--preview (omacs-sched-edit--schedule-state) (omacs-sched-now)))))
   ("q" "Cancel" transient-quit-one)])

(defun omacs-sched-set-schedule ()
  "Open the schedule helper for the current task definition."
  (interactive)
  (unless omacs-sched-edit-mode
    (user-error "Open a scheduled task definition first"))
  (when (omacs-sched-edit--preset-p)
    (user-error "Presets do not have schedules"))
  (save-restriction
    (widen)
    (let* ((rule (omacs-sched-edit--property "SCHEDULE"))
           (zone (omacs-sched-edit--property "ZONE"))
           (state (omacs-sched-edit--open-schedule rule (unless (equal zone "") zone)
                                                   (omacs-sched-now))))
      (setf (omacs-sched-edit--schedule-buffer state) (current-buffer)
            (omacs-sched-edit--schedule-title state)
            (or (cadar (org-collect-keywords '("TITLE"))) (buffer-name)))
      (transient-setup 'omacs-sched-edit--schedule-popup nil nil :scope state))))

;;; Task view

(defvar omacs-fontify-code-max-lines)

(cl-defstruct omacs-sched-view--run
  record start end identity offset bytes preview lines)

(cl-defstruct omacs-sched-view--state
  task directory runs-start task-text runs watch poll timer due
  directory-signature heartbeat-signature long-block mode-changed)

(defvar-local omacs-sched-view--state nil
  "Composition and watcher state of the current task view.")
(put 'omacs-sched-view--state 'permanent-local t)

(defconst omacs-sched-view--poll-interval 0.5
  "Seconds between checks when no file watch is working.")

(defconst omacs-sched-view--watch-poll-interval 5
  "Seconds between catch-up checks when a file watch is working.")

(defvar omacs-sched-view-mode)

(defun omacs-sched-view--task ()
  "Return the task shown in this view."
  (omacs-sched-view--state-task omacs-sched-view--state))

(defun omacs-sched-view--title (task)
  "Return an available title for TASK."
  (or (omacs-sched-task-title task)
      (and (omacs-sched-task-file task) (file-name-base (omacs-sched-task-file task)))
      "Invalid task"))

(defun omacs-sched-view--drawer (properties)
  "Format PROPERTIES as an Org drawer."
  (concat ":PROPERTIES:\n"
          (mapconcat (lambda (entry) (format ":%s: %s\n" (car entry) (cdr entry)))
                     properties "")
          ":END:\n"))

(defun omacs-sched-view--local-time (time)
  "Format TIME in the local time zone."
  (format-time-string "%Y-%m-%d %H:%M" time))

(defun omacs-sched-view--task-text (task heartbeat)
  "Compose TASK with its next and dropped slots from HEARTBEAT.
A suspended task has no next slot; the text says so, since nothing else
in the view names the suspension before a slot is dropped."
  (let* ((next (plist-get (omacs-sched-store-row task heartbeat) :next))
         (dropped (assoc (omacs-sched-task-id task) (plist-get heartbeat :dropped))))
    (concat "#+title: " (omacs-sched-view--title task) "\n\n* Task\n"
            (omacs-sched-view--drawer (omacs-sched-task-properties task))
            (when-let* ((description (omacs-sched-task-description task)))
              (concat description "\n"))
            (mapconcat (lambda (problem) (concat "- " problem "\n"))
                       (omacs-sched-task-problems task) "")
            (cond ((numberp next)
                   (format "Next: %s\n" (omacs-sched-view--local-time next)))
                  ((and (omacs-sched-store-task-valid-p task)
                        (omacs-sched-store-suspended-p task))
                   "Next: — (suspended)\n"))
            (when dropped
              (format "Dropped: %s · %s\n"
                      (omacs-sched-view--local-time (nth 1 dropped)) (nth 2 dropped)))
            "** Prompt\n"
            (if-let* ((prompt (omacs-sched-task-prompt task)))
                (omacs-sched-store-demote prompt)
              "")
            "\n\n")))

(defun omacs-sched-view--number (header key)
  "Return the non-negative number in HEADER's KEY, or nil."
  (when-let* ((value (omacs-sched-store-header-get header key))
              ((string-match-p "\\`[0-9]+\\(?:\\.[0-9]+\\)?\\'" value)))
    (string-to-number value)))

(defun omacs-sched-view--heading (run)
  "Format the Org heading for RUN."
  (let* ((header (plist-get run :header))
         (started (omacs-sched-store-parse-iso (omacs-sched-store-header-get header "STARTED")))
         (status (omacs-sched-store-header-get header "STATUS"))
         (finished (not (equal status "running")))
         (duration (and finished (omacs-sched-view--number header "DURATION")))
         (tokens (and finished (omacs-sched-view--number header "TOKENS")))
         (cost (and finished (omacs-sched-view--number header "COST"))))
    (concat "* Run " (if started (omacs-sched-view--local-time started) (plist-get run :id))
            " · " status
            (when duration
              (let ((seconds (round duration)))
                (format " · %d:%02d" (/ seconds 60) (% seconds 60))))
            (when tokens
              (if (>= tokens 1000) (format " · %.1fk tokens" (/ tokens 1000.0))
                (format " · %d tokens" (round tokens))))
            (when cost (format " · $%.2f" cost)) "\n")))

(defun omacs-sched-view--ctrl-c-ctrl-c ()
  "Ask Org to run the source block at point, without changing the view."
  (interactive)
  (let* ((block (org-element-at-point))
         (start (save-excursion (org-babel-where-is-src-block-head block))))
    (when (and start (>= (point) start))
      (let ((language (org-element-property :language block)))
        ;; Babel can evaluate header arguments before asking its question.
        (when (or (org-element-property :parameters block)
                  (org-element-property :header block)
                  (org-entry-get start "header-args" 'inherit)
                  (org-entry-get start (concat "header-args:" language) 'inherit))
          (user-error "Header arguments in scheduled task views are not evaluated"))
        (org-babel-execute-src-block current-prefix-arg nil '((:results . "silent")))))))

(defun omacs-sched-view--code-lines (start end lines)
  "Scan complete lines from START to END, continuing an open block of LINES.
Return the number of lines in a still open block, or nil."
  (unless (omacs-sched-view--state-long-block omacs-sched-view--state)
    (let ((limit (if (boundp 'omacs-fontify-code-max-lines) omacs-fontify-code-max-lines 400))
          (case-fold-search t))
      (save-excursion
        (goto-char start)
        (while (and (< (point) end) (not (omacs-sched-view--state-long-block omacs-sched-view--state)))
          (if lines
              (cond
               ((looking-at-p "[ \t]*#\\+end_src\\_>")
                (setq lines nil)
                (forward-line 1))
               ((looking-at-p org-outline-regexp-bol)
                (setq lines nil)
                (forward-line 1))
               (t
                (cl-incf lines)
                (when (> lines limit)
                  (setf (omacs-sched-view--state-long-block omacs-sched-view--state) t)
                  (setq-local org-src-fontify-natively nil)
                  (font-lock-flush))
                (forward-line 1)))
            (if (re-search-forward "^[ \t]*#\\+begin_src\\_>" end t)
                (progn
                  (setq lines 0)
                  (forward-line 1))
              (goto-char end)))))
      lines)))

(defun omacs-sched-view--split-bytes (text)
  "Split decoded TEXT into displayable text and trailing undecoded bytes."
  (let ((end (length text)))
    ;; The UTF-8 decoder preserves incomplete bytes as raw eight-bit characters.
    (while (and (> end 0) (eq (char-charset (aref text (1- end))) 'eight-bit))
      (cl-decf end))
    (if (= end (length text))
        (cons text "")
      (cons (substring text 0 end) (encode-coding-string (substring text end) 'utf-8-unix)))))

(defun omacs-sched-view--read-bytes (file from to)
  "Read raw bytes FROM to TO of FILE."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally file nil from to)
    (buffer-string)))

(defun omacs-sched-view--attributes (file)
  "Return FILE's attributes, or nil if it is not accessible."
  (condition-case nil
      (file-attributes file)
    (file-error nil)))

(defun omacs-sched-view--signature (file)
  "Return an identity and modification signature for FILE, or nil."
  (when-let* ((attrs (omacs-sched-view--attributes file)))
    (cons (file-attribute-file-identifier attrs) (file-attribute-modification-time attrs))))

(defun omacs-sched-view--snapshot (file)
  "Read the whole run at FILE and return it with its device and inode.
Discard a read raced by a replacement; the next update will try again."
  (when-let* ((before (omacs-sched-view--attributes file))
              (snapshot (omacs-sched-store-read-run file))
              (after (omacs-sched-view--attributes file))
              (identity (file-attribute-file-identifier after))
              ((equal identity (file-attribute-file-identifier before)))
              ((equal (plist-get snapshot :inode) (file-attribute-inode-number after))))
    (plist-put snapshot :identity identity)))

(defun omacs-sched-view--last-line (text)
  "Return the position in TEXT after the last complete line."
  (if-let* ((last-newline (cl-position ?\n text :from-end t))) (1+ last-newline) 0))

(defun omacs-sched-view--demoted-length (text)
  "Return the length of one line of TEXT after heading demotion."
  (+ (length text) (if (string-match-p "\\`\\*+ " text) 1 0)))

(defun omacs-sched-view--capture-windows (tail)
  "Save point and window start in each window, with intent to follow TAIL."
  (mapcar (lambda (window)
            (list window (= (window-point window) tail)
                  (copy-marker (window-point window) t)
                  (copy-marker (window-start window) t)))
          (get-buffer-window-list (current-buffer) nil t)))

(defun omacs-sched-view--restore-windows (windows tail)
  "Restore WINDOWS, moving only followers to TAIL."
  (pcase-dolist (`(,window ,follow ,point ,start) windows)
    (when (eq (window-buffer window) (current-buffer))
      (set-window-point window (if follow tail point))
      (unless follow (set-window-start window start t)))
    (set-marker point nil)
    (set-marker start nil)))

(defun omacs-sched-view--replace (start end text seconds)
  "Replace START to END with TEXT, spending at most SECONDS on the diff."
  (let ((target (current-buffer)))
    (with-temp-buffer
      (insert text)
      (let ((source (current-buffer)))
        (with-current-buffer target
          (save-restriction
            (narrow-to-region start end)
            (with-suppressed-warnings ((obsolete replace-buffer-contents))
              (replace-buffer-contents source seconds))))))))

(defun omacs-sched-view--append (run text)
  "Commit complete lines and redraw the unfinished line of RUN with TEXT."
  (unless (string-empty-p text)
    (let* ((tail (omacs-sched-view--run-end run))
           (preview (omacs-sched-view--run-preview run))
           (start (- tail (omacs-sched-view--demoted-length preview)))
           (joined (concat preview text))
           (cut (omacs-sched-view--last-line joined))
           (rendered (omacs-sched-store-demote joined))
           (committed-end (+ start (omacs-sched-view--last-line rendered)))
           (windows (omacs-sched-view--capture-windows tail))
           (follow (= (point) tail))
           (inhibit-read-only t))
      (unwind-protect
          (save-excursion
            (if (= start tail)
                (progn (goto-char tail) (insert rendered))
              (omacs-sched-view--replace start tail rendered 0.02))
            (set-marker tail (+ start (length rendered)))
            (setf (omacs-sched-view--run-preview run) (substring joined cut)
                  (omacs-sched-view--run-lines run)
                  (omacs-sched-view--code-lines start committed-end (omacs-sched-view--run-lines run)))
            (font-lock-ensure start tail))
        (when follow (goto-char tail))
        (omacs-sched-view--restore-windows windows tail))
      t)))

(defun omacs-sched-view--write-run (run snapshot position &optional fold)
  "Show SNAPSHOT for RUN at POSITION, replacing its subtree if present.
With FOLD, fold the run subtree."
  (let* ((body (plist-get snapshot :body))
         (final (plist-get snapshot :final))
         (parts (if final (cons body "") (omacs-sched-view--split-bytes body)))
         (body (car parts))
         (record (plist-put (omacs-sched-view--run-record run) :header (plist-get snapshot :header)))
         (prefix (concat (omacs-sched-view--heading record)
                         (omacs-sched-view--drawer (plist-get snapshot :header)) "\n"))
         (rendered (omacs-sched-store-demote body))
         (text (concat prefix rendered))
         (tail (omacs-sched-view--run-end run))
         (windows (and tail (omacs-sched-view--capture-windows tail)))
         (follow (and tail (= (point) tail)))
         (cut (if final (length body) (omacs-sched-view--last-line body)))
         (inhibit-read-only t))
    (unwind-protect
        (save-excursion
          (if tail
              (omacs-sched-view--replace position tail text 0.05)
            (goto-char position)
            (insert text "\n"))
          (setf (omacs-sched-view--run-record run) record
                (omacs-sched-view--run-start run) (copy-marker position t)
                (omacs-sched-view--run-end run) (move-marker (or tail (make-marker)) (+ position (length text)))
                (omacs-sched-view--run-identity run) (plist-get snapshot :identity)
                (omacs-sched-view--run-offset run) (plist-get snapshot :size)
                (omacs-sched-view--run-bytes run) (cdr parts)
                (omacs-sched-view--run-preview run) (substring body cut)
                (omacs-sched-view--run-lines run)
                (let ((start (+ position (length prefix))))
                  (omacs-sched-view--code-lines
                   start (+ start (if final (length rendered) (omacs-sched-view--last-line rendered))) nil)))
          (org-fold-hide-drawer-all position (omacs-sched-view--run-end run))
          (when fold
            (goto-char position)
            (org-fold-hide-subtree))
          (when tail
            (font-lock-ensure position (omacs-sched-view--run-end run))))
      (when follow (goto-char (omacs-sched-view--run-end run)))
      (omacs-sched-view--restore-windows windows (omacs-sched-view--run-end run)))
    t))

(defun omacs-sched-view--replace-run (run file)
  "Read FILE from its beginning and replace RUN, keeping its fold."
  (when-let* ((snapshot (omacs-sched-view--snapshot file)))
    (let ((position (marker-position (omacs-sched-view--run-start run))))
      (omacs-sched-view--write-run run snapshot position
                                  (org-fold-folded-p (save-excursion
                                                       (goto-char position)
                                                       (line-end-position))
                                                     'outline)))))

(defun omacs-sched-view--read-run (run)
  "Update RUN from disk if it grew or was replaced.
Return non-nil if text changed."
  (let ((file (plist-get (omacs-sched-view--run-record run) :file))
        (offset (omacs-sched-view--run-offset run)))
    (condition-case nil
        (when-let* ((before (file-attributes file))
                    (identity (file-attribute-file-identifier before))
                    (size (file-attribute-size before)))
          (cond
           ((or (not (equal identity (omacs-sched-view--run-identity run))) (< size offset))
            (omacs-sched-view--replace-run run file))
           ((> size offset)
            (let* ((bytes (omacs-sched-view--read-bytes file offset size))
                   (after (file-attributes file)))
              (cond
               ((and after (not (equal identity (file-attribute-file-identifier after))))
                (omacs-sched-view--replace-run run file))
               ((and after (= (length bytes) (- size offset)))
                (let ((parts (omacs-sched-view--split-bytes
                              (decode-coding-string (concat (omacs-sched-view--run-bytes run) bytes) 'utf-8-unix))))
                  (setf (omacs-sched-view--run-offset run) size
                        (omacs-sched-view--run-bytes run) (cdr parts))
                  (omacs-sched-view--append run (car parts)))))))))
      (file-error nil))))

(defun omacs-sched-view--sync-runs ()
  "Insert new runs and remove runs no longer in the store."
  (let* ((state omacs-sched-view--state)
         (existing (omacs-sched-view--state-runs state))
         (records (omacs-sched-store-runs (omacs-sched-task-id (omacs-sched-view--task))))
         (files (mapcar (lambda (record) (plist-get record :file)) records))
         (position (point-max))
         (inhibit-read-only t)
         changed runs)
    (save-excursion
      (dolist (run existing)
        (unless (member (plist-get (omacs-sched-view--run-record run) :file) files)
          (delete-region (omacs-sched-view--run-start run) (1+ (omacs-sched-view--run-end run)))
          (setq changed t)))
      (setq position (point-max))
      (dolist (record (reverse records))
        (let* ((file (plist-get record :file))
               (run (cl-find file existing :test #'equal
                             :key (lambda (item) (plist-get (omacs-sched-view--run-record item) :file)))))
          (unless run
            (when-let* ((snapshot (omacs-sched-view--snapshot file)))
              (setq run (make-omacs-sched-view--run :record record))
              (omacs-sched-view--write-run run snapshot position (not (eq record (car records))))
              (setq changed t)))
          (when run
            (push run runs)
            (setq position (marker-position (omacs-sched-view--run-start run)))))))
    (setf (omacs-sched-view--state-runs state) runs)
    changed))

(defun omacs-sched-view--update-task (heartbeat)
  "Update the task prefix with the slots from HEARTBEAT."
  (let* ((state omacs-sched-view--state)
         (text (omacs-sched-view--task-text (omacs-sched-view--task) heartbeat))
         (end (omacs-sched-view--state-runs-start state))
         (inhibit-read-only t))
    (unless (equal text (omacs-sched-view--state-task-text state))
      (save-excursion
        (omacs-sched-view--replace (point-min) end text 0.05)
        (set-marker end (+ (point-min) (length text)))
        (org-fold-hide-drawer-all (point-min) end))
      (setf (omacs-sched-view--state-task-text state) text)
      t)))

(defun omacs-sched-view--refresh (&optional rescan)
  "Update this view from disk, with RESCAN forcing a run directory scan."
  (let* ((state omacs-sched-view--state)
         (started (float-time))
         (directory (omacs-sched-view--state-directory state))
         (signature (and directory (omacs-sched-view--signature directory)))
         (heartbeat (omacs-sched-view--signature (omacs-sched-store-heartbeat-file)))
         (scan (or rescan (not (equal signature (omacs-sched-view--state-directory-signature state)))))
         changed)
    (when scan
      (setq changed (omacs-sched-view--sync-runs))
      (setf (omacs-sched-view--state-directory-signature state) signature))
    (dolist (run (omacs-sched-view--state-runs state))
      (when (or scan (equal (omacs-sched-store-header-get
                             (plist-get (omacs-sched-view--run-record run) :header) "STATUS") "running"))
        (when (omacs-sched-view--read-run run) (setq changed t))))
    (when (or scan (not (equal heartbeat (omacs-sched-view--state-heartbeat-signature state))))
      (when (omacs-sched-view--update-task (omacs-sched-store-read-heartbeat)) (setq changed t))
      (setf (omacs-sched-view--state-heartbeat-signature state) heartbeat))
    (when changed
      (let ((finished (float-time)))
        (setf (omacs-sched-view--state-due state) (+ finished (* 10 (- finished started))))))))

(defun omacs-sched-view--notify (buffer event)
  "Schedule a read in BUFFER for file notification EVENT."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (let ((state omacs-sched-view--state))
        (when (equal (car event) (omacs-sched-view--state-watch state))
          (cond
           ((eq (cadr event) 'stopped)
            (setf (omacs-sched-view--state-watch state) nil)
            (omacs-sched-view--arm-poll))
           ((and (get-buffer-window buffer t)
                 (cl-some (lambda (file)
                            (and (stringp file)
                                 (string-match-p "\\`[0-9].*\\.org\\'" (file-name-nondirectory file))))
                          (cddr event)))
            (omacs-sched-view--schedule buffer))))))))

(defun omacs-sched-view--ensure-watch ()
  "Watch the run directory if it exists and supports notifications."
  (let* ((state omacs-sched-view--state)
         (directory (omacs-sched-view--state-directory state))
         (watch (omacs-sched-view--state-watch state)))
    (unless (and watch (file-notify-valid-p watch))
      (setf (omacs-sched-view--state-watch state)
            (when (and directory (file-directory-p directory))
              (condition-case nil
                  (file-notify-add-watch directory '(change)
                                         (apply-partially #'omacs-sched-view--notify (current-buffer)))
                (file-notify-error nil)))))))

(defun omacs-sched-view--arm-poll ()
  "Schedule the next catch-up check according to the watch state."
  (let* ((state omacs-sched-view--state)
         (previous (omacs-sched-view--state-poll state))
         (delay (if (omacs-sched-view--state-watch state)
                    omacs-sched-view--watch-poll-interval
                  omacs-sched-view--poll-interval)))
    (when previous (cancel-timer previous))
    (setf (omacs-sched-view--state-poll state)
          (run-at-time delay nil #'omacs-sched-view--poll (current-buffer)))))

(defun omacs-sched-view--poll (buffer)
  "Arrange a catch-up check if BUFFER is visible, then reschedule."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (setf (omacs-sched-view--state-poll omacs-sched-view--state) nil)
      (when (get-buffer-window buffer t)
        (omacs-sched-view--ensure-watch)
        (omacs-sched-view--schedule buffer))
      (omacs-sched-view--arm-poll))))

(defun omacs-sched-view--tick (buffer)
  "Apply a scheduled update in BUFFER."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (setf (omacs-sched-view--state-timer omacs-sched-view--state) nil)
      (when (get-buffer-window buffer t)
        (omacs-sched-view--refresh)))))

(defun omacs-sched-view--schedule (buffer)
  "Schedule one update for BUFFER after the last insertion's cooldown."
  (let ((state omacs-sched-view--state))
    (unless (omacs-sched-view--state-timer state)
      (let ((delay (max 0 (- (or (omacs-sched-view--state-due state) 0) (float-time)))))
        (setf (omacs-sched-view--state-timer state)
              (run-at-time delay nil #'omacs-sched-view--tick buffer))))))

(defun omacs-sched-view--stop ()
  "Cancel this view's directory watch and timers."
  (let* ((state omacs-sched-view--state)
         (watch (omacs-sched-view--state-watch state)))
    (setf (omacs-sched-view--state-watch state) nil)
    (when watch (file-notify-rm-watch watch))
    (dolist (timer (list (omacs-sched-view--state-timer state) (omacs-sched-view--state-poll state)))
      (when timer (cancel-timer timer)))
    (setf (omacs-sched-view--state-timer state) nil
          (omacs-sched-view--state-poll state) nil)))

(defun omacs-sched-view--start ()
  "Start following the directory of the task in this view."
  (omacs-sched-view--ensure-watch)
  (omacs-sched-view--arm-poll))

(defun omacs-sched-view--populate ()
  "Fill the newly initialized Org buffer with its task and runs."
  (let* ((state omacs-sched-view--state)
         (directory (omacs-sched-view--state-directory state))
         (task (omacs-sched-view--state-task state))
         (text (omacs-sched-view--task-text task (omacs-sched-store-read-heartbeat)))
         (inhibit-read-only t))
    (erase-buffer)
    (insert text)
    (setf (omacs-sched-view--state-runs-start state) (copy-marker (point))
          (omacs-sched-view--state-task-text state) text
          (omacs-sched-view--state-directory-signature state) (and directory (omacs-sched-view--signature directory))
          (omacs-sched-view--state-heartbeat-signature state) (omacs-sched-view--signature (omacs-sched-store-heartbeat-file)))
    (omacs-sched-view--code-lines (point-min) (point) nil)
    (org-fold-hide-drawer-all (point-min) (point-max))
    (omacs-sched-view--sync-runs)
    (goto-char (point-min))
    (set-buffer-modified-p nil)))

(defun omacs-sched-view--leave-org ()
  "Clear untrusted content before the next major mode can read it."
  (omacs-sched-view--stop)
  (let ((state omacs-sched-view--state)
        (inhibit-read-only t))
    (setf (omacs-sched-view--state-runs state) nil
          (omacs-sched-view--state-due state) nil
          (omacs-sched-view--state-long-block state) nil
          (omacs-sched-view--state-mode-changed state) t)
    (erase-buffer)
    (set-buffer-modified-p nil)))

(defun omacs-sched-view--after-mode-change ()
  "Explain why a view stays empty if the new mode is not Org."
  (when (omacs-sched-view--state-mode-changed omacs-sched-view--state)
    (setf (omacs-sched-view--state-mode-changed omacs-sched-view--state) nil)
    (unless (eq major-mode 'org-mode)
      (message "Task views use Org only; return to Org mode and press f to visit a run file"))))

(put 'omacs-sched-view--after-mode-change 'permanent-local-hook t)

(defun omacs-sched-view--enter-org ()
  "Compose the view after Org starts in an empty buffer."
  (when (and omacs-sched-view--state (eq major-mode 'org-mode))
    (buffer-disable-undo)
    (setq buffer-read-only t)
    (omacs-sched-view-mode 1)
    (add-hook 'kill-buffer-hook #'omacs-sched-view--stop nil t)
    (add-hook 'change-major-mode-hook #'omacs-sched-view--leave-org nil t)
    (add-hook 'after-change-major-mode-hook #'omacs-sched-view--after-mode-change nil t)
    (omacs-sched-view--populate)
    (omacs-sched-view--start)))

(defun omacs-sched-view--compose (task)
  "Compose TASK in the current buffer and start following its runs."
  (when omacs-sched-view--state (omacs-sched-view--stop))
  (let* ((inhibit-read-only t)
         (org-inhibit-startup t)
         (id (omacs-sched-task-id task))
         (directory (and id (omacs-sched-store-runs-directory id))))
    (erase-buffer)
    (setq-local omacs-sched-view--state (make-omacs-sched-view--state :task task :directory directory)
                omacs-sched-untrusted t)
    (org-mode)))

(defun omacs-sched-view--find-buffer (task)
  "Return the view of TASK if it is already open."
  (cl-find-if (lambda (buffer)
                (with-current-buffer buffer
                  (when omacs-sched-view--state
                    (let ((previous (omacs-sched-view--task)))
                      (if (omacs-sched-task-file task)
                          (equal (omacs-sched-task-file task) (omacs-sched-task-file previous))
                        (equal task previous))))))
              (buffer-list)))

(defun omacs-sched-view-task (task)
  "Show TASK and its recent runs in the selected window."
  (let ((buffer (or (omacs-sched-view--find-buffer task)
                    (generate-new-buffer (format "*omacs-sched: %s*" (omacs-sched-view--title task))))))
    (with-current-buffer buffer
      (if (and omacs-sched-view-mode (equal task (omacs-sched-view--task)))
          (progn
            (omacs-sched-view--start)
            (omacs-sched-view--refresh t))
        (omacs-sched-view--compose task)))
    (switch-to-buffer buffer)))

(defun omacs-sched-view--run-starts ()
  "Return the positions of the composed run headings in buffer order."
  (mapcar #'omacs-sched-view--run-start (omacs-sched-view--state-runs omacs-sched-view--state)))

(defun omacs-sched-view--next ()
  "Move to the next run."
  (interactive)
  (if-let* ((start (cl-find-if (lambda (position) (> position (point))) (omacs-sched-view--run-starts))))
      (goto-char start)
    (user-error "No next run")))

(defun omacs-sched-view--previous ()
  "Move to the previous run."
  (interactive)
  (if-let* ((start (cl-find-if (lambda (position) (< position (line-beginning-position)))
                               (reverse (omacs-sched-view--run-starts)))))
      (goto-char start)
    (user-error "No previous run")))

(defun omacs-sched-view--run-at-point ()
  "Return the real run record of the subtree at point."
  (or (cl-loop for run in (omacs-sched-view--state-runs omacs-sched-view--state)
               when (<= (omacs-sched-view--run-start run) (point) (omacs-sched-view--run-end run))
               return (omacs-sched-view--run-record run))
      (user-error "No run at point")))

(defun omacs-sched-view--visit ()
  "Visit the run file of the subtree at point."
  (interactive)
  (find-file (plist-get (omacs-sched-view--run-at-point) :file)))

(defun omacs-sched-view--conversation ()
  "Open the conversation of the run at point."
  (interactive)
  (omacs-sched-open-conversation (omacs-sched-view--run-at-point)))

(defun omacs-sched-view--edit ()
  "Edit the task definition."
  (interactive)
  (omacs-sched-edit-task (omacs-sched-view--task)))

(defun omacs-sched-view--run-now ()
  "Request a run of this task."
  (interactive)
  (omacs-sched-run-task (omacs-sched-view--task)))

(defun omacs-sched-view--abort ()
  "Abort the task's current run or take it out of the queue."
  (interactive)
  (omacs-sched-abort-task (omacs-sched-view--task)))

(defun omacs-sched-view--delete ()
  "Delete the task and return to the list if it was deleted."
  (interactive)
  (when (omacs-sched-delete-task (omacs-sched-view--task))
    (omacs-sched-view--quit)))

(defun omacs-sched-view--recompose ()
  "Reread the task definition and compose its view again."
  (interactive)
  (let* ((current (omacs-sched-view--task))
         (file (omacs-sched-task-file current))
         (task (if file
                   (or (cl-find file (omacs-sched-store-tasks) :key #'omacs-sched-task-file :test #'equal)
                       (omacs-sched-store-read-task file))
                 current)))
    (rename-buffer (format "*omacs-sched: %s*" (omacs-sched-view--title task)) t)
    (omacs-sched-view--compose task)))

(defun omacs-sched-view--quit ()
  "Close the task view and return to the list."
  (interactive)
  (kill-buffer (current-buffer))
  (omacs-sched))

(defvar omacs-sched-view-mode-map
  (let ((map (make-sparse-keymap)))
    (dolist (binding '(("n" . omacs-sched-view--next)
                       ("p" . omacs-sched-view--previous)
                       ("e" . omacs-sched-view--edit)
                       ("r" . omacs-sched-view--run-now)
                       ("k" . omacs-sched-view--abort)
                       ("d" . omacs-sched-view--delete)
                       ("o" . omacs-sched-view--conversation)
                       ("f" . omacs-sched-view--visit)
                       ("g" . omacs-sched-view--recompose)
                       ("q" . omacs-sched-view--quit)
                       ("C-c C-c" . omacs-sched-view--ctrl-c-ctrl-c)))
      (define-key map (kbd (car binding)) (cdr binding)))
    map)
  "Keymap for `omacs-sched-view-mode'.")

(define-minor-mode omacs-sched-view-mode
  "Read a composed scheduled task in Org."
  :keymap omacs-sched-view-mode-map)

;;; User service and diagnostics

(defvar omacs-sched-systemctl-program "systemctl"
  "Executable used for systemd user service commands.")

(defun omacs-sched-unit-file ()
  "Return the file name of the scheduler's systemd user unit."
  (let ((xdg (getenv "XDG_CONFIG_HOME")))
    (expand-file-name "systemd/user/omacs-sched.service"
                      (if (and xdg (file-name-absolute-p xdg)) xdg "~/.config/"))))

(defun omacs-sched-daemon-init-file ()
  "Return the file name of the scheduler's generated Emacs init file."
  (expand-file-name "daemon-init.el" (omacs-sched-store-state-directory)))

(defun omacs-sched--unit-word (word &optional exec-argument)
  "Quote WORD for a systemd unit; protect dollars in an EXEC-ARGUMENT."
  (let ((text (string-replace "%" "%%" word)))
    (when exec-argument (setq text (string-replace "$" "$$" text)))
    (if (string-match-p "\\`[[:alnum:]/_:.,=+%$@-]+\\'" text)
        text
      (let ((print-escape-newlines t)
            (print-escape-control-characters t))
        (prin1-to-string text)))))

(defun omacs-sched-unit-text ()
  "Return the systemd unit text for this Emacs, PATH and state directory."
  (let ((client (omacs-sched--emacsclient)))
    (concat
     "[Unit]\nDescription=omacs scheduled tasks\n\n[Service]\nType=notify\n"
     "ExecStart=" (omacs-sched--unit-word (expand-file-name invocation-name invocation-directory))
     " -Q --fg-daemon=omacs-sched --init-directory "
     (omacs-sched--unit-word (expand-file-name "emacs" (omacs-sched-store-state-directory)) t)
     " -l " (omacs-sched--unit-word (omacs-sched-daemon-init-file) t) "\n"
     (when client
       (concat "ExecStop=" (omacs-sched--unit-word (concat "-" client))
               " --alternate-editor=false --timeout=15 --socket-name=%t/emacs/omacs-sched --eval "
               (omacs-sched--unit-word "(omacs-sched-daemon-shutdown)" t) "\n"))
     "Environment=" (omacs-sched--unit-word (concat "PATH=" (getenv "PATH"))) "\n"
     "UnsetEnvironment=DISPLAY WAYLAND_DISPLAY\nUMask=0077\n"
     "Restart=always\nRestartSec=2s\nRestartPreventExitStatus=3\nSuccessExitStatus=15\n"
     "KillMode=mixed\nTimeoutStopSec=20s\nOOMPolicy=continue\n\n"
     "[Install]\nWantedBy=default.target\n")))

(defun omacs-sched--daemon-directory ()
  "Return the real source directory of the daemon, or nil if missing."
  (when-let* ((file (locate-file "omacs-sched-daemon.el" load-path)))
    (file-name-directory (file-truename file))))

(defun omacs-sched--omp-executable ()
  "Resolve the configured omp program to an absolute executable path."
  (let* ((program (or omacs-sched-omp-program (progn (require 'omacs) omacs-omp-program)))
         (path (if (file-name-directory program)
                   (expand-file-name program)
                 (executable-find program))))
    (unless (and path (file-executable-p path) (not (file-directory-p path)))
      (user-error "Cannot find executable omp program: %s" program))
    (expand-file-name path)))

(defun omacs-sched-daemon-init-text ()
  "Return the scheduler's generated init text for the current options."
  (let ((directory (or (omacs-sched--daemon-directory)
                       (user-error "Cannot find omacs-sched-daemon.el")))
        (print-length nil)
        (print-level nil)
        (print-quoted t)
        (print-escape-newlines t))
    (concat
     ;; Emacs 31 warns about a loaded file that lacks the cookie, at every start.
     ";;; daemon-init.el --- Generated by omacs-sched-install-service  -*- lexical-binding: t; -*-\n"
     "(setq native-comp-jit-compilation nil)\n"
     (prin1-to-string `(add-to-list 'load-path ,directory)) "\n"
     (mapconcat (lambda (option)
                  (let ((value (if (eq option 'omacs-sched-omp-program)
                                   (omacs-sched--omp-executable)
                                 (symbol-value option))))
                    (prin1-to-string `(setq ,option ',value))))
                omacs-sched-daemon-options "\n")
     "\n(require 'omacs-sched-daemon)\n(omacs-sched-daemon-main)\n")))

(defun omacs-sched--systemctl (&rest arguments)
  "Call systemctl with ARGUMENTS, returning its exit code and output."
  (with-temp-buffer
    (setq default-directory temporary-file-directory)
    (let ((status (apply #'call-process omacs-sched-systemctl-program nil '(t t) nil
                         "--user" arguments)))
      (cons status (string-trim (buffer-string))))))

(defun omacs-sched--systemctl-check (&rest arguments)
  "Call systemctl with ARGUMENTS and report a failure with its output."
  (pcase-let ((`(,status . ,output) (apply #'omacs-sched--systemctl arguments)))
    (unless (eql status 0)
      (user-error "Failed: systemctl --user %s: %s" (string-join arguments " ")
                  (if (string-empty-p output) status output)))))

(defun omacs-sched--service-active-p ()
  "Return non-nil if the scheduler's systemd user service is active."
  (eql (car (omacs-sched--systemctl "is-active" "omacs-sched")) 0))

;;;###autoload
(defun omacs-sched-install-service ()
  "Install and start the scheduling service with this Emacs's settings."
  (interactive)
  (let ((init (omacs-sched-daemon-init-text))
        (unit (omacs-sched-unit-text))
        (unit-file (omacs-sched-unit-file))
        (state (omacs-sched-store-state-directory)))
    (make-directory (omacs-sched-store-directory) t)
    (with-file-modes #o700 (make-directory state t))
    (with-temp-file (omacs-sched-daemon-init-file) (insert init))
    (make-directory (file-name-directory unit-file) t)
    (with-temp-file unit-file (insert unit))
    (omacs-sched--systemctl-check "daemon-reload")
    (omacs-sched--systemctl-check "enable" "omacs-sched")
    (omacs-sched--systemctl-check (if (omacs-sched--service-active-p) "restart" "start") "omacs-sched")
    (message "Installed and started the omacs scheduler")))

;;;###autoload
(defun omacs-sched-restart-daemon ()
  "Restart the scheduling service after confirming any interruption."
  (interactive)
  (let* ((heartbeat (omacs-sched-store-read-heartbeat))
         (count (length (plist-get heartbeat :running))))
    (when (or (zerop count)
              (eq (omacs-sched-store-heartbeat-status heartbeat) 'down)
              (yes-or-no-p (format "Restart the scheduler and interrupt %d %s? " count
                                   (if (= count 1) "run" "runs"))))
      (omacs-sched--systemctl-check "restart" "omacs-sched")
      (message "Restarted the omacs scheduler"))))

(defun omacs-sched--doctor-service ()
  "Report whether the installed systemd service is active."
  (condition-case err
      (if (omacs-sched--service-active-p)
          '(ok . "Scheduler service is installed and active")
        (cons 'warn (concat "Scheduler service is stopped; start with " omacs-sched--start-command)))
    (file-error (cons 'error (error-message-string err)))))

(defun omacs-sched--doctor-not-installed ()
  "Report optional setup, warning only when task definitions exist."
  (let ((count (length (omacs-sched-store-tasks))))
    (if (zerop count)
        '(info . "Scheduled tasks are not set up; M-x omacs-sched-install-service installs the service")
      (cons 'warn (format "%d scheduled task %s but no running scheduler; run M-x omacs-sched-install-service"
                          count (if (= count 1) "definition" "definitions"))))))

(defun omacs-sched--doctor-init ()
  "Report whether the generated daemon init file matches the current options."
  (let ((file (omacs-sched-daemon-init-file)))
    (condition-case err
        (cond
         ((not (file-readable-p file))
          '(error . "Daemon init file missing or unreadable; run M-x omacs-sched-install-service"))
         ((equal (omacs-sched-daemon-init-text)
                 (with-temp-buffer (insert-file-contents file) (buffer-string)))
          '(ok . "Daemon init file matches current options"))
         (t '(warn . "Daemon init file does not match current options; run M-x omacs-sched-install-service")))
      (error (cons 'error (error-message-string err))))))

(defun omacs-sched--doctor-source (heartbeat)
  "Report source files edited after the daemon in HEARTBEAT started."
  (when-let* ((started (plist-get heartbeat :started))
              (directory (omacs-sched--daemon-directory)))
    (cl-loop for part in '("time" "store" "run" "daemon")
             for name = (format "omacs-sched-%s.el" part)
             for attributes = (file-attributes (expand-file-name name directory))
             when (and attributes (< started (float-time (file-attribute-modification-time attributes))))
             collect (cons 'warn (format "%s changed since daemon start; restart the scheduler" name)))))

(defun omacs-sched--doctor-store ()
  "Report store files on the Org agenda, orphaned runs and the reserved preset."
  (let* ((directory (omacs-sched-store-directory))
         (preset (expand-file-name "presets/default.org" directory)))
    (append
     (cl-loop for file in (org-agenda-files t)
              when (file-in-directory-p file directory)
              collect (cons 'warn (format "Store file is read by the Org agenda: %s" file)))
     (cl-loop for id in (omacs-sched-store-orphan-run-directories)
              collect (cons 'info (format "Run directory has no task definition: %s" id)))
     (when (file-exists-p preset)
       '((warn . "presets/default.org is ignored; default uses the user's omp settings"))))))

(defun omacs-sched--doctor-daemon (installed heartbeat status)
  "Report on the daemon using INSTALLED, HEARTBEAT and its STATUS."
  (cond
   (installed
    (let ((service (omacs-sched--doctor-service)))
      (append
       (list service)
       (pcase status
         ('up '((ok . "Scheduler heartbeat is fresh")))
         ;; A stopped service already says that no scheduler runs.
         ('down (when (eq (car service) 'ok)
                  (list (cons 'warn omacs-sched--no-daemon))))
         ('stalled (list (cons 'warn (format "Scheduler not responding since %s"
                                             (format-time-string "%H:%M" (plist-get heartbeat :tick)))))))
       (list (if-let* ((client (omacs-sched--emacsclient)))
                 (cons 'ok (format "Found emacsclient: %s" client))
               '(error . "Cannot find this Emacs installation's emacsclient"))
             (omacs-sched--doctor-init))
       (when (memq status '(up stalled)) (omacs-sched--doctor-source heartbeat)))))
   ((eq status 'up)
    (append '((ok . "Scheduler is running under another supervisor"))
            ;; A different supervisor need not use our generated init file.
            (when (file-exists-p (omacs-sched-daemon-init-file))
              (list (omacs-sched--doctor-init)))
            (omacs-sched--doctor-source heartbeat)))
   (t (list (omacs-sched--doctor-not-installed)))))

;;;###autoload
(defun omacs-sched-doctor ()
  "Return scheduler findings as (LEVEL . MESSAGE) pairs, or display them."
  (interactive)
  (let* ((heartbeat (omacs-sched-store-read-heartbeat))
         (status (omacs-sched-store-heartbeat-status heartbeat))
         (installed (file-exists-p (omacs-sched-unit-file)))
         (findings (append (omacs-sched--doctor-daemon installed heartbeat status)
                           (omacs-sched--doctor-store))))
    (when (called-interactively-p 'interactive)
      (with-help-window "*omacs-sched doctor*"
        (dolist (finding findings)
          (princ (format "%s: %s\n" (car finding) (cdr finding))))))
    findings))

(provide 'omacs-sched)
;;; omacs-sched.el ends here
