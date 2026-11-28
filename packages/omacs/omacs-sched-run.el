;;; omacs-sched-run.el --- Run one scheduled omp task  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Antoine Tremblay
;; SPDX-License-Identifier: GPL-3.0-or-later

;; This file is free software: you can redistribute it and/or modify it
;; under the terms of the GNU General Public License as published by the
;; Free Software Foundation, either version 3 of the License, or (at your
;; option) any later version.
;;
;; This file is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU
;; General Public License for more details.
;; You should have received a copy of the GNU General Public License
;; along with this file.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Run an unattended omp process and write its live and final Org file.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'subr-x)
(require 'omacs-sched-store)

(defvar omacs-sched-run-deadline-grace 60
  "Seconds after the task's limit before the daemon interrupts omp.")

(defvar omacs-sched-run-kill-delay 10
  "Seconds from an interrupt to killing the omp process group.")

(defvar omacs-sched-run-sessions-directory "~/.omp/agent/sessions/"
  "Directory in which omp keeps conversation sessions.")

(defconst omacs-sched-run--usage-fields
  '(("TOKENS" . "totalTokens")
    ("TOKENS_IN" . "input")
    ("TOKENS_OUT" . "output")
    ("TOKENS_CACHE_READ" . "cacheRead")
    ("TOKENS_CACHE_WRITE" . "cacheWrite")
    ("COST" . "cost"))
  "Map run header fields to the usage fields in an omp message.")

(cl-defstruct omacs-sched-run
  task task-id id file trigger slot started process status
  title header on-end finishing write-error
  rx stderr-pipe stderr stderr-complete
  flush-timer deadline-timer kill-timer
  aborted stopping deadline terminal stop-reason used-model session-id
  error start-error cost-notice
  pending partial items
  (usage (make-vector (length omacs-sched-run--usage-fields) nil))
  (tool-calls 0) (denied 0))

(defun omacs-sched-run-live-p (run)
  "Return non-nil while RUN has not finished."
  (equal (omacs-sched-run-status run) "running"))

(defun omacs-sched-run-command (task state-directory)
  "Build the omp command for TASK using files in STATE-DIRECTORY."
  (append (list (or omacs-sched-omp-program "omp")
                "-p" "--mode" "json" "--wait-async"
                "--cwd" (expand-file-name (omacs-sched-task-directory task))
                "--approval-mode" (omacs-sched-task-approval task)
                "--max-time" (omacs-sched-task-max-time-text task)
                "--max-cost" (omacs-sched-task-max-cost task)
                "--no-title"
                "--append-system-prompt"
                (expand-file-name "instructions.txt" state-directory))
          (when-let* ((tools (omacs-sched-task-tools task)))
            (list "--tools" tools))
          omacs-sched-omp-extra-args
          (omacs-sched-task-args task)
          (when (omacs-sched-task-roles task)
            (list "--config" (expand-file-name "roles.yml" state-directory)))
          (list "--model" (omacs-sched-task-main-model task))))

(cl-defun omacs-sched-run-derive-status
    (&key exit signal terminal stop aborted stopping deadline elapsed max-time)
  "Derive the outcome from EXIT or SIGNAL and TERMINAL and STOP evidence.
ABORTED, STOPPING and DEADLINE indicate the daemon's interventions.
ELAPSED and MAX-TIME are in seconds."
  (cond
   ((and (not signal) (eql exit 0) (eq terminal t) (equal stop "stop")) "ok")
   (aborted "aborted")
   (stopping "interrupted")
   ((and (not signal) (eql exit 3)) "budget")
   ((or deadline (and elapsed max-time (>= elapsed max-time))) "timeout")
   (t "failed")))

(defun omacs-sched-run--first-line (text &optional limit)
  "Return the first line of string TEXT, up to LIMIT characters."
  (when (stringp text)
    (let* ((length (length text))
           (end (or (string-match "[\r\n]" text) length)))
      (substring text 0 (if limit (min end limit) end)))))

(defun omacs-sched-run--start-header (task trigger slot started)
  "Build the initial header for TASK, TRIGGER, SLOT and STARTED."
  (let ((preset (omacs-sched-task-preset task))
        (roles (omacs-sched-task-roles task)))
    `(("TASK" . ,(omacs-sched-task-id task))
      ("STATUS" . "running")
      ("TRIGGER" . ,(symbol-name trigger))
      ("SLOT" . ,(and slot (omacs-sched-store-iso slot)))
      ("HOST" . ,omacs-sched-host)
      ("PID" . ,(number-to-string (emacs-pid)))
      ("BOOT" . ,(omacs-sched-store-boot-id))
      ("STARTED" . ,(omacs-sched-store-iso started))
      ("DIRECTORY" . ,(expand-file-name (omacs-sched-task-directory task)))
      ("MODEL" . ,(omacs-sched-task-main-model task))
      ("PRESET" . ,(unless (equal preset "default") preset))
      ("ROLES" . ,(when roles
                    (mapconcat (lambda (role)
                                 (concat (car role) "=" (cdr role)))
                               roles " "))))))

(defun omacs-sched-run--write-instructions (task state-directory)
  "Save the instruction and any roles of TASK under STATE-DIRECTORY."
  (when (string-blank-p omacs-sched-instructions)
    (error "Instructions are blank"))
  (with-file-modes #o700
    (make-directory state-directory t))
  (let ((coding-system-for-write 'utf-8-unix)
        (instruction-file (expand-file-name "instructions.txt" state-directory))
        (roles (omacs-sched-task-roles task)))
    (with-file-modes #o600
      (write-region omacs-sched-instructions nil instruction-file nil 'silent)
      (unless (file-readable-p instruction-file)
        (error "Cannot read instructions: %s" instruction-file))
      (when roles
        (let ((models (make-hash-table :test #'equal)))
          (dolist (role roles)
            (puthash (car role) (cdr role) models))
          (write-region (json-serialize `(:modelRoles ,models)) nil
                        (expand-file-name "roles.yml" state-directory)
                        nil 'silent))))))

(defun omacs-sched-run--json (end)
  "Parse an object from point to END, or return nil for other text."
  (save-excursion
    (save-restriction
      (narrow-to-region (point) end)
      (skip-chars-forward " \t\r")
      (when (eq (char-after) ?{)
        (condition-case nil
            (let ((value (json-parse-buffer :object-type 'hash-table :array-type 'list
                                            :null-object nil :false-object nil)))
              (skip-chars-forward " \t\r")
              (when (eobp) value))
          (json-error nil))))))

(defun omacs-sched-run--get (key object)
  "Read KEY from a decoded JSON OBJECT if it is an object."
  (and (hash-table-p object) (gethash key object)))

(defun omacs-sched-run--message-text (message)
  "Join the text blocks of MESSAGE, ignoring other blocks."
  (let ((content (omacs-sched-run--get "content" message)))
    (when (listp content)
      (mapconcat (lambda (block)
                   (when (equal (omacs-sched-run--get "type" block) "text")
                     (let ((text (gethash "text" block)))
                       (and (stringp text) text))))
                 content ""))))

(defun omacs-sched-run--add-usage (totals usage)
  "Accumulate the known numbers of USAGE in TOTALS."
  (when (hash-table-p usage)
    (cl-loop for (header . key) in omacs-sched-run--usage-fields
             for index from 0
             for value = (if (equal header "COST")
                             (omacs-sched-run--get "total" (gethash key usage))
                           (gethash key usage))
             when (numberp value)
             do (aset totals index (+ value (or (aref totals index) 0))))))

(defun omacs-sched-run--delta (run event)
  "Collect the assistant text delta in EVENT for RUN."
  (when (equal (omacs-sched-run--get "type" event) "text_delta")
    (let ((text (gethash "delta" event)))
      (when (and (stringp text) (not (string-empty-p text)))
        (push text (omacs-sched-run-partial run))
        (push text (omacs-sched-run-pending run))))))

(defun omacs-sched-run--message-end (run message)
  "Record the authoritative assistant MESSAGE in RUN."
  (when (equal (omacs-sched-run--get "role" message) "assistant")
    (let ((text (omacs-sched-run--message-text message))
          (provider (gethash "provider" message))
          (model (gethash "model" message))
          (stop (gethash "stopReason" message))
          (partial (omacs-sched-run-partial run)))
      (setf (omacs-sched-run-stop-reason run) (and (stringp stop) stop)
            (omacs-sched-run-error run)
            (omacs-sched-run--first-line (gethash "errorMessage" message) 160)
            (omacs-sched-run-partial run) nil)
      (when (and (stringp provider) (stringp model))
        (setf (omacs-sched-run-used-model run) (concat provider "/" model)))
      (omacs-sched-run--add-usage (omacs-sched-run-usage run)
                                 (gethash "usage" message))
      (when (and text (or (not (string-empty-p text)) (equal stop "stop")))
        (push (list :kind 'message :time (omacs-sched-now) :text text)
              (omacs-sched-run-items run)))
      (when (and (not partial) text (not (string-empty-p text)))
        (push text (omacs-sched-run-pending run)))
      (when (or partial (and text (not (string-empty-p text))))
        (push "\n\n" (omacs-sched-run-pending run))))))

(defun omacs-sched-run--tool-start (run frame)
  "Record the start of the tool call in FRAME for RUN."
  (let* ((name (gethash "toolName" frame))
         (args (gethash "args" frame))
         (detail (or (omacs-sched-run--get "command" args)
                     (omacs-sched-run--get "path" args))))
    (when (stringp name)
      (let* ((time (omacs-sched-now))
             (text (string-join (delq nil (list (omacs-sched-run--first-line name)
                                                (omacs-sched-run--first-line detail)))
                                " ")))
        (cl-incf (omacs-sched-run-tool-calls run))
        (push (list :kind 'tool :time time :text text) (omacs-sched-run-items run))
        (push (omacs-sched-store-trail-line time text) (omacs-sched-run-pending run))))))

(defun omacs-sched-run--tool-end (run frame)
  "Count an unattended approval refusal in FRAME for RUN."
  (when (eq (gethash "isError" frame) t)
    (let ((text (omacs-sched-run--message-text (gethash "result" frame)))
          (case-fold-search nil))
      (when (and text (string-match-p "\\`Tool \"[^\"]+\" requires approval\\_>" text))
        (cl-incf (omacs-sched-run-denied run))))))

(defun omacs-sched-run--notice (run frame)
  "Log notice FRAME for RUN and remember a cost gate error."
  (let ((source (omacs-sched-run--first-line (gethash "source" frame) 80))
        (text (omacs-sched-run--first-line (gethash "message" frame) 160)))
    (when (equal source "cost-gate")
      (setf (omacs-sched-run-cost-notice run) text))
    (when text
      (omacs-sched-log "%s: omp notice%s: %s" (omacs-sched-run-id run)
                       (if source (concat " (" source ")") "") text))))

(defun omacs-sched-run--line (run end)
  "Apply the omp output between point and END to RUN."
  (condition-case err
      (when-let* ((frame (omacs-sched-run--json end)))
        (pcase (gethash "type" frame)
          ("session"
           (when-let* ((id (gethash "id" frame)) ((stringp id)))
             (setf (omacs-sched-run-session-id run) id)))
          ("message_update"
           (omacs-sched-run--delta run (gethash "assistantMessageEvent" frame)))
          ("message_end" (omacs-sched-run--message-end run (gethash "message" frame)))
          ("tool_execution_start" (omacs-sched-run--tool-start run frame))
          ("tool_execution_end" (omacs-sched-run--tool-end run frame))
          ("notice" (omacs-sched-run--notice run frame))
          ("agent_end"
           (when (eq (gethash "isTerminal" frame) t)
             (setf (omacs-sched-run-terminal run) t)))))
    (error (omacs-sched-log "%s: omp frame handler: %s"
                            (omacs-sched-run-id run) (car err)))))

(defun omacs-sched-run--filter (run chunk)
  "Process the complete lines received in CHUNK for RUN."
  (when (and (omacs-sched-run-live-p run) (buffer-live-p (omacs-sched-run-rx run)))
    (with-current-buffer (omacs-sched-run-rx run)
      (let ((start (point-min))
            (old-end (point-max)))
        (goto-char old-end)
        (insert chunk)
        (goto-char old-end)
        (while (search-forward "\n" nil t)
          (let ((end (point)))
            (save-excursion
              (goto-char start)
              (omacs-sched-run--line run (1- end)))
            (setq start end)))
        (delete-region (point-min) start)))))

(defun omacs-sched-run--stderr (run chunk)
  "Collect only the bounded first line of stderr CHUNK for RUN."
  (unless (omacs-sched-run-stderr-complete run)
    (let* ((before (omacs-sched-run-stderr run))
           (left (- 160 (length before)))
           (line (omacs-sched-run--first-line chunk left)))
      (setf (omacs-sched-run-stderr run) (concat before line)
            (omacs-sched-run-stderr-complete run)
            (or (>= (length line) left) (< (length line) (length chunk)))))))

(defun omacs-sched-run--flush (run)
  "Append newly gathered text of RUN to its live file."
  (when (and (not (omacs-sched-run-finishing run)) (omacs-sched-run-pending run))
    (let ((pending (omacs-sched-run-pending run)))
      (setf (omacs-sched-run-pending run) nil)
      (condition-case err
          (omacs-sched-store-append-run (omacs-sched-run-file run)
                                       (string-join (nreverse pending)))
        (error (omacs-sched-log "%s: append run: %s" (omacs-sched-run-id run)
                                (error-message-string err)))))))

(defun omacs-sched-run--session-file (run)
  "Find the file for the session id reported by RUN."
  (let ((root (expand-file-name omacs-sched-run-sessions-directory))
        (id (omacs-sched-run-session-id run)))
    (when (and id (file-directory-p root))
      (let ((suffix (concat "_" (regexp-quote id) "\\.jsonl\\'")))
        ;; omp places sessions one level down, by working directory.
        (or (cl-find-if #'file-regular-p (directory-files root t suffix t))
            (cl-loop for directory in (directory-files root t directory-files-no-dot-files-regexp t)
                     when (file-directory-p directory)
                     thereis (cl-find-if #'file-regular-p (directory-files directory t suffix t))))))))

(defun omacs-sched-run--session-usage-file (file totals)
  "Accumulate assistant and helper usage from FILE in TOTALS."
  (with-temp-buffer
    (let ((coding-system-for-read 'utf-8-unix))
      (insert-file-contents file))
    (while (not (eobp))
      (when-let* ((entry (omacs-sched-run--json (line-end-position))))
        (pcase (gethash "type" entry)
          ("message"
           (let ((message (gethash "message" entry)))
             (when (equal (omacs-sched-run--get "role" message) "assistant")
               (omacs-sched-run--add-usage totals (gethash "usage" message)))))
          ("model_usage" (omacs-sched-run--add-usage totals (gethash "usage" entry)))))
      (forward-line 1))))

(defun omacs-sched-run--session-usage (file)
  "Sum usage from session FILE and its sub-agent and advisor files."
  (let ((totals (make-vector (length omacs-sched-run--usage-fields) nil))
        (siblings (file-name-sans-extension file)))
    (omacs-sched-run--session-usage-file file totals)
    (when (and (not (file-symlink-p siblings)) (file-directory-p siblings))
      (dolist (child (directory-files-recursively siblings "\\.jsonl\\'"))
        (when (and (not (file-symlink-p child)) (file-regular-p child))
          (omacs-sched-run--session-usage-file child totals))))
    totals))

(defun omacs-sched-run--usage-header (totals)
  "Format the known entries of TOTALS as run properties."
  (cl-loop for (header . _key) in omacs-sched-run--usage-fields
           for value across totals
           when value
           collect (cons header (if (equal header "COST")
                                    (format "%.4f" value)
                                  (number-to-string value)))))

(defun omacs-sched-run--outcome-error (run status exit signal)
  "Return RUN's first error line for STATUS, EXIT or SIGNAL."
  (cond
   ((equal status "budget") (omacs-sched-run-cost-notice run))
   ((equal status "failed")
    (cond
     ((omacs-sched-run-start-error run))
     ((equal (omacs-sched-run-stop-reason run) "length") "Answer cut at the output limit")
     ((and (omacs-sched-run-error run)
           (not (string-blank-p (omacs-sched-run-error run))))
      (omacs-sched-run-error run))
     ((and (or signal (and exit (not (zerop exit))))
           (omacs-sched-run-stderr run)
           (not (string-blank-p (omacs-sched-run-stderr run))))
      (omacs-sched-run-stderr run))
     (signal (format "omp killed by signal %d" signal))
     ((and exit (not (zerop exit))) (format "omp exited with status %d" exit))
     (t "No final answer")))))

(defun omacs-sched-run--final-header (run status exit signal ended elapsed session totals)
  "Build RUN's final properties for STATUS, EXIT, SIGNAL, ENDED and ELAPSED.
SESSION names the omp session file, if known, and TOTALS has the usage."
  (append (omacs-sched-run-header run)
          `(("RUN" . ,(omacs-sched-run-id run))
            ("ENDED" . ,(omacs-sched-store-iso ended))
            ("DURATION" . ,(number-to-string (floor elapsed)))
            ("USED_MODEL" . ,(omacs-sched-run-used-model run))
            ("EXIT" . ,(cond (signal (format "signal %d" signal))
                             (exit (number-to-string exit))))
            ("STOP" . ,(omacs-sched-run-stop-reason run))
            ("ERROR" . ,(omacs-sched-run--outcome-error run status exit signal))
            ("TOOL_CALLS" . ,(number-to-string (omacs-sched-run-tool-calls run)))
            ("DENIED" . ,(number-to-string (omacs-sched-run-denied run)))
            ("SESSION" . ,session))
          (omacs-sched-run--usage-header totals)))

(defun omacs-sched-run--drain (run)
  "Read available data from RUN's pipes, unless stopped, and parse buffered data."
  (unless (omacs-sched-run-stopping run)
    (when-let* ((process (omacs-sched-run-process run)))
      (while (accept-process-output process 0 nil 1)))
    (when-let* ((pipe (omacs-sched-run-stderr-pipe run)))
      (while (and (not (omacs-sched-run-stderr-complete run))
                  (accept-process-output pipe 0 nil 1)))))
  (when (buffer-live-p (omacs-sched-run-rx run))
    (with-current-buffer (omacs-sched-run-rx run)
      (goto-char (point-min))
      (unless (eobp)
        (omacs-sched-run--line run (point-max))))))

(defun omacs-sched-run--notify (run callback)
  "Call CALLBACK with the outcome of RUN and its final write."
  (condition-case err
      (funcall callback run)
    (error (omacs-sched-log "%s: run completion callback: %s"
                            (omacs-sched-run-id run) (error-message-string err)))))

(defun omacs-sched-run--finish (run exit signal)
  "Finalize RUN whose process ended with EXIT or SIGNAL."
  (when (and (omacs-sched-run-live-p run) (not (omacs-sched-run-finishing run)))
    (setf (omacs-sched-run-finishing run) t)
    (dolist (timer (list (omacs-sched-run-flush-timer run)
                         (omacs-sched-run-deadline-timer run)
                         (omacs-sched-run-kill-timer run)))
      (when timer (cancel-timer timer)))
    (let ((status "failed"))
      (unwind-protect
          (condition-case err
              (let* ((ended (omacs-sched-now))
                     (elapsed (max 0 (- ended (omacs-sched-run-started run))))
                     session totals)
                (omacs-sched-run--drain run)
                (unless (omacs-sched-run-start-error run)
                  (setq status
                        (omacs-sched-run-derive-status
                         :exit exit :signal signal
                         :terminal (omacs-sched-run-terminal run)
                         :stop (omacs-sched-run-stop-reason run)
                         :aborted (omacs-sched-run-aborted run)
                         :stopping (omacs-sched-run-stopping run)
                         :deadline (omacs-sched-run-deadline run)
                         :elapsed elapsed
                         :max-time (omacs-sched-task-max-time (omacs-sched-run-task run)))))
                (condition-case err
                    (setq session (omacs-sched-run--session-file run)
                          totals (and session (omacs-sched-run--session-usage session)))
                  (file-error (omacs-sched-log "%s: read session: %s"
                                               (omacs-sched-run-id run)
                                               (error-message-string err))))
                (unless (equal status "ok")
                  (when-let* ((partial (omacs-sched-run-partial run)))
                    (push (list :kind 'message :time ended :text (string-join (nreverse partial)))
                          (omacs-sched-run-items run))))
                (let ((header (omacs-sched-run--final-header
                               run status exit signal ended elapsed session
                               (or totals (omacs-sched-run-usage run)))))
                  (omacs-sched-store-replace-run
                   (omacs-sched-run-file run)
                   (omacs-sched-store-final-text header (omacs-sched-run-title run) status
                                                 (nreverse (omacs-sched-run-items run))))))
            (error
             (setf (omacs-sched-run-write-error run) (error-message-string err))
             (omacs-sched-log "%s: finalize run: %s" (omacs-sched-run-id run)
                              (omacs-sched-run-write-error run))))
        (when (omacs-sched-run-stderr-pipe run)
          (delete-process (omacs-sched-run-stderr-pipe run)))
        (when (buffer-live-p (omacs-sched-run-rx run))
          (kill-buffer (omacs-sched-run-rx run)))
        (setf (omacs-sched-run-pending run) nil
              (omacs-sched-run-partial run) nil
              (omacs-sched-run-items run) nil
              (omacs-sched-run-status run) status))
      (when-let* ((callback (omacs-sched-run-on-end run)))
        (setf (omacs-sched-run-on-end run) nil)
        (omacs-sched-run--notify run callback)))))

(defun omacs-sched-run--sentinel (run process)
  "Finish RUN when its PROCESS exits or is killed by a signal."
  (pcase (process-status process)
    ('exit (omacs-sched-run--finish run (process-exit-status process) nil))
    ('signal (omacs-sched-run--finish run nil (process-exit-status process)))))

(defun omacs-sched-run--signal (run send)
  "Apply SEND to the live process group of RUN, returning non-nil on success."
  (let ((process (omacs-sched-run-process run)))
    (when (and (omacs-sched-run-live-p run) (not (omacs-sched-run-finishing run))
               process (process-live-p process))
      (condition-case err
          (progn
            (funcall send process)
            t)
        (error (omacs-sched-log "%s: signal run: %s" (omacs-sched-run-id run)
                                (error-message-string err))
               nil)))))

(defun omacs-sched-run--kill (run)
  "Kill the process group of RUN if it is still running."
  (omacs-sched-run--signal run #'kill-process))

(defun omacs-sched-run--escalate (run)
  "Schedule a group kill for RUN after its interrupt grace period."
  (unless (omacs-sched-run-kill-timer run)
    (setf (omacs-sched-run-kill-timer run)
          (run-at-time omacs-sched-run-kill-delay nil #'omacs-sched-run--kill run))))

(defun omacs-sched-run--deadline (run)
  "Enforce the daemon's deadline for RUN."
  (when (omacs-sched-run--signal run #'interrupt-process)
    (setf (omacs-sched-run-deadline run) t)
    (omacs-sched-run--escalate run)))

(defun omacs-sched-run-abort (run)
  "Interrupt the process group of RUN and schedule a kill if it persists."
  (when (omacs-sched-run--signal run #'interrupt-process)
    (setf (omacs-sched-run-aborted run) t)
    (omacs-sched-run--escalate run)
    t))

(defun omacs-sched-run-stop (run)
  "Stop reading RUN's pipes and interrupt its group for daemon shutdown."
  (when (omacs-sched-run-live-p run)
    (setf (omacs-sched-run-stopping run) t)
    ;; In a SIGTERM exit hook Emacs 30 can hang polling a dead child's pipes.
    (when-let* ((process (omacs-sched-run-process run)))
      (set-process-filter process t))
    (when-let* ((pipe (omacs-sched-run-stderr-pipe run)))
      (set-process-filter pipe t))
    (omacs-sched-run--signal run #'interrupt-process)))

(defun omacs-sched-run--process-ended-p (process)
  "Return non-nil if PROCESS has exited or cannot execute any more."
  (or (not process)
      (memq (process-status process) '(exit signal))
      ;; A SIGTERM exit hook runs with SIGCHLD blocked: Emacs cannot
      ;; reap the child or run its sentinel.
      (when-let* ((pid (process-id process)))
        (let ((attributes (process-attributes pid)))
          (or (not attributes)
              (equal (alist-get 'state attributes) "Z"))))))

(defun omacs-sched-run--wait-exit-statuses (runs)
  "Wait briefly for Emacs to learn how already-ended processes in RUNS exited."
  (let (pending)
    (dolist (run runs)
      (when-let* (((omacs-sched-run-live-p run))
                  ((not (omacs-sched-run-finishing run)))
                  (process (omacs-sched-run-process run))
                  ((eq (process-status process) 'run))
                  ((omacs-sched-run--process-ended-p process)))
        (push process pending)))
    (when pending
      ;; In the command loop SIGCHLD can still arrive, unlike in the exit hook.
      (let ((deadline (+ (float-time) 0.2))
            remaining)
        (while (and pending (> (setq remaining (- deadline (float-time))) 0))
          (if (eq (process-status (car pending)) 'run)
              (accept-process-output nil (min remaining 0.05))
            (pop pending)))))))

(defun omacs-sched-run-wait (runs seconds)
  "Allow RUNS up to SECONDS to end, then kill and finalize any still live."
  (let ((deadline (+ (float-time) seconds)))
    (while (and (< (float-time) deadline)
                (cl-some (lambda (run)
                           (and (omacs-sched-run-live-p run)
                                (not (omacs-sched-run-finishing run))
                                (not (omacs-sched-run--process-ended-p
                                      (omacs-sched-run-process run)))))
                         runs))
      (accept-process-output nil 0.05)))
  (omacs-sched-run--wait-exit-statuses runs)
  (dolist (run runs)
    (condition-case err
        (when (and (omacs-sched-run-live-p run) (not (omacs-sched-run-finishing run)))
          (setf (omacs-sched-run-stopping run) t)
          (let ((process (omacs-sched-run-process run)))
            (cond
             ((and process (memq (process-status process) '(exit signal)))
              (omacs-sched-run--sentinel run process))
             ((omacs-sched-run--process-ended-p process)
              ;; The child is gone, but Emacs does not know how it exited.
              (omacs-sched-run--finish run nil nil))
             (t
              (omacs-sched-run--kill run)
              ;; Do not wait again after the shutdown deadline.
              (if (memq (process-status process) '(exit signal))
                  (omacs-sched-run--sentinel run process)
                (omacs-sched-run--finish run nil 9))))))
      (error
       (ignore-errors
         (omacs-sched-log "%s: shutdown finalize: %s"
                          (omacs-sched-run-id run) (error-message-string err)))))))

(defun omacs-sched-run--make-process (run command)
  "Start the child of RUN with COMMAND and install event handlers."
  (condition-case err
      (make-process :name (concat "omacs-sched " (omacs-sched-run-id run))
                    :command command
                    :connection-type 'pipe :coding 'utf-8-unix :noquery t
                    :stderr (omacs-sched-run-stderr-pipe run)
                    :filter (lambda (_proc chunk) (omacs-sched-run--filter run chunk))
                    :sentinel (lambda (proc _event) (omacs-sched-run--sentinel run proc)))
    (file-error (error "Cannot start %s: %s" (car command) (error-message-string err)))))

(defun omacs-sched-run--launch (run)
  "Check the environment for RUN, then start omp with its prompt."
  (let* ((task (omacs-sched-run-task run))
         (directory (expand-file-name (omacs-sched-task-directory task)))
         (state (omacs-sched-store-run-state-directory (omacs-sched-run-task-id run)
                                                       (omacs-sched-run-id run)))
         (args-problem (omacs-sched-store-args-problem omacs-sched-omp-extra-args)))
    (unless (and (not (file-remote-p directory)) (file-directory-p directory))
      (error "DIRECTORY: not a local directory: %s" directory))
    (unless (omacs-sched-store-host-allowed-p task)
      (error "HOST: %s is not allowed" omacs-sched-host))
    (when args-problem
      (error "Extra omp arguments: %s" args-problem))
    (omacs-sched-run--write-instructions task state)
    (let ((default-directory (file-name-as-directory directory)))
      (setf (omacs-sched-run-rx run) (generate-new-buffer " *omacs-sched output*")
            (omacs-sched-run-stderr-pipe run)
            (make-pipe-process :name "omacs-sched stderr" :buffer nil
                               :coding 'utf-8-unix :noquery t :sentinel #'ignore
                               :filter (lambda (_pipe chunk) (omacs-sched-run--stderr run chunk)))
            (omacs-sched-run-process run)
            (omacs-sched-run--make-process run (omacs-sched-run-command task state))
            (omacs-sched-run-flush-timer run)
            (run-at-time omacs-sched-flush-interval omacs-sched-flush-interval
                         #'omacs-sched-run--flush run)
            (omacs-sched-run-deadline-timer run)
            (run-at-time (max 0 (- (+ (omacs-sched-run-started run)
                                      (omacs-sched-task-max-time task)
                                      omacs-sched-run-deadline-grace)
                                   (omacs-sched-now)))
                         nil #'omacs-sched-run--deadline run))
      (process-send-string (omacs-sched-run-process run) (omacs-sched-task-prompt task))
      (when (process-live-p (omacs-sched-run-process run))
        (process-send-eof (omacs-sched-run-process run))))))

(cl-defun omacs-sched-run-start (task &key (trigger 'manual) slot on-end)
  "Start TASK for TRIGGER and SLOT, or return nil if the slot is taken.
Record a failed run if omp cannot start.  Call ON-END once with the run
after attempting its final write, never before returning from this function.
If the write fails, the run's `omacs-sched-run-write-error' gives the reason."
  (let ((task-id (omacs-sched-task-id task)))
    (unless (and slot (omacs-sched-store-slot-taken-p task-id slot))
      (let* ((started (omacs-sched-now))
             (header (omacs-sched-run--start-header task trigger slot started))
             (title (format "%s · %s" (omacs-sched-task-title task)
                            (format-time-string "%Y-%m-%d %H:%M" (seconds-to-time started))))
             (created (omacs-sched-store-create-run task-id started header title))
             (run (make-omacs-sched-run
                   :task task :task-id task-id :id (plist-get created :id)
                   :file (plist-get created :file) :trigger trigger :slot slot
                   :title title :started started :header header :status "running")))
        (condition-case err
            (omacs-sched-run--launch run)
          (error
           (when (and (omacs-sched-run-live-p run) (not (omacs-sched-run-finishing run)))
             (let ((process (omacs-sched-run-process run)))
               (if (and process (memq (process-status process) '(exit signal)))
                   (omacs-sched-run--sentinel run process)
                 (setf (omacs-sched-run-start-error run)
                       (omacs-sched-run--first-line (error-message-string err) 160))
                 (omacs-sched-run--kill run)
                 (omacs-sched-run--finish run nil nil))))))
        (if (omacs-sched-run-live-p run)
            (setf (omacs-sched-run-on-end run) on-end)
          (when on-end
            (run-at-time 0 nil #'omacs-sched-run--notify run on-end)))
        run))))

(provide 'omacs-sched-run)
;;; omacs-sched-run.el ends here
