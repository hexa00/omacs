;;; omacs-test.el --- Shared omacs replay test helpers  -*- lexical-binding: t; -*-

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

;; `omacs-test-fixture-directory' holds replay fixtures and raw captures.
;; (omacs-test-with-session (SESSION FIXTURE &rest START-KEYWORDS) BODY...)
;; launches the stand-in in a fresh project, then closes both and cleans up.
;; It does not wait for startup, so tests can submit while starting; call
;; `omacs-test-ready-p' via `omacs-test-wait-until' to await admission.
;; Bind environment knobs before entering the macro to control fake-omp.
;; (omacs-test-with-replay (FIXTURE) BODY...) sets up the same environment
;; without starting a process, for tests exercising the lifecycle commands.
;; `omacs-test-received' reads the stand-in's argv and received frames;
;; `omacs-test-fixture-frames' reads the recorded frames in one direction.
;; `omacs-test-rewrite-fixture' adapts a scratch capture; use
;; `omacs-test-simulate-disk-effects' with copied handler tables to replay
;; recorded tool changes without executing model-provided commands.
;; `omacs-test-synthetic-fixture' writes a wire exchange without a capture.

;;; Code:

(require 'omacs)
(require 'omacs-session)
(require 'cl-lib)
(require 'ert)
(require 'filenotify)
(require 'json)
(require 'seq)
(require 'subr-x)

(defconst omacs-test--directory
  (file-name-directory (or load-file-name buffer-file-name)))
(defconst omacs-test-fixture-directory
  (expand-file-name "fixtures" omacs-test--directory)
  "Directory containing recorded and raw test fixtures.")
(defvar omacs-test-project-directory nil
  "Temporary project directory in the current replay test.")
(defvar omacs-test--received-file nil)

;; Callbacks that outlive a test's own let-binding of these (sentinels,
;; timers) must never reach the user's review store or state.
(defvar omacs-mr-directory)
(defvar omacs-mr-state-directory)
(defconst omacs-test--mr-root (make-temp-file "omacs-test-mr-" t))
(setq omacs-mr-directory (expand-file-name "reviews/" omacs-test--mr-root)
      omacs-mr-state-directory (expand-file-name "state/" omacs-test--mr-root))
(add-hook 'kill-emacs-hook
          (lambda () (delete-directory omacs-test--mr-root t)))

(defun omacs-test-wait-until (predicate &optional timeout)
  "Wait up to TIMEOUT seconds for PREDICATE and return its non-nil value.
TIMEOUT defaults to five seconds.  Return nil if the deadline expires."
  (let ((deadline (+ (float-time) (or timeout 5)))
        result)
    (while (and (not (setq result (funcall predicate))) (< (float-time) deadline))
      (accept-process-output nil (max 0 (min 0.025 (- deadline (float-time))))))
    result))

(defun omacs-test-check-scheduler-resources (body)
  "Run BODY, checking that it leaves the same file watches and scheduler timers."
  (cl-labels ((scheduler-timers ()
                (cl-remove-if-not
                 (lambda (timer)
                   (let ((function (timer--function timer)))
                     (and (symbolp function)
                          (string-prefix-p "omacs-sched-" (symbol-name function)))))
                 (append timer-list timer-idle-list))))
    (let ((watches (copy-hash-table file-notify-descriptors))
          (timers (scheduler-timers))
          completed)
      (unwind-protect
          (prog1 (funcall body)
            (setq completed t))
        (let* ((added-watches
                (cl-loop for descriptor being the hash-keys of file-notify-descriptors
                         unless (gethash descriptor watches) collect descriptor))
               (watch-directories
                (mapcar (lambda (descriptor)
                          (file-notify--watch-directory (gethash descriptor file-notify-descriptors)))
                        added-watches))
               (removed-directories
                (cl-loop for descriptor being the hash-keys of watches using (hash-value watch)
                         unless (gethash descriptor file-notify-descriptors)
                         collect (file-notify--watch-directory watch)))
               (current-timers (scheduler-timers))
               (added-timers (cl-set-difference current-timers timers :test #'eq))
               (removed-timers (cl-set-difference timers current-timers :test #'eq)))
          ;; Contain a leak so unrelated tests still run on Emacs 30.
          (dolist (descriptor added-watches)
            (ignore-errors (file-notify-rm-watch descriptor)))
          (when added-watches
            (setq added-timers
                  (cl-union added-timers
                            (cl-set-difference (scheduler-timers) timers :test #'eq)
                            :test #'eq)))
          (mapc #'cancel-timer added-timers)
          (when (and completed (or added-watches removed-directories added-timers removed-timers))
            (ert-fail (list "Scheduler test changed file watches or timers"
                            :added-watches watch-directories :removed-watches removed-directories
                            :added-timers (mapcar #'timer--function added-timers)
                            :removed-timers (mapcar #'timer--function removed-timers)))))))))

(defun omacs-test-ready-p (session)
  "Return non-nil when SESSION finished startup and can take input."
  (omacs-session-startup-ready session))

(defun omacs-test--cleanup-session (session)
  (when session
    (when (omacs-session-live-p session)
      (omacs-session-stop session)
      (unless (omacs-test-wait-until (lambda () (not (omacs-session-live-p session))) 5.5)
        (omacs-rpc-kill (omacs-session-rpc session))))))

(cl-defmacro omacs-test-with-replay ((fixture) &rest body)
  "Run BODY in a temporary project with fake omp replaying FIXTURE.
Stop sessions started in BODY and remove the project afterward."
  (declare (indent 1) (debug ((form) body)))
  (let ((scratch (make-symbol "scratch"))
        (existing (make-symbol "existing")))
    `(let* ((,scratch (make-temp-file "omacs-test-" t))
            (,existing (omacs-sessions t))
            (omacs-test-project-directory (file-name-as-directory (expand-file-name "project" ,scratch)))
            (omacs-test--received-file (expand-file-name "received.jsonl" ,scratch))
            (default-directory omacs-test-project-directory)
            (omacs-omp-program (expand-file-name "fake-omp" omacs-test--directory))
            (omacs-omp-extra-args nil)
            (omacs-auto-name-sessions nil)
            (omacs-idle-timeout nil)
            (process-environment (copy-sequence process-environment)))
       (unwind-protect
           (progn
             (make-directory default-directory)
             (setenv "OMACS_FAKE_FIXTURE" (expand-file-name ,fixture omacs-test-fixture-directory))
             (setenv "OMACS_FAKE_LOG" omacs-test--received-file)
             (setenv "OMACS_FAKE_EMACS" (expand-file-name invocation-name invocation-directory))
             ,@body)
         (unwind-protect
             (dolist (session (omacs-sessions t))
               (unless (memq session ,existing)
                 (omacs-test--cleanup-session session)
                 (omacs-session-forget session)))
           (delete-directory ,scratch t))))))

(cl-defmacro omacs-test-with-session ((session fixture &rest arguments) &rest body)
  "Run BODY with SESSION replaying FIXTURE in a temporary project.
Pass ARGUMENTS as keyword arguments to `omacs-session-start'."
  (declare (indent 1) (debug ((symbolp form &rest form) body)))
  `(omacs-test-with-replay (,fixture)
     (let ((,session (omacs-session-start default-directory ,@arguments)))
       ,@body)))

(defun omacs-test--read-lines (file)
  (when (file-readable-p file)
    (with-temp-buffer
      (insert-file-contents file)
      (let ((start (point-min)) records)
        (while (search-forward "\n" nil t)
          (push (json-parse-string (buffer-substring-no-properties start (1- (point)))
                                   :null-object nil :false-object nil)
                records)
          (setq start (point)))
        (nreverse records)))))

(defun omacs-test-received (&optional type)
  "Return the stand-in's received frames in order, limited to TYPE if non-nil.
Without TYPE the first entry holds the argv passed to the stand-in."
  (let ((frames (omacs-test--read-lines omacs-test--received-file)))
    (if type (cl-remove-if-not (lambda (frame) (equal (gethash "type" frame) type)) frames)
      frames)))

(defun omacs-test-fixture-frames (fixture direction)
  "Read FIXTURE's wire frames in DIRECTION (\"in\" or \"out\")."
  (let (frames)
    (dolist (entry (omacs-test--read-lines (expand-file-name fixture omacs-test-fixture-directory)))
      (when (equal (gethash "dir" entry) direction)
        (push (gethash "frame" entry) frames)))
    (nreverse frames)))

(defun omacs-test--json-text (object)
  (decode-coding-string
   (json-serialize object :null-object :null :false-object :false) 'utf-8-unix))

(defun omacs-test-synthetic-fixture (&rest frames)
  "Write and return a temporary replay of (DIRECTION FRAME &optional GATE) lists.
Prepend a recorded ready frame.  FRAME is a JSON value or serialized object.
Non-nil GATE requires a client command even for a normally on-demand type.
The caller deletes the file."
  (let ((file (make-temp-file "omacs-synthetic-" nil ".jsonl"))
        (ready (seq-find (lambda (frame) (equal (omacs-get frame "type") "ready"))
                         (omacs-test-fixture-frames "selftest-run.jsonl" "in")))
        (coding-system-for-write 'utf-8-unix))
    (with-temp-file file
      (dolist (entry (cons (list "in" ready) frames))
        (pcase-let ((`(,direction ,frame . ,rest) entry))
          (when (stringp frame)
            (setq frame (json-parse-string frame :null-object :null :false-object :false)))
          (insert (omacs-test--json-text
                   (append (list :t 0 :dir direction :frame frame)
                           (when (car rest) '(:gate t))))
                  "\n"))))
    file))

(defun omacs-test-rewrite-fixture (function)
  "Rewrite this replay's fixture in scratch using FUNCTION on each entry.
Return the new fixture path and set OMACS_FAKE_FIXTURE to use it."
  (let ((source (getenv "OMACS_FAKE_FIXTURE"))
        (coding-system-for-write 'utf-8-unix)
        (target (expand-file-name "../transformed.jsonl")))
    (with-temp-buffer
      (insert-file-contents source)
      (goto-char (point-min))
      (let ((start (point-min)) records)
        (while (search-forward "\n" nil t)
          (let ((record (json-parse-string (buffer-substring-no-properties start (1- (point)))
                                           :null-object :null :false-object :false)))
            (push (omacs-test--json-text (funcall function record)) records))
          (setq start (point)))
        (erase-buffer)
        (dolist (line (nreverse records))
          (insert line "\n"))
        (write-region nil nil target nil 'silent)))
    (setenv "OMACS_FAKE_FIXTURE" target)
    target))

(defun omacs-test-write-bytes (file bytes)
  "Replace FILE with literal BYTES as if a different process edited it."
  (let* ((path (file-truename file))
         (old (file-attribute-modification-time (file-attributes path)))
         (coding-system-for-write 'no-conversion)
         (temp (make-temp-file (expand-file-name ".omacs-replay-" (file-name-directory path)))))
    (unwind-protect
        (progn
          (write-region bytes nil temp nil 'silent)
          (when old (set-file-times temp (time-add old 2)))
          (rename-file temp path t))
      (when (file-exists-p temp) (delete-file temp)))))

(defun omacs-test--apply-recorded-edit (root detail)
  (let* ((file (expand-file-name (file-name-nondirectory (omacs-get detail "path")) root))
         (source (omacs-get detail "sourcePath"))
         (text (omacs-get detail "newText")))
    (when source
      (rename-file (expand-file-name (file-name-nondirectory source) root) file))
    (if (equal (omacs-get detail "op") "delete")
        (delete-file file)
      (when text (omacs-test-write-bytes file (encode-coding-string text 'utf-8-unix))))))

(defun omacs-test--apply-disk-effects (session frame results bash)
  (let ((result (gethash (omacs-get frame "toolCallId") results))
        (root (omacs-session-root session)))
    (when (and result (not (omacs-get result "isError")))
      (pcase (omacs-get frame "toolName")
        ("write"
         (let* ((args (omacs-get frame "args"))
                (file (expand-file-name (omacs-get args "path") root)))
           (omacs-test-write-bytes file (encode-coding-string (omacs-get args "content") 'utf-8-unix))))
        ("edit"
         (let ((details (omacs-get result "result" "details")))
           (seq-doseq (file (or (omacs-get details "perFileResults") (and details (list details))))
             (omacs-test--apply-recorded-edit root file))))
        ("bash" (when bash (funcall bash session frame)))))))

(defun omacs-test-simulate-disk-effects (fixture &optional bash)
  "Replay FIXTURE's observed write and edit changes on disk.
Optional BASH receives SESSION and FRAME for a successful shell call; no
captured command is executed.  Bind copies of the frame handler tables
so the replay observers stay local to this test."
  (let ((results (make-hash-table :test #'equal)))
    (dolist (frame (omacs-test-fixture-frames fixture "in"))
      (let ((event (or (omacs-get frame "payload" "event") frame)))
        (when (equal (omacs-get event "type") "tool_execution_end")
          (puthash (omacs-get event "toolCallId") event results))))
    (omacs-session-add-frame-handler
     "tool_execution_start" (lambda (session frame) (omacs-test--apply-disk-effects session frame results bash)))
    (omacs-session-add-subagent-frame-handler
     "tool_execution_start" (lambda (session _ frame) (omacs-test--apply-disk-effects session frame results bash)))))

(provide 'omacs-test)
;;; omacs-test.el ends here
