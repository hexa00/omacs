;;; omacs-sched-run-test.el --- Tests for scheduled omp runs  -*- lexical-binding: t; -*-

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

;; Exercise the headless runner with captured and synthetic print-mode output.

;;; Code:

(require 'ert)
(require 'omacs-sched-run)
(require 'omacs-test)

(defconst omacs-sched-run-test--directory
  (file-name-directory (or load-file-name buffer-file-name))
  "Directory containing the replay script and fixtures.")

(defvar omacs-sched-run-test--root)
(defvar omacs-sched-run-test--runs)

(defmacro omacs-sched-run-test--isolated (&rest body)
  "Execute BODY against temporary files and the print-mode stand-in."
  (declare (indent 0) (debug t))
  `(let* ((omacs-sched-run-test--root (make-temp-file "omacs-sched-run-test-" t))
          (omacs-sched-run-test--runs nil)
          (default-directory (file-name-as-directory omacs-sched-run-test--root))
          (omacs-sched-directory (expand-file-name "store/"))
          (omacs-sched-state-directory (expand-file-name "state/"))
          (omacs-sched-run-sessions-directory (expand-file-name "sessions/"))
          (omacs-sched-host "runner-host")
          (omacs-sched-omp-program (expand-file-name "fake-omp" omacs-sched-run-test--directory))
          (omacs-sched-omp-extra-args nil)
          (omacs-sched-flush-interval 0.02)
          (omacs-sched-run-deadline-grace 0.08)
          (omacs-sched-run-kill-delay 0.08)
          (omacs-sched-log-function #'ignore)
          (process-environment (copy-sequence process-environment)))
     (setenv "OMACS_FAKE_PRINT" nil)
     (setenv "OMACS_FAKE_PRINT_LOG" nil)
     (setenv "OMACS_FAKE_PRINT_SCALE" "0")
     (make-directory omacs-sched-directory)
     (omacs-test-check-scheduler-resources
      (lambda ()
        (unwind-protect
            (progn ,@body)
          (mapc #'omacs-sched-run-stop omacs-sched-run-test--runs)
          (omacs-sched-run-wait omacs-sched-run-test--runs 0.25)
          (delete-directory omacs-sched-run-test--root t))))))

(cl-defun omacs-sched-run-test--task
    (scenario &key (directory default-directory) (max-time 5) hosts roles tools args)
  "Build a task for SCENARIO, overriding DIRECTORY, MAX-TIME and HOSTS.
Use ROLES, TOOLS and ARGS when supplied."
  (make-omacs-sched-task :id "d0e8b627-9d13-411c-a6ab-ba7fc623a218"
                        :title "Report" :prompt "Prompt for café.\nSecond line.\n"
                        :main-model (concat "fake/" scenario) :preset "default"
                        :directory directory :approval "always-ask"
                        :max-time max-time :max-time-text (format "%ss" max-time)
                        :max-cost "0.25" :hosts hosts :roles roles :tools tools :args args))

(defun omacs-sched-run-test--start (task &rest args)
  "Start TASK with ARGS and register a run for cleanup."
  (when-let* ((run (apply #'omacs-sched-run-start task args)))
    (push run omacs-sched-run-test--runs)
    run))

(defun omacs-sched-run-test--file-text (file)
  "Read FILE as UTF-8 text."
  (with-temp-buffer
    (let ((coding-system-for-read 'utf-8-unix))
      (insert-file-contents file))
    (buffer-string)))

(defun omacs-sched-run-test--property (run key)
  "Read property KEY in the header of RUN."
  (omacs-sched-store-header-get
   (omacs-sched-store-read-header (omacs-sched-run-file run)) key))

(defun omacs-sched-run-test--until (condition &optional seconds)
  "Wait up to SECONDS for CONDITION to return non-nil."
  (let ((end (+ (float-time) (or seconds 3))))
    (while (and (not (funcall condition)) (< (float-time) end))
      (accept-process-output nil 0.01))
    (should (funcall condition))))

(defun omacs-sched-run-test--live-text (run text)
  "Wait for TEXT to appear in the file of RUN while it is running."
  (omacs-sched-run-test--until
   (lambda () (or (not (omacs-sched-run-live-p run))
                  (string-search text (omacs-sched-run-test--file-text
                                       (omacs-sched-run-file run))))))
  (should (equal (omacs-sched-run-test--property run "STATUS") "running"))
  (should-not (plist-get (omacs-sched-store-read-run (omacs-sched-run-file run)) :final)))

(defun omacs-sched-run-test--finish (run status)
  "Wait for RUN to finish with STATUS and return its final body."
  (omacs-sched-run-test--until (lambda () (not (omacs-sched-run-live-p run))))
  (let* ((file (omacs-sched-run-file run))
         (result (omacs-sched-store-read-run file)))
    (should (equal (omacs-sched-run-status run) status))
    (should-not (omacs-sched-run-write-error run))
    (should (equal (omacs-sched-store-header-get (plist-get result :header) "STATUS") status))
    (should (plist-get result :final))
    (should (string-suffix-p "\n\f\n" (omacs-sched-run-test--file-text file)))
    (plist-get result :body)))

(ert-deftest omacs-sched-run-test-status ()
  "Apply evidence and interventions in their required precedence."
  (dolist (case '(("ok" :exit 0 :terminal t :stop "stop" :aborted t :stopping t
                  :deadline t :elapsed 10 :max-time 1)
                 ("aborted" :exit 3 :aborted t :stopping t :deadline t)
                 ("interrupted" :exit 3 :stopping t :deadline t)
                 ("budget" :exit 3 :deadline t :elapsed 10 :max-time 1)
                 ("timeout" :exit 0 :terminal t :stop "toolUse" :elapsed 1 :max-time 1)
                 ("timeout" :exit 1 :deadline t :elapsed 0 :max-time 1)
                 ("failed" :exit 0 :terminal nil :stop "stop" :elapsed 0 :max-time 1)
                 ("failed" :exit 0 :terminal t :stop "length")
                 ("failed" :exit 0 :signal 9 :terminal t :stop "stop")
                 ("failed" :exit 3 :signal 3)
                 ("failed" :exit 130)
                 ("failed" :exit 1)))
    (ert-info ((format "Evidence: %S" (cdr case)))
      (should (equal (apply #'omacs-sched-run-derive-status (cdr case)) (car case))))))

(ert-deftest omacs-sched-run-test-command ()
  "Preserve argument order, including configs, attachments and the model."
  (let* ((default-directory "/work/")
         (state "/state/runs/task/run/")
         (task (omacs-sched-run-test--task "ok-tools:low" :directory "/with spaces"))
         (omacs-sched-omp-program nil)
         (omacs-sched-omp-extra-args nil)
         (base '("omp" "-p" "--mode" "json" "--wait-async"
                 "--cwd" "/with spaces" "--approval-mode" "always-ask"
                 "--max-time" "5s" "--max-cost" "0.25" "--no-title"
                 "--append-system-prompt" "/state/runs/task/run/instructions.txt")))
    (should (equal (omacs-sched-run-command task state)
                   (append base '("--model" "fake/ok-tools:low"))))
    (setf (omacs-sched-task-tools task) "read,bash"
          (omacs-sched-task-roles task) '(("smol" . "@tiny"))
          (omacs-sched-task-args task) '("--config" "task profile.yml" "@README.org"))
    (let ((omacs-sched-omp-program "/opt/bin/omp")
          (omacs-sched-omp-extra-args '("--config" "global.yml" "--no-lsp")))
      (should (equal (omacs-sched-run-command task state)
                     (cons "/opt/bin/omp"
                           (append (cdr base)
                                   '("--tools" "read,bash" "--config" "global.yml" "--no-lsp"
                                     "--config" "task profile.yml" "@README.org"
                                     "--config" "/state/runs/task/run/roles.yml"
                                     "--model" "fake/ok-tools:low"))))))))

(ert-deftest omacs-sched-run-test-live-authoritative-answer-and-overlay ()
  "Flush deltas and a trail, then replace them with canonical text and metadata."
  (omacs-sched-run-test--isolated
    (let* ((log (expand-file-name "started.log"))
           (task (omacs-sched-run-test--task
                  "runner-live" :roles '(("tiny" . "fake/small") ("task-review" . "@slow"))
                  :tools "read,bash" :args '("--config" "task file.yml")))
           (callbacks nil)
           (omacs-sched-omp-extra-args '("--no-skills"))
           (omacs-sched-instructions "Instructions for café.\n")
           run)
      (setenv "OMACS_FAKE_PRINT_LOG" log)
      (setf (omacs-sched-task-preset task) "night")
      (setq run (omacs-sched-run-test--start task :on-end (lambda (finished)
                                                          (push finished callbacks))))
      (should-not callbacks)
      (should (equal (omacs-sched-run-test--property run "STATUS") "running"))
      (should (equal (omacs-sched-run-test--property run "MODEL") "fake/runner-live"))
      (should (equal (omacs-sched-run-test--property run "DIRECTORY") default-directory))
      (omacs-sched-run-test--live-text run "Checking the repo.")
      (let* ((state (omacs-sched-store-run-state-directory (omacs-sched-run-task-id run)
                                                            (omacs-sched-run-id run)))
             (roles-file (expand-file-name "roles.yml" state))
             (roles (gethash "modelRoles" (json-parse-string
                                           (omacs-sched-run-test--file-text roles-file)))))
        (should (= (hash-table-count roles) 2))
        (should (equal (gethash "tiny" roles) "fake/small"))
        (should (equal (gethash "task-review" roles) "@slow"))
        (should (equal (omacs-sched-run-test--file-text (expand-file-name "instructions.txt" state))
                       omacs-sched-instructions))
        (should (string-search
                 (concat "argv\t--tools\nargv\tread,bash\nargv\t--no-skills\n"
                         "argv\t--config\nargv\ttask file.yml\nargv\t--config\nargv\t"
                         roles-file "\nargv\t--model\nargv\tfake/runner-live\n"
                         "prompt-begin\nPrompt for café.\nSecond line.\nprompt-end\n")
                 (omacs-sched-run-test--file-text log))))
      (omacs-sched-run-test--live-text run "* Draft\nCafé")
      (let ((body (omacs-sched-run-test--finish run "ok")))
        (should (equal callbacks (list run)))
        (should (string-search "note: Checking the repo." body))
        (should (string-search "bash printf café" body))
        (should (string-search "* Result\nCafé is ready." body))
        (dolist (text '("* Draft" "Not part of the trail" "not-in-trail" "private reasoning"))
          (should-not (string-search text body))))
      (should (equal (omacs-sched-run-test--property run "ACTIVITY") "yes"))
      (should (equal (omacs-sched-run-test--property run "PRESET") "night"))
      (should (equal (omacs-sched-run-test--property run "ROLES") "tiny=fake/small task-review=@slow"))
      (should (equal (omacs-sched-run-test--property run "USED_MODEL") "fake/runner-live"))
      (should (equal (omacs-sched-run-test--property run "TOOL_CALLS") "1"))
      (should (equal (omacs-sched-run-test--property run "DENIED") "0"))
      (should (equal (omacs-sched-run-test--property run "STOP") "stop"))
      (should (equal (omacs-sched-run-test--property run "EXIT") "0"))
      (should-not (omacs-sched-run-abort run))
      (should (equal (omacs-sched-run-test--property run "STATUS") "ok"))
      (should (equal callbacks (list run))))))

(ert-deftest omacs-sched-run-test-replay-tools ()
  "Preserve the real tool trail and final answer from a print-mode capture."
  (omacs-sched-run-test--isolated
    (setenv "OMACS_FAKE_PRINT_SCALE" "0.10")
    (let ((run (omacs-sched-run-test--start (omacs-sched-run-test--task "ok-tools"))))
      (omacs-sched-run-test--live-text run "bash ls -1")
      (let ((body (omacs-sched-run-test--finish run "ok")))
        (should (string-search "bash ls -1" body))
        (should (string-search "No visible files or directories were listed for OMP-MODES-SAFFRON." body)))
      (should (equal (omacs-sched-run-test--property run "TOOL_CALLS") "1")))))

(ert-deftest omacs-sched-run-test-replay-background-job ()
  "Ignore non-terminal agent ends during a background job."
  (omacs-sched-run-test--isolated
    (setenv "OMACS_FAKE_PRINT_SCALE" "0.06")
    (let ((run (omacs-sched-run-test--start (omacs-sched-run-test--task "async"))))
      (omacs-sched-run-test--live-text run "started")
      (let ((body (omacs-sched-run-test--finish run "ok")))
        (should (string-search "note: started" body))
        (should (string-match-p "\n\nBG-DONE-4471[\n]*\\'" body))))))

(ert-deftest omacs-sched-run-test-replay-omp-deadline ()
  "Classify a regular exit without an answer at the time limit as timeout."
  (omacs-sched-run-test--isolated
    (let ((now 1795780800.0)
          (run nil))
      (let ((omacs-sched-clock-function (lambda () now)))
        (setenv "OMACS_FAKE_PRINT_SCALE" "0.04")
        (setq run (omacs-sched-run-test--start (omacs-sched-run-test--task "deadline")))
        (omacs-sched-run-test--live-text run "sleeper.pid")
        (setq now (+ now 5))
        (should (string-search "sleeper.pid" (omacs-sched-run-test--finish run "timeout")))
        (should (equal (omacs-sched-run-test--property run "DURATION") "5"))
        (should (equal (omacs-sched-run-test--property run "EXIT") "0"))
        (should (equal (omacs-sched-run-test--property run "STOP") "toolUse"))
        (should-not (omacs-sched-run-test--property run "ACTIVITY"))))))

(ert-deftest omacs-sched-run-test-replay-cost-limit ()
  "Save a budget refusal and its cost-gate diagnostic."
  (omacs-sched-run-test--isolated
    (let* ((messages nil)
           (omacs-sched-log-function (lambda (text) (push text messages)))
           (run (omacs-sched-run-test--start (omacs-sched-run-test--task "cost"))))
      (should (equal (omacs-sched-run-test--property run "STATUS") "running"))
      (should (string-search "bash ls -1" (omacs-sched-run-test--finish run "budget")))
      (should (equal (omacs-sched-run-test--property run "EXIT") "3"))
      (should (string-prefix-p "Cost cap reached: this session spent $0.0084"
                               (omacs-sched-run-test--property run "ERROR")))
      (should (cl-some (lambda (text) (string-search "omp notice (cost-gate)" text)) messages)))))

(ert-deftest omacs-sched-run-test-replay-unknown-model-and-output-limit ()
  "Keep stderr and distinguish an output limit from a complete answer."
  (omacs-sched-run-test--isolated
    (let ((unknown (omacs-sched-run-test--start (omacs-sched-run-test--task "bad-model")))
          (length (omacs-sched-run-test--start (omacs-sched-run-test--task "runner-length"))))
      (should (equal (omacs-sched-run-test--property unknown "STATUS") "running"))
      (omacs-sched-run-test--finish unknown "failed")
      (should (equal (omacs-sched-run-test--property unknown "ERROR")
                     "Model \"openai-codex/nonexistent-sched-xyz789\" not found"))
      (should (equal (omacs-sched-run-test--property unknown "EXIT") "1"))
      (should-not (omacs-sched-run-test--property unknown "TOKENS"))
      (should (string-search "Truncated output" (omacs-sched-run-test--finish length "failed")))
      (should (equal (omacs-sched-run-test--property length "ERROR")
                     "Answer cut at the output limit")))))

(ert-deftest omacs-sched-run-test-replay-no-answer-ignores-stderr ()
  "Ignore an extension notice when a run exits zero without an answer."
  (omacs-sched-run-test--isolated
    (let ((run (omacs-sched-run-test--start (omacs-sched-run-test--task "runner-no-answer"))))
      (should (equal (omacs-sched-run-test--property run "STATUS") "running"))
      (omacs-sched-run-test--finish run "failed")
      (should (equal (omacs-sched-run-test--property run "EXIT") "0"))
      (should (equal (omacs-sched-run-test--property run "STOP") "toolUse"))
      (should (string-prefix-p "[magic-context]" (omacs-sched-run-stderr run)))
      (should (equal (omacs-sched-run-test--property run "ERROR") "No final answer")))))

(ert-deftest omacs-sched-run-test-replay-denied-write ()
  "Count a refused approval without treating a complete answer as a failure."
  (omacs-sched-run-test--isolated
    (let ((run (omacs-sched-run-test--start (omacs-sched-run-test--task "denied"))))
      (should (equal (omacs-sched-run-test--property run "STATUS") "running"))
      (let ((body (omacs-sched-run-test--finish run "ok")))
        (should (string-search "write result.txt" body))
        (should (string-search "requires approval but no interactive UI available" body)))
      (should (equal (omacs-sched-run-test--property run "DENIED") "1"))
      (should-not (omacs-sched-run-test--property run "ERROR")))))

(ert-deftest omacs-sched-run-test-replay-abort ()
  "Interrupt a running tool and keep the trail without an answer drawer."
  (omacs-sched-run-test--isolated
    (let ((run (omacs-sched-run-test--start (omacs-sched-run-test--task "sigint"))))
      (omacs-sched-run-test--live-text run "sleeper.pid")
      (should (omacs-sched-run-abort run))
      (should (string-search "sleeper.pid" (omacs-sched-run-test--finish run "aborted")))
      (should (equal (omacs-sched-run-test--property run "EXIT") "130"))
      (should-not (omacs-sched-run-test--property run "ACTIVITY")))))

(ert-deftest omacs-sched-run-test-daemon-deadline-kills ()
  "Escalate the daemon's deadline when omp ignores SIGINT."
  (omacs-sched-run-test--isolated
    (let ((run (omacs-sched-run-test--start (omacs-sched-run-test--task "runner-kill" :max-time 1))))
      (omacs-sched-run-test--live-text run "Partial café")
      (should (string-search "Partial café" (omacs-sched-run-test--finish run "timeout")))
      (should (equal (omacs-sched-run-test--property run "EXIT") "signal 9")))))

(ert-deftest omacs-sched-run-test-abort-escalates ()
  "Kill a process that ignores the user's interrupt and retain its partial text."
  (omacs-sched-run-test--isolated
    (let ((run (omacs-sched-run-test--start (omacs-sched-run-test--task "runner-kill"))))
      (omacs-sched-run-test--live-text run "Partial café")
      (should (omacs-sched-run-abort run))
      (should (string-search "Partial café" (omacs-sched-run-test--finish run "aborted")))
      (should (equal (omacs-sched-run-test--property run "EXIT") "signal 9")))))

(ert-deftest omacs-sched-run-test-stop-and-wait ()
  "Keep a completed answer and mark unfinished runs as interrupted on shutdown."
  (omacs-sched-run-test--isolated
    (let* ((done (omacs-sched-run-test--start (omacs-sched-run-test--task "ok-tools")))
           (responsive (omacs-sched-run-test--start (omacs-sched-run-test--task "sigint")))
           (ignoring (omacs-sched-run-test--start (omacs-sched-run-test--task "runner-kill")))
           (runs (list done responsive ignoring)))
      (omacs-sched-run-test--finish done "ok")
      (omacs-sched-run-test--live-text responsive "sleeper.pid")
      (omacs-sched-run-test--live-text ignoring "Partial café")
      (mapc #'omacs-sched-run-stop runs)
      (omacs-sched-run-wait runs 0.15)
      (should (equal (omacs-sched-run-test--property done "STATUS") "ok"))
      (should (string-search "sleeper.pid" (omacs-sched-run-test--finish responsive "interrupted")))
      (should (equal (omacs-sched-run-test--property responsive "EXIT") "130"))
      (should (string-search "Partial café" (omacs-sched-run-test--finish ignoring "interrupted")))
      (should (equal (omacs-sched-run-test--property ignoring "EXIT") "signal 9")))))

(ert-deftest omacs-sched-run-test-wait-continues-after-finalize-error ()
  "Log a finalization error without skipping the next run."
  (omacs-sched-run-test--isolated
    (let* ((first (omacs-sched-run-test--start (omacs-sched-run-test--task "runner-kill")))
           (second (omacs-sched-run-test--start (omacs-sched-run-test--task "runner-kill")))
           log
           (omacs-sched-log-function (lambda (line) (push line log))))
      (omacs-sched-run-test--live-text first "Partial café")
      (omacs-sched-run-test--live-text second "Partial café")
      ;; Exercise the explicit wait finalizers, not asynchronous sentinels.
      (dolist (run (list first second))
        (set-process-sentinel (omacs-sched-run-process run) #'ignore))
      (let ((fail-first
             (lambda (run &rest _)
               (when (eq run first) (error "Injected finalization failure")))))
        (advice-add 'omacs-sched-run--finish :before fail-first)
        (unwind-protect
            (omacs-sched-run-wait (list first second) 0)
          (advice-remove 'omacs-sched-run--finish fail-first)))
      (should (member (format "%s: shutdown finalize: Injected finalization failure"
                              (omacs-sched-run-id first))
                      log))
      (should-not (omacs-sched-run-live-p second))
      (should (string-search "Partial café" (omacs-sched-run-test--finish second "interrupted"))))))

(ert-deftest omacs-sched-run-test-sigterm-exit-hook ()
  "Finalize an interrupted print run during a real SIGTERM exit hook."
  (omacs-sched-run-test--isolated
    (let* ((package-directory (expand-file-name ".." omacs-sched-run-test--directory))
           (pid-file (expand-file-name "omp-pid"))
           (task (omacs-sched-run-test--task "runner-stop" :max-time 30))
           (output (generate-new-buffer " *omacs-sched SIGTERM test*"))
           (emacs (expand-file-name invocation-name invocation-directory))
           (form
            `(let ((omacs-sched-directory ,omacs-sched-directory)
                   (omacs-sched-state-directory ,omacs-sched-state-directory)
                   (omacs-sched-run-sessions-directory ,omacs-sched-run-sessions-directory)
                   (omacs-sched-host ,omacs-sched-host)
                   (omacs-sched-omp-program ,omacs-sched-omp-program)
                   (omacs-sched-flush-interval ,omacs-sched-flush-interval)
                   (run nil))
               (add-hook 'kill-emacs-hook
                         (lambda ()
                           (when run
                             (omacs-sched-run-stop run)
                             (omacs-sched-run-wait (list run) 8))))
               (setq run (omacs-sched-run-start ',task))
               (write-region (number-to-string (process-id (omacs-sched-run-process run)))
                             nil ,pid-file nil 'silent)
               (omacs-sched-run-test--live-text run "Partial café before shutdown.")
               (omacs-sched-run-test--until
                (lambda () (equal (omacs-sched-run-stderr run)
                                  "Extension notice before shutdown.")))
               (message "ready")
               (while t
                 (accept-process-output nil 0.1))))
           child)
      (unwind-protect
          (progn
            (setq child (make-process
                         :name "omacs-sched SIGTERM test" :buffer output
                         :command (list emacs "-Q" "--batch" "--init-directory" default-directory
                                        "-L" package-directory "-L" omacs-sched-run-test--directory "-l"
                                        (expand-file-name "omacs-sched-run-test.el"
                                                          omacs-sched-run-test--directory)
                                        "--eval" (let ((print-escape-multibyte t))
                                                   (prin1-to-string `(eval ',form t))))
                         :connection-type 'pipe :noquery t :sentinel #'ignore))
            (ert-info ((with-current-buffer output (buffer-string)))
              (omacs-sched-run-test--until
               (lambda () (or (not (process-live-p child))
                              (with-current-buffer output
                                (string-search "ready\n" (buffer-string))))))
              (should (process-live-p child)))
            (let ((started (float-time)))
              (signal-process child 'SIGTERM)
              (omacs-sched-run-test--until (lambda () (not (process-live-p child))) 3)
              (let ((elapsed (- (float-time) started)))
                (message "Scheduler SIGTERM stop took %.3f s" elapsed)
                (should (< elapsed 3))))
            (let* ((file (plist-get (car (omacs-sched-store-runs (omacs-sched-task-id task))) :file))
                   (result (omacs-sched-store-read-run file))
                   (header (plist-get result :header)))
              (should (plist-get result :final))
              (should (equal (omacs-sched-store-header-get header "STATUS") "interrupted"))
              (should-not (omacs-sched-store-header-get header "EXIT"))
              (should (string-search "Partial café before shutdown." (plist-get result :body)))
              (should (string-suffix-p "\n\f\n" (omacs-sched-run-test--file-text file)))))
        (when (file-readable-p pid-file)
          (let* ((pid (string-to-number (omacs-sched-run-test--file-text pid-file)))
                 (attributes (and (> pid 0) (process-attributes pid))))
            (when (and attributes (not (equal (alist-get 'state attributes) "Z")))
              (signal-process (- pid) 'SIGKILL))))
        (when (and child (process-live-p child))
          (delete-process child))
        (kill-buffer output)))))

(ert-deftest omacs-sched-run-test-orphaned-pipes ()
  "Finalize from currently available output even when a descendant holds the pipes."
  (omacs-sched-run-test--isolated
    (let* ((started (float-time))
           (run (omacs-sched-run-test--start (omacs-sched-run-test--task "runner-orphan")))
           (pid (process-id (omacs-sched-run-process run))))
      (unwind-protect
          (progn
            (should (string-search "Text before the failure." (omacs-sched-run-test--finish run "failed")))
            (should (< (- (float-time) started) 1.2))
            (let ((line (omacs-sched-run-test--property run "ERROR")))
              (should (string-prefix-p "Model error: 0123456789 café" line))
              (should (= (length line) 160))
              (should-not (string-search "second line" line))))
        ;; The runner must not wait for the descendant; clean up the fixture's group.
        (signal-process (- pid) 'SIGKILL)))))

(ert-deftest omacs-sched-run-test-session-and-stream-totals ()
  "Count every request once, using session data when available."
  (omacs-sched-run-test--isolated
    (let* ((task (omacs-sched-run-test--task "runner-live"))
           (stream (omacs-sched-run-test--start task)))
      (omacs-sched-run-test--finish stream "ok")
      (should-not (omacs-sched-run-test--property stream "SESSION"))
      (copy-directory (expand-file-name "fixtures/sched-sessions" omacs-sched-run-test--directory)
                      omacs-sched-run-sessions-directory nil t t)
      (let* ((file (expand-file-name "-example-work/2026-11-27T12-00-02-000Z_runner-usage.jsonl"
                                     omacs-sched-run-sessions-directory))
             (children (file-name-sans-extension file))
             (session (omacs-sched-run-test--start task)))
        (make-symbolic-link "ExampleAgent.jsonl" (expand-file-name "alias.jsonl" children))
        (make-symbolic-link "ExampleAgent" (expand-file-name "alias-directory" children))
        (omacs-sched-run-test--finish session "ok")
        (should (equal (omacs-sched-run-test--property session "SESSION") file))
        (dolist (case '(("TOKENS" "40" "192")
                        ("TOKENS_IN" "21" "83")
                        ("TOKENS_OUT" "5" "22")
                        ("TOKENS_CACHE_READ" "13" "63")
                        ("TOKENS_CACHE_WRITE" "1" "24")
                        ("COST" "0.0143" "0.0408")))
          (pcase-let ((`(,key ,stream-value ,session-value) case))
            (should (equal (omacs-sched-run-test--property stream key) stream-value))
            (should (equal (omacs-sched-run-test--property session key) session-value))))))))

(ert-deftest omacs-sched-run-test-cannot-start ()
  "Record an explained failure for every preflight and launch rejection."
  (omacs-sched-run-test--isolated
    (let ((log (expand-file-name "child.log")))
      (setenv "OMACS_FAKE_PRINT_LOG" log)
      (dolist (reason '(directory host blank unwritable program extra-args))
        (let* ((omacs-sched-state-directory omacs-sched-state-directory)
               (omacs-sched-instructions omacs-sched-instructions)
               (omacs-sched-omp-program omacs-sched-omp-program)
               (omacs-sched-omp-extra-args omacs-sched-omp-extra-args)
               (task (omacs-sched-run-test--task "runner-live"))
               (expect nil)
               callbacks)
          (pcase reason
            ('directory
             (setf (omacs-sched-task-directory task) (expand-file-name "missing"))
             (setq expect "DIRECTORY"))
            ('host
             (setf (omacs-sched-task-hosts task) '("other-host"))
             (setq expect "HOST"))
            ('blank (setq omacs-sched-instructions " \n\t" expect "blank"))
            ('unwritable
             (setq omacs-sched-state-directory (expand-file-name "not-directory")
                   expect "not-directory")
             (write-region "file" nil omacs-sched-state-directory nil 'silent))
            ('program (setq omacs-sched-omp-program (expand-file-name "missing-omp")
                            expect "missing-omp"))
            ('extra-args (setq omacs-sched-omp-extra-args '("--auto-approve")
                               expect "--auto-approve")))
          (ert-info ((format "Startup rejection: %s" reason))
            (let ((run (omacs-sched-run-test--start task :on-end (lambda (finished)
                                                                  (push finished callbacks)))))
              (should-not callbacks)
              (should-not (omacs-sched-run-live-p run))
              (omacs-sched-run-test--finish run "failed")
              (should (string-search expect (omacs-sched-run-test--property run "ERROR")))
              (should-not (omacs-sched-run-test--property run "EXIT"))
              (omacs-sched-run-test--until (lambda () callbacks))
              (should (equal callbacks (list run)))))))
      (should-not (file-exists-p log)))))

(ert-deftest omacs-sched-run-test-slot-taken-while-running ()
  "Reserve the slot as soon as its running file is present."
  (omacs-sched-run-test--isolated
    (let* ((task (omacs-sched-run-test--task "runner-kill"))
           (slot 1795780800)
           (first (omacs-sched-run-test--start task :trigger 'schedule :slot slot)))
      (should (omacs-sched-run-live-p first))
      (should-not (omacs-sched-run-test--start task :trigger 'catch-up :slot slot))
      (should (equal (omacs-sched-run-test--property first "SLOT") "2026-11-27T12:00:00Z"))
      (should (equal (omacs-sched-run-test--property first "TRIGGER") "schedule"))
      (should (= (length (omacs-sched-store-runs (omacs-sched-task-id task))) 1))
      (omacs-sched-run-test--live-text first "Partial café"))))

(ert-deftest omacs-sched-run-test-final-write-failure-releases-run ()
  "Notify once and release the run's place even if the store disappears."
  (omacs-sched-run-test--isolated
    (let* ((messages nil)
           (callbacks nil)
           (omacs-sched-log-function (lambda (text) (push text messages)))
           (run (omacs-sched-run-test--start (omacs-sched-run-test--task "runner-live")
                                             :on-end (lambda (finished) (push finished callbacks))))
           (runs-directory (file-name-directory (omacs-sched-run-file run))))
      (omacs-sched-run-test--live-text run "* Draft\nCafé")
      (rename-file (directory-file-name runs-directory) (expand-file-name "disconnected"))
      (omacs-sched-run-test--until (lambda () callbacks))
      (should-not (omacs-sched-run-live-p run))
      (should (equal (omacs-sched-run-status run) "ok"))
      (should (stringp (omacs-sched-run-write-error run)))
      (should (cl-some (lambda (text) (string-prefix-p (concat (omacs-sched-run-id run) ": finalize run:") text))
                       messages))
      (omacs-sched-run-wait (list run) 0)
      (should (equal callbacks (list run)))
      (should (equal (omacs-sched-store-header-get
                      (omacs-sched-store-read-header
                       (expand-file-name (file-name-nondirectory (omacs-sched-run-file run)) "disconnected"))
                      "STATUS")
                     "running")))))

(ert-deftest omacs-sched-run-test-utf8-chunk-boundaries ()
  "Read a UTF-8 character split between writes and lengthen an incomplete frame."
  (let* ((rx (generate-new-buffer " *sched-test-rx*"))
         (run (make-omacs-sched-run :id "chunk-test" :rx rx :status "running"))
         (proc (make-process
                :name "omacs-sched byte boundary test" :connection-type 'pipe
                :command '("sh" "-c"
                           "printf '%s\\303' '{\"type\":\"message_update\",\"assistantMessageEvent\":{\"type\":\"text_delta\",\"delta\":\"caf'; sleep 0.08; printf '\\251%s\\n' '\"}}'")
                :noquery t :coding 'utf-8-unix :sentinel #'ignore
                :filter (lambda (_process chunk) (omacs-sched-run--filter run chunk)))))
    (unwind-protect
        (progn
          (omacs-sched-run-test--until (lambda () (not (process-live-p proc))))
          (should (equal (omacs-sched-run-partial run) '("café"))))
      (delete-process proc)
      (kill-buffer rx))))

(provide 'omacs-sched-run-test)
;;; omacs-sched-run-test.el ends here
