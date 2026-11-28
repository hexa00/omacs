;;; omacs-sched-test.el --- Test the scheduled tasks interface  -*- lexical-binding: t; -*-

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
;;
;; You should have received a copy of the GNU General Public License
;; along with this file.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Exercise the task list on disk, the Org guards with Doom's permissive
;; settings, the user service with a recorder, and requests to a private daemon.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'loaddefs-gen)
(require 'ob-emacs-lisp)
(require 'omacs-sched)
(require 'omacs-test)

(defvar omacs-sched-test--root)
(defvar omacs-sched-test--now)
(defvar omacs-sched-test--ran nil)

(defmacro omacs-sched-test--with-store (&rest body)
  "Run BODY in an isolated scheduler environment and clean up afterward."
  (declare (indent 0) (debug t))
  `(let* ((omacs-sched-test--root (make-temp-file "ms-" t))
          (omacs-sched-test--now (floor (float-time)))
          (omacs-sched-clock-function (lambda () omacs-sched-test--now))
          (omacs-sched-directory (expand-file-name "store" omacs-sched-test--root))
          (omacs-sched-state-directory (expand-file-name "state" omacs-sched-test--root))
          (omacs-sched-omp-program (expand-file-name "no-omp" omacs-sched-test--root))
          (omacs-sched-host "local")
          (omacs-sched-suspend-after 3)
          (org-agenda-files nil)
          (process-environment (copy-sequence process-environment)))
     (setenv "HOME" omacs-sched-test--root)
     (setenv "XDG_CONFIG_HOME" (expand-file-name "config" omacs-sched-test--root))
     (setenv "XDG_RUNTIME_DIR" (expand-file-name "runtime" omacs-sched-test--root))
     (setenv "XDG_STATE_HOME" (expand-file-name "xdg-state" omacs-sched-test--root))
     (setenv "TMPDIR" omacs-sched-test--root)
     (setenv "DISPLAY" nil)
     (setenv "WAYLAND_DISPLAY" nil)
     (omacs-test-check-scheduler-resources
      (lambda ()
        (unwind-protect
            (save-window-excursion ,@body)
          (dolist (buffer (buffer-list))
            (with-current-buffer buffer
              (when (or (derived-mode-p 'omacs-sched-mode)
                        (and buffer-file-name (file-in-directory-p buffer-file-name omacs-sched-test--root)))
                (set-buffer-modified-p nil)
                (kill-buffer buffer))))
          (delete-directory omacs-sched-test--root t))))))

(defun omacs-sched-test--write (path text)
  "Write TEXT into PATH, creating its parent directories."
  (make-directory (file-name-directory path) t)
  (with-temp-file path (insert text))
  path)

(defun omacs-sched-test--task (name number &optional schedule disabled)
  "Write task NAME with ID based on NUMBER, SCHEDULE and DISABLED flag."
  (let* ((id (format "5c0d8f8e-3a44-4f6e-9a3b-%012d" number))
         (file (expand-file-name (concat name ".org") (omacs-sched-store-directory))))
    (omacs-sched-test--write
     file (format ":PROPERTIES:\n:ID: %s\n:ENABLED: %s\n:SCHEDULE: %s\n:MODEL: fake/ok-org\n:MODEL_TASK: fake/ok-tools\n:DIRECTORY: %s\n:MAX_TIME: 30m\n:MAX_COST: 1.00\n:END:\n#+title: %s\n#+description: A detailed description of %s\n\n* Prompt\nSay hello.\n"
                  id (if disabled "no" "yes") (or schedule "manual") omacs-sched-test--root name name))
    (set-file-times file (seconds-to-time (- omacs-sched-test--now 600)))
    (cons file id)))

(defun omacs-sched-test--write-run (id status seconds &optional host fields)
  "Write a run of ID with STATUS, SECONDS ago, on HOST, and extra FIELDS."
  (let* ((host (or host omacs-sched-host))
         (started (- omacs-sched-test--now seconds))
         (run-id (concat (format-time-string "%Y%m%dT%H%M%SZ" started t) "-" host)))
    (omacs-sched-test--write
     (expand-file-name (concat run-id ".org") (omacs-sched-store-runs-directory id))
     (concat (format ":PROPERTIES:\n:RUN: %s\n:HOST: %s\n:STATUS: %s\n:STARTED: %s\n"
                     run-id host status (omacs-sched-store-iso started))
             (unless (equal status "running") ":DURATION: 74\n:TOKENS: 14200\n")
             fields ":END:\n#+title: Run\n\n* Result\nHello.\n"))
    run-id))

(defun omacs-sched-test--heartbeat (&rest fields)
  "Write a current heartbeat with FIELDS overriding the defaults."
  (let ((value (list :version 1 :host omacs-sched-host :pid (emacs-pid)
                     :boot (omacs-sched-store-boot-id) :started (- omacs-sched-test--now 900)
                     :tick omacs-sched-test--now :socket (expand-file-name "no-socket" omacs-sched-test--root)
                     :store (omacs-sched-store-directory) :store-found t :budget-left 7.25)))
    (while fields
      (setq value (plist-put value (pop fields) (pop fields))))
    (make-directory (omacs-sched-store-state-directory) t)
    (omacs-sched-store-write-heartbeat value)))

(defun omacs-sched-test--line (file)
  "Move to FILE's displayed list row and return its cells."
  (goto-char (point-min))
  (while (and (not (eobp)) (not (equal file (tabulated-list-get-id))))
    (forward-line 1))
  (should-not (eobp))
  (tabulated-list-get-entry))

(ert-deftest omacs-sched-test-list-statuses-and-elapsed ()
  "Show each status from store files and update only a live status cell."
  (omacs-sched-test--with-store
    (let* ((index 0)
           (states '(running queued invalid suspended disabled ok denied failed timeout budget aborted interrupted new foreign))
           (definitions
            (mapcar (lambda (state)
                      (omacs-sched-test--task
                       (symbol-name state) (cl-incf index)
                       (pcase state ('invalid "cron 61 * * * *") ('disabled "cron 0 9 * * *"))
                       (eq state 'disabled)))
                    states))
           (local (nth 0 definitions))
           (queue (nth 1 definitions))
           active)
      (cl-mapc
       (lambda (state definition)
         (let ((id (cdr definition)))
           (pcase state
             ('running
              (setq active (omacs-sched-test--write-run id "running" 47))
              (omacs-sched-test--write-run id "ok" 300))
             ('suspended
              (dolist (seconds '(460 340 220))
                (omacs-sched-test--write-run
                 id "failed" seconds nil
                 (concat ":TRIGGER: schedule\n:SLOT: "
                         (omacs-sched-store-iso (- omacs-sched-test--now seconds)) "\n"))))
             ('foreign (omacs-sched-test--write-run id "running" 48 "elsewhere"))
             ('denied (omacs-sched-test--write-run id "ok" 49 nil ":DENIED: 1\n"))
             ('interrupted (omacs-sched-test--write-run id "running" 50))
             ((or 'ok 'failed 'timeout 'budget 'aborted)
              (omacs-sched-test--write-run id (symbol-name state) 100)))))
       states definitions)
      (omacs-sched-test--heartbeat :running (list (cons (cdr local) active)) :queue (list (cdr queue)))
      (omacs-sched)
      (cl-mapc (lambda (state definition)
                 (let* ((cells (omacs-sched-test--line (car definition)))
                        (status (aref cells 2)))
                   (should (equal status
                                  (pcase state
                                    ('running "running 0:47")
                                    ('foreign "running 0:48 elsewhere")
                                    (_ (symbol-name state)))))
                   (should (memq (get-text-property 0 'face status) '(success warning error shadow)))))
               states definitions)
      (let ((cells (omacs-sched-test--line (car local))))
        (should (equal (aref cells 3) "fake/ok-org+"))
        (should (equal (aref cells 4) (format-time-string "%m-%d %H:%M" (- omacs-sched-test--now 300))))
        (should (equal (aref cells 5) "1:14"))
        (should (equal (aref cells 6) "14.2k"))
        (should (equal (aref cells 7) "manual")))
      (let ((cells (omacs-sched-test--line (car (nth 2 definitions)))))
        (should (equal (aref cells 0) "invalid.org"))
        (should (string-prefix-p "SCHEDULE:" (aref cells 1))))
      (let* ((last (car (nth 5 definitions)))
             (untouched (omacs-sched-test--line last)))
        (cl-incf omacs-sched-test--now)
        (omacs-sched--tick-elapsed (current-buffer))
        (should (equal (tabulated-list-get-id) last))
        (should (eq (tabulated-list-get-entry) untouched))
        (should (equal (aref (omacs-sched-test--line (car local)) 2) "running 0:48"))))))

(ert-deftest omacs-sched-test-header-and-resource-cleanup ()
  "Show the heartbeat's three conditions and cancel resources on kill."
  (omacs-sched-test--with-store
    (let* ((definition (omacs-sched-test--task "digest" 1))
           (id (cdr definition))
           (run (omacs-sched-test--write-run id "running" 10)))
      (omacs-sched-test--write (expand-file-name "digest.sync-conflict-1.org" omacs-sched-directory) "")
      (make-directory (expand-file-name "presets" omacs-sched-directory))
      (omacs-sched)
      (should (string-match-p "Scheduler not running; start with systemctl --user start omacs-sched"
                              omacs-sched--header))
      (omacs-sched-test--heartbeat :running (list (cons id run)) :queue (list id) :budget-left 0)
      (omacs-sched--refresh)
      (should (string-match-p "Scheduler local · up 15 min · 1 running · 1 queued · daily budget used up · 1 conflict copy"
                              omacs-sched--header))
      (should (string-search "RET view" omacs-sched--header))
      (let ((buffer (current-buffer))
            (elapsed omacs-sched--elapsed-timer))
        (cl-incf omacs-sched-test--now 151)
        (omacs-sched--refresh)
        (should (string-prefix-p "Scheduler not responding since " omacs-sched--header))
        (should-not omacs-sched--elapsed-timer)
        (should-not (memq elapsed timer-list))
        (let ((refresh omacs-sched--refresh-timer)
              (watches omacs-sched--watches))
          (kill-buffer buffer)
          (should-not (memq refresh timer-list))
          (dolist (watch watches)
            (should-not (file-notify-valid-p (cdr watch)))))))))

(defun omacs-sched-test--contents (file)
  "Return the complete text of FILE without visiting it."
  (with-temp-buffer
    (insert-file-contents file)
    (buffer-string)))

(defun omacs-sched-test--definition (file)
  "Return the task read by the store from FILE."
  (cl-find file (omacs-sched-store-tasks) :key #'omacs-sched-task-file :test #'equal))

(ert-deftest omacs-sched-test-toggle-visited-unvisited-and-modified ()
  "Toggle just ENABLED, and refuse to overwrite an unsaved edit."
  (omacs-sched-test--with-store
    (let* ((file (car (omacs-sched-test--task "digest" 1 "cron 0 9 * * *")))
           (before (omacs-sched-test--contents file))
           (after (string-replace ":ENABLED: yes" ":ENABLED: no" before)))
      (omacs-sched-toggle-task (omacs-sched-test--definition file))
      (should-not (find-buffer-visiting file))
      (should (equal (omacs-sched-test--contents file) after))
      (with-current-buffer (find-file-noselect file)
        (omacs-sched-toggle-task (omacs-sched-test--definition file))
        (should (equal (buffer-string) before))
        (should (equal (omacs-sched-test--contents file) before))
        (should-not (buffer-modified-p))
        (goto-char (point-max))
        (insert "An unsaved change\n")
        (should-error (omacs-sched-toggle-task (omacs-sched-test--definition file)) :type 'user-error)
        (should (buffer-modified-p))
        (should (equal (omacs-sched-test--contents file) before))))))

(ert-deftest omacs-sched-test-toggle-unvisited-utf-8 ()
  "Preserve UTF-8 bytes other than ENABLED, regardless of ambient coding."
  (omacs-sched-test--with-store
    (let* ((coding-system-for-write 'utf-8-unix)
           (title "Résumé de la journée 日本語")
           (file (car (omacs-sched-test--task title 1)))
           (task (omacs-sched-test--definition file))
           (before (with-temp-buffer
                     (insert-file-contents-literally file)
                     (buffer-string))))
      (should (string-search (encode-coding-string title 'utf-8-unix) before))
      (let ((coding-system-for-read 'iso-latin-1-unix)
            (coding-system-for-write 'utf-16le))
        (omacs-sched-toggle-task task))
      (should-not (find-buffer-visiting file))
      (with-temp-buffer
        (insert-file-contents-literally file)
        (should (equal (buffer-string) (string-replace ":ENABLED: yes" ":ENABLED: no" before)))))))

(ert-deftest omacs-sched-test-delete-without-daemon ()
  "Confirm the run count, remove local history, and keep foreign runs and sessions."
  (omacs-sched-test--with-store
    (let* ((definition (omacs-sched-test--task "digest" 1))
           (file (car definition))
           (id (cdr definition))
           (session (omacs-sched-test--write (expand-file-name "session.jsonl" omacs-sched-test--root) "{}\n"))
           (local (omacs-sched-test--write-run id "ok" 20 nil (concat ":SESSION: " session "\n")))
           (foreign (omacs-sched-test--write-run id "ok" 30 "elsewhere"))
           (state (omacs-sched-store-run-state-directory id local))
           (task (omacs-sched-test--definition file))
           (buffer (find-file-noselect file))
           question)
      (make-directory state t)
      (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_question) nil)))
        (should-not (omacs-sched-delete-task task)))
      (should (file-exists-p file))
      (should (buffer-live-p buffer))
      (cl-letf (((symbol-function 'yes-or-no-p) (lambda (prompt) (setq question prompt) t)))
        (should (omacs-sched-delete-task task)))
      (should (string-search "2 runs" question))
      (should-not (file-exists-p file))
      (should-not (buffer-live-p buffer))
      (should-not (file-exists-p state))
      (should (equal (mapcar (lambda (run) (plist-get run :id)) (omacs-sched-store-runs id)) (list foreign)))
      (should (file-exists-p session)))))

(ert-deftest omacs-sched-test-delete-with-unsaved-edits ()
  "Delete the task on disk but leave its modified buffer open and say so."
  (omacs-sched-test--with-store
    (let* ((file (car (omacs-sched-test--task "digest" 1)))
           (task (omacs-sched-test--definition file))
           (buffer (find-file-noselect file))
           note)
      (with-current-buffer buffer
        (goto-char (point-max))
        (insert "Do not lose this unsaved edit.\n"))
      (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_) t))
                ((symbol-function 'message) (lambda (format &rest args)
                                              (setq note (apply #'format format args)))))
        (should (omacs-sched-delete-task task)))
      (should-not (file-exists-p file))
      (should (buffer-live-p buffer))
      (should (string-search "modified task buffer left open" note))
      (with-current-buffer buffer
        (should (buffer-modified-p))
        (should (string-suffix-p "Do not lose this unsaved edit.\n" (buffer-string)))))))

(defun omacs-sched-test--systemctl ()
  "Create a systemctl recorder and return its executable path."
  (let ((file (expand-file-name "systemctl" omacs-sched-test--root)))
    (omacs-sched-test--write
     file (concat "#!/bin/sh\nprintf '%s\\n' \"$*\" >> \"$SCHED_TEST_CTL_LOG\"\n"
                  "if [ \"$2\" = is-active ]; then exit \"${SCHED_TEST_ACTIVE:-3}\"; fi\n"))
    (set-file-modes file #o700)
    (setenv "SCHED_TEST_ACTIVE" "3")
    (setenv "SCHED_TEST_CTL_LOG" (expand-file-name "systemctl.log" omacs-sched-test--root))
    file))

(ert-deftest omacs-sched-test-generated-service-and-init ()
  "Install the service, read its generated forms and exercise both startup paths."
  (omacs-sched-test--with-store
    (let* ((omacs-sched-systemctl-program (omacs-sched-test--systemctl))
           (omacs-sched-omp-program omacs-sched-systemctl-program)
           (omacs-sched-state-directory (expand-file-name "with space%" omacs-sched-test--root))
           (omacs-sched-instructions "line one\nline \"two\"\n")
           (omacs-sched-max-parallel 2)
           (omacs-sched-daily-budget nil)
           (log (getenv "SCHED_TEST_CTL_LOG")))
      (omacs-sched-install-service)
      (should (file-directory-p omacs-sched-directory))
      (should (= (file-modes omacs-sched-state-directory) #o700))
      (should (equal (omacs-sched-unit-file)
                     (expand-file-name "systemd/user/omacs-sched.service" (getenv "XDG_CONFIG_HOME"))))
      (should (equal (omacs-sched-test--contents log)
                     "--user daemon-reload\n--user enable omacs-sched\n--user is-active omacs-sched\n--user start omacs-sched\n"))
      (let ((unit (omacs-sched-test--contents (omacs-sched-unit-file))))
        (should (string-search (concat "ExecStart=" (expand-file-name invocation-name invocation-directory)
                                       " -Q --fg-daemon=omacs-sched --init-directory \"") unit))
        (should (string-search "with space%%/daemon-init.el\"" unit))
        (dolist (directive '("Type=notify" "UnsetEnvironment=DISPLAY WAYLAND_DISPLAY" "UMask=0077"
                             "KillMode=mixed" "TimeoutStopSec=20s" "RestartPreventExitStatus=3"))
          (should (member directive (split-string unit "\n")))))
      (with-temp-buffer
        (insert-file-contents (omacs-sched-daemon-init-file))
        (should (equal (read (current-buffer)) '(setq native-comp-jit-compilation nil)))
        (pcase (read (current-buffer))
          (`(add-to-list 'load-path ,directory)
           (should (equal directory (file-name-directory (file-truename (locate-library "omacs-sched-daemon"))))))
          (form (ert-fail form)))
        (let (settings)
          (dotimes (_ 12)
            (pcase (read (current-buffer))
              (`(setq ,option ',value)
               (should (equal value (symbol-value option)))
               (push option settings))
              (form (ert-fail form))))
          (should (equal (nreverse settings) omacs-sched-daemon-options)))
        (should (equal (read (current-buffer)) '(require 'omacs-sched-daemon)))
        (should (equal (read (current-buffer)) '(omacs-sched-daemon-main)))
        (should-error (read (current-buffer)) :type 'end-of-file))
      (setenv "SCHED_TEST_ACTIVE" "0")
      (omacs-sched-install-service)
      (should (string-suffix-p "--user restart omacs-sched\n" (omacs-sched-test--contents log)))
      (let ((installed (omacs-sched-test--contents log)) question)
        (omacs-sched-test--heartbeat :running '(("task" . "run")))
        (cl-letf (((symbol-function 'yes-or-no-p) (lambda (prompt) (setq question prompt) nil)))
          (omacs-sched-restart-daemon))
        (should (string-search "interrupt 1 run" question))
        (should (equal (omacs-sched-test--contents log) installed))
        (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_) t)))
          (omacs-sched-restart-daemon))
        (should (equal (omacs-sched-test--contents log) (concat installed "--user restart omacs-sched\n")))))))

(ert-deftest omacs-sched-test-unit-execstop ()
  "Use this Emacs's client for the stop command, omitting it when absent."
  (omacs-sched-test--with-store
    (let ((client (expand-file-name "emacsclient" invocation-directory))
          (lines (split-string (omacs-sched-unit-text) "\n")))
      (when (file-executable-p client)
        (should (equal (cadr (member (seq-find (lambda (line) (string-prefix-p "ExecStart=" line))
                                              lines)
                                    lines))
                       (concat "ExecStop=-" client
                               " --alternate-editor=false --timeout=15"
                               " --socket-name=%t/emacs/omacs-sched"
                               " --eval \"(omacs-sched-daemon-shutdown)\"")))))
    (let ((invocation-directory (file-name-as-directory omacs-sched-test--root)))
      (should-not (string-search "ExecStop=" (omacs-sched-unit-text))))))

(ert-deftest omacs-sched-test-unit-verify ()
  "Check the generated service with systemd's offline verifier."
  (let ((analyze (executable-find "systemd-analyze")))
    (unless analyze (ert-skip "systemd-analyze is not installed"))
    (omacs-sched-test--with-store
      (make-directory (getenv "XDG_RUNTIME_DIR"))
      (set-file-modes (getenv "XDG_RUNTIME_DIR") #o700)
      (let* ((default-directory (file-name-as-directory omacs-sched-test--root))
             (file (expand-file-name "omacs-sched.service" omacs-sched-test--root))
             (emacs (expand-file-name invocation-name invocation-directory))
             (missing-start (concat "Command " emacs " is not executable")))
        (omacs-sched-test--write file (omacs-sched-unit-text))
        (with-temp-buffer
          (let ((status (call-process analyze nil '(t t) nil "--user" "verify" file)))
            (ert-info ((buffer-string))
              (should (integerp status))
              (should-not (string-search "Failed to initialize manager" (buffer-string)))
              (dolist (line (split-string (buffer-string) "\n" t))
                (when (and (string-search "omacs-sched.service" line)
                           (not (string-search missing-start line)))
                  (ert-fail line))))))))))

(ert-deftest omacs-sched-test-doctor-optional-service ()
  "Treat an uninstalled or externally supervised scheduler as optional."
  (omacs-sched-test--with-store
    (let ((not-set-up '((info . "Scheduled tasks are not set up; M-x omacs-sched-install-service installs the service"))))
      (should (equal (omacs-sched-doctor) not-set-up))
      (make-directory omacs-sched-directory)
      (should (equal (omacs-sched-doctor) not-set-up)))
    (omacs-sched-test--task "digest" 1)
    (let ((findings (omacs-sched-doctor)))
      (should (equal (mapcar #'car findings) '(warn)))
      (should (string-search "1 scheduled task definition" (cdar findings)))
      (should (string-search "M-x omacs-sched-install-service" (cdar findings)))
      (omacs-sched-test--heartbeat :tick (- omacs-sched-test--now 200))
      (should (equal (omacs-sched-doctor) findings)))
    (omacs-sched-test--heartbeat :started (1+ omacs-sched-test--now))
    (let ((findings (omacs-sched-doctor)))
      (should (equal (mapcar #'car findings) '(ok)))
      (should (string-search "another supervisor" (cdar findings))))))

(ert-deftest omacs-sched-test-doctor ()
  "Diagnose the service, stale init, agenda overlap, orphan runs and default preset."
  (omacs-sched-test--with-store
    (let* ((omacs-sched-systemctl-program (omacs-sched-test--systemctl))
           (omacs-sched-omp-program omacs-sched-systemctl-program))
      (omacs-sched-install-service)
      (omacs-sched-test--heartbeat :started (1+ omacs-sched-test--now))
      (setenv "SCHED_TEST_ACTIVE" "0")
      (should-not (cl-find-if (lambda (finding) (memq (car finding) '(warn error))) (omacs-sched-doctor)))
      (delete-file (omacs-sched-store-heartbeat-file))
      ;; An active service without a heartbeat is a finding of its own.
      (should (member (cons 'warn "Scheduler not running; start with systemctl --user start omacs-sched")
                      (omacs-sched-doctor)))
      (setenv "SCHED_TEST_ACTIVE" "3")
      ;; A stopped service is reported once, not again for its missing heartbeat.
      (should (equal (cl-remove-if-not (lambda (finding)
                                         (string-search "systemctl --user start omacs-sched" (cdr finding)))
                                       (omacs-sched-doctor))
                     '((warn . "Scheduler service is stopped; start with systemctl --user start omacs-sched"))))
      (let* ((file (car (omacs-sched-test--task "digest" 1)))
             (org-agenda-files (list file))
             (omacs-sched-max-parallel 8))
        (omacs-sched-test--write-run "5c0d8f8e-3a44-4f6e-9a3b-000000000012" "ok" 20)
        (omacs-sched-test--write (expand-file-name "presets/default.org" omacs-sched-directory) "ignored")
        (let ((findings (mapcar #'cdr (omacs-sched-doctor))))
          (dolist (fragment '("service is stopped" "does not match current options" "Org agenda"
                              "has no task definition" "presets/default.org is ignored"))
            (should (cl-some (lambda (line) (string-search fragment line)) findings))))))))

(defun omacs-sched-test--wait (predicate seconds &optional process)
  "Wait for PREDICATE, allowing PROCESS output for up to SECONDS."
  (let ((end (+ (float-time) seconds)))
    (while (and (not (funcall predicate)) (< (float-time) end))
      (accept-process-output process 0.05))
    (funcall predicate)))

(defun omacs-sched-test--request (form)
  "Return the callback arguments from a request sending FORM."
  (let ((calls 0) result process)
    (unwind-protect
        (progn
          (setq process (omacs-sched-request form (lambda (&rest args) (cl-incf calls) (setq result args))))
          (should (omacs-sched-test--wait (lambda () result) 8))
          (should (= calls 1))
          (when (processp process)
            (should-not (process-live-p process))
            (should-not (buffer-live-p (process-buffer process))))
          result)
      (when (and (processp process) (process-live-p process)) (delete-process process)))))

(ert-deftest omacs-sched-test-private-daemon-requests ()
  "Read replies and errors, bound the wait for a busy server, and handle no server."
  (omacs-sched-test--with-store
    (should (string-search "systemctl --user start omacs-sched" (cadr (omacs-sched-test--request 't))))
    (omacs-sched-test--heartbeat)
    (should (string-search "systemctl --user start omacs-sched" (cadr (omacs-sched-test--request 't))))
    (with-file-modes #o700 (make-directory (getenv "XDG_RUNTIME_DIR") t))
    (let* ((name "sched-test")
           (socket (expand-file-name (concat "emacs/" name) (getenv "XDG_RUNTIME_DIR")))
           (output (generate-new-buffer " *sched-test daemon*"))
           (init (expand-file-name "emacs" omacs-sched-test--root))
           (default-directory omacs-sched-test--root)
           daemon)
      (unwind-protect
          (progn
            (setq daemon (make-process :name name :buffer output :noquery t :connection-type 'pipe
                                       :command (list (expand-file-name invocation-name invocation-directory)
                                                      "-Q" (concat "--fg-daemon=" name) "--init-directory" init)))
            (unless (omacs-sched-test--wait (lambda () (file-exists-p socket)) 5 daemon)
              (ert-fail (with-current-buffer output (buffer-string))))
            (omacs-sched-test--heartbeat :pid (process-id daemon) :socket socket)
            (should (equal (omacs-sched-test--request '(list 'queued "réponse" 4)) '(t (queued "réponse" 4))))
            (should (equal (omacs-sched-test--request '(error "Deliberate request failure"))
                           '(nil "Deliberate request failure")))
            (let* ((omacs-sched-request-timeout 0.5)
                   (start (float-time))
                   (reply (omacs-sched-test--request '(progn (sleep-for 9) 'too-late))))
              (should-not (car reply))
              (should (string-search "within 0.5 seconds" (cadr reply)))
              (should (< (- (float-time) start) 4))))
        (when daemon
          (delete-process daemon)
          (should-not (process-live-p daemon)))
        (kill-buffer output)))))

(defun omacs-sched-test--decline-actions ()
  "Check that the current Org source block and link ask and do not run."
  (let (questions)
    (cl-letf (((symbol-function 'yes-or-no-p) (lambda (question) (push question questions) nil)))
      (goto-char (point-min))
      (search-forward "#+begin_src emacs-lisp")
      (org-babel-execute-src-block)
      (search-forward "[[elisp:")
      (backward-char 2)
      (should-error (org-open-at-point) :type 'user-error))
    (should (= (length questions) 2))
    (should (string-search "Evaluate this emacs-lisp code block" (cadr questions)))
    (should (string-search "as Elisp" (car questions)))
    (should-not omacs-sched-test--ran)))

(ert-deftest omacs-sched-test-generated-autoloads ()
  "Leave ordinary Org lazy and guard files of the store from fresh Emacs."
  (omacs-sched-test--with-store
    (let* ((default-directory omacs-sched-test--root)
           (source (file-name-directory (locate-library "omacs-sched.el")))
           (copy (expand-file-name "package/"))
           (autoloads (expand-file-name "omacs-autoloads.el" copy))
           (init (expand-file-name "emacs/"))
           (outside (omacs-sched-test--write (expand-file-name "outside.org") "* Ordinary Org\n"))
           (definition (car (omacs-sched-test--task "digest" 1)))
           (run (omacs-sched-test--write
                 (expand-file-name "runs/task/20261129T120000Z-local.org" omacs-sched-directory)
                 "* Run output\n")))
      (make-directory copy)
      (dolist (file (directory-files source t "\\`omacs-sched.*\\.el\\'"))
        (copy-file file copy))
      (loaddefs-generate copy autoloads)
      (with-temp-buffer
        (let ((status
               (call-process
                (expand-file-name invocation-name invocation-directory)
                nil t nil "-Q" "--batch" "--init-directory" init "-L" copy
                "-l" autoloads "-l" "ert" "--eval"
                (prin1-to-string
                 `(progn
                    (should (memq 'omacs-sched-org-guard-h org-mode-hook))
                    (should (boundp 'omacs-sched-directory))
                    (should-not (featurep 'omacs-sched))
                    (setq omacs-sched-directory ,omacs-sched-directory
                          omacs-sched-omp-program ,omacs-sched-omp-program)
                    (with-current-buffer (find-file-noselect ,outside)
                      (should (eq major-mode 'org-mode))
                      (should-not (featurep 'omacs-sched)))
                    (setq-default org-confirm-babel-evaluate nil)
                    (with-current-buffer (find-file-noselect ,definition)
                      (should (featurep 'omacs-sched))
                      (should (eq org-confirm-babel-evaluate t))
                      (should omacs-sched-edit-mode))
                    (with-current-buffer (find-file-noselect ,run)
                      (should buffer-read-only)
                      (should omacs-sched-untrusted)
                      (should untrusted-content)))))))
          (unless (eql status 0)
            (ert-fail (buffer-string))))))))

(ert-deftest omacs-sched-test-guard-run-files-and-mode-restart ()
  "Guard both run-file forms, restore the guard on restart, and leave other Org alone."
  (omacs-sched-test--with-store
    (let ((org-confirm-babel-evaluate nil)
          (org-link-elisp-confirm-function nil)
          (org-link-shell-confirm-function nil)
          (org-link-elisp-skip-confirm-regexp ".")
          (org-link-shell-skip-confirm-regexp ".")
          (enable-local-variables :all)
          (enable-local-eval t)
          (omacs-sched-test--ran nil)
          (previews 0)
          (body (concat "* Report\n#+STARTUP: inlineimages latexpreview\n"
                        "#+begin_src emacs-lisp\n(setq omacs-sched-test--ran 'source)\n#+end_src\n"
                        "[[elisp:(setq omacs-sched-test--ran 'link)][do not run]]\n")))
      (cl-letf (((symbol-function 'org-link-preview) (lambda (&rest _) (cl-incf previews)))
                ((symbol-function 'org-latex-preview) (lambda (&rest _) (cl-incf previews)))
                ((symbol-function 'org-display-inline-images) (lambda (&rest _) (cl-incf previews))))
        (dolist (status '("ok" "running"))
          (let ((file (expand-file-name (concat "runs/task/20261129T120000Z-" status ".org")
                                        omacs-sched-directory)))
            (omacs-sched-test--write
             file (concat ":PROPERTIES:\n:STATUS: " status "\n:END:\n#+title: Guarded\n\n" body
                          "\n# Local " "Variables:\n# mode: text\n# eval: (setq omacs-sched-test--ran 'locals)\n# End:\n"
                          (when (equal status "ok") "\f\n")))
            (with-current-buffer (find-file-noselect file)
              (should (eq major-mode 'org-mode))
              (should buffer-read-only)
              (should untrusted-content)
              (should (eq org-link-shell-confirm-function #'yes-or-no-p))
              (should (equal org-link-shell-skip-confirm-regexp ""))
              (omacs-sched-test--decline-actions))))
        (should (zerop previews)))
      (with-current-buffer
          (find-file-noselect (omacs-sched-test--write
                               (expand-file-name "other/runs/task/20261129T120000Z-local.org" omacs-sched-test--root)
                               "#+title: Not a scheduled run\n"))
        (should (eq major-mode 'org-mode))
        (should-not omacs-sched-untrusted)
        (should-not buffer-read-only)
        (should-not org-confirm-babel-evaluate))
      (with-temp-buffer
        (setq-local omacs-sched-untrusted t)
        (org-mode)
        (insert (string-replace "#+STARTUP: inlineimages latexpreview\n" "" body))
        (call-interactively #'org-mode)
        (should omacs-sched-untrusted)
        (omacs-sched-test--decline-actions)))))

(provide 'omacs-sched-test)
;;; omacs-sched-test.el ends here
