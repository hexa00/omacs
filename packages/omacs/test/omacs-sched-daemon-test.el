;;; omacs-sched-daemon-test.el --- Test the headless scheduler  -*- lexical-binding: t; -*-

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

;; Exercise scheduling with a controlled clock, then exercise the real
;; request, crash and shutdown paths in private headless Emacs processes.

;;; Code:

(require 'ert)
(require 'omacs-sched-daemon)
(require 'omacs-test)

(defconst omacs-sched-daemon-test--directory
  (file-name-directory (or load-file-name buffer-file-name)))
(defconst omacs-sched-daemon-test--package
  (file-name-directory (directory-file-name omacs-sched-daemon-test--directory)))
(defconst omacs-sched-daemon-test--base 1795856400) ; 2026-11-28 09:00 UTC
(defvar omacs-sched-daemon-test--now)
(defvar omacs-sched-daemon-test--log)

(defmacro omacs-sched-daemon-test--isolated (&rest body)
  "Run BODY with a private store, scheduler state, and replay process."
  (declare (indent 0) (debug t))
  `(let* ((root (make-temp-file "omacs-daemon-test-" t))
          (default-directory (file-name-as-directory root))
          (omacs-sched-directory (expand-file-name "store/"))
          (omacs-sched-state-directory (expand-file-name "state/"))
          (omacs-sched-run-sessions-directory (expand-file-name "sessions/"))
          (omacs-sched-host "test-host")
          (omacs-sched-omp-program (expand-file-name "fake-omp" omacs-sched-daemon-test--directory))
          (omacs-sched-omp-extra-args nil)
          (omacs-sched-daily-budget nil)
          (omacs-sched-suspend-after nil)
          (omacs-sched-max-parallel 4)
          (omacs-sched-late-limit 300)
          (omacs-sched-flush-interval 0.02)
          (omacs-sched-run-kill-delay 0.1)
          (omacs-sched-daemon-test--now omacs-sched-daemon-test--base)
          (omacs-sched-clock-function (lambda () omacs-sched-daemon-test--now))
          (omacs-sched-daemon-test--log nil)
          (omacs-sched-log-function (lambda (line) (push line omacs-sched-daemon-test--log)))
          (omacs-sched-daemon--tasks (make-hash-table :test #'equal))
          (omacs-sched-daemon--cursors (make-hash-table :test #'equal))
          (omacs-sched-daemon--running (make-hash-table :test #'equal))
          (omacs-sched-daemon--kept (make-hash-table :test #'equal))
          (omacs-sched-daemon--dropped (make-hash-table :test #'equal))
          (omacs-sched-daemon--purging (make-hash-table :test #'equal))
          (omacs-sched-daemon--snapshot nil)
          (omacs-sched-daemon--queue nil)
          (omacs-sched-daemon--dispatching nil)
          (omacs-sched-daemon--stopping nil)
          (omacs-sched-daemon--started nil)
          (omacs-sched-daemon--boot nil)
          (omacs-sched-daemon--tick-time nil)
          (omacs-sched-daemon--tick-timer nil)
          (omacs-sched-daemon--settle-timer nil)
          (omacs-sched-daemon--watches nil)
          (omacs-sched-daemon--heartbeat nil)
          (omacs-sched-daemon--day-cost 0.0)
          (process-environment (copy-sequence process-environment)))
     (setenv "HOME" root)
     (setenv "XDG_CONFIG_HOME" (expand-file-name "config/"))
     (setenv "XDG_STATE_HOME" (expand-file-name "xdg-state/"))
     (setenv "TZ" "UTC")
     (setenv "OMACS_FAKE_PRINT" nil)
     (setenv "OMACS_FAKE_PRINT_LOG" nil)
     (setenv "OMACS_FAKE_PRINT_SCALE" "0")
     (omacs-test-check-scheduler-resources
      (lambda ()
        (unwind-protect
            (progn
              (make-directory omacs-sched-state-directory)
              ,@body)
          (unwind-protect
              (omacs-sched-daemon--stop)
            (delete-directory root t)))))))

(defun omacs-sched-daemon-test--id (number)
  "Return a test task ID for NUMBER."
  (format "00000000-0000-4000-8000-%012d" number))

(defun omacs-sched-daemon-test--time (minute)
  "Return the time MINUTE minutes after the timeline origin."
  (+ omacs-sched-daemon-test--base (* minute 60)))

(cl-defun omacs-sched-daemon-test--task
    (number schedule &key (model "ok-org") (mtime 0) extra disabled title (prompt "Private prompt."))
  "Write NUMBER's definition with SCHEDULE, MODEL and an optional TITLE.
Set MTIME in timeline minutes, add EXTRA properties, DISABLED and PROMPT."
  (let ((file (expand-file-name (format "%02d.org" number) omacs-sched-directory)))
    (make-directory omacs-sched-directory t)
    (with-temp-file file
      (insert (format (concat ":PROPERTIES:\n:ID: %s\n:ENABLED: %s\n:SCHEDULE: %s\n:ZONE: UTC\n"
                              "%s:DIRECTORY: %s\n:MAX_TIME: 60s\n:MAX_COST: 1.00\n%s:END:\n"
                              "#+title: %s\n#+description: Fixture task.\n* Prompt\n%s\n")
                      (omacs-sched-daemon-test--id number) (if disabled "no" "yes") schedule
                      (if model (format ":MODEL: fake/%s\n" model) "")
                      default-directory (or extra "") (or title (format "Task %s" number)) prompt)))
    (set-file-times file (seconds-to-time (omacs-sched-daemon-test--time mtime)))
    file))

(defun omacs-sched-daemon-test--tick (minute)
  "Tick as if MINUTE minutes had elapsed."
  (setq omacs-sched-daemon-test--now (omacs-sched-daemon-test--time minute))
  (omacs-sched-daemon-tick omacs-sched-daemon-test--now))

(defun omacs-sched-daemon-test--until (predicate &optional seconds)
  "Wait for PREDICATE for at most SECONDS, or three seconds by default."
  (let ((limit (+ (float-time) (or seconds 3))) result)
    (while (and (not (setq result (funcall predicate))) (< (float-time) limit))
      (accept-process-output nil 0.01))
    (should result)))

(defun omacs-sched-daemon-test--idle ()
  "Wait for the daemon to finish and publish its idle state."
  (omacs-sched-daemon-test--until (lambda () (zerop (hash-table-count omacs-sched-daemon--running)))))

(defun omacs-sched-daemon-test--restart ()
  "Forget volatile scheduler state, leaving the store intact."
  (omacs-sched-daemon-test--idle)
  (mapc #'clrhash (list omacs-sched-daemon--tasks omacs-sched-daemon--cursors
                       omacs-sched-daemon--dropped))
  (setq omacs-sched-daemon--snapshot nil
        omacs-sched-daemon--started nil))

(defun omacs-sched-daemon-test--runs (number)
  "Return run records for task NUMBER."
  (omacs-sched-store-runs (omacs-sched-daemon-test--id number)))

(defun omacs-sched-daemon-test--properties (number key)
  "Return the values of KEY for task NUMBER's run records."
  (mapcar (lambda (run) (omacs-sched-store-header-get (plist-get run :header) key))
          (omacs-sched-daemon-test--runs number)))

(defun omacs-sched-daemon-test--slot (minute)
  "Return the timestamp of a slot MINUTE minutes after the origin."
  (omacs-sched-store-iso (omacs-sched-daemon-test--time minute)))

(defun omacs-sched-daemon-test--state (key)
  "Assert the heartbeat on disk is current, then return its KEY."
  (let ((value (omacs-sched-store-read-heartbeat)))
    (should value)
    (should (equal value (omacs-sched-daemon-status)))
    (plist-get value key)))

(defun omacs-sched-daemon-test--dropped (number minute reason)
  "Assert NUMBER's latest dropped slot was MINUTE for REASON."
  (should (equal (assoc (omacs-sched-daemon-test--id number)
                        (omacs-sched-daemon-test--state :dropped))
                 (list (omacs-sched-daemon-test--id number)
                       (omacs-sched-daemon-test--time minute) reason))))

(defun omacs-sched-daemon-test--claim (number minute host)
  "Create a durable claim for task NUMBER at MINUTE on HOST."
  (let ((omacs-sched-host host)
        (time (omacs-sched-daemon-test--slot minute)))
    (omacs-sched-store-create-run
     (omacs-sched-daemon-test--id number) (omacs-sched-daemon-test--time minute)
     `(("HOST" . ,host) ("SLOT" . ,time) ("STARTED" . ,time) ("TRIGGER" . "schedule"))
     "Existing slot claim")))

(ert-deftest omacs-sched-daemon-test-late-coalesced-and-once ()
  (omacs-sched-daemon-test--isolated
    (omacs-sched-daemon-test--task 1 "cron 15,30,45 * * * *")
    (omacs-sched-daemon-test--task 2 "cron 14,29,44 * * * *")
    (omacs-sched-daemon-test--task 3 "cron 14,29,44 * * * *" :extra ":CATCH_UP: once\n")
    (omacs-sched-daemon-test--task 4 "once 2026-11-28 09:40"
                                  :extra ":CATCH_UP: once\n")
    (omacs-sched-daemon-test--tick 50)
    (omacs-sched-daemon-test--idle)
    (should (= (omacs-sched-daemon-test--state :tick) (omacs-sched-daemon-test--time 50)))
    (should (equal (omacs-sched-daemon-test--properties 1 "TRIGGER") '("schedule")))
    (should (equal (omacs-sched-daemon-test--properties 1 "SLOT")
                   (list (omacs-sched-daemon-test--slot 45))))
    (should-not (omacs-sched-daemon-test--runs 2))
    (omacs-sched-daemon-test--dropped 2 44 'missed)
    (should (equal (omacs-sched-daemon-test--properties 3 "TRIGGER") '("catch-up")))
    (should (equal (omacs-sched-daemon-test--properties 3 "SLOT")
                   (list (omacs-sched-daemon-test--slot 44))))
    (omacs-sched-daemon-test--restart)
    (omacs-sched-daemon-test--tick 51)
    (should (= 1 (length (omacs-sched-daemon-test--runs 4))))
    (should (equal (omacs-sched-daemon-test--properties 4 "TRIGGER") '("catch-up")))))

(ert-deftest omacs-sched-daemon-test-restart-cursors-and-retention ()
  (omacs-sched-daemon-test--isolated
    (let ((options ":CATCH_UP: once\n:KEEP: 1\n")
          (schedule "cron */15 * * * *"))
      (omacs-sched-daemon-test--task 1 schedule :extra options)
      (omacs-sched-daemon-test--task 2 schedule :extra options)
      (omacs-sched-daemon-test--tick 15)
      (omacs-sched-daemon-test--idle)
      (omacs-sched-daemon-test--task 1 schedule :extra options :mtime 30)
      (omacs-sched-daemon-test--task 2 schedule :extra options :mtime 46)
      (setq omacs-sched-daemon-test--now (omacs-sched-daemon-test--time 46))
      (should (stringp (omacs-sched-daemon-run (omacs-sched-daemon-test--id 1) (omacs-sched-now))))
      (omacs-sched-daemon-test--idle)
      ;; Retention must keep the newest slot even with a newer manual result.
      (should (equal (omacs-sched-daemon-test--properties 1 "SLOT")
                     (list nil (omacs-sched-daemon-test--slot 15))))
      (omacs-sched-daemon-test--claim 1 45 "other-host")
      (omacs-sched-daemon-test--restart)
      (omacs-sched-daemon-test--tick 55)
      (omacs-sched-daemon-test--idle)
      (should (equal (omacs-sched-daemon-test--properties 1 "SLOT")
                     (mapcar #'omacs-sched-daemon-test--slot '(45 45))))
      (should (member "catch-up" (omacs-sched-daemon-test--properties 1 "TRIGGER")))
      (should (equal (omacs-sched-daemon-test--properties 2 "SLOT")
                     (list (omacs-sched-daemon-test--slot 15))))
      (omacs-sched-daemon-test--restart)
      (omacs-sched-daemon-test--tick 10)
      (omacs-sched-daemon-test--tick 45)
      (should (= 2 (length (omacs-sched-daemon-test--runs 1))))
      ;; Restoring an older definition must not lower the in-memory cursor.
      (omacs-sched-daemon-test--task 1 schedule :extra options :mtime 1 :prompt "Restored.")
      (omacs-sched-daemon-test--tick 45)
      (should (= 2 (length (omacs-sched-daemon-test--runs 1)))))))

(ert-deftest omacs-sched-daemon-test-overlap-and-queue-order ()
  (omacs-sched-daemon-test--isolated
    (let ((omacs-sched-max-parallel 1)
          (first (omacs-sched-daemon-test--id 1))
          (second (omacs-sched-daemon-test--id 2))
          (third (omacs-sched-daemon-test--id 3)))
      (omacs-sched-daemon-test--task 1 "cron * * * * *" :model "daemon-hold" :extra ":OVERLAP: queue\n")
      (omacs-sched-daemon-test--task 2 "cron * * * * *" :model "daemon-hold")
      (omacs-sched-daemon-test--task 3 "cron * * * * *" :model "daemon-hold")
      (omacs-sched-daemon-test--tick 1)
      (should (equal (mapcar #'car (omacs-sched-daemon-test--state :running)) (list first)))
      (should (equal (omacs-sched-daemon-test--state :queue) (list second third)))
      (omacs-sched-daemon-test--tick 2)
      (omacs-sched-daemon-test--tick 3)
      (omacs-sched-daemon-test--dropped 1 2 'overlap)
      (omacs-sched-daemon-test--dropped 2 3 'overlap)
      (should (equal (omacs-sched-daemon-test--state :kept) (list first)))
      (omacs-sched-run-stop (gethash first omacs-sched-daemon--running))
      (omacs-sched-daemon-test--until (lambda () (gethash second omacs-sched-daemon--running)))
      (should (equal (omacs-sched-daemon-test--state :queue) (list third first)))
      (omacs-sched-run-stop (gethash second omacs-sched-daemon--running))
      (omacs-sched-daemon-test--until (lambda () (gethash third omacs-sched-daemon--running)))
      (omacs-sched-run-stop (gethash third omacs-sched-daemon--running))
      (omacs-sched-daemon-test--until (lambda () (gethash first omacs-sched-daemon--running)))
      (should-not (omacs-sched-daemon-test--state :queue))
      (should-not (omacs-sched-daemon-test--state :kept))
      (should (equal (omacs-sched-daemon-test--properties 1 "SLOT")
                     (mapcar #'omacs-sched-daemon-test--slot '(3 1)))))))

(ert-deftest omacs-sched-daemon-test-overlap-restart-without-claim ()
  (omacs-sched-daemon-test--isolated
    (omacs-sched-daemon-test--task 1 "cron */15 * * * *" :model "daemon-hold")
    (let ((id (omacs-sched-daemon-test--id 1)))
      (omacs-sched-daemon-test--tick 15)
      (omacs-sched-daemon-test--tick 30)
      (omacs-sched-daemon-test--dropped 1 30 'overlap)
      (omacs-sched-run-stop (gethash id omacs-sched-daemon--running))
      (omacs-sched-daemon-test--restart)
      (omacs-sched-daemon-test--tick 34)
      (should (equal (omacs-sched-daemon-test--properties 1 "SLOT")
                     (mapcar #'omacs-sched-daemon-test--slot '(30 15))))
      (omacs-sched-run-stop (gethash id omacs-sched-daemon--running))
      (omacs-sched-daemon-test--restart)
      (omacs-sched-daemon-test--tick 34)
      (should-not (omacs-sched-daemon-test--state :running))
      (should (= 2 (length (omacs-sched-daemon-test--runs 1)))))))

(ert-deftest omacs-sched-daemon-test-changed-definitions-and-presets ()
  (omacs-sched-daemon-test--isolated
    (let* ((omacs-sched-max-parallel 1)
           (schedule "cron * * * * *")
           (first (omacs-sched-daemon-test--id 1))
           (removed (omacs-sched-daemon-test--task 4 schedule))
           (preset (expand-file-name "presets/slow.org" omacs-sched-directory)))
      (omacs-sched-daemon-test--task 1 schedule :model "daemon-hold")
      (omacs-sched-daemon-test--task 2 schedule)
      (omacs-sched-daemon-test--task 3 schedule)
      (make-directory (file-name-directory preset))
      (with-temp-file preset (insert ":PROPERTIES:\n:MODEL: fake/ok-org\n:END:\n"))
      (omacs-sched-daemon-test--task 5 schedule :model nil :extra ":PRESET: slow\n")
      (omacs-sched-daemon-test--tick 1)
      (should (= 4 (length (omacs-sched-daemon-test--state :queue))))
      (omacs-sched-daemon-test--task 2 schedule :prompt "Edited." :mtime 1)
      (omacs-sched-daemon-test--task 3 schedule :disabled t :mtime 1)
      (delete-file removed)
      (with-temp-file preset (insert ":PROPERTIES:\n:MODEL: fake/bad-model\n:END:\n"))
      (omacs-sched-run-stop (gethash first omacs-sched-daemon--running))
      (omacs-sched-daemon-test--idle)
      (should-not (omacs-sched-daemon-test--state :queue))
      (dolist (number '(2 3 4 5))
        (omacs-sched-daemon-test--dropped number 1 'changed)
        (should-not (omacs-sched-daemon-test--runs number))))))

(ert-deftest omacs-sched-daemon-test-reread-before-start ()
  (omacs-sched-daemon-test--isolated
    (let ((original (symbol-function 'omacs-sched-store-read-task)) changed)
      (omacs-sched-daemon-test--task 1 "cron * * * * *")
      (omacs-sched-daemon--refresh)
      ;; Change the file after the mtime comparison but before the run reread.
      (cl-letf (((symbol-function 'omacs-sched-store-read-task)
                 (lambda (file)
                   (unless changed
                     (setq changed t)
                     (omacs-sched-daemon-test--task 1 "cron * * * * *" :disabled t :mtime 1))
                   (funcall original file))))
        (omacs-sched-daemon-test--tick 1))
      (should changed)
      (omacs-sched-daemon-test--dropped 1 1 'changed)
      (should-not (omacs-sched-daemon-test--runs 1)))))

(ert-deftest omacs-sched-daemon-test-claimed-slot-and-failed-start-do-not-stall ()
  (omacs-sched-daemon-test--isolated
    (let ((omacs-sched-max-parallel 1)
          (first (omacs-sched-daemon-test--id 1))
          (schedule "cron * * * * *"))
      (omacs-sched-daemon-test--task 1 schedule :model "daemon-hold")
      (omacs-sched-daemon-test--task 2 schedule :extra ":OVERLAP: queue\n")
      (omacs-sched-daemon-test--task 3 schedule)
      (let ((default-directory (expand-file-name "missing/")))
        ;; The definition is valid, but its working directory does not exist.
        (omacs-sched-daemon-test--task 4 schedule))
      (omacs-sched-daemon-test--tick 1)
      (omacs-sched-daemon-test--tick 2)
      (omacs-sched-daemon-test--claim 2 1 omacs-sched-host)
      (omacs-sched-run-stop (gethash first omacs-sched-daemon--running))
      (omacs-sched-daemon-test--idle)
      (should (equal (omacs-sched-daemon-test--properties 2 "SLOT")
                     (mapcar #'omacs-sched-daemon-test--slot '(2 1))))
      (should (equal (omacs-sched-daemon-test--properties 3 "STATUS") '("ok")))
      (should (equal (omacs-sched-daemon-test--properties 4 "STATUS") '("failed")))
      (should (string-prefix-p "DIRECTORY:" (car (omacs-sched-daemon-test--properties 4 "ERROR"))))
      (should-not (omacs-sched-daemon-test--state :queue))
      (should-not (omacs-sched-daemon-test--state :kept)))))

(ert-deftest omacs-sched-daemon-test-spending-guards-and-retention ()
  (omacs-sched-daemon-test--isolated
    (let ((omacs-sched-suspend-after 3)
          (id (omacs-sched-daemon-test--id 1)))
      (omacs-sched-daemon-test--task 1 "cron * * * * *" :model "bad-model" :extra ":KEEP: 0\n")
      (dolist (minute '(1 2 3 4))
        (omacs-sched-daemon-test--tick minute)
        (omacs-sched-daemon-test--idle))
      (should (equal (omacs-sched-daemon-test--properties 1 "STATUS") '("failed" "failed" "failed")))
      (omacs-sched-daemon-test--dropped 1 4 'suspended)
      (should (stringp (omacs-sched-daemon-run id (omacs-sched-now))))
      (omacs-sched-daemon-test--idle)
      (should (equal (car (omacs-sched-daemon-test--properties 1 "TRIGGER")) "manual"))
      (should-not (car (omacs-sched-daemon-test--properties 1 "SLOT")))
      (should (= (gethash id omacs-sched-daemon--cursors) (omacs-sched-daemon-test--time 4)))
      (omacs-sched-daemon-test--tick 5)
      (omacs-sched-daemon-test--idle)
      (should (equal (car (omacs-sched-daemon-test--properties 1 "SLOT"))
                     (omacs-sched-daemon-test--slot 5)))))
  (omacs-sched-daemon-test--isolated
    (let ((omacs-sched-max-parallel 1)
          (omacs-sched-daily-budget 0.01))
      (omacs-sched-daemon-test--task 1 "cron * * * * *" :model "cost" :extra ":KEEP: 0\n")
      (omacs-sched-daemon-test--task 2 "cron 2 * * * *" :model "cost" :extra ":KEEP: 0\n")
      (omacs-sched-daemon-test--tick 1)
      (omacs-sched-daemon-test--idle)
      (should (> (omacs-sched-daemon-test--state :budget-left) 0))
      (should (< (omacs-sched-daemon-test--state :budget-left) 0.01))
      (omacs-sched-daemon-test--tick 2)
      (omacs-sched-daemon-test--idle)
      (should (= 2 (length (omacs-sched-daemon-test--runs 1))))
      (should-not (omacs-sched-daemon-test--runs 2))
      (omacs-sched-daemon-test--dropped 2 2 'budget)
      (should (= (omacs-sched-daemon-test--state :tick) (omacs-sched-daemon-test--time 2)))
      (should (= (omacs-sched-daemon-test--state :budget-left) 0.0))
      (omacs-sched-daemon-test--tick 3)
      (omacs-sched-daemon-test--dropped 1 3 'budget)
      (should (stringp (omacs-sched-daemon-run (omacs-sched-daemon-test--id 2) (omacs-sched-now))))
      (omacs-sched-daemon-test--idle)
      (should (= 1 (length (omacs-sched-daemon-test--runs 2))))
      (should (= 2 (omacs-sched-daemon-purge (omacs-sched-daemon-test--id 1) (omacs-sched-now))))
      (should (> (omacs-sched-daemon-test--state :budget-left) 0)))))

(ert-deftest omacs-sched-daemon-test-heartbeat-publishes-cached-spend ()
  (omacs-sched-daemon-test--isolated
    (let* ((omacs-sched-daily-budget 5.0)
           (scans 0)
           (count-scan (lambda (&rest _) (cl-incf scans))))
      (advice-add 'omacs-sched-store-day-cost :before count-scan)
      (unwind-protect
          (progn
            (omacs-sched-daemon-test--tick 1)
            (should (= scans 1))
            (omacs-sched-daemon--publish)
            (omacs-sched-daemon--publish)
            (should (= scans 1))
            (should (= 5.0 (omacs-sched-daemon-test--state :budget-left)))
            (omacs-sched-daemon-test--tick 2)
            (should (= scans 2)))
        (advice-remove 'omacs-sched-store-day-cost count-scan)))))

(ert-deftest omacs-sched-daemon-test-journal-labels-task-events ()
  (omacs-sched-daemon-test--isolated
    (let* ((id (omacs-sched-daemon-test--id 1))
           (label (format "Repo digest [%s]" id)))
      (omacs-sched-daemon-test--task 1 "cron * * * * *" :model "daemon-hold" :title "Repo digest")
      (omacs-sched-daemon-test--task 2 "invalid" :title "Invalid\a title")
      (omacs-sched-daemon-test--tick 1)
      (omacs-sched-daemon-test--tick 3)
      (let ((run-id (car (omacs-sched-daemon-test--properties 1 "RUN"))))
        (should (omacs-sched-daemon-abort id run-id (omacs-sched-now)))
        (omacs-sched-daemon-test--idle)
        (dolist (prefix (list (concat label ": slot " (omacs-sched-daemon-test--slot 1))
                              (concat label ": dropped " (omacs-sched-daemon-test--slot 3) " (overlap)")
                              (concat label ": dropped slots after ")
                              (format "%s/%s: start" label run-id)
                              (format "%s/%s: end aborted" label run-id)
                              (format "Invalid title [%s]: SCHEDULE:" (omacs-sched-daemon-test--id 2))))
          (should (cl-some (lambda (line) (string-prefix-p prefix line))
                           omacs-sched-daemon-test--log))))
      (should-not (cl-some (lambda (line) (string-search "Private prompt" line))
                           omacs-sched-daemon-test--log)))))

(defun omacs-sched-daemon-test--refused (message function &rest args)
  "Assert FUNCTION with ARGS signals an error containing MESSAGE."
  (let ((err (should-error (apply function args))))
    (should (string-match-p (regexp-quote message) (error-message-string err)))))

(ert-deftest omacs-sched-daemon-test-requests ()
  (omacs-sched-daemon-test--isolated
    (let* ((omacs-sched-max-parallel 1)
           (first (omacs-sched-daemon-test--id 1))
           (second (omacs-sched-daemon-test--id 2))
           (third (omacs-sched-daemon-test--id 3))
           (fourth (omacs-sched-daemon-test--id 4))
           (unknown (omacs-sched-daemon-test--id 5))
           (stamp (omacs-sched-now)))
      (omacs-sched-daemon-test--task 1 "cron * * * * *" :model "daemon-hold" :extra ":OVERLAP: queue\n")
      (omacs-sched-daemon-test--task 2 "manual" :disabled t)
      (omacs-sched-daemon-test--task 3 "invalid")
      (omacs-sched-daemon-test--task 4 "manual" :extra ":HOST: remote-host\n")
      (omacs-sched-daemon-test--tick 0)
      (omacs-sched-daemon-test--refused "expired" #'omacs-sched-daemon-run first (- stamp 6))
      (omacs-sched-daemon-test--refused "Unknown" #'omacs-sched-daemon-run unknown stamp)
      (omacs-sched-daemon-test--refused "Invalid task" #'omacs-sched-daemon-run third stamp)
      (omacs-sched-daemon-test--refused "not for this host" #'omacs-sched-daemon-run fourth stamp)
      (omacs-sched-daemon-test--refused "Invalid task ID" #'omacs-sched-daemon-purge "../x" stamp)
      (let ((run (omacs-sched-daemon-run first stamp)))
        (should (stringp run))
        (should (equal (omacs-sched-daemon-test--state :running) (list (cons first run))))
        (omacs-sched-daemon-test--refused "already running" #'omacs-sched-daemon-run first stamp)
        (should (eq (omacs-sched-daemon-run second stamp) 'queued))
        (should (equal (omacs-sched-daemon-test--state :queue) (list second)))
        (omacs-sched-daemon-test--refused "already queued" #'omacs-sched-daemon-run second stamp)
        (omacs-sched-daemon-test--refused "expired" #'omacs-sched-daemon-unqueue second (- stamp 6))
        (should (eq t (omacs-sched-daemon-unqueue second stamp)))
        (omacs-sched-daemon-test--refused "not queued" #'omacs-sched-daemon-unqueue second stamp)
        (omacs-sched-daemon-test--tick 1)
        (setq stamp (omacs-sched-now))
        (should (equal (omacs-sched-daemon-test--state :kept) (list first)))
        (omacs-sched-daemon-test--refused "No such run" #'omacs-sched-daemon-abort first "wrong" stamp)
        (omacs-sched-daemon-test--refused "expired" #'omacs-sched-daemon-abort first run (- stamp 6))
        (should (eq t (omacs-sched-daemon-abort first run stamp)))
        (should-not (omacs-sched-daemon-test--state :kept)))
      (omacs-sched-daemon-test--idle)
      (should (equal (omacs-sched-daemon-test--properties 1 "STATUS") '("aborted")))
      (should (stringp (omacs-sched-daemon-run second stamp)))
      (omacs-sched-daemon-test--idle)
      (should (equal (omacs-sched-daemon-test--properties 2 "STATUS") '("ok")))
      (let ((run (omacs-sched-daemon-run first stamp)))
        (omacs-sched-daemon-test--refused "expired" #'omacs-sched-daemon-purge first (- stamp 6))
        (should (= 1 (omacs-sched-daemon-purge first stamp)))
        (should (equal (omacs-sched-daemon-test--properties 1 "STATUS") '("running")))
        (should (file-directory-p (omacs-sched-store-run-state-directory first run)))
        (should (omacs-sched-daemon-abort first run stamp))
        (omacs-sched-daemon-test--idle)
        (should-not (file-exists-p (omacs-sched-store-run-state-directory first run)))
        (should-not (omacs-sched-daemon-test--runs 1)))
      (should-not (omacs-sched-daemon-test--state :running))
      (should-not (cl-some (lambda (line) (string-search "Private prompt" line))
                           omacs-sched-daemon-test--log)))))

(ert-deftest omacs-sched-daemon-test-missing-store ()
  (omacs-sched-daemon-test--isolated
    (omacs-sched-daemon-test--tick 0)
    (omacs-sched-daemon-test--tick 1)
    (should-not (omacs-sched-daemon-test--state :store-found))
    (should-not (file-exists-p omacs-sched-directory))
    (should (= 2 (cl-count-if (lambda (line) (string-prefix-p "Store missing: " line))
                              omacs-sched-daemon-test--log)))
    (make-directory omacs-sched-directory)
    (omacs-sched-daemon-test--tick 2)
    (should (omacs-sched-daemon-test--state :store-found))))

(defun omacs-sched-daemon-test--emacs ()
  "Return the executable path of this Emacs."
  (expand-file-name invocation-name invocation-directory))

(cl-defun omacs-sched-daemon-test--prepare-daemon (&key (parallel 1) setup)
  "Write private init settings with PARALLEL run places and extra SETUP forms."
  (let ((runtime (expand-file-name "runtime/"))
        (init (expand-file-name "daemon-init.el")))
    (make-directory runtime)
    (set-file-modes runtime #o700)
    (make-directory (expand-file-name "emacs/"))
    (setenv "XDG_RUNTIME_DIR" runtime)
    (setenv "DISPLAY" nil)
    (setenv "WAYLAND_DISPLAY" nil)
    (with-temp-file init
      (insert ";;; daemon-init.el --- Private test init  -*- lexical-binding: t; -*-\n"
              "(setq native-comp-jit-compilation nil)\n")
      (let ((print-length nil) (print-level nil))
        (prin1 `(progn
                  (add-to-list 'load-path ,omacs-sched-daemon-test--package)
                  (setq omacs-sched-directory ,omacs-sched-directory
                        omacs-sched-state-directory ,omacs-sched-state-directory
                        omacs-sched-run-sessions-directory ,omacs-sched-run-sessions-directory
                        omacs-sched-omp-program ,omacs-sched-omp-program
                        omacs-sched-host ,omacs-sched-host
                        omacs-sched-daily-budget nil
                        omacs-sched-suspend-after nil
                        omacs-sched-max-parallel ,parallel
                        omacs-sched-flush-interval 0.02)
                  (require 'omacs-sched-daemon)
                  ,@setup
                  (omacs-sched-daemon-main))
               (current-buffer))))
    init))

(defun omacs-sched-daemon-test--spawn (name init)
  "Run daemon NAME with private INIT and return its process."
  (let ((buffer (generate-new-buffer " *omacs daemon test*")))
    (make-process :name name :buffer buffer :noquery t :connection-type 'pipe
                  :command (list (omacs-sched-daemon-test--emacs) "-Q" (concat "--fg-daemon=" name)
                                 "--init-directory" (expand-file-name "emacs/") "-l" init))))

(defun omacs-sched-daemon-test--client (socket form)
  "Evaluate FORM on SOCKET, returning the exit status and client output."
  (with-temp-buffer
    (let ((process (make-process
                    :name "omacs scheduler test client" :buffer (current-buffer)
                    :connection-type 'pipe :noquery t :sentinel #'ignore
                    :command (list (expand-file-name "emacsclient" invocation-directory)
                                   "--alternate-editor=false" "--timeout=15"
                                   (concat "--socket-name=" socket)
                                   "--eval" (prin1-to-string form)))))
      (unwind-protect
          (progn
            (omacs-sched-daemon-test--until (lambda () (not (process-live-p process))))
            (cons (process-exit-status process) (buffer-string)))
        (when (process-live-p process) (delete-process process))))))

(defun omacs-sched-daemon-test--eval (socket form)
  "Evaluate FORM successfully on SOCKET and read its returned value."
  (let ((result (omacs-sched-daemon-test--client socket form)))
    (ert-info ((format "Client result for %S: %S" form result))
      (should (eql (car result) 0))
      (car (read-from-string (cdr result))))))

(defun omacs-sched-daemon-test--ready (process socket)
  "Assert PROCESS becomes ready on SOCKET."
  (ert-info ((format "Daemon output: %s"
                     (with-current-buffer (process-buffer process) (buffer-string))))
    (omacs-sched-daemon-test--until
     (lambda ()
       (and (file-exists-p socket)
            (eql (car (omacs-sched-daemon-test--client socket t)) 0))))))

(defun omacs-sched-daemon-test--partial (file)
  "Wait until FILE contains the fixture's partial answer."
  (omacs-sched-daemon-test--until
   (lambda ()
     (when (file-readable-p file)
       (with-temp-buffer
         (insert-file-contents file)
         (search-forward "Partial answer for daemon recovery." nil t))))))

(defun omacs-sched-daemon-test--child (socket id)
  "Get the operating-system PID of ID's replay process through SOCKET."
  (omacs-sched-daemon-test--eval
   socket `(process-id (omacs-sched-run-process (gethash ,id omacs-sched-daemon--running)))))

(defun omacs-sched-daemon-test--child-live-p (pid)
  "Return non-nil if replay process PID can still execute."
  (when-let* ((pid pid) (attrs (process-attributes pid)))
    (not (equal (alist-get 'state attrs) "Z"))))

(defun omacs-sched-daemon-test--stop-child (pid)
  "Stop the replay process PID even if its daemon no longer exists."
  (when (omacs-sched-daemon-test--child-live-p pid)
    (signal-process pid 'SIGTERM)
    (omacs-sched-daemon-test--until
     (lambda () (not (omacs-sched-daemon-test--child-live-p pid))))))

(ert-deftest omacs-sched-daemon-test-duplicate-without-socket ()
  "Refuse a second daemon using only the first one's heartbeat."
  (omacs-sched-daemon-test--isolated
    (let* ((init (omacs-sched-daemon-test--prepare-daemon))
           (name "omacs-sched-ert-heartbeat")
           (socket (expand-file-name (concat "emacs/" name) (getenv "XDG_RUNTIME_DIR")))
           daemon duplicate)
      (unwind-protect
          (progn
            (setq daemon (omacs-sched-daemon-test--spawn name init))
            (omacs-sched-daemon-test--ready daemon socket)
            (delete-file socket)
            (setq duplicate (omacs-sched-daemon-test--spawn name init))
            (omacs-sched-daemon-test--until
             (lambda () (or (not (process-live-p duplicate)) (file-exists-p socket))))
            (with-current-buffer (process-buffer duplicate)
              (ert-info ((buffer-string))
                (should (eq 'exit (process-status duplicate)))
                (should (= 3 (process-exit-status duplicate)))
                (should (string-search "Another scheduler is alive" (buffer-string)))))
            (should (process-live-p daemon))
            (should (= (process-id daemon)
                       (plist-get (omacs-sched-store-read-heartbeat) :pid))))
        (dolist (process (delq nil (list duplicate daemon)))
          (when (process-live-p process)
            (signal-process process 'SIGKILL)
            (omacs-sched-daemon-test--until (lambda () (not (process-live-p process)))))
          (kill-buffer (process-buffer process)))))))

(ert-deftest omacs-sched-daemon-test-real-requests-duplicate-and-recovery ()
  (omacs-sched-daemon-test--isolated
    (let* ((file (omacs-sched-daemon-test--task 1 "manual" :model "daemon-hold"))
           (id (omacs-sched-daemon-test--id 1))
           (queued (omacs-sched-daemon-test--id 2))
           (init (omacs-sched-daemon-test--prepare-daemon))
           (name "omacs-sched-ert")
           (socket (expand-file-name (concat "emacs/" name) (getenv "XDG_RUNTIME_DIR")))
           daemons child)
      (omacs-sched-daemon-test--task 2 "manual")
      (unwind-protect
          (let ((daemon (omacs-sched-daemon-test--spawn name init)))
            (push daemon daemons)
            (omacs-sched-daemon-test--ready daemon socket)
            (let ((result (omacs-sched-daemon-test--client
                           socket `(omacs-sched-daemon-run ,id ,(- (float-time) 6)))))
              (should (eql (car result) 1))
              (should (string-search "Request expired" (cdr result))))
            (should-not (omacs-sched-daemon-test--runs 1))
            (let* ((run (omacs-sched-daemon-test--eval socket `(omacs-sched-daemon-run ,id (float-time))))
                   (record (car (omacs-sched-daemon-test--runs 1)))
                   (run-file (plist-get record :file)))
              (should (equal run (plist-get record :id)))
              (setq child (omacs-sched-daemon-test--child socket id))
              (omacs-sched-daemon-test--partial run-file)
              (should (eq 'queued (omacs-sched-daemon-test--eval
                                   socket `(omacs-sched-daemon-run ,queued (float-time)))))
              (should (eq t (omacs-sched-daemon-test--eval
                             socket `(omacs-sched-daemon-unqueue ,queued (float-time)))))
              (should (eq 'queued (omacs-sched-daemon-test--eval
                                   socket `(omacs-sched-daemon-run ,queued (float-time)))))
              (omacs-sched-daemon-test--task 2 "manual" :disabled t)
              (omacs-sched-daemon-test--until
               (lambda () (not (plist-get (omacs-sched-store-read-heartbeat) :queue))))
              (should-not (omacs-sched-daemon-test--runs 2))
              (let ((heartbeat (omacs-sched-store-read-heartbeat)))
                (let ((duplicate (omacs-sched-daemon-test--spawn name init)))
                  (push duplicate daemons)
                  (omacs-sched-daemon-test--until (lambda () (not (process-live-p duplicate))))
                  (should (= 3 (process-exit-status duplicate)))
                  ;; The first daemon may tick during its rival's startup.
                  (let ((current (omacs-sched-store-read-heartbeat)))
                    (dolist (key '(:pid :started :running))
                      (should (equal (plist-get current key) (plist-get heartbeat key))))))
                (let ((actual (omacs-sched-daemon-test--eval socket '(omacs-sched-daemon-status))))
                  (should (equal (plist-get heartbeat :pid) (plist-get actual :pid)))
                  (should (equal (plist-get actual :running) (list (cons id run))))))
              (signal-process daemon 'SIGKILL)
              (omacs-sched-daemon-test--until (lambda () (not (process-live-p daemon))))
              (omacs-sched-daemon-test--stop-child child)
              (should (equal (omacs-sched-daemon-test--properties 1 "STATUS") '("running")))
              ;; Reconciliation must also find a run with no definition.
              (delete-file file)
              (setq daemon (omacs-sched-daemon-test--spawn name init))
              (push daemon daemons)
              (omacs-sched-daemon-test--ready daemon socket)
              (should (equal (omacs-sched-daemon-test--properties 1 "STATUS") '("interrupted")))
              (let ((result (omacs-sched-store-read-run run-file)))
                (should (plist-get result :final))
                (should (string-search "Partial answer for daemon recovery." (plist-get result :body))))
              (omacs-sched-daemon-test--task 1 "manual" :model "daemon-hold")
              (let ((new-run (omacs-sched-daemon-test--eval
                              socket `(omacs-sched-daemon-run ,id ,(float-time)))))
                (setq child (omacs-sched-daemon-test--child socket id))
                (should (= 1 (omacs-sched-daemon-test--eval
                              socket `(omacs-sched-daemon-purge ,id ,(float-time)))))
                (should (eq t (omacs-sched-daemon-test--eval
                               socket `(omacs-sched-daemon-abort ,id ,new-run ,(float-time)))))
                (omacs-sched-daemon-test--until (lambda () (not (omacs-sched-daemon-test--runs 1)))))
              (omacs-sched-daemon-test--eval socket `(omacs-sched-daemon-run ,id (float-time)))
              (setq child (omacs-sched-daemon-test--child socket id))
              (let ((live (cl-find-if (lambda (entry)
                                       (equal "running" (omacs-sched-store-header-get
                                                         (plist-get entry :header) "STATUS")))
                                     (omacs-sched-daemon-test--runs 1))))
                (should live)
                (omacs-sched-daemon-test--partial (plist-get live :file))
                (signal-process daemon 'SIGTERM)
                (omacs-sched-daemon-test--until (lambda () (not (process-live-p daemon))) 3)
                (should-not (omacs-sched-daemon-test--child-live-p child))
                (let ((result (omacs-sched-store-read-run (plist-get live :file))))
                  (should (equal (omacs-sched-store-header-get (plist-get result :header) "STATUS")
                                 "interrupted"))
                  (should (plist-get result :final))
                  (should (string-search "Partial answer for daemon recovery." (plist-get result :body)))))))
        ;; Stop both sides if an assertion failed before the expected exit.
        (unwind-protect
            (dolist (process daemons)
              (when (process-live-p process)
                (signal-process process 'SIGTERM)
                (let ((limit (+ (float-time) 3)))
                  (while (and (process-live-p process) (< (float-time) limit))
                    (accept-process-output process 0.01)))
                (when (process-live-p process)
                  (signal-process process 'SIGKILL)
                  (omacs-sched-daemon-test--until (lambda () (not (process-live-p process))))))
              (kill-buffer (process-buffer process)))
          (omacs-sched-daemon-test--stop-child child))))))

(ert-deftest omacs-sched-daemon-test-sigterm-with-stop-errors ()
  (omacs-sched-daemon-test--isolated
    (let* ((init (omacs-sched-daemon-test--prepare-daemon
                  :parallel 2
                  :setup '((setq omacs-sched-daemon-stop-grace 0.5)
                           (advice-add 'omacs-sched-run-stop :before
                                       (lambda (_) (error "Injected stop failure"))))))
           (name "omacs-sched-ert-stop-errors")
           (socket (expand-file-name (concat "emacs/" name) (getenv "XDG_RUNTIME_DIR")))
           daemon children records)
      (dolist (number '(1 2))
        (omacs-sched-daemon-test--task number "manual" :model "daemon-hold"))
      (unwind-protect
          (progn
            (setq daemon (omacs-sched-daemon-test--spawn name init))
            (omacs-sched-daemon-test--ready daemon socket)
            (dolist (number '(1 2))
              (let* ((id (omacs-sched-daemon-test--id number))
                     (started (omacs-sched-daemon-test--eval
                               socket `(cons (omacs-sched-daemon-run ,id (float-time))
                                             (process-id
                                              (omacs-sched-run-process
                                               (gethash ,id omacs-sched-daemon--running)))))))
                (push (cdr started) children)
                (let ((file (plist-get (car (omacs-sched-daemon-test--runs number)) :file)))
                  (push (list id (car started) file) records)
                  (omacs-sched-daemon-test--partial file))))
            (signal-process daemon 'SIGTERM)
            (omacs-sched-daemon-test--until (lambda () (not (process-live-p daemon))) 3)
            (should-not (and (eq 'signal (process-status daemon))
                             (= 6 (process-exit-status daemon))))
            (accept-process-output daemon 0.01)
            (let* ((output (with-current-buffer (process-buffer daemon) (buffer-string)))
                   (lines (seq-filter (lambda (line) (string-search "shutdown stop:" line))
                                      (split-string output "\n" t))))
              (ert-info ((format "Daemon output: %s" output))
                (should (= 2 (length lines)))
                (pcase-dolist (`(,id ,run ,file) records)
                  (let* ((result (omacs-sched-store-read-run file))
                         (suffix (format "[%s]/%s: shutdown stop: Injected stop failure" id run)))
                    (should (= 1 (cl-count-if (lambda (line) (string-suffix-p suffix line)) lines)))
                    (should (equal "interrupted" (omacs-sched-store-header-get
                                                  (plist-get result :header) "STATUS")))
                    (should (plist-get result :final))
                    (with-temp-buffer
                      (insert-file-contents file)
                      (goto-char (point-max))
                      (should (looking-back "\n\f\n" (- (point) 3))))))))
            (dolist (pid children)
              (omacs-sched-daemon-test--until
               (lambda () (not (omacs-sched-daemon-test--child-live-p pid))))))
        (unwind-protect
            (when daemon
              (when (process-live-p daemon)
                (signal-process daemon 'SIGKILL)
                (omacs-sched-daemon-test--until (lambda () (not (process-live-p daemon)))))
              (kill-buffer (process-buffer daemon)))
          (mapc #'omacs-sched-daemon-test--stop-child children))))))

(defun omacs-sched-daemon-test--shutdown-request (socket id delay-status)
  "Request shutdown on SOCKET, delaying ID's exit status if DELAY-STATUS."
  (omacs-sched-daemon-test--eval
   socket
   (if delay-status
       ;; Hold the real exit status until Emacs next waits for events, so the
       ;; explicit shutdown finalizer must give SIGCHLD a chance to arrive.
       `(let* ((run (gethash ,id omacs-sched-daemon--running))
               (child (omacs-sched-run-process run))
               (status-function (symbol-function 'process-status))
               visible release)
          (set-process-sentinel child #'ignore)
          (unwind-protect
              (cl-letf (((symbol-function 'process-status)
                         (lambda (process)
                           (let ((status (funcall status-function process)))
                             (if (and (eq process child) (not visible)
                                      (memq status '(exit signal)))
                                 (progn
                                   (unless release
                                     (setq release (run-at-time 0 nil (lambda () (setq visible t)))))
                                   'run)
                               status)))))
                (omacs-sched-daemon-shutdown))
            (when release (cancel-timer release))))
     '(omacs-sched-daemon-shutdown))))

(defun omacs-sched-daemon-test--shutdown (signal-p &optional delay-status)
  "Return the exit status after a shutdown request and optional SIGTERM.
Send SIGTERM if SIGNAL-P and exercise late exit notification if DELAY-STATUS."
  (omacs-sched-daemon-test--isolated
    (let* ((id (omacs-sched-daemon-test--id 1))
           (init (omacs-sched-daemon-test--prepare-daemon))
           (name "omacs-sched-ert-shutdown")
           (socket (expand-file-name (concat "emacs/" name) (getenv "XDG_RUNTIME_DIR")))
           daemon child exit-status)
      (omacs-sched-daemon-test--task 1 "manual" :model "daemon-hold")
      (unwind-protect
          (progn
            (setq daemon (omacs-sched-daemon-test--spawn name init))
            (omacs-sched-daemon-test--ready daemon socket)
            (omacs-sched-daemon-test--eval socket `(omacs-sched-daemon-run ,id (float-time)))
            (setq child (omacs-sched-daemon-test--child socket id))
            (let ((file (plist-get (car (omacs-sched-daemon-test--runs 1)) :file)))
              (omacs-sched-daemon-test--partial file)
              (should (eq t (omacs-sched-daemon-test--shutdown-request socket id delay-status)))
              (let* ((replied (float-time))
                     (result (omacs-sched-store-read-run file))
                     (header (plist-get result :header)))
                (should (equal "interrupted" (omacs-sched-store-header-get header "STATUS")))
                (setq exit-status (omacs-sched-store-header-get header "EXIT"))
                (should (plist-get result :final))
                (with-temp-buffer
                  (insert-file-contents file)
                  (should (string-suffix-p "\n\f\n" (buffer-string))))
                (if signal-p
                    (progn
                      (signal-process daemon 'SIGTERM)
                      (omacs-sched-daemon-test--until (lambda () (not (process-live-p daemon))) 3)
                      (should-not (and (eq 'signal (process-status daemon))
                                       (= 6 (process-exit-status daemon)))))
                  (should (eq t (omacs-sched-daemon-test--eval
                                 socket '(omacs-sched-daemon-shutdown))))
                  (let ((request (omacs-sched-daemon-test--client
                                  socket `(omacs-sched-daemon-run ,id (float-time)))))
                    (should (= 1 (car request)))
                    (should (string-search "Scheduler is stopping" (cdr request))))
                  (omacs-sched-daemon-test--until (lambda () (not (process-live-p daemon)))
                                                  (- (+ replied 8) (float-time)))
                  (should (<= 4 (- (float-time) replied) 8))
                  (should (eq 'exit (process-status daemon)))
                  (should (zerop (process-exit-status daemon))))))
            (should-not (omacs-sched-daemon-test--child-live-p child))
            (accept-process-output daemon 0.01)
            (with-current-buffer (process-buffer daemon)
              (should (= 1 (how-many "^Scheduler stops$" (point-min) (point-max)))))
            exit-status)
        (unwind-protect
            (when daemon
              (when (process-live-p daemon)
                (signal-process daemon 'SIGKILL)
                (omacs-sched-daemon-test--until (lambda () (not (process-live-p daemon)))))
              (kill-buffer (process-buffer daemon)))
          (omacs-sched-daemon-test--stop-child child))))))

(ert-deftest omacs-sched-daemon-test-shutdown-then-sigterm ()
  "Check exit codes after ten shutdown requests before SIGTERM.
Simulate late exit notification once to exercise the race deterministically."
  (let (exit-statuses)
    (dotimes (attempt 10)
      (push (omacs-sched-daemon-test--shutdown t (zerop attempt)) exit-statuses))
    (should (equal exit-statuses (make-list 10 "130")))))

(ert-deftest omacs-sched-daemon-test-shutdown-exits-without-sigterm ()
  "Exit successfully after a shutdown request even without SIGTERM."
  (should (equal (omacs-sched-daemon-test--shutdown nil) "130")))

(ert-deftest omacs-sched-daemon-test-no-interactive-dependencies ()
  (omacs-sched-daemon-test--isolated
    (with-temp-buffer
      (should (eql 0 (call-process
                      (omacs-sched-daemon-test--emacs) nil '(t t) nil "-Q" "--batch"
                      "--init-directory" default-directory "-L" omacs-sched-daemon-test--package
                      "-l" "omacs-sched-daemon"
                      "--eval" "(kill-emacs (if (or (featurep 'org) (featurep 'omacs)) 1 0))"))))))

(provide 'omacs-sched-daemon-test)
;;; omacs-sched-daemon-test.el ends here
