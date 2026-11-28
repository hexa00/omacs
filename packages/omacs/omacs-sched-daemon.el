;;; omacs-sched-daemon.el --- Schedule unattended omp runs  -*- lexical-binding: t; -*-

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

;; Own the scheduling cursors, pending work and run lifetimes in a headless
;; Emacs.  Run files alone carry the record of started slots across restarts.

;;; Code:

(require 'cl-lib)
(require 'filenotify)
(require 'rx)
(require 'server)
(require 'omacs-sched-run)

(cl-defstruct omacs-sched-daemon--job
  "A request to run TASK-ID for SLOT, or manually if SLOT is nil."
  task-id slot trigger)

(defvar omacs-sched-daemon--tasks (make-hash-table :test #'equal))
(defvar omacs-sched-daemon--cursors (make-hash-table :test #'equal))
(defvar omacs-sched-daemon--running (make-hash-table :test #'equal))
(defvar omacs-sched-daemon--kept (make-hash-table :test #'equal))
(defvar omacs-sched-daemon--dropped (make-hash-table :test #'equal))
(defvar omacs-sched-daemon--purging (make-hash-table :test #'equal))
(defvar omacs-sched-daemon--snapshot nil)
(defvar omacs-sched-daemon--queue nil)
(defvar omacs-sched-daemon--dispatching nil)
(defvar omacs-sched-daemon--stopping nil)
(defvar omacs-sched-daemon--started nil)
(defvar omacs-sched-daemon--boot nil)
(defvar omacs-sched-daemon--tick-time nil)
(defvar omacs-sched-daemon--tick-timer nil)
(defvar omacs-sched-daemon--settle-timer nil)
(defvar omacs-sched-daemon--watches nil)
(defvar omacs-sched-daemon--heartbeat nil)
(defvar omacs-sched-daemon--day-cost 0.0)

(defvar omacs-sched-daemon-stop-grace 10
  "Seconds to let active runs finish before killing them at daemon shutdown.")

(defun omacs-sched-daemon--label (id &optional task)
  "Return the journal label for ID from TASK or the loaded definition."
  (let* ((definition (or task (gethash id omacs-sched-daemon--tasks)))
         (title (and definition (omacs-sched-task-title definition)))
         (clean (and title (string-trim (replace-regexp-in-string (rx (+ cntrl)) "" title)))))
    (if (and clean (not (string-empty-p clean)))
        (format "%s [%s]" clean id)
      id)))

(defun omacs-sched-daemon--store-found-p ()
  "Return non-nil if the store directory exists."
  (file-directory-p (omacs-sched-store-directory)))

(defun omacs-sched-daemon--update-day-cost ()
  "Refresh recorded spend after a tick or a change to the run history."
  (when omacs-sched-daily-budget
    (condition-case err
        (setq omacs-sched-daemon--day-cost (omacs-sched-store-day-cost))
      (error (omacs-sched-log "Daily budget: %s" (error-message-string err))))))

(defun omacs-sched-daemon--budget-left ()
  "Return today's remaining recorded budget, or nil if disabled."
  (when omacs-sched-daily-budget
    (max 0.0 (- omacs-sched-daily-budget omacs-sched-daemon--day-cost))))

(defun omacs-sched-daemon--publish ()
  "Publish the current heartbeat without preventing scheduler progress."
  (condition-case err
      (let (running dropped kept)
        (maphash (lambda (id run)
                   (when (and (omacs-sched-run-p run) (omacs-sched-run-live-p run))
                     (push (cons id (omacs-sched-run-id run)) running)))
                 omacs-sched-daemon--running)
        (maphash (lambda (id _) (push id kept)) omacs-sched-daemon--kept)
        (maphash (lambda (_ drop) (push drop dropped)) omacs-sched-daemon--dropped)
        (setq omacs-sched-daemon--heartbeat
              (list :version 1 :host omacs-sched-host :pid (emacs-pid)
                    :boot omacs-sched-daemon--boot
                    :started omacs-sched-daemon--started :tick omacs-sched-daemon--tick-time
                    :socket (expand-file-name server-name server-socket-dir)
                    :store (omacs-sched-store-directory)
                    :store-found (omacs-sched-daemon--store-found-p)
                    :running running
                    :queue (mapcar #'omacs-sched-daemon--job-task-id omacs-sched-daemon--queue)
                    :kept kept :dropped dropped :budget-left (omacs-sched-daemon--budget-left)))
        (omacs-sched-store-write-heartbeat omacs-sched-daemon--heartbeat))
    (error (omacs-sched-log "Heartbeat: %s" (error-message-string err)))))

(defun omacs-sched-daemon-status ()
  "Return the last published heartbeat value for diagnosis."
  omacs-sched-daemon--heartbeat)

(defun omacs-sched-daemon--queued (id)
  "Return the waiting job for ID, or nil."
  (cl-find id omacs-sched-daemon--queue :test #'equal :key #'omacs-sched-daemon--job-task-id))

(defun omacs-sched-daemon--record-drop (id slot reason)
  "Record ID's dropped SLOT and REASON if the heartbeat recognizes it."
  (when (and (memq reason '(missed overlap budget suspended changed))
             (>= slot (or (cadr (gethash id omacs-sched-daemon--dropped)) slot)))
    (puthash id (list id slot reason) omacs-sched-daemon--dropped)))

(defun omacs-sched-daemon--drop (job reason)
  "Journal the dropped JOB and its REASON."
  (let ((id (omacs-sched-daemon--job-task-id job))
        (slot (omacs-sched-daemon--job-slot job)))
    (if slot
        (progn
          (omacs-sched-log "%s: dropped %s (%s)" (omacs-sched-daemon--label id)
                           (omacs-sched-store-iso slot) reason)
          (omacs-sched-daemon--record-drop id slot reason))
      (omacs-sched-log "%s: dropped manual request (%s)" (omacs-sched-daemon--label id) reason))))

(defun omacs-sched-daemon--drop-kept (id reason)
  "Drop ID's kept job for REASON, if any."
  (when-let* ((job (gethash id omacs-sched-daemon--kept)))
    (remhash id omacs-sched-daemon--kept)
    (omacs-sched-daemon--drop job reason)))

(defun omacs-sched-daemon--forget-waiting (id reason)
  "Drop ID's waiting and kept jobs for REASON."
  (when-let* ((job (omacs-sched-daemon--queued id)))
    (setq omacs-sched-daemon--queue (delq job omacs-sched-daemon--queue))
    (omacs-sched-daemon--drop job reason))
  (omacs-sched-daemon--drop-kept id reason))

(defun omacs-sched-daemon--file-stamps (files)
  "Return FILES with their modification times and identities."
  (mapcar (lambda (file)
            (let ((attrs (file-attributes file)))
              (cons file (and attrs (list (file-attribute-modification-time attrs)
                                         (file-attribute-file-identifier attrs)
                                         (file-attribute-status-change-time attrs))))))
          files))

(defun omacs-sched-daemon--refresh (&optional force startup)
  "Reload changed definitions and presets, or reread them all if FORCE.
Reconcile abandoned runs at STARTUP before setting the cursors."
  (let* ((found (omacs-sched-daemon--store-found-p))
         (definitions (and found (omacs-sched-daemon--file-stamps (omacs-sched-store-task-files))))
         (presets (and found (omacs-sched-daemon--file-stamps (omacs-sched-store-preset-files))))
         (snapshot (list found definitions presets)))
    (unless (and (not force) (equal snapshot omacs-sched-daemon--snapshot))
      (let ((loaded (make-hash-table :test #'equal))
            (old-definitions (nth 1 omacs-sched-daemon--snapshot))
            (tasks (and found (omacs-sched-store-tasks))))
        (dolist (task tasks)
          (when-let* ((id (omacs-sched-task-id task)))
            (puthash id task loaded)))
        (when (and found startup)
          (let ((omacs-sched-daemon--tasks loaded))
            (omacs-sched-daemon--reconcile)))
        (dolist (task tasks)
          (let* ((id (omacs-sched-task-id task))
                 (file (omacs-sched-task-file task))
                 (old (and id (gethash id omacs-sched-daemon--tasks))))
            (unless (and (equal task old)
                         (equal (assoc file definitions) (assoc file old-definitions)))
              (when-let* ((problem (car (omacs-sched-task-problems task))))
                (omacs-sched-log "%s: %s"
                                 (if id (omacs-sched-daemon--label id task)
                                   (replace-regexp-in-string (rx (+ cntrl)) ""
                                                             (file-name-nondirectory file)))
                                 problem))
              (when id
                (omacs-sched-daemon--forget-waiting id 'changed)
                (puthash id (max (gethash id omacs-sched-daemon--cursors 0)
                                 (or (omacs-sched-store-latest-slot id) 0)
                                 (or (omacs-sched-task-mtime task) 0))
                         omacs-sched-daemon--cursors)))))
        (maphash (lambda (id _)
                   (unless (gethash id loaded) (omacs-sched-daemon--forget-waiting id 'changed)))
                 omacs-sched-daemon--tasks)
        (setq omacs-sched-daemon--tasks loaded
              omacs-sched-daemon--snapshot snapshot)
        t))))

(defun omacs-sched-daemon--read-current (id)
  "Return ID's fresh definition and preset, updating the snapshot if needed."
  (when-let* ((loaded (gethash id omacs-sched-daemon--tasks)))
    (let ((fresh (omacs-sched-store-read-task (omacs-sched-task-file loaded))))
      ;; The store adds cross-file validation only in its complete scan.
      (if (equal fresh loaded)
          fresh
        (omacs-sched-daemon--refresh t)
        (gethash id omacs-sched-daemon--tasks)))))

(defun omacs-sched-daemon--guard (task)
  "Return the spending guard that prevents TASK from running, or nil."
  (cond
   ((and omacs-sched-daily-budget (<= (omacs-sched-daemon--budget-left) 0)) 'budget)
   ((omacs-sched-store-suspended-p task) 'suspended)))

(defun omacs-sched-daemon--release-kept (id)
  "Move ID's kept job to the end of the queue when not stopping."
  (when-let* ((kept (gethash id omacs-sched-daemon--kept)))
    (remhash id omacs-sched-daemon--kept)
    (unless omacs-sched-daemon--stopping
      (setq omacs-sched-daemon--queue (nconc omacs-sched-daemon--queue (list kept))))))

(defun omacs-sched-daemon--end (run)
  "Publish the end of RUN and let waiting work take its place."
  (let ((id (omacs-sched-run-task-id run)))
    (remhash id omacs-sched-daemon--running)
    (omacs-sched-log "%s/%s: end %s" (omacs-sched-daemon--label id)
                     (omacs-sched-run-id run) (omacs-sched-run-status run))
    (condition-case err
        (if (gethash id omacs-sched-daemon--purging)
            (progn
              (remhash id omacs-sched-daemon--purging)
              (omacs-sched-store-purge id))
          (omacs-sched-store-prune (omacs-sched-run-task run)))
      (error (omacs-sched-log "%s/%s: cleanup: %s" (omacs-sched-daemon--label id)
                              (omacs-sched-run-id run)
                              (error-message-string err))))
    (omacs-sched-daemon--update-day-cost)
    (omacs-sched-daemon--release-kept id)
    (omacs-sched-daemon--publish)
    (omacs-sched-daemon--drain)))

(defun omacs-sched-daemon--launch (job task)
  "Start JOB with the freshly read TASK, returning its run id or nil."
  (let ((id (omacs-sched-daemon--job-task-id job)))
    ;; Sending the prompt can deliver another process's sentinel in this Emacs.
    ;; Reserve the place and the task ID before entering the runner.
    (puthash id 'starting omacs-sched-daemon--running)
    (unwind-protect
        (if-let* ((run (omacs-sched-run-start task
                                            :trigger (omacs-sched-daemon--job-trigger job)
                                            :slot (omacs-sched-daemon--job-slot job)
                                            :on-end #'omacs-sched-daemon--end)))
            (progn
              (puthash id run omacs-sched-daemon--running)
              (omacs-sched-log "%s/%s: start" (omacs-sched-daemon--label id)
                               (omacs-sched-run-id run))
              (omacs-sched-run-id run))
          (omacs-sched-log "%s: slot already recorded" (omacs-sched-daemon--label id))
          nil)
      (when (eq (gethash id omacs-sched-daemon--running) 'starting)
        (remhash id omacs-sched-daemon--running)))))

(defun omacs-sched-daemon--place-p ()
  "Return non-nil if another run can start now."
  (< (hash-table-count omacs-sched-daemon--running) omacs-sched-max-parallel))

(defun omacs-sched-daemon--drain ()
  "Start waiting jobs in order until no place is free."
  (unless (or omacs-sched-daemon--dispatching omacs-sched-daemon--stopping)
    (let ((omacs-sched-daemon--dispatching t))
      (while (and omacs-sched-daemon--queue (omacs-sched-daemon--place-p))
        (let* ((job (car omacs-sched-daemon--queue))
               (id (omacs-sched-daemon--job-task-id job))
               (slot (omacs-sched-daemon--job-slot job))
               reason)
          (condition-case err
              (progn
                (omacs-sched-daemon--refresh)
                (let ((task (omacs-sched-daemon--read-current id)))
                  ;; Refresh and reread while JOB is still visibly waiting so
                  ;; that either one can invalidate it before it is launched.
                  (when (eq job (car omacs-sched-daemon--queue))
                    (pop omacs-sched-daemon--queue)
                    (cond
                     ((or (not task) (not (omacs-sched-store-task-valid-p task))
                          (and slot (not (omacs-sched-task-enabled task))))
                      (omacs-sched-daemon--drop job 'changed))
                     ((and slot (setq reason (omacs-sched-daemon--guard task)))
                      (omacs-sched-daemon--drop job reason))
                     (t (omacs-sched-daemon--launch job task))))))
            (error
             (setq omacs-sched-daemon--queue (delq job omacs-sched-daemon--queue))
             (omacs-sched-log "%s: dispatch: %s" (omacs-sched-daemon--label id)
                              (error-message-string err))))
          ;; A refused dispatch has no completion callback to release a slot
          ;; kept while the refused job was waiting.
          (unless (gethash id omacs-sched-daemon--running)
            (omacs-sched-daemon--release-kept id))
          (omacs-sched-daemon--publish))))))

(defun omacs-sched-daemon--due (id task now)
  "Return the job due for TASK at NOW and advance the cursor of ID."
  (when (and (omacs-sched-store-task-valid-p task)
             (omacs-sched-task-enabled task)
             (omacs-sched-store-host-allowed-p task))
    (let* ((schedule (omacs-sched-task-schedule task))
           (cursor (gethash id omacs-sched-daemon--cursors))
           (slot (omacs-sched-time-latest schedule now)))
      (when (and slot (> slot cursor))
        (puthash id slot omacs-sched-daemon--cursors)
        ;; Account for coalesced slots without walking an unbounded backlog.
        (when-let* ((previous (omacs-sched-time-latest schedule (1- slot)))
                    ((> previous cursor)))
          (omacs-sched-log "%s: dropped slots after %s through %s (missed)"
                           (omacs-sched-daemon--label id)
                           (omacs-sched-store-iso cursor) (omacs-sched-store-iso previous))
          (omacs-sched-daemon--record-drop id previous 'missed))
        (omacs-sched-log "%s: slot %s" (omacs-sched-daemon--label id) (omacs-sched-store-iso slot))
        (let* ((late (> (- now slot) omacs-sched-late-limit))
               (job (make-omacs-sched-daemon--job :task-id id :slot slot
                                                  :trigger (if late 'catch-up 'schedule))))
          (if (and late (eq (omacs-sched-task-catch-up task) 'skip))
              (progn (omacs-sched-daemon--drop job 'missed) nil)
            job))))))

(defun omacs-sched-daemon--consider (job)
  "Apply overlap and spending guards to due JOB, then queue it."
  (let* ((id (omacs-sched-daemon--job-task-id job))
         (task (gethash id omacs-sched-daemon--tasks))
         reason)
    (cond
     ((or (gethash id omacs-sched-daemon--running) (omacs-sched-daemon--queued id))
      (if (eq (omacs-sched-task-overlap task) 'queue)
          (progn
            (when-let* ((older (gethash id omacs-sched-daemon--kept)))
              (omacs-sched-daemon--drop older 'overlap))
            (puthash id job omacs-sched-daemon--kept))
        (omacs-sched-daemon--drop job 'overlap)))
     ((setq reason (omacs-sched-daemon--guard task))
      (omacs-sched-daemon--drop job reason))
     (t (setq omacs-sched-daemon--queue (nconc omacs-sched-daemon--queue (list job)))))))

(defun omacs-sched-daemon--earlier-p (a b)
  "Return non-nil if job A became due before B, ordering ties by task ID."
  (let ((first (omacs-sched-daemon--job-slot a))
        (second (omacs-sched-daemon--job-slot b)))
    (or (< first second)
        (and (= first second)
             (string< (omacs-sched-daemon--job-task-id a) (omacs-sched-daemon--job-task-id b))))))

(defun omacs-sched-daemon-tick (&optional now)
  "Handle at most one due slot per task as of NOW or the current time."
  (unless omacs-sched-daemon--stopping
    (let* ((time (or now (omacs-sched-now)))
           (omacs-sched-clock-function (if now (lambda () now) omacs-sched-clock-function))
           jobs)
      (setq omacs-sched-daemon--tick-time time)
      (unless omacs-sched-daemon--started
        (setq omacs-sched-daemon--started time
              omacs-sched-daemon--boot (omacs-sched-store-boot-id)))
      (condition-case err
          (progn
            (omacs-sched-daemon--update-day-cost)
            (omacs-sched-daemon--refresh)
            (when omacs-sched-daemon--tick-timer (omacs-sched-daemon--watch))
            (if (not (car omacs-sched-daemon--snapshot))
                (omacs-sched-log "Store missing: %s" (omacs-sched-store-directory))
              (maphash (lambda (id task)
                         (condition-case err
                             (when-let* ((job (omacs-sched-daemon--due id task time)))
                               (push job jobs))
                           (error (omacs-sched-log "%s: slot: %s" (omacs-sched-daemon--label id)
                                                   (error-message-string err)))))
                       omacs-sched-daemon--tasks)
              (dolist (job (sort jobs #'omacs-sched-daemon--earlier-p))
                (condition-case err
                    (omacs-sched-daemon--consider job)
                  (error (omacs-sched-log "%s: queue: %s"
                                          (omacs-sched-daemon--label (omacs-sched-daemon--job-task-id job))
                                          (error-message-string err)))))
              (omacs-sched-daemon--drain)))
        (error (omacs-sched-log "Tick: %s" (error-message-string err))))
      (omacs-sched-daemon--publish))))

(defun omacs-sched-daemon--check-sent (sent)
  "Refuse a request with an invalid or expired SENT time."
  (unless (and (numberp sent) (<= (- (omacs-sched-now) sent) 5))
    (error "Request expired")))

(defun omacs-sched-daemon--request (action id sent function)
  "Apply FUNCTION for ACTION on task ID when SENT is fresh, logging errors."
  (let ((valid-id (and (stringp id)
                       (string-match-p (rx string-start (= 8 hex) "-" (= 4 hex) "-" (= 4 hex) "-"
                                           (= 4 hex) "-" (= 12 hex) string-end)
                                       id))))
    (condition-case err
        (progn
          (omacs-sched-daemon--check-sent sent)
          (when omacs-sched-daemon--stopping (error "Scheduler is stopping"))
          (unless valid-id (error "Invalid task ID"))
          (funcall function))
      (error
       (let* ((text (error-message-string err))
              (line (substring text 0 (string-match "[\r\n]" text))))
         (omacs-sched-log "%s: %s: %s" action (if valid-id (omacs-sched-daemon--label id) "?") line)
         (error "%s" line))))))

(defun omacs-sched-daemon-run (task-id sent)
  "Run TASK-ID on manual request SENT, returning its run id or \='queued."
  (omacs-sched-daemon--request
   "Run" task-id sent
   (lambda ()
     (when (gethash task-id omacs-sched-daemon--running)
       (error "Task is already running"))
     (unwind-protect
         (progn
           (omacs-sched-daemon--refresh)
           (when (omacs-sched-daemon--queued task-id) (error "Task is already queued"))
           (let ((task (omacs-sched-daemon--read-current task-id))
                 (job (make-omacs-sched-daemon--job :task-id task-id :trigger 'manual)))
             (unless task (error "Unknown task"))
             (unless (omacs-sched-store-task-valid-p task)
               (error "Invalid task: %s" (car (omacs-sched-task-problems task))))
             (unless (omacs-sched-store-host-allowed-p task) (error "Task is not for this host"))
             (omacs-sched-daemon--check-sent sent)
             (if (and (omacs-sched-daemon--place-p) (not omacs-sched-daemon--queue))
                 (omacs-sched-daemon--launch job task)
               (setq omacs-sched-daemon--queue (nconc omacs-sched-daemon--queue (list job)))
               'queued)))
       (omacs-sched-daemon--publish)))))

(defun omacs-sched-daemon-abort (task-id run-id sent)
  "Interrupt RUN-ID of TASK-ID on request SENT and discard its kept slot."
  (omacs-sched-daemon--request
   "Abort" task-id sent
   (lambda ()
     (let ((run (gethash task-id omacs-sched-daemon--running)))
       (unless (and (omacs-sched-run-p run) (equal run-id (omacs-sched-run-id run))
                    (omacs-sched-run-live-p run) (omacs-sched-run-abort run))
         (error "No such run in progress")))
     (omacs-sched-daemon--drop-kept task-id 'abort)
     (omacs-sched-daemon--publish)
     t)))

(defun omacs-sched-daemon-unqueue (task-id sent)
  "Remove TASK-ID's waiting work on request SENT."
  (omacs-sched-daemon--request
   "Unqueue" task-id sent
   (lambda ()
     (unless (omacs-sched-daemon--queued task-id) (error "Task is not queued"))
     (omacs-sched-daemon--forget-waiting task-id 'unqueue)
     (omacs-sched-daemon--publish)
     t)))

(defun omacs-sched-daemon-purge (task-id sent)
  "Purge TASK-ID's local run files and waiting work on request SENT."
  (omacs-sched-daemon--request
   "Purge" task-id sent
   (lambda ()
     (let ((run (gethash task-id omacs-sched-daemon--running)))
       (when (eq run 'starting) (error "Task is starting"))
       (omacs-sched-daemon--forget-waiting task-id 'purge)
       (when run (puthash task-id t omacs-sched-daemon--purging))
       (unwind-protect
           (omacs-sched-store-purge task-id (and run (omacs-sched-run-id run)))
         (omacs-sched-daemon--update-day-cost)
         (omacs-sched-daemon--publish))))))

(defun omacs-sched-daemon--settled ()
  "Reload changes after the store's watch has been quiet."
  (setq omacs-sched-daemon--settle-timer nil)
  (unless omacs-sched-daemon--stopping
    (condition-case err
        (progn
          (omacs-sched-daemon--watch)
          (when (omacs-sched-daemon--refresh) (omacs-sched-daemon--publish)))
      (error (omacs-sched-log "Store watch: %s" (error-message-string err))))))

(defun omacs-sched-daemon--watch-event (event)
  "Settle a relevant file-notification EVENT before reloading."
  (unless omacs-sched-daemon--stopping
    (condition-case err
        (when (or (eq (cadr event) 'stopped)
                  (cl-some (lambda (file)
                             (or (string-suffix-p ".org" file)
                                 (equal (file-name-nondirectory (directory-file-name file)) "presets")))
                           (cddr event)))
          (when omacs-sched-daemon--settle-timer (cancel-timer omacs-sched-daemon--settle-timer))
          (setq omacs-sched-daemon--settle-timer
                (run-at-time 0.1 nil #'omacs-sched-daemon--settled)))
      (error (omacs-sched-log "Store event: %s" (error-message-string err))))))

(defun omacs-sched-daemon--watch ()
  "Watch the store and presets if present, restoring missing watches."
  (let* ((store (omacs-sched-store-directory))
         (presets (expand-file-name "presets/" store)))
    (dolist (directory (list store presets))
      (let ((descriptor (cdr (assoc directory omacs-sched-daemon--watches))))
        (when (and (file-directory-p directory) (not (file-notify-valid-p descriptor)))
          (condition-case err
              (setf (alist-get directory omacs-sched-daemon--watches nil nil #'equal)
                    (file-notify-add-watch directory '(change attribute-change)
                                           #'omacs-sched-daemon--watch-event))
            (file-notify-error
             (omacs-sched-log "Watch %s: %s" directory (error-message-string err)))))))))

(defun omacs-sched-daemon--reconcile ()
  "Mark every abandoned local run as interrupted."
  (dolist (id (omacs-sched-store-run-task-ids))
    (dolist (run (omacs-sched-store-runs id))
      (let ((header (plist-get run :header)))
        (when (and (equal (omacs-sched-store-header-get header "HOST") omacs-sched-host)
                   (equal (omacs-sched-store-header-get header "STATUS") "running"))
          (condition-case err
              (when (omacs-sched-store-close-left-run (plist-get run :file))
                (omacs-sched-log "%s/%s: end interrupted" (omacs-sched-daemon--label id)
                                 (plist-get run :id)))
            (error
             (omacs-sched-log "%s/%s: reconcile: %s" (omacs-sched-daemon--label id)
                             (plist-get run :id)
                             (error-message-string err)))))))))

(defun omacs-sched-daemon--stop ()
  "Stop scheduling and let active runs finish within the shutdown grace."
  ;; Emacs can prompt and wait in the SIGTERM handler if an exit hook signals.
  (let ((inhibit-quit t))
    (cl-flet ((log-error (format-string &rest args)
                (condition-case nil (apply #'omacs-sched-log format-string args)
                  ((error quit) nil))))
      (condition-case err
          (progn
            (setq omacs-sched-daemon--stopping t
                  omacs-sched-daemon--queue nil)
            (dolist (timer (list omacs-sched-daemon--tick-timer omacs-sched-daemon--settle-timer))
              (when timer
                (condition-case err
                    (cancel-timer timer)
                  ((error quit) (log-error "Shutdown: cancel timer: %s"
                                           (error-message-string err))))))
            (dolist (entry omacs-sched-daemon--watches)
              (condition-case err
                  (file-notify-rm-watch (cdr entry))
                ((error quit) (log-error "Shutdown: remove watch %s: %s"
                                         (car entry) (error-message-string err)))))
            (clrhash omacs-sched-daemon--kept)
            (let ((runs (cl-remove-if-not #'omacs-sched-run-p
                                          (hash-table-values omacs-sched-daemon--running))))
              (dolist (run runs)
                (condition-case err
                    (omacs-sched-run-stop run)
                  ((error quit) (log-error "%s/%s: shutdown stop: %s"
                                           (omacs-sched-daemon--label (omacs-sched-run-task-id run))
                                           (omacs-sched-run-id run) (error-message-string err)))))
              (omacs-sched-run-wait runs omacs-sched-daemon-stop-grace)))
        ((error quit) (log-error "Shutdown: %s" (error-message-string err)))))))

(defun omacs-sched-daemon-shutdown ()
  "Stop active runs before systemd signals Emacs, then return t."
  (unless omacs-sched-daemon--stopping
    (omacs-sched-daemon--stop)
    (omacs-sched-log "Scheduler stops")
    (run-at-time 5 nil #'kill-emacs 0))
  t)

(defun omacs-sched-daemon--time-tick ()
  "Tick and arm a one-shot timer on the next minute boundary."
  (unwind-protect
      (omacs-sched-daemon-tick)
    (unless omacs-sched-daemon--stopping
      (let ((next (* 60 (1+ (floor (omacs-sched-now) 60)))))
        (setq omacs-sched-daemon--tick-timer
              (run-at-time (seconds-to-time next) nil #'omacs-sched-daemon--time-tick))))))

(defun omacs-sched-daemon--other-emacs-p (boot)
  "Return non-nil if the heartbeat names another live Emacs on BOOT."
  (let* ((heartbeat (omacs-sched-store-read-heartbeat))
         (pid (plist-get heartbeat :pid)))
    (when (and boot (equal boot (plist-get heartbeat :boot)) pid (/= pid (emacs-pid)))
      (let* ((attrs (process-attributes pid))
             (comm (alist-get 'comm attrs)))
        (and comm (not (equal (alist-get 'state attrs) "Z"))
             (string-match-p (rx string-start "emacs" (or string-end (any "-."))) comm))))))

(defun omacs-sched-daemon-main ()
  "Start the scheduler before Emacs starts its daemon server."
  (let ((name (daemonp))
        (boot (omacs-sched-store-boot-id)))
    (when (stringp name) (setq server-name name))
    (when (or (server-running-p) (omacs-sched-daemon--other-emacs-p boot))
      (omacs-sched-log "Another scheduler is alive")
      (kill-emacs 3))
    (setq omacs-sched-daemon--started (omacs-sched-now)
          omacs-sched-daemon--tick-time omacs-sched-daemon--started
          omacs-sched-daemon--boot boot)
    (omacs-sched-log "Scheduler starts: %s" (omacs-sched-store-directory))
    (omacs-sched-daemon--refresh t t)
    (omacs-sched-daemon--watch)
    (omacs-sched-daemon--update-day-cost)
    (omacs-sched-daemon--publish)
    (add-hook 'kill-emacs-hook #'omacs-sched-daemon--stop)
    (omacs-sched-daemon--time-tick)))

(provide 'omacs-sched-daemon)
;;; omacs-sched-daemon.el ends here
