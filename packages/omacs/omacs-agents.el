;;; omacs-agents.el --- Sub-agents and side questions  -*- lexical-binding: t; -*-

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

;; `omacs-agents' shows the children seen in a session, including those
;; no longer returned by omp's running roster.  `omacs-agents-children'
;; supplies the `omacs-agent' records for a task card.
;; `omacs-agents-seed-task' restores children from recorded tool results.
;; `omacs-agents-open' opens a child's transcript, reading from its last
;; byte cursor while its view exists and the child runs.  The child uses
;; `omacs-agents-transcript-mode'; `omacs-agents-refresh' rereads its history.
;; `omacs-btw' asks a side question and shows it alongside earlier questions,
;; without adding anything to the conversation transcript.

;;; Code:

(require 'omacs)
(require 'omacs-session)
(require 'omacs-transcript)
(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'tabulated-list)

(declare-function omacs-files-display-buffer "omacs-files" (buffer &optional peek))

(cl-defstruct omacs-agent
  "A child of one omacs session; view code should not mutate it."
  id type status tool-count tokens cost model activity call-id index description report buffer
  live-status)

(cl-defstruct (omacs-agents--view (:constructor omacs-agents--make-view))
  child (offset 0) (turn 0) pending final-read refresh timer error)

(cl-defstruct (omacs-btw--entry (:constructor omacs-btw--make-entry))
  record chunks interrupted)

(defvar-local omacs-agents--view nil)
(defvar-local omacs-btw--answer-end nil)

(defun omacs-agents--session ()
  (or (omacs-session-for-buffer) (user-error "No omacs session here")))

(defun omacs-agents--find (session id)
  (when-let* ((children (omacs-session-get session :omacs-agents)))
    (gethash id children)))

(defun omacs-agents-children (session call-id)
  "Return the children of SESSION's task CALL-ID, in discovery order.
The list contains `omacs-agent' records; do not mutate the records."
  (when call-id
    (let (children)
      (dolist (child (omacs-session-get session :omacs-agents-order))
        (when (equal call-id (omacs-agent-call-id child))
          (push child children)))
      children)))

(defun omacs-agents--ensure-child (session id)
  (or (omacs-agents--find session id)
      (let ((child (make-omacs-agent :id id))
            (table (or (omacs-session-get session :omacs-agents)
                       (omacs-session-put session :omacs-agents (make-hash-table :test #'equal)))))
        (puthash id child table)
        (omacs-session-put session :omacs-agents-order
                           (cons child (omacs-session-get session :omacs-agents-order)))
        child)))

(defun omacs-agents--running-p (child)
  (eq (omacs-agent-status child) 'running))

(defun omacs-agents--status (status)
  (pcase status
    ((or "started" "running") 'running)
    ("pending" 'pending)
    ("completed" 'completed)
    ("failed" 'failed)
    ("aborted" 'aborted)
    ("skipped" 'skipped)
    ("interrupted" 'interrupted)
    (_ 'unknown)))

(defun omacs-agents--line (text)
  (replace-regexp-in-string "[[:space:][:cntrl:]]+" " " text))

(defun omacs-agents--last (items)
  (when (> (length items) 0) (aref items (1- (length items)))))

(defun omacs-agents--activity (progress)
  (let* ((stream (omacs-get progress "streaming"))
         (tool (or (omacs-get progress "currentTool") (omacs-get stream "tool")))
         (recent (omacs-agents--last (omacs-get progress "recentTools"))))
    (when-let* ((activity
                 (cond
                  (tool (string-join (delq nil (list tool (omacs-get progress "currentToolArgs"))) " "))
                  ((equal (omacs-get stream "kind") "thinking") "Thinking")
                  ((omacs-agents--last (omacs-get progress "recentOutput")))
                  ((omacs-get recent "tool")
                   (string-join (delq nil (list (omacs-get recent "tool") (omacs-get recent "args"))) " ")))))
      (omacs-agents--line activity))))

(defun omacs-agents--changed (session child)
  (when-let* ((parent (omacs-agent-call-id child))
              (call (omacs-session-tool-call session parent)))
    (omacs-session-notify session 'tool-call call))
  (omacs-agents--redraw session))

(defun omacs-agents-seed-task (session call)
  "Recover CALL's recorded children into SESSION without replacing live data."
  (when-let* ((result (omacs-tool-call-result call))
              (progress (omacs-get result "details" "progress"))
              ((not (eq result (plist-get (omacs-tool-call-plist call) :agents-seeded-result)))))
    (setf (omacs-tool-call-plist call)
          (plist-put (omacs-tool-call-plist call) :agents-seeded-result result))
    (seq-doseq (item progress)
      (when-let* ((id (omacs-get item "id"))
                  ((stringp id))
                  (child (omacs-agents--ensure-child session id)))
        (setf (omacs-agent-call-id child) (or (omacs-agent-call-id child) (omacs-tool-call-id call))
              (omacs-agent-type child) (or (omacs-agent-type child) (omacs-get item "agent"))
              (omacs-agent-index child) (or (omacs-agent-index child) (omacs-get item "index"))
              (omacs-agent-description child) (or (omacs-agent-description child)
                                                  (omacs-get item "description"))
              (omacs-agent-tool-count child) (or (omacs-agent-tool-count child) (omacs-get item "toolCount"))
              (omacs-agent-tokens child) (or (omacs-agent-tokens child) (omacs-get item "tokens"))
              (omacs-agent-cost child) (or (omacs-agent-cost child) (omacs-get item "cost"))
              (omacs-agent-model child) (or (omacs-agent-model child) (omacs-get item "resolvedModel"))
              (omacs-agent-activity child) (or (omacs-agent-activity child) (omacs-agents--activity item)))
        (unless (omacs-agent-status child)
          (let ((status (omacs-agents--status (omacs-get item "status"))))
            ;; The result for an async task records its state at submission,
            ;; not an assurance that a resumed session's child is still live.
            (setf (omacs-agent-status child)
                  (if (memq status '(pending running)) 'unknown status))))))))

(defun omacs-agents--restore-jobs (session jobs)
  "Restore SESSION's terminal child outcomes from recorded background JOBS."
  (seq-doseq (job jobs)
    (when-let* (((equal (omacs-get job "type") "task"))
                (id (or (omacs-get job "agentId") (omacs-get job "agentUrlId")
                        (omacs-get job "jobId") (omacs-get job "id")))
                (child (omacs-agents--find session id))
                ((not (omacs-agent-live-status child)))
                (status (omacs-agents--status (omacs-get job "status")))
                ((memq status '(completed failed aborted skipped interrupted))))
      (unless (eq (omacs-agent-status child) status)
        ;; An async task's progress can describe only its initial submission.
        ;; Report the terminal outcome without presenting those counts as final.
        (when (memq (omacs-agent-status child) '(pending running unknown))
          (setf (omacs-agent-tool-count child) (omacs-get job "toolCount")
                (omacs-agent-tokens child) (omacs-get job "tokens")
                (omacs-agent-cost child) (omacs-get job "cost")))
        (setf (omacs-agent-status child) status
              (omacs-agent-model child) (or (omacs-agent-model child) (omacs-get job "resolvedModel"))
              (omacs-agent-report child) (or (omacs-agent-report child) (omacs-get job "resultText")))
        (omacs-agents--changed session child)))))

(defun omacs-agents--update-child (session payload &optional roster)
  (let ((progress (omacs-get payload "progress")))
    (when-let* ((id (or (omacs-get progress "id") (omacs-get payload "id"))))
      (let* ((child (omacs-agents--ensure-child session id))
             (previous (omacs-agent-status child))
             (status (or (omacs-get progress "status") (omacs-get payload "status")))
             (activity (omacs-agents--activity progress)))
        (setf (omacs-agent-type child) (or (omacs-get payload "agent") (omacs-agent-type child))
              (omacs-agent-index child) (or (omacs-get payload "index") (omacs-agent-index child))
              (omacs-agent-call-id child) (or (omacs-get payload "parentToolCallId")
                                             (omacs-agent-call-id child))
              (omacs-agent-description child) (or (omacs-get progress "description")
                                                  (omacs-get payload "description")
                                                  (omacs-agent-description child)))
        ;; A running roster can overlap a terminal event replayed by resync.
        (unless (and roster (memq previous '(completed failed aborted skipped)))
          (when status
            (setf (omacs-agent-status child) (omacs-agents--status status)
                  (omacs-agent-live-status child) t))
          (when progress
            (setf (omacs-agent-tool-count child) (omacs-get progress "toolCount")
                  (omacs-agent-tokens child) (omacs-get progress "tokens")
                  (omacs-agent-cost child) (omacs-get progress "cost")
                  (omacs-agent-model child) (or (omacs-get progress "resolvedModel")
                                                (omacs-agent-model child)))
            (when activity (setf (omacs-agent-activity child) activity))))
        (omacs-agents--changed session child)
        (when (and (eq previous 'running) (not (omacs-agents--running-p child)))
          (omacs-agents--finish-view child))))))

(defun omacs-agents--child-frame (session frame)
  (omacs-agents--update-child session (omacs-get frame "payload")))

(defun omacs-agents--child-message (session id event)
  (when-let* ((child (omacs-agents--find session id))
              (data (omacs-get event "message"))
              ((equal (omacs-get data "role") "assistant"))
              (content (omacs-get data "content"))
              ((seq-some (lambda (block) (equal (omacs-get block "type") "text")) content)))
    (setf (omacs-agent-report child) content)
    (omacs-agents--changed session child)))

(defun omacs-agents--row (child)
  (let ((cost (omacs-agent-cost child)))
    (list (omacs-agent-id child)
          (vector (omacs-agents--line (omacs-agent-id child))
                  (or (omacs-agent-type child) "—")
                  (symbol-name (or (omacs-agent-status child) 'unknown))
                  (if-let* ((count (omacs-agent-tool-count child))) (number-to-string count) "—")
                  (if-let* ((tokens (omacs-agent-tokens child))) (number-to-string tokens) "—")
                  (if cost (format "$%.4f" cost) "—")
                  (or (omacs-agent-model child) "—")
                  (or (omacs-agent-activity child) (omacs-agent-description child) "")))))

(defun omacs-agents--redraw (session)
  (when-let* ((buffer (omacs-session-get session :omacs-agents-buffer))
              ((buffer-live-p buffer)))
    (with-current-buffer buffer
      (setq tabulated-list-entries
            (nreverse (mapcar #'omacs-agents--row (omacs-session-get session :omacs-agents-order))))
      (tabulated-list-print t))))

(defun omacs-agents--at-point ()
  (or (omacs-agents--find omacs-buffer-session (tabulated-list-get-id))
      (user-error "No sub-agent on this row")))

(defun omacs-agents--visit ()
  "Open the sub-agent on the current row."
  (interactive)
  (omacs-agents-open omacs-buffer-session (omacs-agent-id (omacs-agents--at-point))))

(defun omacs-agents--require-running (session child)
  (unless (and (omacs-session-live-p session)
               (eq child (omacs-agents--find session (omacs-agent-id child)))
               (omacs-agents--running-p child))
    (user-error "Sub-agent %s is not running" (omacs-agent-id child))))

(defun omacs-agents--steer ()
  "Send a message to the running sub-agent on the current row."
  (interactive)
  (let* ((session omacs-buffer-session)
         (child (omacs-agents--at-point))
         (id (omacs-agent-id child)))
    (omacs-agents--require-running session child)
    (let ((text (read-string (format "Steer %s: " id))))
      (when (string-blank-p text) (user-error "Steering message is empty"))
      (omacs-agents--require-running session child)
      (omacs-session-request session "steer_subagent" (list :subagentId id :message text)
                             :then (lambda (_data _response) (message "Steered %s" id))
                             :else #'omacs-agents--rpc-error))))

(defun omacs-agents--cancel ()
  "Cancel the running sub-agent on the current row after confirmation."
  (interactive)
  (let* ((session omacs-buffer-session)
         (child (omacs-agents--at-point))
         (id (omacs-agent-id child)))
    (omacs-agents--require-running session child)
    (when (yes-or-no-p (format "Cancel sub-agent %s? " id))
      (omacs-agents--require-running session child)
      (omacs-session-request
       session "cancel_subagent" (list :subagentId id)
       :then (lambda (data _response)
               (unless (omacs-get data "cancelled") (message "%s was no longer running" id)))
       :else #'omacs-agents--rpc-error))))

(defun omacs-agents--rpc-error (reason _response)
  (message "%s" reason))

(defvar-keymap omacs-agents-mode-map
  :doc "Keymap for the sub-agent roster."
  "RET" #'omacs-agents--visit
  "s" #'omacs-agents--steer
  "K" #'omacs-agents--cancel
  "q" #'quit-window)

(define-derived-mode omacs-agents-mode tabulated-list-mode "Om Agents"
  "List the sub-agents of one omacs session."
  (setq-local omacs-buffer-kind 'agents)
  (setq tabulated-list-format
        [("ID" 14 t) ("Agent" 7 t) ("Status" 11 t) ("Tools" 5 nil :right-align t)
         ("Tokens" 7 nil :right-align t) ("Cost" 8 nil :right-align t) ("Model" 32 t)
         ("Latest activity" 0 nil)]
        tabulated-list-padding 1
        tabulated-list-use-header-line nil)
  (tabulated-list-init-header))

(defun omacs-agents--popup (session key kind mode)
  (let ((buffer (omacs-session-get session key)))
    (unless (buffer-live-p buffer)
      (setq buffer (generate-new-buffer (omacs-session-buffer-name session kind)))
      (omacs-session-put session key buffer)
      (with-current-buffer buffer
        (funcall mode)
        (setq-local omacs-buffer-session session
                    default-directory (omacs-session-cwd session))))
    buffer))

(defun omacs-agents ()
  "Show the current session's sub-agent roster."
  (interactive)
  (let* ((session (omacs-agents--session))
         (buffer (omacs-agents--popup session :omacs-agents-buffer 'agents #'omacs-agents-mode)))
    (omacs-agents--redraw session)
    (with-current-buffer buffer
      (unless (tabulated-list-get-id)
        (goto-char (point-min))
        (forward-line 1)))
    (omacs-display-auxiliary buffer)))

(defun omacs-agents--cancel-timer ()
  (when-let* ((view omacs-agents--view)
              (timer (omacs-agents--view-timer view)))
    (cancel-timer timer)
    (setf (omacs-agents--view-timer view) nil)))

(defun omacs-agents-refresh ()
  "Read this sub-agent transcript again from the beginning."
  (interactive)
  (unless (omacs-session-live-p omacs-buffer-session)
    (user-error "The parent session is not running"))
  (setf (omacs-agents--view-refresh omacs-agents--view) t)
  (omacs-agents--schedule 0))

(defvar-keymap omacs-agents-transcript-mode-map
  :parent omacs-transcript-mode-map
  "g" #'omacs-agents-refresh
  "q" #'quit-window)

(define-derived-mode omacs-agents-transcript-mode omacs-transcript-mode "Om Agent"
  "Read the transcript of a sub-agent."
  (setq-local omacs-buffer-kind 'agent
              header-line-format '(:eval (omacs-agents--view-header)))
  (add-hook 'window-state-change-functions #'omacs-agents--view-visible nil t)
  (add-hook 'kill-buffer-hook #'omacs-agents--cancel-timer nil t)
  (add-hook 'change-major-mode-hook #'omacs-agents--cancel-timer nil t))

(defun omacs-agents--init-view (session view)
  (omacs-agents-transcript-mode)
  (setq-local omacs-buffer-session session
              default-directory (omacs-session-cwd session)
              omacs-agents--view view))

(defun omacs-agents--view-header ()
  (let* ((view omacs-agents--view)
         (child (omacs-agents--view-child view))
         (status (or (omacs-agents--view-error view)
                     (and (omacs-agents--view-pending view)
                          (zerop (omacs-agents--view-offset view)) "reading transcript")
                     (omacs-agent-status child))))
    (replace-regexp-in-string
     "%" "%%"
     (concat (omacs-agents--line (format "%s · %s" (omacs-agent-id child) status))
             (and (omacs-transcript-new-output-p) " · ↓ new")) nil t)))

(defun omacs-agents--read-needed-p (view)
  (or (omacs-agents--view-refresh view)
      (omacs-agents--view-final-read view)
      (and (not (omacs-agents--view-error view))
           (or (zerop (omacs-agents--view-offset view))
               (omacs-agents--running-p (omacs-agents--view-child view))))))

(defun omacs-agents--view-visible (_window)
  (when (and omacs-agents--view
             (omacs-agents--read-needed-p omacs-agents--view)
             (not (omacs-agents--view-timer omacs-agents--view)))
    (omacs-agents--schedule 0)))

(defun omacs-agents--schedule (delay)
  (let ((view omacs-agents--view))
    (when (and (not (omacs-agents--view-pending view))
               (omacs-session-live-p omacs-buffer-session)
               (get-buffer-window (current-buffer) 'visible))
      (omacs-agents--cancel-timer)
      (setf (omacs-agents--view-timer view)
            (run-at-time delay nil #'omacs-agents--read-view (current-buffer) view)))))

(defun omacs-agents--finish-view (child)
  (when (buffer-live-p (omacs-agent-buffer child))
    (with-current-buffer (omacs-agent-buffer child)
      (when omacs-agents--view
        (setf (omacs-agents--view-final-read omacs-agents--view) t)
        (force-mode-line-update)
        (omacs-agents--schedule 0)))))

(defun omacs-agents--messages (view page)
  (let (messages)
    (seq-doseq (data (omacs-get page "messages"))
      (when-let* ((role (omacs-get data "role")))
        (when (equal role "user") (cl-incf (omacs-agents--view-turn view)))
        (push (make-omacs-message :role role :turn (omacs-agents--view-turn view) :data data)
              messages)))
    (nreverse messages)))

(defun omacs-agents--current-view-p (buffer view)
  (and (buffer-live-p buffer)
       (eq view (buffer-local-value 'omacs-agents--view buffer))))

(defun omacs-agents--read-result (buffer view page replace)
  (when (omacs-agents--current-view-p buffer view)
    (with-current-buffer buffer
      (setf (omacs-agents--view-pending view) nil
            (omacs-agents--view-error view) nil)
      (if (omacs-agents--view-refresh view)
          (omacs-agents--schedule 0)
        (let* ((child (omacs-agents--view-child view))
               (running (omacs-agents--running-p child))
               (redraw (or replace (omacs-get page "reset"))))
          (when redraw
            (setf (omacs-agents--view-turn view) 0)
            (omacs-transcript-reset-view buffer t))
          (setf (omacs-agents--view-offset view) (omacs-get page "nextByte"))
          (omacs-transcript-draw-messages buffer (omacs-agents--messages view page)
                                          nil nil (omacs-agent-id child) running)
          (when redraw (omacs-transcript-finish-redraw buffer))
          (force-mode-line-update)
          (cond
           ((omacs-agents--view-final-read view) (omacs-agents--schedule 0))
           (running (omacs-agents--schedule 0.4))
           (t (omacs-transcript-child-ended buffer))))))))

(defun omacs-agents--read-error (buffer view reason)
  (when (omacs-agents--current-view-p buffer view)
    (with-current-buffer buffer
      (setf (omacs-agents--view-pending view) nil
            (omacs-agents--view-error view) reason)
      (force-mode-line-update)
      (when (omacs-agents--view-refresh view)
        (omacs-agents--schedule 0)))))

(defun omacs-agents--read-view (buffer view)
  (when (omacs-agents--current-view-p buffer view)
    (with-current-buffer buffer
      (let* ((session omacs-buffer-session)
             (replace (omacs-agents--view-refresh view))
             (offset (if replace 0 (omacs-agents--view-offset view))))
        (setf (omacs-agents--view-timer view) nil)
        (when (and (omacs-session-live-p session) (get-buffer-window buffer 'visible))
          (setf (omacs-agents--view-pending view) t
                (omacs-agents--view-refresh view) nil
                (omacs-agents--view-final-read view) nil)
          (force-mode-line-update)
          (condition-case err
              (omacs-session-request
               session "get_subagent_messages"
               (if (zerop offset)
                   (list :subagentId (omacs-agent-id (omacs-agents--view-child view)))
                 (list :subagentId (omacs-agent-id (omacs-agents--view-child view)) :fromByte offset))
               :then (lambda (page _response) (omacs-agents--read-result buffer view page replace))
               :else (lambda (reason _response) (omacs-agents--read-error buffer view reason)))
            (error (omacs-agents--read-error buffer view (error-message-string err)))))))))

(defun omacs-agents-open (session agent-id)
  "Open SESSION's child AGENT-ID transcript in a code window and return its buffer."
  (let* ((child (or (omacs-agents--find session agent-id)
                    (user-error "Unknown sub-agent %s" agent-id)))
         (buffer (omacs-agent-buffer child)))
    (unless (buffer-live-p buffer)
      (setq buffer (generate-new-buffer (omacs-session-buffer-name session 'agent agent-id)))
      (setf (omacs-agent-buffer child) buffer)
      (with-current-buffer buffer
        (omacs-agents--init-view session (omacs-agents--make-view :child child))))
    (when-let* ((window (omacs-files-display-buffer buffer)))
      (select-window window)
      (with-current-buffer buffer
        (when (or (omacs-agents--read-needed-p omacs-agents--view)
                  (omacs-agents--view-error omacs-agents--view))
          (omacs-agents--schedule 0))))
    buffer))

(defun omacs-btw--last-turn (record)
  (or (omacs-agents--last (omacs-get record "followUps")) record))

(defun omacs-btw--current (session)
  (omacs-session-get session :omacs-btw-current))

(defun omacs-btw--find (session id)
  (seq-find (lambda (entry) (equal (omacs-get (omacs-btw--entry-record entry) "id") id))
            (omacs-session-get session :omacs-btw-records)))

(defun omacs-btw--store (session record)
  (when-let* ((id (omacs-get record "id")))
    (let ((entry (or (omacs-btw--find session id)
                     (let ((new (omacs-btw--make-entry)))
                       (omacs-session-put session :omacs-btw-records
                                          (cons new (omacs-session-get session :omacs-btw-records)))
                       new))))
      (setf (omacs-btw--entry-record entry) record
            (omacs-btw--entry-chunks entry) nil
            (omacs-btw--entry-interrupted entry) nil)
      (if (equal (omacs-get (omacs-btw--last-turn record) "status") "running")
          (omacs-session-put session :omacs-btw-current entry)
        (when (eq entry (omacs-btw--current session))
          (omacs-session-put session :omacs-btw-current nil))))))

(defun omacs-btw--insert-turn (turn &optional entry)
  (let* ((status (if (and entry (omacs-btw--entry-interrupted entry))
                     "interrupted" (omacs-get turn "status")))
         (answer (omacs-get turn "answer")))
    (insert (propertize "Question" 'face 'bold) " · " (propertize (or status "unknown") 'face 'shadow) "\n"
            (or (omacs-get turn "question") "") "\n\n")
    (insert (or answer ""))
    (when entry
      (dolist (chunk (reverse (omacs-btw--entry-chunks entry))) (insert chunk)))
    (when (equal status "running") (set-marker omacs-btw--answer-end (point)))
    (when-let* ((error-text (omacs-get turn "error")))
      (unless (bolp) (insert "\n"))
      (insert error-text))
    (unless (bolp) (insert "\n"))
    (insert "\n")))

(defun omacs-btw--location (position)
  "Describe a reading POSITION by its line and column, or nil at the end."
  (unless (= position (point-max))
    (save-excursion
      (goto-char position)
      (cons (line-number-at-pos) (current-column)))))

(defun omacs-btw--position (location)
  "Resolve a reading LOCATION in the redrawn side-question buffer."
  (if (not location)
      (point-max)
    (save-excursion
      (goto-char (point-min))
      (forward-line (1- (car location)))
      (move-to-column (cdr location))
      (point))))

(defun omacs-btw--redraw (session)
  (when-let* ((buffer (omacs-session-get session :omacs-btw-buffer))
              ((buffer-live-p buffer)))
    (with-current-buffer buffer
      (let ((inhibit-read-only t)
            (position (omacs-btw--location (point)))
            (windows (mapcar (lambda (window)
                               (list window (omacs-btw--location (window-start window))
                                     (omacs-btw--location (window-point window))))
                             (get-buffer-window-list buffer 'never t)))
            (records (omacs-session-get session :omacs-btw-records))
            (pending (omacs-session-get session :omacs-btw-pending)))
        (erase-buffer)
        (set-marker omacs-btw--answer-end nil)
        (set-marker-insertion-type omacs-btw--answer-end nil)
        (dolist (entry (reverse records))
          (let* ((record (omacs-btw--entry-record entry))
                 (followups (omacs-get record "followUps"))
                 (count (length followups)))
            (omacs-btw--insert-turn record (and (zerop count) entry))
            (dotimes (index count)
              (omacs-btw--insert-turn (aref followups index) (and (= (1+ index) count) entry)))))
        (cond
         ((and pending (not (omacs-btw--current session)))
          (insert (propertize "Question" 'face 'bold) " · " (propertize "starting" 'face 'shadow)
                  "\n" (car pending) "\n"))
         ((not records) (insert "No side questions yet.\n")))
        (set-marker-insertion-type omacs-btw--answer-end t)
        (goto-char (omacs-btw--position position))
        (pcase-dolist (`(,window ,start ,point) windows)
          (set-window-point window (omacs-btw--position point))
          (when point (set-window-start window (omacs-btw--position start) t)))))))

(defun omacs-btw--record (session frame)
  (omacs-btw--store session (omacs-get frame "record"))
  (omacs-btw--redraw session))

(defun omacs-btw--delta (session frame)
  (when-let* ((current (omacs-btw--current session))
              ((equal (omacs-get frame "recordId") (omacs-get (omacs-btw--entry-record current) "id")))
              (delta (omacs-get frame "delta")))
    (push delta (omacs-btw--entry-chunks current))
    (when-let* ((buffer (omacs-session-get session :omacs-btw-buffer))
                ((buffer-live-p buffer)))
      (with-current-buffer buffer
        (when (marker-position omacs-btw--answer-end)
          (let ((inhibit-read-only t)
                (follow (= (point) (point-max)))
                (followers (seq-filter (lambda (window) (= (window-point window) (point-max)))
                                       (get-buffer-window-list buffer 'never t))))
            (save-excursion
              (goto-char omacs-btw--answer-end)
              (insert delta))
            (when follow (goto-char (point-max)))
            (dolist (window followers)
              (set-window-point window (point-max)))))))))

(defun omacs-btw--restore (session)
  (seq-doseq (record (omacs-session-get session :btw-history))
    (let* ((entry (omacs-btw--find session (omacs-get record "id")))
           (stored (and entry (omacs-btw--last-turn (omacs-btw--entry-record entry))))
           (turn (omacs-btw--last-turn record)))
      ;; The snapshot precedes replay of buffered frames.  Keep newer records
      ;; and deltas already seen; prefer a terminal snapshot to a running turn.
      (when (or (not stored)
                (> (omacs-get turn "updatedAt") (omacs-get stored "updatedAt"))
                (and (= (omacs-get turn "updatedAt") (omacs-get stored "updatedAt"))
                     (equal (omacs-get stored "status") "running")
                     (not (equal (omacs-get turn "status") "running"))))
        (omacs-btw--store session record))))
  (omacs-session-put
   session :omacs-btw-records
   (sort (omacs-session-get session :omacs-btw-records)
         (lambda (a b)
           (> (omacs-get (omacs-btw--last-turn (omacs-btw--entry-record a)) "updatedAt")
              (omacs-get (omacs-btw--last-turn (omacs-btw--entry-record b)) "updatedAt")))))
  (omacs-btw--redraw session))

(defun omacs-btw--cancel ()
  "Cancel the current side question without interrupting the main agent."
  (interactive)
  (let* ((session omacs-buffer-session)
         (current (omacs-btw--current session)))
    (unless (and (omacs-session-live-p session)
                 (or current (omacs-session-get session :omacs-btw-pending)))
      (user-error "No side question is running"))
    (omacs-session-request
     session "btw_cancel" (when current (list :recordId (omacs-get (omacs-btw--entry-record current) "id")))
     :then (lambda (data _response)
             (unless (omacs-get data "cancelled") (message "No matching side question is running")))
     :else #'omacs-agents--rpc-error)))

(defvar-keymap omacs-btw-mode-map
  :doc "Keymap for side questions."
  "C-c C-k" #'omacs-btw--cancel
  "q" #'quit-window)

(define-derived-mode omacs-btw-mode special-mode "Om BTW"
  "Read the side questions of one omacs session."
  (setq-local omacs-buffer-kind 'btw
              omacs-btw--answer-end (make-marker))
  (set-marker-insertion-type omacs-btw--answer-end t)
  (visual-line-mode 1)
  (buffer-disable-undo))

(defun omacs-btw--show (session)
  (let ((buffer (omacs-agents--popup session :omacs-btw-buffer 'btw #'omacs-btw-mode)))
    (omacs-btw--redraw session)
    (omacs-display-auxiliary buffer)))

(defun omacs-btw--submitted (session pending record)
  (when (eq pending (omacs-session-get session :omacs-btw-pending))
    (omacs-session-put session :omacs-btw-pending nil)
    (when (and record (not (omacs-btw--find session (omacs-get record "id"))))
      (omacs-btw--store session record))
    (omacs-btw--redraw session)))

(defun omacs-btw--ask (session question)
  (unless (and (omacs-session-live-p session) (omacs-session-startup-ready session)
               (not (omacs-session-sync session)))
    (user-error "The omacs session is not ready for a side question"))
  (when (or (omacs-btw--current session) (omacs-session-get session :omacs-btw-pending))
    (user-error "A side question is already running"))
  (let ((pending (list question)))
    (omacs-session-put session :omacs-btw-pending pending)
    (condition-case err
        (omacs-session-request
         session "btw" (list :question question)
         :then (lambda (data _response) (omacs-btw--submitted session pending (omacs-get data "record")))
         :else (lambda (reason response)
                 (omacs-btw--submitted session pending nil)
                 (omacs-agents--rpc-error reason response)))
      (error
       (omacs-btw--submitted session pending nil)
       (signal (car err) (cdr err))))))

(defun omacs-btw (&optional question)
  "Ask QUESTION independently of the conversation and show its answer.
When QUESTION is omitted, prompt unless a question is already running.
Enter empty input to read earlier side questions without asking a new one."
  (interactive)
  (let* ((session (omacs-agents--session))
         (text (or question
                   (unless (or (omacs-btw--current session)
                               (omacs-session-get session :omacs-btw-pending))
                     (read-string "Side question (empty for history): ")))))
    (when (and text (not (string-blank-p text)))
      (omacs-btw--ask session text))
    (omacs-btw--show session)))

(defun omacs-agents--on-identity (session)
  (let ((id (omacs-session-id session))
        (old (omacs-session-get session :omacs-agents-session-id)))
    (unless (equal id old)
      (omacs-session-put session :omacs-agents-session-id id)
      (when old
        (dolist (child (omacs-session-get session :omacs-agents-order))
          (when (buffer-live-p (omacs-agent-buffer child))
            (kill-buffer (omacs-agent-buffer child))))
        (dolist (key '(:omacs-agents :omacs-agents-order
                       :omacs-btw-records :omacs-btw-pending :omacs-btw-current))
          (omacs-session-put session key nil))
        (omacs-agents--redraw session)
        (omacs-btw--redraw session)))))

(defun omacs-agents--on-exit (session)
  (dolist (child (omacs-session-get session :omacs-agents-order))
    (when (omacs-agents--running-p child)
      (setf (omacs-agent-status child) 'interrupted)
      (omacs-agents--changed session child))
    (when (buffer-live-p (omacs-agent-buffer child))
      (with-current-buffer (omacs-agent-buffer child)
        (when omacs-agents--view
          (omacs-agents--cancel-timer)
          (omacs-transcript-child-ended (current-buffer))
          (force-mode-line-update)))))
  (when-let* ((current (omacs-btw--current session)))
    (setf (omacs-btw--entry-interrupted current) t))
  (omacs-session-put session :omacs-btw-current nil)
  (omacs-session-put session :omacs-btw-pending nil)
  (omacs-btw--redraw session))

(defun omacs-agents--session-change (session what data)
  (pcase what
    ('identity (omacs-agents--on-identity session))
    ('exit (omacs-agents--on-exit session))
    ('tool-call
     (pcase (omacs-tool-call-name data)
       ("task" (omacs-agents-seed-task session data))
       ("wait" (omacs-agents--restore-jobs session
                                          (omacs-get (omacs-tool-call-result data) "details" "jobs")))))
    ('message
     (let ((message (omacs-message-data data)))
       (when (and (equal (omacs-message-role data) "custom")
                  (equal (omacs-get message "customType") "async-result"))
         (omacs-agents--restore-jobs session (omacs-get message "details" "jobs")))))
    ('resync
     (when (eq data 'end)
       (seq-doseq (snapshot (omacs-session-get session :subagents))
         (omacs-agents--update-child session snapshot t))
       (omacs-btw--restore session)))))

(omacs-session-add-frame-handler "subagent_lifecycle" #'omacs-agents--child-frame)
(omacs-session-add-frame-handler "subagent_progress" #'omacs-agents--child-frame)
(omacs-session-add-subagent-frame-handler "message_end" #'omacs-agents--child-message)
(omacs-session-add-frame-handler "btw_record" #'omacs-btw--record)
(omacs-session-add-frame-handler "btw_delta" #'omacs-btw--delta)
(add-hook 'omacs-session-change-functions #'omacs-agents--session-change -10)

(provide 'omacs-agents)
;;; omacs-agents.el ends here
