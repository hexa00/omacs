;;; omacs-session.el --- oh-my-pi session state  -*- lexical-binding: t; -*-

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

;; `omacs-session-start', `omacs-session-stop', and `omacs-session-restart'
;; manage a process; `omacs-sessions', `omacs-session-current',
;; `omacs-session-for-buffer', and `omacs-session-set-current' find and order
;; conversations.  `omacs-session-forget' removes one from the registry.
;; Send via `omacs-session-request', `omacs-session-send', and
;; `omacs-session-prompt'.  `omacs-session-resync' replaces the active history.
;; `omacs-session-defer' runs editor actions in the same order as prompts.
;; `omacs-session-idle-p' tests whether a process can be reused for a
;; transition.  `omacs-session-cancel-startup-prompts' aborts held input.
;; `omacs-session-label' and `omacs-session-buffer-name' name views;
;; `omacs-session-get' and `omacs-session-put' hold module-owned data.
;; `omacs-session-tool-call' and `omacs-session-tool-calls' query the registry.
;; `omacs-session-tool-outcome' also classifies results read from child history.
;;
;; `omacs-session-launch-functions' adjusts arguments or refuses a start.
;; `omacs-session-startup-functions' configures each new process before input
;; is released, including when `omacs-session-restart' replaces the process.
;; Mode, usage-limit and goal readers track RPC state; auto-retry is `unknown'
;; until confirmed because omp 19.1.1 does not report it in get_state.
;;
;; `omacs-session-change-functions' sees mutations synchronously via
;; `omacs-session-notify'.  For a wire frame the model and its notifications
;; precede the registered handlers (`omacs-session-add-frame-handler' and
;; `omacs-session-add-subagent-frame-handler').  Sub-agent handlers see the
;; updated child model before the outer frame handlers.  Consumed command
;; responses go to their request callbacks, not frame handlers.
;;
;; During resync, `resync' start precedes rebuilding the messages and tool
;; calls, and `resync' history marks the end of that rebuild.  Buffered frames
;; then reach observers in arrival order before `resync' end.  A frame that
;; overlaps history is delivered but does not duplicate a message or regress
;; a finished tool.  `resync' end sees :btw-history and :subagents snapshots
;; from omp; held prompts are sent only afterwards.  On exit `tool-call' with
;; status `unknown' means a running tool's outcome is unknown (check disk for
;; files named by those cards).  A call that a restarted message abandons is
;; reported the same way and then leaves the registry.  `exit' sees the
;; stopped session and intact draft.
;; An extension or host request can block get_state or prevent settlement.
;; Request and cancellation frames for those protocols are dispatched immediately.
;; The ready frame's shell capability is available as :bash-exclude-from-context.
;; Finished child messages are available in :subagent-messages, an id-keyed map.

;;; Code:

(require 'omacs)
(require 'omacs-rpc)
(require 'cl-lib)
(require 'seq)
(require 'subr-x)

(declare-function omacs-sessions-read-file "omacs-sessions" (file))

(cl-defstruct omacs-message
  "A completed wire message in one conversation."
  id role turn data)

(cl-defstruct (omacs-tool-call
               (:constructor make-omacs-tool-call
                             (&key id name agent message-id turn args ((:args-text args-cache))
                                   intent preview partial result is-error status started ended request plist)))
  "The latest state of a main or child agent's tool call."
  id name agent message-id turn args args-cache args-parts intent preview partial result
  is-error status started ended request plist)

(defun omacs-tool-call-args-text (call)
  "Return the raw arguments streamed for CALL, or nil before the first delta."
  (when-let* ((parts (omacs-tool-call-args-parts call)))
    (setf (omacs-tool-call-args-cache call)
          (apply #'concat (omacs-tool-call-args-cache call) (nreverse parts))
          (omacs-tool-call-args-parts call) nil))
  (omacs-tool-call-args-cache call))

(gv-define-setter omacs-tool-call-args-text (value call)
  `(omacs-session--set-args-text ,call ,value))

(defun omacs-session--set-args-text (call value)
  (setf (omacs-tool-call-args-parts call) nil
        (omacs-tool-call-args-cache call) value))

(cl-defstruct omacs-ticket
  "One submitted prompt and its admission or run outcome."
  id text images behavior replace before-send queued-before state error)

(cl-defstruct (omacs-session--sync (:constructor omacs-session--make-sync))
  attach transition frames pages settled fallback)

(cl-defstruct (omacs-session (:constructor omacs-session--make))
  "A running or stopped oh-my-pi conversation, independent of its views."
  root cwd id file name activity activity-since stalled state model thinking
  thinking-levels stats queue-steering queue-follow-up queue-live-steered
  steering-mode follow-up-mode interrupt-mode
  (auto-retry-enabled 'unknown) auto-compaction-enabled
  fast-mode fast-mode-active slow-mode-supported slow-mode-enabled usage-limit goal
  commands todo-phases (turn 0) messages transcript-buffer composer-buffer draft
  label data rpc approval-mode messages-tail message-starts stream-tools tools tool-order
  tool-tail tickets held held-tail (transitions 0) name-pending compaction-from
  created-from ready-timer startup-left startup-ready sync resync-on-settle out-of-sync
  startup-commands persistence-file
  retry-backoff-p stop-queue stop-timer kill-timer stopping stop-callbacks idle-timer (bash-count 0)
  unknown-frames)

(defvar omacs-session--registry nil)
(defvar omacs-session--frame-handlers (make-hash-table :test #'equal))
(defvar omacs-session--subagent-handlers (make-hash-table :test #'equal))
(defvar omacs-session-change-functions nil
  "Abnormal hook called with SESSION, WHAT changed, and event-specific DATA.
Core events include activity, stalled, identity, model, stats, queue, commands,
todos, modes, usage-limit, goal, message, tool-call, ticket, notice, shell-end,
branch-summary, conversation-changed, resync, current, exit-queue, and exit.
The current event tells that SESSION became the one shown most recently.
The exit-queue DATA is the list of queued texts, steering first.")

(defvar omacs-session-startup-functions nil
  "Abnormal hook called with SESSION once after each process starts.
Core negotiation and any attach resync have completed.  Functions may send
process-scoped setup requests; these go on the wire before held input.
The hook also runs after a restart, but not when the same process switches
conversations.")

(define-error 'omacs-session-launch-refused "Omp launch refused" 'omacs-error)

(defvar omacs-session-launch-functions nil
  "Abnormal hook called with (SESSION ARGS) before every omp launch.
Each function returns the argument list for the next function or the launch.
To refuse, signal `omacs-session-launch-refused' with (list REASON), where
REASON is the text to show in the stopped session's transcript.

ARGS begins with \"--mode\" \"rpc-ui\".  A new conversation has no selector;
a journal start has \"--resume\" FILE, and a continue has \"--continue\".
Leave the selector unchanged.  A fresh `omacs-session-start' or a retry uses
the caller's options or defaults for \"--model\" and \"--thinking\" when
non-nil, including with a selector; `omacs-session-restart' omits both.
\"--approval-mode\" is present when set.  `omacs-omp-extra-args' comes last;
return a new list instead of mutating that shared list.")

(defconst omacs-session--transition-commands
  '("new_session" "switch_session" "fork" "branch" "navigate_tree"))

(defun omacs-session-notify (session what &optional data)
  "Tell observers of SESSION that WHAT changed, supplying DATA."
  (run-hook-wrapped
   'omacs-session-change-functions
   (lambda (function)
     (omacs-call-handler what function session what data)
     nil)))

(defun omacs-session--add-handler (table type function depth)
  (let ((handlers (cl-remove function (gethash type table) :key #'cdr :test #'equal)))
    (puthash type (cl-stable-sort (append handlers (list (cons (or depth 0) function)))
                                  #'< :key #'car)
             table)))

(defun omacs-session-add-frame-handler (type function &optional depth)
  "Register FUNCTION for wire TYPE, called with (SESSION FRAME).
Lower DEPTH runs first, with registration order breaking ties.
Core state changes are complete before all registered handlers."
  (omacs-session--add-handler omacs-session--frame-handlers type function depth))

(defun omacs-session-add-subagent-frame-handler (type function &optional depth)
  "Register FUNCTION for child event TYPE, called with (SESSION AGENT-ID EVENT).
Lower DEPTH runs first.  These handlers run before outer sub-agent handlers."
  (omacs-session--add-handler omacs-session--subagent-handlers type function depth))

(defun omacs-session--notice (session level text source)
  (when (and (stringp text) (not (string-empty-p text)))
    (omacs-session-notify session 'notice (list :level level :text text :source source))))

(defun omacs-session-get (session key &optional default)
  "Return the value attached to SESSION under KEY, or DEFAULT."
  (gethash key (omacs-session-data session) default))

(defun omacs-session-put (session key value)
  "Attach VALUE to SESSION under KEY and return VALUE."
  (puthash key value (omacs-session-data session)))

(defun omacs-sessions (&optional include-stopped)
  "Return live sessions, most recently shown first.
With INCLUDE-STOPPED, include stopped conversations still in the registry."
  (if include-stopped
      (copy-sequence omacs-session--registry)
    (cl-remove-if-not #'omacs-session-live-p omacs-session--registry)))

(defun omacs-session-current (&optional root)
  "Return the most recently shown conversation for ROOT, or nil.
ROOT defaults to the current buffer's project."
  (let ((directory (if root (file-name-as-directory (expand-file-name root))
                     (omacs-project-root))))
    (cl-find directory omacs-session--registry :test #'equal :key #'omacs-session-root)))

(defun omacs-session-for-buffer (&optional buffer)
  "Return BUFFER's own session or the current session of its project.
BUFFER defaults to the current buffer."
  (with-current-buffer (or buffer (current-buffer))
    (or omacs-buffer-session (omacs-session-current))))

(defun omacs-session-set-current (session)
  "Record that SESSION was shown most recently."
  (when (or (omacs-session-live-p session) (memq session omacs-session--registry))
    (let ((moved (not (eq session (car omacs-session--registry)))))
      (setq omacs-session--registry (cons session (delq session omacs-session--registry)))
      (omacs-session--arm-idle session)
      (when moved
        (omacs-session-notify session 'current)))))

(defun omacs-session-forget (session)
  "Remove SESSION from the registry without altering its process or views."
  (setq omacs-session--registry (delq session omacs-session--registry)))

(defun omacs-session-buffer-name (session kind &optional id)
  "Return the name of SESSION's buffer of KIND, qualified by ID if supplied."
  (if (eq kind 'log) "*omacs-log*"
    (format "%s*omacs-%s: %s%s*"
            (if (memq kind '(rpc stderr)) " " "") kind (omacs-session-label session)
            (if id (format "/%s" id) ""))))

(defun omacs-session--allocate-label (root &optional wanted)
  "Return a label for a new session of ROOT that no other session has.
It is WANTED when that is free, else the name of ROOT's directory, with
a number appended while another session has the label."
  (let* ((base (file-name-nondirectory (directory-file-name root)))
         (taken (mapcar #'omacs-session-label omacs-session--registry))
         (label (or wanted base))
         (counter 1))
    (dolist (buffer (buffer-list))
      (when-let* ((session (buffer-local-value 'omacs-buffer-session buffer)))
        (push (omacs-session-label session) taken)))
    (when (member label taken)
      (setq label base))
    (while (member label taken)
      (setq label (format "%s<%d>" base (cl-incf counter))))
    label))

(defun omacs-session-live-p (session)
  "Return non-nil when SESSION has a live associated process."
  (and session (omacs-rpc-live-p (omacs-session-rpc session))))

(defun omacs-session--cannot-run (failure)
  (signal 'omacs-error
          (list (format "Cannot run omp; check omacs-omp-program (%S): %s"
                        omacs-omp-program
                        (if (stringp failure) failure (error-message-string failure))))))

(defun omacs-session--check-version (directory)
  (let ((default-directory directory))
    (with-temp-buffer
      (let ((status
             (condition-case err
                 (call-process omacs-omp-program nil '(t nil) nil "--version")
               (file-error (omacs-session--cannot-run err)))))
        (unless (eql status 0)
          (omacs-session--cannot-run (format "--version exited with %s" status)))
        (goto-char (point-min))
        (unless (and (re-search-forward "^omp/\\([0-9]+\\.[0-9]+\\.[0-9]+\\)" nil t)
                     (not (version< (match-string 1) "19.1.0")))
          (signal 'omacs-error (list (format "Omacs requires omp 19.1.0 or newer (%s --version)"
                                            omacs-omp-program))))))))

(defun omacs-session--command-line (resume continue model thinking approval-mode)
  (append '("--mode" "rpc-ui")
          (cond (resume (list "--resume" resume)) (continue '("--continue")))
          (when model (list "--model" model))
          (when thinking (list "--thinking" (format "%s" thinking)))
          (when approval-mode (list "--approval-mode" (format "%s" approval-mode)))
          omacs-omp-extra-args))

(cl-defun omacs-session-start (root &key resume continue (model omacs-default-model)
                                  (thinking omacs-default-thinking)
                                  (approval-mode omacs-approval-mode)
                                  label)
  "Start a session from ROOT and return it, stopped if launch was refused.
RESUME is a saved session file; CONTINUE resumes the most recent session.
MODEL, THINKING, and APPROVAL-MODE override the corresponding customization.
LABEL names the session and its buffers when no other session has it."
  (when (and resume continue)
    (signal 'omacs-error '("Choose either resume or continue, not both")))
  (let* ((root (file-name-as-directory (expand-file-name root)))
         (session (omacs-session--make
                   :root root :cwd root :file resume
                   :label (omacs-session--allocate-label root label)
                   :approval-mode approval-mode
                   :data (make-hash-table :test #'equal)
                   :tickets (make-hash-table :test #'equal)
                   :unknown-frames (make-hash-table :test #'equal))))
    (omacs-session--reset-history session)
    (omacs-session--launch
     session (omacs-session--command-line resume continue model thinking approval-mode)
     (or resume continue))
    session))

(defun omacs-session--connection-exit (session connection event)
  (let* ((retired (omacs-session-get session :retired-connections))
         (entry (assq connection retired)))
    (cond
     (entry
      (omacs-session-put session :retired-connections (delq entry retired))
      (dolist (function (cdr entry))
        (omacs-call-handler 'stop function session event)))
     ((eq connection (omacs-session-rpc session))
      (omacs-session--exit session event)))))

(defun omacs-session--retire-connection (session)
  ;; The old process can be dead before its exit reaches the session.
  ;; End its work now; its own exit still delivers the stop callbacks.
  (when-let* ((old (omacs-session-rpc session))
              ((not (omacs-session-live-p session)))
              ((not (eq (omacs-session-activity session) 'stopped))))
    (let ((callbacks (nreverse (omacs-session-stop-callbacks session))))
      (omacs-session-put session :retired-connections
                         (cons (cons old callbacks) (omacs-session-get session :retired-connections)))
      (setf (omacs-session-stop-callbacks session) nil)
      (omacs-session--exit session "previous omp exited before restart"))))

(defun omacs-session--launch (session args attach)
  (condition-case err
      (progn
        (run-hook-wrapped
         'omacs-session-launch-functions
         (lambda (function)
           (setq args (funcall function session args))
           nil))
        (let ((directory (omacs-session-cwd session))
              connection)
          (omacs-session--check-version directory)
          (omacs-session--retire-connection session)
          (setq connection
                (condition-case err
                    (omacs-rpc-start
                     :name (omacs-session-label session) :program omacs-omp-program
                     :directory directory
                     :args args
                     :on-frame (lambda (frame) (omacs-session--receive session frame))
                     :on-exit (lambda (event) (omacs-session--connection-exit session connection event))
                     :on-error (lambda (reason) (omacs-session--notice session 'error reason 'protocol))
                     :on-stalled (lambda (command) (omacs-session--set-stalled session command)))
                  (file-error (omacs-session--cannot-run err))))
          (setf (omacs-session-rpc session) connection))
        (omacs-session-put session :bash-exclude-from-context nil)
        (setf (omacs-session-created-from session) (if attach 'attach 'new)
              (omacs-session-startup-ready session) nil
              (omacs-session-ready-timer session)
              (run-at-time 30 nil #'omacs-session--startup-failed session "No ready frame within 30 s"))
        (omacs-session--set-modes session :auto-retry 'unknown)
        (omacs-session--change-activity session 'starting))
    (omacs-session-launch-refused
     (let ((reason (or (cadr err) (error-message-string err))))
       (omacs-log "omp launch refused: %s" reason)
       (omacs-session--change-activity session 'stopped)
       ;; The exit notice also supplies the retry button in a not-yet-open view.
       (omacs-session--notice session 'error reason 'exit))))
  (omacs-session-set-current session))

(defun omacs-session-restart (session)
  "Restart stopped SESSION with its last known session file and retained draft."
  (when (omacs-session-live-p session)
    (signal 'omacs-error '("Stop the running session before restarting it")))
  (unless (omacs-session-file session)
    (signal 'omacs-error '("No saved session file to restart")))
  ;; Use the model and thinking level saved in the session, not start defaults.
  (omacs-session--launch
   session (omacs-session--command-line (omacs-session-file session) nil nil nil
                                        (omacs-session-approval-mode session))
   t)
  session)

(defun omacs-session-retry-start (session &optional continue)
  "Retry starting fileless SESSION, retaining its draft and views.
With CONTINUE non-nil, ask omp to resume the most recent session."
  (when (or (omacs-session-live-p session) (omacs-session-file session))
    (signal 'omacs-error '("Retry startup requires a stopped session with no saved file")))
  (omacs-session--launch
   session (omacs-session--command-line nil continue omacs-default-model omacs-default-thinking
                                        (omacs-session-approval-mode session))
   continue)
  session)

(defun omacs-session--set-stalled (session command)
  (unless (equal (omacs-session-stalled session) command)
    (setf (omacs-session-stalled session) command)
    (omacs-session-notify session 'stalled command)))

(defun omacs-session--change-activity (session activity)
  (let ((previous (omacs-session-activity session)))
    (unless (eq previous activity)
      (setf (omacs-session-activity session) activity
            (omacs-session-activity-since session) (float-time))
      (omacs-session-notify session 'activity previous)
      (omacs-session--arm-idle session))))

(defun omacs-session--buffer-visible-p (buffer focused)
  (and (buffer-live-p buffer)
       (cl-some (lambda (window)
                  (or (not focused) (frame-focus-state (window-frame window))))
                (get-buffer-window-list buffer nil 'visible))))

(defun omacs-session--visible-p (session &optional focused)
  (or (omacs-session--buffer-visible-p (omacs-session-transcript-buffer session) focused)
      (omacs-session--buffer-visible-p (omacs-session-composer-buffer session) focused)))

(defun omacs-session--maybe-notify-user (session what data)
  (when (and omacs-notify-function
             (not (if (eq what 'request)
                      (omacs-session--buffer-visible-p (omacs-session-transcript-buffer session) t)
                    (omacs-session--visible-p session t))))
    (omacs-call-handler what omacs-notify-function session what data)))

(defun omacs-session-idle-p (session)
  "Return non-nil if SESSION is ready to switch conversations in place."
  (and (omacs-session-live-p session)
       (omacs-session-startup-ready session)
       (eq (omacs-session-activity session) 'idle)
       (zerop (omacs-session-transitions session))
       (not (omacs-session--working-p session))
       (not (omacs-session-held session))
       (not (omacs-session-sync session))
       (not (omacs-session-out-of-sync session))
       (not (omacs-session-resync-on-settle session))
       (not (omacs-session-stopping session))))

(defun omacs-session--settled-hidden-p (session)
  (and omacs-idle-timeout (omacs-session-idle-p session)
       (not (omacs-session--visible-p session))
       (seq-empty-p (omacs-session-get session :composer-images))
       (let ((buffer (omacs-session-composer-buffer session)))
         (if (buffer-live-p buffer)
             (zerop (buffer-size buffer))
           (string-empty-p (or (omacs-session-draft session) ""))))))

(defun omacs-session--arm-idle (session)
  (let ((timer (omacs-session-idle-timer session)))
    (cond
     ((omacs-session--settled-hidden-p session)
      (unless timer
        (setf (omacs-session-idle-timer session)
              (run-at-time omacs-idle-timeout nil #'omacs-session--idle-expired session))))
     (timer
      (cancel-timer timer)
      (setf (omacs-session-idle-timer session) nil)))))

(defun omacs-session--idle-expired (session)
  (setf (omacs-session-idle-timer session) nil)
  (when (omacs-session--settled-hidden-p session)
    (omacs-session-forget session)
    (omacs-session-stop session)
    (dolist (buffer (list (omacs-session-transcript-buffer session)
                         (omacs-session-composer-buffer session)))
      (when (buffer-live-p buffer)
        (with-current-buffer buffer
          ;; The process is already stopping; do not ask to stop it again.
          (let ((kill-buffer-query-functions nil))
            (kill-buffer buffer)))))))

(defun omacs-session--visibility-changed (_frame)
  (dolist (session (omacs-sessions))
    (omacs-session--arm-idle session)))

(defun omacs-session--working-p (session)
  (or (memq (omacs-session-activity session) '(working waiting compacting retrying))
      (> (omacs-session-bash-count session) 0)
      (omacs-session--prompt-active-p session)))

(defun omacs-session--stop-eof (session)
  (when-let* ((timer (omacs-session-stop-timer session)))
    (cancel-timer timer)
    (setf (omacs-session-stop-timer session) nil))
  (omacs-rpc-close (omacs-session-rpc session)))

(defun omacs-session--stop-if-settled (session)
  (when (and (omacs-session-stopping session) (not (omacs-session--working-p session)))
    (omacs-session--stop-eof session)))

(defun omacs-session--queue-texts (session)
  ;; The first liveSteered entries are already in a running response.
  (let ((taken (or (omacs-session-queue-live-steered session) 0))
        texts)
    (seq-doseq (text (omacs-session-queue-steering session))
      (if (> taken 0) (cl-decf taken) (push text texts)))
    (seq-doseq (text (omacs-session-queue-follow-up session))
      (push text texts))
    (nreverse texts)))

(defun omacs-session--accept-stop-queue (session data)
  ;; The server knows which entries were withdrawn before becoming messages.
  ;; A truncated reply cannot replace the client snapshot.
  (when (and (vectorp (omacs-get data "steering")) (vectorp (omacs-get data "followUp"))
             (not (omacs-get data "truncated")))
    (let (texts)
      (dolist (kind '("steering" "followUp"))
        (seq-doseq (entry (omacs-get data kind))
          (when-let* ((text (omacs-get entry "text")) ((stringp text)))
            (push text texts))))
      (setf (omacs-session-stop-queue session) (cons t (nreverse texts))))))

(defun omacs-session-stop (session &optional then)
  "Stop SESSION asynchronously, calling THEN with (SESSION DESCRIPTION) at exit.
Drain output, giving active work up to two seconds to abort and the process
up to five seconds total to exit."
  (if (not (omacs-session-live-p session))
      (omacs-call-handler 'stop then session "not running")
    (when then
      (push then (omacs-session-stop-callbacks session)))
    (unless (omacs-session-stopping session)
      (setf (omacs-session-stopping session) t
            (omacs-session-kill-timer session)
            (run-at-time 5 nil #'omacs-rpc-kill (omacs-session-rpc session)))
      (omacs-session--arm-idle session)
      (when-let* ((sync (omacs-session-sync session)))
        (setf (omacs-session-sync session) nil)
        (omacs-session--replay-frames session (nreverse (omacs-session--sync-frames sync))))
      (if (and (omacs-session-startup-ready session) (omacs-session--working-p session))
          (progn
            (setf (omacs-session-stop-timer session)
                  (run-at-time 2 nil #'omacs-session--stop-eof session))
            (when-let* ((texts (omacs-session--queue-texts session)))
              (setf (omacs-session-stop-queue session) (cons t texts)))
            (if (or (> (length (omacs-session-queue-steering session)) 0)
                    (> (length (omacs-session-queue-follow-up session)) 0)
                    (> (hash-table-count (omacs-session-tickets session)) 1))
                (omacs-session-request
                 session "abort_and_restore_queue" nil
                 :then (lambda (data _) (omacs-session--accept-stop-queue session data))
                 :else (lambda (_message response)
                         (when (and response (omacs-session-live-p session))
                           (omacs-session-request session "abort"))))
              (omacs-session-request session "abort"))
            (when (and (omacs-session-live-p session) (> (omacs-session-bash-count session) 0))
              (omacs-session-request session "abort_bash")))
        (omacs-session--stop-eof session)))))

(defun omacs-session--exit (session event)
  (let* ((callbacks (nreverse (omacs-session-stop-callbacks session)))
         (commands (omacs-session-startup-commands session))
         (held (omacs-session-held session))
         (saved (omacs-session-stop-queue session))
         (queued (if saved (cdr saved) (omacs-session--queue-texts session))))
    (dolist (timer (list (omacs-session-ready-timer session) (omacs-session-stop-timer session)
                         (omacs-session-kill-timer session) (omacs-session-idle-timer session)))
      (when timer (cancel-timer timer)))
    (setf (omacs-session-ready-timer session) nil
          (omacs-session-stop-timer session) nil
          (omacs-session-kill-timer session) nil
          (omacs-session-idle-timer session) nil
          (omacs-session-sync session) nil
          (omacs-session-resync-on-settle session) nil
          (omacs-session-out-of-sync session) nil
          (omacs-session-retry-backoff-p session) nil
          (omacs-session-stop-queue session) nil
          (omacs-session-persistence-file session) nil
          (omacs-session-startup-commands session) nil
          (omacs-session-startup-ready session) nil
          (omacs-session-held session) nil
          (omacs-session-held-tail session) nil
          (omacs-session-stopping session) nil
          (omacs-session-stop-callbacks session) nil
          (omacs-session-transitions session) 0
          (omacs-session-bash-count session) 0
          (omacs-session-name-pending session) nil)
    (setf (omacs-session-compaction-from session) nil)
    (omacs-session--set-stalled session nil)
    (omacs-session--change-activity session 'stopped)
    (omacs-session--set-queue session nil)
    (omacs-session--set-branch-summary session nil)
    (omacs-session--abort-held-input session held)
    (dolist (command commands)
      (omacs-call-handler 'startup-command-abort (nth 3 command) "Command not sent" nil))
    ;; Restore draft fragments by prepending them, newest submitted first.
    (dolist (ticket (sort (hash-table-values (omacs-session-tickets session))
                          (lambda (a b)
                            (string-version-lessp (omacs-ticket-id b) (omacs-ticket-id a)))))
      (when (memq (omacs-ticket-state ticket) '(held sent admitted))
        ;; omp can publish the new queue entry before acknowledging admission.
        ;; Keep the more complete submission (including images), not its chip.
        (when (and (eq (omacs-ticket-state ticket) 'sent)
                   (omacs-ticket-queued-before ticket)
                   (> (cl-count (omacs-ticket-text ticket) queued :test #'equal)
                      (omacs-ticket-queued-before ticket)))
          (setq queued (cl-delete (omacs-ticket-text ticket) queued :test #'equal
                                  :count 1 :from-end t)))
        (omacs-session--set-ticket session ticket 'aborted)))
    (clrhash (omacs-session-tickets session))
    (when queued
      (omacs-session-notify session 'exit-queue queued))
    (dolist (call (omacs-session-tool-calls session))
      (when (memq (omacs-tool-call-status call) '(streaming running))
        (setf (omacs-tool-call-status call) 'unknown
              (omacs-tool-call-ended call) (float-time))
        (omacs-session-notify session 'tool-call call)))
    (omacs-log "omp exited in %s" (omacs-session-label session))
    (omacs-session--notice session 'warning (format "omp: %s" event) 'exit)
    (omacs-session-notify session 'exit event)
    (dolist (function callbacks)
      (omacs-call-handler 'stop function session event))))

(defun omacs-session--confirm-emacs-exit ()
  (or (not (cl-some #'omacs-session--working-p (omacs-sessions)))
      noninteractive
      (yes-or-no-p "Stop the working omp sessions and exit Emacs? ")))

(defun omacs-session--stop-all ()
  (let ((deadline (+ (float-time) 5))
        (sessions (omacs-sessions)))
    (dolist (session sessions)
      (omacs-session-stop session))
    (while (and (omacs-sessions) (< (float-time) deadline))
      (accept-process-output nil (max 0 (min 0.05 (- deadline (float-time))))))
    (dolist (session (omacs-sessions))
      (omacs-rpc-kill (omacs-session-rpc session)))))

;; Commands and startup

(defun omacs-session-send (session frame)
  "Send SESSION a non-command JSON plist FRAME."
  (omacs-rpc-send (omacs-session-rpc session) frame))

(defun omacs-session--shell-end (session)
  (cl-decf (omacs-session-bash-count session))
  (omacs-session-notify session 'shell-end)
  (omacs-session--arm-idle session)
  (omacs-session--stop-if-settled session))

(defun omacs-session--set-branch-summary (session active)
  (unless (eq (omacs-session-get session :branch-summary) active)
    (omacs-session-put session :branch-summary active)
    (omacs-session-notify session 'branch-summary active)))

(cl-defun omacs-session-request (session command &optional params &key then else)
  "Send COMMAND with plist PARAMS to SESSION and return its id.
Before startup finishes, queue the command and return nil.
THEN receives (DATA RESPONSE), ELSE receives (MESSAGE RESPONSE).
A successful history transition starts resync before THEN is invoked."
  (if (or (omacs-session-startup-ready session) (omacs-session-stopping session)
          (not (omacs-session-live-p session)))
      (omacs-session--request session command params then else)
    (push (list command params then else) (omacs-session-startup-commands session))
    nil))

(defun omacs-session--request (session command params then else)
  (let* ((transition (member command omacs-session--transition-commands))
         (branch-summary (and (equal command "navigate_tree")
                              (eq (plist-get params :summarize) t)))
         (shell (equal command "bash"))
         (connection (omacs-session-rpc session)))
    (when transition (cl-incf (omacs-session-transitions session)))
    (when branch-summary (omacs-session--set-branch-summary session t))
    (when shell (cl-incf (omacs-session-bash-count session)))
    (omacs-session--arm-idle session)
    (condition-case err
        (omacs-rpc-request
         connection command params
         :then (lambda (data response)
                 (when branch-summary (omacs-session--set-branch-summary session nil))
                 (cond
                  (transition
                   (cl-decf (omacs-session-transitions session))
                   (if (or (omacs-get data "cancelled") (omacs-get data "aborted"))
                       (progn
                         (omacs-session--notice session 'info
                                                (format "%s was cancelled" command) command)
                         (omacs-session--release-input session))
                     (unless (omacs-session-stopping session)
                       (omacs-session-resync session command))))
                  (shell (omacs-session--shell-end session))
                  ((equal command "set_session_name")
                   (omacs-session--set-identity session :name (string-trim (plist-get params :name))))
                  ((equal command "get_state")
                   (omacs-session--apply-state
                    session data nil (not (equal (omacs-session-file session) (omacs-get data "sessionFile")))))
                  ((equal command "get_session_stats") (omacs-session--set-stats session data))
                  ((equal command "get_available_commands")
                   (omacs-session--set-commands session (omacs-get data "commands")))
                  ((equal command "set_todos")
                   (omacs-session--set-todos session (omacs-get data "todoPhases")))
                  ((equal command "goal")
                   (omacs-session--set-goal session (omacs-get data "state")))
                  (t (omacs-session--apply-mode-response session command params data)))
                 (omacs-call-handler command then data response))
         :else (lambda (message response)
                 (when response
                   (when transition
                     (when branch-summary (omacs-session--set-branch-summary session nil))
                     (cl-decf (omacs-session-transitions session))
                     (omacs-session--release-input session))
                   (when shell
                     (omacs-session--shell-end session)))
                 (if else
                     (omacs-call-handler command else message response)
                   (when response
                     (omacs-session--notice session 'error message command)))))
      (error
       (when (and (eq connection (omacs-session-rpc session))
                  (omacs-session-live-p session))
         (when transition (cl-decf (omacs-session-transitions session)))
         (when branch-summary (omacs-session--set-branch-summary session nil))
         (when shell (cl-decf (omacs-session-bash-count session)))
         (omacs-session--arm-idle session))
       (signal (car err) (cdr err))))))

(defun omacs-session--startup-failed (session reason)
  (omacs-log "omp startup failed: %s" reason)
  (omacs-session--notice session 'error reason 'startup)
  (omacs-rpc-kill (omacs-session-rpc session)))

(defun omacs-session--startup-complete (session)
  (when (and (zerop (omacs-session-startup-left session))
             (not (or (omacs-session-sync session) (omacs-session-stopping session))))
    (unless (omacs-session-startup-ready session)
      (setf (omacs-session-startup-ready session) t)
      (setf (omacs-session-startup-commands session)
            (nreverse (omacs-session-startup-commands session)))
      (run-hook-wrapped
       'omacs-session-startup-functions
       (lambda (function)
         (omacs-call-handler 'startup function session)
         nil))
      ;; Commands need negotiation, not valid conversation history.  The
      ;; prompt/action queue still waits for identity and history recovery.
      (while (and (omacs-session-startup-commands session)
                  (omacs-session-live-p session) (not (omacs-session-stopping session)))
        (let ((command (pop (omacs-session-startup-commands session))))
          (condition-case err
              (apply #'omacs-session--request session command)
            ((error quit)
             (omacs-call-handler 'startup-command-abort (nth 3 command)
                                 (error-message-string err) nil))))))
    (omacs-session--release-input session)))

(defun omacs-session--startup-request (session command params handler)
  (omacs-rpc-request
   (omacs-session-rpc session) command params
   :startup t
   :then (lambda (data _response)
           (when (or (not handler) (funcall handler data))
             (cl-decf (omacs-session-startup-left session))
             (omacs-session--startup-complete session)))
   :else (lambda (message response)
           (when response
             (if (equal command "get_state")
                 (progn
                   (cl-decf (omacs-session-startup-left session))
                   (omacs-session--sync-failed session command message)
                   (omacs-session--startup-complete session))
               (omacs-session--startup-failed session (format "%s failed" command)))))))

(defun omacs-session--ready (session frame)
  (when-let* ((timer (omacs-session-ready-timer session)))
    (cancel-timer timer)
    (setf (omacs-session-ready-timer session) nil)
    (omacs-session-put session :bash-exclude-from-context
                       (eq (gethash "supportsBashExcludeFromContext" frame) t))
    (cond
     ((omacs-session-stopping session) nil)
     ((not (seq-contains-p (omacs-get frame "supportedProtocolVersions") 2))
      (omacs-session--startup-failed session "omp does not offer RPC protocol 2"))
     (t
      (let ((attach (eq (omacs-session-created-from session) 'attach)))
        (setf (omacs-session-startup-left session) 5)
        (when attach
          (setf (omacs-session-sync session) (omacs-session--make-sync :attach t)))
        (omacs-session--startup-request
         session "negotiate_protocol" '(:protocolVersion 2)
         (lambda (data)
           (or (eql (omacs-get data "protocolVersion") 2)
               (progn
                 (omacs-session--startup-failed session "omp did not negotiate RPC protocol 2")
                 nil))))
        (omacs-session--startup-request
         session "set_event_filter" '(:events :null :messageUpdates "delta")
         (lambda (data)
           (or (equal (omacs-get data "messageUpdates") "delta")
               (progn
                 (omacs-session--startup-failed session "omp did not enable delta updates")
                 nil))))
        (omacs-session--startup-request
         session "set_subagent_subscription"
         (list :level (format "%s" omacs-subagent-subscription)) nil)
        (omacs-session--startup-request
         session "get_state" nil
         (lambda (data)
           (condition-case nil
               (omacs-session--apply-state session data t t)
             ((error quit)
              (omacs-session--sync-failed session "get_state" "Invalid response")))
           t))
        (omacs-session--startup-request
         session "get_available_commands" nil
         (lambda (data)
           (omacs-session--set-commands session (omacs-get data "commands"))
           t))
        (when attach
          (omacs-session--history-page session)))))))

(defun omacs-session--header-cwd (file)
  (when (and (omacs-local-file-name-p file) (file-name-absolute-p file))
    (let ((cwd (plist-get (omacs-sessions-read-file file) :cwd)))
      (when (and (omacs-local-file-name-p cwd) (file-name-absolute-p cwd))
        (file-name-as-directory (expand-file-name cwd))))))

(defun omacs-session--conversation-changed (session reason)
  (setf (omacs-session-persistence-file session) nil)
  (omacs-session-notify session 'conversation-changed reason))

(cl-defun omacs-session--set-identity (session &key
                                             (id (omacs-session-id session))
                                             (file (omacs-session-file session) file-given)
                                             (name (omacs-session-name session))
                                             (cwd (omacs-session-cwd session)))
  (let ((moved (not (equal cwd (omacs-session-cwd session))))
        (old-id (omacs-session-id session))
        (persistence-file (omacs-session-persistence-file session)))
    (unless (and (not moved)
                 (equal id (omacs-session-id session))
                 (equal file (omacs-session-file session))
                 (equal name (omacs-session-name session)))
      (setf (omacs-session-id session) id
            (omacs-session-file session) file
            (omacs-session-name session) name
            (omacs-session-cwd session) cwd)
      (cond
       ((and persistence-file (stringp id)
             ;; omp embeds the new id in the sibling named by the notice.
             (string-suffix-p (concat "_" id ".jsonl") persistence-file)
             (or (not file-given) (equal file persistence-file)))
        (when file-given (setf (omacs-session-persistence-file session) nil)))
       ((and old-id (not (equal id old-id)))
        (omacs-session--conversation-changed session 'identity)))
      (when moved
        (dolist (buffer (buffer-list))
          (when (eq (buffer-local-value 'omacs-buffer-session buffer) session)
            (with-current-buffer buffer
              (setq default-directory cwd)))))
      (omacs-session-notify session 'identity))))

(defun omacs-session-json-equal-p (left right)
  "Return non-nil when the parsed JSON values LEFT and RIGHT match.
Compare objects by keys and values rather than hash table identity."
  (cond
   ((eq left right) t)
   ((and (hash-table-p left) (hash-table-p right))
    (and (= (hash-table-count left) (hash-table-count right))
         (catch 'different
           (maphash (lambda (key value)
                      (unless (omacs-session-json-equal-p value (gethash key right :missing))
                        (throw 'different nil)))
                    left)
           t)))
   ((and (vectorp left) (vectorp right))
    (let ((count (length left))
          (index 0))
      (and (= count (length right))
           (progn
             (while (and (< index count)
                         (omacs-session-json-equal-p (aref left index) (aref right index)))
               (cl-incf index))
             (= index count)))))
   (t (equal left right))))

(cl-defun omacs-session--set-model (session &key
                                          (model (omacs-session-model session))
                                          (thinking (omacs-session-thinking session))
                                          (levels (omacs-session-thinking-levels session)))
  (unless (and (omacs-session-json-equal-p model (omacs-session-model session))
               (equal thinking (omacs-session-thinking session))
               (equal levels (omacs-session-thinking-levels session)))
    (setf (omacs-session-model session) model
          (omacs-session-thinking session) thinking
          (omacs-session-thinking-levels session) levels)
    (omacs-session-notify session 'model)))

(defun omacs-session--set-queue (session frame)
  (let ((steering (omacs-get frame "steering"))
        (follow-up (omacs-get frame "followUp"))
        (live-steered (omacs-get frame "liveSteered")))
    ;; Preserve the last usable snapshot if an invalid frame arrives before exit.
    (unless (and (or (null steering) (vectorp steering))
                 (or (null follow-up) (vectorp follow-up))
                 (or (null live-steered) (natnump live-steered)))
      (signal 'omacs-error '("Invalid RPC queue snapshot")))
    (unless (and (equal steering (omacs-session-queue-steering session))
                 (equal follow-up (omacs-session-queue-follow-up session))
                 (equal live-steered (omacs-session-queue-live-steered session)))
      (setf (omacs-session-queue-steering session) steering
            (omacs-session-queue-follow-up session) follow-up
            (omacs-session-queue-live-steered session) live-steered)
      (omacs-session-notify session 'queue))))

(defun omacs-session--set-commands (session commands)
  (unless (omacs-session-json-equal-p commands (omacs-session-commands session))
    (setf (omacs-session-commands session) commands)
    (omacs-session-notify session 'commands)))

(defun omacs-session--set-todos (session phases)
  (unless (omacs-session-json-equal-p phases (omacs-session-todo-phases session))
    (setf (omacs-session-todo-phases session) phases)
    (omacs-session-notify session 'todos)))

(cl-defun omacs-session--set-modes
    (session &key
             (steering (omacs-session-steering-mode session))
             (follow-up (omacs-session-follow-up-mode session))
             (interrupt (omacs-session-interrupt-mode session))
             (auto-retry (omacs-session-auto-retry-enabled session))
             (auto-compaction (omacs-session-auto-compaction-enabled session))
             (fast (omacs-session-fast-mode session))
             (fast-active (omacs-session-fast-mode-active session))
             (slow-supported (omacs-session-slow-mode-supported session))
             (slow (omacs-session-slow-mode-enabled session)))
  (unless (and (equal steering (omacs-session-steering-mode session))
               (equal follow-up (omacs-session-follow-up-mode session))
               (equal interrupt (omacs-session-interrupt-mode session))
               (eq auto-retry (omacs-session-auto-retry-enabled session))
               (eq auto-compaction (omacs-session-auto-compaction-enabled session))
               (eq fast (omacs-session-fast-mode session))
               (eq fast-active (omacs-session-fast-mode-active session))
               (eq slow-supported (omacs-session-slow-mode-supported session))
               (eq slow (omacs-session-slow-mode-enabled session)))
    (setf (omacs-session-steering-mode session) steering
          (omacs-session-follow-up-mode session) follow-up
          (omacs-session-interrupt-mode session) interrupt
          (omacs-session-auto-retry-enabled session) auto-retry
          (omacs-session-auto-compaction-enabled session) auto-compaction
          (omacs-session-fast-mode session) fast
          (omacs-session-fast-mode-active session) fast-active
          (omacs-session-slow-mode-supported session) slow-supported
          (omacs-session-slow-mode-enabled session) slow)
    (omacs-session-notify session 'modes)))

(defun omacs-session--apply-mode-response (session command params data)
  (pcase command
    ("set_steering_mode"
     (omacs-session--set-modes session :steering (plist-get params :mode)))
    ("set_follow_up_mode"
     (omacs-session--set-modes session :follow-up (plist-get params :mode)))
    ("set_interrupt_mode"
     (omacs-session--set-modes session :interrupt (plist-get params :mode)))
    ("set_auto_retry"
     (omacs-session--set-modes session :auto-retry (eq (plist-get params :enabled) t)))
    ("set_auto_compaction"
     (omacs-session--set-modes session :auto-compaction (eq (plist-get params :enabled) t)))
    ("set_fast_mode"
     (omacs-session--set-modes session :fast (omacs-get data "enabled")
                               :fast-active (omacs-get data "active")))
    ("set_slow_mode"
     (omacs-session--set-modes session :slow (omacs-get data "enabled")))))

(defun omacs-session--set-usage-limit (session usage-limit)
  (unless (omacs-session-json-equal-p usage-limit (omacs-session-usage-limit session))
    (setf (omacs-session-usage-limit session) usage-limit)
    (omacs-session-notify session 'usage-limit usage-limit)))

(defun omacs-session--set-goal (session goal)
  (unless (omacs-session-json-equal-p goal (omacs-session-goal session))
    (setf (omacs-session-goal session) goal)
    (omacs-session-notify session 'goal goal)))

(defun omacs-session--apply-state (session data &optional activity read-cwd)
  (unless (hash-table-p data)
    (signal 'omacs-error '("Expected an RPC state object")))
  (setf (omacs-session-state session) data)
  (let* ((name (omacs-get data "sessionFile"))
         (file (and (omacs-local-file-name-p name) name)))
    (omacs-session--set-identity
     session :id (omacs-get data "sessionId") :file file
     :name (omacs-get data "sessionName")
     :cwd (or (and read-cwd (omacs-session--header-cwd file))
              (omacs-session-cwd session))))
  (omacs-session--set-model
   session :model (omacs-get data "model") :thinking (omacs-get data "thinkingLevel")
   :levels (omacs-get data "thinkingLevels"))
  (omacs-session--set-queue session (omacs-get data "queuedMessages"))
  (omacs-session--set-todos session (omacs-get data "todoPhases"))
  (omacs-session--set-modes
   session :steering (gethash "steeringMode" data "one-at-a-time")
   :follow-up (gethash "followUpMode" data "one-at-a-time")
   :interrupt (gethash "interruptMode" data "immediate")
   ;; Version 19.1.1 omits retry.enabled.  Keep the last acknowledged setter.
   :auto-retry (gethash "autoRetryEnabled" data (omacs-session-auto-retry-enabled session))
   :auto-compaction (gethash "autoCompactionEnabled" data)
   :fast (gethash "fastModeEnabled" data) :fast-active (gethash "fastModeActive" data)
   :slow-supported (gethash "slowModeSupported" data) :slow (gethash "slowModeEnabled" data))
  (omacs-session--set-usage-limit session (gethash "usageLimit" data))
  (omacs-session--set-goal session (gethash "goal" data))
  (when activity
    (omacs-session--change-activity
     session
     (cond
      ((gethash "isCompacting" data) 'compacting)
      ((gethash "isStreaming" data) 'working)
      ((or (gethash "hasPendingAsyncWork" data) (not (gethash "isSettled" data t))) 'waiting)
      (t 'idle)))))

(defun omacs-session--refresh-state (session)
  (omacs-session-request session "get_state"))

(defun omacs-session--refresh-stats (session)
  (omacs-session-request session "get_session_stats"))

(defun omacs-session--set-stats (session data)
  (unless (omacs-session-json-equal-p data (omacs-session-stats session))
    (setf (omacs-session-stats session) data)
    (omacs-session-notify session 'stats)))

;; Prompt tickets

(defun omacs-session--prompt-active-p (session)
  (> (hash-table-count (omacs-session-tickets session)) 0))

(defun omacs-session--input-blocked-p (session)
  (or (not (omacs-session-startup-ready session))
      (> (omacs-session-transitions session) 0)
      (omacs-session-sync session)
      (omacs-session-out-of-sync session)
      (eq (omacs-session-resync-on-settle session) 'attach)))

(defun omacs-session--hold-input-p (session)
  (or (omacs-session-held session) (omacs-session--input-blocked-p session)))

(defun omacs-session--check-input-live (session)
  (unless (and (omacs-session-live-p session) (not (omacs-session-stopping session)))
    (signal 'omacs-error '("The session is stopped"))))

(defun omacs-session--enqueue-input (session entry)
  ;; Entries are tickets or (function . on-abort) deferred actions.
  (let ((cell (list entry))
        (tail (omacs-session-held-tail session)))
    (if tail (setcdr tail cell)
      (setf (omacs-session-held session) cell))
    (setf (omacs-session-held-tail session) cell)))

(defun omacs-session--set-ticket (session ticket state &optional error)
  (setf (omacs-ticket-state ticket) state
        (omacs-ticket-error ticket) error)
  (when (and (omacs-ticket-id ticket) (not (memq state '(sent admitted))))
    (remhash (omacs-ticket-id ticket) (omacs-session-tickets session)))
  (omacs-session-notify session 'ticket ticket)
  (omacs-session--arm-idle session)
  (omacs-session--stop-if-settled session))

(defun omacs-session--transition-prompt-p (ticket)
  (let ((case-fold-search nil)
        (text (omacs-ticket-text ticket)))
    (or (string-match-p "\\`/\\(?:move\\|wt\\|worktree\\)\\(?:[[:space:]:]\\|\\'\\)" text)
        (save-match-data
          (and (string-match "\\`/session[[:space:]:][[:space:]]*\\([^[:space:]]+\\)" text)
               (eq t (compare-strings text (match-beginning 1) (match-end 1)
                                      "delete" nil nil t)))))))

(defun omacs-session--release-transition-prompt (session ticket local)
  (when (omacs-session--transition-prompt-p ticket)
    (cl-decf (omacs-session-transitions session))
    (unless (omacs-session-stopping session)
      (if local
          (let ((reason (if (string-prefix-p "/session" (omacs-ticket-text ticket))
                            'local-delete 'local-command)))
            (omacs-session-resync session reason))
        (omacs-session--release-input session)))))

(defun omacs-session--finish-local-prompt (session ticket)
  (if (omacs-session--transition-prompt-p ticket)
      (omacs-session--release-transition-prompt session ticket t)
    (let ((case-fold-search nil))
      (when (and (not (omacs-session-stopping session))
                 (string-match-p "\\`/\\(?:fast\\|slow\\)\\(?:[[:space:]]\\|\\'\\)"
                                 (omacs-ticket-text ticket)))
        (omacs-session--refresh-state session)))))

(defun omacs-session--maybe-name (session text)
  (when (and omacs-auto-name-sessions
             (not (or (omacs-session-name session) (omacs-session-name-pending session)))
             (not (string-prefix-p "/" text)))
    (let* ((line (string-trim (substring text 0 (string-match "\n" text))))
           (name (substring line 0 (min 60 (length line)))))
      (unless (string-empty-p name)
        (setf (omacs-session-name-pending session) t)
        (omacs-session-request
         session "set_session_name" (list :name name)
         :then (lambda (&rest _) (setf (omacs-session-name-pending session) nil))
         :else (lambda (error _)
                 (setf (omacs-session-name-pending session) nil)
                 (omacs-session--notice session 'warning error "set_session_name")))))))

(defun omacs-session--prompt-ack (session ticket data &optional first)
  (when (eq (omacs-ticket-state ticket) 'sent)
    (if (and (hash-table-p data) (not (gethash "agentInvoked" data t)))
        (progn
          (omacs-session--set-ticket session ticket 'local)
          (omacs-session--finish-local-prompt session ticket))
      (omacs-session--set-ticket session ticket 'admitted)
      (when first (omacs-session--maybe-name session (omacs-ticket-text ticket))))))

(defun omacs-session--prompt-failed (session ticket message)
  (when (eq (omacs-ticket-state ticket) 'sent)
    (omacs-session--set-ticket session ticket 'failed message)
    (omacs-session--notice session 'error message "prompt")
    (omacs-session--release-transition-prompt session ticket nil)))

(defun omacs-session--ticket-command (ticket)
  (if (omacs-ticket-replace ticket) "abort_and_prompt" "prompt"))

(defun omacs-session--ticket-params (ticket)
  (append (list :message (omacs-ticket-text ticket))
          (unless (omacs-ticket-replace ticket)
            (list :streamingBehavior (omacs-ticket-behavior ticket)))
          (when (omacs-ticket-images ticket) (list :images (omacs-ticket-images ticket)))))

(cl-defun omacs-session--send-ticket (session ticket)
  (when-let* ((validate (omacs-ticket-before-send ticket)))
    (setf (omacs-ticket-before-send ticket) nil)
    (unless (omacs-call-handler 'prompt-validation validate)
      (omacs-session--set-ticket session ticket 'aborted)
      (cl-return-from omacs-session--send-ticket)))
  (let ((first (zerop (omacs-session-turn session)))
        (registered nil))
    (condition-case err
        (omacs-rpc-request
         (omacs-session-rpc session) (omacs-session--ticket-command ticket)
         (omacs-session--ticket-params ticket)
         :then (lambda (data _) (omacs-session--prompt-ack session ticket data first))
         :else (lambda (message response)
                 (when response (omacs-session--prompt-failed session ticket message)))
         :before-send (lambda (id)
                        (setq registered t)
                        (setf (omacs-ticket-id ticket) id
                              (omacs-ticket-queued-before ticket)
                              (+ (cl-count (omacs-ticket-text ticket)
                                           (omacs-session-queue-steering session) :test #'equal
                                           :start (min (or (omacs-session-queue-live-steered session) 0)
                                                       (length (omacs-session-queue-steering session))))
                                 (cl-count (omacs-ticket-text ticket)
                                           (omacs-session-queue-follow-up session) :test #'equal)))
                        (puthash id ticket (omacs-session-tickets session))
                        (when (omacs-session--transition-prompt-p ticket)
                          (cl-incf (omacs-session-transitions session)))
                        (omacs-session--set-ticket session ticket 'sent)))
      (error
       (cond
        (registered (omacs-session--prompt-failed session ticket (error-message-string err)))
        (t (omacs-session--set-ticket session ticket 'failed (error-message-string err))))
       (signal (car err) (cdr err))))))

(cl-defun omacs-session-prompt (session text &key (behavior "steer") images replace before-send)
  "Send TEXT and optional IMAGES to SESSION and return its prompt ticket.
BEHAVIOR is \"steer\" or \"followUp\".  If REPLACE is non-nil, interrupt the
current run and start a new turn instead of using BEHAVIOR.
Hold input during startup or resync.  If supplied, call the zero-argument
BEFORE-SEND predicate just before sending; a false result aborts the ticket."
  (omacs-session--check-input-live session)
  (unless (or replace (member behavior '("steer" "followUp")))
    (signal 'omacs-error '("Invalid prompt streaming behavior")))
  (let ((ticket (make-omacs-ticket :text text :images images :behavior behavior
                                  :replace replace :before-send before-send)))
    (if (omacs-session--hold-input-p session)
        (progn
          ;; Reject oversized input before the composer clears its draft.
          ;; Sending checks again against the negotiated limit and final id.
          (omacs-rpc-check-command-size (omacs-session-rpc session)
                                        (omacs-session--ticket-command ticket)
                                        (omacs-session--ticket-params ticket))
          (omacs-session--enqueue-input session ticket)
          (omacs-session--set-ticket session ticket 'held))
      (omacs-session--send-ticket session ticket))
    ticket))

(defun omacs-session-defer (session function &optional on-abort)
  "Call FUNCTION without arguments when SESSION can take input.
Run it immediately and return its result if there is no earlier held
input and no startup, transition or resync blocks it.  Otherwise queue
it with the prompt tickets and return nil.  If dropped before it can run,
call the optional ON-ABORT without arguments instead."
  (omacs-session--check-input-live session)
  (if (omacs-session--hold-input-p session)
      (progn
        (omacs-session--enqueue-input session (cons function on-abort))
        nil)
    (funcall function)))

(defun omacs-session-withdraw-held-prompt (session ticket)
  "Withdraw only TICKET from SESSION's held input, without reordering it.
Notify its abort and return non-nil if it was still held."
  (when (and (eq (omacs-ticket-state ticket) 'held)
             (memq ticket (omacs-session-held session)))
    (setf (omacs-session-held session) (delq ticket (omacs-session-held session))
          (omacs-session-held-tail session) (last (omacs-session-held session))
          (omacs-ticket-before-send ticket) nil)
    (omacs-session--set-ticket session ticket 'aborted)
    t))

(defun omacs-session--abort-held-input (session held)
  ;; Composer restores older draft fragments in front of newer ones.
  (dolist (entry (nreverse held))
    (if (omacs-ticket-p entry)
        (progn
          (setf (omacs-ticket-before-send entry) nil)
          (omacs-session--set-ticket session entry 'aborted))
      (omacs-call-handler 'deferred-input-abort (cdr entry)))))

(defun omacs-session-cancel-startup-prompts (session)
  "Abort held input for SESSION during startup, without stopping its process.
Return non-nil if any prompts or deferred actions were canceled."
  (unless (omacs-session-startup-ready session)
    (when-let* ((held (omacs-session-held session)))
      (setf (omacs-session-held session) nil
            (omacs-session-held-tail session) nil)
      (omacs-session--abort-held-input session held)
      t)))

(defun omacs-session--release-input (session)
  (while (and (omacs-session-held session) (omacs-session-live-p session)
              (not (omacs-session-stopping session)) (not (omacs-session--input-blocked-p session)))
    (let* ((entry (pop (omacs-session-held session)))
           (ticket (omacs-ticket-p entry)))
      (unless (omacs-session-held session)
        (setf (omacs-session-held-tail session) nil))
      (condition-case err
          (if ticket (omacs-session--send-ticket session entry) (funcall (car entry)))
        ((error quit)
         (omacs-session--notice session 'error (error-message-string err)
                                (if ticket "prompt" "deferred input"))))))
  (omacs-session--arm-idle session))

(defun omacs-session--prompt-result (session frame)
  (when-let* ((ticket (gethash (gethash "id" frame) (omacs-session-tickets session)))
              ((eq (omacs-ticket-state ticket) 'admitted)))
    (let* ((status (gethash "status" frame))
           (error (gethash "error" frame))
           (state (cond ((equal status "error") 'errored)
                        ((equal status "aborted") 'aborted)
                        ((not (gethash "agentInvoked" frame t)) 'local)
                        ((equal status "completed") 'completed))))
      (when state
        (omacs-session--set-ticket session ticket state error)
        (when (eq state 'errored)
          (omacs-session--notice session 'error (omacs-get error "message") "prompt_result"))
        (if (eq state 'local)
            (omacs-session--finish-local-prompt session ticket)
          (omacs-session--release-transition-prompt session ticket nil))))))

(defun omacs-session--late-response (session frame)
  (let* ((id (gethash "id" frame))
         (ticket (gethash id (omacs-session-tickets session))))
    (omacs-log "Unmatched or additional RPC response (%s)" (or (gethash "command" frame) "unknown"))
    (when (and ticket (eq (omacs-ticket-state ticket) 'admitted)
               (not (gethash "success" frame)))
      (let ((error (gethash "error" frame)))
        (omacs-session--set-ticket session ticket 'errored error)
        (omacs-session--notice session 'error error "prompt")
        (omacs-session--release-transition-prompt session ticket nil)))))

;; Finished messages and tool calls

(defun omacs-session--reset-history (session)
  (setf (omacs-session-turn session) 0
        (omacs-session-messages session) nil
        (omacs-session-messages-tail session) nil
        (omacs-session-message-starts session) (make-hash-table :test #'equal)
        (omacs-session-stream-tools session) (make-hash-table :test #'equal)
        (omacs-session-tools session) (make-hash-table :test #'equal)
        (omacs-session-tool-order session) nil
        (omacs-session-tool-tail session) nil)
  (omacs-session-put session :subagent-messages (make-hash-table :test #'equal)))

(defun omacs-session--tool-key (id agent)
  (if agent (cons agent id) id))

(defun omacs-session-tool-call (session id &optional agent)
  "Return SESSION's tool call with ID, or nil.
Pass AGENT for a child-specific lookup.  With no AGENT, prefer the main call,
falling back to the first child call with that ID."
  (or (gethash (omacs-session--tool-key id agent) (omacs-session-tools session))
      (and (not agent)
           (cl-find id (omacs-session-tool-order session)
                    :key #'omacs-tool-call-id :test #'equal))))

(defun omacs-session-tool-calls (session)
  "Return SESSION's tool calls in creation order; do not mutate the list."
  (omacs-session-tool-order session))

(defun omacs-session--ensure-tool (session id name agent &optional message-id)
  (let* ((key (omacs-session--tool-key id agent))
         (call (gethash key (omacs-session-tools session))))
    (unless call
      (setq call (make-omacs-tool-call :id id :agent agent :status 'streaming
                                      :turn (omacs-session-turn session)))
      (puthash key call (omacs-session-tools session))
      (let ((node (list call)))
        (if-let* ((tail (omacs-session-tool-tail session)))
            (setcdr tail node)
          (setf (omacs-session-tool-order session) node))
        (setf (omacs-session-tool-tail session) node)))
    (when name (setf (omacs-tool-call-name call) name))
    (when message-id (setf (omacs-tool-call-message-id call) message-id))
    call))

(defun omacs-session--tool-active-p (call)
  (memq (omacs-tool-call-status call) '(streaming running)))

(defun omacs-session--block-tool (session block agent message-id final index)
  (when-let* (((equal (omacs-get block "type") "toolCall"))
              (id (gethash "id" block)))
    (let ((call (omacs-session--ensure-tool session id (gethash "name" block) agent message-id)))
      (when (natnump index)
        (setf (omacs-tool-call-plist call)
              (plist-put (omacs-tool-call-plist call) :content-index index)))
      (when final
        (setf (omacs-tool-call-args call) (gethash "arguments" block)
              (omacs-tool-call-intent call)
              (or (omacs-tool-call-intent call) (omacs-get block "arguments" "intent"))))
      call)))

(defun omacs-session--forget-attempt (session message-id agent)
  "Forget the tool calls of MESSAGE-ID whose arguments were still streaming.
AGENT is the sub-agent that owns the message, or nil.  omp sends a
second `start' when a provider replays a message from its first block.
A call that the first attempt left unfinished never runs and gets no
result.  Observers see it end with status `unknown' before it leaves
the registry, so they give up what they hold for it."
  (let ((streams (omacs-session-stream-tools session))
        abandoned)
    (maphash (lambda (key call)
               (when (and (equal (car key) agent) (equal (cadr key) message-id))
                 (push (cons key call) abandoned)))
             streams)
    (pcase-dolist (`(,key . ,call) abandoned)
      (remhash key streams)
      (setf (omacs-tool-call-status call) 'unknown
            (omacs-tool-call-ended call) (float-time))
      (omacs-session-notify session 'tool-call call)
      (remhash (omacs-session--tool-key (omacs-tool-call-id call) agent)
               (omacs-session-tools session))
      (setf (omacs-session-tool-order session)
            (delq call (omacs-session-tool-order session))))
    (when abandoned
      (setf (omacs-session-tool-tail session)
            (last (omacs-session-tool-order session))))))

(defun omacs-session--tool-delta (session frame agent)
  (let* ((event (gethash "assistantMessageEvent" frame))
         (type (omacs-get event "type"))
         (message-id (gethash "messageId" frame))
         (index (omacs-get event "contentIndex")))
    (when (equal type "start")
      (omacs-session--forget-attempt session message-id agent))
    (when (member type '("toolcall_start" "toolcall_delta" "toolcall_end"))
      (let* ((key (list agent message-id index))
             (table (omacs-session-stream-tools session))
             (end (equal type "toolcall_end"))
             (block (or (omacs-get event "toolCall") (omacs-get event "block")
                        (omacs-get event "partial" "content" index)
                        (omacs-get frame "message" "content" index)))
             (call (or (omacs-session--block-tool session block agent message-id end index)
                       (gethash key table))))
        (when call
          (if end
              (remhash key table)
            (puthash key call table)
            (when-let* ((delta (omacs-get event "delta"))
                        ((omacs-session--tool-active-p call)))
              (push delta (omacs-tool-call-args-parts call))))
          (omacs-session-notify session 'tool-call call))))))

(defun omacs-session-tool-outcome (call result is-error)
  "Classify the terminal RESULT of CALL, with error flag IS-ERROR.
Return one of `ok', `error', `denied' or `aborted'."
  (let ((status (or (omacs-get result "details" "status") (omacs-get result "status")))
        (code (omacs-get result "details" "code"))
        (text (and is-error (omacs-get result "content" 0 "text"))))
    (cond
     ;; omp 19.1 does not tag all approval refusals and cancellations.
     ((or (equal status "denied") (equal code "approval_denied")
          (omacs-get result "details" "denied")
          (equal text (format "Tool call denied by user: %s" (omacs-tool-call-name call)))) 'denied)
     ((or (equal status "aborted") (equal code "aborted")
          (omacs-get result "details" "aborted") (omacs-get result "details" "cancelled")
          (member text '("Command aborted" "Operation aborted"))) 'aborted)
     (is-error 'error)
     (t 'ok))))

(defun omacs-session--apply-tool-result (session call result is-error &optional historic)
  (setf (omacs-tool-call-result call) result
        (omacs-tool-call-is-error call) is-error
        (omacs-tool-call-ended call) (or (omacs-tool-call-ended call)
                                         (unless historic (float-time)))
        (omacs-tool-call-status call) (omacs-session-tool-outcome call result is-error))
  (when (and (not historic) (not is-error) (not (omacs-tool-call-agent call))
             (equal (omacs-tool-call-name call) "todo"))
    (when-let* ((details (omacs-get result "details"))
                ((hash-table-p details))
                (phases (gethash "phases" details 'missing))
                ((not (eq phases 'missing))))
      (omacs-session--set-todos session phases))))

(defun omacs-session--preview-current-p (call update)
  (let ((generation (omacs-get (omacs-tool-call-preview call) "generation")))
    (or (not (numberp generation))
        (let ((next (omacs-get update "generation")))
          (and (numberp next) (>= next generation))))))

(defun omacs-session--tool-execution (session type frame &optional agent)
  (when-let* ((id (gethash "toolCallId" frame)))
    (let* ((call (omacs-session--ensure-tool session id (gethash "toolName" frame) agent))
           (preview-event (equal type "tool_stream_update"))
           (preview (and preview-event (gethash "update" frame))))
      (when (and (omacs-session--tool-active-p call)
                 (or (not preview-event) (omacs-session--preview-current-p call preview)))
        (when-let* ((args (gethash "args" frame)))
          (setf (omacs-tool-call-args call) args))
        (pcase type
          ("tool_execution_start"
           (setf (omacs-tool-call-status call) 'running
                 (omacs-tool-call-started call) (float-time)
                 (omacs-tool-call-intent call)
                 (or (gethash "intent" frame)
                     (omacs-get frame "args" "intent")
                     (omacs-tool-call-intent call))))
          ("tool_execution_update"
           (setf (omacs-tool-call-partial call) (gethash "partialResult" frame)))
          ("tool_stream_update"
           (setf (omacs-tool-call-preview call) preview))
          ("tool_execution_end"
           (omacs-session--apply-tool-result session call (gethash "result" frame)
                                             (gethash "isError" frame))))
        (omacs-session-notify session 'tool-call call)))))

(defun omacs-session--message-tools (session message id agent historic)
  (pcase (omacs-get message "role")
    ("assistant"
     (let ((index 0))
       (seq-doseq (block (omacs-get message "content"))
         (when-let* ((call (omacs-session--block-tool session block agent id t index)))
           (omacs-session-notify session 'tool-call call))
         (cl-incf index))))
    ("toolResult"
     (when-let* ((tool-id (gethash "toolCallId" message)))
       (let ((call (omacs-session--ensure-tool session tool-id (gethash "toolName" message) agent)))
         (when (or historic (omacs-session--tool-active-p call))
           (let ((result (make-hash-table :test #'equal)))
             (puthash "content" (gethash "content" message) result)
             (puthash "details" (gethash "details" message) result)
             (omacs-session--apply-tool-result session call result (gethash "isError" message) historic)
             (omacs-session-notify session 'tool-call call))))))))

(defun omacs-session--message-key (id agent)
  (if agent (cons agent id) id))

(defun omacs-session--message-start (session frame agent)
  (when-let* ((id (gethash "messageId" frame))
              ((equal (omacs-get frame "message" "role") "user")))
    (let ((key (omacs-session--message-key id agent))
          (starts (omacs-session-message-starts session)))
      (unless (gethash key starts)
        (puthash key (if agent (omacs-session-turn session) (cl-incf (omacs-session-turn session)))
                 starts)))))

(defun omacs-session--finish-message (session data id agent &optional historic)
  (when-let* ((role (omacs-get data "role")))
    (let* ((key (omacs-session--message-key id agent))
           (starts (omacs-session-message-starts session))
           (turn (or (and id (gethash key starts))
                     (and (not agent) (equal role "user") (cl-incf (omacs-session-turn session)))
                     (omacs-session-turn session)))
           (message (make-omacs-message :id id :role role :turn turn :data data)))
      (when id (remhash key starts))
      (if agent
          (let* ((table (omacs-session-get session :subagent-messages))
                 (messages (gethash agent table)))
            (puthash agent (nconc messages (list message)) table))
        (let ((node (list message)))
          (if-let* ((tail (omacs-session-messages-tail session)))
              (setcdr tail node)
            (setf (omacs-session-messages session) node))
          (setf (omacs-session-messages-tail session) node)))
      (omacs-session--message-tools session data id agent historic)
      (unless agent (omacs-session-notify session 'message message))
      message)))

;; History reconciliation

(defun omacs-session--replay-frames (session frames &optional overlap)
  (dolist (frame frames)
    (omacs-call-handler (gethash "type" frame) #'omacs-session--handle-frame
                        session frame overlap)))

(defun omacs-session--sync-request (session command params then &optional else)
  (let ((sync (omacs-session-sync session)))
    (omacs-rpc-request
     (omacs-session-rpc session) command params
     ;; Every startup page is part of startup, not just the first batch.
     :startup (omacs-session--sync-attach sync)
     :then (lambda (data _)
             (when (eq sync (omacs-session-sync session))
               (condition-case nil
                   (funcall then data)
                 ((error quit)
                  (when (eq sync (omacs-session-sync session))
                    (omacs-session--sync-failed session command "Invalid response"))))))
     :else (lambda (message response)
             (when (and response (eq sync (omacs-session-sync session)))
               (if else
                   (funcall else message response)
                 (omacs-session--sync-failed session command message)))))))

(defun omacs-session--sync-failed (session command message)
  ;; Retain the view and keep receiving live events, but do not send held
  ;; input into a conversation we may no longer identify reliably.
  (let ((sync (omacs-session-sync session)))
    (setf (omacs-session-out-of-sync session) t)
    (when sync
      (omacs-session--replay-frames session (nreverse (omacs-session--sync-frames sync))))
    (setf (omacs-session-sync session) nil)
    (omacs-session-notify session 'resync 'failed)
    (omacs-session--notice session 'error
                           (format "Cannot resynchronize (%s): %s; press g to retry"
                                   command message) 'resync)))

(defun omacs-session-resync (session &optional reason)
  "Resynchronize SESSION's identity, history, and auxiliary state.
Use REASON to identify the initiating command or action in debug logs."
  (unless (and (omacs-session-live-p session) (not (omacs-session-stopping session)))
    (signal 'omacs-error '("Cannot resynchronize a stopped session")))
  (let* ((previous (omacs-session-sync session))
         (transition (or (member reason omacs-session--transition-commands)
                         (memq reason '(local-command local-delete)))))
    (when (or (not previous) transition)
      (unless (or (omacs-session-startup-ready session) (omacs-session-out-of-sync session))
        (signal 'omacs-error '("Cannot resynchronize before startup completes")))
      (omacs-log-debug "Resynchronizing %s (%s)" (omacs-session-label session) reason)
      (when previous
        ;; The transition response is the boundary: old frames belong to the
        ;; old view.  Neither they nor its settlement can follow the new state.
        (omacs-session--replay-frames session (nreverse (omacs-session--sync-frames previous))))
      (when (member reason '("new_session" "switch_session" "fork" "branch" local-delete))
        (omacs-session--conversation-changed session reason))
      (setf (omacs-session-sync session)
            (omacs-session--make-sync
             :attach (not (omacs-session-startup-ready session))
             :transition (or transition (omacs-session-out-of-sync session)))
            (omacs-session-resync-on-settle session) nil)
      (omacs-session--arm-idle session)
      (omacs-session--sync-request
       session "get_state" nil
       (lambda (data)
         (let ((same (equal (omacs-session-id session) (omacs-get data "sessionId"))))
           (unless same
             (setf (omacs-session--sync-transition (omacs-session-sync session)) t))
           (omacs-session--apply-state session data
                                       (or (not same) (not (omacs-session-startup-ready session))
                                           (not (eq (omacs-session-activity session) 'retrying)))
                                       t))
         (omacs-session--history-page session))))))

(defun omacs-session--sync-busy (session sync)
  (let ((before (omacs-session-activity session)))
    (omacs-session--replay-frames session (nreverse (omacs-session--sync-frames sync)))
    (setf (omacs-session-sync session) nil
          (omacs-session-resync-on-settle session) 'refresh)
    (if (or (omacs-session--sync-settled sync)
            (and (eq before 'compacting) (eq (omacs-session-activity session) 'idle)))
        (omacs-session-resync session 'settled)
      (omacs-session--release-input session))))

(defun omacs-session--history-page (session &optional cursor)
  (omacs-session--sync-request
   session "get_messages_page" (if cursor (list :limit 100 :cursor cursor) '(:limit 100))
   (lambda (data)
     (let ((next (omacs-get data "nextCursor"))
           (messages (omacs-get data "messages")))
       (unless (vectorp messages)
         (signal 'omacs-error '("Expected a history message array")))
       (push messages (omacs-session--sync-pages (omacs-session-sync session)))
       (cond
        ((not next) (omacs-session--sync-side-state session))
        ((equal next cursor)
         (omacs-session--sync-failed session "get_messages_page" "Cursor did not advance"))
        (t (omacs-session--history-page session next)))))
   (lambda (message response)
     (let ((sync (omacs-session-sync session)))
       (pcase (gethash "code" response)
         ("stale_cursor"
          (setf (omacs-session--sync-pages sync) nil)
          (omacs-session--history-page session))
         ("session_busy"
          (setf (omacs-session--sync-pages sync) nil)
          (cond
           ((omacs-session--sync-settled sync)
            (setf (omacs-session--sync-settled sync) nil)
            (omacs-session--history-page session))
           ((omacs-session--sync-attach sync)
            (setf (omacs-session--sync-fallback sync) 'snapshot)
            (omacs-session--sync-request
             session "get_messages" nil
             (lambda (data)
               (let ((messages (omacs-get data "messages")))
                 (unless (vectorp messages)
                   (signal 'omacs-error '("Expected a history message array")))
                 (push messages (omacs-session--sync-pages sync)))
               (omacs-session--sync-side-state session))))
           ((omacs-session--sync-transition sync)
            (setf (omacs-session--sync-fallback sync) 'waiting))
           (t (omacs-session--sync-busy session sync))))
         (_ (omacs-session--sync-failed session "get_messages_page" message)))))))

(defun omacs-session--sync-side-state (session)
  (omacs-session--sync-request
   session "get_btw_history" nil
   (lambda (data) (omacs-session-put session :btw-history (omacs-get data "records")))
   (lambda (message _)
     (omacs-session-put session :btw-history nil)
     (omacs-session--notice session 'warning message "get_btw_history")))
  (omacs-session--sync-request
   session "get_subagents" nil
   (lambda (data)
     (omacs-session-put session :subagents (omacs-get data "subagents"))
     (omacs-session--finish-sync session))
   (lambda (message _)
     (omacs-session-put session :subagents nil)
     (omacs-session--notice session 'warning message "get_subagents")
     (omacs-session--finish-sync session))))

(defun omacs-session--history-key (message)
  (when-let* ((timestamp (omacs-get message "timestamp")))
    (list timestamp (omacs-get message "role") (omacs-get message "toolCallId"))))

(defun omacs-session--history-ends (frames)
  (let ((ends (make-hash-table :test #'equal)))
    (dolist (frame frames)
      (when-let* (((equal (gethash "type" frame) "message_end"))
                  (id (gethash "messageId" frame))
                  (key (omacs-session--history-key (gethash "message" frame))))
        (push (cons id (gethash "message" frame)) (gethash key ends))))
    ends))

(defun omacs-session--finish-history-message (session message ends overlap)
  (let* ((key (omacs-session--history-key message))
         (candidates (and key (gethash key ends)))
         (end (cl-find message candidates :key #'cdr :test #'omacs-session-json-equal-p))
         (id (car end)))
    (when id
      (puthash key (delq end candidates) ends)
      (puthash id t overlap))
    (omacs-session--finish-message session message id nil t)))

(defun omacs-session--finish-sync (session)
  (let* ((sync (omacs-session-sync session))
         (frames (nreverse (omacs-session--sync-frames sync)))
         (ends (omacs-session--history-ends frames))
         (overlap (make-hash-table :test #'equal)))
    (omacs-session-notify session 'resync 'start)
    (omacs-session--reset-history session)
    (dolist (page (nreverse (omacs-session--sync-pages sync)))
      (seq-doseq (message page)
        (omacs-call-handler 'history-message #'omacs-session--finish-history-message
                            session message ends overlap)))
    (omacs-session-notify session 'resync 'history)
    (omacs-session--replay-frames session frames overlap)
    (when (eq (omacs-session-activity session) 'idle)
      (dolist (call (omacs-session-tool-calls session))
        (when (omacs-session--tool-active-p call)
          (setf (omacs-tool-call-status call) 'unknown)
          (omacs-session-notify session 'tool-call call))))
    (setf (omacs-session-sync session) nil
          (omacs-session-out-of-sync session) nil
          (omacs-session-resync-on-settle session)
          (and (eq (omacs-session--sync-fallback sync) 'snapshot) 'attach))
    (omacs-session-notify session 'resync 'end)
    (omacs-session--startup-complete session)
    (when (and (omacs-session-live-p session) (not (omacs-session-stopping session)))
      (if (and (omacs-session-resync-on-settle session) (eq (omacs-session-activity session) 'idle))
          (omacs-session-resync session 'settled)
        (omacs-session--refresh-stats session)))))

;; Wire dispatch

(defconst omacs-session--other-frames
  '("turn_start" "turn_end" "command_output" "subagent_lifecycle" "subagent_progress"
    "btw_delta" "btw_record" "host_tool_call" "host_tool_cancel"
    "host_uri_request" "host_uri_cancel"
    "advisor_cost_changed" "advisor_yielded" "cache_warming_start" "cache_warming_end"
    "live_phase" "live_levels" "live_transcript" "live_end"
    "dictation_state" "dictation_transcript" "dictation_end"))

(defun omacs-session--interactive-request-p (frame)
  (member (gethash "method" frame) '("select" "confirm" "input" "editor" "form" "ask")))

(defun omacs-session--receive (session frame)
  (let ((sync (omacs-session-sync session))
        (type (gethash "type" frame)))
    ;; Requests/cancellations may unblock omp.  Ticket outcomes and the
    ;; recoverable queue also belong to the connection, not the history.
    ;; Identity changes must reach the grant table before another host read.
    (if (and sync
             (not (or (member type '("extension_ui_request" "response" "prompt_result"
                                      "queue_update" "host_tool_call" "host_tool_cancel"
                                      "host_uri_request" "host_uri_cancel" "session_info_update"))
                      (and (equal type "notice")
                           (equal (gethash "source" frame) "session-persistence")))))
        (progn
          (push frame (omacs-session--sync-frames sync))
          (pcase type
            ("agent_start" (setf (omacs-session--sync-settled sync) nil))
            ("session_settled"
             (setf (omacs-session--sync-settled sync) t)
             (when (eq (omacs-session--sync-fallback sync) 'waiting)
               (setf (omacs-session--sync-fallback sync) nil)
               (omacs-session--history-page session)))))
      (omacs-session--handle-frame session frame))))

(defun omacs-session--conversation-frame (session type frame &optional agent overlap)
  (pcase type
    ((or "message_start" "message_update" "message_end")
     (let ((id (gethash "messageId" frame)))
       (unless (and overlap id (gethash id overlap))
         (pcase type
           ("message_start" (omacs-session--message-start session frame agent))
           ("message_update" (omacs-session--tool-delta session frame agent))
           ("message_end"
            (omacs-session--finish-message session (gethash "message" frame) id agent))))))
    ((or "tool_execution_start" "tool_execution_update" "tool_execution_end" "tool_stream_update")
     (omacs-session--tool-execution session type frame agent))
    (_ nil)))

(defun omacs-session--subagent-frame (session frame)
  (when-let* ((payload (gethash "payload" frame))
              (id (omacs-get payload "id"))
              (event (omacs-get payload "event"))
              (type (omacs-get event "type")))
    (omacs-session--conversation-frame session type event id)
    (dolist (entry (gethash type omacs-session--subagent-handlers))
      (omacs-call-handler type (cdr entry) session id event))))

(defun omacs-session--settled (session frame)
  (setf (omacs-session-retry-backoff-p session) nil)
  (when (memq (omacs-session-activity session) '(working waiting retrying compacting))
    (omacs-session--change-activity session 'idle))
  (omacs-session--stop-if-settled session)
  (omacs-session--maybe-notify-user session 'session-settled frame)
  (omacs-session--resync-if-settled session))

(defun omacs-session--resync-if-settled (session)
  (when (and (omacs-session-resync-on-settle session)
             (not (omacs-session-sync session)) (not (omacs-session-stopping session)))
    (omacs-session-resync session 'settled)))

(defun omacs-session--agent-end (session frame)
  (when (and (eq (omacs-session-activity session) 'working)
             (gethash "awaitingAsyncWork" frame))
    (omacs-session--change-activity session 'waiting))
  (when (and (not (omacs-session--prompt-active-p session)) (gethash "isTerminal" frame t))
    (when-let* ((messages (gethash "messages" frame))
                ((> (length messages) 0))
                (last-message (elt messages (1- (length messages))))
                ((equal (omacs-get last-message "stopReason") "error")))
      (omacs-session--notice session 'error (omacs-get last-message "errorMessage") "agent_end")))
  (unless (omacs-session-stopping session)
    (omacs-session--refresh-stats session)
    (omacs-session--refresh-state session)))

(defun omacs-session--compact-start (session type)
  (let ((previous (omacs-session-activity session)))
    (when (or (eq previous 'working)
              (and (eq previous 'idle) (equal type "manual_compaction_start")))
      (setf (omacs-session-compaction-from session) previous)
      (omacs-session--change-activity session 'compacting)))
  (omacs-session--notice session 'info "Compacting conversation" type))

(defun omacs-session--compact-end (session type frame)
  (when (eq (omacs-session-activity session) 'compacting)
    ;; Only a manual compaction started while idle can settle without a
    ;; session_settled frame.  Auto-compaction is part of the agent run.
    (omacs-session--change-activity
     session (if (and (equal type "manual_compaction_end")
                      (not (eq (omacs-session-compaction-from session) 'working)))
                 'idle 'working)))
  (setf (omacs-session-compaction-from session) nil)
  (let ((error (gethash "errorMessage" frame)))
    (omacs-session--notice session (if error 'warning 'info)
                           (or error (if (gethash "aborted" frame)
                                         "Compaction aborted" "Compaction finished"))
                           type))
  (when (eq (omacs-session-activity session) 'idle)
    (omacs-session--resync-if-settled session))
  (omacs-session--stop-if-settled session))

(defun omacs-session--persistence-target (session message)
  ;; The RPC notice carries only text; match the current file and exact
  ;; sibling, rather than allowing the next unrelated identity change.
  (when-let* ((from (omacs-session-file session))
              ((and (stringp from) (stringp message))))
    (let* ((case-fold-search nil)
           (from (regexp-quote from))
           (match
            (cond
             ((string-match
               (concat "\\`Session " from
                       " is open for writing in another omp process, so this session now saves to "
                       "\\(.+\\) instead of mixing its entries into that file\\.\\'") message)
              (match-string 1 message))
             ((string-match
               (concat "\\`Session " from
                       " changed on disk and no longer reads as this session; it is left untouched and"
                       " this session now saves to \\(.+\\)\\.\\'") message)
              (match-string 1 message))
             ((string-match
               (concat "\\`Another program kept writing to session " from
                       "; it is left to that writer and this session now saves to \\(.+\\)\\.\\'") message)
              (match-string 1 message)))))
      (when (and (omacs-local-file-name-p match)
                 (equal (file-name-directory match)
                        (file-name-directory (omacs-session-file session))))
        match))))

(defun omacs-session--handle-notice (session frame)
  (let* ((source (gethash "source" frame))
         (level (pcase (gethash "level" frame)
                  ("error" 'error)
                  ("warning" 'warning)
                  (_ 'info))))
    (let ((message (gethash "message" frame)))
      (when (and (equal source "session-persistence") (not (omacs-session-stopping session)))
        (when-let* ((target (omacs-session--persistence-target session message)))
          (setf (omacs-session-persistence-file session) target))
        (omacs-session--refresh-state session))
      (omacs-session--notice session level message source))))

(defun omacs-session--ttsr-notice (session frame)
  (let (names)
    (seq-doseq (rule (gethash "rules" frame))
      (when-let* ((name (omacs-get rule "name")) ((stringp name)))
        (push name names)))
    (omacs-session--notice
     session 'info
     (if names (concat "Rules injected: " (string-join (nreverse names) ", "))
       "Rules injected by TTSR")
     "ttsr_triggered")))

(defun omacs-session--apply-frame (session type frame overlap)
  (pcase type
    ("ready" (omacs-session--ready session frame))
    ("response" (omacs-session--late-response session frame))
    ("prompt_result" (omacs-session--prompt-result session frame))
    ("agent_start"
     (setf (omacs-session-retry-backoff-p session) nil)
     (when (memq (omacs-session-activity session) '(idle waiting))
       (omacs-session--change-activity session 'working)))
    ("agent_end" (omacs-session--agent-end session frame))
    ("session_settled" (omacs-session--settled session frame))
    ("auto_retry_start"
     (setf (omacs-session-retry-backoff-p session) t)
     (when (eq (omacs-session-activity session) 'working)
       (omacs-session--change-activity session 'retrying))
     (omacs-session--notice
      session 'warning (format "Retry %s/%s: %s" (gethash "attempt" frame)
                               (gethash "maxAttempts" frame) (gethash "errorMessage" frame))
      type))
    ("auto_retry_end"
     (setf (omacs-session-retry-backoff-p session) nil)
     (when (eq (omacs-session-activity session) 'retrying)
       (omacs-session--change-activity session 'working))
     (omacs-session--notice session 'warning (gethash "finalError" frame) type))
    ("retry_fallback_applied"
     (omacs-session--notice session 'info (format "Retrying with %s" (gethash "to" frame)) type))
    ("retry_fallback_succeeded"
     (omacs-session--notice session 'info (format "Retry succeeded with %s" (gethash "model" frame)) type))
    ((or "auto_compaction_start" "manual_compaction_start")
     (omacs-session--compact-start session type))
    ((or "auto_compaction_end" "manual_compaction_end")
     (omacs-session--compact-end session type frame))
    ((or "message_start" "message_update" "message_end"
         "tool_execution_start" "tool_execution_update" "tool_execution_end" "tool_stream_update")
     (when (and (equal type "message_start")
                (equal (omacs-get frame "message" "role") "assistant"))
       (setf (omacs-session-retry-backoff-p session) nil))
     (omacs-session--conversation-frame session type frame nil overlap))
    ("subagent_event" (omacs-session--subagent-frame session frame))
    ("queue_update" (omacs-session--set-queue session frame))
    ("available_commands_update" (omacs-session--set-commands session (gethash "commands" frame)))
    ("session_info_update"
     (omacs-session--set-identity session :id (gethash "sessionId" frame (omacs-session-id session))
                                 :name (gethash "title" frame)))
    ("config_update"
     (omacs-session--set-model session :model (gethash "model" frame (omacs-session-model session))
                               :thinking (gethash "thinkingLevel" frame (omacs-session-thinking session)))
     (unless (omacs-session-stopping session) (omacs-session--refresh-state session)))
    ("thinking_level_changed" (omacs-session--set-model session :thinking (gethash "thinkingLevel" frame)))
    ("model_changed" (unless (omacs-session-stopping session) (omacs-session--refresh-state session)))
    ("todo_auto_clear" (omacs-session--set-todos session []))
    ("goal_updated"
     (let ((state (gethash "state" frame 'missing)))
       (cond
        ((not (eq state 'missing)) (omacs-session--set-goal session state))
        ((not (gethash "goal" frame)) (omacs-session--set-goal session nil))
        ((not (omacs-session-stopping session)) (omacs-session--refresh-state session)))))
    ("ttsr_triggered" (omacs-session--ttsr-notice session frame))
    ("todo_reminder"
     (omacs-session--notice session 'info
                            (format "Todo reminder (%s/%s)"
                                    (gethash "attempt" frame) (gethash "maxAttempts" frame))
                            type))
    ("config_warnings_changed"
     (omacs-session--notice session 'warning "omp configuration warnings changed" type))
    ("notice" (omacs-session--handle-notice session frame))
    ((or "extension_error" "rpc_frame_error")
     (omacs-session--notice session 'error (gethash "error" frame) type))
    ("extension_ui_request"
     (when (omacs-session--interactive-request-p frame)
       (omacs-session--maybe-notify-user session 'request frame)))
    (_ :unknown)))

(defun omacs-session--handle-frame (session frame &optional overlap)
  (let* ((type (gethash "type" frame))
         (handlers (gethash type omacs-session--frame-handlers))
         (effect (omacs-session--apply-frame session type frame overlap)))
    (if (or (not (eq effect :unknown)) handlers (member type omacs-session--other-frames))
        (dolist (entry handlers)
          (omacs-call-handler type (cdr entry) session frame))
      (let* ((counts (omacs-session-unknown-frames session))
             (count (1+ (gethash type counts 0))))
        (puthash type count counts)
        (omacs-log "Unknown RPC frame %S (%d)" type count)))))

(add-hook 'window-state-change-functions #'omacs-session--visibility-changed)
(add-hook 'kill-emacs-query-functions #'omacs-session--confirm-emacs-exit)
(add-hook 'kill-emacs-hook #'omacs-session--stop-all)

(provide 'omacs-session)
;;; omacs-session.el ends here
