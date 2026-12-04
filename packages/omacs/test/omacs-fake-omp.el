;;; omacs-fake-omp.el --- Replay captured omp sessions  -*- lexical-binding: t; -*-
;; Copyright (C) 2026  Antoine Tremblay
;; SPDX-License-Identifier: GPL-3.0-or-later

;; This file is part of omacs.
;; omacs is free software: you can redistribute it and/or modify it under the
;; terms of the GNU General Public License as published by the Free Software
;; Foundation, either version 3 of the License, or (at your option) any later
;; version.  omacs is distributed WITHOUT ANY WARRANTY; without even the implied
;; warranty of MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;;; Commentary:

;; Entry point: `omacs-fake-omp-run', invoked by the fake-omp executable.
;; OMACS_FAKE_FIXTURE is a capture path (default: selftest-run.jsonl).
;; OMACS_FAKE_LOG appends {"argv":[...]} and each frame received on stdin.
;; OMACS_FAKE_FRAME_LIMIT overrides the 1 MiB output chunking threshold.
;; OMACS_FAKE_EXIT=TYPE:STATUS exits before writing a logical TYPE frame and
;; reports the simulated failure on stderr.  EOF instead exits normally.
;; OMACS_FAKE_DELAY_SCALE multiplies recorded inter-frame gaps (default 0).
;; There is no sleep for time the driver spent waiting before a recorded action.
;; OMACS_FAKE_EMACS optionally selects the Emacs executable for the launcher.
;; A capture may contain `effect' entries only with OMACS_FAKE_PROJECT_ROOT
;; set. Their frame describes a literal create, replace, or delete of a file
;; inside that directory; no command is run and the frame is not sent.
;;
;; User actions rendezvous with recorded `out' frames; the replay does not
;; inject a recorded response for an action the client has not taken.  Probe
;; setup and inspections are not rendezvous.  Their responses become templates
;; at their recorded position and are sent only on request, with defaults from
;; other captures before that point.  The fake tracks the state the client can
;; observe between actions: model and thinking, naming, activity, and history.
;; A rename that triggers a captured persistence notice is itself a rendezvous.
;; Legacy steer/follow_up probe gates also accept a prompt of the matching
;; behavior.  Probe-only commands that omacs does not send are skipped.
;; Responses, prompt results and any other top-level recorded command IDs are
;; rewritten; widget and tool IDs are preserved independently of RPC IDs.
;;
;; Stdio is UTF-8 and read one line at a time; no shell evaluates frame data.
;; Protocol v2 chunks use omp's physical payload size of 256 KiB, which is
;; independent of the test-only threshold for choosing the chunk path.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'json)
(require 'subr-x)

(defconst omacs-fake-omp--fixture-directory
  (expand-file-name "fixtures" (file-name-directory (or load-file-name buffer-file-name))))

(defconst omacs-fake-omp--setup-types
  '("negotiate_protocol" "set_event_filter" "set_subagent_subscription"
    "set_session_name" "set_ask_dialog" "set_host_tools" "set_host_uri_schemes"))

(defconst omacs-fake-omp--probe-types
  '("open_session" "handoff" "nonexistent_probe_command"))

(defconst omacs-fake-omp--id-frames
  '("response" "prompt_result"))

(cl-defstruct omacs-fake-omp--replay
  (version 1) (chunk 0) limit delay previous exit-type exit-status log
  (ids (make-hash-table :test #'equal))
  (requests (make-hash-table :test #'equal))
  (templates (make-hash-table :test #'equal))
  (defaults (make-hash-table :test #'equal))
  (names (make-hash-table :test #'equal))
  (histories (make-hash-table :test #'equal))
  (labels (make-hash-table :test #'equal))
  state persistence-name transition commands history history-generation streamed
  entries leaf)

(defun omacs-fake-omp--object (&rest pairs)
  (let ((object (make-hash-table :test #'equal)))
    (while pairs
      (puthash (pop pairs) (pop pairs) object))
    object))

(defun omacs-fake-omp--parse (text)
  (json-parse-string text :object-type 'hash-table :array-type 'array
                     :null-object :null :false-object :false))

(defun omacs-fake-omp--entries (path)
  (with-temp-buffer
    (let ((coding-system-for-read 'utf-8-unix))
      (insert-file-contents path))
    (let (entries)
      (while (not (eobp))
        (let ((end (line-end-position)))
          (unless (= (point) end)
            (push (omacs-fake-omp--parse (buffer-substring-no-properties (point) end)) entries)))
        (forward-line 1))
      (nreverse entries))))

(defun omacs-fake-omp--type (frame)
  (gethash "type" frame))

(defun omacs-fake-omp--json (frame)
  (json-serialize frame :null-object :null :false-object :false))

(defun omacs-fake-omp--write-line (bytes)
  ;; `json-serialize' returns UTF-8 bytes; `princ' expects Emacs characters.
  (princ (decode-coding-string bytes 'utf-8-unix))
  (princ "\n"))

(defun omacs-fake-omp--write (frame)
  (omacs-fake-omp--write-line (omacs-fake-omp--json frame)))

(defun omacs-fake-omp--chunks (replay bytes)
  (let* ((size (length bytes))
         (payload (* 256 1024))
         (count (/ (+ size payload -1) payload))
         (id (format "rpc-%d" (cl-incf (omacs-fake-omp--replay-chunk replay)))))
    (dotimes (index count)
      (omacs-fake-omp--write
       (omacs-fake-omp--object
        "type" "rpc_chunk" "chunkId" id "index" index "count" count "byteLength" size
        "data" (base64-encode-string
                 (substring bytes (* index payload) (min size (* (1+ index) payload))) t))))))

(defun omacs-fake-omp--compact-agent-end (replay frame)
  ;; omp compares the already emitted `message_end' prefix before dropping it.
  (let* ((messages (gethash "messages" frame))
         (streamed (reverse (omacs-fake-omp--replay-streamed replay)))
         (count (length messages))
         (index 0)
         (compacted (copy-hash-table frame)))
    (while (and streamed (< index count)
                (omacs-fake-omp--same-json-p (car streamed) (elt messages index)))
      (pop streamed)
      (cl-incf index))
    (puthash "messages" (substring messages index) compacted)
    (puthash "messageCount" count compacted)
    compacted))

(defun omacs-fake-omp--oversized (frame)
  (pcase (omacs-fake-omp--type frame)
    ("response"
     (omacs-fake-omp--failure frame "RPC response exceeded the transport limit"
                              (gethash "command" frame)))
    ("agent_end"
     (omacs-fake-omp--object "type" "agent_end" "messages" [] "messageCount"
                             (gethash "messageCount" frame 0)))
    (type
     (omacs-fake-omp--object "type" "rpc_frame_error" "originalType" type
                             "error" "RPC frame exceeded the transport limit"))))

(defun omacs-fake-omp--encode-frame (replay frame)
  (let* ((type (omacs-fake-omp--type frame))
         (json (omacs-fake-omp--json frame))
         (limit (omacs-fake-omp--replay-limit replay))
         (version (omacs-fake-omp--replay-version replay)))
    (when (and (= version 2) (> (1+ (length json)) limit) (equal type "agent_end")
               (vectorp (gethash "messages" frame)))
      (setq frame (omacs-fake-omp--compact-agent-end replay frame)
            json (omacs-fake-omp--json frame)))
    (cond
     ((or (/= version 2) (<= (1+ (length json)) limit))
      (omacs-fake-omp--write-line json))
     ((<= (length json) (* 64 1024 1024))
      (omacs-fake-omp--chunks replay json))
     (t (omacs-fake-omp--write (omacs-fake-omp--oversized frame))))))

(defun omacs-fake-omp--emit (replay frame)
  (let ((type (omacs-fake-omp--type frame)))
    (when (equal type (omacs-fake-omp--replay-exit-type replay))
      (let ((status (omacs-fake-omp--replay-exit-status replay)))
        (message "fake-omp: simulated process death at %s (exit %d)" type status)
        (kill-emacs status)))
    (when (equal type "agent_start")
      (setf (omacs-fake-omp--replay-streamed replay) nil))
    (omacs-fake-omp--encode-frame replay frame)
    (cond
     ((equal type "message_end")
      (push (gethash "message" frame) (omacs-fake-omp--replay-streamed replay)))
     ((and (equal type "agent_end") (not (eq t (gethash "willContinue" frame))))
      (setf (omacs-fake-omp--replay-streamed replay) nil)))))

(defun omacs-fake-omp--log (replay line)
  (when-let* ((path (omacs-fake-omp--replay-log replay)))
    (let ((coding-system-for-write 'utf-8-unix)
          (write-region-inhibit-fsync t))
      (write-region (concat line "\n") nil path t 'silent))))

(defun omacs-fake-omp--read-frame (replay)
  (let ((coding-system-for-read 'utf-8-unix)
        line)
    (catch 'frame
      (while (setq line (condition-case nil (read-string "") (end-of-file nil)))
        (let ((frame (condition-case nil (omacs-fake-omp--parse line) (json-error nil))))
          (when (hash-table-p frame)
            (omacs-fake-omp--log replay line)
            (throw 'frame frame)))))))

(defun omacs-fake-omp--success (request &optional data)
  (let ((frame (omacs-fake-omp--object)))
    (when-let* ((id (gethash "id" request))) (puthash "id" id frame))
    (puthash "type" "response" frame)
    (puthash "command" (omacs-fake-omp--type request) frame)
    (puthash "success" t frame)
    (when data (puthash "data" data frame))
    frame))

(defun omacs-fake-omp--failure (request message &optional command code)
  (let ((frame (omacs-fake-omp--success request)))
    (when command (puthash "command" command frame))
    (puthash "success" :false frame)
    (puthash "error" message frame)
    (when code (puthash "code" code frame))
    frame))

(defun omacs-fake-omp--gated-p (frame)
  (let ((type (omacs-fake-omp--type frame)))
    (not (or (member type omacs-fake-omp--setup-types)
             (member type omacs-fake-omp--probe-types)
             (string-prefix-p "get_" type)
             (and (equal type "goal") (equal (gethash "op" frame) "get"))))))

(defun omacs-fake-omp--gate-matches-p (recorded request)
  (let ((type (omacs-fake-omp--type recorded))
        (actual (omacs-fake-omp--type request)))
    (or (and (equal type actual)
             (or (not (equal type "goal"))
                 (equal (gethash "op" recorded) (gethash "op" request))))
        (and (equal actual "prompt")
             (or (and (equal type "steer") (equal (gethash "streamingBehavior" request) "steer"))
                 (and (equal type "follow_up") (equal (gethash "streamingBehavior" request) "followUp")))))))

(defun omacs-fake-omp--same-json-p (a b)
  (cond
   ((hash-table-p a)
    (and (hash-table-p b)
         (= (hash-table-count a) (hash-table-count b))
         (seq-every-p (lambda (key) (omacs-fake-omp--same-json-p (gethash key a) (gethash key b 'missing)))
                      (hash-table-keys a))))
   ((vectorp a)
    (and (vectorp b)
         (= (length a) (length b))
         (cl-loop for x across a for y across b always (omacs-fake-omp--same-json-p x y))))
   (t (equal a b))))

(defun omacs-fake-omp--recorded-reply (replay request)
  (let* ((type (omacs-fake-omp--type request))
         (entries (gethash type (omacs-fake-omp--replay-templates replay)))
         (requester (copy-hash-table request)))
    (remhash "id" requester)
    (or (cdr (cl-assoc requester entries :test #'omacs-fake-omp--same-json-p))
        (and (equal type "get_model_picker")
             (cdr (seq-find (lambda (pair)
                              (equal (gethash "query" requester "") (gethash "query" (car pair) "")))
                            entries)))
        (and (equal type "get_session_stats") (cdar entries))
        (gethash type (omacs-fake-omp--replay-defaults replay)))))

(defun omacs-fake-omp--readdress (frame request)
  (let ((reply (copy-hash-table frame)))
    (if-let* ((id (gethash "id" request)))
        (puthash "id" id reply)
      (remhash "id" reply))
    (when (equal (omacs-fake-omp--type reply) "response")
      (puthash "command" (omacs-fake-omp--type request) reply))
    reply))

(defun omacs-fake-omp--observe-state (replay state)
  (let* ((old-id (gethash "sessionId" (omacs-fake-omp--replay-state replay)))
         (new-id (gethash "sessionId" state))
         (histories (omacs-fake-omp--replay-histories replay))
         (old-history (omacs-fake-omp--replay-history replay))
         (count (gethash "messageCount" state))
         (transition (omacs-fake-omp--replay-transition replay)))
    (unless (equal old-id new-id)
      (puthash old-id old-history histories)
      (setf (omacs-fake-omp--replay-history replay)
            (cond
             ((or (omacs-fake-omp--replay-persistence-name replay)
                  (member transition '("branch" "fork")))
              (nthcdr (max 0 (- (length old-history) count)) old-history))
             (t (gethash new-id histories))))
      (cl-incf (omacs-fake-omp--replay-history-generation replay)))
    (when-let* ((name (omacs-fake-omp--replay-persistence-name replay)))
      (puthash new-id name (omacs-fake-omp--replay-names replay)))
    (setf (omacs-fake-omp--replay-persistence-name replay) nil
          (omacs-fake-omp--replay-transition replay) nil
          (omacs-fake-omp--replay-state replay) (copy-hash-table state))))

(defun omacs-fake-omp--entry-chain (replay)
  (let* ((entries (omacs-fake-omp--replay-entries replay))
         (by-id (make-hash-table :test #'equal))
         (leaf (omacs-fake-omp--replay-leaf replay))
         chain)
    (seq-doseq (entry entries)
      (puthash (gethash "id" entry) entry by-id))
    (while-let ((entry (gethash leaf by-id)))
      (push entry chain)
      (remhash leaf by-id)
      (setq leaf (gethash "parentId" entry)))
    chain))

(defun omacs-fake-omp--entry-message (entry)
  (pcase (gethash "type" entry)
    ("message" (gethash "message" entry))
    ("custom_message"
     (omacs-fake-omp--object "role" "custom" "customType" (gethash "customType" entry)
                             "content" (gethash "content" entry) "display" (gethash "display" entry)))
    ("branch_summary"
     (omacs-fake-omp--object "role" "branchSummary" "summary" (gethash "summary" entry)))
    ("compaction"
     (omacs-fake-omp--object "role" "compactionSummary" "summary" (gethash "summary" entry)))))

(defun omacs-fake-omp--entry-history (replay)
  (let (history)
    (dolist (entry (omacs-fake-omp--entry-chain replay))
      (when-let* ((message (omacs-fake-omp--entry-message entry)))
        (push message history)))
    (setf (omacs-fake-omp--replay-history replay) history)
    (cl-incf (omacs-fake-omp--replay-history-generation replay))
    (puthash "messageCount" (length history) (omacs-fake-omp--replay-state replay))))

(defun omacs-fake-omp--entry-reply (replay request)
  (let* ((entries (omacs-fake-omp--replay-entries replay))
         (leaf (or (omacs-fake-omp--replay-leaf replay) :null))
         (since (gethash "since" request))
         (index (and since (cl-position since entries :key (lambda (entry) (gethash "id" entry))
                                       :test #'equal))))
    (if (and since (not index))
        (omacs-fake-omp--failure request (format "Unknown entries cursor: %s" since))
      (omacs-fake-omp--success
       request (omacs-fake-omp--object "entries" (if index (seq-subseq entries (1+ index)) entries)
                                       "leafId" leaf)))))

(defun omacs-fake-omp--tree-reply (replay request)
  (let* ((nodes (make-hash-table :test #'equal))
         (entries (omacs-fake-omp--replay-entries replay))
         roots)
    (seq-doseq (entry entries)
      (let* ((id (gethash "id" entry))
             (parent (gethash (gethash "parentId" entry) nodes))
             (node (omacs-fake-omp--object "entry" entry "children" nil)))
        (puthash id node nodes)
        (if parent
            (push node (gethash "children" parent))
          (push node roots))
        (when (equal (gethash "type" entry) "label")
          (when-let* ((target (gethash (gethash "targetId" entry) nodes)))
            (puthash "label" (gethash "label" entry) target)))))
    (maphash (lambda (id label)
               (when-let* ((node (gethash id nodes)))
                 (if (eq label :null)
                     (remhash "label" node)
                   (puthash "label" label node))))
             (omacs-fake-omp--replay-labels replay))
    (maphash (lambda (_ node)
               (puthash "children" (vconcat (nreverse (gethash "children" node))) node))
             nodes)
    (omacs-fake-omp--success
     request (omacs-fake-omp--object "tree" (vconcat (nreverse roots))
                                     "leafId" (or (omacs-fake-omp--replay-leaf replay) :null)))))

(defun omacs-fake-omp--branch-messages-reply (replay request)
  (let (messages)
    (seq-doseq (entry (omacs-fake-omp--replay-entries replay))
      (when (equal (gethash "type" entry) "message")
        (let* ((message (gethash "message" entry))
               (content (gethash "content" message))
               (text (if (stringp content) content
                       (mapconcat (lambda (item) (gethash "text" item "")) content ""))))
          (when (and (equal (gethash "role" message) "user") (not (string-empty-p text)))
            (push (omacs-fake-omp--object "entryId" (gethash "id" entry) "text" text)
                  messages)))))
    (omacs-fake-omp--success request (omacs-fake-omp--object "messages" (vconcat (nreverse messages))))))

(defun omacs-fake-omp--navigate (replay request data)
  (let* ((target (gethash "entryId" request))
         (entry (cl-find target (omacs-fake-omp--replay-entries replay)
                         :key (lambda (item) (gethash "id" item)) :test #'equal)))
    (when entry
      (setf (omacs-fake-omp--replay-leaf replay)
            (if (gethash "editorText" data) (gethash "parentId" entry) target))
      (omacs-fake-omp--entry-history replay))))

(defun omacs-fake-omp--observe-settings (state command data request)
  (pcase command
    ("set_steering_mode" (puthash "steeringMode" (gethash "mode" request) state))
    ("set_follow_up_mode" (puthash "followUpMode" (gethash "mode" request) state))
    ("set_interrupt_mode" (puthash "interruptMode" (gethash "mode" request) state))
    ("set_auto_compaction" (puthash "autoCompactionEnabled" (gethash "enabled" request) state))
    ("set_fast_mode"
     (puthash "fastModeEnabled" (gethash "enabled" data) state)
     (puthash "fastModeActive" (gethash "active" data) state))
    ("set_slow_mode" (puthash "slowModeEnabled" (gethash "enabled" data) state))
    ("set_todos" (puthash "todoPhases" (gethash "todoPhases" data) state))
    ("goal" (puthash "goal" (gethash "state" data) state))))

(defun omacs-fake-omp--store-reply (replay frame)
  (let* ((command (gethash "command" frame))
         (request (or (gethash (gethash "id" frame) (omacs-fake-omp--replay-requests replay))
                      (omacs-fake-omp--object "type" command)))
         (key (copy-hash-table request))
         (templates (omacs-fake-omp--replay-templates replay)))
    (remhash "id" key)
    (push (cons key frame) (gethash command templates))
    (when (eq (gethash "success" frame) t)
      (pcase command
        ("get_state" (omacs-fake-omp--observe-state replay (gethash "data" frame)))
        ("get_entries"
         (unless (gethash "since" request)
           (let ((data (gethash "data" frame)))
             (setf (omacs-fake-omp--replay-entries replay) (gethash "entries" data)
                   (omacs-fake-omp--replay-leaf replay) (gethash "leafId" data))
             (when (or (not (omacs-fake-omp--replay-history replay))
                       (equal (omacs-fake-omp--replay-transition replay) "navigate_tree"))
               (omacs-fake-omp--entry-history replay)))))
        ;; Startup queries only observe recorded state; a goal mutation is a gate.
        ("goal"
         (when (equal (gethash "op" request) "get")
           (puthash "goal" (gethash "state" (gethash "data" frame))
                    (omacs-fake-omp--replay-state replay))))
        ("get_messages"
         (when-let* ((messages (gethash "messages" (gethash "data" frame))))
           (setf (omacs-fake-omp--replay-history replay) (reverse (append messages nil)))
           (cl-incf (omacs-fake-omp--replay-history-generation replay))))))))

(defun omacs-fake-omp--observe (replay frame request)
  (let ((state (omacs-fake-omp--replay-state replay)))
    (pcase (omacs-fake-omp--type frame)
      ("available_commands_update"
       (setf (omacs-fake-omp--replay-commands replay) (gethash "commands" frame)))
      ("message_end"
       (push (gethash "message" frame) (omacs-fake-omp--replay-history replay))
       (cl-incf (omacs-fake-omp--replay-history-generation replay))
       (puthash "messageCount" (length (omacs-fake-omp--replay-history replay)) state))
      ("agent_start"
       (puthash "isStreaming" t state)
       (puthash "isSettled" :false state))
      ("agent_end" (puthash "isStreaming" :false state))
      ("session_settled"
       (puthash "isStreaming" :false state)
       (puthash "isSettled" t state))
      ("manual_compaction_start" (puthash "isCompacting" t state))
      ("manual_compaction_end" (puthash "isCompacting" :false state))
      ("queue_update"
       (let ((steering (gethash "steering" frame []))
             (follow-up (gethash "followUp" frame [])))
         (puthash "queuedMessageCount" (+ (length steering) (length follow-up)) state)
         (puthash "queuedMessages"
                  (omacs-fake-omp--object "steering" steering "followUp" follow-up
                                          "liveSteered" (gethash "liveSteered" frame 0))
                  state)))
      ("goal_updated" (puthash "goal" (gethash "state" frame) state))
      ((or "config_update" "session_info_update" "thinking_level_changed" "model_changed")
       (dolist (key '("sessionFile" "sessionId" "sessionName" "model" "thinkingLevel" "thinkingLevels"))
         (when-let* ((value (gethash key frame))) (puthash key value state))))
      ("response"
       (when (eq (gethash "success" frame) t)
         (let ((command (gethash "command" frame))
               (data (gethash "data" frame)))
           (pcase command
             ((or "new_session" "switch_session" "fork" "branch" "navigate_tree")
              (unless (or (eq (gethash "cancelled" data) t) (eq (gethash "aborted" data) t))
                (setf (omacs-fake-omp--replay-transition replay) command)
                (when (equal command "navigate_tree")
                  (omacs-fake-omp--navigate replay request data))))
             ("set_label"
              (puthash (gethash "entryId" request) (gethash "label" request :null)
                       (omacs-fake-omp--replay-labels replay)))
             ("set_model" (puthash "model" data state))
             ("cycle_model"
              (when data
                (dolist (key '("model" "thinkingLevel"))
                  (when-let* ((value (gethash key data))) (puthash key value state)))))
             (_ (omacs-fake-omp--observe-settings state command data request)))))))))

(defun omacs-fake-omp--session-state (replay)
  (let ((state (copy-hash-table (omacs-fake-omp--replay-state replay))))
    (when-let* ((name (gethash (gethash "sessionId" state) (omacs-fake-omp--replay-names replay))))
      (puthash "sessionName" name state))
    state))

(defun omacs-fake-omp--page (messages limit)
  (let ((bytes 2) (count 0) page)
    (while (and messages (< count limit))
      (let ((size (+ (length (omacs-fake-omp--json (car messages))) (if page 1 0))))
        (if (and page (> (+ bytes size) (* 768 1024)))
            (setq messages nil)
          (cl-incf bytes size)
          (cl-incf count)
          (push (pop messages) page))))
    (vconcat (nreverse page))))

(defun omacs-fake-omp--history-reply (replay request)
  (let* ((state (omacs-fake-omp--replay-state replay))
         (cursor (gethash "cursor" request))
         (limit (gethash "limit" request 100))
         (messages (reverse (omacs-fake-omp--replay-history replay)))
         (total (length messages))
         (generation (omacs-fake-omp--replay-history-generation replay))
         (offset 0))
    (cond
     ((or (eq (gethash "isStreaming" state) t) (eq (gethash "isCompacting" state) t))
      (omacs-fake-omp--failure request "Cannot page messages while the session is changing" nil "session_busy"))
     ((not (and (integerp limit) (<= 1 limit 256)))
      (omacs-fake-omp--failure request "RPC message page limit must be between 1 and 256"))
     ((and cursor
           (not (and (stringp cursor)
                     (string-match "\\`page-\\([0-9]+\\)-\\([0-9]+\\)\\'" cursor)
                     (= generation (string-to-number (match-string 1 cursor)))
                     (<= (setq offset (string-to-number (match-string 2 cursor))) total))))
      (omacs-fake-omp--failure request "RPC message cursor is stale" nil "stale_cursor"))
     (t
      (let* ((items (omacs-fake-omp--page (nthcdr offset messages) limit))
             (end (+ offset (length items)))
             (page (omacs-fake-omp--object "messages" items)))
        (when (< end total) (puthash "nextCursor" (format "page-%d-%d" generation end) page))
        (puthash "totalMessages" total page)
        (omacs-fake-omp--success request page))))))

(defun omacs-fake-omp--count-stats (stats history)
  (let ((users 0) (assistants 0) (calls 0) (results 0) (premium 0) (cost 0)
        (tokens (omacs-fake-omp--object "input" 0 "output" 0 "reasoning" 0
                                         "cacheRead" 0 "cacheWrite" 0 "total" 0)))
    (dolist (message history)
      (pcase (gethash "role" message)
        ("user" (cl-incf users))
        ("assistant"
         (cl-incf assistants)
         (cl-incf calls (cl-count "toolCall" (gethash "content" message)
                                  :key #'omacs-fake-omp--type :test #'equal))
         (cl-incf premium (gethash "premiumRequests" message 0))
         (when-let* ((usage (gethash "usage" message)))
           (dolist (key '("input" "output" "reasoning" "cacheRead" "cacheWrite" "total"))
             (cl-incf (gethash key tokens) (gethash (if (equal key "total") "totalTokens" key) usage 0)))
           (when-let* ((costs (gethash "cost" usage)))
             (cl-incf cost (gethash "total" costs 0)))))
        ("toolResult" (cl-incf results))))
    (cl-mapc (lambda (key value) (puthash key value stats))
             '("userMessages" "assistantMessages" "toolCalls" "toolResults" "totalMessages"
               "tokens" "cost" "premiumRequests")
             (list users assistants calls results (length history) tokens cost premium))))

(defun omacs-fake-omp--stats (replay request)
  (let* ((frame (omacs-fake-omp--recorded-reply replay request))
         (stats (copy-hash-table (gethash "data" frame)))
         (state (omacs-fake-omp--replay-state replay))
         (history (omacs-fake-omp--replay-history replay)))
    (unless (and (equal (gethash "sessionId" state) (gethash "sessionId" stats))
                 (= (gethash "messageCount" state) (gethash "totalMessages" stats)))
      (omacs-fake-omp--count-stats stats history))
    (dolist (key '("sessionId" "sessionFile" "contextUsage"))
      (if-let* ((value (gethash key state))) (puthash key value stats) (remhash key stats)))
    (omacs-fake-omp--success request stats)))

(defun omacs-fake-omp--answer (replay request)
  (let ((type (omacs-fake-omp--type request)))
    (pcase type
      ("negotiate_protocol"
       (let ((version (gethash "protocolVersion" request)))
         (if (memq version '(1 2))
             (progn
               (setf (omacs-fake-omp--replay-version replay) version)
               (omacs-fake-omp--success request (omacs-fake-omp--object "protocolVersion" version)))
           (omacs-fake-omp--failure request "Unsupported RPC protocol version"))))
      ("set_event_filter"
       (omacs-fake-omp--success
        request (omacs-fake-omp--object "events" (gethash "events" request :null)
                                        "messageUpdates" (gethash "messageUpdates" request "full"))))
      ("set_subagent_subscription"
       (omacs-fake-omp--success request (omacs-fake-omp--object "level" (gethash "level" request))))
      ("get_state" (omacs-fake-omp--success request (omacs-fake-omp--session-state replay)))
      ("get_session_stats" (omacs-fake-omp--stats replay request))
      ("get_available_commands"
       (if-let* ((commands (omacs-fake-omp--replay-commands replay)))
           (omacs-fake-omp--success request (omacs-fake-omp--object "commands" commands))
         (omacs-fake-omp--readdress (omacs-fake-omp--recorded-reply replay request) request)))
      ("get_btw_history"
       (if-let* ((recorded (omacs-fake-omp--recorded-reply replay request)))
           (omacs-fake-omp--readdress recorded request)
         (omacs-fake-omp--success request (omacs-fake-omp--object "records" []))))
      ("set_ask_dialog"
       (omacs-fake-omp--success request (omacs-fake-omp--object "enabled" (gethash "enabled" request :false))))
      ((or "set_host_tools" "set_host_uri_schemes")
       (if-let* ((recorded (omacs-fake-omp--recorded-reply replay request)))
           (omacs-fake-omp--readdress recorded request)
         (omacs-fake-omp--success
          request
          (if (equal type "set_host_tools")
              (omacs-fake-omp--object
               "toolNames" (vconcat (mapcar (lambda (tool) (gethash "name" tool))
                                            (gethash "tools" request))))
            (omacs-fake-omp--object
             "schemes" (vconcat (mapcar (lambda (scheme) (gethash "scheme" scheme))
                                        (gethash "schemes" request))))))))
      ("get_model_picker"
       (let* ((response (omacs-fake-omp--recorded-reply replay request))
              (data (copy-hash-table (gethash "data" response)))
              (rows (gethash "rows" data))
              (limit (gethash "limit" request (length rows))))
         (when (and (integerp limit) (< 0 limit (length rows)))
           (puthash "rows" (substring rows 0 limit) data))
         (omacs-fake-omp--success request data)))
      ("get_messages_page" (omacs-fake-omp--history-reply replay request))
      ("get_messages"
       (omacs-fake-omp--success
        request (omacs-fake-omp--object "messages" (vconcat (reverse (omacs-fake-omp--replay-history replay))))))
      ((and "get_entries" (guard (omacs-fake-omp--replay-entries replay)))
       (omacs-fake-omp--entry-reply replay request))
      ((and "get_tree" (guard (omacs-fake-omp--replay-entries replay)))
       (omacs-fake-omp--tree-reply replay request))
      ((and "get_branch_messages" (guard (omacs-fake-omp--replay-entries replay)))
       (omacs-fake-omp--branch-messages-reply replay request))
      ((and "goal" (guard (equal (gethash "op" request) "get")))
       (let ((goal (gethash "goal" (omacs-fake-omp--replay-state replay))))
         (omacs-fake-omp--success
          request (omacs-fake-omp--object "goal" (if (hash-table-p goal) (gethash "goal" goal) :null)
                                          "state" (or goal :null)))))
      ((and "set_label" (guard (omacs-fake-omp--replay-entries replay)))
       (let ((id (gethash "entryId" request)))
         (if (cl-find id (omacs-fake-omp--replay-entries replay)
                      :key (lambda (entry) (gethash "id" entry)) :test #'equal)
             (omacs-fake-omp--success request)
           (omacs-fake-omp--failure request (format "Entry %s not found" id)))))
      ("set_session_name"
       (let ((name (gethash "name" request)))
         (if (and (stringp name) (not (string-empty-p (string-trim name))))
             (progn
               (puthash (gethash "sessionId" (omacs-fake-omp--replay-state replay))
                        (string-trim name) (omacs-fake-omp--replay-names replay))
               (omacs-fake-omp--success request))
           (omacs-fake-omp--failure request "Session name cannot be empty"))))
      (_
       (if-let* ((recorded (omacs-fake-omp--recorded-reply replay request)))
           (omacs-fake-omp--readdress recorded request)
         (unless (member type '("extension_ui_response" "host_tool_result" "host_tool_update" "host_uri_result"))
           (omacs-fake-omp--failure request (format "No replay response for %s" type))))))))

(defun omacs-fake-omp--respond (replay request)
  (when-let* ((response (omacs-fake-omp--answer replay request)))
    (omacs-fake-omp--observe replay response request)
    (omacs-fake-omp--emit replay response)))

(defun omacs-fake-omp--await (replay recorded)
  (let ((request (omacs-fake-omp--read-frame replay)))
    (while (and request (not (omacs-fake-omp--gate-matches-p recorded request)))
      (omacs-fake-omp--respond replay request)
      (setq request (omacs-fake-omp--read-frame replay)))
    (unless request (throw 'omacs-fake-omp--unmet-gate nil))
    (when-let* ((id (gethash "id" recorded)))
      (puthash id request (omacs-fake-omp--replay-ids replay)))
    (when (equal (omacs-fake-omp--type recorded) "set_session_name")
      (setf (omacs-fake-omp--replay-persistence-name replay) (gethash "name" request)))))

(defun omacs-fake-omp--wait-delay (replay time)
  (when-let* ((previous (omacs-fake-omp--replay-previous replay)))
    (let ((delay (* (omacs-fake-omp--replay-delay replay) (- time previous))))
      (when (> delay 0) (sleep-for delay))))
  (setf (omacs-fake-omp--replay-previous replay) time))

(defun omacs-fake-omp--file-effect (frame)
  (let* ((root (getenv "OMACS_FAKE_PROJECT_ROOT"))
         (name (gethash "path" frame))
         (before (gethash "before" frame))
         (after (gethash "after" frame))
         (case-fold-search nil)
         (coding-system-for-read 'utf-8-unix)
         (coding-system-for-write 'utf-8-unix))
    (unless (and root (file-directory-p root)
                 (stringp name) (not (file-name-absolute-p name))
                 (not (member ".git" (split-string name "/" t)))
                 (not (member ".." (split-string name "/" t)))
                 (or (stringp before) (eq before :null))
                 (or (stringp after) (eq after :null))
                 (not (and (eq before :null) (eq after :null))))
      (error "Invalid scripted file effect: %S" name))
    (let ((file (expand-file-name name root)))
      (unless (and (file-in-directory-p file root)
                   (equal file (file-truename file)))
        (error "Scripted file effect requires a project path without symlinks: %s" name))
      (if (eq before :null)
          (progn
            (when (file-exists-p file)
              (error "Scripted file already exists: %s" name))
            (make-directory (file-name-directory file) t)
            (write-region after nil file nil 'silent nil 'excl))
        (unless (file-regular-p file)
          (error "Scripted file does not exist: %s" name))
        (with-temp-buffer
          (insert-file-contents file)
          (if (eq after :null)
              (if (string= before (buffer-string))
                  (delete-file file)
                (error "Scripted delete did not match the entire file: %s" name))
            (unless (and (not (string-empty-p before)) (search-forward before nil t))
              (error "Scripted edit did not match: %s" name))
            (let ((end (point)))
              (when (search-forward before nil t)
                (error "Scripted edit is ambiguous: %s" name))
              (goto-char end)
              (delete-region (- end (length before)) end)
              (insert after)
              (write-region (point-min) (point-max) file nil 'silent))))))))

(defun omacs-fake-omp--incoming (replay frame time)
  (let* ((type (omacs-fake-omp--type frame))
         (request (gethash (gethash "id" frame) (omacs-fake-omp--replay-ids replay))))
    (if (and (equal type "response") (not request))
        (omacs-fake-omp--store-reply replay frame)
      (unless (and (member type omacs-fake-omp--id-frames) (not request))
        (omacs-fake-omp--wait-delay replay time)
        (when request (setq frame (omacs-fake-omp--readdress frame request)))
        (omacs-fake-omp--observe replay frame request)
        (omacs-fake-omp--emit replay frame)))))

(defun omacs-fake-omp--await-eof (replay)
  ;; An explicit fixture boundary puts accepted requests and finishing output
  ;; on the far side of stdin shutdown, where the client must still read them.
  (let (requests request)
    (while (setq request (omacs-fake-omp--read-frame replay))
      (push request requests))
    (nreverse requests)))

(defun omacs-fake-omp--play (replay entries)
  (let ((persistence-rename
         (seq-some (lambda (entry)
                     (let ((frame (gethash "frame" entry)))
                       (and (hash-table-p frame) (equal (omacs-fake-omp--type frame) "notice")
                            (string-match-p "now saves to" (gethash "message" frame "")))))
                   entries))
        probe-handoff eof pending)
    (catch 'omacs-fake-omp--unmet-gate
      (dolist (entry entries)
        (let ((frame (gethash "frame" entry)) (time (gethash "t" entry)))
          (pcase (gethash "dir" entry)
            ("out"
             (when-let* ((id (gethash "id" frame)))
               (puthash id frame (omacs-fake-omp--replay-requests replay)))
             (when (equal (omacs-fake-omp--type frame) "handoff")
               (setq probe-handoff (gethash "id" frame)))
             (when (or (eq t (gethash "gate" entry)) (omacs-fake-omp--gated-p frame)
                       (and persistence-rename (equal (omacs-fake-omp--type frame) "set_session_name")))
               (when eof (throw 'omacs-fake-omp--unmet-gate nil))
               (omacs-fake-omp--await replay frame)
               (setf (omacs-fake-omp--replay-previous replay) time)))
            ("eof"
             (setq pending (omacs-fake-omp--await-eof replay)
                   eof t))
            ("effect"
             (omacs-fake-omp--wait-delay replay time)
             (omacs-fake-omp--file-effect frame))
            ("in"
             (unless (and probe-handoff
                          (member (omacs-fake-omp--type frame) '("manual_compaction_start" "manual_compaction_end")))
               (omacs-fake-omp--incoming replay frame time))
             (when (and probe-handoff (equal probe-handoff (gethash "id" frame)))
               (setq probe-handoff nil)))))))
    (if eof
        (dolist (request pending) (omacs-fake-omp--respond replay request))
      (let (request)
        (while (setq request (omacs-fake-omp--read-frame replay))
          (omacs-fake-omp--respond replay request))))))

(defun omacs-fake-omp--defaults (replay)
  (dolist (binding '(("host-ui-startup.jsonl" "get_state")
                     ("prompt-lifecycle-main.jsonl" "get_session_stats" "get_model_picker")
                     ("host-ui-login.jsonl" "get_login_providers")
                     ("smoke-out.jsonl" "get_available_commands")
                     ("sessions-run.jsonl" "get_subagents")))
    (dolist (entry (omacs-fake-omp--entries (expand-file-name (car binding) omacs-fake-omp--fixture-directory)))
      (when (equal (gethash "dir" entry) "in")
        (let* ((frame (gethash "frame" entry)) (command (gethash "command" frame))
               (defaults (omacs-fake-omp--replay-defaults replay)))
          (when (and (equal (omacs-fake-omp--type frame) "response")
                     (member command (cdr binding)) (not (gethash command defaults)))
            (puthash command frame defaults)))))))

(defun omacs-fake-omp--initial-identity (entries)
  ;; A state inspection recorded after a turn already knows the initial identity,
  ;; but does not describe startup activity or history.
  (catch 'initial-state
    (dolist (entry entries)
      (let ((frame (gethash "frame" entry)))
        (pcase (gethash "dir" entry)
          ("out"
           (when (member (omacs-fake-omp--type frame) '("new_session" "switch_session" "fork" "branch"))
             (throw 'initial-state nil)))
          ("in"
           (when (and (equal "response" (omacs-fake-omp--type frame))
                      (equal "get_state" (gethash "command" frame))
                      (eq t (gethash "success" frame)))
             (throw 'initial-state (gethash "data" frame)))))))))

(defun omacs-fake-omp-run (argv)
  "Replay the configured capture and log the original process ARGV."
  (let* ((fixture (or (getenv "OMACS_FAKE_FIXTURE") "selftest-run.jsonl"))
         (path (if (file-exists-p fixture) fixture (expand-file-name fixture omacs-fake-omp--fixture-directory)))
         (limit (string-to-number (or (getenv "OMACS_FAKE_FRAME_LIMIT") "1048576")))
         (delay (string-to-number (or (getenv "OMACS_FAKE_DELAY_SCALE") "0")))
         (death (getenv "OMACS_FAKE_EXIT"))
         (replay (make-omacs-fake-omp--replay :limit limit :delay delay :previous 0
                                             :log (getenv "OMACS_FAKE_LOG") :history-generation 0)))
    (unless (and (integerp limit) (> limit 0) (>= delay 0))
      (error "Invalid fake-omp output limit or delay scale"))
    (when death
      (unless (and (string-match "\\`\\([^:]+\\):\\([0-9]+\\)\\'" death)
                   (<= 1 (string-to-number (match-string 2 death)) 255))
        (error "Expected OMACS_FAKE_EXIT=TYPE:STATUS"))
      (setf (omacs-fake-omp--replay-exit-type replay) (match-string 1 death)
            (omacs-fake-omp--replay-exit-status replay) (string-to-number (match-string 2 death))))
    (set-terminal-coding-system 'utf-8-unix)
    (omacs-fake-omp--log
     replay (decode-coding-string
             (omacs-fake-omp--json (omacs-fake-omp--object "argv" (vconcat argv)))
             'utf-8-unix))
    (omacs-fake-omp--defaults replay)
    (let* ((entries (omacs-fake-omp--entries path))
           (default (gethash "get_state" (omacs-fake-omp--replay-defaults replay)))
           (state (copy-hash-table (gethash "data" default)))
           (identity (omacs-fake-omp--initial-identity entries))
           (resume (cadr (member "--resume" argv))))
      (when identity
        (dolist (key '("sessionId" "sessionFile"))
          (when-let* ((value (gethash key identity))) (puthash key value state))))
      (when resume (puthash "sessionFile" resume state))
      (setf (omacs-fake-omp--replay-state replay) state)
      (omacs-fake-omp--play replay entries))))

(provide 'omacs-fake-omp)

(when (and noninteractive (getenv "OMACS_FAKE_RUN"))
  (omacs-fake-omp-run (if (equal (car command-line-args-left) "--")
                         (cdr command-line-args-left)
                       command-line-args-left))
  (kill-emacs 0))

;;; omacs-fake-omp.el ends here
