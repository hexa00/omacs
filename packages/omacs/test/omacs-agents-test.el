;;; omacs-agents-test.el --- Sub-agent and side-question replay tests  -*- lexical-binding: t; -*-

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

;; Replay the captured child lifecycles, controls, transcripts and /btw
;; exchange.  Project the independent cases out of sessions-run, keeping
;; unrelated session, tree and export commands out of these scenarios.

;;; Code:

(require 'omacs-test)
(require 'omacs-agents)
(require 'omacs-transcript)

(defun omacs-agents-test--object (&rest properties)
  (let ((object (make-hash-table :test #'equal)))
    (while properties (puthash (pop properties) (pop properties) object))
    object))

(defun omacs-agents-test--capture (fixture)
  (with-temp-buffer
    (insert-file-contents (expand-file-name fixture omacs-test-fixture-directory))
    (let (entries)
      (while (not (eobp))
        (push (json-parse-string (buffer-substring-no-properties (point) (line-end-position))
                                 :null-object :null :false-object :false)
              entries)
        (forward-line 1))
      (nreverse entries))))

(defun omacs-agents-test--recording ()
  (omacs-agents-test--capture "sessions-run.jsonl"))

(defun omacs-agents-test--slice (entries begin end)
  (let (slice active)
    (catch 'done
      (dolist (entry entries)
        (let ((id (omacs-get entry "frame" "id"))
              (direction (omacs-get entry "dir")))
          (when (and (equal direction "out") (equal id begin)) (setq active t))
          (when active (push entry slice))
          (when (and active (equal direction "in") (equal id end)) (throw 'done nil)))))
    (nreverse slice)))

(defun omacs-agents-test--prologue (entries)
  (seq-take-while (lambda (entry) (not (equal (omacs-get entry "frame" "type") "new_session"))) entries))

(defun omacs-agents-test--entry (direction frame)
  (omacs-agents-test--object "dir" direction "t" 0 "frame" frame))

(defun omacs-agents-test--response (id command data)
  (omacs-agents-test--entry
   "in" (omacs-agents-test--object "id" id "type" "response" "command" command "success" t "data" data)))

(cl-defmacro omacs-agents-test--with-fixture ((fixture entries) &rest body)
  "Run BODY with FIXTURE assembled from replay ENTRIES."
  (declare (indent 1) (debug ((symbolp form) body)))
  `(let ((,fixture (make-temp-file "omacs-agents-replay-" nil ".jsonl")))
     (unwind-protect
         (progn
           (with-temp-file ,fixture
             (dolist (entry ,entries)
               (insert (decode-coding-string (json-serialize entry) 'utf-8-unix) "\n")))
           ,@body)
       (delete-file ,fixture))))

(defun omacs-agents-test--contains (buffer text)
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (save-excursion
        (goto-char (point-min))
        (search-forward text nil t)))))

(defun omacs-agents-test--row (buffer id)
  (with-current-buffer buffer
    (goto-char (point-min))
    (catch 'row
      (while (not (eobp))
        (when (equal (tabulated-list-get-id) id) (throw 'row (tabulated-list-get-entry)))
        (forward-line 1)))))

(defun omacs-agents-test--press (buffer key)
  (with-current-buffer buffer
    (call-interactively (key-binding (kbd key)))))

(defun omacs-agents-test--task (session)
  (seq-find (lambda (call) (equal (omacs-tool-call-name call) "task"))
            (omacs-session-tool-calls session)))

(defun omacs-agents-test--show-agents (session)
  (let ((omacs-buffer-session session))
    (window-buffer (omacs-agents))))

(defun omacs-agents-test--show-btw (session question)
  (let ((omacs-buffer-session session))
    (window-buffer (omacs-btw question))))

(ert-deftest omacs-agents-replay-retains-completed-child ()
  (save-window-excursion
    (omacs-test-with-session (session "recorded-subagent-events.jsonl")
      (should (omacs-test-wait-until (lambda () (omacs-test-ready-p session))))
      (let ((buffer (omacs-agents-test--show-agents session))
            (omacs-session--frame-handlers (copy-hash-table omacs-session--frame-handlers))
            running)
        (unwind-protect
            (progn
              (omacs-session-add-frame-handler
               "subagent_lifecycle"
               (lambda (_session frame)
                 (when (equal (omacs-get frame "payload" "status") "started")
                   (setq running (omacs-agents-test--row buffer "TinyReply"))))
               10)
              (let ((ticket (omacs-session-prompt session "Start TinyReply.")))
                (should (omacs-test-wait-until (lambda () (eq (omacs-ticket-state ticket) 'completed)))))
              (should (equal (aref running 2) "running"))
              (let* ((row (omacs-agents-test--row buffer "TinyReply"))
                     (call (omacs-agents-test--task session))
                     (children (omacs-agents-children session (omacs-tool-call-id call))))
                (should (= (length children) 1))
                (should (equal (omacs-agent-id (car children)) "TinyReply"))
                (should (equal (cl-subseq row 0 5) ["TinyReply" "sonic" "completed" "0" "6864"]))
                (should (equal (aref row 5) "$0.0138"))
                (should (equal (aref row 6) "openai-codex/gpt-6.1-sol:low"))
                (should (equal (aref row 7) "child-ok")))
              (omacs-session-resync session 'refresh)
              (should (omacs-test-wait-until (lambda () (not (omacs-session-sync session)))))
              ;; The running roster came back empty; the completed row remains.
              (should (equal (omacs-session-get session :subagents) []))
              (should (equal (aref (omacs-agents-test--row buffer "TinyReply") 2) "completed")))
          (kill-buffer buffer))))))

(ert-deftest omacs-agents-replay-steers-and-cancels-only-the-child ()
  (save-window-excursion
    (omacs-test-with-session (session "sessions-control.jsonl")
      (should (omacs-test-wait-until (lambda () (omacs-test-ready-p session))))
      (let ((buffer (omacs-agents-test--show-agents session))
            (ticket (omacs-session-prompt session "Start ControlChild."))
            (text "When finished reply only done. Do not delegate."))
        (unwind-protect
            (progn
              (should (omacs-test-wait-until (lambda () (omacs-agents-test--row buffer "ControlChild"))))
              (cl-letf (((symbol-function 'read-string) (lambda (&rest _) text)))
                (omacs-agents-test--press buffer "s"))
              (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) nil)))
                (omacs-agents-test--press buffer "K"))
              (should-not (omacs-test-received "cancel_subagent"))
              (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t)))
                (omacs-agents-test--press buffer "K"))
              (should (omacs-test-wait-until (lambda () (eq (omacs-ticket-state ticket) 'completed))))
              (let ((steer (omacs-test-received "steer_subagent"))
                    (cancel (omacs-test-received "cancel_subagent")))
                (should (= (length steer) 1))
                (should (= (length cancel) 1))
                (should (equal (omacs-get (car steer) "subagentId") "ControlChild"))
                (should (equal (omacs-get (car steer) "message") text))
                (should (equal (omacs-get (car cancel) "subagentId") "ControlChild")))
              (should (equal (aref (omacs-agents-test--row buffer "ControlChild") 2) "aborted"))
              (should-error (omacs-agents-test--press buffer "s") :type 'user-error)
              (should-error (omacs-agents-test--press buffer "K") :type 'user-error)
              (should-not (omacs-test-received "abort")))
          (kill-buffer buffer))))))

(defun omacs-agents-test--page (id from next messages entries)
  (list
   (omacs-agents-test--entry
    "out" (append (list :id id :type "get_subagent_messages" :subagentId "FileWriter")
                  (unless (zerop from) (list :fromByte from))))
   (omacs-agents-test--response
    id "get_subagent_messages"
    (list :sessionFile "FileWriter.jsonl" :fromByte from :nextByte next :reset :false
          :messages messages :entries entries))))

(defun omacs-agents-test--child-pages (recording)
  (let* ((captured (car (last (omacs-agents-test--slice recording "probe-32" "probe-32"))))
         (page (omacs-get captured "frame" "data"))
         (messages (omacs-get page "messages"))
         (entries (omacs-get page "entries"))
         (split (cl-position "toolResult" entries :test #'equal
                             :key (lambda (entry) (omacs-get entry "message" "role"))))
         ;; The capture contains one full read.  Split that reply between the
         ;; call and its result, using the byte count of the projected prefix.
         (first (substring entries 0 split))
         (second (substring entries split))
         (cursor (seq-reduce (lambda (bytes row) (+ bytes (string-bytes (json-serialize row)) 1)) first 0))
         (end (omacs-get page "nextByte")))
    (append (omacs-agents-test--page "page-1" 0 cursor (substring messages 0 2) first)
            (omacs-agents-test--page "page-2" cursor end (substring messages 2) second)
            (omacs-agents-test--page "page-eof" end end [] []))))

(ert-deftest omacs-agents-replay-transcript-follows-byte-cursor ()
  (let* ((recording (omacs-agents-test--recording))
         (controls (omacs-agents-test--capture "sessions-control.jsonl"))
         (gate (car (omacs-agents-test--slice controls "probe-5" "probe-5")))
         (turn (omacs-agents-test--slice recording "probe-30" "probe-32"))
         (prefix (seq-take-while
                  (lambda (entry)
                    (not (equal (omacs-get entry "frame" "payload" "progress" "status") "completed")))
                  turn))
         (pages (omacs-agents-test--child-pages recording))
         (cursor (plist-get (omacs-get (nth 1 pages) "frame" "data") :nextByte)))
    ;; Hold the replay before the terminal frame, so the open running child
    ;; must get its second page through the live follow path, not a reopen.
    (omacs-agents-test--with-fixture (fixture (append (omacs-agents-test--prologue recording)
                                                     pages prefix (list gate)))
      (save-window-excursion
        (omacs-test-with-session (session fixture)
          (should (omacs-test-wait-until (lambda () (omacs-test-ready-p session))))
          (let ((buffer (omacs-agents-test--show-agents session)) child)
            (unwind-protect
                (progn
                  (omacs-session-prompt session "Start FileWriter.")
                  (should (omacs-test-wait-until (lambda () (omacs-agents-test--row buffer "FileWriter"))))
                  (omacs-agents-test--press buffer "RET")
                  (setq child (window-buffer (selected-window)))
                  (should (with-current-buffer child (derived-mode-p 'omacs-transcript-mode)))
                  (should (omacs-code-window-p (selected-window)))
                  (should (omacs-test-wait-until
                           (lambda () (omacs-agents-test--contains child "Complete assignment thoroughly:"))))
                  (with-current-buffer child
                    (goto-char (point-min))
                    (let ((line (buffer-substring-no-properties
                                 (progn (re-search-forward "^[▸▾] write") (line-beginning-position))
                                 (line-end-position))))
                      (should (string-search "running" line))
                      (should-not (string-search "outcome unknown" line))))
                  (should (omacs-test-wait-until
                           (lambda () (omacs-agents-test--contains child "Created `child.txt` containing exactly `child-ok`."))))
                  (let ((reads (omacs-test-received "get_subagent_messages")))
                    (should (equal (omacs-get (car reads) "subagentId") "FileWriter"))
                    (should-not (omacs-get (car reads) "fromByte"))
                    (should (equal (omacs-get (cadr reads) "fromByte") cursor)))
                  (with-current-buffer child
                    (goto-char (point-min))
                    (should (= (how-many "Complete assignment thoroughly:") 1))
                    (should-error (omacs-agents-test--press child "=") :type 'user-error)
                    (re-search-forward "^[▸▾] write")
                    (let (review)
                      (cl-letf (((symbol-function 'omacs-review-call)
                                 (lambda (owner call) (setq review (cons owner (omacs-tool-call-agent call))))))
                        (omacs-agents-test--press child "=")
                        (should (equal review (cons session "FileWriter"))))))
                  (let ((read-count (length (omacs-test-received "get_subagent_messages")))
                        (main-count (length (omacs-test-received "get_messages_page"))))
                    (omacs-agents-test--press child "g")
                    (should (omacs-test-wait-until
                             (lambda ()
                               (seq-some (lambda (read) (not (omacs-get read "fromByte")))
                                         (nthcdr read-count (omacs-test-received "get_subagent_messages"))))))
                    (should (= (length (omacs-test-received "get_messages_page")) main-count)))
                  (omacs-agents-test--press child "q")
                  (should-not (get-buffer-window child)))
              (when (and child (not (eq child buffer))) (kill-buffer child))
              (kill-buffer buffer))))))))

(defun omacs-agents-test--resumed-entries (recording &optional project-messages)
  "Prepare startup history and a child page from RECORDING.
If PROJECT-MESSAGES is supplied, use it to replace the history messages."
  (let* ((turn (omacs-agents-test--slice recording "probe-30" "probe-32"))
         (messages (seq-keep (lambda (entry)
                               (let ((frame (omacs-get entry "frame")))
                                 (when (equal (omacs-get frame "type") "message_end")
                                   (omacs-get frame "message"))))
                             turn))
         (history (omacs-agents-test--entry "out" '(:id "history" :type "get_messages_page" :limit 100)))
         (child-page (car (last turn))))
    (when project-messages
      (setq messages (funcall project-messages messages)))
    (puthash "gate" t history)
    (append (omacs-agents-test--prologue recording)
            (list (car (last (butlast turn))) child-page history
                  (omacs-agents-test--response
                   "history" "get_messages_page"
                   (list :messages (vconcat messages) :totalMessages (length messages)))))))

(ert-deftest omacs-agents-replay-restores-task-card-on-resume ()
  (let ((file (make-temp-file "omacs-resume-with-child-" nil ".jsonl")))
    (unwind-protect
        (omacs-agents-test--with-fixture (fixture (omacs-agents-test--resumed-entries (omacs-agents-test--recording)))
          (save-window-excursion
            (omacs-test-with-session (session fixture :resume file)
              (should (omacs-test-wait-until (lambda () (omacs-test-ready-p session))))
              (let ((main (omacs-transcript-buffer session t))
                    child)
                (unwind-protect
                    (progn
                      (switch-to-buffer main)
                      (omacs-transcript-flush main)
                      (with-current-buffer main
                        (goto-char (point-min))
                        (re-search-forward "^▸ task.*FileWriter (sonic).*completed")
                        (should-not (string-match-p "0 tools" (thing-at-point 'line)))
                        (beginning-of-line)
                        (omacs-agents-test--press main "TAB")
                        (should (omacs-agents-test--contains
                                 main "Created `child.txt` containing exactly `child-ok`."))
                        (omacs-agents-test--press main "TAB")
                        (omacs-agents-test--press main "RET"))
                      (setq child (window-buffer))
                      (should (omacs-test-wait-until
                               (lambda () (omacs-agents-test--contains child "Created `child.txt` containing exactly `child-ok`.")))))
                  (when (and (buffer-live-p child) (not (eq child main))) (kill-buffer child))
                  (kill-buffer main))))))
      (delete-file file))))

(defun omacs-agents-test--async-delivery-history (messages delivered)
  "Keep the task in MESSAGES and add its background outcome when DELIVERED."
  (let* ((task (seq-position messages "task"
                             (lambda (message name)
                               (equal (omacs-get message "toolName") name))))
         (history (seq-take messages (1+ task))))
    (if (not delivered)
        history
      ;; No capture contains a task result delivered without `wait'.  This
      ;; custom message follows omp's session/async-job-delivery.ts:174-200.
      (append history
              (list (omacs-agents-test--object
                     "role" "custom" "customType" "async-result"
                     "content" "Background task FileWriter has completed."
                     "display" t "attribution" "agent"
                     "timestamp" (1+ (omacs-get (nth task messages) "timestamp"))
                     "details" (omacs-agents-test--object
                                "jobs" (vector (omacs-agents-test--object
                                                "type" "task" "jobId" "FileWriter-2"
                                                "agentId" "FileWriter" "status" "completed"
                                                "label" "FileWriter" "durationMs" 1200)))))))))

(ert-deftest omacs-agents-replay-restores-task-status-from-async-delivery ()
  (let ((file (make-temp-file "omacs-resume-with-async-child-" nil ".jsonl"))
        (recording (omacs-agents-test--recording)))
    (unwind-protect
        (dolist (delivered '(nil t))
          (omacs-agents-test--with-fixture
              (fixture (omacs-agents-test--resumed-entries
                        recording
                        (lambda (messages)
                          (omacs-agents-test--async-delivery-history messages delivered))))
            (omacs-test-with-session (session fixture :resume file)
              (should (omacs-test-wait-until (lambda () (omacs-test-ready-p session))))
              (let ((buffer (omacs-transcript-buffer session t)))
                (unwind-protect
                    (with-current-buffer buffer
                      (omacs-transcript-flush)
                      (goto-char (point-min))
                      (should (re-search-forward
                               (concat "^▸ task.*FileWriter (sonic).*"
                                       (if delivered "completed" "unknown") "$")
                               nil t))
                      (should (eq (not (null (omacs-agents-test--contains buffer "async-result")))
                                  delivered)))
                  (kill-buffer buffer))))))
      (delete-file file))))

(defun omacs-agents-test--btw-cancelled-exchange (first)
  ;; The source capture has no cancellation.  Retain its started-record and
  ;; acknowledgement shapes for a second question, then model the specified
  ;; terminal cancelled record only when the client sends the cancel gate.
  (let* ((question "Which color now?")
         (base (copy-hash-table (omacs-get (nth 1 first) "frame" "record")))
         (id "second-side-question"))
    (puthash "id" id base)
    (puthash "question" question base)
    (puthash "createdAt" (1+ (omacs-get base "createdAt")) base)
    (puthash "updatedAt" (1+ (omacs-get base "updatedAt")) base)
    (let ((cancelled (copy-hash-table base)))
      (puthash "status" "cancelled" cancelled)
      (list (omacs-agents-test--entry "out" (list :id "second" :type "btw" :question question))
            (omacs-agents-test--entry "in" (list :type "btw_record" :record base))
            (omacs-agents-test--response "second" "btw" (list :record base))
            (omacs-agents-test--entry "out" (list :id "cancel" :type "btw_cancel" :recordId id))
            (omacs-agents-test--entry "in" (list :type "btw_record" :record cancelled))
            (omacs-agents-test--response "cancel" "btw_cancel" '(:cancelled t))))))

(ert-deftest omacs-agents-replay-side-question-streams-and-cancels ()
  (let* ((recording (omacs-agents-test--recording))
         (first (omacs-agents-test--slice recording "probe-27" "probe-28")))
    (omacs-agents-test--with-fixture (fixture (append (omacs-agents-test--prologue recording) first
                                                     (omacs-agents-test--btw-cancelled-exchange first)))
      (save-window-excursion
        (omacs-test-with-session (session fixture)
          (should (omacs-test-wait-until (lambda () (omacs-test-ready-p session))))
          (let ((omacs-session--frame-handlers (copy-hash-table omacs-session--frame-handlers))
                buffer streamed)
            (omacs-session-add-frame-handler
             "btw_delta"
             (lambda (_session _frame)
               (setq streamed (omacs-agents-test--contains
                               buffer "Question · running\nReply exactly blue.\n\nblue")))
             10)
            (unwind-protect
                (progn
                  (setq buffer (omacs-agents-test--show-btw session "Reply exactly blue."))
                  (should (eq (buffer-local-value 'major-mode buffer) 'omacs-btw-mode))
                  (should (omacs-test-wait-until
                           (lambda () (omacs-agents-test--contains buffer "Question · complete"))))
                  (should streamed)
                  (should (omacs-agents-test--contains buffer "Reply exactly blue.\n\nblue"))
                  (omacs-btw "Which color now?")
                  (should (omacs-test-wait-until
                           (lambda () (omacs-agents-test--contains buffer "Question · running\nWhich color now?"))))
                  (should-error (omacs-btw "A third simultaneous question") :type 'user-error)
                  (omacs-agents-test--press buffer "C-c C-k")
                  (should (omacs-test-wait-until
                           (lambda () (omacs-agents-test--contains buffer "Question · cancelled\nWhich color now?"))))
                  (should (equal (mapcar (lambda (frame) (omacs-get frame "question")) (omacs-test-received "btw"))
                                 '("Reply exactly blue." "Which color now?")))
                  (should (equal (omacs-get (car (omacs-test-received "btw_cancel")) "recordId")
                                 "second-side-question"))
                  (should-not (omacs-session-messages session))
                  (should-not (omacs-test-received "prompt"))
                  (should-not (omacs-test-received "abort"))
                  (omacs-agents-test--press buffer "q")
                  (should-not (get-buffer-window buffer)))
              (when buffer (kill-buffer buffer)))))))))

(ert-deftest omacs-agents-replay-restores-side-question-history ()
  (let* ((recording (omacs-agents-test--recording))
         (history (omacs-agents-test--slice recording "probe-28" "probe-28")))
    (omacs-agents-test--with-fixture (fixture (append (omacs-agents-test--prologue recording) history))
      (save-window-excursion
        (omacs-test-with-session (session fixture)
          (should (omacs-test-wait-until (lambda () (omacs-test-ready-p session))))
          (omacs-session-resync session 'refresh)
          (should (omacs-test-wait-until (lambda () (not (omacs-session-sync session)))))
          (let ((buffer (omacs-agents-test--show-btw session "")))
            (unwind-protect
                (progn
                  (should (omacs-agents-test--contains buffer "Question · complete\nReply exactly blue.\n\nblue"))
                  (should (omacs-test-received "get_btw_history"))
                  (should-not (omacs-test-received "btw")))
              (kill-buffer buffer))))))))

(provide 'omacs-agents-test)
;;; omacs-agents-test.el ends here
