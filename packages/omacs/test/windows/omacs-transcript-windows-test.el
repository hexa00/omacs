;;; omacs-transcript-windows-test.el --- Transcript redisplay tests  -*- lexical-binding: t; -*-
;; Copyright (C) 2026  Antoine Tremblay
;; SPDX-License-Identifier: GPL-3.0-or-later

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.
;;
;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;;; Commentary:

;; Assert visible geometry and formatted status on the graphical frame.

;;; Code:

(require 'ert)
(require 'omacs-test)
(require 'omacs-transcript)

(cl-defmacro omacs-transcript-windows--with-view ((buffer session fixture) &rest body)
  (declare (indent 1))
  `(omacs-test-with-session (,session ,fixture)
     (let ((,buffer (omacs-transcript-buffer ,session t)))
       (unwind-protect
           (progn
             (switch-to-buffer ,buffer)
             (should (omacs-test-wait-until (lambda () (omacs-test-ready-p ,session))))
             ,@body)
         (when (buffer-live-p ,buffer)
           (with-current-buffer ,buffer
             (remove-hook 'kill-buffer-query-functions #'omacs-transcript--confirm-kill t))
           (kill-buffer ,buffer))))))

(defun omacs-transcript-windows--position (text)
  (save-excursion
    (goto-char (point-min))
    (- (search-forward text) (length text))))

(defun omacs-transcript-windows--complete-prompt (session prompt)
  (let ((ticket (omacs-session-prompt session prompt)))
    (should (omacs-test-wait-until (lambda () (eq (omacs-ticket-state ticket) 'completed))))))

(defun omacs-transcript-windows--coordinates (window text &optional after)
  (save-excursion
    (goto-char (or after (point-min)))
    (search-forward text)
    (posn-x-y (posn-at-point (- (point) (length text)) window))))

(ert-deftest omacs-transcript-window-keeps-aligned-status-on-a-single-row ()
  (let ((kill-buffer-query-functions nil))
    (omacs-test-with-session (session "turn-stream-mutations.jsonl")
      (save-window-excursion
        (let ((buffer (omacs-transcript-buffer session t))
              (window (selected-window)))
          (unwind-protect
              (progn
                (switch-to-buffer buffer)
                (should (omacs-test-wait-until (lambda () (omacs-test-ready-p session))))
                (let ((ticket (omacs-session-prompt session "Replay the recorded edits")))
                  (should (omacs-test-wait-until (lambda () (eq (omacs-ticket-state ticket) 'completed)))))
                (omacs-transcript-flush)
                (let* ((chrome (- (window-total-width window) (window-text-width window)))
                       (code (split-window window (+ 67 chrome) 'right))
                       (glyph (frame-char-width))
                       (bash (save-excursion (goto-char (point-min))
                                             (search-forward "▸ bash") (line-beginning-position)))
                       narrow)
                  (goto-char bash)
                  (set-window-start window (point) t)
                  (redisplay t)
                  (should (<= 65 (window-text-width window) 69))
                  (setq narrow (omacs-transcript-windows--coordinates window "✓" bash))
                  (should (= (cdr narrow) (cdr (omacs-transcript-windows--coordinates window "▸" bash))))
                  (should (<= (- (window-body-width window t) (car narrow)) (* 3 glyph)))
                  (delete-window code)
                  (redisplay t)
                  (let ((wide (omacs-transcript-windows--coordinates window "✓" bash)))
                    (should (> (car wide) (car narrow)))
                    (should (= (cdr wide) (cdr (omacs-transcript-windows--coordinates window "▸" bash))))
                    (should (<= (- (window-body-width window t) (car wide)) (* 3 glyph))))))
            (with-current-buffer buffer
              (remove-hook 'kill-buffer-query-functions #'omacs-transcript--confirm-kill t))
            (kill-buffer buffer)))))))

(ert-deftest omacs-transcript-window-header-prioritizes-live-status-and-quotes-data ()
  (let ((omacs-host-enabled nil)
        (omacs-transcript-header-functions (list (lambda (_) "mc: 9.5K (3%) · idle"))))
    (omacs-test-with-session (session "host-ui-approvals-rpc-ui.jsonl")
      (save-window-excursion
        (let ((buffer (omacs-transcript-buffer session t))
              (window (selected-window)))
          (unwind-protect
              (progn
                (switch-to-buffer buffer)
                (should (omacs-test-wait-until (lambda () (omacs-test-ready-p session))))
                (omacs-session-prompt session "Wait for the recorded approval")
                (should (omacs-test-wait-until (lambda () (omacs-dialog-requests session))))
                (setf (omacs-session-label session) (concat "100% " (make-string 95 ?s))
                      (omacs-session-model session) (json-parse-string "{\"id\":\"model%2\"}")
                      (omacs-session-stats session) (json-parse-string "{\"contextUsage\":{\"percent\":23},\"cost\":0.42}")
                      (omacs-session-queue-steering session) ["another prompt"])
                (let* ((chrome (- (window-total-width window) (window-text-width window)))
                       (code (split-window window (+ 67 chrome) 'right)))
                  (let ((header (format-mode-line header-line-format nil window buffer)))
                    (should (string-match-p "… · ctx 23% · ● working .* · 1 queued · ⚠ 1 request" header))
                    (should-not (string-search "$0.42" header))
                    (should (<= (string-width header) (window-text-width window))))
                  (delete-window code))
                (setf (omacs-session-label session) "100% title")
                (let ((header (format-mode-line header-line-format nil window buffer)))
                  (should (string-search
                           (format "100%% title · %s · model%%2"
                                   (directory-file-name
                                    (abbreviate-file-name (omacs-session-cwd session))))
                           header))
                  (should (string-search "mc: 9.5K (3%) · idle" header))))
            (with-current-buffer buffer
              (remove-hook 'kill-buffer-query-functions #'omacs-transcript--confirm-kill t))
            (kill-buffer buffer)))))))

(ert-deftest omacs-transcript-window-scales-recorded-inline-image-to-pane ()
  (save-window-excursion
    (omacs-transcript-windows--with-view (buffer session "sessions-image.jsonl")
      (omacs-session-request session "follow_up" '(:message "Attachment draft"))
      (omacs-session-request session "abort_and_restore_queue")
      (omacs-transcript-windows--complete-prompt session "Play the vision turn")
      (should (eq (current-buffer) buffer))
      (omacs-transcript-flush)
      (goto-char (omacs-transcript-windows--position "▸ read"))
      (omacs-transcript-toggle-fold)
      (let* ((chip (omacs-transcript-windows--position "[Image · image/webp · 138 bytes]"))
             (wide (get-text-property chip 'display))
             (window (selected-window))
             (chrome (- (window-total-width window) (window-text-width window))))
        (should (eq (car-safe wide) 'image))
        (should (= 200 (car (image-size wide t))))
        (split-window window (+ 20 chrome) 'right)
        (goto-char chip)
        (set-window-start window chip t)
        (redisplay t)
        (let* ((narrow (get-text-property chip 'display))
               (size (image-size narrow t))
               (height (cdr (window-text-pixel-size window chip (line-end-position)))))
          (should (eq (car-safe narrow) 'image))
          (should (< 0 (car size) 200))
          (should (= (car size) (cdr size)))
          (should (<= (car size) (window-body-width window t)))
          ;; The glyph occupies raster height, not one row of chip text.
          (should (>= height (cdr size))))))))

(ert-deftest omacs-transcript-window-prescales-inline-png-until-it-fits-naturally ()
  (skip-unless (and (image-type-available-p 'png) (image-type-available-p 'svg)))
  (save-window-excursion
    (delete-other-windows)
    (with-temp-buffer
      (omacs-transcript-mode)
      (let* ((window (selected-window))
             (other (split-window window 30 'right))
             (block (make-hash-table :test #'equal)))
        (puthash "mimeType" "image/png" block)
        ;; A solid 600x400 PNG.
        (puthash "data"
                 (concat "iVBORw0KGgoAAAANSUhEUgAAAlgAAAGQAQAAAABaTiM1AAAANElEQVR42u3BAQ0AAADCoPdPbQ8H"
                         "FAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAjwZ2wAABTwrGEAAAAABJRU5ErkJggg==")
                 block)
        (set-window-buffer window (current-buffer))
        (let ((inhibit-read-only t))
          (omacs-transcript-insert-image block))
        (goto-char (point-min))
        (redisplay t)
        (pcase-let ((`(,frame ,width ,height) (omacs-transcript--image-window-area))
                    (image (get-text-property (point-min) 'display)))
          (should (eq (car-safe image) 'image))
          (should (eq (image-property image :type) 'svg))
          (let ((size (image-size image t frame)))
            (should (< 0 (car size) 600))
            (should (<= (car size) width))
            (should (<= (cdr size) height))
            (should (<= (abs (- (cdr size) (* (car size) (/ 2.0 3)))) 1))))
        (delete-window other)
        (redisplay t)
        (let ((image (get-text-property (point-min) 'display)))
          (should (eq (car-safe image) 'image))
          (should (eq (image-property image :type) 'png))
          (should (equal (image-size image t) '(600 . 400))))))))

(ert-deftest omacs-transcript-window-task-patch-opens-in-code-window ()
  ;; TaskToolDetails.results[].patchPath is from omp's tui/src/tools/task.ts.
  (let* ((patch (make-temp-file "omacs-isolated-" nil ".patch"
                                "--- a/note.txt\n+++ b/note.txt\n@@ -1 +1 @@\n-old\n+new\n"))
         (fixture (omacs-test-synthetic-fixture
                   '("out" "{\"type\":\"prompt\",\"id\":\"p\"}")
                   '("in" "{\"type\":\"response\",\"command\":\"prompt\",\"id\":\"p\",\"success\":true,\"data\":{\"agentInvoked\":true}}")
                   '("in" "{\"type\":\"message_end\",\"messageId\":\"msg-a\",\"message\":{\"role\":\"assistant\",\"content\":[{\"type\":\"toolCall\",\"id\":\"call-task\",\"name\":\"task\",\"arguments\":{}}]}}")
                   (list "in" `(:type "tool_execution_end" :toolCallId "call-task" :toolName "task"
                                      :result (:content [(:type "text" :text "Sub-agent done.")]
                                               :details (:results [(:id "Child" :agent "sonic" :exitCode 0
                                                                        :isolated t :hasRootChanges t
                                                                        :patchPath ,patch)]))))
                   '("in" "{\"type\":\"prompt_result\",\"id\":\"p\",\"agentInvoked\":true,\"status\":\"completed\",\"sessionSettled\":true}")))
         visited)
    (unwind-protect
        (save-window-excursion
          (omacs-transcript-windows--with-view (buffer session fixture)
            (let* ((transcript (selected-window))
                   (code (split-window-right)))
              (set-window-buffer code (get-buffer-create "*scratch*"))
              (omacs-transcript-windows--complete-prompt session "Show the isolated output")
              (omacs-transcript-flush)
              (goto-char (omacs-transcript-windows--position "▸ task"))
              (omacs-transcript-toggle-fold)
              (goto-char (omacs-transcript-windows--position (concat "Patch: " (file-name-nondirectory patch))))
              (call-interactively (key-binding (kbd "RET")))
              (setq visited (get-file-buffer patch))
              (should (eq (window-buffer transcript) buffer))
              (should (eq (selected-window) code))
              (should (eq (window-buffer code) visited))
              (should (search-forward "+new")))))
      (when (buffer-live-p visited) (kill-buffer visited))
      (delete-file patch)
      (delete-file fixture))))

(defun omacs-transcript-windows--multi-turn-fixture ()
  "Build three turns with two assistant messages each for a history redraw."
  (let (frames)
    (dotimes (turn 3)
      (let* ((ticket (format "p%d" turn))
             (id (format "user%d" turn))
             (user `(:role "user" :timestamp ,(* 3 turn) :content ,(format "Question %d" turn))))
        (push (list "out" `(:id ,ticket :type "prompt")) frames)
        (push (list "in" `(:id ,ticket :type "response" :command "prompt" :success t)) frames)
        (push (list "in" `(:type "message_end" :messageId ,id :message ,user)) frames)
        (dotimes (message 2)
          (let* ((id (format "assistant%d-%d" turn message))
                 (text (format "Answer %d/%d\nFirst line\nSecond line\n" turn message))
                 (data `(:role "assistant" :timestamp ,(+ (* 3 turn) message 1)
                          :content [(:type "text" :text ,text)])))
            (push (list "in" `(:type "message_end" :messageId ,id :message ,data)) frames)))
        (push (list "in" `(:id ,ticket :type "prompt_result" :agentInvoked t
                            :status "completed" :sessionSettled t)) frames)))
    (apply #'omacs-test-synthetic-fixture (nreverse frames))))

(ert-deftest omacs-transcript-window-refresh-preserves-live-history-anchors ()
  (let ((fixture (omacs-transcript-windows--multi-turn-fixture))
        (omacs-initial-turns 3))
    (unwind-protect
        (save-window-excursion
          (delete-other-windows)
          (omacs-transcript-windows--with-view (buffer session fixture)
            (dotimes (turn 3)
              (omacs-transcript-windows--complete-prompt session (format "Question %d" turn)))
            (omacs-transcript-flush)
            (let* ((reader (selected-window))
                   (follower (split-window-right))
                   (text "Answer 1/0")
                   (start (omacs-transcript-windows--position text))
                   (offset (+ (length text) (length "\nFirst line\nSec")))
                   (position (+ start offset))
                   (id (get-text-property position 'omacs-element))
                   (reads (length (omacs-test-received "get_messages_page"))))
              (set-window-buffer follower buffer)
              (set-window-point follower (point-max))
              (set-window-point reader position)
              (set-window-start reader start t)
              (call-interactively (key-binding (kbd "g")))
              (should (omacs-test-wait-until (lambda () (not (omacs-session-sync session)))))
              (omacs-transcript-flush)
              (should (> (length (omacs-test-received "get_messages_page")) reads))
              (should-not (equal id (get-text-property (window-point reader) 'omacs-element)))
              (should (eq reader (selected-window)))
              (let ((restored (omacs-transcript-windows--position text)))
                (should (= (window-start reader) restored))
                (should (= (window-point reader) (+ restored offset))))
              (should (= (window-point follower) (point-max))))))
      (delete-file fixture))))

(ert-deftest omacs-transcript-window-new-output-belongs-to-each-window-not-the-footer ()
  (save-window-excursion
    (delete-other-windows)
    (omacs-transcript-windows--with-view (buffer _session "selftest-run.jsonl")
      (let ((reader (selected-window))
            (follower (split-window-right)))
        (set-window-buffer follower buffer)
        (omacs-transcript-add buffer (make-omacs-element :id "reply" :kind 'assistant))
        (omacs-transcript-append buffer "reply" "Beginning of reply\n")
        (omacs-transcript-flush)
        (set-window-point reader (point-min))
        (set-window-point follower (point-max))
        (omacs-transcript-set-footer buffer 'queue (lambda () (insert "1 queued\n")))
        (omacs-transcript-flush)
        (should-not (string-search "↓ new" (format-mode-line header-line-format nil reader buffer)))
        (omacs-transcript-append buffer "reply" "New reply text\n")
        (omacs-transcript-flush)
        (should (string-search "↓ new" (format-mode-line header-line-format nil reader buffer)))
        (should-not (string-search "↓ new" (format-mode-line header-line-format nil follower buffer)))
        (with-selected-window follower (execute-kbd-macro (kbd "M->")))
        (should (string-search "↓ new" (format-mode-line header-line-format nil reader buffer)))
        (execute-kbd-macro (kbd "M->"))
        (should-not (string-search "↓ new" (format-mode-line header-line-format nil reader buffer)))))))

(ert-deftest omacs-transcript-window-hidden-thinking-leaves-the-reply-its-indentation ()
  (save-window-excursion
    (delete-other-windows)
    (omacs-transcript-windows--with-view (buffer session "selftest-run.jsonl")
      (let ((omacs-show-thinking nil)
            (window (selected-window))
            (reply "Reply after the block"))
        (omacs-session--receive
         session
         (json-parse-string
          "{\"type\":\"message_end\",\"messageId\":\"reasoned\",\"message\":{\"role\":\"assistant\",\"content\":[{\"type\":\"thinking\",\"thinking\":\"Reasoning of the block\"},{\"type\":\"text\",\"text\":\"Reply after the block\"}]}}"))
        (omacs-transcript-flush)
        (redisplay t)
        (let ((never-opened (omacs-transcript-windows--coordinates window reply)))
          (omacs-toggle-thinking)
          (redisplay t)
          (should (> (cdr (omacs-transcript-windows--coordinates window reply))
                     (cdr never-opened)))
          ;; Hidden again, the reply is back where it was, not indented like
          ;; the body that is hidden in front of it.
          (omacs-toggle-thinking)
          (redisplay t)
          (should (equal (omacs-transcript-windows--coordinates window reply)
                         never-opened)))))))

(ert-deftest omacs-transcript-window-header-honors-priority-from-any-producer ()
  (save-window-excursion
    (delete-other-windows)
    (omacs-transcript-windows--with-view (buffer session "selftest-run.jsonl")
      (let* ((window (selected-window))
             (chrome (- (window-total-width window) (window-text-width window)))
             (omacs-transcript-header-functions
              (list (lambda (_) (make-string 200 ?x))
                    (lambda (_) (propertize "Ready for review" 'omacs-header-priority t)))))
        (split-window window (+ 45 chrome) 'right)
        (setf (omacs-session-name session) (make-string 200 ?s))
        (should (string-search "Ready for review" (format-mode-line header-line-format nil window buffer)))))))

(defun omacs-transcript-windows--running-child-fixture ()
  "Project the recorded running child and its first page without blocking on steer."
  (let* ((received (omacs-test-fixture-frames "sessions-control.jsonl" "in"))
         (sent (omacs-test-fixture-frames "sessions-control.jsonl" "out"))
         (request (seq-find (lambda (frame) (equal (omacs-get frame "type") "get_subagent_messages")) sent))
         (page (seq-find (lambda (frame) (equal (omacs-get frame "command") "get_subagent_messages"))
                         received))
         (cursor (omacs-get page "data" "nextByte"))
         (started (seq-find (lambda (frame)
                              (and (equal (omacs-get frame "type") "subagent_lifecycle")
                                   (equal (omacs-get frame "payload" "status") "started")))
                            received)))
    (omacs-test-synthetic-fixture
     (list "out" request) (list "in" page)
     (list "out" `(:id "next" :type "get_subagent_messages" :subagentId "ControlChild" :fromByte ,cursor))
     (list "in" `(:type "response" :id "next" :command "get_subagent_messages" :success t
                        :data (:nextByte ,cursor :messages [])))
     '("out" (:type "prompt" :id "prompt"))
     '("in" (:type "response" :id "prompt" :command "prompt" :success t))
     (list "in" started))))

(ert-deftest omacs-transcript-window-running-child-pauses-while-hidden-and-resumes-on-redisplay ()
  (let ((fixture (omacs-transcript-windows--running-child-fixture)))
    (unwind-protect
        (save-window-excursion
          (delete-other-windows)
          (omacs-transcript-windows--with-view (buffer session fixture)
            (omacs-session-prompt session "Run the recorded child")
            (should (omacs-test-wait-until
                     (lambda ()
                       (when-let* ((child (omacs-agents--find session "ControlChild")))
                         (eq (omacs-agent-status child) 'running)))))
            (let* ((child (omacs-agents-open session "ControlChild"))
                   (window (get-buffer-window child)))
              (unwind-protect
                  (progn
                    (should window)
                    (should (omacs-test-wait-until
                             (lambda ()
                               (with-current-buffer child
                                 (omacs-transcript-flush)
                                 (string-search "When finished reply only done" (buffer-string))))))
                    (set-window-buffer window (get-buffer-create "*scratch*"))
                    (redisplay t)
                    (let ((count (length (omacs-test-received "get_subagent_messages"))))
                      (should-not (omacs-test-wait-until
                                   (lambda () (> (length (omacs-test-received "get_subagent_messages")) count))
                                   0.65))
                      (set-window-buffer window child)
                      (redisplay t)
                      (should (omacs-test-wait-until
                               (lambda () (> (length (omacs-test-received "get_subagent_messages")) count)))))
                    (should (get-buffer-window buffer)))
                (kill-buffer child)))))
      (delete-file fixture))))

(ert-deftest omacs-transcript-window-side-question-keeps-reader-and-follows-inactive-tail ()
  (save-window-excursion
    (delete-other-windows)
    (omacs-test-with-session (session "selftest-run.jsonl")
      (should (omacs-test-wait-until (lambda () (omacs-test-ready-p session))))
      (let* ((frames (omacs-test-fixture-frames "sessions-run.jsonl" "in"))
             (first (seq-find (lambda (frame) (equal (omacs-get frame "type") "btw_record")) frames))
             (delta (seq-find (lambda (frame) (equal (omacs-get frame "type") "btw_delta")) frames))
             (done (car (last (seq-filter (lambda (frame) (equal (omacs-get frame "type") "btw_record")) frames))))
             (buffer (omacs-agents--popup session :omacs-btw-buffer 'btw #'omacs-btw-mode))
             (reader (split-window-right))
             (follower (split-window reader nil 'below)))
        (unwind-protect
            (progn
              (set-window-buffer reader buffer)
              (set-window-buffer follower buffer)
              (omacs-session--handle-frame session first)
              (with-current-buffer buffer
                (let ((question (save-excursion (goto-char (point-min)) (forward-line 1) (point))))
                  (set-window-start reader question t)
                  (set-window-point reader (1+ question))
                  (set-window-point follower (point-max))
                  (omacs-session--handle-frame session delta)
                  (should (= (window-point reader) (1+ question)))
                  (should (= (window-point follower) (point-max)))
                  (omacs-session--handle-frame session done)
                  (goto-char (point-min))
                  (forward-line 1)
                  (should (= (window-start reader) (point)))
                  (should (= (window-point reader) (1+ (point))))
                  (should (= (window-point follower) (point-max))))))
          (kill-buffer buffer))))))

(defun omacs-transcript-windows--assert-wrap (window first last &optional prefix)
  "Check that FIRST through LAST wraps at words in WINDOW with PREFIX."
  (let ((beg (omacs-transcript-windows--position first))
        (end (omacs-transcript-windows--position last)))
    (goto-char beg)
    (set-window-start window beg t)
    (redisplay t)
    (let ((first-row (posn-at-point beg window))
          (last-row (posn-at-point (+ end (1- (length last))) window))
          (continuation (save-excursion
                          (should (= (vertical-motion 1 window) 1))
                          (point))))
      (should first-row)
      (should last-row)
      (should (< beg continuation end))
      (should (eq (char-before continuation) ?\s))
      (should (< (cdr (posn-x-y first-row)) (cdr (posn-x-y last-row))))
      (should (= (car (posn-x-y first-row))
                 (car (posn-x-y (posn-at-point continuation window)))))
      (when prefix
        (should (equal (get-text-property continuation 'wrap-prefix) prefix))))))

(defun omacs-transcript-windows--check-prose-wrap (truncate wrap)
  "Check the three prose views with TRUNCATE and WRAP as the defaults."
  (let ((old-truncate (default-value 'truncate-lines))
        (old-wrap (default-value 'word-wrap)))
    (unwind-protect
        (progn
          (setq-default truncate-lines truncate word-wrap wrap)
          (save-window-excursion
            (delete-other-windows)
            (omacs-transcript-windows--with-view (buffer session "turn-stream-delta.jsonl")
              (omacs-transcript-windows--complete-prompt session "Reply with 1 through 200")
              (omacs-transcript-flush)
              (let* ((window (selected-window))
                     (chrome (- (window-total-width window) (window-text-width window)))
                     (prompt "No tools. Reply with exactly")
                     (prompt-end "no other text.")
                     (reply "1 2 3 4 5")
                     (reply-end "198 199 200"))
                (split-window window (+ 67 chrome) 'right)
                (should (<= 65 (window-text-width window) 69))
                (omacs-transcript-windows--assert-wrap window prompt prompt-end "▌ ")
                (omacs-transcript-windows--assert-wrap window reply reply-end "  ")
                (with-temp-buffer
                  (omacs-agents--init-view
                   session (omacs-agents--make-view
                            :child (make-omacs-agent :id "Reader" :status 'completed)))
                  (omacs-transcript-draw-messages (current-buffer) (omacs-session-messages session))
                  (omacs-transcript-flush)
                  (switch-to-buffer (current-buffer))
                  (omacs-transcript-windows--assert-wrap window prompt prompt-end "▌ ")
                  (omacs-transcript-windows--assert-wrap window reply reply-end "  "))
                (with-temp-buffer
                  (omacs-btw-mode)
                  (let ((inhibit-read-only t)
                        (turn (make-hash-table :test #'equal)))
                    (puthash "question" (concat prompt " " (make-string 41 ?x) " " prompt-end) turn)
                    (puthash "answer" (mapconcat #'number-to-string (number-sequence 1 200) " ") turn)
                    (omacs-btw--insert-turn turn))
                  (switch-to-buffer (current-buffer))
                  (omacs-transcript-windows--assert-wrap window prompt prompt-end)
                  (omacs-transcript-windows--assert-wrap window reply reply-end))))))
      (setq-default truncate-lines old-truncate word-wrap old-wrap))))

(ert-deftest omacs-transcript-window-wraps-prose-with-emacs-defaults ()
  (omacs-transcript-windows--check-prose-wrap nil nil))

(ert-deftest omacs-transcript-window-wraps-prose-with-doom-defaults ()
  (omacs-transcript-windows--check-prose-wrap t t))

(provide 'omacs-transcript-windows-test)
;;; omacs-transcript-windows-test.el ends here
