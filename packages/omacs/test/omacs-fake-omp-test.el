;;; omacs-fake-omp-test.el --- Exercise the fake omp over stdio  -*- lexical-binding: t; -*-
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

;; Drive fake-omp with a plain pipe client, without loading the omacs package.
;; Entry point: `ert-run-tests-batch-and-exit'.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'json)
(require 'seq)

(defconst omacs-fake-omp-test--program
  (expand-file-name "fake-omp" (file-name-directory (or load-file-name buffer-file-name))))

(defun omacs-fake-omp-test--parse (line)
  (json-parse-string line :null-object :null :false-object :false))

(defun omacs-fake-omp-test--filter (process fragment)
  (with-current-buffer (process-buffer process)
    (goto-char (point-max))
    (insert fragment)
    (goto-char (point-min))
    (while (search-forward "\n" nil t)
      (let ((line (buffer-substring-no-properties (point-min) (1- (point)))))
        (delete-region (point-min) (point))
        (process-put process 'frames (cons (omacs-fake-omp-test--parse line)
                                           (process-get process 'frames)))))))

(cl-defmacro omacs-fake-omp-test--with-process ((process stderr fixture &rest options) &rest body)
  (declare (indent 1) (debug ((symbolp symbolp form &rest form) body)))
  `(let ((process-environment (copy-sequence process-environment))
         (stdout (generate-new-buffer " *fake-omp-test stdout*"))
         (,stderr (generate-new-buffer " *fake-omp-test stderr*"))
         ,process)
     (unwind-protect
         (progn
           (setenv "OMACS_FAKE_FIXTURE" ,fixture)
           (dolist (key '("OMACS_FAKE_FRAME_LIMIT" "OMACS_FAKE_DELAY_SCALE" "OMACS_FAKE_EXIT" "OMACS_FAKE_LOG"))
             (setenv key nil))
           (dolist (pair (list ,@options))
             (setenv (car pair) (cdr pair)))
           (setenv "OMACS_FAKE_EMACS" (expand-file-name invocation-name invocation-directory))
           (setq ,process
                 (make-process :name "fake-omp-test" :connection-type 'pipe
                               :buffer stdout :stderr ,stderr :sentinel #'ignore :noquery t
                               :command (list omacs-fake-omp-test--program "--mode" "rpc-ui" "--model" "test-model")
                               :coding '(utf-8-unix . binary) :filter #'omacs-fake-omp-test--filter))
           (set-process-sentinel (get-buffer-process ,stderr) #'ignore)
           ,@body)
       (when (and ,process (process-live-p ,process))
         (delete-process ,process))
       (kill-buffer stdout)
       (kill-buffer ,stderr))))

(defun omacs-fake-omp-test--send (process &rest frame)
  (process-send-string process (concat (json-serialize frame) "\n")))

(defun omacs-fake-omp-test--wait (process predicate)
  (let ((deadline (+ (float-time) 8)) result)
    (while (and (not (setq result (funcall predicate)))
                (< (float-time) deadline)
                (process-live-p process))
      (accept-process-output process 0.02))
    (or result
        (funcall predicate)
        (ert-fail (format "Timed out waiting for fake-omp (%s)" (process-status process))))))

(defun omacs-fake-omp-test--find (process kind &optional id)
  (seq-find (lambda (frame)
              (and (equal kind (gethash "type" frame))
                   (or (null id) (equal id (gethash "id" frame)))))
            (process-get process 'frames)))

(defun omacs-fake-omp-test--frame (process kind &optional id)
  (omacs-fake-omp-test--wait process (lambda () (omacs-fake-omp-test--find process kind id))))

(defun omacs-fake-omp-test--response-data (process id)
  (let ((frame (omacs-fake-omp-test--frame process "response" id)))
    (should (eq t (gethash "success" frame)))
    (gethash "data" frame)))

(defun omacs-fake-omp-test--stop (process)
  (process-send-eof process)
  (omacs-fake-omp-test--wait process (lambda () (not (process-live-p process))))
  (should (eq 'exit (process-status process)))
  (should (zerop (process-exit-status process))))

(defun omacs-fake-omp-test--log-entries (path)
  (with-temp-buffer
    (let ((coding-system-for-read 'utf-8-unix))
      (insert-file-contents path))
    (mapcar #'omacs-fake-omp-test--parse (split-string (buffer-string) "\n" t))))

(ert-deftest omacs-fake-omp-test-replay-sequencing ()
  (let ((log (make-temp-file "omacs-fake-omp-log" nil nil "{\"previous\":true}\n")))
    (unwind-protect
        (omacs-fake-omp-test--with-process (process stderr "selftest-run.jsonl" (cons "OMACS_FAKE_LOG" log))
          (let ((ready (omacs-fake-omp-test--frame process "ready")))
            (should (seq-contains-p (gethash "supportedProtocolVersions" ready) 2)))
          (omacs-fake-omp-test--send process :type "negotiate_protocol" :id "protocol" :protocolVersion 2)
          (omacs-fake-omp-test--send process :type "set_event_filter" :id "filter" :events :null :messageUpdates "delta")
          (omacs-fake-omp-test--send process :type "set_subagent_subscription" :id "subscription" :level "events")
          (omacs-fake-omp-test--send process :type "get_state" :id "initial-state")
          (omacs-fake-omp-test--send process :type "get_available_commands" :id "commands")
          (should (= 2 (gethash "protocolVersion" (omacs-fake-omp-test--response-data process "protocol"))))
          (should (equal "delta" (gethash "messageUpdates" (omacs-fake-omp-test--response-data process "filter"))))
          (should (equal "events" (gethash "level" (omacs-fake-omp-test--response-data process "subscription"))))
          (let ((initial (omacs-fake-omp-test--response-data process "initial-state")))
            (should (stringp (gethash "sessionId" initial)))
            (should (eq :false (gethash "isStreaming" initial))))
          (should (seq-some (lambda (c) (equal "context" (gethash "name" c)))
                            (gethash "commands" (omacs-fake-omp-test--response-data process "commands"))))
          (should-not (omacs-fake-omp-test--find process "agent_start"))
          (omacs-fake-omp-test--send process :type "set_session_name" :id "rename" :name "café 中文 😀")
          (omacs-fake-omp-test--send process :type "get_state" :id "named-state")
          (should (eq t (gethash "success" (omacs-fake-omp-test--frame process "response" "rename"))))
          (should (equal "café 中文 😀"
                         (gethash "sessionName" (omacs-fake-omp-test--response-data process "named-state"))))
          (omacs-fake-omp-test--send process :type "prompt" :id "test-turn" :message "reply pong")
          (omacs-fake-omp-test--response-data process "test-turn")
          (should (equal "completed" (gethash "status" (omacs-fake-omp-test--frame process "prompt_result" "test-turn"))))
          (let* ((settled (omacs-fake-omp-test--frame process "session_settled"))
                 (frames (reverse (process-get process 'frames))))
            (should (< (cl-position (omacs-fake-omp-test--find process "response" "test-turn") frames)
                       (cl-position (omacs-fake-omp-test--find process "agent_start") frames)
                       (cl-position (omacs-fake-omp-test--find process "prompt_result" "test-turn") frames)
                       (cl-position settled frames)))
            (should-not (seq-some (lambda (frame) (string-prefix-p "probe-" (gethash "id" frame ""))) frames)))
          (omacs-fake-omp-test--send process :type "get_session_stats" :id "stats")
          (let ((stats (omacs-fake-omp-test--response-data process "stats")))
            (should (= 1 (gethash "userMessages" stats)))
            (should (= 1 (gethash "assistantMessages" stats)))
            (should (> (gethash "total" (gethash "tokens" stats)) 0))
            (should (> (gethash "cost" stats) 0)))
          (omacs-fake-omp-test--send process :type "get_messages_page" :id "page-1" :limit 2)
          (let ((page (omacs-fake-omp-test--response-data process "page-1")))
            (should (= 2 (length (gethash "messages" page))))
            (should (= 3 (gethash "totalMessages" page)))
            (omacs-fake-omp-test--send process :type "get_messages_page" :id "page-2" :limit 2 :cursor (gethash "nextCursor" page)))
          (let* ((page (omacs-fake-omp-test--response-data process "page-2"))
                 (messages (gethash "messages" page))
                 (assistant (elt messages 0)))
            (should (= 1 (length messages)))
            (should-not (gethash "nextCursor" page))
            (should (equal "assistant" (gethash "role" assistant)))
            (should (equal "pong" (gethash "text" (elt (gethash "content" assistant) 0)))))
          (omacs-fake-omp-test--stop process)
          (with-current-buffer stderr (should (= 0 (buffer-size))))
          (let ((entries (omacs-fake-omp-test--log-entries log)))
            (should (eq t (gethash "previous" (pop entries))))
            (should (equal ["--mode" "rpc-ui" "--model" "test-model"] (gethash "argv" (pop entries))))
            (should (equal '("protocol" "filter" "subscription" "initial-state" "commands" "rename"
                             "named-state" "test-turn" "stats" "page-1" "page-2")
                           (mapcar (lambda (frame) (gethash "id" frame)) entries)))
            (should (equal "café 中文 😀" (gethash "name" (nth 5 entries))))))
      (delete-file log))))

(ert-deftest omacs-fake-omp-test-chunks-and-megabyte-input ()
  (omacs-fake-omp-test--with-process (process stderr "selftest-run.jsonl" '("OMACS_FAKE_FRAME_LIMIT" . "512"))
    (omacs-fake-omp-test--frame process "ready")
    (omacs-fake-omp-test--send process :type "negotiate_protocol" :id "protocol" :protocolVersion 2)
    (omacs-fake-omp-test--response-data process "protocol")
    (let* ((suffix "é中😀")
           (request (list :type "set_session_name" :id "large" :name suffix))
           (name (concat (make-string (- (expt 2 20) 1 (length (json-serialize request))) ?x) suffix))
           (bytes (concat (json-serialize (plist-put request :name name)) "\n")))
      (should (= (expt 2 20) (length bytes)))
      (process-send-string process bytes)
      (omacs-fake-omp-test--response-data process "large")
      (omacs-fake-omp-test--send process :type "get_state" :id "chunked-state")
      (let* ((first (omacs-fake-omp-test--frame process "rpc_chunk"))
             (id (gethash "chunkId" first))
             (count (gethash "count" first))
             (size (gethash "byteLength" first)))
        (should (equal "rpc-1" id))
        (should (> count 1))
        (omacs-fake-omp-test--wait
         process (lambda () (let ((last (omacs-fake-omp-test--find process "rpc_chunk")))
                              (= (1- count) (gethash "index" last)))))
        (let ((chunks (seq-filter (lambda (f) (equal "rpc_chunk" (gethash "type" f)))
                                  (reverse (process-get process 'frames))))
              parts)
          (should (= count (length chunks)))
          (cl-loop for chunk in chunks for index from 0 do
                   (should (equal id (gethash "chunkId" chunk)))
                   (should (= index (gethash "index" chunk)))
                   (should (= count (gethash "count" chunk)))
                   (should (= size (gethash "byteLength" chunk)))
                   (let ((part (base64-decode-string (gethash "data" chunk))))
                     (when (< index (1- count)) (should (= (* 256 1024) (length part))))
                     (push part parts)))
          (let* ((payload (apply #'concat (nreverse parts)))
                 (frame (omacs-fake-omp-test--parse (decode-coding-string payload 'utf-8-unix))))
            (should (= size (length payload)))
            (should (equal "chunked-state" (gethash "id" frame)))
            (should (equal name (gethash "sessionName" (gethash "data" frame))))))))
    (omacs-fake-omp-test--stop process)))

(ert-deftest omacs-fake-omp-test-process-death ()
  (omacs-fake-omp-test--with-process (process stderr "selftest-run.jsonl" '("OMACS_FAKE_EXIT" . "agent_start:37"))
    (omacs-fake-omp-test--frame process "ready")
    (omacs-fake-omp-test--send process :type "prompt" :id "dying-request" :message "test")
    (omacs-fake-omp-test--wait process (lambda () (not (process-live-p process))))
    (should (eq 'exit (process-status process)))
    (should (= 37 (process-exit-status process)))
    (should (omacs-fake-omp-test--find process "response" "dying-request"))
    (should-not (omacs-fake-omp-test--find process "agent_start"))
    (should-not (omacs-fake-omp-test--find process "prompt_result" "dying-request"))
    (with-current-buffer stderr
      (should (string-match-p "simulated process death at agent_start (exit 37)" (buffer-string))))))

(ert-deftest omacs-fake-omp-test-state-after-model-change ()
  (omacs-fake-omp-test--with-process (process stderr "prompt-lifecycle-main.jsonl")
    (omacs-fake-omp-test--frame process "ready")
    (omacs-fake-omp-test--send process :type "get_state" :id "before-model")
    (should (equal "gpt-6.1-sol"
                   (gethash "id" (gethash "model" (omacs-fake-omp-test--response-data process "before-model")))))
    (omacs-fake-omp-test--send process :type "set_model" :id "initial-model"
                             :provider "openai-codex" :modelId "gpt-6.1-sol")
    (omacs-fake-omp-test--send process :type "set_thinking_level" :id "thinking-1" :level "low")
    (omacs-fake-omp-test--send process :type "cycle_thinking_level" :id "thinking-2")
    (omacs-fake-omp-test--send process :type "set_thinking_level" :id "thinking-3" :level "low")
    (omacs-fake-omp-test--send process :type "cycle_model" :id "cycle-model")
    (omacs-fake-omp-test--frame process "model_changed")
    (omacs-fake-omp-test--send process :type "get_state" :id "after-model")
    (let ((state (omacs-fake-omp-test--response-data process "after-model")))
      (should (equal "gpt-6.2-sol" (gethash "id" (gethash "model" state))))
      (should (equal "low" (gethash "thinkingLevel" state))))
    (omacs-fake-omp-test--stop process)))

(ert-deftest omacs-fake-omp-test-persistence-notice-follows-rename ()
  (omacs-fake-omp-test--with-process (process stderr "sessions-contender.jsonl")
    (omacs-fake-omp-test--frame process "ready")
    (omacs-fake-omp-test--send process :type "get_state" :id "before-rename")
    (let ((before (omacs-fake-omp-test--response-data process "before-rename")))
      (should (equal "Lease owner" (gethash "sessionName" before)))
      (should-not (omacs-fake-omp-test--find process "notice"))
      (omacs-fake-omp-test--send process :type "set_session_name" :id "trigger" :name "Forké")
      (let ((notice (omacs-fake-omp-test--frame process "notice")))
        (should (string-match-p "now saves to" (gethash "message" notice))))
      (omacs-fake-omp-test--response-data process "trigger")
      (omacs-fake-omp-test--send process :type "get_state" :id "after-rename")
      (let ((after (omacs-fake-omp-test--response-data process "after-rename")))
        (should-not (equal (gethash "sessionId" before) (gethash "sessionId" after)))
        (should-not (equal (gethash "sessionFile" before) (gethash "sessionFile" after)))
        (should (equal "Forké" (gethash "sessionName" after)))))
    (omacs-fake-omp-test--stop process)))

(ert-deftest omacs-fake-omp-test-form-gate-allows-inspection ()
  (omacs-fake-omp-test--with-process (process stderr "host-ui-forms.jsonl")
    (omacs-fake-omp-test--frame process "ready")
    (omacs-fake-omp-test--send process :type "prompt" :id "form-turn" :message "Ask a question")
    (let ((form (omacs-fake-omp-test--wait
                 process
                 (lambda ()
                   (seq-find (lambda (f) (equal "form" (gethash "method" f)))
                             (process-get process 'frames))))))
      (omacs-fake-omp-test--send process :type "get_state" :id "waiting-state")
      (should (eq t (gethash "isStreaming" (omacs-fake-omp-test--response-data process "waiting-state"))))
      (omacs-fake-omp-test--send process :type "get_messages_page" :id "too-early")
      (let ((reply (omacs-fake-omp-test--frame process "response" "too-early")))
        (should (equal "session_busy" (gethash "code" reply))))
      (should-not (omacs-fake-omp-test--find process "prompt_result" "form-turn"))
      (omacs-fake-omp-test--send process :type "extension_ui_response" :id (gethash "id" form)
                               :data (make-hash-table :test #'equal)))
    (should (equal "completed" (gethash "status" (omacs-fake-omp-test--frame process "prompt_result" "form-turn"))))
    (omacs-fake-omp-test--stop process)))

(ert-deftest omacs-fake-omp-test-delay-scale-does-not-replay-early ()
  (omacs-fake-omp-test--with-process (process stderr "selftest-run.jsonl"
                                             '("OMACS_FAKE_DELAY_SCALE" . "0.10"))
    (omacs-fake-omp-test--frame process "ready")
    (let ((start (float-time)))
      (omacs-fake-omp-test--send process :type "prompt" :id "paced" :message "Pong")
      (omacs-fake-omp-test--frame process "prompt_result" "paced")
      ;; This capture has about 4.8 seconds between sending the prompt and
      ;; the result, even without the preceding driver wait.
      (should (> (- (float-time) start) 0.30)))
    (omacs-fake-omp-test--stop process)))

(provide 'omacs-fake-omp-test)

;;; omacs-fake-omp-test.el ends here
