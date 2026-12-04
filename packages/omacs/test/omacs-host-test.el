;;; omacs-host-test.el --- Editor bridge replay tests  -*- lexical-binding: t; -*-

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

;; Verify the registered bridge and the results that omp receives for
;; requests from the recorded host-ui sessions.

;;; Code:

(require 'ert)
(require 'flymake)
(require 'omacs-test)
(require 'seq)
(require 'omacs-host)

(defun omacs-host-test--barrier (session)
  (let (answered)
    (omacs-session-request session "get_state" nil :then (lambda (&rest _) (setq answered t)))
    (should (omacs-test-wait-until (lambda () answered)))))

(defun omacs-host-test--ready (session)
  (should (omacs-test-wait-until (lambda () (omacs-test-ready-p session))))
  (omacs-host-test--barrier session))

(defun omacs-host-test--registration (count)
  (let ((tools (omacs-test-received "set_host_tools"))
        (schemes (omacs-test-received "set_host_uri_schemes")))
    (should (= (length tools) count))
    (should (= (length schemes) count))
    (dolist (frame tools)
      (let ((definitions (omacs-get frame "tools")))
        (should (equal (mapcar (lambda (tool) (omacs-get tool "name")) definitions)
                       '("emacs_diagnostics" "emacs_buffers" "emacs_selection")))
        (dolist (tool (append definitions nil))
          (should (equal (omacs-get tool "parameters" "type") "object"))
          (should (equal (gethash "loadMode" tool "discoverable") "discoverable")))
        (should (equal (omacs-get definitions 0 "parameters" "properties" "path" "type")
                       "string"))))
    (dolist (frame schemes)
      (should (= (length (omacs-get frame "schemes")) 1))
      (let ((scheme (omacs-get frame "schemes" 0)))
        (should (equal (omacs-get scheme "scheme") "emacs"))
        (should-not (gethash "writable" scheme t))))))

(ert-deftest omacs-host-registers-for-every-process ()
  (omacs-test-with-session (session "sessions-owner.jsonl")
    (omacs-host-test--ready session)
    (omacs-host-test--registration 1)
    (should (omacs-session-file session))
    (omacs-session-stop session)
    (should (omacs-test-wait-until (lambda () (eq (omacs-session-activity session) 'stopped))))
    (omacs-session-restart session)
    (omacs-host-test--ready session)
    (omacs-host-test--registration 2)))

(ert-deftest omacs-host-disabled-never-registers ()
  (let ((omacs-host-enabled nil))
    (omacs-test-with-session (session "host-ui-cached.jsonl")
      (omacs-host-test--ready session)
      (omacs-host-test--registration 0)
      (should-not (omacs-host-buffer-url (current-buffer))))))

(ert-deftest omacs-host-registers-only-tools-that-accept-a-session ()
  (let ((omacs-host--tools (copy-alist omacs-host--tools))
        (omacs-host-enabled nil))
    (omacs-host-register-tool
     '(:name "emacs_module" :description "Old definition" :parameters (:type "object"))
     #'ignore #'always)
    (omacs-host-register-tool
     '(:name "emacs_module" :description "Current definition" :parameters (:type "object")
       :loadMode "essential" :label "Module" :hidden t)
     #'ignore (lambda (session) (omacs-session-get session :test-tool-accepted)))
    (dolist (accepted '(nil t))
      (let ((omacs-session-launch-functions
             (list (lambda (session args)
                     (omacs-session-put session :test-tool-accepted accepted)
                     args))))
        (omacs-test-with-session (session "sessions-owner.jsonl")
          (omacs-host-test--ready session)
          (let ((frames (omacs-test-received "set_host_tools")))
            (if accepted
                (should (= 1 (length frames)))
              (should-not frames)))
          (omacs-session-put session :test-tool-accepted (not accepted))
          (should (omacs-host-refresh-tools session))
          (omacs-host-test--barrier session)
          (let* ((frames (omacs-test-received "set_host_tools"))
                 (definitions (omacs-get (car frames) "tools"))
                 (tool (aref definitions 0)))
            (should (= 1 (length definitions)))
            (should (equal (omacs-get tool "name") "emacs_module"))
            (should (equal (omacs-get tool "description") "Current definition"))
            (should (equal (omacs-get tool "loadMode") "essential"))
            (should (equal (omacs-get tool "label") "Module"))
            (should (eq (omacs-get tool "hidden") t))
            (if accepted
                (progn
                  (should (= 2 (length frames)))
                  (should (equal (omacs-get (cadr frames) "tools") [])))
              (should (= 1 (length frames)))))
          (should-not (omacs-test-received "set_host_uri_schemes")))))))

(ert-deftest omacs-host-dispatches-and-rechecks-registered-tools ()
  (let ((omacs-host--tools (copy-alist omacs-host--tools))
        (omacs-host-enabled nil)
        calls)
    (omacs-host-register-tool
     '(:name "emacs_module" :description "Test tool" :parameters (:type "object"))
     (lambda (session arguments)
       (push session calls)
       (pcase (omacs-get arguments "format")
         ("text" "Plain text: café")
         ("json" '(:answer "café" :flag :false))
         (_ (user-error "Module refused this call"))))
     (lambda (session) (omacs-session-get session :test-tool-accepted)))
    (omacs-test-with-session (session "sessions-owner.jsonl")
      (omacs-host-test--ready session)
      (omacs-session-put session :test-tool-accepted t)
      (omacs-host-refresh-tools session)
      (cl-labels ((call (id name format)
                    (omacs-session--receive
                     session
                     (json-parse-string
                      (json-serialize (list :type "host_tool_call" :id id :toolName name
                                            :arguments (list :format format)))))
                    (should
                     (omacs-test-wait-until
                      (lambda ()
                        (seq-find (lambda (frame) (equal (omacs-get frame "id") id))
                                  (omacs-test-received "host_tool_result")))))))
        (let ((result (call "plain" "emacs_module" "text")))
          (should-not (omacs-get result "isError"))
          (should (equal (omacs-get result "result" "content" 0 "text") "Plain text: café")))
        (call "json" "emacs_module" "json")
        (should (equal (omacs-get (omacs-host-test--tool-result "json") "answer") "café"))
        (call "refused" "emacs_module" "refuse")
        (should (equal (omacs-host-test--tool-result "refused" t) "Module refused this call"))
        (omacs-session-put session :test-tool-accepted nil)
        (call "revoked" "emacs_module" "text")
        (should (string-search "not enabled" (omacs-host-test--tool-result "revoked" t)))
        (call "builtin" "emacs_selection" "text")
        (should (string-search "not enabled" (omacs-host-test--tool-result "builtin" t)))
        (call "unknown" "emacs_unknown" "text")
        (should (string-search "Unknown Emacs host tool" (omacs-host-test--tool-result "unknown" t)))
        (should (equal calls (list session session session)))))))

(defun omacs-host-test--fixture-entries (fixture)
  (with-temp-buffer
    (insert-file-contents (expand-file-name fixture omacs-test-fixture-directory))
    (let (entries)
      (while (not (eobp))
        (push (json-parse-buffer :null-object :null :false-object :false) entries)
        (forward-line 1))
      (nreverse entries))))

(cl-defmacro omacs-host-test--with-capture ((file fixture transform) &rest body)
  "Run BODY with FILE derived from FIXTURE using TRANSFORM on each entry."
  (declare (indent 1))
  (let ((map-entry (make-symbol "map-entry")))
    `(let ((,file (make-temp-file "omacs-host-replay-" nil ".jsonl"))
           (,map-entry ,transform))
       (unwind-protect
           (progn
             (with-temp-file ,file
               (dolist (record (omacs-host-test--fixture-entries ,fixture))
                 (dolist (entry (funcall ,map-entry record))
                   (insert (decode-coding-string
                            (json-serialize entry :null-object :null :false-object :false) 'utf-8)
                           "\n"))))
             ,@body)
         (delete-file ,file)))))

(defun omacs-host-test--tool-entry (record id name &optional path)
  (let* ((entry (copy-hash-table record))
         (frame (copy-hash-table (omacs-get record "frame")))
         (arguments (make-hash-table :test #'equal)))
    (when path (puthash "path" path arguments))
    (puthash "frame" frame entry)
    (puthash "id" id frame)
    (puthash "toolName" name frame)
    (puthash "arguments" arguments frame)
    entry))

(defun omacs-host-test--gate (record type id)
  (let ((entry (copy-hash-table record))
        (frame (make-hash-table :test #'equal)))
    (puthash "type" type frame)
    (puthash "id" id frame)
    (puthash "frame" frame entry)
    entry))

(defun omacs-host-test--tool-replay (record url)
  (let* ((frame (omacs-get record "frame"))
         (type (omacs-get frame "type"))
         (id (omacs-get frame "id")))
    (cond
     ;; The recording already puts the essential callback before its start.
     ;; Insert more callbacks and gates here to make it a concurrent batch.
     ((equal (omacs-get frame "toolName") "host_essential")
      (if (equal type "host_tool_call")
          (list (omacs-host-test--tool-entry record id "emacs_buffers")
                (omacs-host-test--tool-entry record "diagnostics-all" "emacs_diagnostics")
                (omacs-host-test--tool-entry record "diagnostics-file" "emacs_diagnostics" "probe.txt")
                (omacs-host-test--tool-entry record "diagnostics-outside" "emacs_diagnostics" "../outside.txt")
                (omacs-host-test--tool-entry record "selection-region" "emacs_selection"))
        (list record)))
     ((and (equal type "host_tool_result") (equal id "15dda0e3515e19a4"))
      (cons record (mapcar (lambda (callback-id)
                            (omacs-host-test--gate record "host_tool_result" callback-id))
                          '("diagnostics-all" "diagnostics-file" "diagnostics-outside" "selection-region"))))
     ((equal type "host_tool_call")
      (list (omacs-host-test--tool-entry record id "emacs_selection")))
     ((equal type "host_uri_request")
      (puthash "url" url frame)
      (list record))
     (t (list record)))))

(defun omacs-host-test--visit (path text)
  (with-temp-file path (insert text))
  (find-file-noselect path))

(defun omacs-host-test--flymake (report &rest _)
  (save-excursion
    (goto-char (point-min))
    (forward-line 1)
    (funcall report (list (flymake-make-diagnostic (current-buffer) (point) (1+ (point))
                                                 :warning "A real Flymake warning: café")))))

;; This fixture checker only reports a fixed diagnostic; it runs no code
;; or executable from the scratch files.
(put 'omacs-host-test--flymake 'flymake-always-safe t)

(defun omacs-host-test--enable-checker (buffer)
  (with-current-buffer buffer
    (setq-local flymake-diagnostic-functions '(omacs-host-test--flymake))
    (flymake-mode 1)
    (flymake-start nil t)
    (should (flymake-diagnostics))))

(defun omacs-host-test--submit (session text)
  (let ((ticket (omacs-session-prompt session text)))
    (should (omacs-test-wait-until (lambda () (eq (omacs-ticket-state ticket) 'completed))))
    (should (omacs-test-wait-until (lambda () (omacs-session-idle-p session))))))

(defun omacs-host-test--tool-result (id &optional failure)
  (let* ((frames (omacs-test-received "host_tool_result"))
         (result (seq-find (lambda (frame) (equal (omacs-get frame "id") id)) frames))
         (text (omacs-get result "result" "content" 0 "text")))
    (should (eq (omacs-get result "isError") failure))
    (should (stringp text))
    (if failure text (json-parse-string text :null-object nil :false-object nil))))

(ert-deftest omacs-host-tools-and-unsaved-buffer-through-replay ()
  (omacs-test-with-replay ("host-ui-host.jsonl")
    (let* ((path (expand-file-name "probe.txt"))
           (another-path (expand-file-name "other.txt"))
           (buffer (omacs-host-test--visit path "one\ntwo\nthree\n"))
           (another (omacs-host-test--visit another-path "x\ny\nz\n"))
           (outside (omacs-host-test--visit (expand-file-name "../outside.txt") "outside\nprivate\n"))
           (composer (generate-new-buffer " *omacs-host-test-composer*"))
           (transient-mark-mode t)
           (omacs-session--frame-handlers (copy-hash-table omacs-session--frame-handlers)))
      (unwind-protect
          (save-window-excursion
            (delete-other-windows)
            (switch-to-buffer buffer)
            (omacs-host-test--enable-checker buffer)
            (omacs-host-test--enable-checker another)
            (omacs-host-test--enable-checker outside)
            (rename-buffer "host né w/%?#" t)
            (goto-char (point-max))
            (insert "unsaved\n")
            (goto-char (point-min))
            (forward-line 1)
            (push-mark (+ (point) 3) t t)
            (let ((code-window (selected-window))
                  (conversation-window (split-window-below))
                  (url (omacs-host-buffer-url buffer))
                  (observed-before-start nil))
              (with-current-buffer composer (setq omacs-buffer-kind 'composer))
              (set-window-buffer conversation-window composer)
              (select-window conversation-window)
              (should (string-match-p "%C3%A9%20w%2F%25%3F%23" url))
              (omacs-session-add-frame-handler
               "tool_execution_start"
               (lambda (_session frame)
                 (when (equal (omacs-get frame "toolName") "host_essential")
                   (setq observed-before-start (length (omacs-test-received "host_tool_result")))))
               10)
              (omacs-host-test--with-capture
                  (fixture "host-ui-host.jsonl" (lambda (entry) (omacs-host-test--tool-replay entry url)))
                (setenv "OMACS_FAKE_FIXTURE" fixture)
                (let ((session (omacs-session-start omacs-test-project-directory)))
                  (omacs-host-test--ready session)
                  (omacs-host-test--submit session "Read the Emacs editor context.")
                  (should (= observed-before-start 5))
                  (let* ((rows (omacs-host-test--tool-result "15dda0e3515e19a4"))
                         (row (seq-find (lambda (item) (equal (omacs-get item "path") path)) rows))
                         (hidden (seq-find (lambda (item) (equal (omacs-get item "path") another-path)) rows)))
                    (should (= (length rows) 2))
                    (should (omacs-get row "modified"))
                    (should (= (omacs-get row "visibleLines" "startLine") 1))
                    (should (>= (omacs-get row "visibleLines" "endLine") 2))
                    (should (hash-table-p hidden))
                    (should-not (omacs-get hidden "modified"))
                    (should-not (omacs-get hidden "visibleLines")))
                  (let ((rows (omacs-host-test--tool-result "diagnostics-all")))
                    (should (= (length rows) 2))
                    (should (member path (mapcar (lambda (row) (omacs-get row "path")) rows)))
                    (should (member another-path (mapcar (lambda (row) (omacs-get row "path")) rows))))
                  (let ((rows (omacs-host-test--tool-result "diagnostics-file")))
                    (should (= (length rows) 1))
                    (should (equal (omacs-get rows 0 "path") path))
                    (should (= (omacs-get rows 0 "line") 2))
                    (should (equal (omacs-get rows 0 "message") "A real Flymake warning: café")))
                  (should (string-match-p "not in this project" (omacs-host-test--tool-result "diagnostics-outside" t)))
                  (let ((selection (omacs-host-test--tool-result "selection-region")))
                    (should (equal (omacs-get selection "path") path))
                    (should (= (omacs-get selection "startLine") 2))
                    (should (equal (omacs-get selection "text") "two")))
                  (with-selected-window code-window
                    (deactivate-mark)
                    (forward-line 1)
                    (forward-char 1))
                  (omacs-host-test--submit session "Read the line at point.")
                  (let ((selection (omacs-host-test--tool-result "15dda0e7b11e19a6")))
                    (should (= (omacs-get selection "startLine") 3))
                    (should (equal (omacs-get selection "text") "three")))
                  (with-current-buffer buffer
                    (narrow-to-region (point-min) (+ (point-min) 3)))
                  (with-current-buffer buffer
                    (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t)))
                      (omacs-add-buffer)))
                  (omacs-host-test--submit session (format "Read shared buffer `%s`." url))
                  (let ((result (car (omacs-test-received "host_uri_result"))))
                    (should (equal (omacs-get result "id") "15dda0ea591e19a8"))
                    (should (equal (omacs-get result "contentType") "text/plain"))
                    (should (equal (omacs-get result "content") "one\ntwo\nthree\nunsaved\n")))
                  (omacs-host-test--submit session "The recorded write must not modify our buffer.")
                  (let ((result (cadr (omacs-test-received "host_uri_result"))))
                    (should (equal (omacs-get result "id") "15dda0ee2c9e19aa"))
                    (should (omacs-get result "isError"))
                    (should (string-match-p "read-only" (omacs-get result "error"))))
                  (with-current-buffer buffer
                    (widen)
                    (should (equal (buffer-string) "one\ntwo\nthree\nunsaved\n")))))))
        (mapc #'kill-buffer (list buffer another outside composer))))))

(ert-deftest omacs-host-uri-missing-or-not-shared ()
  (dolist (existing '(nil t))
    (omacs-test-with-session (session "host-ui-uri-error.jsonl")
      (let ((buffer (and existing (generate-new-buffer "missing"))))
        (unwind-protect
            (progn
              (when buffer
                (with-current-buffer buffer (insert "Text the agent must not receive")))
              (omacs-host-test--ready session)
              ;; Even an exact URL in an admitted prompt does not grant access.
              (omacs-host-test--submit session "Read emacs://buffer/missing")
              (let ((result (car (omacs-test-received "host_uri_result"))))
                (should (equal (omacs-get result "id") "15dda179c499ee6e"))
                (should (omacs-get result "isError"))
                (should (string-match-p "omacs-add-buffer" (omacs-get result "error")))
                (should-not (omacs-get result "content"))))
          (when buffer (kill-buffer buffer)))))))

(ert-deftest omacs-host-grant-survives-recorded-persistence-fork ()
  (let* ((buffer (generate-new-buffer "shared scope"))
         (url (omacs-host-buffer-url buffer)))
    (unwind-protect
        (omacs-host-test--with-capture
            (fixture "sessions-contender.jsonl"
                     (lambda (entry)
                       (let ((frame (omacs-get entry "frame"))
                             (time (omacs-get entry "t")))
                         (cond
                          ((not (equal (omacs-get frame "id") "probe-4")) (list entry))
                          ((equal (omacs-get entry "dir") "out")
                           (puthash "gate" t entry)
                           (list entry))
                          (t
                           (list entry
                                 (list :t time :dir "in" :frame
                                       (list :type "host_uri_request" :id "after-fork" :operation "read"
                                             :url url))
                                 (list :t time :dir "out" :frame
                                       '(:type "host_uri_result" :id "after-fork"))))))))
          (with-current-buffer buffer (insert "Unsaved text after a persistence fork"))
          (omacs-test-with-session (session fixture)
            (omacs-host-test--ready session)
            (let ((before (omacs-session-id session)))
              (should (equal (omacs-host-grant-buffer session buffer) url))
              (omacs-session-request session "set_session_name" '(:name "Fork persistence"))
              (should (omacs-test-wait-until (lambda () (omacs-test-received "host_uri_result"))))
              (should-not (equal before (omacs-session-id session)))
              (should (equal (omacs-get (car (omacs-test-received "host_uri_result")) "content")
                             "Unsaved text after a persistence fork")))))
      (kill-buffer buffer))))

(ert-deftest omacs-host-new-conversation-cannot-read-previous-grant ()
  (let* ((buffer (generate-new-buffer "previous conversation"))
         (url (omacs-host-buffer-url buffer))
         (fixture (omacs-test-synthetic-fixture
                   '("out" (:type "new_session" :id "switch"))
                   '("in" (:type "response" :id "switch" :command "new_session" :success t
                           :data (:cancelled :false)))
                   `("in" (:type "host_uri_request" :id "after-switch" :operation "read" :url ,url))
                   '("out" (:type "host_uri_result" :id "after-switch")))))
    (unwind-protect
        (omacs-test-with-session (session fixture)
          (with-current-buffer buffer (insert "Must stay private in the next conversation"))
          (omacs-host-test--ready session)
          (omacs-host-grant-buffer session buffer)
          (omacs-session-request session "new_session")
          (let ((held (omacs-session-prompt session (format "Open %s" url)
                                           :before-send
                                           (lambda () (omacs-host-buffer-granted-p session buffer)))))
            (should (eq (omacs-ticket-state held) 'held))
            (should (omacs-test-wait-until
                     (lambda () (and (eq (omacs-ticket-state held) 'aborted)
                                     (omacs-test-received "host_uri_result")))))
            (let ((reply (car (omacs-test-received "host_uri_result"))))
              (should (omacs-get reply "isError"))
              (should-not (omacs-get reply "content")))
            (should-not (omacs-test-received "prompt"))))
      (kill-buffer buffer)
      (delete-file fixture))))

(ert-deftest omacs-host-session-info-id-change-revokes-grants-before-host-read ()
  (let* ((buffer (generate-new-buffer "previous id"))
         (url (omacs-host-buffer-url buffer))
         (fixture (omacs-test-synthetic-fixture
                   '("out" (:type "get_state" :id "startup") t)
                   '("in" (:type "response" :id "startup" :command "get_state" :success t
                           :data (:sessionId "old" :isSettled t)))
                   '("out" (:type "get_state" :id "refresh") t)
                   '("in" (:type "session_info_update" :sessionId "other" :title "New conversation"))
                   `("in" (:type "host_uri_request" :id "after-id-change" :operation "read" :url ,url))
                   '("out" (:type "host_uri_result" :id "after-id-change"))
                   '("in" (:type "response" :id "refresh" :command "get_state" :success t
                           :data (:sessionId "other" :isSettled t))))))
    (unwind-protect
        (omacs-test-with-session (session fixture)
          (with-current-buffer buffer (insert "Must stay private after an unsolicited id change"))
          (should (omacs-test-wait-until (lambda () (omacs-test-ready-p session))))
          (should (equal (omacs-session-id session) "old"))
          (should (omacs-host-grant-buffer session buffer))
          (omacs-session-resync session 'refresh)
          (should (omacs-test-wait-until (lambda () (omacs-test-received "host_uri_result"))))
          (should (equal (omacs-session-id session) "other"))
          (let ((reply (car (omacs-test-received "host_uri_result"))))
            (should (omacs-get reply "isError"))
            (should-not (omacs-get reply "content"))))
      (kill-buffer buffer)
      (delete-file fixture))))

(defun omacs-host-test--last-edge-turn ()
  (let ((prompts 0))
    (lambda (entry)
      (let ((frame (omacs-get entry "frame"))
            (direction (omacs-get entry "dir")))
        (when (and (equal direction "out") (equal (omacs-get frame "type") "prompt"))
          (cl-incf prompts))
        (unless (< 0 prompts 3) (list entry))))))

(defun omacs-host-test--cancelled (fixture request-type cancel-type result-type &optional approve)
  (let ((omacs-session--frame-handlers (copy-hash-table omacs-session--frame-handlers))
        (schedule (symbol-function 'run-at-time))
        invoke cancelled)
    ;; Hold the real work until after the recorded abort so the test does not
    ;; race the stand-in for omp.  Exercise any late completion as well.
    (cl-letf (((symbol-function 'run-at-time)
               (lambda (time repeat function &rest arguments)
                 (if (eq function #'omacs-host--complete)
                     (progn
                       (setq invoke (lambda () (apply function arguments)))
                       (apply schedule 60 repeat function arguments))
                   (apply schedule time repeat function arguments)))))
      (when approve
        (omacs-session-add-frame-handler
         "extension_ui_request"
         (lambda (session frame)
           (when (equal (omacs-get frame "method") "select")
             (omacs-session-send session (list :type "extension_ui_response" :id (omacs-get frame "id")
                                               :value "Approve"))))
         10))
      (omacs-session-add-frame-handler request-type (lambda (session _) (omacs-session-request session "abort")) 10)
      (omacs-session-add-frame-handler cancel-type (lambda (&rest _) (setq cancelled t)) 10)
      (omacs-test-with-session (session fixture)
        (omacs-host-test--ready session)
        (omacs-session-prompt session "Abort the editor request while it is pending.")
        (should (omacs-test-wait-until (lambda () cancelled)))
        (funcall invoke)
        (omacs-host-test--barrier session)
        (should-not (omacs-test-received result-type))))))

(ert-deftest omacs-host-cancels-a-pending-tool ()
  (omacs-host-test--with-capture (fixture "host-ui-host-edges.jsonl" (omacs-host-test--last-edge-turn))
    (omacs-host-test--cancelled fixture "host_tool_call" "host_tool_cancel" "host_tool_result" t)))

(ert-deftest omacs-host-cancels-a-pending-uri ()
  (omacs-host-test--cancelled "host-ui-uri-cancel.jsonl" "host_uri_request" "host_uri_cancel" "host_uri_result"))

(provide 'omacs-host-test)
;;; omacs-host-test.el ends here
