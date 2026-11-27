;;; omacs-dialog-test.el --- Integration tests for omp dialogs  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Antoine Tremblay
;; SPDX-License-Identifier: GPL-3.0-or-later

;; This file is free software: you can redistribute it and/or modify it
;; under the terms of the GNU General Public License as published by the
;; Free Software Foundation, either version 3 of the License, or (at your
;; option) any later version.
;;
;; This file is distributed in the hope that it will be useful, but WITHOUT
;; ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or
;; FITNESS FOR A PARTICULAR PURPOSE.  See the GNU General Public License
;; for more details.
;; You should have received a copy of the GNU General Public License
;; along with this file.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Replay extension dialogs and inspect what the host displayed and answered.

;;; Code:

(require 'omacs)
(require 'omacs-dialog)
(require 'omacs-test)

(defun omacs-dialog-test--frames (fixture direction type)
  (seq-filter (lambda (frame) (equal (gethash "type" frame) type))
              (omacs-test-fixture-frames fixture direction)))

(defun omacs-dialog-test--request (fixture method &optional index)
  (nth (or index 0)
       (seq-filter (lambda (frame) (equal method (gethash "method" frame)))
                   (omacs-dialog-test--frames fixture "in" "extension_ui_request"))))

(defun omacs-dialog-test--wait (session &optional count)
  (should (omacs-test-wait-until
           (lambda () (= (or count 1) (length (omacs-dialog-requests session)))))))

(defun omacs-dialog-test--ready (session)
  (should (omacs-test-wait-until (lambda () (omacs-test-ready-p session)))))

(defun omacs-dialog-test--settled (session ticket &optional state)
  (should (omacs-test-wait-until (lambda () (eq (omacs-ticket-state ticket) (or state 'completed)))))
  (should (omacs-test-wait-until (lambda () (eq (omacs-session-activity session) 'idle)))))

(defun omacs-dialog-test--text (buffer)
  (omacs-transcript-flush buffer)
  (with-current-buffer buffer (buffer-substring-no-properties (point-min) (point-max))))

(defun omacs-dialog-test--button (buffer label)
  (omacs-transcript-flush buffer)
  (with-current-buffer buffer
    (save-excursion
      (goto-char (point-min))
      (catch 'found
        (while (search-forward label nil t)
          (when-let* ((button (button-at (- (point) (length label)))))
            (throw 'found button)))))))

(defun omacs-dialog-test--press (buffer label)
  (with-current-buffer buffer
    (button-activate (should (omacs-dialog-test--button buffer label)))))

(defun omacs-dialog-test--replies (expected)
  (should (omacs-test-wait-until
           (lambda () (>= (length (omacs-test-received "extension_ui_response")) (length expected)))))
  (let ((serialize (lambda (frame) (json-serialize frame :false-object nil))))
    (should (equal (mapcar serialize (omacs-test-received "extension_ui_response"))
                   (mapcar serialize expected)))))

(defun omacs-dialog-test--object (plist)
  (json-parse-string (json-serialize plist :false-object :false) :false-object nil))

(defun omacs-dialog-test--response (request &rest fields)
  (omacs-dialog-test--object
   (cl-list* :type "extension_ui_response" :id (gethash "id" request) fields)))

(defun omacs-dialog-test--copy (frame &rest pairs)
  (let ((copy (copy-hash-table frame)))
    (while pairs
      (puthash (pop pairs) (pop pairs) copy))
    copy))

(cl-defmacro omacs-dialog-test--with-script ((fixture entries) &rest body)
  (declare (indent 1))
  `(let ((,fixture (make-temp-file "omacs-dialog-script" nil ".jsonl")))
     (unwind-protect
         (progn
           (let ((coding-system-for-write 'utf-8-unix))
             (with-temp-file ,fixture
               (let ((startup
                      (list (cons "in" (car (omacs-dialog-test--frames "selftest-run.jsonl" "in" "ready")))
                            (cons "out" '(:type "abort" :id "start-script"))
                            (cons "in" '(:type "response" :command "abort" :id "start-script" :success t)))))
                 (dolist (entry (append startup ,entries))
                   (insert (decode-coding-string
                            (json-serialize (list :t 0 :dir (car entry) :frame (cdr entry))) 'utf-8)
                           "\n")))))
           ,@body)
       (delete-file ,fixture))))

(defun omacs-dialog-test--release-script (session)
  (omacs-dialog-test--ready session)
  (omacs-session-request session "abort"))

(ert-deftest omacs-dialog-approval-replay-sends-exact-labels ()
  (let* ((fixture "host-ui-approvals-rpc-ui.jsonl")
         (prompts (omacs-dialog-test--frames fixture "out" "prompt"))
         (expected (omacs-dialog-test--frames fixture "out" "extension_ui_response")))
    (omacs-test-with-session (session fixture)
      (omacs-dialog-test--ready session)
      (let ((buffer (omacs-transcript-buffer session t))
            (replies expected))
        (unwind-protect
            (cl-loop for prompt in prompts for index from 0 do
                     (let ((ticket (omacs-session-prompt session (gethash "message" prompt))))
                       (unless (= index 1)
                         (omacs-dialog-test--wait session)
                         (let* ((request (car (omacs-dialog-requests session)))
                                (call (seq-find (lambda (call) (eq request (omacs-tool-call-request call)))
                                                (omacs-session-tool-calls session)))
                                (label (gethash "value" (pop replies))))
                           (should call)
                           (should (string-match-p (regexp-quote (format "Allow tool: %s" (omacs-tool-call-name call)))
                                                   (omacs-dialog-test--text buffer)))
                           (with-current-buffer buffer
                             (if (equal label "Approve") (omacs-approve) (omacs-deny)))))
                       (omacs-dialog-test--settled session ticket)))
          (kill-buffer buffer)))
      (omacs-dialog-test--replies expected)
      (should-not (omacs-dialog-requests session)))))

(ert-deftest omacs-dialog-edit-approval-shows-preview-before-approval ()
  (let* ((fixture "host-ui-edit-valid-rpc-ui.jsonl")
         (expected (omacs-dialog-test--frames fixture "out" "extension_ui_response")))
    (omacs-test-with-session (session fixture)
      (omacs-dialog-test--ready session)
      (let ((buffer (omacs-transcript-buffer session t)))
        (unwind-protect
            (cl-loop for prompt in (omacs-dialog-test--frames fixture "out" "prompt")
                     for response in expected do
                     (let ((ticket (omacs-session-prompt session (gethash "message" prompt))))
                       (omacs-dialog-test--wait session)
                       (let ((text (omacs-dialog-test--text buffer)))
                         (should (string-search "File: valid-rpc-ui.txt" text))
                         (should (string-search "+1 │ beta" text)))
                       (omacs-dialog-test--press buffer (format "[%s]" (gethash "value" response)))
                       (omacs-dialog-test--settled session ticket)))
          (kill-buffer buffer)))
      (omacs-dialog-test--replies expected))))

(ert-deftest omacs-dialog-cached-approval-shows-all-exact-labels ()
  (let* ((fixture "host-ui-cached.jsonl")
         (request (omacs-dialog-test--request fixture "select"))
         (options (append (gethash "options" request) nil))
         (prompt (car (omacs-dialog-test--frames fixture "out" "prompt"))))
    (dolist (prefix '(nil (4)))
      (omacs-test-with-session (session fixture)
        (omacs-dialog-test--ready session)
        (let ((buffer (omacs-transcript-buffer session t))
              (ticket (omacs-session-prompt session (gethash "message" prompt))))
          (unwind-protect
              (progn
                (omacs-dialog-test--wait session)
                (dolist (label options)
                  (should (omacs-dialog-test--button buffer (format "[%s]" label))))
                (cl-letf (((symbol-function 'completing-read)
                           (lambda (_prompt table &rest _)
                             (should prefix)
                             (should (equal (all-completions "" table) options))
                             "Approve File")))
                  (with-current-buffer buffer (omacs-approve prefix)))
                (omacs-dialog-test--settled session ticket)
                (omacs-dialog-test--replies
                 (list (omacs-dialog-test--response request :value (if prefix "Approve File" "Approve Once")))))
            (kill-buffer buffer)))))))

(ert-deftest omacs-dialog-matches-concurrent-tool-calls-before-falling-back ()
  (let* ((sample "host-ui-approvals-rpc-ui.jsonl")
         (tool (car (omacs-dialog-test--frames sample "in" "tool_execution_start")))
         (approval (omacs-dialog-test--request sample "select"))
         (first (omacs-dialog-test--copy tool "toolCallId" "first"))
         (second (omacs-dialog-test--copy tool "toolCallId" "second" "args"
                                          (omacs-dialog-test--object '(:path "second.txt" :content "hello"))))
         (matching (omacs-dialog-test--copy approval "id" "matches-second"
                                           "title" "Allow tool: write\nPath: second.txt\nContent:\nhello"))
         (fallback (omacs-dialog-test--copy approval "id" "oldest-unused"
                                           "title" "Allow tool: write\nPath: unavailable.txt"))
         (standalone (omacs-dialog-test--copy approval "id" "standalone"
                                             "title" "Allow tool: write\nPath: standalone.txt")))
    (omacs-dialog-test--with-script (fixture (mapcar (lambda (frame) (cons "in" frame))
                                                    (list first second matching fallback standalone)))
      (omacs-test-with-session (session fixture)
        (omacs-dialog-test--release-script session)
        (omacs-dialog-test--wait session 3)
        (pcase-let ((`(,matched ,oldest ,alone) (omacs-dialog-requests session)))
          (should (eq matched (omacs-tool-call-request (omacs-session-tool-call session "second"))))
          (should (eq oldest (omacs-tool-call-request (omacs-session-tool-call session "first"))))
          (should-not (seq-some (lambda (call) (eq alone (omacs-tool-call-request call)))
                                (omacs-session-tool-calls session))))
        (let ((buffer (omacs-transcript-buffer session t)))
          (unwind-protect
              (save-window-excursion
                (switch-to-buffer buffer)
                (should (string-search "Path: standalone.txt" (omacs-dialog-test--text buffer)))
                (cl-letf (((symbol-function 'completing-read)
                           (lambda (_prompt table &rest _)
                             (pcase (completion-metadata-get (completion-metadata "" table nil) 'category)
                               ('omacs-request
                                (let ((choices (all-completions "" table)))
                                  (should (= 3 (length choices)))
                                  (car (last choices))))
                               ('omacs-approval "Deny")
                               (_ (ert-fail "Wrong completion category"))))))
                  (omacs-respond '(4))
                  (omacs-respond))
                (omacs-dialog-test--replies (list (omacs-dialog-test--response standalone :value "Deny")
                                                  (omacs-dialog-test--response matching :value "Deny"))))
            (kill-buffer buffer)))))))

(defun omacs-dialog-test--check-bash-approval-joins (calls approvals)
  "Replay concurrent bash CALLS and approve the expected call for each of APPROVALS.
Each entry in APPROVALS holds the call id, title detail and optional completed call."
  (let* ((sample "host-ui-approvals-rpc-ui.jsonl")
         (start (car (omacs-dialog-test--frames sample "in" "tool_execution_start")))
         (finish (car (omacs-dialog-test--frames sample "in" "tool_execution_end")))
         (select (omacs-dialog-test--request sample "select"))
         (opening (cl-loop for (id . command) in calls collect
                           (cons "in" (omacs-dialog-test--copy
                                       start "toolCallId" id "toolName" "bash"
                                       "args" (omacs-dialog-test--object (list :command command))))))
         (exchanges
          (cl-loop for (_ detail ended) in approvals for i from 1
                   for request = (omacs-dialog-test--copy
                                  select "id" (format "approval-%d" i)
                                  "title" (concat "Allow tool: bash\n" detail))
                   collect request into requests
                   append (append (list (cons "in" request)
                                        (cons "out" (omacs-dialog-test--response request :value "Approve")))
                                  (when ended
                                    (list (cons "in" (omacs-dialog-test--copy
                                                      finish "toolCallId" ended "toolName" "bash")))))
                   into frames
                   finally return (cons requests frames))))
    (omacs-dialog-test--with-script (fixture (append opening (cdr exchanges)))
      (omacs-test-with-session (session fixture)
        (omacs-dialog-test--release-script session)
        (let ((transcript (omacs-transcript-buffer session t)))
          (unwind-protect
              (cl-loop for (id _ _) in approvals for expected in (car exchanges) for i from 1 do
                       (omacs-dialog-test--wait session)
                       (let* ((request (car (omacs-dialog-requests session)))
                              (call (omacs-session-tool-call session id)))
                         (should (eq request (omacs-tool-call-request call)))
                         (with-current-buffer transcript (omacs-approve))
                         (should (omacs-test-wait-until
                                  (lambda () (= i (length (omacs-test-received "extension_ui_response"))))))
                         (should (equal (omacs-get expected "id")
                                        (omacs-get (car (last (omacs-test-received "extension_ui_response"))) "id")))))
            (kill-buffer transcript)))))))

(ert-deftest omacs-dialog-never-reuses-an-answered-approval-slot ()
  (omacs-dialog-test--check-bash-approval-joins
   '(("a" . "printf ok") ("b" . "printf ok") ("c" . "printf ok"))
   '(("a" "Command: printf ok") ("b" "Command: printf ok" "b") ("c" "Command: printf ok"))))

(ert-deftest omacs-dialog-matches-multiline-compound-and-truncated-commands ()
  (let* ((multiline "printf first\nprintf second")
         (compound "printf 'literal &&'  &&\t printf before && printf after")
         (prefix (concat "printf %s " (make-string 1990 ?x)))
         (long (concat prefix "💡end")))
    (omacs-dialog-test--check-bash-approval-joins
     `(("decoy" . "printf first\nprintf something else")
       ("multiline" . ,multiline) ("compound" . ,compound) ("long" . ,long))
     `(("long" ,(concat "Command: " prefix "…[5ch elided…]") "long")
       ("compound" "Reason: Review command\nCommand:\n  ✓ printf 'literal &&' (allowed: printf)\n  ? printf before (requires approval)\n  ? printf after (prompt: printf)" "compound")
       ("multiline" ,(concat "Command: " multiline))))))

(ert-deftest omacs-dialog-quitting-an-approval-leaves-it-unanswered ()
  (omacs-test-with-session (session "host-ui-approvals-rpc-ui.jsonl")
    (omacs-dialog-test--ready session)
    (omacs-session-prompt session "Wait for a tool approval")
    (omacs-dialog-test--wait session)
    (let ((request (car (omacs-dialog-requests session))))
      (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) (signal 'quit nil))))
        (should (eq 'quit (condition-case nil (omacs-dialog-answer request) (quit 'quit)))))
      (should (equal (omacs-dialog-requests session) (list request)))
      (should-not (omacs-test-received "extension_ui_response")))))

(defun omacs-dialog-test--aux-key (buffer key)
  (with-current-buffer buffer
    (call-interactively (key-binding (kbd key)))))

(defun omacs-dialog-test--form (session)
  "Return the form that opened by itself for SESSION's oldest request."
  (let (form)
    (should (omacs-test-wait-until
             (lambda ()
               (when-let* ((request (car (omacs-dialog-requests session))))
                 (setq form (omacs-dialog-request-buffer request))
                 (and (buffer-live-p form) (get-buffer-window form))))))
    form))

(defun omacs-dialog-test--form-view (name)
  (seq-find (lambda (view)
              (equal name (omacs-form--field-name (omacs-form--control-view-field view))))
            omacs-form--views))

(defun omacs-dialog-test--form-option (name value)
  (let ((options (omacs-form--control-view-options (omacs-dialog-test--form-view name))))
    (widget-apply-action
     (cdr (seq-find (lambda (entry) (equal value (omacs-form--option-value (car entry)))) options)))))

(defun omacs-dialog-test--form-text (name value)
  (let ((entry (omacs-form--control-view-entry (omacs-dialog-test--form-view name))))
    (goto-char (widget-field-start entry))
    (delete-region (point) (widget-field-end entry))
    (insert value)))

(defun omacs-dialog-test--ask-text (name value)
  (let ((entry (omacs-form--control-view-other-entry (omacs-dialog-test--form-view name))))
    (goto-char (widget-field-start entry))
    (insert value)))

(ert-deftest omacs-dialog-replays-form-submission-and-cancellation ()
  (let* ((fixture "host-ui-forms.jsonl")
         (prompts (omacs-dialog-test--frames fixture "out" "prompt")))
    (omacs-test-with-session (session fixture)
      (omacs-dialog-test--ready session)
      (let ((transcript (omacs-transcript-buffer session t)))
        (unwind-protect
            (cl-loop for prompt in prompts for cancel in '(nil t) do
                     (let ((ticket (omacs-session-prompt session (gethash "message" prompt)))
                           form origin)
                       (unwind-protect
                           (save-window-excursion
                             (omacs-dialog-test--wait session)
                             (should (string-search "Choose" (omacs-dialog-test--text transcript)))
                             (setq origin (selected-window))
                             ;; The form comes up by itself, and the cursor stays
                             ;; in this window outside the conversation.
                             (setq form (omacs-dialog-test--form session))
                             (should (eq (selected-window) origin))
                             (should-not (omacs-dialog-test--button transcript "[Answer…]"))
                             (with-current-buffer form
                               (should (eq major-mode 'omacs-form-mode))
                               (should (eq omacs-buffer-session session))
                               (should (string-prefix-p "*omacs-form: " (buffer-name)))
                               (if cancel
                                   (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_) t)))
                                     (omacs-dialog-test--aux-key form "C-c C-k"))
                                 (should-error (omacs-dialog-test--aux-key form "C-c C-c") :type 'user-error)
                                 (omacs-dialog-test--form-option "single" "a")
                                 (omacs-dialog-test--form-option "multi" "x")
                                 (omacs-dialog-test--form-option "multi" "y")
                                 (omacs-dialog-test--form-text "text" "hello")
                                 (omacs-dialog-test--form-text "count" "3")
                                 (omacs-dialog-test--aux-key form "C-c C-c")))
                             ;; Submitting and cancelling both close the form
                             ;; and give the selection back.
                             (should-not (buffer-live-p form))
                             (should (eq (selected-window) origin))
                             (omacs-dialog-test--settled session ticket (if cancel 'aborted 'completed)))
                         (when (buffer-live-p form) (kill-buffer form)))))
          (kill-buffer transcript)))
      (omacs-dialog-test--replies (omacs-dialog-test--frames fixture "out" "extension_ui_response")))))

(ert-deftest omacs-dialog-replays-extension-methods-without-logging-secret ()
  (dolist (case '(("host-ui-ui-rpc-ui.jsonl") ("host-ui-ui-rpc.jsonl") ("host-ui-ui-rpc-ui.jsonl" . t)))
    (let* ((fixture (car case))
           (cancel (cdr case))
           (expected (omacs-dialog-test--frames fixture "out" "extension_ui_response"))
           (secret "test-only secret not present in the capture")
           (omacs-debug t))
      (omacs-test-with-session (session fixture)
        (omacs-dialog-test--ready session)
        (let ((buffer (omacs-transcript-buffer session t))
              (prompt (car (omacs-dialog-test--frames fixture "out" "prompt")))
              aux-buffers aux)
          (unwind-protect
              (save-window-excursion
                (omacs-session-prompt session (gethash "message" prompt))
                (cl-loop for method in '("select" "confirm" "input" "editor" "ask" "form") do
                         (omacs-dialog-test--wait session)
                         (let* ((request (car (omacs-dialog-requests session)))
                                (text (omacs-dialog-test--text buffer)))
                           (pcase method
                             ("select"
                              (should (string-search "[x] [A]" text))
                              (should (string-search "[ ] [B]" text))
                              (when cancel
                                (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) (signal 'quit nil))))
                                  (should (eq 'quit (condition-case nil (omacs-dialog-answer request) (quit 'quit)))))
                                (should (memq request (omacs-dialog-requests session))))
                              (omacs-dialog-test--press buffer "[A]"))
                             ("confirm"
                              (should (string-search "Continue?" text))
                              (when cancel
                                (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_) (signal 'quit nil))))
                                  (should (eq 'quit (condition-case nil (omacs-dialog-answer request) (quit 'quit)))))
                                (should (memq request (omacs-dialog-requests session))))
                              (omacs-dialog-test--press buffer "[Yes]"))
                             ("input"
                              (when cancel
                                (cl-letf (((symbol-function 'read-passwd) (lambda (&rest _) (signal 'quit nil))))
                                  (should (eq 'quit (condition-case nil (omacs-dialog-answer request) (quit 'quit)))))
                                (should (memq request (omacs-dialog-requests session))))
                              (cl-letf (((symbol-function 'read-string) (lambda (&rest _) (ert-fail "Secret shown as ordinary input")))
                                        ((symbol-function 'read-passwd)
                                         (lambda (prompt &rest _)
                                           (should (string-search "placeholder" prompt))
                                           (copy-sequence secret))))
                                (omacs-dialog-test--press buffer "[Answer…]")))
                             ("editor"
                              (omacs-dialog-test--press buffer "[Edit…]")
                              (setq aux (window-buffer (selected-window)))
                              (push aux aux-buffers)
                              (with-current-buffer aux
                                (should (eq major-mode 'omacs-edit-mode))
                                (should (string-prefix-p "*omacs-edit: " (buffer-name)))
                                (should (equal (buffer-string) "prefill"))
                                (erase-buffer)
                                (insert "host text"))
                              (omacs-dialog-test--aux-key aux (if cancel "C-c C-k" "C-c C-c")))
                             ("ask"
                              (should (string-search "Choice?" text))
                              (should-not (omacs-dialog-test--button buffer "[Answer…]"))
                              (setq aux (omacs-dialog-test--form session))
                              (push aux aux-buffers)
                              (with-current-buffer aux
                                (should (eq major-mode 'omacs-form-mode))
                                (should (string-search "Header: Choice?" (buffer-string)))
                                (should (string-search "A\n       first\n       preview" (buffer-string)))
                                (should (string-search "B (recommended)" (buffer-string)))
                                (omacs-dialog-test--form-option "q" "A")
                                (omacs-dialog-test--ask-text "q" "Custom"))
                              (cl-letf (((symbol-function 'yes-or-no-p)
                                         (lambda (prompt)
                                           (should (equal prompt "Cancel this question dialog? "))
                                           t)))
                                (omacs-dialog-test--aux-key aux (if cancel "C-c C-k" "C-c C-c")))
                              (should-not (buffer-live-p aux)))
                             ("form"
                              (setq aux (omacs-dialog-test--form session))
                              (push aux aux-buffers)
                              (if cancel
                                  (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_) t)))
                                    (omacs-dialog-test--aux-key aux "C-c C-k"))
                                (with-current-buffer aux (omacs-dialog-test--form-text "s" "host form"))
                                (omacs-dialog-test--aux-key aux "C-c C-c"))))))
                (let ((responses (mapcar #'copy-hash-table expected)))
                  (dolist (response responses)
                    (cond
                     ((and cancel (or (gethash "answers" response)
                                      (gethash "data" response)
                                      (equal (gethash "id" response)
                                             (gethash "id" (omacs-dialog-test--request fixture "editor")))))
                      (mapc (lambda (key) (remhash key response)) '("value" "confirmed" "answers" "data"))
                      (puthash "cancelled" t response))
                     ((equal (gethash "id" response) (gethash "id" (omacs-dialog-test--request fixture "input")))
                      (puthash "value" secret response))))
                  (omacs-dialog-test--replies responses))
                (should (omacs-test-wait-until (lambda () (string-search "Expired:" (omacs-dialog-test--text buffer)))))
                (should-not (string-search "Unknown extension UI method: ask" (omacs-dialog-test--text buffer)))
                (let* ((sent (omacs-test-received))
                       (register (seq-position sent "set_ask_dialog"
                                               (lambda (frame type) (equal (gethash "type" frame) type))))
                       (prompt (seq-position sent "prompt"
                                             (lambda (frame type) (equal (gethash "type" frame) type)))))
                  (should (eq t (gethash "enabled" (nth register sent))))
                  (should (< register prompt)))
                (should (string-search "Warning" (omacs-dialog-test--text buffer)))
                (should (string-search "Error" (omacs-dialog-test--text buffer)))
                (should (equal (omacs-composer-text session) "draft replacement"))
                (with-current-buffer "*omacs-log*"
                  (should (string-search "Extension: Info" (buffer-string)))
                  (should-not (string-search secret (buffer-string)))))
            (dolist (aux aux-buffers)
              (when (buffer-live-p aux) (kill-buffer aux)))
            (kill-buffer buffer)))))))

(ert-deftest omacs-dialog-replays-ask-with-radio-and-checkbox-answers ()
  (let* ((original (omacs-dialog-test--request "host-ui-ui-rpc-ui.jsonl" "ask"))
         (multi (omacs-dialog-test--object
                 '(:id "extras" :question "Which extras?" :multi t :recommended 2
                   :options [(:label "X & Y") (:label "Skip") (:label "<Z>")])))
         (ask (omacs-dialog-test--copy original "timeout" 30000
                                      "questions" (vconcat (gethash "questions" original) (vector multi)))))
    (omacs-dialog-test--with-script (fixture (list (cons "in" ask)))
      (let* (notified
             (omacs-notify-function (lambda (_session what frame)
                                      (when (eq what 'request) (setq notified frame)))))
        (omacs-test-with-session (session fixture)
          (let ((transcript (omacs-transcript-buffer session t))
                (outside (window-buffer (selected-window)))
                aux)
            (unwind-protect
                (save-window-excursion
                  (omacs-dialog-test--release-script session)
                  (omacs-dialog-test--wait session)
                  (should (eq (window-buffer (selected-window)) outside))
                  (should (equal (gethash "id" notified) (gethash "id" ask)))
                  (should (string-search "1 waiting" (omacs-modeline-string)))
                  (let ((text (omacs-dialog-test--text transcript)))
                    (should (string-search "Choice?" text))
                    (should-not (string-search "Which extras?" text)))
                  ;; The form is up, and the cursor is still where it was.
                  (setq aux (omacs-dialog-test--form session))
                  (should (eq (window-buffer (selected-window)) outside))
                  (with-current-buffer aux
                    (should (string-match-p "Header: Choice?\\(.\\|\n\\)*Which extras?" (buffer-string)))
                    (should (string-search "[ ]  <Z> (recommended)" (buffer-string)))
                    (omacs-dialog-test--form-option "q" "A")
                    (omacs-dialog-test--form-option "q" "B")
                    (omacs-dialog-test--form-option "extras" "<Z>")
                    (omacs-dialog-test--form-option "extras" "X & Y")
                    (omacs-dialog-test--ask-text "extras" "One more"))
                  (omacs-dialog-test--aux-key aux "C-c C-c")
                  (omacs-dialog-test--replies
                   (list (omacs-dialog-test--response
                          ask :answers [(:id "q" :selectedOptions ["B"])
                                        (:id "extras" :selectedOptions ["X & Y" "<Z>"] :customInput "One more")])))
                  (should-not (buffer-live-p aux))
                  (should-not (omacs-dialog-requests session)))
              (when (buffer-live-p aux) (kill-buffer aux))
              (kill-buffer transcript))))))))

(ert-deftest omacs-dialog-replays-cancelling-an-ask-in-its-form ()
  (let ((ask (omacs-dialog-test--copy (omacs-dialog-test--request "host-ui-ui-rpc-ui.jsonl" "ask")
                                     "timeout" 30000)))
    (omacs-dialog-test--with-script (fixture (list (cons "in" ask)))
      (omacs-test-with-session (session fixture)
        (let ((transcript (omacs-transcript-buffer session t)))
          (unwind-protect
              (save-window-excursion
                (omacs-dialog-test--release-script session)
                (omacs-dialog-test--wait session)
                (let ((form (omacs-dialog-test--form session)))
                  (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_) nil)))
                    (omacs-dialog-test--aux-key form "C-c C-k"))
                  (should (get-buffer-window form))
                  (should (omacs-dialog-requests session))
                  (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_) t)))
                    (omacs-dialog-test--aux-key form "C-c C-k"))
                  (omacs-dialog-test--replies (list (omacs-dialog-test--response ask :cancelled t)))
                  (should-not (buffer-live-p form))
                  (should-not (omacs-dialog-requests session))))
            (kill-buffer transcript)))))))

(ert-deftest omacs-dialog-shows-a-dismissed-ask-form-again-from-its-card ()
  (let ((ask (omacs-dialog-test--copy (omacs-dialog-test--request "host-ui-ui-rpc-ui.jsonl" "ask")
                                     "timeout" 30000)))
    (omacs-dialog-test--with-script (fixture (list (cons "in" ask)))
      (omacs-test-with-session (session fixture)
        (let ((transcript (omacs-transcript-buffer session t))
              form)
          (unwind-protect
              (save-window-excursion
                (omacs-dialog-test--release-script session)
                (omacs-dialog-test--wait session)
                (setq form (omacs-dialog-test--form session))
                (with-current-buffer form
                  (omacs-dialog-test--ask-text "q" "Half an answer"))
                (delete-window (get-buffer-window form))
                ;; RET on the card brings the same form back, with what was typed.
                (omacs-transcript-flush transcript)
                (with-current-buffer transcript
                  (goto-char (point-min))
                  (should (search-forward "Choice?" nil t))
                  (call-interactively (key-binding (kbd "RET"))))
                (should (eq (window-buffer (selected-window)) form))
                (with-current-buffer form
                  (should (string-search "Half an answer" (buffer-string)))))
            (when (buffer-live-p form)
              (kill-buffer form))
            (kill-buffer transcript)))))))

(ert-deftest omacs-dialog-replays-ask-expiry-without-sending-partial-answer ()
  (let* ((source "host-ui-ui-rpc-ui.jsonl")
         (original (omacs-dialog-test--request source "ask"))
         (cancel (omacs-dialog-test--copy (omacs-dialog-test--request source "cancel")
                                         "targetId" (gethash "id" original))))
    (dolist (remote '(nil t))
      (let* ((ask (if remote (omacs-dialog-test--copy original "timeout" 30000) original))
             (entries (cons (cons "in" ask)
                            (when remote (list (cons "out" '(:type "abort" :id "cancel-ask"))
                                               (cons "in" cancel)))))
             (reason (if remote "Cancelled by omp" "Timed out")))
        (omacs-dialog-test--with-script (fixture entries)
          (omacs-test-with-session (session fixture)
            (let ((transcript (omacs-transcript-buffer session t)) aux)
              (unwind-protect
                  (save-window-excursion
                    (omacs-dialog-test--release-script session)
                    (omacs-dialog-test--wait session)
                    (let ((text (omacs-dialog-test--text transcript)))
                      (should (string-match-p "[0-9]+s left" text))
                      (should (string-search "RET shows the form" text)))
                    (setq aux (omacs-dialog-test--form session))
                    (with-current-buffer aux (omacs-dialog-test--ask-text "q" "Partial"))
                    (when remote (omacs-session-request session "abort"))
                    (omacs-dialog-test--wait session 0)
                    (with-current-buffer aux
                      (should buffer-read-only)
                      (should (string-prefix-p reason (buffer-string)))
                      (should-error (omacs-dialog-test--aux-key aux "C-c C-c") :type 'user-error))
                    (should (string-search (concat "Expired: " reason) (omacs-dialog-test--text transcript)))
                    ;; An expired card no longer offers its form.
                    (should-not (string-search "RET shows the form" (omacs-dialog-test--text transcript)))
                    (let (received)
                      (omacs-session-request session "get_state" nil :then (lambda (&rest _) (setq received t)))
                      (should (omacs-test-wait-until (lambda () received))))
                    (should-not (omacs-test-received "extension_ui_response")))
                (when (buffer-live-p aux) (kill-buffer aux))
                (kill-buffer transcript)))))))))

(ert-deftest omacs-dialog-enables-ask-on-both-processes-across-restart ()
  (omacs-test-with-session (session "sessions-owner.jsonl")
    (omacs-dialog-test--ready session)
    (should (omacs-test-wait-until (lambda () (omacs-test-received "set_ask_dialog"))))
    (omacs-session-stop session)
    (should (omacs-test-wait-until (lambda () (not (omacs-session-live-p session)))))
    (omacs-session-restart session)
    (omacs-dialog-test--ready session)
    (should (omacs-test-wait-until (lambda () (= 2 (length (omacs-test-received "set_ask_dialog"))))))
    (should (equal '(t t) (mapcar (lambda (frame) (gethash "enabled" frame))
                                 (omacs-test-received "set_ask_dialog"))))))

(ert-deftest omacs-dialog-long-select-keeps-marks-out-of-the-reply ()
  (let* ((source "host-ui-ui-rpc-ui.jsonl")
         (options ["A" "B" "C" "D" "E" "F" "G" "Done"])
         (select (omacs-dialog-test--copy (omacs-dialog-test--request source "select")
                                         "options" options "markableCount" 7 "timeout" 30000))
         (confirm (omacs-dialog-test--copy (omacs-dialog-test--request source "confirm") "timeout" 30000)))
    (omacs-dialog-test--with-script
        (fixture (list (cons "in" select) (cons "in" confirm)))
      (omacs-test-with-session (session fixture)
        (omacs-dialog-test--release-script session)
        (omacs-dialog-test--wait session 2)
        (let ((buffer (omacs-transcript-buffer session t)))
          (unwind-protect
              (progn
                (should-not (omacs-dialog-test--button buffer "[A]"))
                (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "")))
                  (should-error (omacs-dialog-test--press buffer "[Choose…]") :type 'user-error))
                (should (= 2 (length (omacs-dialog-requests session))))
                (cl-letf (((symbol-function 'completing-read)
                           (lambda (_prompt table _predicate require-match _initial _history default &rest _)
                             (let* ((metadata (completion-metadata "" table nil))
                                    (annotate (completion-metadata-get metadata 'annotation-function)))
                               (should (eq (completion-metadata-get metadata 'category) 'omacs-dialog-option))
                               (should require-match)
                               (should (equal default "B"))
                               (should (equal (all-completions "" table) (append options nil)))
                               (should (string-search "[x]" (funcall annotate "A")))
                               (should (string-search "[ ]" (funcall annotate "G")))
                               (should-not (funcall annotate "Done"))
                               "A"))))
                  (omacs-dialog-test--press buffer "[Choose…]"))
                (omacs-dialog-test--press buffer "[No]")
                (omacs-dialog-test--replies
                 (list (omacs-dialog-test--response select :value "A")
                       (omacs-dialog-test--response confirm :confirmed :false))))
            (kill-buffer buffer)))))))

(ert-deftest omacs-dialog-cancel-expires-open-form-and-in-progress-input ()
  (let* ((source "host-ui-ui-rpc-ui.jsonl")
         (form (omacs-dialog-test--copy (omacs-dialog-test--request source "form") "timeout" 30000))
         (input (omacs-dialog-test--copy (omacs-dialog-test--request source "input") "timeout" 30000 "secret" :false))
         (cancel (omacs-dialog-test--request source "cancel"))
         (abort '(:type "abort" :id "abort")))
    (omacs-dialog-test--with-script
        (fixture (list (cons "in" form) (cons "in" input) (cons "out" abort)
                       (cons "in" (omacs-dialog-test--copy cancel "targetId" (gethash "id" form)))
                       (cons "in" (omacs-dialog-test--copy cancel "id" "cancel-input" "targetId" (gethash "id" input)))))
      (omacs-test-with-session (session fixture)
        (omacs-dialog-test--release-script session)
        (omacs-dialog-test--wait session 2)
        (let ((buffer (omacs-transcript-buffer session t))
              (target (cadr (omacs-dialog-requests session)))
              aux)
          (unwind-protect
              (save-window-excursion
                (omacs-dialog-answer (car (omacs-dialog-requests session)))
                (setq aux (window-buffer (selected-window)))
                (cl-letf (((symbol-function 'read-string)
                           (lambda (&rest _)
                             (omacs-session-request session "abort")
                             (omacs-dialog-test--wait session 0)
                             "late input")))
                  (omacs-dialog-answer target))
                (with-current-buffer aux
                  (should buffer-read-only)
                  (should (string-prefix-p "Cancelled by omp" (buffer-string)))
                  (should-error (omacs-dialog-test--aux-key aux "C-c C-c") :type 'user-error))
                (should (string-search "Expired: Cancelled by omp" (omacs-dialog-test--text buffer)))
                (should-not (omacs-dialog-test--button buffer "[Answer…]"))
                (let (received)
                  (omacs-session-request session "get_state" nil :then (lambda (&rest _) (setq received t)))
                  (should (omacs-test-wait-until (lambda () received))))
                (should-not (omacs-test-received "extension_ui_response")))
            (when (buffer-live-p aux) (kill-buffer aux))
            (kill-buffer buffer)))))))

(ert-deftest omacs-dialog-form-expired-before-wire-stays-expired ()
  (dolist (key '("C-c C-c" "C-c C-k"))
    (let* ((source "host-ui-ui-rpc-ui.jsonl")
           (form (omacs-dialog-test--request source "form")))
      (omacs-dialog-test--with-script (fixture (list (cons "in" form)))
        (omacs-test-with-session (session fixture)
          (omacs-dialog-test--release-script session)
          (omacs-dialog-test--wait session)
          (let ((request (car (omacs-dialog-requests session)))
                aux)
            (unwind-protect
                (save-window-excursion
                  (omacs-dialog-answer request)
                  (setq aux (window-buffer))
                  (with-current-buffer aux (omacs-dialog-test--form-text "s" "still in my form"))
                  ;; The timer has not fired yet, but the wire deadline has passed.
                  (setf (omacs-dialog-request-deadline request) 0)
                  (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_) t)))
                    (omacs-dialog-test--aux-key aux key))
                  (with-current-buffer aux
                    (should buffer-read-only)
                    (should (string-prefix-p "Timed out\n" (buffer-string)))
                    (should (string-search "still in my form" (buffer-string))))
                  (should-not (omacs-test-received "extension_ui_response")))
              (when (buffer-live-p aux) (kill-buffer aux)))))))))

(ert-deftest omacs-dialog-editor-header-keeps-title-literal-and-on-one-line ()
  (let ((frame (omacs-dialog-test--copy (omacs-dialog-test--request "host-ui-ui-rpc-ui.jsonl" "editor")
                                        "title" "Completion 50% (%b)\nNot a header line")))
    (omacs-dialog-test--with-script (fixture (list (cons "in" frame)))
      (omacs-test-with-session (session fixture)
        (omacs-dialog-test--release-script session)
        (omacs-dialog-test--wait session)
        (let (aux)
          (unwind-protect
              (save-window-excursion
                (omacs-dialog-answer (car (omacs-dialog-requests session)))
                (setq aux (window-buffer))
                (with-current-buffer aux
                  (should (equal (car header-line-format) "Completion 50%% (%%b)"))
                  (should-not (key-binding (kbd "C-c l y")))))
            (when (buffer-live-p aux) (kill-buffer aux))))))))

(ert-deftest omacs-dialog-request-and-widgets-survive-redraw-until-timeout ()
  (let* ((source "host-ui-ui-rpc-ui.jsonl")
         (status (omacs-dialog-test--request source "setStatus"))
         (widget (omacs-dialog-test--request source "setWidget" 1))
         (select (omacs-dialog-test--copy (omacs-dialog-test--request source "select") "timeout" 4000))
         (unset-status (omacs-dialog-test--request source "setStatus" 1))
         (unset-widget (omacs-dialog-test--request source "setWidget" 2)))
    (omacs-dialog-test--with-script
        (fixture (append (mapcar (lambda (frame) (cons "in" frame))
                                 (list status (omacs-dialog-test--copy status "id" "status-a" "statusKey" "a" "statusText" "First")
                                       widget select))
                         (list (cons "out" '(:type "abort" :id "drop-widgets"))
                               (cons "in" unset-status) (cons "in" unset-widget))))
      (omacs-test-with-session (session fixture)
        (omacs-dialog-test--release-script session)
        (omacs-dialog-test--wait session)
        (let ((buffer (omacs-transcript-buffer session t)))
          (unwind-protect
              (progn
                (should (equal (omacs-dialog-statuses session) '("First" "Ready")))
                (should (string-search "one\ntwo" (omacs-dialog-test--text buffer)))
                (kill-buffer buffer)
                (setq buffer (omacs-transcript-buffer session t))
                (let ((text (omacs-dialog-test--text buffer)))
                  (should (string-search "one\ntwo" text))
                  (should (= 2 (length (split-string text "Select probe"))))
                  (should (string-match-p "[1-4]s left" text)))
                (omacs-session-request session "abort")
                (should (omacs-test-wait-until (lambda () (equal (omacs-dialog-statuses session) '("First")))))
                (should-not (string-search "one\ntwo" (omacs-dialog-test--text buffer)))
                (omacs-dialog-test--wait session 0)
                (should (string-search "Expired: Timed out" (omacs-dialog-test--text buffer)))
                (should-not (omacs-dialog-test--button buffer "[A]"))
                (should-not (omacs-test-received "extension_ui_response")))
            (kill-buffer buffer)))))))

(ert-deftest omacs-dialog-prefers-open-url-launch-target ()
  (let ((fixture "host-ui-login.jsonl") opened)
    (cl-letf (((symbol-function 'browse-url) (lambda (url &rest _) (setq opened url))))
      (omacs-test-with-session (session fixture)
        (omacs-dialog-test--ready session)
        (let ((buffer (omacs-transcript-buffer session t)))
          (unwind-protect
              (progn
                (omacs-session-request session "login" '(:providerId "openai-codex"))
                (omacs-dialog-test--wait session)
                (should (omacs-test-wait-until (lambda () opened)))
                (let ((frame (omacs-dialog-test--request fixture "open_url")))
                  (should (equal opened (gethash "launchUrl" frame)))
                  (should (string-search (gethash "instructions" frame) (omacs-dialog-test--text buffer)))
                  (should-not (omacs-test-received "extension_ui_response"))))
            (kill-buffer buffer)))))))

(provide 'omacs-dialog-test)
;;; omacs-dialog-test.el ends here
