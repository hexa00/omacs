;;; omacs-menu-test.el --- Session picker and menu tests  -*- lexical-binding: t; -*-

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

;; Use recorded sessions to exercise native picker metadata, wire commands,
;; todo display and the transient.

;;; Code:

(require 'omacs-menu)
(require 'omacs-test)
(require 'omacs-composer)
(require 'omacs-dialog)
(require 'omacs-transcript)

(defconst omacs-menu-test--main "prompt-lifecycle-main.jsonl")

(defun omacs-menu-test--recording (fixture)
  "Read FIXTURE frames without collapsing JSON false and null."
  (with-temp-buffer
    (insert-file-contents (expand-file-name fixture omacs-test-fixture-directory))
    (goto-char (point-min))
    (let (frames)
      (while (not (eobp))
        (let* ((entry (json-parse-buffer :null-object :null :false-object :false))
               (direction (omacs-get entry "dir")))
          (when (member direction '("in" "out"))
            (push (cons direction (omacs-get entry "frame")) frames)))
        (forward-line 1))
      (nreverse frames))))

(defun omacs-menu-test--exchange (frames command &optional occurrence)
  "Extract COMMAND's request and reply from FRAMES, at zero-based OCCURRENCE."
  (let* ((request (nth (or occurrence 0)
                       (seq-filter
                        (lambda (entry)
                          (and (equal (car entry) "out")
                               (equal (omacs-get (cdr entry) "type") command)))
                        frames)))
         (id (omacs-get (cdr request) "id"))
         (response (seq-find (lambda (entry)
                               (and (equal (car entry) "in")
                                    (equal (omacs-get (cdr entry) "id") id)
                                    (equal (omacs-get (cdr entry) "type") "response")))
                             frames)))
    (should request)
    (should response)
    (list request response)))

(defun omacs-menu-test--startup (frames)
  "Return the ready frame and initial state exchange from FRAMES."
  (cons (seq-find (lambda (entry) (equal (omacs-get (cdr entry) "type") "ready")) frames)
        (omacs-menu-test--exchange frames "get_state")))

(cl-defmacro omacs-menu-test--with-frames ((session frames) &rest body)
  "Run BODY with a temporary replay SESSION using FRAMES."
  (declare (indent 1))
  `(let ((file (make-temp-file "omacs-menu-replay-" nil ".jsonl")))
     (unwind-protect
         (progn
           (with-temp-file file
             (dolist (entry ,frames)
               (insert (decode-coding-string
                        (json-serialize `(:t 0 :dir ,(car entry) :frame ,(cdr entry)))
                        'utf-8-unix)
                       "\n")))
           (omacs-test-with-session (,session file)
             (should (omacs-test-wait-until (lambda () (omacs-test-ready-p ,session))))
             ,@body))
       (delete-file file))))

(defun omacs-menu-test--reply (command params data &optional failure)
  "Build a schema-derived COMMAND exchange with PARAMS, DATA and optional FAILURE."
  (let ((id (make-temp-name "schema-case-")))
    (list (cons "out" (append (list :id id :type command) params))
          (cons "in" (append (list :id id :type "response" :command command
                                    :success (if failure :false t))
                              (when data (list :data data))
                              (when failure (list :error failure)))))))

(defun omacs-menu-test--wire (command index)
  "Wait for and return the received request of COMMAND at zero-based INDEX."
  (should (omacs-test-wait-until
           (lambda () (nth index (omacs-test-received command))))))

(defun omacs-menu-test--menu-text (session)
  "Return the rendered transient text for SESSION."
  (let ((transient-show-menu t))
    (save-window-excursion
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (setq-local omacs-buffer-session session)
        (use-local-map (make-sparse-keymap))
        (local-set-key (kbd "C-c .") #'omacs-menu)
        (execute-kbd-macro (kbd "C-c ."))
        (unwind-protect
            (with-current-buffer (get-buffer " *transient*")
              (buffer-substring-no-properties (point-min) (point-max)))
          (execute-kbd-macro (kbd "C-g")))))))

(ert-deftest omacs-menu-test-export-and-compact-replay ()
  (let* ((fixture (omacs-menu-test--recording "sessions-run.jsonl"))
         (compact (omacs-menu-test--exchange fixture "compact"))
         (frames (append (omacs-menu-test--startup fixture)
                         (omacs-menu-test--exchange fixture "export_html")
                         (list (car compact))
                         (seq-filter
                          (lambda (entry)
                            (member (omacs-get (cdr entry) "type")
                                    '("manual_compaction_start" "manual_compaction_end")))
                          fixture)
                         (cdr compact)
                         (omacs-menu-test--exchange fixture "export_html")
                         compact)))
    (omacs-menu-test--with-frames (session frames)
      (let ((buffer (omacs-transcript-buffer session t))
            opened activities)
        (unwind-protect
            (with-current-buffer buffer
              (let ((omacs-session-change-functions
                     (cons (lambda (changed what _)
                             (when (and (eq changed session) (eq what 'activity))
                               (push (omacs-session-activity session) activities)))
                           omacs-session-change-functions)))
                (omacs-export "output.html")
                (should (equal (omacs-get (omacs-menu-test--wire "export_html" 0) "outputPath")
                               (expand-file-name "output.html" (omacs-session-cwd session))))
                (should (omacs-test-wait-until
                         (lambda ()
                           (omacs-transcript-flush buffer)
                           (string-match-p "Exported to /tmp/omacs-probe/sessions/export.html"
                                           (buffer-string)))))
                (goto-char (point-min))
                (search-forward "[Open HTML in browser]")
                (backward-char)
                (cl-letf (((symbol-function 'browse-url-of-file)
                           (lambda (filename &rest _) (setq opened filename))))
                  (call-interactively (key-binding (kbd "RET"))))
                (should (equal opened "/tmp/omacs-probe/sessions/export.html"))
                (cl-letf (((symbol-function 'read-string)
                           (lambda (&rest _) "Summarize in one short sentence.")))
                  (call-interactively #'omacs-compact))
                (should (equal (omacs-get (omacs-menu-test--wire "compact" 0) "customInstructions")
                               "Summarize in one short sentence."))
                (should (omacs-test-wait-until
                         (lambda ()
                           (omacs-transcript-flush buffer)
                           (string-match-p "Nothing to compact (session too small)" (buffer-string)))))
                (should (equal activities '(idle compacting)))
                (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "")))
                  (call-interactively #'omacs-export)
                  (call-interactively #'omacs-compact))
                (should (eq (gethash "outputPath" (omacs-menu-test--wire "export_html" 1) 'missing)
                            'missing))
                (should (eq (gethash "customInstructions" (omacs-menu-test--wire "compact" 1) 'missing)
                            'missing))))
          (kill-buffer buffer))))))

(ert-deftest omacs-menu-test-toggles-send-changes-and-show-acknowledged-values ()
  (let* ((main (omacs-menu-test--recording omacs-menu-test--main))
         (failure (omacs-menu-test--recording "prompt-lifecycle-failure.jsonl"))
         (frames (append (omacs-menu-test--startup main)
                         (omacs-menu-test--exchange main "set_steering_mode")
                         (omacs-menu-test--exchange main "set_follow_up_mode")
                         (omacs-menu-test--exchange main "set_interrupt_mode")
                         (omacs-menu-test--exchange failure "set_auto_retry")
                         (omacs-menu-test--reply "set_auto_compaction" '(:enabled t) nil)
                         (omacs-menu-test--reply "set_fast_mode" '(:enabled t)
                                                '(:enabled t :active :false))
                         (omacs-menu-test--reply "set_slow_mode" '(:enabled t) '(:enabled t)))))
    (omacs-menu-test--with-frames (session frames)
      (let ((text (omacs-menu-test--menu-text session)))
        (dolist (label '("Steering: one-at-a-time" "Follow-up: one-at-a-time"
                         "Interrupt mode: immediate" "Auto retry: unknown"
                         "Auto compact: off" "Fast mode: off" "Slow mode: off"))
          (should (string-search label text)))
        (should-not (string-search "Approval mode" text)))
      (with-temp-buffer
        (setq-local omacs-buffer-session session)
        (cl-letf (((symbol-function 'omacs-session-slow-mode-enabled)
                   (lambda (_) 'unknown))
                  ((symbol-function 'completing-read)
                   (lambda (prompt &rest _)
                     (pcase prompt
                       ("Automatic retry: " "Disable")
                       ("Slow mode: " "Enable")
                       (_ (ert-fail (format "Unexpected setting prompt: %s" prompt)))))))
          (dolist (item '((omacs-toggle-steering-mode "set_steering_mode" "mode" "all")
                          (omacs-toggle-follow-up-mode "set_follow_up_mode" "mode" "all")
                          (omacs-toggle-interrupt-mode "set_interrupt_mode" "mode" "wait")
                          (omacs-toggle-auto-retry "set_auto_retry" "enabled" nil)
                          (omacs-toggle-auto-compaction "set_auto_compaction" "enabled" t)
                          (omacs-toggle-fast-mode "set_fast_mode" "enabled" t)
                          (omacs-toggle-slow-mode "set_slow_mode" "enabled" t)))
            (pcase-let ((`(,command ,type ,key ,expected) item))
              (call-interactively command)
              (should (equal (gethash key (omacs-menu-test--wire type 0) 'missing) expected))))))
      (should (omacs-test-wait-until (lambda () (omacs-session-slow-mode-enabled session))))
      (let ((text (omacs-menu-test--menu-text session)))
        (dolist (label '("Steering: all" "Follow-up: all" "Interrupt mode: wait"
                         "Auto retry: off" "Auto compact: on" "Fast mode: on" "Slow mode: on"))
          (should (string-search label text)))))))

(ert-deftest omacs-menu-test-unavailable-slow-mode-is-not-offered ()
  (let* ((frames (omacs-menu-test--startup
                  (omacs-menu-test--recording omacs-menu-test--main)))
         (data (omacs-get (cdr (nth 2 frames)) "data")))
    (puthash "slowModeSupported" :false data)
    (omacs-menu-test--with-frames (session frames)
      (should-not (string-search "Slow mode" (omacs-menu-test--menu-text session)))
      (with-temp-buffer
        (setq-local omacs-buffer-session session)
        (should-error (call-interactively #'omacs-toggle-slow-mode) :type 'user-error)
        (should-not (omacs-test-received "set_slow_mode"))))))

(ert-deftest omacs-menu-test-goal-lifecycle-uses-wire-and-updates-header ()
  (let* ((fixture (omacs-menu-test--recording "sessions-more.jsonl"))
         (events (seq-filter (lambda (entry) (equal (omacs-get (cdr entry) "type") "goal_updated"))
                             fixture))
         (create (omacs-menu-test--exchange fixture "goal"))
         (pause (omacs-menu-test--exchange fixture "goal" 1))
         (drop (omacs-menu-test--exchange fixture "goal" 2))
         (active (omacs-get (cdr (cadr create)) "data"))
         ;; Resume is the only mutating goal operation not recorded in this capture.
         (resume (omacs-menu-test--reply "goal" '(:op "resume") active))
         (frames (append (omacs-menu-test--startup fixture)
                         (list (car create) (nth 0 events) (cadr create)
                               (car pause) (nth 1 events) (cadr pause)
                               (car resume) (nth 0 events) (cadr resume)
                               (car drop) (nth 2 events) (cadr drop)))))
    (omacs-menu-test--with-frames (session frames)
      (let ((buffer (omacs-transcript-buffer session t))
            (entries '("Tiny probe; do not start any turns" "1000"))
            messages)
        (unwind-protect
            (with-current-buffer buffer
              (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "Create"))
                        ((symbol-function 'read-string)
                         (lambda (prompt &rest _)
                           (should (string-search "goal.continuationModes" prompt))
                           (pop entries)))
                        ((symbol-function 'message)
                         (lambda (format &rest args)
                           (when format (push (apply #'format format args) messages)))))
                (call-interactively #'omacs-goal)
                (let ((wire (omacs-menu-test--wire "goal" 0)))
                  (should (equal (omacs-get wire "op") "create"))
                  (should (equal (omacs-get wire "objective") "Tiny probe; do not start any turns"))
                  (should (= (omacs-get wire "token_budget") 1000)))
                (should (omacs-test-wait-until
                         (lambda () (string-search "Goal active 0/1000: Tiny probe"
                                                   (or (omacs-menu-goal-header session) "")))))
                (should (omacs-test-wait-until
                         (lambda () (seq-some (lambda (text) (string-search "Goal active" text))
                                               messages))))
                (setq messages nil)
                (omacs-goal "show")
                (should (equal (omacs-get (omacs-menu-test--wire "goal" 1) "op") "get"))
                (should (omacs-test-wait-until
                         (lambda () (seq-some (lambda (text) (string-search "Goal active" text))
                                               messages))))
                (cl-loop for (op status) in '(("pause" "paused") ("resume" "active") ("drop" nil))
                         for index from 2 do
                         (omacs-goal op)
                         (should (equal (omacs-get (omacs-menu-test--wire "goal" index) "op") op))
                         (should (omacs-test-wait-until
                                  (lambda ()
                                    (let ((header (omacs-menu-goal-header session)))
                                      (if status
                                          (and header (string-search (concat "Goal " status) header))
                                        (not header)))))))))
          (kill-buffer buffer))))))

(ert-deftest omacs-menu-test-recorded-browser-login-and-cancellation ()
  (let* ((fixture (omacs-menu-test--recording "host-ui-login.jsonl"))
         (failure (cadr (omacs-menu-test--exchange fixture "login")))
         (input (seq-find (lambda (entry) (equal (omacs-get (cdr entry) "method") "input"))
                          fixture))
         (cancel (cons "out" (list :type "extension_ui_response" :cancelled t
                                   :id (omacs-get (cdr input) "id"))))
         ;; The capture stopped via EOF. Retain the observed UI and failure
         ;; frames, but wait for the user's explicit cancellation before failure.
         (frames (append (seq-take-while (lambda (entry) (not (eq entry failure))) fixture)
                         (list cancel failure))))
    (omacs-menu-test--with-frames (session frames)
      (let ((buffer (omacs-transcript-buffer session t))
            opened)
        (unwind-protect
            (with-current-buffer buffer
              (cl-letf (((symbol-function 'browse-url) (lambda (url &rest _) (setq opened url)))
                        ((symbol-function 'completing-read)
                         (lambda (_prompt table &rest _)
                           (let* ((metadata (completion-metadata "" table nil))
                                  (annotate (completion-metadata-get metadata 'annotation-function)))
                             (should (member "openai-codex" (all-completions "" table)))
                             (should (string-search "Codex Subscription" (funcall annotate "openai-codex"))))
                           "openai-codex")))
                (call-interactively #'omacs-login)
                (should (equal (omacs-get (omacs-menu-test--wire "login" 0) "providerId") "openai-codex"))
                (should (omacs-test-wait-until
                         (lambda () (and opened (omacs-dialog-requests session)))))
                (should (equal opened "http://localhost:1455/launch"))
                (omacs-transcript-flush buffer)
                (should (string-search "Complete login to finish." (buffer-string)))
                (should (string-search "Paste the authorization code" (buffer-string)))
                (cl-letf (((symbol-function 'read-string) (lambda (&rest _) (signal 'quit nil))))
                  (should (eq 'quit
                              (condition-case nil (omacs-dialog-answer (car (omacs-dialog-requests session)))
                                (quit 'quit)))))
                (should (omacs-dialog-requests session))
                (should-not (omacs-test-received "extension_ui_response"))
                (goto-char (point-min))
                (search-forward "[Cancel]")
                (button-activate (should (button-at (match-beginning 0))))
                (let ((answer (omacs-menu-test--wire "extension_ui_response" 0)))
                  (should (equal (omacs-get answer "id") (omacs-get (cdr input) "id")))
                  (should (omacs-get answer "cancelled")))
                (should-not (omacs-dialog-requests session))))
          (kill-buffer buffer))))))

(ert-deftest omacs-menu-test-secret-refusal-and-logout-account-selection ()
  (let* ((startup (omacs-menu-test--recording "sessions-more.jsonl"))
         (providers (omacs-menu-test--recording "host-ui-login.jsonl"))
         (secret "Provider 'deepseek' requires secret input, which is not supported in RPC mode. Use the terminal UI to log in.")
         (accounts [(:credentialId 19 :provider "openai-codex" :label "Work" :detail "OAuth" :type "oauth" :active t)
                    (:credentialId 32 :provider "openai-codex" :label "Work" :detail "Other seat" :type "oauth" :active :false)])
         ;; Provider list recorded; logout and secret failure are schema/source cases.
         (frames (append (omacs-menu-test--startup startup)
                         (omacs-menu-test--exchange providers "get_login_providers")
                         (omacs-menu-test--reply "login" '(:providerId "deepseek") nil secret)
                         (omacs-menu-test--reply "get_logout_accounts" '(:providerId "openai-codex")
                                                (list :accounts accounts))
                         (omacs-menu-test--reply "logout" '(:providerId "openai-codex" :credentialId 32)
                                                '(:remainingSource "another stored credential")))))
    (omacs-menu-test--with-frames (session frames)
      (with-temp-buffer
        (setq-local omacs-buffer-session session)
        (let ((provider "deepseek")
              messages)
          (cl-letf (((symbol-function 'message)
                     (lambda (format &rest args)
                       (when format (push (apply #'format format args) messages))))
                    ((symbol-function 'completing-read)
                     (lambda (_prompt table &rest _)
                       (let* ((metadata (completion-metadata "" table nil))
                              (category (completion-metadata-get metadata 'category))
                              (annotate (completion-metadata-get metadata 'annotation-function)))
                         (pcase category
                           ('omacs-account-provider provider)
                           ('omacs-logout-account
                            (should (equal (all-completions "" table) '("Work (#19)" "Work (#32)")))
                            (should (string-search "Active" (funcall annotate "Work (#19)")))
                            "Work (#32)"))))))
            (call-interactively #'omacs-login)
            (should (equal (omacs-get (omacs-menu-test--wire "login" 0) "providerId") "deepseek"))
            (should (omacs-test-wait-until
                     (lambda () (member (concat "Login failed: " secret) messages))))
            (should-not (omacs-dialog-requests session))
            (should-not (omacs-test-received "extension_ui_response"))
            (setq provider "openai-codex")
            (call-interactively #'omacs-logout)
            (should (equal (omacs-get (omacs-menu-test--wire "get_logout_accounts" 0) "providerId")
                           "openai-codex"))
            (let ((request (omacs-menu-test--wire "logout" 0)))
              (should (equal (omacs-get request "providerId") "openai-codex"))
              (should (= (omacs-get request "credentialId") 32)))
            (should (omacs-test-wait-until
                     (lambda ()
                       (seq-some (lambda (text)
                                   (string-search "still authenticated via another stored credential" text))
                                 messages))))))))))

(ert-deftest omacs-menu-test-todo-edits-use-full-authoritative-lists ()
  (let* ((fixture (omacs-menu-test--recording "sessions-run.jsonl"))
         (recorded (omacs-menu-test--exchange fixture "set_todos"))
         (pending '(:content "Observe" :status "pending"))
         (done '(:content "Observe" :status "completed"))
         (new '(:content "Capture" :status "pending"))
         (phase '(:name "Follow-up" :tasks []))
         (steps `(("A" nil "Probe" [(:name "Probe" :tasks [])])
                  ("a" "Probe" "Observe" [(:name "Probe" :tasks [,pending])])
                  ("RET" "Observe" "Done" [(:name "Probe" :tasks [,done])])
                  ("a" "Probe" "Capture" [(:name "Probe" :tasks [,done ,new])])
                  ("M-p" "Capture" nil [(:name "Probe" :tasks [,new ,done])])
                  ("d" "Capture" nil [(:name "Probe" :tasks [,done])])
                  ("A" nil "Follow-up" [(:name "Probe" :tasks [,done]) ,phase])
                  ("M-p" "Follow-up" nil [,phase (:name "Probe" :tasks [,done])])
                  ("d" "Follow-up" nil [(:name "Probe" :tasks [,done])])))
         (frames (append (omacs-menu-test--startup fixture)
                         (cl-loop for (key _row _input phases) in steps
                                  append (if (equal key "RET") recorded
                                           (omacs-menu-test--reply "set_todos" (list :phases phases)
                                                                  (list :todoPhases phases)))))))
    (omacs-menu-test--with-frames (session frames)
      (let (popup)
        (unwind-protect
            (save-window-excursion
              (with-temp-buffer
                (setq-local omacs-buffer-session session)
                (omacs-todos)
                (setq popup (window-buffer (selected-window))))
              (with-current-buffer popup
                (should (string-search "No todos" (buffer-string)))
                (cl-loop for (key row input phases) in steps for index from 0 do
                         (when row
                           (goto-char (point-min))
                           (search-forward row)
                           (backward-char))
                         (when (equal key "d")
                           (let ((before (buffer-string)))
                             (cl-letf (((symbol-function 'y-or-n-p)
                                        (lambda (prompt)
                                          (should (string-search row prompt))
                                          nil)))
                               (should-error (call-interactively (key-binding (kbd key))) :type 'user-error))
                             (should (equal before (buffer-string)))
                             (should (= index (length (omacs-test-received "set_todos"))))))
                         (cl-letf (((symbol-function 'read-string) (lambda (&rest _) input))
                                   ((symbol-function 'completing-read) (lambda (&rest _) input))
                                   ((symbol-function 'y-or-n-p)
                                    (lambda (prompt) (should (string-search row prompt)) t)))
                           (call-interactively (key-binding (kbd key))))
                         (let* ((expected (json-parse-string (json-serialize phases)))
                                (request (omacs-menu-test--wire "set_todos" index)))
                           (should (omacs-session-json-equal-p (omacs-get request "phases") expected))
                           (should (omacs-test-wait-until
                                    (lambda () (omacs-session-json-equal-p
                                                (omacs-session-todo-phases session) expected)))))
                         (should-not (string-search "No todos" (buffer-string)))
                         (when (equal key "M-p")
                           (should (string-search row (thing-at-point 'line t)))))
                (should (string-search "Probe\n  [done] Observe" (buffer-string)))
                (should-not (string-search "Capture" (buffer-string)))
                (should-not (string-search "Follow-up" (buffer-string)))))
          (when (buffer-live-p popup) (kill-buffer popup)))))))

(ert-deftest omacs-menu-test-todo-status-edit-sends-existing-details-and-notes ()
  (let* ((fixture (omacs-menu-test--recording "sessions-run.jsonl"))
         (startup (omacs-menu-test--startup fixture))
         (state (omacs-get (cdr (nth 2 startup)) "data"))
         (initial (json-parse-string
                   "[{\"name\":\"Probe\",\"tasks\":[{\"content\":\"Observe\",\"status\":\"pending\",\"details\":\"From the agent\",\"notes\":[\"One note\"]}]}]"))
         (frames (append startup (omacs-menu-test--exchange fixture "set_todos"))))
    (puthash "todoPhases" initial state)
    (omacs-menu-test--with-frames (session frames)
      (let (popup)
        (unwind-protect
            (save-window-excursion
              (with-temp-buffer
                (setq-local omacs-buffer-session session)
                (omacs-todos)
                (setq popup (window-buffer (selected-window))))
              (with-current-buffer popup
                (should (string-search "From the agent\n    - One note" (buffer-string)))
                (goto-char (point-min))
                (search-forward "Observe")
                (backward-char)
                (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "Done")))
                  (call-interactively (key-binding (kbd "RET"))))
                (let ((task (omacs-get (omacs-menu-test--wire "set_todos" 0) "phases" 0 "tasks" 0)))
                  (should (equal (omacs-get task "status") "completed"))
                  (should (equal (omacs-get task "details") "From the agent"))
                  (should (equal (omacs-get task "notes") ["One note"])))))
          (when (buffer-live-p popup) (kill-buffer popup)))))))

(ert-deftest omacs-menu-test-model-picker-and-thinking-commands ()
  (omacs-test-with-session (session omacs-menu-test--main)
    (should (omacs-test-wait-until (lambda () (omacs-test-ready-p session))))
    (with-temp-buffer
      (setq-local omacs-buffer-session session)
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (_prompt table _predicate require-match &rest _)
                   (let* ((metadata (completion-metadata "" table nil))
                          (category (completion-metadata-get metadata 'category))
                          (candidates (all-completions "" table))
                          (group (completion-metadata-get metadata 'group-function))
                          (annotate (completion-metadata-get metadata 'annotation-function)))
                     (should require-match)
                     (pcase category
                       ('omacs-model
                        (should (equal candidates '("openai-codex/gpt-6.1-sol"
                                                    "anthropic/claude-opus-5-5"
                                                    "neuralwatt/kimi-k3-fast")))
                        (should (eq (completion-metadata-get metadata 'display-sort-function) #'identity))
                        (dolist (candidate candidates)
                          (should (equal (funcall group candidate nil) "Recent")))
                        (let ((annotation (funcall annotate (car candidates))))
                          (should (string-search "openai-codex" annotation))
                          (should (string-match-p "Roles: default, smol, task, widget (auto), fixer" annotation))
                          (should (string-match-p (regexp-quote "Thinking: low [auto, off, low, medium, high, xhigh, max]")
                                                  annotation))
                          (should (string-match-p "Current" annotation)))
                        (cadr candidates))
                       ('omacs-thinking
                        (should (equal candidates '("off" "auto" "low" "medium" "high" "xhigh" "max")))
                        (should (equal (funcall annotate "low") "  Current"))
                        "low")
                       (_ (ert-fail category)))))))
        (call-interactively #'omacs-select-model)
        (should (omacs-test-wait-until (lambda () (omacs-test-received "set_model"))))
        (let ((request (car (omacs-test-received "set_model"))))
          (should (equal (omacs-get request "provider") "anthropic"))
          (should (equal (omacs-get request "modelId") "claude-opus-5-5"))
          (should-not (omacs-get request "thinkingLevel")))
        (call-interactively #'omacs-set-thinking)
        (call-interactively #'omacs-cycle-thinking)
        (should (omacs-test-wait-until (lambda () (equal (omacs-session-thinking session) "medium"))))
        ;; The recording reset the level before cycling models.
        (omacs-session-request session "set_thinking_level" '(:level "low"))
        (call-interactively #'omacs-cycle-model)
        (should (omacs-test-wait-until (lambda () (omacs-test-received "cycle_model"))))
        (should (equal (omacs-get (car (omacs-test-received "set_thinking_level")) "level") "low"))
        (should (length= (omacs-test-received "cycle_thinking_level") 1))
        (should (length= (omacs-test-received "cycle_model") 1))))))

(ert-deftest omacs-menu-test-model-prefix-sets-selected-model-and-effort-together ()
  (omacs-test-with-session (session omacs-menu-test--main)
    (should (omacs-test-wait-until (lambda () (omacs-test-ready-p session))))
    (with-temp-buffer
      (setq-local omacs-buffer-session session)
      (let ((current-prefix-arg '(4)))
        (cl-letf (((symbol-function 'completing-read)
                   (lambda (_prompt table _predicate _required &rest _)
                     (pcase (completion-metadata-get (completion-metadata "" table nil) 'category)
                       ('omacs-model "openai-codex/gpt-6.1-sol")
                       ('omacs-thinking
                        (should (equal (all-completions "" table)
                                       '("auto" "off" "low" "medium" "high" "xhigh" "max")))
                        "high")))))
          (call-interactively #'omacs-select-model)))
      (should (omacs-test-wait-until (lambda () (omacs-test-received "set_model"))))
      (let ((request (car (omacs-test-received "set_model"))))
        (should (equal (omacs-get request "provider") "openai-codex"))
        (should (equal (omacs-get request "modelId") "gpt-6.1-sol"))
        (should (equal (omacs-get request "thinkingLevel") "high")))
      (should-not (omacs-test-received "set_thinking_level")))))

(ert-deftest omacs-menu-test-model-groups-and-overflow-mark ()
  (let* ((data (omacs-get (seq-find (lambda (frame)
                                    (equal (omacs-get frame "command") "get_model_picker"))
                                  (omacs-test-fixture-frames omacs-menu-test--main "in"))
                         "data"))
         (name "anthropic/claude-opus-5-5"))
    ;; This capture requested only three rows and had no context overflow.
    (puthash "recent" 1 data)
    (puthash "overContext" t (omacs-get data "rows" 1))
    (cl-letf (((symbol-function 'completing-read)
               (lambda (_prompt table &rest _)
                 (let* ((metadata (completion-metadata "" table nil))
                        (group (completion-metadata-get metadata 'group-function))
                        (annotate (completion-metadata-get metadata 'annotation-function)))
                   (should (equal (funcall group "openai-codex/gpt-6.1-sol" nil) "Recent"))
                   (should (equal (funcall group name nil) "anthropic"))
                   (should (equal (funcall group name t) name))
                   (should (string-match-p "Over context limit" (funcall annotate name)))
                   (should-not (string-match-p "Over context limit" (funcall annotate "openai-codex/gpt-6.1-sol")))
                   name))))
      (should (equal (omacs-menu-read-model data) '(:provider "anthropic" :modelId "claude-opus-5-5"))))))

(ert-deftest omacs-menu-test-slash-picker-inserts-and-runs ()
  (omacs-test-with-session (session "prompt-lifecycle-local.jsonl")
    (should (omacs-test-wait-until (lambda () (omacs-test-ready-p session))))
    (let ((choice "/add-dir")
          (omacs-save-before-send nil))
      (unwind-protect
          (with-temp-buffer
            (setq-local omacs-buffer-session session)
            (omacs-composer-buffer session t)
            (cl-letf (((symbol-function 'completing-read)
                       (lambda (_prompt table _predicate require-match &rest _)
                         (let* ((metadata (completion-metadata "" table nil))
                                (group (completion-metadata-get metadata 'group-function))
                                (annotation (completion-metadata-get metadata 'annotation-function)))
                           (should require-match)
                           (should (eq (completion-metadata-get metadata 'category) 'omacs-slash-command))
                           (should (member choice (all-completions "" table)))
                           (should (equal (funcall group choice nil) "builtin"))
                           (when (equal choice "/add-dir")
                             (let ((text (funcall annotation choice)))
                               (should (string-match-p "<path>" text))
                               (should (string-match-p "builtin" text))
                               (should (string-match-p "Add a workspace directory" text))))
                           choice))))
              (call-interactively #'omacs-slash-command)
              (should (equal (omacs-composer-text session) "/add-dir "))
              (should-not (omacs-test-received "prompt"))
              (setq choice "/context")
              (call-interactively #'omacs-slash-command)
              (should (omacs-test-wait-until (lambda () (omacs-test-received "prompt"))))
              (should (equal (omacs-get (car (omacs-test-received "prompt")) "message") "/context"))
              (should (equal (omacs-composer-text session) "/add-dir "))))
        (when-let* ((buffer (omacs-session-composer-buffer session)))
          (kill-buffer buffer))))))

(ert-deftest omacs-menu-test-todos-popup-follows-the-session-tasks ()
  (omacs-test-with-session (session "turn-stream-todo.jsonl")
    (should (omacs-test-wait-until (lambda () (omacs-test-ready-p session))))
    (let (popup)
      (unwind-protect
          (save-window-excursion
            (with-temp-buffer
              (setq-local omacs-buffer-session session)
              (call-interactively #'omacs-todos)
              (setq popup (window-buffer (selected-window)))
              (with-current-buffer popup
                (should buffer-read-only)
                (should (string-match-p "No todos" (buffer-string))))
              (omacs-session-prompt session "Create and complete one todo.")
              (should (omacs-test-wait-until
                         (lambda ()
                           (with-current-buffer popup
                             (string-match-p "Tiny\n  \\[done\\] One task" (buffer-string))))))
              (with-current-buffer popup
                (let ((inhibit-read-only t))
                  (goto-char (point-max))
                  (insert "Stale row"))
                (call-interactively (key-binding (kbd "g")))
                (should (string-search "One task" (buffer-string)))
                (should-not (string-search "Stale row" (buffer-string))))))
        (when (buffer-live-p popup) (kill-buffer popup))))))

(ert-deftest omacs-menu-test-transient-keeps-command-map-keys ()
  (omacs-test-with-session (session omacs-menu-test--main)
    (should (omacs-test-wait-until (lambda () (omacs-session-idle-p session))))
    ;; Some Transient versions filter conditional suffixes during enumeration.
    (let ((suffixes (cl-letf (((symbol-function 'transient-scope)
                               (lambda (&rest _) (cons (current-buffer) session))))
                      (transient-suffixes 'omacs-menu)))
          (by-command (make-hash-table :test #'eq))
          (by-key (make-hash-table :test #'equal)))
      (dolist (suffix suffixes)
        (when-let* ((command (get (oref suffix command) 'omacs-menu--command)))
          (should-not (gethash command by-command))
          (should-not (gethash (oref suffix key) by-key))
          (puthash (oref suffix key) command by-key)
          (puthash command suffix by-command)))
      (map-keymap (lambda (key binding)
                    (let ((command (cdr binding)))
                      (unless (eq command 'omacs-menu)
                        (should (equal (oref (gethash command by-command) key)
                                       (key-description (vector key)))))))
                  omacs-command-map)
      (dolist (command '(omacs-continue omacs-deliver-queue omacs-rename-session
                         omacs-cycle-model omacs-set-thinking omacs-compact omacs-export
                         omacs-interrupt-and-send omacs-resolve-conflict
                         omacs-tree omacs-rewind omacs-branch omacs-fork omacs-label
                         omacs-agents omacs-btw omacs-goal omacs-login omacs-logout
                         omacs-toggle-steering-mode omacs-toggle-follow-up-mode
                         omacs-toggle-interrupt-mode omacs-toggle-auto-retry
                         omacs-toggle-auto-compaction omacs-toggle-fast-mode omacs-toggle-slow-mode))
        (should (gethash command by-command)))
      (dolist (command '(omacs-compact omacs-resolve-conflict omacs-goal omacs-login omacs-logout))
        (unless (commandp command)
          (should (oref (gethash command by-command) inapt)))))))

(ert-deftest omacs-menu-test-transient-dispatches-to-the-originating-session ()
  (omacs-test-with-session (session omacs-menu-test--main)
    (should (omacs-test-wait-until (lambda () (omacs-test-ready-p session))))
    (let ((transient-show-popup nil)
          (omacs-project-root-function (lambda (_) temporary-file-directory)))
      (cl-letf (((symbol-function 'omacs-goal) nil))
        (save-window-excursion
          (with-temp-buffer
            (switch-to-buffer (current-buffer))
            (setq-local omacs-buffer-session session)
            (use-local-map (make-sparse-keymap))
            (local-set-key (kbd "C-c .") #'omacs-menu)
            (execute-kbd-macro (kbd "C-c ."))
            (unwind-protect
                (progn
                  ;; The picker must not resolve the changed buffer association.
                  (kill-local-variable 'omacs-buffer-session)
                  (execute-kbd-macro (kbd "G"))
                  (cl-letf (((symbol-function 'completing-read)
                             (lambda (&rest _) "openai-codex/gpt-6.1-sol")))
                    (execute-kbd-macro (kbd "m")))
                  (should-not (local-variable-p 'omacs-buffer-session))
                  (should (omacs-test-wait-until (lambda () (omacs-test-received "set_model")))))
              (when (eq (key-binding (kbd "C-g")) #'transient-quit-one)
                (execute-kbd-macro (kbd "C-g"))))))))))

(ert-deftest omacs-menu-test-export-without-usable-local-path-has-no-open-action ()
  (let* ((fixture (omacs-menu-test--recording "sessions-run.jsonl"))
         (frames (append (omacs-menu-test--startup fixture)
                         (omacs-menu-test--reply "export_html" nil nil)
                         (omacs-menu-test--reply "export_html" nil '(:path "/ssh:host:/remote/report.html"))
                         (omacs-menu-test--reply "export_html" nil '(:path "https://example.org/report.html"))
                         (omacs-menu-test--reply "export_html" nil '(:path "a\0b.html")))))
    (omacs-menu-test--with-frames (session frames)
      (let ((buffer (omacs-transcript-buffer session t)))
        (unwind-protect
            (with-current-buffer buffer
              (dotimes (i 4)
                (omacs-export)
                (should
                 (omacs-test-wait-until
                  (lambda ()
                    (omacs-transcript-flush buffer)
                    (= (1+ i) (how-many "Exported" (point-min) (point-max)))))))
              (should-not (string-search "[Open HTML in browser]" (buffer-string))))
          (kill-buffer buffer))))))

(ert-deftest omacs-menu-test-transient-confirms-background-stop ()
  (omacs-test-with-session (session omacs-menu-test--main)
    (should (omacs-test-wait-until (lambda () (omacs-test-ready-p session))))
    (omacs-session--receive session (json-parse-string "{\"type\":\"agent_start\"}"))
    (omacs-session--receive session
                            (json-parse-string "{\"type\":\"agent_end\",\"isTerminal\":false,\"awaitingAsyncWork\":true}"))
    (should (eq 'waiting (omacs-session-activity session)))
    (let ((transcript (omacs-transcript-buffer session t))
          (transient-show-popup nil)
          (allow nil)
          (question-count 0))
      (unwind-protect
          (save-window-excursion
            (switch-to-buffer transcript)
            (cl-letf (((symbol-function 'y-or-n-p)
                       (lambda (question)
                         (cl-incf question-count)
                         (should (string-search "background work" question))
                         allow)))
              (execute-kbd-macro (kbd "? x"))
              (should (= 1 question-count))
              (should (omacs-session-live-p session))
              (setq allow t)
              (execute-kbd-macro (kbd "? x"))
              (should (= 2 question-count)))
            (should (omacs-test-wait-until (lambda () (not (omacs-session-live-p session))))))
        (kill-buffer transcript)))))

(ert-deftest omacs-menu-test-transient-confirms-approval-denial-and-working-stop ()
  (dolist (test '(("y" . "Approve") ("N" . "Deny") ("x")))
    (omacs-test-with-session (session "host-ui-approvals-rpc-ui.jsonl")
      (should (omacs-test-wait-until (lambda () (omacs-test-ready-p session))))
      (omacs-session-prompt session "A turn that asks for approval")
      (should (omacs-test-wait-until (lambda () (omacs-dialog-requests session))))
      (let ((transcript (omacs-transcript-buffer session t))
            (transient-show-popup nil)
            (use-short-answers t)
            (allow nil)
            questions)
        (unwind-protect
            (save-window-excursion
              (switch-to-buffer transcript)
              (let ((confirm (lambda (question)
                               (push question questions)
                               (should (string-search "write" question))
                               (should (string-search "Path: trial.txt" question))
                               allow)))
                (cl-letf (((symbol-function 'yes-or-no-p)
                           (lambda (question)
                             (should-not use-short-answers)
                             (funcall confirm question)))
                          ((symbol-function 'y-or-n-p)
                           (if (cdr test) (lambda (_) (ert-fail "Approval needs a full answer")) confirm)))
                  (execute-kbd-macro (kbd (concat "? " (car test))))
                  (should (= 1 (length questions)))
                  (should (omacs-session-live-p session))
                  (should (omacs-dialog-requests session))
                  (should-not (omacs-test-received "extension_ui_response"))
                  (setq allow t)
                  (execute-kbd-macro (kbd (concat "? " (car test))))
                  (should (= 2 (length questions)))))
              (if-let* ((value (cdr test)))
                  (progn
                    (should (omacs-test-wait-until (lambda () (omacs-test-received "extension_ui_response"))))
                    (should (equal (omacs-get (car (omacs-test-received "extension_ui_response")) "value") value)))
                (should (omacs-test-wait-until (lambda () (not (omacs-session-live-p session)))))
                (should-not (omacs-test-received "extension_ui_response"))))
          (when (buffer-live-p transcript) (kill-buffer transcript)))))))

(provide 'omacs-menu-test)
;;; omacs-menu-test.el ends here
