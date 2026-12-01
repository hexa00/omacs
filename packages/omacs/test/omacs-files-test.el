;;; omacs-files-test.el --- Edited-file ledger replay tests  -*- lexical-binding: t; -*-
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
;;
;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; The replay process emits recorded frames but never executes its tools.
;; Simulate the recorded mutations on real files, at tool execution start.
;; Scenarios: replay the recorded shell rewrite in a Git project.  The
;; renamed row still has its tool result, but says "edited since".  In a
;; second replay, let the shell also rewrite an already dirty tracked file,
;; create an untracked file, and delete a tracked file.  The changed-files
;; view shows three additional "?" rows and counts them as unreviewed; it
;; does not count a pre-existing dirty file or an Emacs save during the run.
;; Repeat without Git: the named rows remain and none of the shell-only
;; paths receives a row.  Turn and session review show the three shell
;; changes against Git; reverting them points to Magit and leaves disk alone.

;;; Code:

(require 'omacs-test)
(require 'omacs-files)

(defconst omacs-files-test--mutations "turn-stream-mutations.jsonl")
(defconst omacs-files-test--mutation-prefix "/tmp/omacs-probe/turn-stream/work/")
(defconst omacs-files-test--many-lines
  (mapconcat (lambda (n) (format "line%02d\n" n)) (number-sequence 1 12)))

(defun omacs-files-test--project-fixture (fixture prefix)
  "Copy FIXTURE, rebasing recorded paths under PREFIX or a list of prefixes."
  (let ((path (expand-file-name "../replay.jsonl")))
    (with-temp-file path
      (insert-file-contents (expand-file-name fixture omacs-test-fixture-directory))
      (dolist (from (if (listp prefix) prefix (list prefix)))
        (goto-char (point-min))
        (while (search-forward from nil t)
          (replace-match omacs-test-project-directory t t))))
    path))

(defun omacs-files-test--shell-rewrite (session _frame)
  "Replay the recorded shell rewrite in SESSION's project."
  (let ((file (expand-file-name "renamed.txt" (omacs-session-root session))))
    (when (file-exists-p file)
      (omacs-test-write-bytes file "bee-again\n"))))

(cl-defmacro omacs-files-test--with-replay ((session fixture &optional prefix leave-disk) &rest body)
  "Run BODY with SESSION replaying FIXTURE, rebasing paths under PREFIX.
With LEAVE-DISK, do not simulate the recorded tool calls."
  (declare (indent 1))
  (let ((name (make-symbol "fixture")))
    `(let* ((,name ,fixture)
            (process-environment
             ;; Give the initial asynchronous Git scan time before the
             ;; recorded final tool executes, without running nested filters.
             (if (and (equal ,name omacs-files-test--mutations)
                      (not (getenv "OMACS_FAKE_DELAY_SCALE")))
                 (cons "OMACS_FAKE_DELAY_SCALE=0.05" process-environment)
               process-environment))
            (omacs-files--ledgers (make-hash-table :test #'equal))
            (omacs-session--frame-handlers (copy-hash-table omacs-session--frame-handlers))
            (omacs-session--subagent-handlers (copy-hash-table omacs-session--subagent-handlers)))
       (unless ,leave-disk
         (omacs-test-simulate-disk-effects ,name #'omacs-files-test--shell-rewrite))
       (omacs-test-with-session (,session (omacs-files-test--project-fixture ,name ,prefix))
         (unwind-protect
             (progn
               (should (omacs-test-wait-until (lambda () (omacs-test-ready-p ,session))))
               ,@body)
           (omacs-test--cleanup-session ,session)
           (dolist (buffer (buffer-list))
             (let ((file (buffer-file-name buffer)))
               (when (or (eq (buffer-local-value 'omacs-buffer-session buffer) ,session)
                         (and file (string-prefix-p omacs-test-project-directory file)))
                 (with-current-buffer buffer (set-buffer-modified-p nil))
                 (kill-buffer buffer)))))))))

(defun omacs-files-test--prompt (session)
  "Prompt SESSION and wait for the recorded exchange to finish."
  (let ((ticket (omacs-session-prompt session "Replay the recorded tool turn.")))
    (should (omacs-test-wait-until
             (lambda () (and (eq (omacs-ticket-state ticket) 'completed)
                             (eq (omacs-session-activity session) 'idle)))))))

(defun omacs-files-test--mutations ()
  "Return the first write, first edit, multi-file edit and rename call ids."
  (let* ((ends (omacs-test-fixture-frames omacs-files-test--mutations "in"))
         (records (seq-filter (lambda (frame)
                                (and (equal (omacs-get frame "type") "tool_execution_end")
                                     (member (omacs-get frame "toolName") '("write" "edit"))))
                              ends)))
    (mapcar (lambda (index) (omacs-get (nth index records) "toolCallId")) '(0 1 3 4))))

(ert-deftest omacs-files-test-recorded-mutations ()
  (omacs-files-test--with-replay (session omacs-files-test--mutations omacs-files-test--mutation-prefix)
    (omacs-files-test--prompt session)
    (pcase-let* ((`(,write ,single ,multi ,rename) (omacs-files-test--mutations))
                 (ledger (omacs-ledger session))
                 (a (omacs-ledger-entry ledger "a.txt"))
                 (b (omacs-ledger-entry ledger "renamed.txt"))
                 (first (car (omacs-ledger-edits-of-call ledger write)))
                 (change (car (omacs-ledger-edits-of-call ledger single)))
                 (both (omacs-ledger-edits-of-call ledger multi))
                 (last (omacs-ledger-edits-of-call ledger rename)))
      (should (equal (omacs-ledger-entries ledger) (list a b)))
      (should (eq (omacs-ledger-edit-operation first) 'create))
      (should (equal (omacs-ledger-edit-after first) omacs-files-test--many-lines))
      (should (equal (omacs-ledger-edit-baseline change) (cons 'old-text omacs-files-test--many-lines)))
      (should (= 2 (omacs-ledger-edit-line change)))
      (should (equal (mapcar #'omacs-ledger-edit-entry both) (list a b)))
      (should (equal (mapcar #'omacs-ledger-edit-operation last) '(rename delete)))
      (should (eq (omacs-ledger-entry-state a) 'deleted))
      (should (eq (omacs-ledger-entry-state b) 'renamed))
      (should-not (omacs-ledger-entry ledger "b.txt"))
      (should (equal (omacs-ledger-entry-previous-path b) (expand-file-name "b.txt")))
      (should (equal (omacs-ledger-baseline a 1) '(none)))
      (should (equal (omacs-ledger-baseline b) '(none)))
      (should (eq (omacs-ledger-entry-agent-hash a) :absent))
      (should (equal (omacs-ledger-entry-agent-hash b) (secure-hash 'sha256 "BEE\n")))
      (should (string-match-p "edited since" (aref (cadr (omacs-files--row session b)) 6)))
      (should (equal (omacs-ledger-summary session)
                     '(:files 2 :unreviewed 2 :added 17 :removed 16 :unseen 7))))))

(ert-deftest omacs-files-test-snapshot-captured-before-final-arguments ()
  (omacs-files-test--with-replay (session omacs-files-test--mutations omacs-files-test--mutation-prefix)
    (let ((old (unibyte-string ?x 195 169 13 10))
          (file (expand-file-name "a.txt"))
          landed)
      (omacs-test-write-bytes file old)
      (omacs-session-add-frame-handler
       "message_update"
       (lambda (_ frame)
         (when (and (not landed) (equal (omacs-get frame "assistantMessageEvent" "delta") "\",\""))
           ;; The write path just completed, long before its content or toolcall_end.
           (setq landed t)
           (omacs-test-write-bytes file omacs-files-test--many-lines))))
      (omacs-files-test--prompt session)
      (should landed)
      (should (equal (omacs-ledger-baseline (omacs-ledger-entry (omacs-ledger session) file))
                     (cons 'snapshot old))))))

(defun omacs-files-test--commit-files (files)
  "Create a disposable Git HEAD containing the path/bytes pairs in FILES."
  (unless (executable-find "git") (ert-skip "Git is unavailable"))
  (let ((process-environment (copy-sequence process-environment)))
    (setenv "GIT_CONFIG_NOSYSTEM" "1")
    (setenv "GIT_CONFIG_GLOBAL" "/dev/null")
    (dolist (file files)
      (omacs-test-write-bytes (car file) (cdr file)))
    (dolist (args (list '("init" "-q" "--template=") (cons "add" (cons "--" (mapcar #'car files)))
                       '("-c" "user.name=Om Test" "-c" "user.email=test@example.invalid"
                         "-c" "commit.gpgsign=false" "commit" "-qm" "Recorded baseline")))
      (should (equal 0 (apply #'call-process "git" nil nil nil args))))))

(defun omacs-files-test--commit (file bytes)
  "Create a disposable Git HEAD containing FILE with literal BYTES."
  (omacs-files-test--commit-files (list (cons file bytes))))

(defun omacs-files-test--prepare-shell (session git)
  "Prepare opaque shell-only paths for SESSION, with a HEAD if GIT."
  (let ((tracked '(("rewrite.txt" . "head\n") ("delete.txt" . "before deletion\n")
                   ("user-save.txt" . "saved before\n") ("b.txt" . "original B\n"))))
    (if git
        (omacs-files-test--commit-files tracked)
      (dolist (file tracked)
        (omacs-test-write-bytes (car file) (cdr file)))))
  (omacs-test-write-bytes "rewrite.txt" "dirty\n")
  (omacs-test-write-bytes "untouched.txt" "already dirty\n")
  (let ((visitor (find-file-noselect (expand-file-name "user-save.txt"))))
    (omacs-session-add-frame-handler
     "tool_execution_start"
     (lambda (_ frame)
       (when (equal "bash" (omacs-get frame "toolName"))
         (when git
           (should (omacs-files--git-run-before (omacs-session-get session :files-git-run))))
         (let* ((default-directory (omacs-session-root session))
                (make-backup-files nil)
                (before (file-attribute-modification-time (file-attributes "rewrite.txt"))))
           (should (= 0 (call-process "sh" nil nil nil "-c"
                                      "printf 'shell\\n' > rewrite.txt
                                       printf 'untracked\\n' > './~new space.txt'
                                       rm -- delete.txt")))
           ;; The already-dirty rewrite has the same size and porcelain state.
           (set-file-times "rewrite.txt" (time-add before 2))
           (with-current-buffer visitor
             (erase-buffer)
             (insert "saved in Emacs during the run\n")
             (save-buffer))))))))

(defun omacs-files-test--await-shell-baselines (session)
  "Wait for SESSION's shell changes to be ready to review."
  (should
   (omacs-test-wait-until
    (lambda ()
      (let* ((ledger (omacs-ledger session))
             (rewritten (omacs-ledger-entry ledger "rewrite.txt"))
             (deleted (omacs-ledger-entry ledger "delete.txt")))
        (and rewritten deleted
             (equal (omacs-ledger-baseline rewritten) '(git . "head\n"))
             (equal (omacs-ledger-baseline deleted) '(git . "before deletion\n"))
             (omacs-ledger-entry ledger "./~new space.txt")))))))

(ert-deftest omacs-files-test-shell-reconciles-only-in-git ()
  (dolist (git '(t nil))
    (save-window-excursion
      (omacs-files-test--with-replay (session omacs-files-test--mutations omacs-files-test--mutation-prefix)
        (omacs-files-test--prepare-shell session git)
        (omacs-files-test--prompt session)
        (when git (omacs-files-test--await-shell-baselines session))
        (let* ((summary (omacs-ledger-summary session))
               (omacs-buffer-session session))
          (should (= (plist-get summary :files) (if git 5 2)))
          (should (= (plist-get summary :unreviewed) (if git 5 2)))
          (omacs-changed-files)
          (with-current-buffer (omacs-session-get session :files-buffer)
            (should (string-match-p (if git "5 files.*5 unreviewed" "2 files.*2 unreviewed")
                                    (string-join (seq-filter #'stringp header-line-format))))
            (goto-char (point-min))
            (should (re-search-forward "^ R .*renamed\\.txt.*edited since" nil t))
            (dolist (path '("rewrite.txt" "~new space.txt" "delete.txt"))
              (goto-char (point-min))
              (should (eq (not (null (re-search-forward
                                      (concat "^ \\? .*" (regexp-quote path) ".*turn 1.*no tool result")
                                      nil t)))
                          git)))
            (should-not (string-match-p "user-save\\.txt\\|untouched\\.txt\\|\\? .*b\\.txt"
                                        (buffer-string))))
          (should (file-exists-p (expand-file-name "./~new space.txt")))
          (should-not (file-exists-p (expand-file-name "delete.txt"))))))))

(ert-deftest omacs-files-test-shell-scan-reports-truncation ()
  (let ((omacs-files--git-status-limit 1))
    (omacs-files-test--with-replay (session omacs-files-test--mutations omacs-files-test--mutation-prefix)
      (omacs-files-test--prepare-shell session t)
      (omacs-files-test--prompt session)
      (should (omacs-test-wait-until
               (lambda () (string-match-p "Git reconciliation limited to 1 paths"
                                          (or (omacs-files--header session) "")))))
      (should-not (omacs-ledger-entry (omacs-ledger session) "./~new space.txt")))))

(ert-deftest omacs-files-test-late-snapshot-falls-back-to-git ()
  (omacs-files-test--with-replay (session omacs-files-test--mutations omacs-files-test--mutation-prefix)
    (let ((head "committed\r\n")
          (file (expand-file-name "a.txt")))
      (omacs-files-test--commit file head)
      (omacs-test-write-bytes file omacs-files-test--many-lines)
      (omacs-files-test--prompt session)
      (should (omacs-test-wait-until
               (lambda ()
                 (equal (omacs-ledger-baseline (omacs-ledger-entry (omacs-ledger session) file))
                        (cons 'git head))))))))

(ert-deftest omacs-files-test-snapshot-budgets ()
  (pcase-dolist (`(,a ,b ,limit ,total ,expected-a ,expected-b)
                '(("above" "bed" 4 20 (none) (snapshot . "bed"))
                  ("oak" "bed" 4 5 (snapshot . "oak") (none))))
    (let ((omacs-baseline-max-file-bytes limit)
          (omacs-baseline-max-total-bytes total))
      (omacs-files-test--with-replay (session omacs-files-test--mutations omacs-files-test--mutation-prefix)
        (omacs-test-write-bytes (expand-file-name "a.txt") a)
        (omacs-test-write-bytes (expand-file-name "b.txt") b)
        (omacs-files-test--prompt session)
        (let ((ledger (omacs-ledger session)))
          (should (equal (omacs-ledger-baseline (omacs-ledger-entry ledger "a.txt")) expected-a))
          (should (equal (omacs-ledger-baseline (omacs-ledger-entry ledger "renamed.txt")) expected-b)))))))

(ert-deftest omacs-files-test-abandoned-call-returns-its-snapshot-budget ()
  "A write call that a restarted message abandons does not use up the budget.
omp sends a second `start' when a provider replays a message.  The call of
the first attempt never runs, so the snapshot taken for it is given back."
  (let ((omacs-baseline-max-total-bytes 4))
    (omacs-files-test--with-replay (session omacs-files-test--mutations omacs-files-test--mutation-prefix)
      (omacs-test-write-bytes (expand-file-name "held.txt") "oak")
      (omacs-test-write-bytes (expand-file-name "a.txt") "bed")
      (cl-flet ((update (&rest event)
                  (omacs-session--receive
                   session (json-parse-string
                            (json-serialize
                             `(:type "message_update" :messageId "replayed"
                               :message (:role "assistant") :assistantMessageEvent ,event))))))
        (update :type "toolcall_start" :contentIndex 0
                :block '(:type "toolCall" :id "abandoned" :name "write" :arguments ()))
        (update :type "toolcall_delta" :contentIndex 0 :delta "{\"path\":\"held.txt\",\"")
        (update :type "start" :message '(:role "assistant" :content [])))
      ;; The recorded turn writes a.txt: its three bytes fit only if the
      ;; three of held.txt came back.
      (omacs-files-test--prompt session)
      (should (equal (omacs-ledger-baseline (omacs-ledger-entry (omacs-ledger session) "a.txt"))
                     '(snapshot . "bed"))))))

(ert-deftest omacs-files-test-binary-symlink-ledger-row ()
  (omacs-files-test--with-replay (session "host-ui-approvals-rpc-ui.jsonl" "/tmp/omacs-probe/host-ui/work/")
    (let* ((binary (unibyte-string 0 255 ?x))
           (target (expand-file-name "opaque.bin"))
           (link (expand-file-name "trial.txt")))
      (omacs-test-write-bytes target binary)
      (make-symbolic-link target link)
      (omacs-session-add-frame-handler
       "extension_ui_request"
       (lambda (current frame)
         (when (equal (omacs-get frame "method") "select")
           (omacs-session-send current (list :type "extension_ui_response"
                                             :id (omacs-get frame "id")
                                             :value (omacs-get frame "options" 0))))))
      (omacs-files-test--prompt session)
      (let* ((ledger (omacs-ledger session))
             (entry (omacs-ledger-entry ledger link))
             (row (cadr (omacs-files--row session entry))))
        (should (eq entry (omacs-ledger-entry ledger target)))
        (should (equal (omacs-ledger-entries ledger) (list entry)))
        (should (equal (omacs-ledger-baseline entry) (cons 'snapshot binary)))
        (should (equal (aref row 1) "trial.txt"))
        (should (equal (aref row 2) "5 B"))
        (should (string-match-p (substring (secure-hash 'sha256 "hello") 0 12) (aref row 6)))))))

(ert-deftest omacs-files-test-resync-and-session-identity ()
  (omacs-files-test--with-replay (session omacs-files-test--mutations omacs-files-test--mutation-prefix)
    (let ((file (expand-file-name "a.txt")))
      (omacs-files-test--commit file "commit\n")
      (omacs-test-write-bytes file "working\n")
      (omacs-files-test--prompt session)
      (let* ((id (omacs-session-id session))
             (ledger (omacs-ledger session))
             (entry (omacs-ledger-entry ledger file)))
        (omacs-ledger-mark-reviewed entry)
        (omacs-session--set-identity session :id "another-session")
        (should-not (omacs-ledger-entries (omacs-ledger session)))
        (omacs-session--set-identity session :id id)
        (should (eq ledger (omacs-ledger session)))
        (should (eq :absent (omacs-ledger-entry-reviewed-hash entry)))
        (should (equal (omacs-ledger-baseline entry) '(snapshot . "working\n")))
        ;; A fresh Emacs has no ledger cache, but omp still returns its journal.
        (remhash id omacs-files--ledgers)
        (omacs-session-resync session)
        (should (omacs-test-wait-until
                 (lambda () (and (not (omacs-session-sync session))
                                 (= 2 (length (omacs-ledger-entries (omacs-ledger session))))))))
        (pcase-let* ((`(,_ ,single . ,_) (omacs-files-test--mutations))
                     (rebuilt (omacs-ledger session))
                     (delete-entry (omacs-ledger-entry rebuilt file))
                     (edit (car (omacs-ledger-edits-of-call rebuilt single))))
          (should-not (omacs-ledger-entry-reviewed-hash delete-entry))
          (should (eq (omacs-ledger-entry-state delete-entry) 'deleted))
          (should (omacs-test-wait-until
                   (lambda () (equal (omacs-ledger-baseline delete-entry) '(git . "commit\n")))))
          (should (equal (omacs-ledger-edit-baseline edit) (cons 'old-text omacs-files-test--many-lines)))
          (should (numberp (omacs-ledger-edit-time edit))))))))

(defun omacs-files-test--replay-command (session frame command)
  "Send the recorded COMMAND FRAME to SESSION and wait for its response."
  (let (done error params)
    (maphash (lambda (key value)
               (unless (member key '("id" "type"))
                 (setq params (plist-put params (intern (concat ":" key)) value))))
             frame)
    (omacs-session-request session command params
                           :then (lambda (&rest _) (setq done t))
                           :else (lambda (reason _) (setq error reason done t)))
    (should (omacs-test-wait-until (lambda () done)))
    (should-not error)
    (should (omacs-test-wait-until (lambda () (not (omacs-session-sync session)))))))

(ert-deftest omacs-files-test-recorded-child-write ()
  (let ((fixture "sessions-run.jsonl"))
    (omacs-files-test--with-replay
        (session fixture '("/tmp/omacs-probe/sessions/work/" "/tmp/omacs-probe/sessions/sessions/"))
      (catch 'wrote
        (dolist (frame (omacs-test-fixture-frames fixture "out"))
          (let ((command (omacs-get frame "type")))
            (cond
             ((equal command "prompt")
              (omacs-files-test--prompt session)
              (when (omacs-ledger-entry (omacs-ledger session) "child.txt") (throw 'wrote t)))
             ((member command '("new_session" "set_label" "fork" "switch_session" "navigate_tree"
                                "branch" "export_html" "btw"))
              (omacs-files-test--replay-command session frame command))))))
      (let ((entry (omacs-ledger-entry (omacs-ledger session) "child.txt")))
        (should entry)
        (let ((edit (car (omacs-ledger-entry-edits entry))))
          (should (equal (omacs-ledger-edit-agent edit) "FileWriter"))
          (should (equal (omacs-ledger-edit-after edit) "child-ok"))
          (should (eq (omacs-ledger-entry-state entry) 'created)))))))

(ert-deftest omacs-files-test-child-text-is-not-an-edit ()
  (omacs-files-test--with-replay (session "recorded-subagent-events.jsonl")
    (omacs-files-test--prompt session)
    (should-not (omacs-ledger-entries (omacs-ledger session)))))

(ert-deftest omacs-files-refresh-visitors-after-editor-restore ()
  (omacs-test-with-replay ("selftest-run.jsonl")
    (let* ((original (expand-file-name "original.txt"))
           (renamed (expand-file-name "renamed.txt"))
           (buffer (progn
                     (write-region "before\n" nil original nil 'silent)
                     (find-file-noselect original))))
      (unwind-protect
          (with-current-buffer buffer
            (delete-file original)
            (omacs-files-refresh-visitors original)
            (should (equal "before\n" (buffer-string)))
            (write-region "restored\n" nil original nil 'silent)
            (omacs-files-refresh-visitors original)
            (should (equal "restored\n" (buffer-string)))
            (rename-file original renamed)
            (omacs-files-refresh-visitors original renamed)
            (should (equal renamed buffer-file-name))
            (insert "unsaved ")
            (write-region "disk only\n" nil renamed nil 'silent)
            (omacs-files-refresh-visitors renamed)
            (should (string-search "unsaved " (buffer-string))))
        (with-current-buffer buffer (set-buffer-modified-p nil))
        (kill-buffer buffer)))))

(defun omacs-files-test--tool-frame (session name id type &rest fields)
  "Deliver tool NAME's wire frame TYPE in SESSION for ID with FIELDS."
  (omacs-session--receive
   session (json-parse-string
            (json-serialize (append (list :type type :toolName name :toolCallId id) fields))
            :null-object nil :false-object nil)))

(defun omacs-files-test--tool-start (session name id &optional args)
  "Start tool NAME with ID and ARGS in SESSION."
  (omacs-files-test--tool-frame session name id "tool_execution_start" :args (or args :null)))

(defun omacs-files-test--tool-result (session name id details)
  "Deliver tool NAME's successful result DETAILS in SESSION for ID."
  (omacs-files-test--tool-frame session name id "tool_execution_end" :result (list :details details)))

(defun omacs-files-test--write (session id name bytes)
  "Replay a live write of BYTES to NAME in SESSION under ID."
  (omacs-files-test--tool-start session "write" id
                                (list :path name :content (decode-coding-string bytes 'utf-8-unix)))
  (omacs-test-write-bytes name bytes)
  (omacs-files-test--tool-result session "write" id (list :resolvedPath name)))

(defun omacs-files-test--history-fixture (tool id args details)
  "Write a replay with one historic result DETAILS for TOOL, ID and ARGS."
  (omacs-test-synthetic-fixture
   '("out" (:type "get_messages_page" :id "history") t)
   `("in" (:type "response" :command "get_messages_page" :id "history" :success t
           :data (:messages
                  [(:role "user" :content [(:type "text" :text "Change the file")])
                   (:role "assistant" :content [(:type "toolCall" :name ,tool :id ,id :arguments ,args)])
                   (:role "toolResult" :toolName ,tool :toolCallId ,id :details ,details
                    :content [(:type "text" :text "File changed")] :timestamp 1760000000000)])))))

(ert-deftest omacs-files-test-tool-result-syncs-hard-link-visitors ()
  (omacs-files-test--with-replay (session "selftest-run.jsonl")
    (let ((file (expand-file-name "target.txt"))
          (link (expand-file-name "alias.txt")))
      (omacs-test-write-bytes file "before\n")
      (add-name-to-file file link)
      (let ((visitor (find-file-noselect link))
            (ledger (omacs-ledger session)))
        (cl-flet ((mutate (id text)
                         (omacs-files-test--tool-start session "write" id (list :path file :content text))
                         ;; An in-place write keeps the inode shared by both paths.
                         (write-region text nil file nil 'silent)
                         (omacs-files-test--tool-result session "write" id (list :resolvedPath file))))
          (mutate "clean" "agent edit\n")
          ;; Wait for the result refresh itself; no settle/resync event.
          (should (omacs-test-wait-until
                   (lambda () (equal (with-current-buffer visitor (buffer-string)) "agent edit\n"))))
          (with-current-buffer visitor (insert "unsaved "))
          (mutate "dirty" "new agent edit\n")
          (should (omacs-ledger-entry-conflict (omacs-ledger-entry ledger file)))
          (should (buffer-modified-p visitor))
          (should (equal (with-current-buffer visitor (buffer-string)) "unsaved agent edit\n")))))))

(ert-deftest omacs-files-test-follow-obeys-native-local-variable-policy ()
  (omacs-test-with-replay ("selftest-run.jsonl")
    (let ((file (expand-file-name "eval.el"))
          (lexical (expand-file-name "lexical.el"))
          (python (expand-file-name "coding.py"))
          (local (expand-file-name "dir/tabs.txt"))
          (recovery (expand-file-name "#eval.el#"))
          (auto-save-file-name-transforms nil)
          (kill-buffer-delete-auto-save-files t)
          (enable-local-eval 'maybe)
          (enable-local-variables t)
          (find-file-hook nil))
      (omacs-test-write-bytes file ";; -*- lexical-binding: t; eval: (error \"not accepted\"); -*-\n")
      (omacs-test-write-bytes recovery "unsaved work from an earlier process\n")
      (make-directory (file-name-directory local))
      (omacs-test-write-bytes lexical ";;; -*- lexical-binding: t; -*-\n")
      (omacs-test-write-bytes python "# -*- coding: utf-8 -*-\n")
      (omacs-test-write-bytes "dir/.dir-locals.el" "((text-mode . ((indent-tabs-mode . nil))))\n")
      (omacs-test-write-bytes local "ordinary text\n")
      (cl-letf (((symbol-function 'hack-local-variables-confirm)
                 (lambda (&rest _) (ert-fail "Follow reached the actual confirmation"))))
        (should-not (omacs-files--follow-visit file))
        (should-not (find-buffer-visiting file))
        (should (equal (with-temp-buffer
                         (insert-file-contents recovery)
                         (buffer-string))
                       "unsaved work from an earlier process\n"))
        (dolist (safe (list lexical python local))
          (let ((buffer (omacs-files--follow-visit safe)))
            (should (buffer-live-p buffer))
            (should (eq buffer (get-file-buffer safe)))
            (when (equal safe local)
              (should (local-variable-p 'indent-tabs-mode buffer))
              (should-not (buffer-local-value 'indent-tabs-mode buffer)))
            (kill-buffer buffer)))
        (dolist (policy '(:safe nil))
          (let ((enable-local-variables policy))
            (let ((buffer (omacs-files--follow-visit file)))
              (should (buffer-live-p buffer))
              (kill-buffer buffer))))))))

(ert-deftest omacs-files-test-ast-resolution-records-only-applied-paths ()
  (dolist (wrapper '(nil t))
    (omacs-files-test--with-replay (session "selftest-run.jsonl")
      (let* ((file (expand-file-name "rewrite.txt"))
             (other (expand-file-name "not-applied.txt"))
             (ledger (omacs-ledger session))
             (name (if wrapper "bash" "resolve"))
             (preview (list :applied :false :files ["rewrite.txt" "not-applied.txt"]))
             (result (list :sourceToolName "ast_edit" :action "apply"
                           :sourceResultDetails '(:applied t :files ["rewrite.txt"]))))
        (omacs-test-write-bytes file "preview text\n")
        (omacs-test-write-bytes other "unchanged\n")
        (let ((visitor (find-file-noselect file)))
          (omacs-files-test--tool-result
           session (if wrapper "bash" "ast_edit") "preview"
           (if wrapper
               (list :toolCommands (vector (list :tool "ast_edit" :mode "execute" :inner preview)))
             preview))
          (should-not (omacs-ledger-entries ledger))
          ;; A user's saved edit between preview and apply belongs to the baseline.
          (omacs-test-write-bytes file "edited after preview\n")
          (omacs-files-test--tool-start session name "apply")
          (omacs-test-write-bytes file "applied\n")
          (omacs-files-test--tool-result
           session name "apply"
           (if wrapper
               (list :toolCommands (vector (list :tool "resolve" :mode "execute" :inner result)))
             result))
          (let* ((entry (omacs-ledger-entry ledger file))
                 (edit (car (omacs-ledger-edits-of-call ledger "apply"))))
            (should (equal (omacs-ledger-entries ledger) (list entry)))
            (should (eq (omacs-ledger-edit-entry edit) entry))
            (should (equal (omacs-ledger-baseline entry) '(snapshot . "edited after preview\n")))
            (should (omacs-test-wait-until
                     (lambda () (equal (with-current-buffer visitor (buffer-string)) "applied\n"))))))))))

(ert-deftest omacs-files-test-large-files-use-bounded-observations ()
  (omacs-files-test--with-replay (session "selftest-run.jsonl")
    (let* ((file (expand-file-name "large.txt"))
           (bytes (make-string (* 32 1024) ?x))
           (omacs-baseline-max-file-bytes 128)
           (original (symbol-function 'insert-file-contents-literally))
           reads)
      (omacs-test-write-bytes file bytes)
      (cl-letf (((symbol-function 'insert-file-contents-literally)
                 (lambda (path &optional visit beg end replace)
                   (when (equal path file) (push end reads))
                   (funcall original path visit beg end replace))))
        (omacs-files-test--write session "large-write" file bytes)
        (let* ((entry (omacs-ledger-entry (omacs-ledger session) file))
               (status (lambda () (aref (cadr (omacs-files--row session entry)) 6))))
          (should-not (string-match-p "edited since" (funcall status)))
          (omacs-ledger-mark-reviewed entry)
          (should (string-match-p "reviewed" (funcall status)))
          (omacs-test-write-bytes file (make-string (length bytes) ?y))
          (should (string-match-p "edited since" (funcall status)))
          (should-not (string-match-p "reviewed" (funcall status)))
          (should (cl-every (lambda (end) (and end (<= end 4100))) reads)))))))

(ert-deftest omacs-files-test-rejects-remote-and-nul-tool-paths ()
  (omacs-files-test--with-replay (session "selftest-run.jsonl")
    (let ((ledger (omacs-ledger session))
          (truename (symbol-function 'file-truename)))
      (cl-letf (((symbol-function 'file-truename)
                 (lambda (file &rest args)
                   (when (or (file-remote-p file) (string-search "\0" file))
                     (ert-fail "Unsafe path reached file lookup"))
                   (apply truename file args))))
        (dolist (file '("/ssh:example.invalid:/tool-target" "not\0local"))
          (omacs-files-test--tool-start session "write" file (list :path file :content "text"))
          (omacs-files-test--tool-result session "write" file (list :resolvedPath file))
          (should-error (omacs-files-visit file) :type 'user-error))
        (should-not (omacs-ledger-entries ledger))))))

(ert-deftest omacs-files-refresh-rename-preserves-recovery-files-and-unsaved-destination ()
  (omacs-test-with-replay ("selftest-run.jsonl")
    (let* ((from (expand-file-name "before.txt"))
           (to (expand-file-name "after.txt"))
           (auto-save-file-name-transforms nil)
           (source-recovery (expand-file-name "#before.txt#"))
           (target-recovery (expand-file-name "#after.txt#"))
           source visitor)
      (unwind-protect
          (progn
            (omacs-test-write-bytes from "saved before\n")
            (setq source (find-file-noselect from)
                  visitor (find-file-noselect to))
            (with-current-buffer source
              (setq buffer-auto-save-file-name source-recovery))
            (with-current-buffer visitor
              (insert "new user text\n"))
            (omacs-test-write-bytes source-recovery "source backup\n")
            (omacs-test-write-bytes target-recovery "destination backup\n")
            (rename-file from to)
            (omacs-files-refresh-visitors from to)
            (should (equal (buffer-file-name source) from))
            (should (equal (with-current-buffer visitor (buffer-string)) "new user text\n"))
            (should (buffer-modified-p visitor))
            (with-current-buffer visitor
              (set-buffer-modified-p nil)
              (setq buffer-auto-save-file-name nil)
              (kill-buffer))
            (omacs-files-refresh-visitors from to)
            (should (equal (buffer-file-name source) to))
            (dolist (recovery (list (cons source-recovery "source backup\n")
                                    (cons target-recovery "destination backup\n")))
              (should (equal (with-temp-buffer
                               (insert-file-contents (car recovery))
                               (buffer-string))
                             (cdr recovery)))))
        (dolist (buffer (list source visitor))
          (when (buffer-live-p buffer)
            (with-current-buffer buffer
              (setq buffer-auto-save-file-name nil)
              (set-buffer-modified-p nil)
              (kill-buffer))))))))

(ert-deftest omacs-files-git-calls-leave-no-buffer-to-list-or-save ()
  (let ((before (buffer-list))
        (done nil))
    (omacs-files--git default-directory '("--version") 4096
                      (lambda (&rest _) (setq done t)))
    (should (omacs-test-wait-until (lambda () done)))
    ;; Buffer lists and saved workspaces skip names that start with a space.
    (dolist (buffer (buffer-list))
      (unless (memq buffer before)
        (should (string-prefix-p " " (buffer-name buffer)))))))

(provide 'omacs-files-test)
;;; omacs-files-test.el ends here
