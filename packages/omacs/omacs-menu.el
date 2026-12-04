;;; omacs-menu.el --- Session pickers and transient menu  -*- lexical-binding: t; -*-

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

;; `omacs-select-model', `omacs-cycle-model', `omacs-set-thinking', and
;; `omacs-cycle-thinking' change the running session's model and effort.
;; `omacs-menu-read-model' shares the read-only model picker with resume;
;; `omacs-menu-model-picker' and `omacs-menu-read-thinking' serve the role list.
;; `omacs-slash-command' uses the live catalog.  `omacs-compact',
;; `omacs-export', `omacs-goal', `omacs-login', and `omacs-logout' manage the
;; running session.  `omacs-todos' opens the todo editor.
;; `omacs-menu' brings the session commands and mode toggles together.

;;; Code:

(require 'omacs)
(require 'omacs-session)
(require 'browse-url)
(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'transient)

(declare-function omacs-composer-insert "omacs-composer" (session text &optional front images))
(declare-function omacs-composer-submit "omacs-composer" (session text behavior))
(declare-function omacs-display-auxiliary "omacs" (buffer))
(declare-function omacs-transcript-buffer "omacs-transcript" (session &optional create))
(declare-function omacs-transcript-add "omacs-transcript" (buffer element &optional before-id))
(declare-function omacs-transcript-button "omacs-transcript" (label action &rest properties))
(declare-function make-omacs-element "omacs-transcript" (&rest slots))
(declare-function omacs-dialog-approval-description "omacs-dialog" (session))
(declare-function omacs-approve "omacs-dialog" (&optional choose confirm))
(declare-function omacs-deny "omacs-dialog" (&optional confirm))
(declare-function omacs-kill-session "omacs-sessions" (&optional session))
(defvar omacs-transcript-header-functions)

(declare-function omacs-session-steering-mode "omacs-session" (session))
(declare-function omacs-session-follow-up-mode "omacs-session" (session))
(declare-function omacs-session-interrupt-mode "omacs-session" (session))
(declare-function omacs-session-auto-retry-enabled "omacs-session" (session))
(declare-function omacs-session-auto-compaction-enabled "omacs-session" (session))
(declare-function omacs-session-fast-mode "omacs-session" (session))
(declare-function omacs-session-slow-mode-supported "omacs-session" (session))
(declare-function omacs-session-slow-mode-enabled "omacs-session" (session))
(declare-function omacs-session-goal "omacs-session" (session))

(defun omacs-menu--session (&optional live)
  "Return the session of this buffer, requiring a live one when LIVE is non-nil."
  (let ((session (omacs-session-for-buffer)))
    (unless session (user-error "No omacs session for this buffer"))
    (when (and live (not (omacs-session-live-p session)))
      (user-error "This omacs session has stopped"))
    session))

(defun omacs-menu--complete (prompt category candidates annotation group &optional default)
  "Read a member of CANDIDATES with PROMPT and metadata.
CATEGORY, ANNOTATION and GROUP are completion metadata; DEFAULT may be nil."
  (completing-read
   prompt (lambda (input predicate action)
            (if (eq action 'metadata)
                `(metadata (category . ,category)
                           (annotation-function . ,annotation)
                           (group-function . ,group)
                           (display-sort-function . identity)
                           (cycle-sort-function . identity))
              (complete-with-action action candidates input predicate)))
   nil t nil nil default))

(defun omacs-menu--model-name (row)
  "Return the provider-qualified candidate name of picker ROW."
  (let ((model (concat (omacs-get row "provider") "/" (omacs-get row "id"))))
    (if-let* ((role (omacs-get row "role"))) (concat "@" role " " model) model)))

(defun omacs-menu--role-label (role)
  "Format the ROLE label, marking automatic selections."
  (concat (or (omacs-get role "label") (omacs-get role "role"))
          (when (omacs-get role "auto") " (auto)")))

(defun omacs-menu--model-annotation (row)
  "Describe picker ROW's role assignments, effort, and current status."
  (let ((roles (seq-map #'omacs-menu--role-label (omacs-get row "roles")))
        (level (omacs-get row "thinkingLevel"))
        (levels (omacs-get row "thinking")))
    (concat "  "
            (string-join
             (delq nil
                   (list (omacs-get row "name")
                         (omacs-get row "provider")
                         (when roles (concat "Roles: " (string-join roles ", ")))
                         (when (or level (not (seq-empty-p levels)))
                           (concat "Thinking: " (or level "")
                                   (unless (seq-empty-p levels)
                                     (concat (when level " ") "["
                                             (string-join levels ", ") "]"))))
                         (when (omacs-get row "overContext")
                           (propertize "Over context limit" 'face 'warning))
                         (when (omacs-get row "current") "Current")))
             " · "))))

(defun omacs-menu-read-thinking (levels current)
  "Read a thinking level from LEVELS, marking CURRENT."
  (omacs-menu--complete
   "Thinking level: " 'omacs-thinking (append levels nil)
   (lambda (level) (when (equal level current) "  Current"))
   (lambda (level transform) (if transform level "Thinking levels"))
   (and (seq-contains-p levels current) current)))

(defun omacs-menu-read-model (data &optional prompt with-thinking)
  "Read a model from omp model picker DATA without changing the session.
Use PROMPT if non-nil, and ask for the model's thinking level when
WITH-THINKING is non-nil and the model supports a choice.  Return a
plist accepted by the set_model RPC command."
  (omacs-menu--read-model data prompt with-thinking nil))

(defun omacs-menu--model-params (row with-thinking)
  "Return set_model parameters for ROW, with effort when WITH-THINKING."
  (let ((role (omacs-get row "role"))
        (levels (omacs-get row "thinking")))
    (append (list :provider (omacs-get row "provider") :modelId (omacs-get row "id"))
            (when role (list :role role))
            (when (and with-thinking (not (seq-empty-p levels)))
              (list :thinkingLevel
                    (omacs-menu-read-thinking levels (omacs-get row "thinkingLevel")))))))

(defun omacs-menu--read-model (data prompt with-thinking session)
  "Read model parameters from DATA, using PROMPT and WITH-THINKING.
When SESSION is non-nil, the candidates also offer direct model selection."
  (let ((rows (omacs-get data "rows"))
        (recent (or (omacs-get data "recent") 0))
        (entries (make-hash-table :test #'equal))
        candidates)
    (when (seq-empty-p rows) (user-error "No models are available from omp"))
    (cl-loop for row across rows for index from 0
             for candidate = (propertize
                              (omacs-menu--model-name row)
                              'omacs-model-target
                              (list :row row
                                    :select (and session
                                                 (let ((selected row))
                                                   (lambda (effort)
                                                     (omacs-session-request
                                                      session "set_model"
                                                      (omacs-menu--model-params selected effort)))))))
             for group = (if (< index recent) "Recent" (omacs-get row "provider"))
             do (puthash candidate (cons group row) entries)
             do (push candidate candidates))
    (let* ((choice (omacs-menu--complete
                    (or prompt "Model: ") 'omacs-model (nreverse candidates)
                    (lambda (candidate)
                      (omacs-menu--model-annotation (cdr (gethash candidate entries))))
                    (lambda (candidate transform)
                      (if transform candidate (car (gethash candidate entries)))))))
      (omacs-menu--model-params (cdr (gethash choice entries)) with-thinking))))

(defun omacs-menu--query (session command &optional params)
  "Read SESSION's COMMAND reply with PARAMS before opening a picker."
  (let (done data failure)
    (omacs-session-request session command params
                           :then (lambda (value _) (setq data value done t))
                           :else (lambda (error _) (setq failure error done t)))
    (with-timeout (30 (user-error "No reply from omp for %s" command))
      (while (and (not done) (omacs-session-live-p session))
        (accept-process-output nil 0.05)))
    (cond (failure (user-error "%s" failure))
          ((not done) (user-error "The omacs session stopped before replying"))
          (t data))))

(defun omacs-menu-model-picker (session)
  "Return every row of SESSION's model picker in omp's order."
  (let* ((data (omacs-menu--query session "get_model_picker"))
         (count (length (omacs-get data "rows")))
         (total (omacs-get data "total")))
    ;; omp's default request is capped at 100 rows.
    (if (and (numberp total) (> total count))
        (omacs-menu--query session "get_model_picker" (list :limit total))
      data)))

(defun omacs-select-model (&optional with-thinking)
  "Choose a model for this session in omp's picker order.
With prefix argument WITH-THINKING, also choose its thinking level."
  (interactive "P")
  (let* ((session (omacs-menu--session t))
         (data (omacs-menu-model-picker session)))
    (omacs-session-request session "set_model"
                           (omacs-menu--read-model data nil with-thinking session))))

(defun omacs-cycle-model ()
  "Switch this session to the next model in omp's role cycle."
  (interactive)
  (omacs-session-request (omacs-menu--session t) "cycle_model"))

(defun omacs-set-thinking ()
  "Choose a thinking level supported by this session's current model."
  (interactive)
  (let* ((session (omacs-menu--session t))
         (levels (omacs-session-thinking-levels session)))
    (when (seq-empty-p levels) (user-error "No thinking levels are available"))
    (omacs-session-request session "set_thinking_level"
                           (list :level (omacs-menu-read-thinking
                                         levels (omacs-session-thinking session))))))

(defun omacs-cycle-thinking ()
  "Advance this session to the next thinking level."
  (interactive)
  (omacs-session-request (omacs-menu--session t) "cycle_thinking_level"))

(defun omacs-menu--slash-annotation (command)
  "Describe a catalog COMMAND with its source, input hint, and description."
  (let ((hint (omacs-get command "input" "hint"))
        (source (omacs-get command "source"))
        (description (omacs-get command "description")))
    (concat (when hint (concat " " hint))
            "  " (string-join (delq nil (list source description)) " · "))))

(defun omacs-slash-command ()
  "Choose from omp's slash command catalog.
Insert the choice and a space in the composer when it takes arguments;
otherwise run the command without replacing or sending the existing draft."
  (interactive)
  (let* ((session (omacs-menu--session t))
         (commands (omacs-session-commands session))
         (entries (make-hash-table :test #'equal))
         candidates)
    (when (seq-empty-p commands) (user-error "No slash commands supplied by omp"))
    (seq-doseq (command commands)
      (let ((candidate (concat "/" (omacs-get command "name"))))
        (puthash candidate command entries)
        (push candidate candidates)))
    (let* ((choice (omacs-menu--complete
                    "Slash command: " 'omacs-slash-command (nreverse candidates)
                    (lambda (candidate)
                      (omacs-menu--slash-annotation (gethash candidate entries)))
                    (lambda (candidate transform)
                      (if transform candidate (omacs-get (gethash candidate entries) "source")))))
           (command (gethash choice entries)))
      (if (or (omacs-get command "input" "hint")
              (not (seq-empty-p (omacs-get command "subcommands"))))
          (omacs-composer-insert session (concat choice " "))
        (omacs-composer-submit session choice "steer")))))

(defun omacs-compact (&optional instructions)
  "Compact the conversation, optionally following INSTRUCTIONS."
  (interactive (list (read-string "Compaction instructions (optional): ")))
  (omacs-session-request
   (omacs-menu--session t) "compact"
   (unless (or (null instructions) (string-blank-p instructions))
     (list :customInstructions instructions))
   :else (lambda (reason _)
           ;; The compaction event already preserves the outcome in the transcript.
           (message "Cannot compact: %s" reason))))

(defun omacs-menu--export-result (session response data)
  "Show the export RESPONSE in SESSION, offering DATA's path only if local."
  (let* ((name (omacs-get data "path"))
         (path (when (omacs-local-file-name-p name)
                 (let ((expanded (expand-file-name name (omacs-session-cwd session))))
                   (when (omacs-local-file-name-p expanded) expanded))))
         (buffer (omacs-transcript-buffer session t)))
    (omacs-transcript-add
     buffer (make-omacs-element
             :id (concat "export:" (omacs-get response "id"))
             :kind 'notice
             :body (lambda (_)
                     (if path
                         (insert "Exported to " path "\n"
                                 (omacs-transcript-button
                                  "[Open HTML in browser]"
                                  (lambda (_) (browse-url-of-file path)))
                                 "\n")
                       (insert "Exported HTML; omp did not return a usable local path.\n")))))
    (if path
        (message "Exported to %s (open in browser from the transcript)" path)
      (message "Exported HTML; omp did not return a usable local path"))))

(defun omacs-export (&optional path)
  "Export the conversation to HTML at PATH, or let omp choose the path."
  (interactive (list (read-string "HTML export path (empty for omp default): ")))
  (let ((session (omacs-menu--session t)))
    (omacs-session-request
     session "export_html"
     (unless (or (null path) (string-blank-p path))
       (list :outputPath (expand-file-name path (omacs-session-cwd session))))
     :then (lambda (data response) (omacs-menu--export-result session response data))
     :else (lambda (reason _) (message "Cannot export conversation: %s" reason)))))

(defun omacs-menu--toggle-mode (command reader first second)
  "Toggle COMMAND between FIRST and SECOND using the current value from READER."
  (let* ((session (omacs-menu--session t))
         (value (funcall reader session)))
    (unless (member value (list first second))
      (user-error "The current mode is not available yet"))
    (omacs-session-request session command (list :mode (if (equal value first) second first)))))

(defun omacs-menu--toggle-setting (label command reader &optional supported)
  "Toggle boolean COMMAND for LABEL using READER.
Require SUPPORTED when supplied."
  (let* ((session (omacs-menu--session t))
         (value (funcall reader session)))
    (when (and supported (not (funcall supported session)))
      (user-error "%s is unavailable for the current model" label))
    (omacs-session-request
     session command
     (list :enabled
           (if (eq value 'unknown)
               (if (equal (omacs-menu--complete
                           (concat label ": ") 'omacs-boolean-setting
                           '("Enable" "Disable") nil nil)
                          "Enable")
                   t :false)
             (if value :false t))))))

(defun omacs-toggle-steering-mode ()
  "Toggle steering delivery between one at a time and all together."
  (interactive)
  (omacs-menu--toggle-mode "set_steering_mode" #'omacs-session-steering-mode "all" "one-at-a-time"))

(defun omacs-toggle-follow-up-mode ()
  "Toggle follow-up delivery between one at a time and all together."
  (interactive)
  (omacs-menu--toggle-mode "set_follow_up_mode" #'omacs-session-follow-up-mode "all" "one-at-a-time"))

(defun omacs-toggle-interrupt-mode ()
  "Toggle between immediate interruption and waiting for a running tool."
  (interactive)
  (omacs-menu--toggle-mode "set_interrupt_mode" #'omacs-session-interrupt-mode "immediate" "wait"))

(defun omacs-toggle-auto-retry ()
  "Toggle automatic retries, or choose explicitly when the state is unknown."
  (interactive)
  (omacs-menu--toggle-setting "Automatic retry" "set_auto_retry" #'omacs-session-auto-retry-enabled))

(defun omacs-toggle-auto-compaction ()
  "Toggle automatic compaction."
  (interactive)
  (omacs-menu--toggle-setting "Automatic compaction" "set_auto_compaction"
                              #'omacs-session-auto-compaction-enabled))

(defun omacs-toggle-fast-mode ()
  "Toggle fast mode for this session."
  (interactive)
  (omacs-menu--toggle-setting "Fast mode" "set_fast_mode" #'omacs-session-fast-mode))

(defun omacs-toggle-slow-mode ()
  "Toggle slow mode if the current model supports it."
  (interactive)
  (omacs-menu--toggle-setting "Slow mode" "set_slow_mode" #'omacs-session-slow-mode-enabled
                              #'omacs-session-slow-mode-supported))

(defconst omacs-menu--goal-continuation
  "Automatic continuation requires rpc in omp's goal.continuationModes setting.")

(defun omacs-menu--goal-description (goal &optional compact)
  "Describe GOAL on one line, dropping units in COMPACT displays."
  (let ((budget (omacs-get goal "tokenBudget"))
        (used (omacs-get goal "tokensUsed"))
        (objective (replace-regexp-in-string "[[:space:]\n\r]+" " "
                                              (omacs-get goal "objective"))))
    (concat "Goal " (omacs-get goal "status")
            (if compact
                (format " %d/%s" used (or budget "∞"))
              (if budget (format " %d/%d tokens" used budget)
                (format " %d tokens (no limit)" used)))
            ": " objective)))

(defun omacs-menu-goal-header (session)
  "Show the current goal and its token budget for SESSION."
  (when-let* ((goal (omacs-get (omacs-session-goal session) "goal")))
    (unless (equal (omacs-get goal "status") "dropped")
      (propertize (omacs-menu--goal-description goal t) 'omacs-header-priority t))))

(defun omacs-menu--goal-created-params (objective)
  "Read a budget and return create parameters for OBJECTIVE.
Read the objective interactively if OBJECTIVE is nil."
  (let* ((objective
          (string-trim (or objective
                           (read-string (concat omacs-menu--goal-continuation
                                                "\nGoal objective: ")))))
         (budget (progn
                   (when (string-empty-p objective) (user-error "Enter a goal objective"))
                   (string-trim
                    (read-string
                     (concat omacs-menu--goal-continuation
                             "\nGoal token budget (empty for no limit): "))))))
    (unless (or (string-empty-p budget)
                (and (string-match-p "\\`[0-9]+\\'" budget)
                     (<= 1 (string-to-number budget) 9007199254740991)))
      (user-error "Enter a positive integer token budget, or leave it empty"))
    (append (list :op "create" :objective objective)
            (unless (string-empty-p budget) (list :token_budget (string-to-number budget))))))

(defun omacs-menu--goal-params (input)
  "Translate goal INPUT from a picker or the composer's slash command."
  (let* ((words (split-string input nil t))
         (op (downcase (car words)))
         (rest (string-trim-left (substring input (length op)))))
    (pcase op
      ((or "show" "get" "status") '(:op "get"))
      ((or "pause" "resume" "drop") (list :op op))
      ((or "create" "set") (omacs-menu--goal-created-params
                            (unless (string-empty-p rest) rest)))
      ("budget" (user-error "Goal budgets cannot be changed over RPC"))
      (_ (omacs-menu--goal-created-params input)))))

(defun omacs-goal (&optional input)
  "Show, create, pause, resume or drop the session's goal.
With no INPUT, pick an operation.  INPUT may be a goal operation or the
objective from the composer's /goal command."
  (interactive)
  (let* ((session (omacs-menu--session t))
         (input (and input (string-trim input)))
         (action (if (or (not input) (string-empty-p input))
                     (omacs-menu--complete
                      "Goal: " 'omacs-goal-operation
                      '("Show" "Create" "Pause" "Resume" "Drop") nil nil "Show")
                   input))
         (params (omacs-menu--goal-params action)))
    (omacs-session-request
     session "goal" params
     :then (lambda (data _)
             (let ((goal (omacs-get data "goal")))
               (cond
                ((equal (plist-get params :op) "drop") (message "Goal dropped"))
                (goal (message "%s" (omacs-menu--goal-description goal)))
                (t (message "No goal is set")))))
     :else (lambda (reason _) (message "Cannot change or show goal: %s" reason)))))

(defun omacs-menu--provider (session login)
  "Choose a provider listed by SESSION, for LOGIN or logout."
  (let* ((data (omacs-menu--query session "get_login_providers"))
         (providers (omacs-get data "providers"))
         (entries (seq-map (lambda (row) (cons (omacs-get row "id") row)) providers)))
    (unless entries (user-error "No account providers listed by omp"))
    (let* ((id (omacs-menu--complete
                (if login "Log in to provider: " "Log out from provider: ")
                'omacs-account-provider (mapcar #'car entries)
                (lambda (candidate)
                  (let ((row (cdr (assoc candidate entries))))
                    (concat "  " (omacs-get row "name")
                            (cond ((omacs-get row "authenticated") " · Authenticated")
                                  ((not (omacs-get row "available")) " · Unavailable")))))
                (lambda (candidate transform)
                  (if transform candidate
                    (if (omacs-get (cdr (assoc candidate entries)) "authenticated")
                        "Authenticated" "Other providers")))))
           (row (cdr (assoc id entries))))
      (when (and login (not (omacs-get row "available")))
        (user-error "%s is unavailable for browser login" id))
      id)))

(defun omacs-login ()
  "Choose a provider and start its browser login flow."
  (interactive)
  (let* ((session (omacs-menu--session t))
         (provider (omacs-menu--provider session t)))
    ;; omp refuses prompts for secrets before emitting a dialog.  Surface its
    ;; refusal; ordinary OAuth input is handled by the existing dialog cards.
    (omacs-session-request
     session "login" (list :providerId provider)
     :then (lambda (_data _) (message "Logged in to %s" provider))
     :else (lambda (reason _) (message "Login failed: %s" reason)))))

(defun omacs-menu--account (session provider)
  "Choose an account from SESSION's stored credentials for PROVIDER."
  (let* ((data (omacs-menu--query session "get_logout_accounts" (list :providerId provider)))
         (entries (seq-map
                   (lambda (row)
                     (cons (format "%s (#%d)" (omacs-get row "label") (omacs-get row "credentialId"))
                           row))
                   (omacs-get data "accounts"))))
    (unless entries (user-error "No stored accounts for %s" provider))
    (cdr (assoc (omacs-menu--complete
                 "Account to log out: " 'omacs-logout-account (mapcar #'car entries)
                 (lambda (candidate)
                   (let ((row (cdr (assoc candidate entries))))
                     (concat "  " (when (omacs-get row "active") "Active · ")
                             (omacs-get row "detail"))))
                 (lambda (candidate transform)
                   (if transform candidate
                     (if (omacs-get (cdr (assoc candidate entries)) "active")
                         "Active account" "Other accounts"))))
                entries))))

(defun omacs-logout ()
  "Choose and remove one stored provider account."
  (interactive)
  (let* ((session (omacs-menu--session t))
         (provider (omacs-menu--provider session nil))
         (account (omacs-menu--account session provider)))
    (omacs-session-request
     session "logout" (list :providerId provider :credentialId (omacs-get account "credentialId"))
     :then (lambda (data _)
             (message "Logged out %s from %s%s"
                      (omacs-get account "label") provider
                      (if-let* ((source (omacs-get data "remainingSource")))
                          (format "; still authenticated via %s" source) "")))
     :else (lambda (reason _) (message "Logout failed: %s" reason)))))

(defun omacs-menu--insert-task (task)
  "Insert a todo TASK, preserving its status and notes."
  (let ((status (pcase (omacs-get task "status")
                  ("completed" "done")
                  ("in_progress" "in progress")
                  ("pending" "pending")
                  ("abandoned" "abandoned")
                  (_ "unknown"))))
    (insert "  " (propertize (concat "[" status "]") 'face 'shadow)
            " " (omacs-get task "content") "\n")
    (when-let* ((details (omacs-get task "details")))
      (insert "    " details "\n"))
    (seq-doseq (note (omacs-get task "notes"))
      (insert "    - " note "\n"))))

(defvar-local omacs-menu--todos-snapshot nil
  "Authoritative phases represented by the rows in this buffer.")

(defun omacs-menu--draw-todos (session)
  "Draw the todo phases of SESSION in the current buffer."
  (let ((inhibit-read-only t)
        (phases (omacs-session-todo-phases session))
        (row (get-text-property (point) 'omacs-todo-row))
        first restored)
    (setq omacs-menu--todos-snapshot phases)
    (erase-buffer)
    (insert "RET State   a Add task   A Add phase   d Remove   M-p / M-n Move\n\n")
    (if (seq-empty-p phases)
        (insert "No todos in this session.\n")
      (cl-loop for phase across phases for phase-index from 0 do
               (when (> phase-index 0) (insert "\n"))
               (let ((begin (point)))
                 (unless first (setq first begin))
                 (when (equal row (list phase-index)) (setq restored begin))
                 (insert (propertize (omacs-get phase "name") 'face 'bold) "\n")
                 (put-text-property begin (point) 'omacs-todo-row (list phase-index)))
               (cl-loop for task across (omacs-get phase "tasks") for task-index from 0 do
                        (let ((begin (point)))
                          (when (equal row (list phase-index task-index)) (setq restored begin))
                          (omacs-menu--insert-task task)
                          (put-text-property begin (point) 'omacs-todo-row
                                             (list phase-index task-index))))))
    (goto-char (or restored first (point-min)))
    (set-buffer-modified-p nil)))

(defun omacs-menu--todo-text (prompt)
  "Read a nonblank todo name or task with PROMPT."
  (let ((text (string-trim (read-string prompt))))
    (when (string-empty-p text) (user-error "The todo text cannot be empty"))
    text))

(defun omacs-menu--todo-change-status (task)
  "Return a copy of TASK with the chosen state."
  (let* ((states '(("Pending" . "pending") ("In progress" . "in_progress")
                   ("Done" . "completed") ("Abandoned" . "abandoned")))
         (current (omacs-get task "status"))
         (state (omacs-menu--complete
                 "Task state: " 'omacs-todo-state (mapcar #'car states)
                 (lambda (candidate)
                   (when (equal (cdr (assoc candidate states)) current) "  Current"))
                 nil (car (rassoc current states))))
         (result (copy-hash-table task)))
    (puthash "status" (cdr (assoc state states)) result)
    result))

(defun omacs-menu--todo-edit-rows (rows index operation)
  "Return a copy of ROWS after applying OPERATION at INDEX."
  (pcase operation
    ('remove (vconcat (seq-subseq rows 0 index) (seq-subseq rows (1+ index))))
    ('state
     (let ((result (copy-sequence rows)))
       (aset result index (omacs-menu--todo-change-status (aref rows index)))
       result))
    ((or 'up 'down)
     (let ((other (+ index (if (eq operation 'up) -1 1))))
       (unless (< -1 other (length rows))
         (user-error "Already at the %s of this list" (if (eq operation 'up) "top" "bottom")))
       (let ((result (copy-sequence rows)))
         (aset result index (aref rows other))
         (aset result other (aref rows index))
         result)))))

(defun omacs-menu--todo-confirm-remove (phase task-index)
  "Ask before removing PHASE or its task at TASK-INDEX."
  (let* ((tasks (omacs-get phase "tasks"))
         (name (omacs-get phase "name"))
         (prompt (cond
                  (task-index (format "Remove task %s? " (omacs-get tasks task-index "content")))
                  ((seq-empty-p tasks) (format "Remove phase %s? " name))
                  (t (format "Remove phase %s and all its tasks? " name)))))
    (unless (y-or-n-p prompt)
      (user-error "Todo kept"))))

(defun omacs-menu--todo-edit-phases (phases phase-index task-index operation)
  "Apply OPERATION to PHASES at PHASE-INDEX and optional TASK-INDEX."
  (let ((phase (when phase-index (aref phases phase-index))))
    (pcase operation
      ('phase
       (let ((new (make-hash-table :test #'equal)))
         (puthash "name" (omacs-menu--todo-text "Phase name: ") new)
         (puthash "tasks" [] new)
         (vconcat phases (vector new))))
      ('task
       (unless phase (user-error "Put point on a phase or add one with A"))
       (let ((new (make-hash-table :test #'equal)))
         (puthash "content" (omacs-menu--todo-text "Task: ") new)
         (puthash "status" "pending" new)
         (omacs-menu--todo-with-tasks
          phases phase-index (vconcat (omacs-get phase "tasks") (vector new)))))
      (_
       (unless phase (user-error "Put point on a task or phase"))
       (when (and (eq operation 'state) (not task-index))
         (user-error "Put point on a task to change its state"))
       (when (eq operation 'remove)
         (omacs-menu--todo-confirm-remove phase task-index))
       (if task-index
           (omacs-menu--todo-with-tasks
            phases phase-index
            (omacs-menu--todo-edit-rows (omacs-get phase "tasks") task-index operation))
         (omacs-menu--todo-edit-rows phases phase-index operation))))))

(defun omacs-menu--todo-with-tasks (phases index tasks)
  "Return PHASES with the phase at INDEX replaced with one holding TASKS."
  (let ((result (copy-sequence phases))
        (phase (copy-hash-table (aref phases index))))
    (puthash "tasks" tasks phase)
    (aset result index phase)
    result))

(defun omacs-menu--todo-follow-move (buffer row operation)
  "Move point in BUFFER with ROW after an acknowledged up or down OPERATION."
  (when (and (memq operation '(up down)) (buffer-live-p buffer))
    (with-current-buffer buffer
      (when (equal row (get-text-property (point) 'omacs-todo-row))
        (let* ((delta (if (eq operation 'up) -1 1))
               (destination (if (cdr row) (list (car row) (+ (cadr row) delta))
                              (list (+ (car row) delta))))
               (match (save-excursion
                        (goto-char (point-min))
                        (text-property-search-forward 'omacs-todo-row destination #'equal))))
          (when match (goto-char (prop-match-beginning match))))))))

(defun omacs-menu--todo-edit (operation)
  "Send todo OPERATION based on the displayed revision of the list."
  (let* ((session (omacs-menu--session t))
         (before omacs-menu--todos-snapshot)
         (row (get-text-property (point) 'omacs-todo-row))
         (buffer (current-buffer))
         (current-id (omacs-session-id session)))
    (when (omacs-session-get session :todo-edit-pending)
      (user-error "The previous todo edit is awaiting confirmation"))
    (let ((after (omacs-menu--todo-edit-phases before (car row) (cadr row) operation)))
      ;; Process output can replace the rows while their name/status is being read.
      (unless (and (eq before (omacs-session-todo-phases session))
                   (equal current-id (omacs-session-id session)))
        (user-error "The todo list changed; select the row again"))
      (omacs-session-put session :todo-edit-pending t)
      (condition-case err
          (omacs-session-request
           session "set_todos" (list :phases after)
           :then (lambda (_data _response)
                   (omacs-session-put session :todo-edit-pending nil)
                   (omacs-menu--todo-follow-move buffer row operation))
           :else (lambda (reason _response)
                   (omacs-session-put session :todo-edit-pending nil)
                   (message "Cannot update todos: %s" reason)))
        (error
         (omacs-session-put session :todo-edit-pending nil)
         (signal (car err) (cdr err)))))))

(defvar-keymap omacs-todos-mode-map
  :doc "Keymap for `omacs-todos-mode'."
  :parent special-mode-map
  "RET" (lambda () (interactive) (omacs-menu--todo-edit 'state))
  "a" (lambda () (interactive) (omacs-menu--todo-edit 'task))
  "A" (lambda () (interactive) (omacs-menu--todo-edit 'phase))
  "d" (lambda () (interactive) (omacs-menu--todo-edit 'remove))
  "M-p" (lambda () (interactive) (omacs-menu--todo-edit 'up))
  "M-n" (lambda () (interactive) (omacs-menu--todo-edit 'down)))

(defun omacs-menu--revert-todos (&rest _)
  "Redraw the todo list of the current buffer's session."
  (omacs-menu--draw-todos (omacs-menu--session)))

(define-derived-mode omacs-todos-mode special-mode "Omacs Todos"
  "View and edit the current session's todo phases.
Use the keys shown at the top of the buffer on a phase or task.
Edits are applied by omp."
  (setq-local omacs-buffer-kind 'todos
              revert-buffer-function #'omacs-menu--revert-todos))

(defun omacs-menu--session-changed (session what _data)
  "Refresh todos or goal display when WHAT changes for SESSION."
  (pcase what
    ('todos
     (when-let* ((buffer (omacs-session-get session :todos-buffer))
                 ((buffer-live-p buffer)))
       (with-current-buffer buffer (omacs-menu--draw-todos session))))
    ('exit (omacs-session-put session :todo-edit-pending nil))
    ('goal
     (when-let* ((buffer (omacs-session-transcript-buffer session))
                 ((buffer-live-p buffer)))
       (with-current-buffer buffer (force-mode-line-update))))))

(defun omacs-todos ()
  "Show and edit this session's todo phases and tasks in a popup."
  (interactive)
  (let* ((session (omacs-menu--session))
         (existing (omacs-session-get session :todos-buffer))
         (buffer (if (buffer-live-p existing) existing
                   (get-buffer-create (omacs-session-buffer-name session 'todos)))))
    (with-current-buffer buffer
      (unless (eq omacs-buffer-session session)
        (omacs-todos-mode)
        (setq-local omacs-buffer-session session)
        (omacs-session-put session :todos-buffer buffer))
      (omacs-menu--draw-todos session))
    (omacs-display-auxiliary buffer)))

(add-hook 'omacs-session-change-functions #'omacs-menu--session-changed)
(add-hook 'omacs-transcript-header-functions #'omacs-menu-goal-header)

(defun omacs-menu--mode-label (label reader)
  "Return a suffix description displaying LABEL and the value from READER."
  (let* ((session (cdr (transient-scope)))
         (value (if (and session (omacs-session-state session)) (funcall reader session) 'unknown)))
    (format "%s: %s" label
            (cond ((eq value t) "on")
                  ((null value) "off")
                  (t value)))))

(defun omacs-menu--slow-supported-p ()
  "Return non-nil if the active menu's session has slow mode."
  (when-let* ((session (cdr (transient-scope))))
    (omacs-session-slow-mode-supported session)))

(defun omacs-menu--idle-p ()
  "Return non-nil if the active menu's session can fork."
  (when-let* ((session (cdr (transient-scope))))
    (omacs-session-idle-p session)))

(defun omacs-menu--stop-detail (session)
  "Describe the pending or running tool of SESSION, if any."
  (or (omacs-dialog-approval-description session)
      (when-let* ((call (cl-find-if (lambda (tool)
                                    (and (not (omacs-tool-call-agent tool))
                                         (eq (omacs-tool-call-status tool) 'running)))
                                  (omacs-session-tool-calls session))))
        (let* ((args (omacs-tool-call-args call))
               (detail (or (omacs-get args "command") (omacs-get args "path") (omacs-get args "file"))))
          (concat (omacs-tool-call-name call)
                  (when (stringp detail) (concat " — " (car (string-lines detail)))))))))

(defun omacs-menu--stop-session (session)
  "Stop SESSION, asking first unless it is idle."
  (let ((id (and session (omacs-session-id session))))
    (when (or (not session)
              (omacs-session-idle-p session)
              (y-or-n-p
               (let ((name (omacs-session-label session)))
                 (pcase (omacs-session-activity session)
                   ('stopped (format "Forget stopped session %s? " name))
                   ('starting (format "Stop %s while omp is starting? " name))
                   ('waiting (format "Stop %s while background work is running? " name))
                   ('idle (format "Stop %s with work still pending? " name))
                   (_ (if-let* ((detail (omacs-menu--stop-detail session)))
                          (format "Stop %s (%s)? " name detail)
                        (format "Stop %s and end the current run? " name)))))))
      (unless (equal id (and session (omacs-session-id session)))
        (user-error "The session changed; it was not stopped"))
      (omacs-kill-session session))))

(defun omacs-menu--call (command)
  "Call COMMAND interactively in the session and buffer captured by the menu."
  (let* ((scope (transient-scope))
         (buffer (car scope)))
    (unless (commandp command) (user-error "%s is not available" command))
    (unless (buffer-live-p buffer) (user-error "The menu's originating buffer was killed"))
    (unless (eq buffer (current-buffer))
      (when-let* ((window (get-buffer-window buffer))) (select-window window))
      (set-buffer buffer))
    (let ((was-local (local-variable-p 'omacs-buffer-session)))
      ;; A plain `let' in a code buffer would bind the default for all buffers.
      (make-local-variable 'omacs-buffer-session)
      (unwind-protect
          (let ((omacs-buffer-session (cdr scope)))
            (pcase command
              ('omacs-approve (omacs-approve current-prefix-arg t))
              ('omacs-deny (omacs-deny t))
              ('omacs-kill-session (omacs-menu--stop-session (cdr scope)))
              (_ (call-interactively command))))
        (when (and (not was-local) (buffer-live-p buffer))
          (with-current-buffer buffer
            (kill-local-variable 'omacs-buffer-session)))))))

(eval-and-compile
  (defun omacs-menu--map-binding (command)
    "Find COMMAND's (KEY LABEL) in `omacs-command-map'."
    (catch 'binding
      (map-keymap (lambda (key binding)
                    (when (and (consp binding) (eq (cdr binding) command))
                      (throw 'binding (list (key-description (vector key)) (car binding)))))
                  omacs-command-map)
      (error "Missing omacs command-map entry for %S" command))))

(defmacro omacs-menu--define (&rest rows)
  "Define the menu with ROWS of grouped commands.
A group starts with its label.  A bare symbol gets its key and label
from `omacs-command-map'; a menu-only entry specifies both explicitly."
  (let (wrappers)
    (cl-labels ((suffix (entry)
                  (pcase-let* ((`(,command . ,binding) (ensure-list entry))
                               (`(,key ,label . ,options) (or binding (omacs-menu--map-binding command)))
                               (wrapper (intern (format "omacs-menu--suffix-%s" command))))
                    (push `(progn
                             (defun ,wrapper ()
                               ,(format "Run `%s' from the omacs menu." command)
                               (interactive)
                               (omacs-menu--call ',command))
                             (put ',wrapper 'omacs-menu--command ',command)
                             (put ',wrapper 'completion-predicate 'transient--suffix-only))
                          wrappers)
                    (append (list key label wrapper :inapt-if-not `(lambda () (commandp ',command)))
                            options)))
                (group (spec)
                  (vconcat (list (car spec)) (mapcar #'suffix (cdr spec))))
                (row (groups)
                  (vconcat (mapcar #'group groups))))
      (let ((layout (mapcar #'row rows)))
        `(progn
           ,@(nreverse wrappers)
           (transient-define-prefix omacs-menu ()
             "Show the omacs transient for the originating buffer's session."
             ,@layout
             (interactive)
             (transient-setup 'omacs-menu nil nil
                              :scope (cons (current-buffer) (omacs-session-for-buffer)))))))))

(omacs-menu--define
 (("Conversation" omacs-toggle omacs-here omacs-quick-prompt omacs-interrupt
   (omacs-interrupt-and-send "I" "Interrupt and send this instead")
   (omacs-continue "u" "Continue") (omacs-deliver-queue "Q" "Deliver queue")
   (omacs-queued-message "z" "Queued messages") omacs-slash-command omacs-shell-command)
  ("Context" omacs-add-region omacs-add-buffer omacs-add-file omacs-add-diagnostics
   omacs-attach-image (omacs-compact "p" "Compact"))
  ("Files" omacs-changed-files omacs-visit-last-edit omacs-follow-mode omacs-review
   (omacs-resolve-conflict "R" "Resolve conflict")))
 (("Model" omacs-select-model (omacs-cycle-model "M" "Cycle model")
   (omacs-models "A" "Models and roles")
   (omacs-set-thinking "E" "Set thinking") omacs-cycle-thinking omacs-toggle-thinking
   (omacs-toggle-fast-mode "1" "Fast mode"
                           :description (lambda () (omacs-menu--mode-label "Fast mode" #'omacs-session-fast-mode)))
   (omacs-toggle-slow-mode "2" "Slow mode"
                           :description (lambda () (omacs-menu--mode-label "Slow mode" #'omacs-session-slow-mode-enabled))
                           :if omacs-menu--slow-supported-p)
   (omacs-login "L" "Log in") (omacs-logout "O" "Log out"))
  ("Session" omacs-new-session omacs-resume omacs-kill-session omacs-tree
   (omacs-rename-session "S" "Rename session")
   (omacs-rewind "W" "Rewind conversation") (omacs-branch "B" "Branch conversation")
   (omacs-fork "K" "Fork conversation" :if omacs-menu--idle-p)
   (omacs-label "J" "Label")
   (omacs-export "X" "Export to HTML")
   (omacs-toggle-steering-mode "3" "Steering"
                               :description (lambda () (omacs-menu--mode-label "Steering" #'omacs-session-steering-mode)))
   (omacs-toggle-follow-up-mode "4" "Follow-up"
                                :description (lambda () (omacs-menu--mode-label "Follow-up" #'omacs-session-follow-up-mode)))
   (omacs-toggle-interrupt-mode "5" "Interrupt mode"
                                 :description (lambda () (omacs-menu--mode-label "Interrupt mode" #'omacs-session-interrupt-mode)))
   (omacs-toggle-auto-retry "6" "Auto retry"
                            :description (lambda () (omacs-menu--mode-label "Auto retry" #'omacs-session-auto-retry-enabled)))
   (omacs-toggle-auto-compaction "7" "Auto compact"
                                 :description (lambda () (omacs-menu--mode-label "Auto compact" #'omacs-session-auto-compaction-enabled))))
  ("Agents" omacs-agents omacs-btw omacs-todos omacs-sched omacs-mr omacs-mr-open
   (omacs-goal "G" "Goal"))
  ("Requests" omacs-respond omacs-approve omacs-deny)))

(provide 'omacs-menu)
;;; omacs-menu.el ends here
