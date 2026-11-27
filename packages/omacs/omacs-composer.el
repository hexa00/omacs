;;; omacs-composer.el --- Drafts and prompt input for oh-my-pi  -*- lexical-binding: t; -*-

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

;; `omacs-composer-buffer' creates the editable view of a session's draft.
;; `omacs-composer-text', `omacs-composer-set-text' and
;; `omacs-composer-insert' also work with the view killed.
;; `omacs-composer-submit' dispatches prompts, slash commands and shell input.
;; `omacs-composer-predict-word' opts in to word predictions;
;; `omacs-composer-accept-prediction' inserts the visible suffix.
;; `omacs-quick-prompt' sends a minibuffer prompt; `omacs-add-region',
;; `omacs-add-buffer', `omacs-add-file', `omacs-add-diagnostics', and
;; `omacs-attach-image' attach context without sending.
;; `omacs-composer-diagnostics' reads the active checker in a code buffer.
;; `omacs-interrupt-and-send' replaces the current run with the draft.
;; `omacs-interrupt', `omacs-continue', `omacs-queued-message' and
;; `omacs-deliver-queue' act on the session's run and pending input.
;; `omacs-interrupt-on-quit-h' is also the Doom escape hook entry point.
;; `omacs-composer-up' and `omacs-composer-down' are the arrow keys: they
;; move by line and recall prompts from the first and the last line.

;;; Code:

(require 'omacs)
(require 'omacs-session)
(require 'cl-lib)
(require 'completion-preview)
(require 'flymake)
(require 'image)
(require 'json)
(require 'project)
(require 'seq)
(require 'subr-x)
(require 'thingatpt)
(require 'yank-media)

(declare-function magit-status "ext:magit-status" (&optional directory cache))
(declare-function omacs-restart-session "omacs-sessions" (&optional session))
(declare-function omacs-show-conversation "omacs" (session &optional layout))
(declare-function omacs-transcript-buffer "omacs-transcript" (session &optional create))
(declare-function omacs-transcript-note-command "omacs-transcript" (session text))
(declare-function omacs-transcript-open-last-link "omacs-transcript" (session))
(declare-function omacs-transcript-shell-begin "omacs-transcript" (session key command))
(declare-function omacs-transcript-shell-end "omacs-transcript" (session key data))
(declare-function omacs-transcript-set-footer "omacs-transcript" (buffer key function &optional priority))
(declare-function omacs-transcript-button "omacs-transcript" (label action &rest properties))
(declare-function omacs-copy "omacs-transcript" ())
(declare-function omacs-files-visit "omacs-files" (file &optional line))
(declare-function omacs-ensure-session "omacs-sessions" (&optional root))
(declare-function omacs-host-buffer-url "omacs-host" (buffer))
(declare-function omacs-host-prompt-buffers "omacs-host" (text))
(declare-function omacs-host-buffer-granted-p "omacs-host" (session buffer))
(declare-function omacs-host-grant-buffer "omacs-host" (session buffer))
(declare-function omacs-session-retry-backoff-p "omacs-session" (session))
(declare-function omacs-session-withdraw-held-prompt "omacs-session" (session ticket))
(declare-function omacs-transcript-align-row "omacs-transcript" (left right &optional prefix-width))
(declare-function flycheck-error-line "ext:flycheck" (error))
(declare-function flycheck-error-message "ext:flycheck" (error))
(declare-function flycheck-overlay-errors-at "ext:flycheck" (pos))
(defvar flycheck-current-errors nil)
(defvar flycheck-mode nil)
(defvar omacs-transcript-mode-map)

(defcustom omacs-composer-predict-word nil
  "Whether to ask omp for inline word predictions in the composer.
When enabled, pausing in a prose draft sends the draft to the local omp
process.  Press M-<right> to accept the visible suffix; typing otherwise
dismisses it.
The engine is chosen by omp's spelling.autocomplete setting."
  :type 'boolean
  :group 'omacs)

(defconst omacs-composer--prediction-delay 0.3
  "Seconds to wait after editing or moving point before asking for a suffix.")

(cl-defstruct (omacs-composer--prediction (:constructor omacs-composer--make-prediction))
  text cursor point tick window suffix overlay)

(defvar-local omacs-composer--prediction nil)
(defvar-local omacs-composer--prediction-point nil)
(defvar-local omacs-composer--prediction-timer nil)

(cl-defstruct (omacs-composer--submission (:constructor omacs-composer--make-submission))
  session text revision images slash ticket admitted)

(cl-defstruct (omacs-composer--image (:constructor omacs-composer--make-image))
  name mime size bytes path)

(defconst omacs-composer--image-types
  '((image/png . ".png") (image/jpeg . ".jpg") (image/webp . ".webp")
    (image/gif . ".gif") (image/bmp . ".bmp") (image/tiff . ".tiff")
    (image/avif . ".avif") (image/svg+xml . ".svg") (image/heic . ".heic")))
(defvar omacs-composer--image-directory nil)
(defvar-local omacs-composer--history nil)
(defvar-local omacs-composer--history-index -1)
(defvar-local omacs-composer--history-draft nil)
(defvar-local omacs-composer--queue-width nil)
(defvar omacs-composer--recalling-history nil)

(defvar omacs-composer--submitting nil
  "Submission being handed to the session, before the first ticket notification.")

(defvar omacs-composer--withdrawing nil
  "Held draft ticket currently being withdrawn by the user.")

(defconst omacs-composer--slash-aliases
  '(("q" . "quit") ("providers" . "setup") ("status" . "extensions")
    ("subagents" . "hub") ("rewind" . "branch") ("models" . "model")
    ("plugin" . "plugins") ("worktree" . "wt")))

(defconst omacs-composer--terminal-commands
  '(("new" . omacs-new-session)
    ("resume" . omacs-resume)
    ("delete" . omacs-composer--delete)
    ("exit" . omacs-kill-session)
    ("quit" . omacs-kill-session)
    ("restart" . omacs-restart-session)
    ("hotkeys" . omacs-menu)
    ("copy" . omacs-composer--copy)
    ("open" . omacs-transcript-open-last-link)
    ("local" . omacs-composer--local)
    ("git" . magit-status)
    ("debug" . omacs-composer--log)
    ("btw" . omacs-btw)
    ("hub" . omacs-agents)
    ("tree" . omacs-tree)
    ("branch" . omacs-branch)
    ("fork" . omacs-fork)
    ("goal" . omacs-goal)
    ("login" . omacs-login)
    ("logout" . omacs-logout)
    ("settings" . "Edit config.yml or run omp in a terminal")
    ("setup" . "Edit config.yml or run omp in a terminal")
    ("plan" . "Plan mode is terminal-only; ask for a plan in the prompt instead")
    ("plan-review" . "Plan review is terminal-only")
    ("vibe" . "Vibe mode is terminal-only")
    ("loop" . "Loop mode is terminal-only")
    ("guided-goal" . "Guided goal mode is terminal-only")
    ("tan" . "The tangent-agent controller is terminal-only")
    ("omfg" . "The complaint-to-rule command is terminal-only")
    ("cleanse" . "The diagnostics sweep is terminal-only")
    ("queue" . "Pending memory updates are terminal-only; use the transcript footer for prompts")
    ("clear" . "Start a new session or compact instead")
    ("skills" . "The skills browser is terminal-only; /skill:<name> still works")
    ("extensions" . "The extension dashboard is terminal-only")
    ("agents" . "The agent dashboard is terminal-only")
    ("pause" . "Freezing all agents is terminal-only")
    ("live" . "Live voice is not supported by omacs")
    ("record" . "Screen recording is terminal-only")
    ("collab" . "Collab is terminal-only")
    ("join" . "Collab is terminal-only")
    ("leave" . "Collab is terminal-only"))
  "Appendix B.2 commands, with their local mapping or refusal reason.")

(defvar-keymap omacs-composer-mode-map
  :doc "Keymap for editing and submitting an omacs draft."
  "RET" #'omacs-composer-send
  "<return>" #'omacs-composer-send
  "S-RET" #'omacs-composer-send-follow-up
  "S-<return>" #'omacs-composer-send-follow-up
  "C-RET" #'omacs-composer-send-follow-up
  "C-<return>" #'omacs-composer-send-follow-up
  "M-RET" #'omacs-composer-send-follow-up
  "M-<return>" #'omacs-composer-send-follow-up
  "C-j" #'newline
  "C-c C-k" #'omacs-interrupt
  "C-c C-a" #'omacs-composer-attach
  "C-c C-u" #'omacs-composer-edit-newest
  "C-c C-r" #'omacs-respond
  "C-c C-o" #'omacs-goto-transcript
  "C-c C-t" #'omacs-cycle-thinking
  "C-c C-m" #'omacs-menu
  "C-c <return>" #'omacs-menu
  "TAB" #'completion-at-point
  "<tab>" #'completion-at-point
  "M-<right>" '(menu-item "" omacs-composer-accept-prediction
                          :filter omacs-composer--prediction-binding)
  "M-p" #'omacs-composer-history-previous
  "M-n" #'omacs-composer-history-next
  "M-r" #'omacs-composer-history-search
  "<up>" #'omacs-composer-up
  "<down>" #'omacs-composer-down)

(define-derived-mode omacs-composer-mode text-mode "Omacs Composer"
  "Major mode for editing the draft of an oh-my-pi conversation.
Dictionary completion is off by default.  To enable it again, add
`ispell-completion-at-point' locally in `omacs-composer-mode-hook'."
  (setq-local header-line-format '(:eval (omacs-composer--header)))
  (add-hook 'post-command-hook #'omacs-composer--prediction-post-command nil t)
  (add-hook 'completion-in-region-mode-hook #'omacs-composer--prediction-completion nil t)
  (add-hook 'window-selection-change-functions #'omacs-composer--prediction-window-changed nil t)
  (add-hook 'completion-at-point-functions #'omacs-composer--completion nil t)
  (remove-hook 'completion-at-point-functions #'ispell-completion-at-point t)
  (yank-media-handler (mapcar #'car omacs-composer--image-types)
                      #'omacs-composer--clipboard-image))

(defun omacs-composer--prediction-eligible-p ()
  "Return non-nil when the selected composer can request or show ghost text."
  (and omacs-composer-predict-word
       omacs-buffer-session
       (eq (window-buffer (selected-window)) (current-buffer))
       (not completion-in-region-mode)
       (not (use-region-p))
       (omacs-session-startup-ready omacs-buffer-session)
       (omacs-session-live-p omacs-buffer-session)
       (save-restriction
         (widen)
         (and (eolp)
              (> (point) (line-beginning-position))
              (not (memq (char-before) '(?\s ?\t)))
              (not (memq (char-after (point-min)) '(?/ ?!)))))))

(defun omacs-composer--clear-prediction ()
  "Remove the ghost text and invalidate pending predictions."
  (when omacs-composer--prediction-timer
    (cancel-timer omacs-composer--prediction-timer)
    (setq omacs-composer--prediction-timer nil))
  (when-let* ((prediction omacs-composer--prediction))
    (when-let* ((overlay (omacs-composer--prediction-overlay prediction)))
      (delete-overlay overlay))
    (setq omacs-composer--prediction nil)))

(defun omacs-composer--prediction-completion ()
  "Leave the inline slot to completion in region and its popup."
  (when completion-in-region-mode
    (omacs-composer--clear-prediction)
    (setq omacs-composer--prediction-point nil)))

(defun omacs-composer--prediction-window-changed (_window)
  "Drop predictions when the composer is no longer selected."
  (unless (eq (window-buffer (selected-window)) (current-buffer))
    (omacs-composer--clear-prediction)
    (setq omacs-composer--prediction-point nil)))

(defun omacs-composer--prediction-post-command ()
  "Schedule a prediction once on a pause at a new draft position."
  (cond
   ((not (omacs-composer--prediction-eligible-p))
    (omacs-composer--clear-prediction)
    (setq omacs-composer--prediction-point nil))
   ((or omacs-composer--prediction-timer
        (not (eql omacs-composer--prediction-point (point))))
    (omacs-composer--clear-prediction)
    (setq omacs-composer--prediction-point (point)
          omacs-composer--prediction-timer
          (run-at-time omacs-composer--prediction-delay nil
                       #'omacs-composer--request-prediction (current-buffer))))))

(defun omacs-composer--prediction-current-p (prediction)
  "Return non-nil if PREDICTION belongs to the current editing context."
  (and (eq omacs-composer--prediction prediction)
       (eq (selected-window) (omacs-composer--prediction-window prediction))
       (= (point) (omacs-composer--prediction-point prediction))
       (= (buffer-chars-modified-tick) (omacs-composer--prediction-tick prediction))
       (omacs-composer--prediction-eligible-p)))

(defun omacs-composer--prediction-reply (buffer prediction suffix)
  "Show SUFFIX in BUFFER if PREDICTION still matches the draft."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when (eq omacs-composer--prediction prediction)
        (if (and (stringp suffix) (not (string-empty-p suffix))
                 (omacs-composer--prediction-current-p prediction))
            ;; Use Completion Preview's face, not its synchronous CAPF or TAB map.
            (let ((overlay (make-overlay (point) (point)))
                  (display (propertize suffix 'face 'completion-preview)))
              (put-text-property 0 1 'cursor 1 display)
              (overlay-put overlay 'window (selected-window))
              (overlay-put overlay 'after-string display)
              (setf (omacs-composer--prediction-suffix prediction) suffix
                    (omacs-composer--prediction-overlay prediction) overlay))
          (omacs-composer--clear-prediction))))))

(defun omacs-composer--request-prediction (buffer)
  "Request a ghost suffix for BUFFER's draft and point."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (setq omacs-composer--prediction-timer nil)
      (when (and (eql omacs-composer--prediction-point (point))
                 (omacs-composer--prediction-eligible-p))
        (let* ((text (save-restriction (widen) (buffer-substring-no-properties (point-min) (point-max))))
               (offset (1- (point)))
               ;; Count supplementary characters twice, without encoding a copy.
               (cursor (cl-loop for index below offset
                                sum (if (> (aref text index) #xffff) 2 1)))
               (prediction (omacs-composer--make-prediction
                            :text text :cursor cursor :point (point)
                            :tick (buffer-chars-modified-tick) :window (selected-window))))
          (setq omacs-composer--prediction prediction)
          (condition-case nil
              (omacs-session-request
               omacs-buffer-session "predict_word" (list :text text :cursor cursor)
               :then (lambda (data _) (omacs-composer--prediction-reply
                                      buffer prediction (omacs-get data "suffix")))
               :else (lambda (_message _response)
                       (omacs-composer--prediction-reply buffer prediction nil)))
            (omacs-rpc-error (omacs-composer--clear-prediction))))))))

(defun omacs-composer--prediction-feedback (prediction accepted)
  "Report the shown PREDICTION as ACCEPTED or typed past."
  (when (and omacs-composer-predict-word (omacs-session-live-p omacs-buffer-session))
    (condition-case nil
        (omacs-session-request
         omacs-buffer-session "predict_word_feedback"
         (list :text (omacs-composer--prediction-text prediction)
               :cursor (omacs-composer--prediction-cursor prediction)
               :suggestion (omacs-composer--prediction-suffix prediction)
               :accepted (if accepted t :false))
         :else #'ignore)
      (omacs-rpc-error nil))))

(defun omacs-composer--prediction-visible ()
  "Return the ghost prediction if it is still visible at point."
  (when-let* ((prediction omacs-composer--prediction)
              ((omacs-composer--prediction-suffix prediction))
              ((omacs-composer--prediction-current-p prediction)))
    prediction))

(defun omacs-composer--prediction-binding (binding)
  "Return BINDING only while the prediction can be accepted."
  (and (omacs-composer--prediction-visible) binding))

(defun omacs-composer-accept-prediction ()
  "Insert the ghost-text suffix at point without sending the draft."
  (interactive)
  (let ((prediction (or (omacs-composer--prediction-visible)
                        (user-error "No word prediction at point"))))
    (omacs-composer--clear-prediction)
    (insert (omacs-composer--prediction-suffix prediction))
    (omacs-composer--prediction-feedback prediction t)))

(defun omacs-composer--steering-p (session)
  "Return non-nil when SESSION's send keys steer or queue the draft."
  (memq (omacs-session-activity session) '(working retrying compacting)))

(defun omacs-composer--held-prompt (session)
  "Return the composer draft prompt waiting to be sent by SESSION, if any."
  (when-let* ((pending (omacs-session-get session :composer-pending))
              (ticket (omacs-composer--submission-ticket pending))
              ((eq (omacs-ticket-state ticket) 'held)))
    ticket))

(defun omacs-composer--header ()
  "Show draft attachments and what the send keys do."
  (let* ((session omacs-buffer-session)
         (attachments (and session
                           (mapconcat #'omacs-composer--image-chip
                                      (omacs-session-get session :composer-images) " ")))
         (keys (cond
                ((and session (omacs-composer--held-prompt session))
                 "Prompt held · Interrupt to withdraw")
                ((and session (omacs-composer--steering-p session))
                 (if (display-graphic-p) "RET steers · S-RET queues" "RET steers · M-RET queues"))
                ((and session (eq (omacs-session-activity session) 'starting))
                 "omp is starting · RET holds the prompt until ready")
                ((and session (eq (omacs-session-activity session) 'stopped))
                 "omp is stopped · RET offers to start it")
                (t "RET send · C-j newline"))))
    (if (and attachments (not (string-empty-p attachments)))
        (concat " " attachments " · " keys)
      (concat " " keys))))

(defun omacs-composer--changed (beg end old-length)
  "Advance the draft revision and invalidate predictions after an edit.
BEG and END delimit the new text; OLD-LENGTH is the old range length."
  (let* ((prediction omacs-composer--prediction)
         (suffix (and prediction (omacs-composer--prediction-suffix prediction))))
    (omacs-composer--clear-prediction)
    (setq omacs-composer--prediction-point nil)
    ;; As in omp, report an explicit rejection only when typed text diverges.
    (when (and suffix (eq this-command 'self-insert-command)
               (eq (selected-window) (omacs-composer--prediction-window prediction))
               (= beg (omacs-composer--prediction-point prediction))
               (zerop old-length) (< beg end))
      (let* ((length (min (- end beg) (length suffix)))
             (typed (buffer-substring-no-properties beg (+ beg length))))
        (unless (eq t (compare-strings typed 0 length suffix 0 length t))
          (omacs-composer--prediction-feedback prediction nil)))))
  (unless omacs-composer--recalling-history
    (setq omacs-composer--history-index -1
          omacs-composer--history nil
          omacs-composer--history-draft nil))
  (let ((session omacs-buffer-session))
    (omacs-session-put session :composer-revision
                       (1+ (omacs-session-get session :composer-revision 0)))))

(defun omacs-composer--command-annotation (candidate rows)
  "Annotate CANDIDATE with the hint and description in ROWS."
  (let* ((entry (assoc-default candidate rows))
         (hint (or (omacs-get entry "input" "hint") (omacs-get entry "usage")))
         (description (omacs-get entry "description")))
    (concat (and hint (concat " " hint))
            (and description (concat "  " description)))))

(defun omacs-composer--command-capf (start end entries &optional prefix)
  "Complete ENTRIES from START to END, optionally adding PREFIX to names."
  (let ((rows (mapcar (lambda (entry)
                       (cons (concat prefix (omacs-get entry "name")) entry))
                     entries)))
    (list start end rows
          :annotation-function
          (lambda (candidate) (omacs-composer--command-annotation candidate rows)))))

(defun omacs-composer--slash-capf (session)
  "Complete a leading slash command or its first argument from SESSION."
  (let ((position (point))
        (commands (omacs-session-commands session)))
    (save-excursion
      (goto-char (point-min))
      (when (looking-at "/\\([^[:space:]]*\\)\\(?:[ \t]+\\([^[:space:]]*\\)\\)?")
        (cond
         ((<= (1+ (point-min)) position (match-end 1))
          (omacs-composer--command-capf (point-min) (match-end 1) commands "/"))
         ((and (match-beginning 2)
               (<= (match-beginning 2) position (match-end 2)))
          (let* ((start (match-beginning 2))
                 (end (match-end 2))
                 (name (match-string-no-properties 1))
                 (command (seq-find
                           (lambda (entry)
                             (or (equal name (omacs-get entry "name"))
                                 (seq-contains-p (omacs-get entry "aliases") name)))
                           commands))
                 (subcommands (omacs-get command "subcommands")))
            (unless (seq-empty-p subcommands)
              (omacs-composer--command-capf start end subcommands)))))))))

(defun omacs-composer--project-files (session)
  "Return cached project files relative to SESSION's working directory."
  (let* ((cwd (omacs-session-cwd session))
         (cache (omacs-session-get session :composer-files))
         (now (float-time)))
    (if (and (equal cwd (car cache)) (< (- now (cadr cache)) 5))
        (cddr cache)
      (let* ((root (omacs-session-root session))
             (project (or (project-current nil root) (cons 'transient root)))
             (files (mapcar (lambda (file) (file-relative-name (expand-file-name file root) cwd))
                            (project-files project (list root)))))
        (omacs-session-put session :composer-files (cons cwd (cons now files)))
        files))))

(defun omacs-composer--mention (path &optional quote)
  "Format PATH as a file mention, honoring QUOTE when possible."
  (let ((delimiter
         (cond
          ((and quote (not (string-search (char-to-string quote) path))) quote)
          ((not (string-match-p
                 "\\(?:[[:space:]@\"']\\|\\`[][({<`]\\|[][)}>.,;:!?`]\\'\\)" path)) nil)
          ((not (string-search "\"" path)) ?\")
          ((not (string-search "'" path)) ?')
          (t (user-error "This file name cannot be quoted by omp: %s" path)))))
    (if delimiter (format "@%c%s%c" delimiter path delimiter) (concat "@" path))))

(defun omacs-composer--file-capf (session)
  "Complete a project file mention at point from SESSION's file cache."
  (let ((line (buffer-substring-no-properties (pos-bol) (point))))
    (when (string-match
           "\\(?:\\`\\|[[:blank:]([{<\"'`]\\)\\(@\\)\\(?:\"[^\"\n]*\\|'[^'\n]*\\|[^[:space:]@\"']*\\)\\'"
           line)
      (let* ((at (+ (pos-bol) (match-beginning 1)))
             (quote (and (< (1+ at) (point))
                         (let ((character (char-after (1+ at))))
                           (and (memq character '(?\" ?')) character))))
             (start (+ at (if quote 2 1)))
             (end (save-excursion
                    (skip-chars-forward (if quote (concat "^" (string quote) "\n")
                                          "^ \t\n@\"'") (pos-eol))
                    (point))))
        (list start end (omacs-composer--project-files session)
              :exit-function
              (lambda (file status)
                (when (memq status '(finished exact))
                  (let* ((mention (omacs-composer--mention file quote))
                         (end (+ start (length file)))
                         (replacement-end (if (and quote (eq quote (char-after end)))
                                              (1+ end) end)))
                    (unless (equal mention (buffer-substring-no-properties at replacement-end))
                      (goto-char at)
                      (delete-region at replacement-end)
                      (insert mention))))))))))

(defun omacs-composer--completion ()
  "Complete a slash command, its subcommand, or a project file mention."
  (when-let* ((session omacs-buffer-session))
    (or (omacs-composer--file-capf session)
        (omacs-composer--slash-capf session))))

(defun omacs-composer--detach ()
  "Keep the draft when its editable view is killed or changes mode."
  (omacs-composer--clear-prediction)
  (when (eq (omacs-session-composer-buffer omacs-buffer-session) (current-buffer))
    (setf (omacs-session-draft omacs-buffer-session)
          (omacs-composer-text omacs-buffer-session)
          (omacs-session-composer-buffer omacs-buffer-session) nil)))

(defun omacs-composer-buffer (session &optional create)
  "Return SESSION's composer buffer, making it if CREATE is non-nil."
  (let ((buffer (omacs-session-composer-buffer session)))
    (cond
     ((buffer-live-p buffer) buffer)
     (create
      (setq buffer (generate-new-buffer (omacs-session-buffer-name session 'composer)))
      (with-current-buffer buffer
        (setq default-directory (omacs-session-cwd session))
        (omacs-composer-mode)
        (setq omacs-buffer-session session
              omacs-buffer-kind 'composer)
        (let ((buffer-undo-list t))
          (insert (or (omacs-session-draft session) "")))
        (add-hook 'after-change-functions #'omacs-composer--changed nil t)
        (add-hook 'kill-buffer-hook #'omacs-composer--detach nil t)
        (add-hook 'change-major-mode-hook #'omacs-composer--detach nil t))
      (setf (omacs-session-composer-buffer session) buffer)
      (omacs-session-notify session 'composer buffer)
      buffer))))

(defun omacs-composer-text (session)
  "Return SESSION's draft, even when its composer buffer is gone."
  (if-let* ((buffer (omacs-composer-buffer session)))
      (with-current-buffer buffer
        (save-restriction
          (widen)
          (buffer-substring-no-properties (point-min) (point-max))))
    (or (omacs-session-draft session) "")))

(defun omacs-composer-set-text (session text)
  "Replace SESSION's draft with TEXT as one undoable change."
  (if-let* ((buffer (omacs-composer-buffer session)))
      (with-current-buffer buffer
        (save-restriction
          (widen)
          (undo-boundary)
          (atomic-change-group
            (delete-region (point-min) (point-max))
            (insert text))
          (undo-boundary)))
    (setf (omacs-session-draft session) text)
    (omacs-session-put session :composer-revision
                       (1+ (omacs-session-get session :composer-revision 0)))))

(defun omacs-composer-insert (session text &optional front images)
  "Insert TEXT into SESSION's draft and retain restored wire IMAGES.
With FRONT non-nil, prepend TEXT, separating it from existing text."
  (unless (string-empty-p text)
    (if-let* ((buffer (omacs-composer-buffer session)))
        (with-current-buffer buffer
          (save-restriction
            (widen)
            (undo-boundary)
            (if front
                (save-excursion
                  (goto-char (point-min))
                  (insert text (if (eobp) "" "\n\n")))
              (insert text))
            (undo-boundary)))
      (let ((draft (omacs-composer-text session)))
        (omacs-composer-set-text
         session (if front
                     (concat text (unless (string-empty-p draft) "\n\n") draft)
                   (concat draft text))))))
  (unless (seq-empty-p images)
    (let ((current (omacs-session-get session :composer-images))
          (chips (seq-map #'omacs-composer--image-from-wire images)))
      (omacs-composer--set-images
       session (if front (vconcat chips current) (vconcat current chips))))))

(defun omacs-composer--session ()
  "Return the session for the current command, or report its absence."
  (or (omacs-session-for-buffer) (user-error "No omacs session in this project")))

(defun omacs-composer--source-path (session)
  "Return the code buffer's name, relative to SESSION for a visited file."
  (if buffer-file-name
      (file-relative-name buffer-file-name (omacs-session-cwd session))
    (buffer-name)))

(defun omacs-composer--add-context (session text)
  "Append a separate paragraph of context TEXT to SESSION's draft."
  (if-let* ((buffer (omacs-composer-buffer session)))
      (with-current-buffer buffer
        (save-restriction
          (widen)
          (save-excursion
            (goto-char (point-max))
            (omacs-composer-insert
             session (concat (unless (bobp) (if (bolp) "\n" "\n\n")) text)))))
    (omacs-composer-insert
     session (concat (unless (string-empty-p (omacs-composer-text session)) "\n\n") text))))

(defun omacs-composer--region-context (session beg end)
  "Describe BEG through END of the current buffer as fenced context for SESSION."
  (let ((text (buffer-substring-no-properties beg end))
        (start-line (line-number-at-pos beg t))
        (end-line (line-number-at-pos (max beg (1- end)) t))
        (fence-width 3)
        (offset 0))
    (while (string-match "`\\{3,\\}" text offset)
      (setq offset (match-end 0)
            fence-width (max fence-width (1+ (- offset (match-beginning 0))))))
    (let ((fence (make-string fence-width ?`)))
      (format "%s%s:%d-%d\n%s%s%s" fence (omacs-composer--source-path session)
              start-line end-line text (if (string-suffix-p "\n" text) "" "\n") fence))))

(defun omacs-add-region (beg end)
  "Add the active region BEG to END, or the defun at point, to the draft.
The fenced block is labelled with the source and the inclusive line range."
  (interactive
   (if (use-region-p)
       (list (region-beginning) (region-end))
     (let ((bounds (bounds-of-thing-at-point 'defun)))
       (unless bounds (user-error "No region or defun at point"))
       (list (car bounds) (cdr bounds)))))
  (let ((session (omacs-composer--session)))
    (omacs-composer--add-context session (omacs-composer--region-context session beg end))))

(defun omacs-add-buffer ()
  "Add the current buffer's file as a mention in the draft.
Offer an editor URL instead for modified buffers when the bridge is on."
  (interactive)
  (let* ((session (omacs-composer--session))
         (buffer (current-buffer))
         (scope (omacs-session-get session :composer-sharing-scope))
         (url (and (buffer-modified-p) (omacs-host-buffer-url buffer))))
    (cond
     ((and url
           (let ((use-short-answers nil))
             (yes-or-no-p "Add a link to this buffer's unsaved text? ")))
      (unless (and (eq scope (omacs-session-get session :composer-sharing-scope))
                   (equal url (omacs-host-buffer-url buffer)))
        (user-error "The session or shared buffer changed; no link was added"))
      (omacs-host-grant-buffer session buffer)
      (omacs-composer--add-context session url))
     (buffer-file-name
      (omacs-composer--add-context session (omacs-composer--mention (omacs-composer--source-path session))))
     (t (user-error "This buffer does not visit a file")))))

(defun omacs-composer--read-file (session prompt)
  "Read an existing file with PROMPT from SESSION's current directory."
  (let ((default-directory (omacs-session-cwd session)))
    (expand-file-name (read-file-name prompt default-directory nil t))))

(defun omacs-add-file (file)
  "Add a mention of FILE to the current omacs draft."
  (interactive (list (omacs-composer--read-file (omacs-composer--session) "Add file: ")))
  (let ((session (omacs-composer--session)))
    (omacs-composer--add-context
     session (omacs-composer--mention (file-relative-name file (omacs-session-cwd session))))))

(defun omacs-composer-diagnostics (&optional all)
  "Return active checker diagnostics as (LINE . MESSAGE) pairs.
Use the current buffer's Flycheck or Flymake diagnostics at point, or
all diagnostics in the buffer when ALL is non-nil."
  (save-restriction
    (widen)
    (cond
     ((bound-and-true-p flycheck-mode)
      (mapcar (lambda (diagnostic)
                (cons (or (flycheck-error-line diagnostic) 1)
                      (flycheck-error-message diagnostic)))
              (if all flycheck-current-errors (flycheck-overlay-errors-at (point)))))
     (flymake-mode
      (mapcar (lambda (diagnostic)
                (cons (line-number-at-pos (flymake-diagnostic-beg diagnostic) t)
                      (flymake-diagnostic-text diagnostic)))
              (if all (flymake-diagnostics) (flymake-diagnostics (point))))))))

(defun omacs-add-diagnostics (&optional all)
  "Add the diagnostics at point to the draft, or all in the buffer with ALL."
  (interactive "P")
  (let ((diagnostics (omacs-composer-diagnostics all))
        (session (omacs-composer--session)))
    (unless diagnostics (user-error "No diagnostics to add"))
    (let ((path (omacs-composer--source-path session)))
      (omacs-composer--add-context
       session (mapconcat (pcase-lambda (`(,line . ,message))
                            (format "%s:%d: %s" path line
                                    (replace-regexp-in-string "[\r\n]+[ \t]*" " " message)))
                          diagnostics "\n")))))

(defun omacs-composer--set-images (session images)
  "Set SESSION's draft IMAGES and refresh the attachment header."
  (omacs-session-put session :composer-images images)
  (when-let* ((buffer (omacs-composer-buffer session)))
    (with-current-buffer buffer
      (force-mode-line-update))))

(defun omacs-composer--image-chip (image)
  "Return the header line label for IMAGE."
  (let ((name (replace-regexp-in-string
               "%" "%%" (omacs-composer--image-name image) t t)))
    (propertize (concat "[" name "]") 'face 'font-lock-constant-face)))

(defun omacs-composer--image-from-wire (image)
  "Turn a returned wire IMAGE into a draft chip."
  (if (omacs-composer--image-p image)
      image
    (let* ((mime (omacs-get image "mimeType"))
           (bytes (base64-decode-string (omacs-get image "data"))))
      (omacs-composer--make-image :name (concat "Queued " mime) :mime mime
                                  :size (length bytes) :bytes bytes))))

(defun omacs-composer--image-file-bytes (file)
  "Read the image in FILE without decoding its bytes."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally file)
    (buffer-string)))

(defun omacs-composer--add-image (session name mime bytes)
  "Attach an image from BYTES with NAME and MIME to SESSION."
  (let* ((data (if (multibyte-string-p bytes) (encode-coding-string bytes 'no-conversion) bytes))
         (image (omacs-composer--make-image :name name :mime (symbol-name mime)
                                           :size (length data) :bytes data)))
    (omacs-composer-insert session "" nil (list image))))

(defun omacs-composer--clipboard-image (mime bytes)
  "Attach the clipboard's MIME image BYTES to the current draft."
  (omacs-composer--add-image (omacs-composer--session)
                             (concat "Clipboard" (alist-get mime omacs-composer--image-types))
                             mime bytes))

(defun omacs-attach-image (&optional file)
  "Attach image FILE to the draft, or use the clipboard with a prefix argument."
  (interactive (list (unless current-prefix-arg
                       (omacs-composer--read-file (omacs-composer--session) "Attach image: "))))
  (let ((session (omacs-composer--session)))
    (if (not file)
        (with-current-buffer (omacs-composer-buffer session t)
          (yank-media))
      (let* ((bytes (omacs-composer--image-file-bytes file))
             (type (image-type-from-data bytes))
             (extension (downcase (or (file-name-extension file t) "")))
             (mime (or (and type (intern (if (eq type 'svg) "image/svg+xml" (format "image/%s" type))))
                       (if (equal extension ".jpeg") 'image/jpeg
                         (car (rassoc extension omacs-composer--image-types))))))
        (unless (assq mime omacs-composer--image-types)
          (user-error "Unrecognized image format: %s" file))
        (omacs-composer--add-image session (file-name-nondirectory file) mime bytes)))))

(defun omacs-composer--remove-image (session images)
  "Choose which image from IMAGES to remove from SESSION's draft."
  (let* ((index 0)
         (choices (seq-map (lambda (image)
                             (cons (format "%d. %s" (cl-incf index) (omacs-composer--image-name image))
                                   image))
                           images))
         (choice (completing-read "Remove image: " choices nil t)))
    (when-let* ((image (cdr (assoc choice choices))))
      (omacs-composer--set-images session (remq image (append images nil))))))

(defun omacs-composer-attach ()
  "Choose a file or clipboard attachment, or remove a draft image."
  (interactive)
  (let* ((session (omacs-composer--session))
         (images (omacs-session-get session :composer-images))
         (choice
          (read-char-choice
           (concat "Attach: [f]ile, [i]mage file, [c]lipboard image"
                   (when images ", [r]emove image") " ")
           (if images '(?f ?i ?c ?r) '(?f ?i ?c)))))
    (pcase choice
      (?f (call-interactively #'omacs-add-file))
      (?i (omacs-attach-image (omacs-composer--read-file session "Attach image: ")))
      (?c (omacs-attach-image))
      (?r (omacs-composer--remove-image session images)))))

(defun omacs-composer--delete-image-directory ()
  "Delete the private directory used for large attachments."
  (when (and omacs-composer--image-directory (file-directory-p omacs-composer--image-directory))
    (delete-directory omacs-composer--image-directory t)))

(defun omacs-composer--image-mention (session image)
  "Write IMAGE to a private temporary file and return its mention for SESSION."
  (unless (omacs-composer--image-path image)
    (unless omacs-composer--image-directory
      (setq omacs-composer--image-directory (make-temp-file "omacs-images-" t))
      (add-hook 'kill-emacs-hook #'omacs-composer--delete-image-directory))
    (let* ((mime (intern (omacs-composer--image-mime image)))
           (file (make-temp-file (expand-file-name "image-" omacs-composer--image-directory)
                                 nil (alist-get mime omacs-composer--image-types))))
      (let ((coding-system-for-write 'no-conversion))
        (write-region (omacs-composer--image-bytes image) nil file nil 'silent))
      (setf (omacs-composer--image-path image) file
            (omacs-composer--image-bytes image) nil)))
  (let ((mention (omacs-composer--mention (omacs-composer--image-path image)))
        (mentions (or (omacs-session-get session :composer-image-mentions)
                      (omacs-session-put session :composer-image-mentions
                                         (make-hash-table :test #'equal)))))
    (puthash mention image mentions)
    mention))

(defun omacs-composer--prompt-content (session text images)
  "Return (MESSAGE . INLINE-IMAGES) for SESSION's TEXT and IMAGES."
  (let (mentions inline)
    (seq-doseq (image images)
      (if (> (omacs-composer--image-size image) omacs-inline-image-max-bytes)
          (push (omacs-composer--image-mention session image) mentions)
        (let ((bytes (or (omacs-composer--image-bytes image)
                         (omacs-composer--image-file-bytes (omacs-composer--image-path image)))))
          (push (list :type "image" :mimeType (omacs-composer--image-mime image)
                      :data (base64-encode-string bytes t))
                inline))))
    (cons (if mentions
              (string-join (if (string-empty-p text)
                               (nreverse mentions)
                             (cons text (nreverse mentions)))
                           "\n")
            text)
          (and inline (vconcat (nreverse inline))))))

(defun omacs-composer--returned-entry (session text images)
  "Recover draft (TEXT . CHIPS) from SESSION's returned TEXT and IMAGES."
  (let ((mentions (omacs-session-get session :composer-image-mentions))
        files)
    (when mentions
      (let ((continue t))
        (while continue
          (let* ((newline (string-match "\n[^\n]*\\'" text))
                 (mention (if newline (substring text (1+ newline)) text))
                 (chip (gethash mention mentions)))
            (setq continue chip)
            (when chip
              (push chip files)
              (setq text (if newline (substring text 0 newline) "")))))))
    (cons text (nconc (mapcar #'omacs-composer--image-from-wire images) files))))

(defun omacs-composer--show (session kind)
  "Select the view of KIND for SESSION, showing the conversation if needed."
  (let* ((buffer (if (eq kind 'composer)
                     (omacs-composer-buffer session t)
                   (omacs-transcript-buffer session t)))
         (window (or (get-buffer-window buffer)
                     (progn
                       (omacs-show-conversation session)
                       (get-buffer-window buffer)))))
    (unless window
      (user-error "No window for the omacs %s" kind))
    (select-window window)))

(defun omacs-goto-transcript ()
  "Select the current session's transcript window."
  (interactive)
  (omacs-composer--show (omacs-composer--session) 'transcript))

(defun omacs-goto-composer ()
  "Select the current session's composer window."
  (interactive)
  (omacs-composer--show (omacs-composer--session) 'composer))

(defun omacs-composer--begin-submission (submission)
  "Mark SUBMISSION pending, or return nil if its draft is already pending."
  (let* ((session (omacs-composer--submission-session submission))
         (revision (omacs-composer--submission-revision submission))
         (pending (omacs-session-get session :composer-pending)))
    (cond
     ((not revision) t)
     ((and pending (eql revision (omacs-composer--submission-revision pending)))
      (message "This draft was already sent; waiting for omp")
      nil)
     (t (omacs-session-put session :composer-pending submission)))))

(defun omacs-composer--end-submission (submission)
  "Stop tracking pending SUBMISSION, without clearing a newer submission."
  (let ((session (omacs-composer--submission-session submission)))
    (when (eq submission (omacs-session-get session :composer-pending))
      (omacs-session-put session :composer-pending nil))))

(defun omacs-composer--clear-snapshot (submission &optional keep-images)
  "Clear unchanged SUBMISSION, preserving its images when KEEP-IMAGES is non-nil."
  (let ((session (omacs-composer--submission-session submission)))
    (when (equal (omacs-composer--submission-revision submission)
                 (omacs-session-get session :composer-revision 0))
      (omacs-composer-set-text session ""))
    (when-let* ((sent (and (not keep-images) (omacs-composer--submission-images submission)))
                (current (omacs-session-get session :composer-images)))
      (omacs-composer--set-images session (seq-remove (lambda (image) (seq-contains-p sent image #'eq))
                                                     current)))))

(defun omacs-composer--restore-submission (submission &optional withdrawn)
  "Put SUBMISSION back without replacing new edits.
Restore a WITHDRAWN draft only when its current text is empty."
  (let* ((session (omacs-composer--submission-session submission))
         (text (omacs-composer--submission-text submission))
         (draft (omacs-composer-text session))
         (images (omacs-composer--submission-images submission)))
    (unless (and withdrawn (not (string-empty-p draft)))
      (omacs-composer-insert session
                             (if (or (equal text draft)
                                     (and (omacs-composer--submission-revision submission)
                                          (not (omacs-composer--submission-admitted submission))
                                          (string-search text draft)))
                                 ""
                               text)
                             t
                             (seq-remove
                              (lambda (image) (seq-contains-p (omacs-session-get session :composer-images) image #'eq))
                              images)))))

(defun omacs-composer--warning (session text source)
  "Show warning TEXT both in SESSION's transcript and in the echo area.
SOURCE identifies the operation that produced it."
  (message "%s" text)
  (omacs-session-notify session 'notice (list :level 'warning :text text :source source)))

(defun omacs-composer--ticket (session ticket)
  "Apply a change to composer-owned TICKET in SESSION."
  (let* ((state (omacs-ticket-state ticket))
         (submissions (omacs-session-get session :composer-submissions))
         (submission (and submissions (gethash ticket submissions))))
    ;; The first state, including an immediate abort, is notified by `omacs-session-prompt'.
    (when (and (not submission) omacs-composer--submitting
               (eq session (omacs-composer--submission-session omacs-composer--submitting))
               (not (omacs-composer--submission-ticket omacs-composer--submitting))
               (memq state '(held sent failed aborted)))
      (setq submission omacs-composer--submitting)
      (unless submissions
        (setq submissions (omacs-session-put session :composer-submissions
                                             (make-hash-table :test #'eq))))
      (setf (omacs-composer--submission-ticket submission) ticket)
      (puthash ticket submission submissions))
    (when submission
      (when (memq state '(admitted failed local completed aborted errored))
        (omacs-composer--end-submission submission))
      (when (and (omacs-composer--submission-revision submission)
                 (memq state '(held sent failed aborted)))
        (when-let* ((buffer (omacs-composer-buffer session)))
          (with-current-buffer buffer (force-mode-line-update))))
      (pcase state
        ('sent
         (when (omacs-composer--submission-slash submission)
           (omacs-transcript-note-command session (omacs-ticket-text ticket))))
        ((or 'admitted 'local)
         (unless (omacs-composer--submission-admitted submission)
           (setf (omacs-composer--submission-admitted submission) t)
           (omacs-composer--clear-snapshot submission)
           (omacs-composer--save-history session (omacs-composer--submission-text submission))))
        ('failed (message "%s" (omacs-ticket-error ticket)))
        ('aborted
         (unless (omacs-composer--submission-admitted submission)
           (omacs-composer--restore-submission submission (eq ticket omacs-composer--withdrawing))))
        ('errored
         (omacs-composer--restore-submission submission)
         (omacs-composer--warning session "Prompt failed; returned to the draft" 'prompt)))
      (when (memq state '(failed local completed aborted errored))
        (remhash ticket submissions)
        (when (eq submission (omacs-session-get session :composer-slash))
          (omacs-session-put session :composer-slash nil))))))

(defun omacs-composer--offer-save (session)
  "Ask about each modified file buffer in SESSION's project before sending."
  (when (eq omacs-save-before-send 'ask)
    (dolist (buffer (buffer-list))
      (when (buffer-live-p buffer)
        (with-current-buffer buffer
          (when (and buffer-file-name (buffer-modified-p)
                     (not (file-remote-p buffer-file-name))
                     (file-in-directory-p buffer-file-name (omacs-session-root session))
                     (y-or-n-p (format "Save %s before sending? " (buffer-name))))
            (save-buffer)))))))

(defun omacs-composer--restart-offer (session)
  "Offer to restart stopped SESSION without sending its draft."
  (when (y-or-n-p (if (omacs-session-file session)
                      "Omp is stopped; restart this session? "
                    "Omp has no saved session; start it again? "))
    (omacs-restart-session session)))

(defun omacs-composer--confirm-buffer-shares (session text)
  "Confirm each buffer named by TEXT and return SESSION's before-send guard."
  (let ((scope (omacs-session-get session :composer-sharing-scope))
        (targets (cl-loop for buffer in (omacs-host-prompt-buffers text)
                          collect (list buffer (omacs-host-buffer-url buffer) (buffer-name buffer)
                                        (omacs-host-buffer-granted-p session buffer)))))
    (let ((use-short-answers nil))
      (pcase-dolist (`(,_ ,_ ,name ,granted) targets)
        (unless (or granted (yes-or-no-p (format "Share buffer %S with the agent? " name)))
          (user-error "Prompt not sent; buffer sharing was declined"))))
    (when targets
      (unless (and (eq scope (omacs-session-get session :composer-sharing-scope))
                   (cl-every (pcase-lambda (`(,buffer ,url . ,_))
                               (equal url (omacs-host-buffer-url buffer)))
                             targets))
        (user-error "The session or shared buffer changed; prompt not sent"))
      (pcase-dolist (`(,buffer ,_ ,_ ,granted) targets)
        (unless granted (omacs-host-grant-buffer session buffer)))
      (lambda ()
        (or (and (eq scope (omacs-session-get session :composer-sharing-scope))
                 (cl-every (pcase-lambda (`(,buffer ,url . ,_))
                             (and (equal url (omacs-host-buffer-url buffer))
                                  (omacs-host-buffer-granted-p session buffer)))
                           targets))
            (progn
              (omacs-composer--warning session "A buffer link changed; prompt returned to the draft" 'prompt)
              nil))))))

(defun omacs-composer--prompt (submission text behavior &optional replace)
  "Send TEXT via SUBMISSION with streaming BEHAVIOR or REPLACE the active run."
  (let* ((session (omacs-composer--submission-session submission))
         (slash (omacs-composer--submission-slash submission)))
    (cond
     ((and slash (omacs-session-get session :composer-slash))
      (message "An omacs slash command is already in flight"))
     ((omacs-composer--begin-submission submission)
      (unwind-protect
          (progn
            (omacs-composer--offer-save session)
            (pcase-let ((before-send (omacs-composer--confirm-buffer-shares session text))
                        (`(,message . ,images)
                         (omacs-composer--prompt-content
                          session text (omacs-composer--submission-images submission)))
                        (omacs-composer--submitting submission))
              (when slash (omacs-session-put session :composer-slash submission))
              (condition-case nil
                  (omacs-session-prompt session message :behavior behavior :images images
                                        :replace replace :before-send before-send)
                (omacs-rpc-frame-too-large
                 (user-error "Draft exceeds the RPC input limit; shorten it or remove an attachment")))))
        (unless (omacs-composer--submission-ticket submission)
          (omacs-composer--end-submission submission)
          (when (eq submission (omacs-session-get session :composer-slash))
            (omacs-session-put session :composer-slash nil))))))))

(defconst omacs-composer--history-length 100
  "Number of recent prompts available in an omacs project's history ring.")

(defun omacs-composer--save-history (session text)
  "Append an admitted prompt TEXT from SESSION to the project history file."
  (unless (string-blank-p text)
    (condition-case err
        (let ((file (expand-file-name omacs-history-file))
              (coding-system-for-write 'utf-8-unix))
          (make-directory (file-name-directory file) t)
          (with-file-modes #o600
            (write-region (concat (json-serialize (vector (omacs-session-root session) text)) "\n")
                          nil file t 'silent)))
      (file-error (omacs-log "Cannot save omacs prompt history: %s" (error-message-string err))))))

(defun omacs-composer--read-history (session)
  "Read SESSION's project history newest first, omitting consecutive duplicates."
  (when (file-readable-p omacs-history-file)
    (with-temp-buffer
      (let ((coding-system-for-read 'utf-8-unix)
            (root (omacs-session-root session))
            (remaining omacs-composer--history-length)
            prompts)
        (insert-file-contents omacs-history-file)
        (goto-char (point-max))
        (while (and (> remaining 0) (= (forward-line -1) 0))
          (let ((entry (condition-case nil
                           (json-parse-string (buffer-substring-no-properties (point) (line-end-position)))
                         (json-parse-error nil))))
            (when (and (vectorp entry) (= (length entry) 2)
                       (equal (aref entry 0) root)
                       (stringp (aref entry 1))
                       (not (equal (aref entry 1) (car prompts))))
              (push (aref entry 1) prompts)
              (cl-decf remaining))))
        (nreverse prompts)))))

(defun omacs-composer--init-history (session)
  "Load the browsing history for SESSION and remember the unsent draft."
  (when (< omacs-composer--history-index 0)
    (setq omacs-composer--history (omacs-composer--read-history session)
          omacs-composer--history-draft (omacs-composer-text session))))

(defun omacs-composer--visit-history (session index)
  "Show SESSION's history at INDEX, or restore the original draft at -1."
  (let ((omacs-composer--recalling-history t))
    (setq omacs-composer--history-index index)
    (omacs-composer-set-text
     session (if (< index 0) omacs-composer--history-draft
               (nth index omacs-composer--history)))))

(defun omacs-composer-history-previous ()
  "Recall the previous prompt in the current project's history."
  (interactive)
  (let ((session (omacs-composer--session)))
    (omacs-composer--init-history session)
    (let ((index (1+ omacs-composer--history-index)))
      (if (< index (length omacs-composer--history))
          (omacs-composer--visit-history session index)
        (message "No earlier omacs prompt")))))

(defun omacs-composer-history-next ()
  "Recall the next prompt in project history, or the unsent draft."
  (interactive)
  (if (< omacs-composer--history-index 0)
      (message "No later omacs prompt")
    (omacs-composer--visit-history (omacs-composer--session) (1- omacs-composer--history-index))))

(defun omacs-composer--edge-line-p (direction)
  "Return non-nil if point is on the first line, or on the last one.
DIRECTION is -1 for the first line and 1 for the last.  Lines are screen
lines where the arrow keys move by screen lines."
  (save-excursion
    (cond
     (line-move-visual (zerop (vertical-motion direction)))
     ((< direction 0) (= (pos-bol) (point-min)))
     (t (= (pos-eol) (point-max))))))

(defun omacs-composer--arrow-moves-only-p ()
  "Return non-nil when an arrow key must move and recall nothing.
That is with a prefix argument, and while text is being selected."
  (or current-prefix-arg this-command-keys-shift-translated (region-active-p)))

(defun omacs-composer--move-line (command)
  "Run the line motion COMMAND as if its own key had been pressed.
`line-move' keeps the column only across commands of these two names."
  (setq this-command command)
  (call-interactively command))

(defun omacs-composer--recall-at-edge (direction)
  "Recall the prompt before the one shown, or the one after it.
DIRECTION is -1 for the prompt before and 1 for the one after.  Leave
point where the next press steps one prompt further, as omp's editor
does: at the start of a prompt of several lines reached going up, and
otherwise at the end."
  (let ((index omacs-composer--history-index))
    (if (< direction 0)
        (omacs-composer-history-previous)
      (omacs-composer-history-next))
    (unless (eql index omacs-composer--history-index)
      (goto-char (point-max))
      (when (and (< direction 0) (not (omacs-composer--edge-line-p -1)))
        (goto-char (point-min))))))

(defun omacs-composer-up ()
  "Move up a line, or recall the prompt before the one shown.
This follows omp's own editor.  In an empty draft, show the last prompt.
On the first line of a recalled prompt, show the prompt before it.  On
the first line of a draft being written, only go to its start: such a
draft is never replaced.  With a prefix argument, and while text is
being selected, move as `previous-line' does."
  (interactive)
  (cond
   ((omacs-composer--arrow-moves-only-p)
    (omacs-composer--move-line #'previous-line))
   ((= (point-min) (point-max))
    (omacs-composer--recall-at-edge -1))
   ((not (omacs-composer--edge-line-p -1))
    (omacs-composer--move-line #'previous-line))
   ((>= omacs-composer--history-index 0)
    (omacs-composer--recall-at-edge -1))
   (t
    (goto-char (point-min)))))

(defun omacs-composer-down ()
  "Move down a line, or recall the prompt after the one shown.
This follows omp's own editor.  On the last line of a recalled prompt,
show the prompt after it, and after the newest one the draft that was
there before.  On the last line of a draft being written, only go to
its end.  With a prefix argument, and while text is being selected,
move as `next-line' does."
  (interactive)
  (cond
   ((omacs-composer--arrow-moves-only-p)
    (omacs-composer--move-line #'next-line))
   ((not (omacs-composer--edge-line-p 1))
    (omacs-composer--move-line #'next-line))
   ((>= omacs-composer--history-index 0)
    (omacs-composer--recall-at-edge 1))
   (t
    (goto-char (point-max)))))

(defun omacs-composer-history-search ()
  "Search the current project's prompt history and recall a match."
  (interactive)
  (let ((session (omacs-composer--session))
        (completion-styles '(substring basic)))
    (omacs-composer--init-history session)
    (unless omacs-composer--history (user-error "No omacs prompt history for this project"))
    (let* ((history omacs-composer--history)
           (prompt
            (completing-read
             "Prompt history: "
             (lambda (input predicate action)
               (if (eq action 'metadata)
                   '(metadata (display-sort-function . identity) (cycle-sort-function . identity))
                 (complete-with-action action history input predicate)))
             nil t)))
      (when-let* ((index (seq-position omacs-composer--history prompt #'equal)))
        (omacs-composer--visit-history session index)))))

(defun omacs-composer--slash-name (text)
  "Return the initial slash name in TEXT without changing the invocation."
  (when (string-match "\\`/\\([^[:space:]]+\\)" text)
    (match-string 1 text)))

(defun omacs-composer--terminal-command (session name)
  "Return SESSION's terminal action for NAME, or nil to pass it through."
  (let* ((head (substring name 0 (string-search ":" name)))
         (canonical (or (cdr (assoc head omacs-composer--slash-aliases)) head))
         (entry (assoc canonical omacs-composer--terminal-commands))
         (spellings (list name head canonical)))
    (when (and entry
               (not (seq-some (lambda (command)
                                (or (member (omacs-get command "name") spellings)
                                    (seq-some (lambda (alias) (member alias spellings))
                                              (omacs-get command "aliases"))))
                              (omacs-session-commands session))))
      (cdr entry))))

(defun omacs-composer--delete (submission behavior)
  "Ask before sending /session delete for SUBMISSION with BEHAVIOR."
  (when (yes-or-no-p "Delete this omp session? ")
    (omacs-composer--prompt submission "/session delete" behavior)))

(defun omacs-composer--copy (session)
  "Copy the element at point in SESSION's transcript."
  (omacs-composer--show session 'transcript)
  (omacs-copy))

(defun omacs-composer--log ()
  "Show the omacs log."
  (let ((buffer (get-buffer-create "*omacs-log*")))
    (with-current-buffer buffer
      (unless (eq major-mode 'special-mode)
        (special-mode)
        (buffer-disable-undo)
        (setq omacs-buffer-kind 'log)))
    (pop-to-buffer buffer)))

(defun omacs-composer--local (session)
  "Visit a file from SESSION's `local://' artifact directory."
  (let* ((journal (omacs-session-file session))
         (root
          (if (and journal (string-suffix-p ".jsonl" journal))
              (expand-file-name "local" (file-name-sans-extension journal))
            (let ((id (replace-regexp-in-string
                       "[^a-zA-Z0-9_.-]" "_" (or (omacs-session-id session) ""))))
              (expand-file-name (concat "omp-local/" (if (member id '("" "." "..")) "session" id))
                                temporary-file-directory)))))
    (unless (file-directory-p root)
      (user-error "This omp session has no local artifacts"))
    (let* ((default-directory (file-name-as-directory root))
           (file (read-file-name "Session artifact: " default-directory nil t)))
      (unless (and (file-in-directory-p file root) (file-regular-p file))
        (user-error "Choose a file in the session's local artifact directory"))
      (omacs-files-visit file))))

(defun omacs-composer--run-terminal (submission name action behavior)
  "Dispatch terminal slash NAME via ACTION for SUBMISSION and BEHAVIOR."
  (let ((session (omacs-composer--submission-session submission)))
    (cond
     ((stringp action) (message "/%s: %s" name action))
     ((eq action 'magit-status)
      (if (or (fboundp 'magit-status) (require 'magit nil t))
          (progn
            (magit-status (omacs-session-cwd session))
            (omacs-composer--clear-snapshot submission t))
        (message "/%s: Magit is not installed" name)))
     ((not (fboundp action))
      (message "/%s: Not available in this build of omacs" name))
     ((eq action 'omacs-composer--delete) (omacs-composer--delete submission behavior))
     (t
      (pcase action
        ((or 'omacs-composer--copy 'omacs-composer--local 'omacs-transcript-open-last-link)
         (funcall action session))
        ('omacs-composer--log (omacs-composer--log))
        ((or 'omacs-btw 'omacs-goal)
         (let* ((text (omacs-composer--submission-text submission))
                (argument (string-trim (substring text (1+ (length name))))))
           (with-current-buffer (omacs-composer-buffer session t)
             (if (string-empty-p argument) (call-interactively action)
               (funcall action argument)))))
        (_ (with-current-buffer (omacs-composer-buffer session t)
             (call-interactively action))))
      (omacs-composer--clear-snapshot submission t)))))

(defun omacs-composer--request (session command &optional params then)
  "Send SESSION's COMMAND with PARAMS and successful callback THEN.
Report a refusal from omp in the echo area."
  (omacs-session-request session command params :then then
                         :else (lambda (error _) (message "%s" error))))

(defun omacs-composer--send-shell (session command exclude submission)
  "Run COMMAND in SESSION, with EXCLUDE keeping output out of model context.
Clear SUBMISSION if it is still the draft when omp acknowledges COMMAND."
  (if (and exclude (not (omacs-session-get session :bash-exclude-from-context)))
      (progn
        (omacs-composer--end-submission submission)
        (message "omp does not advertise private shell commands; nothing was sent"))
    (let ((key (symbol-name (gensym "shell-")))
          (params (list :command command)))
      (when exclude (setq params (append params '(:excludeFromContext t))))
      (omacs-transcript-shell-begin session key command)
      (condition-case err
          (omacs-session-request
           session "bash" params
           :then (lambda (data _)
                   (omacs-composer--end-submission submission)
                   (omacs-transcript-shell-end session key data)
                   (omacs-composer--clear-snapshot submission t))
           :else (lambda (error _)
                   (omacs-composer--end-submission submission)
                   (omacs-transcript-shell-end session key nil)
                   (message "%s" error)))
        (error
         (omacs-composer--end-submission submission)
         (omacs-transcript-shell-end session key nil)
         (message "%s" (error-message-string err)))))))

(defun omacs-composer--forget-held-shell (session submission)
  "Remove SUBMISSION from SESSION's pending shell display."
  (let ((pending (omacs-session-get session :composer-held-shells)))
    (when (memq submission pending)
      (omacs-session-put session :composer-held-shells (delq submission pending))
      (omacs-composer--redraw-footer session))))

(defun omacs-composer--shell (session input &optional submission)
  "Run shell INPUT in SESSION, with optional prefix ! or !!.
SUBMISSION is the draft to clear once the command succeeds."
  (let* ((prefixed (string-prefix-p "!" input))
         (exclude (string-prefix-p "!!" input))
         (command (string-trim (substring input (cond (exclude 2) (prefixed 1) (t 0)))))
         (submission (or submission
                         (omacs-composer--make-submission
                          :session session :text (if prefixed input (concat "!" input)))))
         sent)
    (cond
     ((string-empty-p command) (message "No shell command to run"))
     ((omacs-composer--begin-submission submission)
      ;; Shell input does not consume the draft's prompt attachments.
      (setf (omacs-composer--submission-images submission) nil)
      (condition-case err
          (omacs-session-defer
           session
           (lambda ()
             (setq sent t)
             (omacs-composer--forget-held-shell session submission)
             (omacs-composer--send-shell session command exclude submission))
           (lambda ()
             (omacs-composer--end-submission submission)
             (omacs-composer--forget-held-shell session submission)
             (omacs-composer--restore-submission submission)))
        (error
         (omacs-composer--end-submission submission)
         (signal (car err) (cdr err))))
      (unless sent
        (omacs-session-put session :composer-held-shells
                           (cons submission (omacs-session-get session :composer-held-shells)))
        (omacs-composer--redraw-footer session)
        (message "Shell command held: %s" (omacs-composer--submission-text submission)))))))

(defun omacs-shell-command (command)
  "Read and run shell COMMAND in the current session.
A leading !! excludes the output from model context."
  (interactive (list (read-shell-command "omp shell command (! or !!): ")))
  (let ((session (omacs-composer--session)))
    (if (eq (omacs-session-activity session) 'stopped)
        (omacs-composer--restart-offer session)
      (omacs-composer--shell session command))))

(defun omacs-composer--report-held-prompt (session)
  "Report the held draft prompt of SESSION and return non-nil if there is one."
  (when-let* ((ticket (omacs-composer--held-prompt session)))
    (let ((text (omacs-ticket-text ticket)))
      (if (string-blank-p text)
          (message "Prompt held with image attachments; interrupt to withdraw it")
        (message "Prompt held: %S. Interrupt to withdraw it" text)))
    t))

(defun omacs-composer--submit (session text behavior &optional revision images)
  "Dispatch TEXT, BEHAVIOR and optional IMAGES for SESSION.
Non-nil REVISION identifies the particular draft being sent."
  (cond
   ((and revision (omacs-composer--report-held-prompt session)))
   ((and (string-blank-p text) (seq-empty-p images)) (message "The omacs draft is empty"))
   ((eq (omacs-session-activity session) 'stopped) (omacs-composer--restart-offer session))
   (t
    (let* ((name (omacs-composer--slash-name text))
           (action (and name (omacs-composer--terminal-command session name)))
           (submission (omacs-composer--make-submission
                        :session session :text text :revision revision :images images :slash name)))
      (cond
       (action (omacs-composer--run-terminal submission name action behavior))
       ((string-prefix-p "!" text) (omacs-composer--shell session text submission))
       (t (omacs-composer--prompt submission text behavior)))))))

(defun omacs-composer-submit (session text behavior)
  "Submit TEXT to SESSION as a prompt, slash command, or shell input.
BEHAVIOR is the streaming behavior \"steer\" or \"followUp\"."
  (omacs-composer--submit session text behavior))

(defun omacs-composer--send-draft (behavior)
  "Send the current session's draft with streaming BEHAVIOR."
  (omacs-composer--clear-prediction)
  (let ((session (omacs-composer--session)))
    (omacs-composer--submit session (omacs-composer-text session) behavior
                           (omacs-session-get session :composer-revision 0)
                           (omacs-session-get session :composer-images))))

(defun omacs-composer-send ()
  "Send the whole draft, steering when the agent is already working."
  (interactive)
  (omacs-composer--send-draft "steer"))

(defun omacs-composer-send-follow-up ()
  "Send the whole draft, queueing a follow-up when the agent is working."
  (interactive)
  (omacs-composer--send-draft "followUp"))

(defun omacs-quick-prompt ()
  "Send a one-line minibuffer prompt, including any active region as context."
  (interactive)
  (let* ((beg (and (use-region-p) (region-beginning)))
         (end (and beg (region-end)))
         (line (read-string "Omacs prompt: ")))
    (when (string-match-p "[\r\n]" line)
      (user-error "An omacs quick prompt must be one line"))
    (if (string-blank-p line)
        (message "The omacs draft is empty")
      (let* ((session (or (omacs-session-for-buffer) (omacs-ensure-session)))
             (text (if beg (concat line "\n\n" (omacs-composer--region-context session beg end)) line)))
        (cond
         ((eq (omacs-session-activity session) 'stopped)
          (omacs-composer--add-context session text)
          (omacs-composer--restart-offer session))
         (beg
          (omacs-composer--prompt (omacs-composer--make-submission :session session :text text)
                                  text "steer"))
         (t (omacs-composer-submit session text "steer")))))))

(defun omacs-interrupt-and-send (&optional session)
  "Interrupt SESSION and send its draft as the replacement prompt.
Without SESSION, use the conversation of the current buffer or project."
  (interactive)
  (let* ((session (or session (omacs-composer--session)))
         (text (omacs-composer-text session))
         (images (omacs-session-get session :composer-images)))
    (cond
     ((omacs-composer--report-held-prompt session))
     ((and (string-blank-p text) (seq-empty-p images)) (message "The omacs draft is empty"))
     ((eq (omacs-session-activity session) 'stopped) (omacs-composer--restart-offer session))
     (t
      (omacs-composer--prompt
       (omacs-composer--make-submission
        :session session :text text :images images
        :revision (omacs-session-get session :composer-revision 0)
        :slash (omacs-composer--slash-name text))
       text "steer" t)))))

(defun omacs-composer--queue-warnings (session data source)
  "Report incomplete queue DATA from SOURCE in SESSION."
  (let ((warnings (delq nil (list (and (omacs-get data "imagesDropped")
                                      "Queued images were too large to return")
                                 (and (omacs-get data "truncated")
                                      "Some queued messages could not be returned")))))
    (when warnings (omacs-composer--warning session (string-join warnings "; ") source))))

(defun omacs-composer--restore-queues (session data)
  "Put DATA's returned queue texts and images before SESSION's draft."
  (let (texts images)
    (dolist (queue '("steering" "followUp"))
      (seq-doseq (entry (omacs-get data queue))
        (pcase-let ((`(,text . ,chips)
                     (omacs-composer--returned-entry session (or (omacs-get entry "text") "")
                                                     (omacs-get entry "images"))))
          (unless (string-blank-p text) (push text texts))
          (dolist (chip chips) (push chip images)))))
    (omacs-composer-insert session (string-join (nreverse texts) "\n\n") t (nreverse images)))
  (omacs-composer--queue-warnings session data 'abort_and_restore_queue))

(defun omacs-composer--interrupt-command (session)
  "Return the wire command that can interrupt SESSION now, or nil."
  (let ((activity (omacs-session-activity session)))
    (cond
     ((not (omacs-session-startup-ready session)) nil)
     ((omacs-session-get session :branch-summary) "abort_branch_summary")
     ((and (eq activity 'retrying) (omacs-session-retry-backoff-p session)) "abort_retry")
     ((memq activity '(working retrying)) "abort_and_restore_queue")
     ((eq activity 'compacting) "abort")
     ((and (memq activity '(idle waiting)) (> (omacs-session-bash-count session) 0))
      "abort_bash"))))

(defun omacs-composer--withdraw-held-prompt (session)
  "Return SESSION's held draft prompt to the composer if possible."
  (when-let* ((omacs-composer--withdrawing (omacs-composer--held-prompt session))
              ((omacs-session-withdraw-held-prompt session omacs-composer--withdrawing)))
    (message "Held prompt returned to the draft")
    t))

(defun omacs-interrupt (&optional session)
  "Interrupt the current agent operation in SESSION.
Without SESSION, use the conversation of the current buffer or project."
  (interactive)
  (let* ((session (or session (omacs-composer--session)))
         (command (omacs-composer--interrupt-command session)))
    (cond
     ((and (omacs-session-startup-ready session) (omacs-composer--withdraw-held-prompt session)))
     (command
      (omacs-composer--request
       session command nil
       (when (equal command "abort_and_restore_queue")
         (lambda (data _) (omacs-composer--restore-queues session data)))))
     ((eq (omacs-session-activity session) 'stopped) (message "omp is stopped"))
     ((not (omacs-session-startup-ready session))
      (let ((omacs-composer--withdrawing (omacs-composer--held-prompt session)))
        (if (omacs-session-cancel-startup-prompts session)
            (message "omp is starting; held input returned to the draft")
          (message "omp is starting; no run to interrupt"))))
     ((eq (omacs-session-activity session) 'waiting)
      (message "Waiting for background work; use omacs-agents or /jobs to cancel it"))
     (t (message "No omacs run to interrupt")))))

(defun omacs-interrupt-on-quit-h ()
  "Interrupt this conversation if it owns the quit key now.
Return non-nil when a held prompt was withdrawn or an interrupt was sent.
Suitable for `doom-escape-hook'."
  (when (and omacs-quit-interrupts omacs-buffer-session
             (memq omacs-buffer-kind '(composer transcript))
             (not (region-active-p)))
    (or (omacs-composer--withdraw-held-prompt omacs-buffer-session)
        (when (omacs-composer--interrupt-command omacs-buffer-session)
          (omacs-interrupt omacs-buffer-session)
          t))))

(defun omacs-composer--keyboard-quit ()
  "Interrupt the conversation when appropriate, otherwise quit normally."
  (interactive)
  (unless (omacs-interrupt-on-quit-h) (keyboard-quit)))

(define-key omacs-composer-mode-map [remap keyboard-quit] #'omacs-composer--keyboard-quit)
(with-eval-after-load 'omacs-transcript
  (define-key omacs-transcript-mode-map [remap keyboard-quit] #'omacs-composer--keyboard-quit))

(defun omacs-continue ()
  "Continue the current session, delivering queued input if it has any."
  (interactive)
  (omacs-composer--request (omacs-composer--session) "resume"))

(defun omacs-deliver-queue (&optional session)
  "Interrupt the active run and deliver all queued input for SESSION.
Without SESSION, use the conversation of the current buffer or project."
  (interactive)
  (omacs-composer--request
   (or session (omacs-composer--session)) "abort_and_deliver_queue" nil
   (lambda (data _)
     (unless (omacs-get data "aborted") (message "No active run with queued input")))))

(defun omacs-composer--queue-action (session queue text action)
  "Perform ACTION on pending message TEXT in SESSION's QUEUE."
  (if (eq action 'promote)
      (omacs-composer--request
       session "promote_queued_message" (list :message text)
       (lambda (data _)
         (unless (omacs-get data "promoted") (message "That follow-up is no longer queued"))))
    (omacs-composer--request
     session "remove_queued_message" (list :queue queue :message text)
     (lambda (data _)
       (if (omacs-get data "removed")
           (progn
             (when (eq action 'edit)
               (pcase-let ((`(,draft . ,chips)
                            (omacs-composer--returned-entry session text (omacs-get data "images"))))
                 (omacs-composer-insert session draft t chips)))
             (omacs-composer--queue-warnings session data 'remove_queued_message))
         (message "That message is no longer queued"))))))

(defun omacs-composer--live-count (session)
  "Return the number of leading steering entries already taken in SESSION."
  (or (omacs-session-queue-live-steered session) 0))

(defun omacs-composer-edit-newest ()
  "Return the newest queued follow-up, or otherwise newest steering, to the draft."
  (interactive)
  (let* ((session (omacs-composer--session))
         (follow-ups (omacs-session-queue-follow-up session))
         (steering (omacs-session-queue-steering session)))
    (cond
     ((not (seq-empty-p follow-ups))
      (omacs-composer--queue-action session "followUp" (seq-elt follow-ups (1- (length follow-ups))) 'edit))
     ((> (length steering) (omacs-composer--live-count session))
      (omacs-composer--queue-action session "steering" (seq-elt steering (1- (length steering))) 'edit))
     (t (message "No pending omacs message to edit")))))

(defun omacs-composer--queue-actions (queue)
  "Return labels and actions for pending entries in QUEUE."
  (append (when (equal queue "followUp") '(("steer now" . promote)))
          '(("edit" . edit) ("remove" . remove))))

(defun omacs-composer--queue-label (queue)
  "Return the display label of QUEUE."
  (if (equal queue "steering") "Steering" "Follow-up"))

(defun omacs-composer--insert-queue-row (session queue text live)
  "Draw SESSION's QUEUE entry TEXT, without actions if already LIVE."
  (let* ((label (if (equal queue "steering") "steer" "follow-up"))
         (preview (string-trim (replace-regexp-in-string "[[:space:]\n]+" " " text)))
         (left (concat (propertize (format "  %-11s" label) 'face 'shadow)
                       (if (string-empty-p preview) "[attachment]" preview)
                       (when live (propertize " (in response)" 'face 'shadow))))
         (right (unless live
                  (mapconcat (lambda (entry)
                               (let ((action (cdr entry)))
                                 (omacs-transcript-button
                                  (concat "[" (car entry) "]")
                                  (lambda (_) (omacs-composer--queue-action session queue text action)))))
                             (omacs-composer--queue-actions queue) " "))))
    (insert (omacs-transcript-align-row left (or right "")) "\n")))

(defun omacs-composer--queue-rule (session)
  "Return the divider and queue delivery button for SESSION."
  (let* ((width (setq omacs-composer--queue-width (omacs-composer--queue-window-width)))
         (heading "── queue ")
         (button (omacs-transcript-button "[deliver now]" (lambda (_) (omacs-deliver-queue session))))
         (length (max 1 (- width (string-width heading) (string-width button) 3))))
    (concat (propertize (concat heading (make-string length ?─)) 'face 'shadow) " " button)))

(defun omacs-composer--queue-window-width ()
  "Return the width available for a divider in the narrowest shown window."
  (if-let* ((windows (get-buffer-window-list (current-buffer) 'never t)))
      (apply #'min (mapcar #'window-body-width windows))
    67))

(defun omacs-composer--queue-window-changed (_window)
  "Refit the queue divider when its transcript gains or resizes a window."
  (when (and omacs-buffer-session (omacs-composer--has-queue-p omacs-buffer-session)
             (not (eql omacs-composer--queue-width (omacs-composer--queue-window-width))))
    (omacs-composer--redraw-footer omacs-buffer-session)))

(defun omacs-composer--insert-queue (session)
  "Draw SESSION's authoritative queue snapshot at point."
  (insert (omacs-composer--queue-rule session) "\n")
  (let ((live (omacs-composer--live-count session)))
    (seq-doseq (text (omacs-session-queue-steering session))
      (omacs-composer--insert-queue-row session "steering" text (> live 0))
      (cl-decf live)))
  (seq-doseq (text (omacs-session-queue-follow-up session))
    (omacs-composer--insert-queue-row session "followUp" text nil)))

(defun omacs-composer--has-queue-p (session)
  "Return non-nil if SESSION's snapshot has any queue entries."
  (or (not (seq-empty-p (omacs-session-queue-steering session)))
      (not (seq-empty-p (omacs-session-queue-follow-up session)))))

(defun omacs-composer--insert-footer (session)
  "Draw SESSION's held shell input and queue snapshot at point."
  (dolist (submission (reverse (omacs-session-get session :composer-held-shells)))
    (insert (propertize "Shell held: " 'face 'shadow)
            (omacs-composer--submission-text submission) "\n"))
  (when (omacs-composer--has-queue-p session)
    (omacs-composer--insert-queue session)))

(defun omacs-composer--redraw-footer (session)
  "Refresh SESSION's input footer without creating a transcript view."
  (when-let* ((buffer (omacs-transcript-buffer session)))
    (omacs-transcript-set-footer
     buffer 'composer-queue
     (when (or (omacs-composer--has-queue-p session)
               (omacs-session-get session :composer-held-shells))
       (lambda () (omacs-composer--insert-footer session))))))

(defun omacs-composer--queue-candidates (session)
  "Return uniquely labelled picker candidates for pending input in SESSION."
  (let ((index 0) (live (omacs-composer--live-count session)) rows)
    (dolist (queue '("steering" "followUp"))
      (seq-doseq (text (if (equal queue "steering")
                          (omacs-session-queue-steering session)
                        (omacs-session-queue-follow-up session)))
        (if (and (equal queue "steering") (> live 0))
            (cl-decf live)
          (let ((preview (replace-regexp-in-string "[[:space:]\n]+" " " text)))
            (push (list (format "%d. %s" (cl-incf index) (truncate-string-to-width preview 80 nil nil "…"))
                        queue text)
                  rows)))))
    (nreverse (cons '("Deliver entire queue") rows))))

(defun omacs-composer--queue-table (rows)
  "Return the completion table for queued-message picker ROWS."
  (lambda (string predicate action)
    (if (eq action 'metadata)
        (list 'metadata '(category . omacs-queued-message)
              (cons 'annotation-function
                    (lambda (candidate)
                      (when-let* ((queue (cadr (assoc candidate rows))))
                        (if (equal queue "followUp") "  edit, remove, steer now" "  edit, remove"))))
              (cons 'group-function
                    (lambda (candidate transform)
                      (if transform candidate
                        (if-let* ((queue (cadr (assoc candidate rows))))
                            (omacs-composer--queue-label queue)
                          "Queue")))))
      (complete-with-action action rows string predicate))))

(defun omacs-queued-message ()
  "Pick a queued message to edit, remove, or promote, or deliver the queue."
  (interactive)
  (let ((session (omacs-composer--session)))
    (if (not (omacs-composer--has-queue-p session))
        (message "No queued omacs messages")
      (let* ((rows (omacs-composer--queue-candidates session))
             (choice (completing-read "Queued message: " (omacs-composer--queue-table rows) nil t))
             (row (assoc choice rows))
             (queue (cadr row)))
        (when row
          (if queue
              (let* ((actions (omacs-composer--queue-actions queue))
                     (label (completing-read "Action: " actions nil t nil nil "edit")))
                (omacs-composer--queue-action session queue (nth 2 row) (cdr (assoc label actions))))
            (omacs-deliver-queue session)))))))

(defun omacs-composer--session-changed (session what data)
  "Update SESSION's composer state for change WHAT with DATA."
  (pcase what
    ('ticket (omacs-composer--ticket session data))
    ('queue (omacs-composer--redraw-footer session))
    ('conversation-changed
     (omacs-session-put session :composer-sharing-scope (gensym "omacs-conversation-")))
    ('exit-queue
     (let (texts images)
       (dolist (entry data)
         (pcase-let ((`(,text . ,chips) (omacs-composer--returned-entry session entry nil)))
           (unless (string-empty-p text) (push text texts))
           (dolist (chip chips) (push chip images))))
       (omacs-composer-insert session (string-join (nreverse texts) "\n\n") t (nreverse images))))
    ('transcript
     (with-current-buffer data
       (add-hook 'window-buffer-change-functions #'omacs-composer--queue-window-changed nil t)
       (add-hook 'window-size-change-functions #'omacs-composer--queue-window-changed nil t))
     (omacs-composer--redraw-footer session))
    ('activity
     (when-let* ((buffer (omacs-composer-buffer session)))
       (with-current-buffer buffer (force-mode-line-update))))
    ((or 'exit 'resync)
     (when (or (eq what 'exit) (eq data 'start))
       (when-let* ((buffer (omacs-composer-buffer session)))
         (with-current-buffer buffer
           (omacs-composer--clear-prediction)
           (setq omacs-composer--prediction-point nil)))))
    ('identity
     (when-let* ((buffer (omacs-composer-buffer session)))
       (with-current-buffer buffer (setq default-directory (omacs-session-cwd session)))))))

(add-hook 'omacs-session-change-functions #'omacs-composer--session-changed)

(provide 'omacs-composer)
;;; omacs-composer.el ends here
