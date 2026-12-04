;;; mr-probe.el --- Observe a private live MR acceptance frame -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Antoine Tremblay
;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'cl-lib)
(require 'json)
(require 'server)

(defvar omacs-live-mr--commands 0)

(defun omacs-live-mr--object (&rest pairs)
  (let ((object (make-hash-table :test #'equal)))
    (while pairs (puthash (pop pairs) (pop pairs) object))
    object))

(defun omacs-live-mr--keys (keys &optional literal)
  (setq unread-command-events
        (append unread-command-events
                (mapcar (lambda (event) (cons t event))
                        (listify-key-sequence (if literal keys (kbd keys))))))
  t)

(defun omacs-live-mr--server-eval (evaluate expression client)
  ;; Unlike a key, an emacsclient expression starts in an internal buffer.
  (with-current-buffer (window-buffer (selected-window))
    (funcall evaluate expression client)))

(defun omacs-live-mr--confirmation (short ask prompt &rest args)
  ;; While a sentinel asks for confirmation, Emacs can wait for a physical
  ;; key without handling another socket request. Observe the genuine prompt.
  (let ((file (concat (getenv "OMACS_LIVE_MR_SOCKET") ".confirmation")))
    (unwind-protect
        (progn
          (with-temp-file file
            (insert (json-serialize (vector prompt (and (or short use-short-answers) t)) :null-object nil)))
          (apply ask prompt args))
      (when (file-exists-p file) (delete-file file)))))

(defun omacs-live-mr--short-confirmation (ask prompt &rest args)
  (apply #'omacs-live-mr--confirmation t ask prompt args))

(defun omacs-live-mr--long-confirmation (ask prompt &rest args)
  (apply #'omacs-live-mr--confirmation nil ask prompt args))

(defun omacs-live-mr--reject-paid-prompt (&rest _)
  (error "The free MR acceptance lane may not submit an omp prompt"))

(defun omacs-live-mr--command ()
  (cl-incf omacs-live-mr--commands))

(defun omacs-live-mr--paste (text)
  (let ((interprogram-cut-function nil)) (kill-new text))
  (omacs-live-mr--keys "C-y"))

(defun omacs-live-mr--plain (value)
  "Map ordinary Elisp values from the review model to JSON values."
  (cond ((or (null value) (stringp value) (numberp value) (eq value t)) value)
        ((symbolp value) (symbol-name value))
        ((vectorp value) (vconcat (mapcar #'omacs-live-mr--plain value)))
        ((and (proper-list-p value) (keywordp (car value)))
         (let ((object (make-hash-table :test #'equal)))
           (cl-loop for (key item) on value by #'cddr
                    do (puthash (substring (symbol-name key) 1)
                                (omacs-live-mr--plain item) object))
           object))
        ((proper-list-p value) (vconcat (mapcar #'omacs-live-mr--plain value)))
        (t (vector (omacs-live-mr--plain (car value)) (omacs-live-mr--plain (cdr value))))))

(defun omacs-live-mr--rows ()
  (save-excursion
    (goto-char (point-min))
    (vconcat
     (cl-loop until (eobp)
              for ref = (tabulated-list-get-id)
              for cells = (tabulated-list-get-entry)
              when ref collect (omacs-live-mr--object
                                "ref" (omacs-live-mr--plain ref) "cells" cells)
              do (forward-line)))))

(defun omacs-live-mr--at-row (project iid)
  (goto-char (point-min))
  (while (and (not (eobp))
              (let ((ref (tabulated-list-get-id)))
                (not (and (equal (plist-get ref :project) project)
                          (equal (plist-get ref :iid) iid)))))
    (forward-line))
  (when (eobp) (error "No displayed row for %s!%s" project iid))
  t)

(defun omacs-live-mr--at (needle)
  (goto-char (point-min))
  (unless (search-forward needle nil t) (error "No text %S" needle))
  (goto-char (match-beginning 0))
  t)

(defun omacs-live-mr--session (session)
  (let ((rpc (omacs-session-rpc session)))
    (omacs-live-mr--object
     "id" (omacs-session-id session) "label" (omacs-session-label session)
     "root" (omacs-session-root session) "file" (omacs-session-file session)
     "ref" (omacs-live-mr--plain (omacs-mr-agent-session-reference session))
     "live" (and (omacs-session-live-p session) t)
     "initialized" (and rpc (omacs-session-startup-ready session) t)
     "working" (and (omacs-session--working-p session) t)
     "cost" (omacs-get (omacs-session-stats session) "cost"))))

(defun omacs-live-mr--cards ()
  (let ((position (point-min)) cards)
    (while (< position (point-max))
      (when-let* ((element (omacs-transcript-element-at position))
                  ((eq (omacs-element-kind element) 'tool))
                  (call (omacs-element-data element)))
        (cl-pushnew (omacs-tool-call-name call) cards :test #'equal))
      (setq position (next-single-property-change position 'omacs-element nil (point-max))))
    (vconcat (nreverse cards))))

(defun omacs-live-mr--buffer (window)
  (with-current-buffer (window-buffer window)
    (let ((kind (cond ((bound-and-true-p omacs-mr-review-mode) 'document)
                      ((bound-and-true-p omacs-mr-comment-mode) 'editor)
                      ((eq major-mode 'omacs-mr-preview-mode) 'preview)
                      ((bound-and-true-p omacs-mr--diff-mode) 'diff)
                      ((bound-and-true-p omacs-buffer-kind))
                      ((omacs-code-window-p window) 'code))))
      (omacs-live-mr--object
       "buffer" (buffer-name) "mode" (symbol-name major-mode)
       "kind" (and kind (symbol-name kind)) "file" buffer-file-name
       "selected" (and (eq window (selected-window)) t)
       "readonly" (and buffer-read-only t) "line" (line-number-at-pos (window-point window))
       "point" (window-point window)
       "header" (string-trim (format-mode-line header-line-format nil window (current-buffer)))
       "text" (buffer-substring-no-properties (point-min) (point-max))
       "session" (and (bound-and-true-p omacs-buffer-session)
                      (omacs-session-id omacs-buffer-session))
       "cards" (when (eq kind 'transcript) (omacs-live-mr--cards))
       "rows" (when (eq major-mode 'omacs-mr-list-mode) (omacs-live-mr--rows))
       "repository" (bound-and-true-p omacs-mr--list-repository)
       "columns" (when (derived-mode-p 'omacs-mr-list-mode)
                   (vconcat (mapcar #'car tabulated-list-format)))
       "read-at" (when (bound-and-true-p omacs-mr--list-time)
                   (float-time omacs-mr--list-time))
       "reading" (and (bound-and-true-p omacs-mr--list-reading) t)
       "entries" (when (bound-and-true-p omacs-mr--preview)
                    (vconcat
                     (mapcar (lambda (entry)
                               (omacs-live-mr--plain
                                (list :id (omacs-mr--entry-id entry)
                                      :position (plist-get entry :position)
                                      :body (plist-get entry :body)
                                      :not-sent (plist-get entry :not-sent))))
                             (omacs-mr--preview-entries omacs-mr--preview))))))))

(defun omacs-live-mr--ref (project iid)
  (list :host (car omacs-mr-hosts) :project project :iid iid))

(defun omacs-live-mr--review (project iid)
  (let* ((ref (omacs-live-mr--ref project iid))
         (file (omacs-mr-doc-path ref))
         (review (gethash ref omacs-mr--reviews))
         (doc (and (file-exists-p file) (omacs-mr-doc-read file))))
    (omacs-live-mr--object
     "file" file "doc" (omacs-live-mr--plain doc)
     "local" (omacs-live-mr--plain (omacs-mr-doc-read-local ref))
     "session" (when-let* ((session (omacs-mr-agent-session ref)))
                 (omacs-live-mr--session session))
     "round" (and review (omacs-mr--round-in-flight-p review) t)
     "updating" (and review (omacs-mr--review-updating review) t)
     "sending" (and review (omacs-mr--review-send review) t)
     "opening" (and review (omacs-mr--review-opening review) t))))

(defun omacs-live-mr--snapshot ()
  (let ((mini (active-minibuffer-window)))
    (omacs-live-mr--object
     "pid" (emacs-pid) "server" server-name "commands" omacs-live-mr--commands
     "doom" (and (fboundp 'doom-version) (doom-version))
     "graphical" (and (display-graphic-p) t)
     "workspace" (and (fboundp '+workspace-current-name) (+workspace-current-name))
     "workspaces" (and (fboundp '+workspace-list-names) (vconcat (+workspace-list-names)))
     "log" (with-current-buffer (messages-buffer)
             (save-excursion (goto-char (point-max)) (forward-line -40)
                             (buffer-substring-no-properties (point) (point-max))))
     "mini" (when mini (with-current-buffer (window-buffer mini)
                         (omacs-live-mr--object "prompt" (minibuffer-prompt)
                                               "text" (minibuffer-contents-no-properties)
                                               "candidates" (when (and minibuffer-completion-table
                                                                        (string-prefix-p "Merge request" (minibuffer-prompt)))
                                                              (vconcat (all-completions "" minibuffer-completion-table
                                                                                        minibuffer-completion-predicate))))))
     "windows" (vconcat (mapcar #'omacs-live-mr--buffer (window-list nil 'nomini)))
     "sessions" (vconcat (mapcar #'omacs-live-mr--session (omacs-sessions t))))))

(defun omacs-live-mr--place-valid-p (tree path first last)
  (let ((file (expand-file-name path tree)))
    (and (file-in-directory-p file tree) (file-readable-p file)
         (with-temp-buffer (insert-file-contents-literally file)
                           (<= 1 first last (count-lines (point-min) (point-max)))))))

(defun omacs-live-mr--seed (project iid data &optional round)
  "Give unpaid scenarios the document preconditions of model output."
  (let* ((ref (omacs-live-mr--ref project iid))
         (review (gethash ref omacs-mr--reviews))
         (file (omacs-mr-doc-path ref))
         (tree (omacs-mr--path review))
         (validate (apply-partially #'omacs-live-mr--place-valid-p tree)))
    (prog1
        (omacs-live-mr--plain
         (if round
             (omacs-mr-doc-write-round file data validate)
           (omacs-mr-doc-write-issue file data validate)))
      (omacs-mr--changed review))))

(defun omacs-live-mr--setup ()
  (let ((root (or (getenv "OMACS_LIVE_MR_ROOT") (error "No private MR root"))))
    (setq omacs-mr-repository-roots (list (getenv "OMACS_LIVE_MR_REPOSITORIES"))
          omacs-mr-hosts (list (getenv "OMACS_LIVE_MR_HOST"))
          omacs-mr-directory (expand-file-name "reviews" root)
          omacs-mr-state-directory (expand-file-name "mr-state" root)
          omacs-mr-worktree-directory nil
          omacs-mr-glab-program (getenv "OMACS_LIVE_MR_GLAB")
          omacs-mr-refresh-interval nil
          omacs-mr-ask-for-forks t
          omacs-mr-user-instructions nil
          omacs-mr-approval-mode 'yolo
          omacs-mr-model (getenv "OMACS_LIVE_MR_MODEL")
          omacs-default-model omacs-mr-model
          omacs-sessions-directory (expand-file-name "sessions" root)
          omacs-omp-program (getenv "OMACS_LIVE_MR_OMP")
          omacs-omp-extra-args (list "--session-dir" omacs-sessions-directory))))

(omacs-live-mr--setup)
(require 'omacs-mr)
(when (equal (getenv "OMACS_LIVE_MR_FREE") "1")
  (advice-add 'omacs-session-prompt :before #'omacs-live-mr--reject-paid-prompt))
;; One machine-local record is shared by our two test processes in step 28.
(setq omacs-last-session-file (expand-file-name "last-session" (getenv "OMACS_LIVE_MR_ROOT")))
(add-hook 'pre-command-hook #'omacs-live-mr--command)
(let ((name (or (getenv "OMACS_LIVE_MR_SOCKET") (error "No private MR socket"))))
  (unless (and (file-name-absolute-p name)
               (string-prefix-p "omacs-live-mr-" (file-name-nondirectory
                                                  (directory-file-name (file-name-directory name)))))
    (error "Unsafe test server name: %s" name))
  (setq server-name name)
  (setq frame-title-format (getenv "OMACS_LIVE_MR_FRAME"))
  (unless (process-live-p server-process) (server-start)))
(advice-add 'server-eval-and-print :around #'omacs-live-mr--server-eval)
(advice-add 'y-or-n-p :around #'omacs-live-mr--short-confirmation)
(advice-add 'yes-or-no-p :around #'omacs-live-mr--long-confirmation)

;;; mr-probe.el ends here
