;;; omacs-models.el --- Session model and role models  -*- lexical-binding: t; -*-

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

;; `omacs-models' lists the session's model and the model of every role
;; (default, smol, slow, task, the agent roles, ...) and changes them.
;;
;; The models that hold a role in the running session come from
;; `get_model_picker'.  The configured values are omp's `modelRoles'
;; setting.  omp 19.1.1 has no RPC command that saves a role: `set_model'
;; with a role only switches the session.  The setting is therefore read
;; and written with `omp config'; a running omp watches config.yml and
;; applies the change by itself.

;;; Code:

(require 'omacs)
(require 'omacs-session)
(require 'omacs-menu)
(require 'cl-lib)
(require 'seq)
(require 'subr-x)

(defvar omacs-models--apply-delay 1
  "Seconds after a write before the role holders are read again.
omp reloads a changed config.yml after a quiet period of 200 ms.")

(defvar-local omacs-models--picker nil
  "The `get_model_picker' reply shown in this buffer.")
(defvar-local omacs-models--configured nil
  "Alist of role symbols and configured values shown in this buffer.")
(defvar-local omacs-models--entries nil
  "Alist of row ids and the property lists that describe the rows.")

(defun omacs-models--profile-arguments ()
  "Return the profile selection of `omacs-omp-extra-args' as a list.
The configuration read and written must be the one the session uses."
  (let ((arguments omacs-omp-extra-args)
        profile)
    (while arguments
      (let ((argument (pop arguments)))
        (cond ((equal argument "--profile")
               (setq profile (list argument (pop arguments))))
              ((string-prefix-p "--profile=" argument)
               (setq profile (list argument))))))
    profile))

(defun omacs-models--config (session &rest arguments)
  "Run `omp config ARGUMENTS --json' in SESSION's directory.
Return the reply with JSON objects as alists."
  (let ((default-directory (omacs-session-cwd session))
        (errors (make-temp-file "omacs-config-")))
    (unwind-protect
        (with-temp-buffer
          (let ((status (apply #'call-process omacs-omp-program nil (list t errors) nil
                               (append (omacs-models--profile-arguments)
                                       '("config") arguments '("--json")))))
            (unless (eql status 0)
              (user-error "Cannot %s the omp configuration: %s"
                          (car arguments)
                          (with-temp-buffer
                            (insert-file-contents errors)
                            (string-trim (buffer-string)))))
            (goto-char (point-min))
            (json-parse-buffer :object-type 'alist :null-object nil :false-object nil)))
      (delete-file errors))))

(defun omacs-models--model-name (row)
  "Return the provider-qualified model name of picker ROW."
  (concat (omacs-get row "provider") "/" (omacs-get row "id")))

(defun omacs-models--named-row (rows value)
  "Return the row of ROWS that VALUE names, with or without a thinking level.
A model id may itself contain a colon, so the longest match wins."
  (let (best)
    (seq-doseq (row rows)
      (let ((name (omacs-models--model-name row)))
        (when (and (or (equal value name) (string-prefix-p (concat name ":") value))
                   (or (null best)
                       (> (length name) (length (omacs-models--model-name best)))))
          (setq best row))))
    best))

(defun omacs-models--role-before-p (a b)
  "Return non-nil if role A sorts before role B; the default role comes first."
  (cond ((equal a "default") (not (equal b "default")))
        ((equal b "default") nil)
        (t (string< a b))))

(defun omacs-models--role-entry (role rows holder value)
  "Describe ROLE, held by HOLDER and configured as VALUE, against ROWS.
HOLDER is nil or a cons of the picker row and its role object."
  (let* ((named (and value (omacs-models--named-row rows value)))
         (row (or (car holder) named))
         (applied (and named (eq named row)))
         (thinking (and applied
                        (substring value (length (omacs-models--model-name row))))))
    (list :role role
          :label (or (omacs-get (cdr holder) "label") role)
          :row row
          :model (if row (omacs-models--model-name row) value)
          :thinking (and thinking (not (string-empty-p thinking))
                         (string-remove-prefix ":" thinking))
          :source (cond (applied "configured")
                        (value (concat "configured as " value))
                        ((omacs-get (cdr holder) "auto") "auto")
                        (t "override")))))

(defun omacs-models--role-entries (picker configured)
  "Return an entry for every role in PICKER's rows or the CONFIGURED alist."
  (let ((rows (omacs-get picker "rows"))
        (holders (make-hash-table :test #'equal))
        roles)
    (seq-doseq (row rows)
      (seq-doseq (role (omacs-get row "roles"))
        (puthash (omacs-get role "role") (cons row role) holders)
        (push (omacs-get role "role") roles)))
    (dolist (pair configured)
      (push (symbol-name (car pair)) roles))
    (mapcar (lambda (role)
              (omacs-models--role-entry role rows (gethash role holders)
                                        (alist-get (intern role) configured)))
            (sort (delete-dups roles) #'omacs-models--role-before-p))))

(defun omacs-models--session-entry (session)
  "Describe the model that SESSION runs now."
  (let ((model (omacs-session-model session)))
    (list :model (concat (omacs-get model "provider") "/" (omacs-get model "id"))
          :thinking (omacs-session-thinking session)
          :label "session"
          :source "this session only")))

(defun omacs-models--rows ()
  "Return the rows of this buffer for `tabulated-list-entries'."
  (setq omacs-models--entries
        (cons (cons 'session (omacs-models--session-entry omacs-buffer-session))
              (mapcar (lambda (entry) (cons (plist-get entry :role) entry))
                      (omacs-models--role-entries omacs-models--picker
                                                  omacs-models--configured))))
  (mapcar (pcase-lambda (`(,id . ,entry))
            (list id (vector (plist-get entry :label)
                             (or (plist-get entry :model) "")
                             (or (plist-get entry :thinking) "")
                             (plist-get entry :source))))
          omacs-models--entries))

(defun omacs-models--fetch ()
  "Read the picker and the configured roles of this buffer's session."
  (let ((session omacs-buffer-session))
    (unless (omacs-session-live-p session)
      (user-error "This omacs session has stopped"))
    (setq omacs-models--picker (omacs-menu-model-picker session)
          omacs-models--configured
          (alist-get 'value (omacs-models--config session "get" "modelRoles")))))

(defun omacs-models--reread-holders (buffer)
  "Ask omp again which models hold the roles shown in BUFFER."
  (when (buffer-live-p buffer)
    (let ((session (buffer-local-value 'omacs-buffer-session buffer))
          (shown (length (omacs-get (buffer-local-value 'omacs-models--picker buffer)
                                    "rows"))))
      (when (omacs-session-live-p session)
        (omacs-session-request
         session "get_model_picker" (list :limit (max shown 100))
         :then (lambda (data _)
                 (when (buffer-live-p buffer)
                   (with-current-buffer buffer
                     (setq omacs-models--picker data)
                     (tabulated-list-print t)))))))))

(defun omacs-models--write (role value)
  "Save VALUE as the model of ROLE in omp's global configuration.
A nil VALUE removes the role, which returns it to omp's automatic choice."
  (let* ((session omacs-buffer-session)
         (key (intern role))
         (listing (omacs-models--config session "list" "--scope" "global"))
         (roles (alist-get 'value (alist-get 'modelRoles listing)))
         (cell (assq key roles)))
    (cond ((and value cell) (setcdr cell value))
          (value (setq roles (append roles (list (cons key value)))))
          (cell (setq roles (delq cell roles)))
          (t (user-error "The global configuration sets no model for %s" role)))
    (let* ((json (decode-coding-string (json-serialize roles) 'utf-8))
           (reply (omacs-models--config session "set" "modelRoles" json))
           (layer (alist-get 'overriddenBy reply)))
      (revert-buffer)
      (run-with-timer omacs-models--apply-delay nil
                      #'omacs-models--reread-holders (current-buffer))
      (if layer
          (message "Saved %s; the %s configuration also sets model roles and takes precedence"
                   role layer)
        (message (if value "Saved %s as %s" "Cleared %s") role value)))))

(defun omacs-models--entry ()
  "Return the row id and entry at point as a cons."
  (or (assoc (tabulated-list-get-id) omacs-models--entries)
      (user-error "No model on this row")))

(defun omacs-models-set ()
  "Choose the model and thinking level of the row at point.
The session row changes the running session; a role row is saved in
omp's global configuration."
  (interactive)
  (pcase-let ((`(,id . ,entry) (omacs-models--entry)))
    (if (eq id 'session)
        (omacs-select-model t)
      (let* ((choice (omacs-menu-read-model
                      omacs-models--picker
                      (format "Model for %s: " (plist-get entry :label)) t))
             (level (plist-get choice :thinkingLevel)))
        (omacs-models--write
         id (concat (plist-get choice :provider) "/" (plist-get choice :modelId)
                    (when level (concat ":" level))))))))

(defun omacs-models-set-thinking ()
  "Choose the thinking level of the row at point, keeping its model."
  (interactive)
  (pcase-let ((`(,id . ,entry) (omacs-models--entry)))
    (if (eq id 'session)
        (omacs-set-thinking)
      (let* ((row (plist-get entry :row))
             (levels (omacs-get row "thinking")))
        (when (seq-empty-p levels)
          (user-error "The model of %s has no thinking levels" (plist-get entry :label)))
        (omacs-models--write
         id (concat (omacs-models--model-name row) ":"
                    (omacs-menu-read-thinking levels (plist-get entry :thinking))))))))

(defun omacs-models-clear ()
  "Remove the configured model of the role at point."
  (interactive)
  (pcase-let ((`(,id . ,_) (omacs-models--entry)))
    (when (eq id 'session)
      (user-error "The session always has a model"))
    (omacs-models--write id nil)))

(defvar-keymap omacs-models-mode-map
  :doc "Keymap for the model and role list."
  "RET" #'omacs-models-set
  "t" #'omacs-models-set-thinking
  "k" #'omacs-models-clear
  "q" #'quit-window)

(define-derived-mode omacs-models-mode tabulated-list-mode "Om Models"
  "List the model of one omacs session and the models of omp's roles.
\\<omacs-models-mode-map>\\[omacs-models-set] chooses a model.
\\[omacs-models-set-thinking] chooses a thinking level.
\\[omacs-models-clear] removes a role's configured model.
\\[revert-buffer] reads the list again."
  (setq-local omacs-buffer-kind 'models)
  (setq tabulated-list-format
        [("Role" 14 nil) ("Model" 40 nil) ("Thinking" 9 nil) ("Source" 0 nil)]
        tabulated-list-padding 1
        tabulated-list-use-header-line nil
        tabulated-list-entries #'omacs-models--rows)
  (add-hook 'tabulated-list-revert-hook #'omacs-models--fetch nil t)
  (tabulated-list-init-header))

(defun omacs-models--session-changed (session what _data)
  "Print SESSION's list again when WHAT says that its model changed."
  (when-let* (((eq what 'model))
              (buffer (omacs-session-get session :omacs-models-buffer))
              ((buffer-live-p buffer)))
    (with-current-buffer buffer
      (tabulated-list-print t))))

;;;###autoload
(defun omacs-models ()
  "List this session's model and the model of every omp role."
  (interactive)
  (let* ((session (or (omacs-session-for-buffer)
                      (user-error "No omacs session for this buffer")))
         (buffer (omacs-session-get session :omacs-models-buffer)))
    (unless (omacs-session-live-p session)
      (user-error "This omacs session has stopped"))
    (unless (buffer-live-p buffer)
      (setq buffer (generate-new-buffer (omacs-session-buffer-name session 'models)))
      (omacs-session-put session :omacs-models-buffer buffer)
      (with-current-buffer buffer
        (omacs-models-mode)
        (setq-local omacs-buffer-session session
                    default-directory (omacs-session-cwd session))))
    (with-current-buffer buffer
      (omacs-models--fetch)
      (tabulated-list-print t)
      (unless (tabulated-list-get-id)
        (goto-char (point-min))
        (forward-line 1)))
    (omacs-display-auxiliary buffer)))

(add-hook 'omacs-session-change-functions #'omacs-models--session-changed)

(provide 'omacs-models)
;;; omacs-models.el ends here
