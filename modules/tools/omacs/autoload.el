;;; tools/omacs/autoload.el -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Antoine Tremblay
;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'cl-lib)

(defvar omacs-layout)

;;;###autoload
(defun +omacs-project-root (buffer)
  "Return BUFFER's Doom project root, or its directory outside a project."
  (with-current-buffer buffer
    (file-name-as-directory
     (expand-file-name (or (doom-project-root) default-directory)))))

;;;###autoload
(defun +omacs--conversation-rule-p (side pattern name _action)
  "Check if buffer NAME matches PATTERN and uses layout SIDE."
  (and (featurep 'omacs)
       (eq omacs-layout side)
       (string-match-p pattern name)))

;;;###autoload
(defun +omacs--place-conversation-popup (buffer alist)
  "Place BUFFER via Doom's stacking action using its current size options."
  (let* ((side (alist-get 'side alist))
         (bottom (eq side 'bottom))
         (composer (string-prefix-p "*omacs-composer:" (buffer-name buffer))))
    (unless bottom
      (push (cons 'window-width omacs-conversation-width) alist))
    (when composer
      (push (cons 'window-height (max 1 (- omacs-composer-height (if bottom 2 0))))
            alist))
    (+popup-display-buffer-stacked-side-window-fn buffer alist)))

;;;###autoload
(defun +omacs--display-conversation (transcript composer layout)
  "Show TRANSCRIPT then COMPOSER as registered Doom popups for LAYOUT."
  (when (bound-and-true-p +popup-mode)
    (let* ((omacs-layout layout)
           (output (display-buffer transcript))
           (input (and (+popup-window-p output) (display-buffer composer))))
      (unless (and input (+popup-window-p input))
        (user-error "Not enough room for the omacs conversation"))
      (cons output input))))

(defun +omacs--saved-popup-kind (entry kind)
  "Return the session of the saved popup ENTRY if it is of KIND."
  (let ((buffer (car entry)))
    (when (and (buffer-live-p buffer)
               (eq (buffer-local-value 'omacs-buffer-kind buffer) kind))
      (buffer-local-value 'omacs-buffer-session buffer))))

;;;###autoload
(defun +omacs--restore-popups-a (restore)
  "Restore saved omacs popups to their places; RESTORE handles other popups."
  ;; Doom's window-state converter does not promote slot/vslot from the saved
  ;; window parameters to its action alist.  Restoring both views into slot 0
  ;; would replace one, and Doom knows no side for an auxiliary window.  The
  ;; normal show actions also restore the sizes.
  (let (pairs auxiliary handled)
    (dolist (entry +popup--last)
      (let ((side (alist-get 'window-side (alist-get 'parameters (cdr entry)))))
        (if (eq side 'omacs-auxiliary)
            (progn
              (push entry handled)
              (when (buffer-live-p (car entry))
                (push (car entry) auxiliary)))
          (when-let* ((session (+omacs--saved-popup-kind entry 'transcript))
                      (composer
                       (cl-find-if (lambda (saved)
                                     (eq (+omacs--saved-popup-kind saved 'composer) session))
                                   +popup--last))
                      (layout side))
            (push (cons session layout) pairs)
            (push entry handled)
            (push composer handled)))))
    (if (not handled)
        (funcall restore)
      (setq +popup--last (cl-remove-if (lambda (entry) (memq entry handled)) +popup--last))
      (when +popup--last (funcall restore))
      (dolist (buffer (nreverse auxiliary))
        (omacs-display-auxiliary buffer))
      (dolist (pair (nreverse pairs))
        (select-window (cdr (omacs-show-conversation (car pair) (cdr pair)))))
      t)))

(defun +omacs--corfu-return ()
  "Accept the selected candidate, or send the draft with none selected."
  (interactive)
  (if (>= corfu--index 0)
      (corfu-insert)
    (corfu-quit)
    (call-interactively #'omacs-composer-send)))

;;;###autoload
(defun +omacs--configure-corfu-h ()
  "Distinguish draft send from candidate acceptance in this composer."
  (require 'corfu)
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map corfu-map)
    ;; The composer binds both event forms; GUI Return is not translated to RET.
    (define-key map (kbd "RET") #'+omacs--corfu-return)
    (define-key map (kbd "<return>") #'+omacs--corfu-return)
    (setq-local corfu-map map)
    (setq-local corfu-continue-commands
                (cons #'+omacs--corfu-return corfu-continue-commands))
    (setq-local corfu-preselect 'prompt)))

;;;###autoload
(defun +omacs--form-field-localleader-h ()
  "Keep the localleader reachable inside an editable form widget."
  ;; A field's C-c prefix shadows the mode map's prefix.  Forms copy these
  ;; maps when building their fields, so use copies local to the form.
  (dolist (variable '(widget-field-keymap widget-text-keymap))
    (let ((map (copy-keymap (symbol-value variable))))
      (keymap-set map doom-localleader-alt-key #'omacs-command-map)
      (set (make-local-variable variable) map))))

;;;###autoload
(defun +omacs--real-transcript-h ()
  "Include the main conversation transcript in Doom's real-buffer lists."
  (when (string-prefix-p "*omacs-transcript:" (buffer-name))
    (setq-local doom-real-buffer-p t)))

(defvar +omacs--restoring-workspace)

;;;###autoload
(defun +omacs--session-workspace-h (session what data)
  "Track SESSION's starting workspace and new buffers on change WHAT with DATA."
  (when (bound-and-true-p persp-mode)
    (pcase what
      ('activity
       (when (and (eq (omacs-session-activity session) 'starting)
                  (eq (omacs-session-get session :doom-start-workspace :unrecorded) :unrecorded))
         ;; persp-mode adds a re-opened conversation to its own workspace,
         ;; which need not be the current one.
         (omacs-session-put session :doom-start-workspace
                            (unless +omacs--restoring-workspace (get-current-persp)))))
      ((or 'transcript 'composer)
       (+omacs--attach-buffer data)))))

(defun +omacs--attach-buffer (buffer &optional shown)
  "Add BUFFER to its session's original workspace, and its current one if SHOWN."
  (when (and (bound-and-true-p persp-mode) (buffer-live-p buffer))
    (when-let* ((session (buffer-local-value 'omacs-buffer-session buffer)))
      (let ((original (omacs-session-get session :doom-start-workspace))
            (current (and shown (get-current-persp))))
        (when (and original (memq original (+workspace-list)))
          (persp-add-buffer buffer original nil nil))
        (when (and current (not (eq current original)))
          (persp-add-buffer buffer current nil nil))))))

;;;###autoload
(defun +omacs--attach-window (window)
  "Attach the session buffer shown in WINDOW to its workspaces."
  (when (window-live-p window)
    (with-selected-window window
      (+omacs--attach-buffer (window-buffer window) t))))

;;;###autoload
(defun +omacs--attach-pair (pair)
  "Attach the windows in conversation PAIR to their workspaces."
  (+omacs--attach-window (car pair))
  (+omacs--attach-window (cdr pair)))

;;;###autoload
(defun +omacs--restore-workspace-windows-h (kind)
  "Restore the omacs window parameters after workspace activation of KIND."
  (when (and (eq kind 'frame) (featurep 'omacs))
    (dolist (window (window-list nil 'nomini))
      (with-selected-window window
        (omacs-popup-window-parameters-h)))))

;;;###autoload
(defun +omacs--display-mr-workspace (label action display)
  "Select LABEL's workspace for review ACTION, then run DISPLAY on open."
  (pcase action
    ('open
     (let ((origin (+workspace-current-name)))
       (unless (equal origin label)
         (+workspace-switch label t)
         (set-persp-parameter '+omacs-mr-origin origin)))
     (funcall display))
    ((or 'leave 'end)
     (when (+workspace-exists-p label)
       (let ((origin (persp-parameter '+omacs-mr-origin (+workspace-get label))))
         (cond ((+workspace-exists-p origin) (+workspace-switch origin))
               ((and (not (equal origin persp-nil-name))
                     (+workspace-exists-p +workspaces-main))
                (+workspace-switch +workspaces-main))
               (t (persp-frame-switch persp-nil-name))))
       (when (eq action 'end)
         (+workspace-kill label))))))

;;;###autoload
(defun +omacs--enable-word-wrap-h ()
  "Use Doom's word wrapping in the current buffer."
  (unless (bound-and-true-p +word-wrap-mode)
    (+word-wrap-mode 1)))

;;;###autoload
(defun +omacs-magit-file ()
  "Open Magit status and jump to the changed file on the current row."
  (interactive)
  (let* ((row (tabulated-list-get-entry))
         (file (and row (get-text-property 0 'omacs-file (aref row 1)))))
    (unless file (user-error "No changed file on this line"))
    (require 'magit)
    (let* ((directory (file-name-directory file))
           (root (or (and (file-directory-p directory) (magit-toplevel directory))
                     (magit-toplevel)
                     (user-error "No Git repository for this file")))
           (relative (file-relative-name file root)))
      (magit-status root)
      (unless (cl-loop
               for type in '(unstaged staged untracked)
               for path = `((,type) (status))
               for group = (magit-get-section path)
               thereis
               (when group
                 ;; Magit builds the children of a collapsed group lazily.
                 (let ((hidden (oref group hidden)))
                   (when hidden (magit-section-show group))
                   (if-let* ((section (magit-get-section (cons (cons 'file relative) path))))
                       (progn (magit-section-goto section) t)
                     (when hidden (magit-section-hide group))
                     nil))))
        (message "Magit status has no changes for %s" relative)))))

;;;###autoload
(cl-defun +omacs--embark-inject-target-h (&key type target &allow-other-keys)
  "Keep the selected picker data when Embark injects TARGET of TYPE."
  (when-let* ((property (pcase type
                          ('omacs-session 'omacs-session-target)
                          ('omacs-model 'omacs-model-target)))
              (data (get-text-property 0 property target)))
    ;; Embark injects an unpropertized label before running this hook.
    (put-text-property (minibuffer-prompt-end) (point-max) property data)))

(defun +omacs--read-embark-target (property)
  "Read the target injected by Embark and find its picker PROPERTY."
  (let* ((minibuffer-allow-text-properties t)
         (label (read-string "Omacs candidate: ")))
    (or (get-text-property 0 property label)
        (user-error "Use this action from the corresponding omacs picker"))))

(defun +omacs--embark-live-session (target)
  "Return the session in TARGET or explain why it cannot be changed."
  (let ((session (plist-get (plist-get target :row) :session)))
    (unless (omacs-session-live-p session)
      (user-error "This action needs a live omacs session"))
    session))

;;;###autoload
(defun +omacs-embark-show-session (target)
  "Show or resume the session identified by Embark TARGET."
  (interactive (list (+omacs--read-embark-target 'omacs-session-target)))
  (funcall (plist-get target :show)))

;;;###autoload
(defun +omacs-embark-rename-session (target)
  "Rename the live session identified by Embark TARGET."
  (interactive (list (+omacs--read-embark-target 'omacs-session-target)))
  (let ((session (+omacs--embark-live-session target)))
    (omacs-rename-session
     (read-string "Name this omp session: " (omacs-session-name session))
     session)))

;;;###autoload
(defun +omacs-embark-stop-session (target)
  "Stop the live session identified by Embark TARGET."
  (interactive (list (+omacs--read-embark-target 'omacs-session-target)))
  (omacs-kill-session (+omacs--embark-live-session target)))

;;;###autoload
(defun +omacs-embark-copy-session-file (target)
  "Copy the journal file name of the session identified by Embark TARGET."
  (interactive (list (+omacs--read-embark-target 'omacs-session-target)))
  (let ((file (plist-get (plist-get target :row) :file)))
    (unless file (user-error "This session does not have a journal file yet"))
    (kill-new file)
    (message "Copied omacs journal file name")))

(defun +omacs--embark-select-model (target with-thinking)
  "Select the model in TARGET, prompting for effort if WITH-THINKING."
  (let ((select (plist-get target :select)))
    (unless select (user-error "Accept this model with RET in the original picker"))
    (funcall select with-thinking)))

;;;###autoload
(defun +omacs-embark-select-model (target)
  "Select the model identified by Embark TARGET."
  (interactive (list (+omacs--read-embark-target 'omacs-model-target)))
  (+omacs--embark-select-model target nil))

;;;###autoload
(defun +omacs-embark-select-model-with-thinking (target)
  "Select the model identified by Embark TARGET, with a thinking level."
  (interactive (list (+omacs--read-embark-target 'omacs-model-target)))
  (+omacs--embark-select-model target t))
