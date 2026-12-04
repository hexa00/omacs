;;; tools/omacs/config.el -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Antoine Tremblay
;; SPDX-License-Identifier: GPL-3.0-or-later

(setq omacs-project-root-function #'+omacs-project-root)

;; Refer to the keymap's function cell so opening the prefix autoloads it.
(map! :leader :desc "omacs" "j" #'omacs-command-map)

(defun +omacs--popup-parameters-h ()
  "Apply the conversation's window parameters without loading omacs."
  (when (featurep 'omacs)
    (omacs-popup-window-parameters-h)))

(defun +omacs--interrupt-on-escape-h ()
  "Offer Doom's escape key to omacs without loading it."
  (when (featurep 'omacs-composer)
    (omacs-interrupt-on-quit-h)))

(when (modulep! :ui popup)
  (dolist (side '(left right bottom))
    (let ((bottom (eq side 'bottom)))
      (set-popup-rule! (apply-partially #'+omacs--conversation-rule-p side "^\\*omacs-transcript:")
        :side side :slot 0 :vslot (if bottom 20 0)
        :actions '(+omacs--place-conversation-popup) :height (and bottom 18)
        :select nil :quit nil :ttl nil :modeline t)
      (set-popup-rule! (apply-partially #'+omacs--conversation-rule-p side "^\\*omacs-composer:")
        :side side :slot (if bottom 0 1) :vslot (if bottom 19 0)
        :actions '(+omacs--place-conversation-popup)
        :select t :quit nil :ttl nil :modeline nil)))
  (setq omacs-conversation-display-function #'+omacs--display-conversation)
  ;; Auxiliary buffers stack below the code, beside the conversation.
  (set-popup-rule! "^\\*omacs-\\(?:files\\|btw\\|agents\\|tree\\|models\\):"
    :actions '(omacs-display-buffer-in-auxiliary-stack)
    :height 0.3 :select t :quit t :ttl nil)
  (set-popup-rule! "^\\*omacs-\\(?:form\\|edit\\|todos\\):"
    :actions '(omacs-display-buffer-in-auxiliary-stack)
    :height 0.4 :select t :quit nil :ttl nil)
  (set-popup-rule! "^\\*omacs-\\(?:review\\|agent\\):" :ignore t)
  (set-popup-rule! "^\\*omacs-sched" :ignore t)
  (set-popup-rule! "^\\*omacs-mr\\(?:-diff\\|-send\\)?[:*]" :ignore t)
  (set-popup-rule! "^\\*omacs-mr-comment:"
    :actions '(omacs-display-buffer-in-auxiliary-stack)
    :height 0.4 :select t :quit nil :ttl nil)
  (set-popup-rule! "^\\*omacs-mr-preview:"
    :actions '(omacs-display-buffer-in-auxiliary-stack)
    :height 0.3 :select t :quit t :ttl nil)
  (add-hook '+popup-create-window-hook #'+omacs--popup-parameters-h)
  ;; Doom has no restore hook before its action loses the saved slot numbers.
  (after! omacs
    (advice-add #'+popup/restore :around #'+omacs--restore-popups-a)))

(after! omacs
  (map! :map omacs-transcript-mode-map :localleader "" #'omacs-command-map)
  (map! :map omacs-composer-mode-map :localleader "" #'omacs-command-map)
  (map! :map omacs-files-mode-map :localleader "" #'omacs-command-map)
  (map! :map omacs-form-mode-map :localleader "" #'omacs-command-map)
  (map! :map omacs-edit-mode-map :localleader "" #'omacs-command-map)
  ;; Let Doom's other escape handlers run before the standalone omacs action.
  (define-key omacs-transcript-mode-map [remap keyboard-quit] nil)
  (define-key omacs-composer-mode-map [remap keyboard-quit] nil))

(add-hook 'omacs-form-mode-hook #'+omacs--form-field-localleader-h)

(defun +omacs--composer-hide-gutters-h ()
  "Keep the composer free of editor gutters inherited from Doom."
  (when (and (bound-and-true-p display-line-numbers-mode)
             (fboundp 'display-line-numbers-mode))
    (display-line-numbers-mode -1))
  (when (and (bound-and-true-p vi-tilde-fringe-mode)
             (fboundp 'vi-tilde-fringe-mode))
    (vi-tilde-fringe-mode -1)))

(add-hook 'omacs-composer-mode-hook #'+omacs--composer-hide-gutters-h)

(when (modulep! :completion corfu)
  (add-hook 'omacs-composer-mode-hook #'+omacs--configure-corfu-h))

(after! omacs-review
  (map! :map omacs-review-mode-map :localleader "" #'omacs-command-map))

(after! omacs-agents
  (map! :map omacs-agents-mode-map :localleader "" #'omacs-command-map)
  (map! :map omacs-btw-mode-map :localleader "" #'omacs-command-map))

(after! omacs-models
  (map! :map omacs-models-mode-map :localleader "" #'omacs-command-map))

(after! omacs-sessions
  (map! :map omacs-tree-mode-map :localleader "" #'omacs-command-map))

(after! omacs-menu
  (map! :map omacs-todos-mode-map :localleader "" #'omacs-command-map))

(after! omacs-sched
  (map! :map omacs-sched-mode-map :localleader "" #'omacs-command-map)
  (map! :map omacs-sched-view-mode-map :localleader "" #'omacs-command-map))

(after! omacs-mr
  (map! :map omacs-mr-list-mode-map :localleader "" #'omacs-command-map)
  (map! :map omacs-mr-review-mode-map :localleader "" #'omacs-command-map)
  (map! :map omacs-mr-preview-mode-map :localleader "" #'omacs-command-map))

(when (modulep! :completion vertico)
  (after! marginalia
    ;; Keep the pickers' metadata annotators and allow toggling them with M-A.
    (dolist (category '(omacs-session omacs-model))
      (unless (assq category marginalia-annotators)
        (push (list category 'builtin 'none) marginalia-annotators))))
  (after! embark
    (defvar-keymap +omacs-embark-session-map
      :doc "Embark actions for omacs sessions."
      :parent embark-general-map
      "o" #'+omacs-embark-show-session
      "r" #'+omacs-embark-rename-session
      "s" #'+omacs-embark-stop-session
      "w" #'+omacs-embark-copy-session-file)
    (defvar-keymap +omacs-embark-model-map
      :doc "Embark actions for omacs models."
      :parent embark-general-map
      "o" #'+omacs-embark-select-model
      "t" #'+omacs-embark-select-model-with-thinking)
    (setf (alist-get 'omacs-session embark-keymap-alist) '+omacs-embark-session-map
          (alist-get 'omacs-model embark-keymap-alist) '+omacs-embark-model-map)
    (dolist (action '(+omacs-embark-show-session +omacs-embark-rename-session
                      +omacs-embark-stop-session +omacs-embark-copy-session-file
                      +omacs-embark-select-model +omacs-embark-select-model-with-thinking))
      (cl-pushnew #'+omacs--embark-inject-target-h
                  (alist-get action embark-target-injection-hooks)))))

;; The positive depth puts the interrupt after Doom's normal escape handlers,
;; even when the popup module adds its handler during UI initialization.
(add-hook 'doom-escape-hook #'+omacs--interrupt-on-escape-h 95)

(add-hook 'omacs-transcript-mode-hook #'+omacs--real-transcript-h)

(defvar +omacs--restoring-workspace nil
  "Non-nil while a conversation of a saved workspace is re-opened.")

(defun +omacs--save-workspace-buffer (buffer)
  "Describe conversation BUFFER for the workspaces that persp-mode saves.
Return nil for any other buffer, and for a conversation that was stopped."
  (when (featurep 'omacs)
    (when-let* ((kind (car (memq (buffer-local-value 'omacs-buffer-kind buffer)
                                 '(transcript composer))))
                (session (buffer-local-value 'omacs-buffer-session buffer))
                ((memq session (omacs-sessions t))))
      (list 'def-omacs-buffer kind (omacs-session-label session)
            (omacs-session-root session) (omacs-session-file session)))))

(defun +omacs--load-workspace-buffer (saved)
  "Return the conversation buffer that SAVED describes, with its session.
SAVED comes from `+omacs--save-workspace-buffer'.  Run omp again on the
conversation unless Emacs has it open.  Return nil when SAVED describes
something else, and when the conversation cannot be re-opened."
  (pcase saved
    ((and `(def-omacs-buffer ,kind ,label ,root ,file)
          (guard (and (memq kind '(transcript composer)) (stringp label))))
     (require 'omacs)
     (when-let* ((session (let ((+omacs--restoring-workspace t))
                            (omacs-sessions-reopen root file :label label))))
       ;; Make both buffers: a saved window finds either by its name.
       (let ((transcript (omacs-transcript-buffer session t))
             (composer (omacs-composer-buffer session t)))
         (if (eq kind 'composer) composer transcript))))))

(defun +omacs--save-mr-workspace-buffer (buffer)
  "Save BUFFER if it visits a document of the review store."
  (when (and (featurep 'omacs-mr-doc) (buffer-file-name buffer))
    (with-current-buffer buffer
      (when (omacs-mr-doc--store-buffer-p)
        ;; The standard loader visits the file, running the Org guard.
        ;; Only the save path needs to bypass the star-name filter.
        (list 'def-buffer (buffer-name) buffer-file-name major-mode)))))

(when (modulep! :ui workspaces)
  (setq omacs-mr-display-function #'+omacs--display-mr-workspace)
  (add-hook 'omacs-session-change-functions #'+omacs--session-workspace-h)
  (add-hook 'omacs-conversation-display-functions #'+omacs--attach-pair)
  (add-hook 'omacs-auxiliary-display-functions #'+omacs--attach-window)
  (add-hook 'omacs-files-display-functions #'+omacs--attach-window)
  (add-hook 'persp-activated-functions #'+omacs--restore-workspace-windows-h)
  ;; A saved Doom session keeps its conversations.  persp-mode saves which
  ;; windows show them; these two say how to save and re-open the buffers.
  ;; They are defined here, not autoloaded: a function that persp-mode
  ;; cannot call would fail the save when Emacs is left.
  (after! persp-mode
    (add-hook 'persp-save-buffer-functions #'+omacs--save-workspace-buffer)
    (add-hook 'persp-save-buffer-functions #'+omacs--save-mr-workspace-buffer)
    (add-hook 'persp-load-buffer-functions #'+omacs--load-workspace-buffer))
  ;; Emacs and Doom begin to save the side of a side window when a command
  ;; first makes one.  An Emacs whose side windows all came from a restored
  ;; session would save the pair as ordinary windows for the next one.
  (dolist (parameter '(window-side window-slot window-vslot))
    (add-to-list 'window-persistent-parameters (cons parameter 'writable))))

(when (modulep! :ui modeline)
  (after! omacs (omacs-modeline-mode 1)))

(defun +omacs--reopen-last-session-h ()
  "Load omacs at startup when it has a conversation to re-open.
The user asks for that with `omacs-reopen-last-session'.  With no
conversation written down, and in an Emacs that was asked for a file,
omacs stays unloaded until it is used."
  (when (and (not noninteractive)
             (bound-and-true-p omacs-reopen-last-session)
             ;; An Emacs asked for a file or a directory re-opens nothing;
             ;; omacs applies the same rule.  A daemon learns from each
             ;; client frame what that frame was asked for.
             (or (daemonp)
                 (not (or (buffer-file-name (window-buffer))
                          (buffer-local-value 'list-buffers-directory (window-buffer)))))
             ;; omacs is not loaded: spell out the default of its option.
             (file-exists-p (or (bound-and-true-p omacs-last-session-file)
                                (locate-user-emacs-file "omacs-last-session"))))
    (require 'omacs)
    (omacs-sessions-reopen-last-after-startup)))

;; This hook runs after the user's config.el, where the option is set.
(add-hook 'doom-after-init-hook #'+omacs--reopen-last-session-h)

(when (modulep! :editor word-wrap)
  (add-hook 'omacs-transcript-mode-hook #'+omacs--enable-word-wrap-h)
  (add-hook 'omacs-composer-mode-hook #'+omacs--enable-word-wrap-h))

(when (modulep! :tools magit)
  ;; `/git' already uses the Magit status autoload provided by :tools magit.
  (after! omacs-files
    (define-key omacs-files-mode-map (kbd "G") #'+omacs-magit-file)))
