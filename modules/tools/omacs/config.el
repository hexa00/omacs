;;; tools/omacs/config.el -*- lexical-binding: t; -*-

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
        :select nil :quit nil :ttl nil :modeline nil)
      (set-popup-rule! (apply-partially #'+omacs--conversation-rule-p side "^\\*omacs-composer:")
        :side side :slot (if bottom 0 1) :vslot (if bottom 19 0)
        :actions '(+omacs--place-conversation-popup)
        :select t :quit nil :ttl nil :modeline nil)))
  (setq omacs-conversation-display-function #'+omacs--display-conversation)
  (set-popup-rule! "^\\*omacs-\\(?:files\\|btw\\|agents\\|tree\\):"
    :side 'bottom :vslot -5 :height 0.3 :select t :quit t :ttl nil)
  (set-popup-rule! "^\\*omacs-\\(?:form\\|edit\\|todos\\):"
    :side 'bottom :vslot -5 :height 0.4 :select t :quit nil :ttl nil)
  (set-popup-rule! "^\\*omacs-\\(?:review\\|agent\\):" :ignore t)
  (add-hook '+popup-create-window-hook #'+omacs--popup-parameters-h)
  ;; Doom has no restore hook before its action loses the saved slot numbers.
  (after! omacs
    (advice-add #'+popup/restore :around #'+omacs--restore-popup-pairs-a)))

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

(after! omacs-sessions
  (map! :map omacs-tree-mode-map :localleader "" #'omacs-command-map))

(after! omacs-menu
  (map! :map omacs-todos-mode-map :localleader "" #'omacs-command-map))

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

(when (modulep! :ui workspaces)
  (add-hook 'omacs-session-change-functions #'+omacs--session-workspace-h)
  (add-hook 'omacs-conversation-display-functions #'+omacs--attach-pair)
  (add-hook 'omacs-auxiliary-display-functions #'+omacs--attach-window)
  (add-hook 'omacs-files-display-functions #'+omacs--attach-window)
  (add-hook 'persp-activated-functions #'+omacs--restore-workspace-windows-h))

(when (modulep! :ui modeline)
  (after! omacs (omacs-modeline-mode 1)))

(when (modulep! :editor word-wrap)
  (add-hook 'omacs-transcript-mode-hook #'+omacs--enable-word-wrap-h)
  (add-hook 'omacs-composer-mode-hook #'+omacs--enable-word-wrap-h))

(when (modulep! :tools magit)
  ;; `/git' already uses the Magit status autoload provided by :tools magit.
  (after! omacs-files
    (define-key omacs-files-mode-map (kbd "G") #'+omacs-magit-file)))
