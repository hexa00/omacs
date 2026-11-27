;;; $DOOMDIR/config.el -*- lexical-binding: t; -*-

;; Shared settings. Machine-specific overrides belong in local.el.
(setq doom-theme 'doom-one
      display-line-numbers-type t
      org-directory "~/org/")

;; `C-c' with an arrow key selects the window in that direction.  Popups count:
;; Doom marks them `no-other-window', which `C-x o' and `windmove' skip.
(defun my/window--select (direction)
  "Select the window in DIRECTION as seen from point, a popup included.
DIRECTION is `left', `right', `above' or `below'."
  (let ((window (window-in-direction direction nil t)))
    (unless window
      (user-error "No window %s"
                  (if (memq direction '(left right))
                      (format "to the %s" direction)
                    direction)))
    (select-window window)))

(defun my/window-left ()
  "Select the window to the left."
  (interactive)
  (my/window--select 'left))

(defun my/window-right ()
  "Select the window to the right."
  (interactive)
  (my/window--select 'right))

(defun my/window-up ()
  "Select the window above."
  (interactive)
  (my/window--select 'above))

(defun my/window-down ()
  "Select the window below."
  (interactive)
  (my/window--select 'below))

;; In the leader map these win over the `C-c' arrow keys of Markdown and Org.
(map! :leader
      :desc "Window to the left"  "<left>"  #'my/window-left
      :desc "Window to the right" "<right>" #'my/window-right
      :desc "Window above"        "<up>"    #'my/window-up
      :desc "Window below"        "<down>"  #'my/window-down)

;; Markdown reads like Org: markup hidden (`C-c l t m' shows it again), lists
;; drawn with bullets, local images inline, and headings in Org's per-level
;; outline colors.  TAB folds the heading at point, S-TAB cycles the buffer.
(setq-default markdown-hide-markup t)
(setq markdown-max-image-size '(800 . 600))
(add-hook! 'markdown-mode-hook
  (defun my/markdown-show-images-h ()
    "Show inline images, unless this frame can't display them (a terminal)."
    (when (display-images-p)
      (markdown-display-inline-images))))
(custom-set-faces!
  '(markdown-header-face-1 :inherit (outline-1 bold))
  '(markdown-header-face-2 :inherit (outline-2 bold))
  '(markdown-header-face-3 :inherit (outline-3 bold))
  '(markdown-header-face-4 :inherit (outline-4 bold))
  '(markdown-header-face-5 :inherit (outline-5 bold))
  '(markdown-header-face-6 :inherit (outline-6 bold)))

(when (file-exists-p (expand-file-name "local.el" doom-user-dir))
  (load! "local.el"))
