;;; $DOOMDIR/config.el -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Antoine Tremblay
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;; Based on Doom Emacs's static/config.example.el (MIT).
;; Copyright (c) 2014-2026 Henrik Lissner.
;; The MIT notice is in init.el; this configuration's changes are
;; licensed under GPL-3.0-or-later.

;; Shared settings. Machine-specific overrides belong in local.el.
(setq doom-theme 'doom-one
      display-line-numbers-type t
      org-directory "~/org/")

;; A daemon loads the theme at startup, as Emacs does without one.  Doom waits
;; for the first client frame, which the server shows in Emacs's default white
;; for half a second before the theme arrives.  Frames born later take the
;; theme's colors before they are shown.
(when (daemonp)
  (add-hook 'after-init-hook #'doom-init-theme-h -90))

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

;; With Shift the arrow keys move the buffer instead: it trades places with the
;; buffer in that direction and the cursor goes with it.  Popups are skipped, so
;; no buffer lands in one.  In the leader map these keys win over the `C-c'
;; arrow keys of Markdown and Org; the Markdown table commands on
;; `C-c S-<arrow>' (insert or delete a row or column) stay in its Tables menu.
(map! :leader
      :desc "Window to the left"       "<left>"    #'my/window-left
      :desc "Window to the right"      "<right>"   #'my/window-right
      :desc "Window above"             "<up>"      #'my/window-up
      :desc "Window below"             "<down>"    #'my/window-down
      :desc "Move buffer to the left"  "S-<left>"  #'windmove-swap-states-left
      :desc "Move buffer to the right" "S-<right>" #'windmove-swap-states-right
      :desc "Move buffer up"           "S-<up>"    #'windmove-swap-states-up
      :desc "Move buffer down"         "S-<down>"  #'windmove-swap-states-down)

;; Dividers between side-by-side windows are 6 pixels wide, Emacs's default,
;; instead of Doom's 1, so the mouse finds them.  Dividers under windows stay
;; 1 pixel high.
(setq window-divider-default-right-width 6)

;; Emacs reports a mouse movement only when the mouse leaves the glyph under
;; it.  In a buffer that solaire-mode gives its own background, as Doom does
;; for popups and the omacs composer and transcript, the rest of each line is
;; one glyph that reaches the edge of the window; so is a terminal's.  A
;; divider dragged over such a line moved once, then stayed put until the
;; mouse left the line or the button was released.  While a divider or mode
;; line is dragged, every pixel counts, as when Emacs drags a rectangle.
(defvar my/drag-line--tracking nil
  "The value of `mouse-fine-grained-tracking' before the current line drag.")

(defun my/drag-line--done-h ()
  "Restore `mouse-fine-grained-tracking' once no line is dragged."
  (unless (eq track-mouse 'dragging)
    (setq mouse-fine-grained-tracking my/drag-line--tracking)
    (remove-hook 'post-command-hook #'my/drag-line--done-h)))

(defadvice! my/drag-line-track-pixels-a (drag &rest args)
  "Report each pixel of mouse motion while DRAG moves a window edge."
  :around #'mouse-drag-line
  (unless (memq #'my/drag-line--done-h (default-value 'post-command-hook))
    (setq my/drag-line--tracking mouse-fine-grained-tracking)
    (add-hook 'post-command-hook #'my/drag-line--done-h))
  (setq mouse-fine-grained-tracking t)
  (apply drag args))

;; Markdown buffers show the source as written (`#', `*', links, image
;; syntax); the live preview (`C-c l p') shows the rendering.  Headings keep
;; Org's per-level outline colors.  TAB folds the heading at point, S-TAB
;; cycles the buffer.
(setq-default markdown-hide-markup nil)
(custom-set-faces!
  '(markdown-header-face-1 :inherit (outline-1 bold))
  '(markdown-header-face-2 :inherit (outline-2 bold))
  '(markdown-header-face-3 :inherit (outline-3 bold))
  '(markdown-header-face-4 :inherit (outline-4 bold))
  '(markdown-header-face-5 :inherit (outline-5 bold))
  '(markdown-header-face-6 :inherit (outline-6 bold)))
;; `C-c l p' toggles a live Pandoc preview in a WebKit pane on the right,
;; redrawn from the unsaved buffer as you type and in the colors of the current
;; theme, which it follows when the theme changes; `q' in the pane closes it.
;; Needs an Emacs built `--with-xwidgets' and `pandoc'; otherwise it falls
;; back to `markdown-preview'.  See markdown-preview.el.
(load! "markdown-preview")
(after! markdown-mode
  (map! :map markdown-mode-map
        :localleader
        :desc "Toggle live Markdown preview" "p" #'my/markdown-toggle-preview))

;; C-+ and C-- zoom the current buffer's text (C-- replaces
;; `negative-argument'; M-- still gives it).  In a WebKit pane, such as the
;; Markdown preview, they zoom the page instead.
(map! "C-+" #'text-scale-increase
      "C--" #'text-scale-decrease)
(after! xwidget
  (map! :map xwidget-webkit-mode-map
        "C-+" #'xwidget-webkit-zoom-in
        "C--" #'xwidget-webkit-zoom-out))

;; `pixel-scroll-precision-mode' (the smooth-scroll module) binds <next>,
;; <prior> and the wheel in a minor-mode map, ahead of the page scrolling of
;; `xwidget-webkit-mode-map', and its commands cannot scroll a web page.  An
;; empty map takes its place in WebKit buffers.
(defun my/xwidget-webkit-keep-page-keys ()
  (setf (alist-get 'pixel-scroll-precision-mode minor-mode-overriding-map-alist)
        (make-sparse-keymap)))
(add-hook 'xwidget-webkit-mode-hook #'my/xwidget-webkit-keep-page-keys)

;; Emacs resumes the Doom session it was left with: the files and windows, and
;; the omacs conversations in them.  This is "Reload last session"
;; (`doom/quickload-session', `C-c q l') without its question.  An Emacs that
;; is asked for a file shows that file only.
(defvar my/session-auto-resume t
  "Whether Emacs resumes the saved Doom session when it starts.
Set it to nil, here or in local.el, and Emacs starts empty and re-opens
no omacs conversation.  `C-c q l' reloads the session by hand either way.")

(defvar my/session--save-opt nil
  "Doom's `persp-auto-save-opt' while the saved session waits to be resumed.
Doom saves the session of every Emacs that is left.  One that has not
loaded the saved session would replace it with its own, so until it has,
this Emacs does not save.")

(defun my/session--resumed-h (&rest _)
  "Let this Emacs save its session again: it has loaded the saved one."
  (when my/session--save-opt
    (setq persp-auto-save-opt my/session--save-opt
          my/session--save-opt nil)
    (remove-hook 'server-after-make-frame-hook #'my/session--client-frame-h)))

(defun my/session--resume-in (frame)
  "Resume the saved session in FRAME if FRAME was asked for nothing.
Such a frame shows Doom's dashboard.  One that was asked for a file shows
that file, and keeps showing it alone."
  (when (and my/session--save-opt
             (frame-live-p frame)
             (get-buffer-window (doom-fallback-buffer) frame))
    (with-selected-frame frame
      (unwind-protect
          (condition-case err
              ;; A compositor that sizes windows has sized the frame by now,
              ;; but Emacs has not applied that to its windows.  The message
              ;; that this command shows first makes it do so, before the
              ;; layout is put into the frame.
              (doom/quickload-session t)
            (error (message "Could not resume the Doom session: %s"
                            (error-message-string err))))
        ;; Also after a session file that could not be read: this Emacs
        ;; replaces it when it is left, and Doom keeps the old one as a backup.
        (my/session--resumed-h)))))

(defun my/session--client-frame-h ()
  "Resume the saved session in the new client frame if it is asked for nothing.
Look from the event loop: the server shows the files of a client after
it has run this hook."
  (run-at-time 0 nil #'my/session--resume-in (selected-frame)))

;; Appended, the hook runs after Doom has set up its workspaces, which hold
;; the session.
(add-hook! 'window-setup-hook :append
  (defun my/session-auto-resume-h ()
    "Resume the saved Doom session; a daemon does it in its first empty frame."
    (when (and my/session-auto-resume
               (bound-and-true-p persp-mode)
               (file-readable-p (doom-session-file)))
      (setq my/session--save-opt persp-auto-save-opt
            persp-auto-save-opt 0)
      (add-hook 'persp-after-load-state-functions #'my/session--resumed-h)
      (if (daemonp)
          (add-hook 'server-after-make-frame-hook #'my/session--client-frame-h)
        (my/session--resume-in (selected-frame))))))

;; Workspaces as clickable tabs at the top of the frame.  Each tab-bar item
;; switches to its workspace; the frame keeps a single native tab, which Doom
;; already saves per workspace.
(when (modulep! :ui workspaces)
  (defun my/workspace-tab-bar-format ()
    "Return `tab-bar' items for the open workspaces, current one highlighted."
    (when (bound-and-true-p persp-mode)
      (let ((current (+workspace-current-name))
            (index 0)
            items)
        (dolist (name (+workspace-list-names))
          (let ((workspace-index index))
            (push `(,(intern (format "workspace-%d" index))
                    menu-item
                    ,(propertize (format " %d %s " (1+ index) name)
                                 'face (if (equal name current)
                                           'tab-bar-tab
                                         'tab-bar-tab-inactive))
                    ,(lambda ()
                       (interactive)
                       (+workspace/switch-to workspace-index))
                    :help ,(format "Switch to workspace %s" name))
                  items))
          (setq index (1+ index)))
        (nreverse items))))

  (defun my/workspace-tab-bar-refresh-h (&rest _)
    "Redraw the tab bar after workspaces change."
    (force-mode-line-update t))

  (setq tab-bar-show t
        tab-bar-format '(my/workspace-tab-bar-format))
  (add-hook 'persp-names-cache-changed-functions #'my/workspace-tab-bar-refresh-h)
  (add-hook 'persp-activated-functions #'my/workspace-tab-bar-refresh-h)
  (add-hook! 'persp-mode-hook
    (defun my/workspace-tab-bar-mode-h ()
      "Show the workspace tab bar while `persp-mode' is on."
      (tab-bar-mode (if persp-mode 1 -1)))))

;; Keep scheduled task definitions and results in the shared Org store.
(setq omacs-sched-directory "~/src/org/sched-tasks/")

(when (file-exists-p (expand-file-name "local.el" doom-user-dir))
  (load! "local.el"))

;; After local.el, which may switch the flag off.  Without a saved Doom
;; session, or when the conversation shown last is not in it, omacs re-opens
;; that conversation itself.
(setq omacs-reopen-last-session my/session-auto-resume)
