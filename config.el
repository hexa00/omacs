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

(when (file-exists-p (expand-file-name "local.el" doom-user-dir))
  (load! "local.el"))

;; After local.el, which may switch the flag off.  Without a saved Doom
;; session, or when the conversation shown last is not in it, omacs re-opens
;; that conversation itself.
(setq omacs-reopen-last-session my/session-auto-resume)
