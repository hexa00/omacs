;;; markdown-preview.el --- Pandoc preview in Emacs WebKit -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Antoine Tremblay
;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'color)
(require 'url-util)

(defvar my/markdown-preview--buffer nil)
(defvar-local my/markdown-preview--source nil)
(defvar-local my/markdown-preview--window nil)
(defvar-local my/markdown-preview--pandoc nil)
(defvar-local my/markdown-preview--timer nil)

(defun my/markdown-preview--visible-p (preview)
  (let ((window (buffer-local-value 'my/markdown-preview--window preview)))
    (and (window-live-p window) (eq (window-buffer window) preview))))

(defun my/markdown-preview--close ()
  (when (buffer-live-p my/markdown-preview--buffer)
    (kill-buffer my/markdown-preview--buffer)))

(defun my/markdown-preview--reap (_frame)
  (when (and (buffer-live-p my/markdown-preview--buffer)
             (not (my/markdown-preview--visible-p my/markdown-preview--buffer)))
    (my/markdown-preview--close)))

(defun my/markdown-preview--cleanup ()
  (setq my/markdown-preview--buffer nil)
  (when (timerp my/markdown-preview--timer)
    (cancel-timer my/markdown-preview--timer))
  (remove-hook 'window-state-change-functions #'my/markdown-preview--reap)
  (remove-hook 'after-delete-frame-functions #'my/markdown-preview--reap)
  (remove-hook 'enable-theme-functions #'my/markdown-preview--schedule)
  (remove-hook 'disable-theme-functions #'my/markdown-preview--schedule)
  (when (buffer-live-p my/markdown-preview--source)
    (with-current-buffer my/markdown-preview--source
      (remove-hook 'after-change-functions #'my/markdown-preview--schedule t)
      (remove-hook 'change-major-mode-hook #'my/markdown-preview--close t)
      (remove-hook 'kill-buffer-hook #'my/markdown-preview--close t))))

(defun my/markdown-preview--color (face attribute)
  "Return FACE's ATTRIBUTE color as an RGB list, or nil if the theme sets none."
  (let ((color (face-attribute face attribute nil t)))
    (and (stringp color) (color-name-to-rgb color))))

(defun my/markdown-preview--style ()
  "Return the preview's stylesheet in the colors of the current theme.
Each element takes the color of the face that draws it in the Markdown
buffer.  An element whose face has no color keeps the page's text color."
  (let* ((background (or (my/markdown-preview--color 'default :background) '(1.0 1.0 1.0)))
         (foreground (or (my/markdown-preview--color 'default :foreground) '(0.0 0.0 0.0)))
         (rules
          `(("html" "background" ,background)
            ("body" "color" ,foreground)
            ("a" "color" ,(my/markdown-preview--color 'markdown-link-face :foreground))
            ,@(mapcar (lambda (level)
                        (list (format "h%d" level) "color"
                              (my/markdown-preview--color
                               (intern (format "markdown-header-face-%d" level)) :foreground)))
                      '(1 2 3 4 5 6))
            ("code" "color" ,(my/markdown-preview--color 'markdown-inline-code-face :foreground))
            ("code" "background" ,(my/markdown-preview--color 'markdown-inline-code-face :background))
            ("pre" "color" ,(my/markdown-preview--color 'markdown-pre-face :foreground))
            ;; Without a code background in the theme, mix a little of the
            ;; text color into the page's, as #eee is on white.
            ("pre" "background" ,(or (my/markdown-preview--color 'markdown-code-face :background)
                                     (color-blend foreground background 0.07)))
            ("blockquote" "color" ,(my/markdown-preview--color 'markdown-blockquote-face :foreground))
            ("hr,th,td" "border-color" ,(my/markdown-preview--color 'shadow :foreground))
            ("::selection" "background" ,(my/markdown-preview--color 'region :background)))))
    (concat
     ;; WebKit draws the borders of its task-list checkboxes for this scheme.
     (format ":root{color-scheme:%s}" (if (color-dark-p background) "dark" "light"))
     "body{font:16px/1.5 system-ui,sans-serif;margin:1.5em;overflow-wrap:anywhere}"
     "img{max-width:100%}pre,table{overflow:auto}pre{padding:.75em}"
     "pre code{color:inherit;background:none}"
     "table{border-collapse:collapse}th,td{padding:.2em .5em;border:1px solid}"
     "hr{border:0;border-top:1px solid}"
     (mapconcat (pcase-lambda (`(,selector ,property ,rgb))
                  (if rgb
                      (format "%s{%s:%s}" selector property
                              (apply #'color-rgb-to-hex (append rgb '(2))))
                    ""))
                rules))))

(defun my/markdown-preview--render (preview)
  (with-current-buffer preview
    (let* ((source my/markdown-preview--source)
           (pandoc my/markdown-preview--pandoc)
           (widget (xwidget-at (point-min)))
           (directory (expand-file-name (buffer-local-value 'default-directory source)))
           (base (unless (file-remote-p directory)
                   (concat "file://" (url-hexify-string
                                      (file-name-as-directory directory)
                                      (cons ?/ url-unreserved-chars)))))
           (body (with-temp-buffer
                   (let* ((output (current-buffer))
                          (status
                           (with-current-buffer source
                             (save-restriction
                               (widen)
                               (let ((coding-system-for-read 'utf-8-unix)
                                     (coding-system-for-write 'utf-8-unix)
                                     (default-directory temporary-file-directory))
                                 (call-process-region
                                  (point-min) (point-max) pandoc nil (list output t) nil
                                  "--quiet" "--sandbox" "--from=gfm-raw_html" "--to=html5"))))))
                     (unless (eq status 0)
                       (user-error "Pandoc preview failed (%s): %s" status
                                   (string-trim (buffer-string))))
                     (buffer-string)))))
      ;; Keep Emacs' WebKit navigation/inspection commands available, but let
      ;; the page load just our inline style and local or embedded images.
      (xwidget-webkit-load-html
       widget
       (concat "<!doctype html><html><head><meta charset='utf-8'>"
               "<meta http-equiv='Content-Security-Policy' content=\""
               "default-src 'none'; style-src 'unsafe-inline'; img-src file: data:\">"
               "<title>Markdown Preview</title><style>"
               (my/markdown-preview--style)
               "</style></head><body>" body "</body></html>")
       base))))

(defun my/markdown-preview--refresh (preview)
  (when (buffer-live-p preview)
    (with-current-buffer preview
      (setq my/markdown-preview--timer nil))
    (if (my/markdown-preview--visible-p preview)
        (condition-case err
            (my/markdown-preview--render preview)
          (error (message "%s" (error-message-string err))))
      (kill-buffer preview))))

(defun my/markdown-preview--schedule (&rest _)
  (with-current-buffer my/markdown-preview--buffer
    (when (timerp my/markdown-preview--timer)
      (cancel-timer my/markdown-preview--timer))
    (setq my/markdown-preview--timer
          (run-with-idle-timer 0.3 nil #'my/markdown-preview--refresh (current-buffer)))))

(defun my/markdown-preview--open (pandoc)
  (require 'xwidget)
  (let* ((source (current-buffer))
         (preview (generate-new-buffer (format "*Markdown Preview: %s*" (buffer-name))))
         window ready)
    (unwind-protect
        (progn
          (setq window (split-window nil nil 'right))
          (with-current-buffer preview
            (insert " ")
            (let ((widget (xwidget-insert (point-min) 'webkit "Markdown Preview"
                                         (xwidget-window-inside-pixel-width window)
                                         (xwidget-window-inside-pixel-height window))))
              (set-xwidget-query-on-exit-flag widget nil)
              (xwidget-put widget 'callback
                           (lambda (widget event)
                             (when (eq event 'javascript-callback)
                               (xwidget-webkit-callback widget event)))))
            (xwidget-webkit-mode)
            (setq-local my/markdown-preview--window window
                        my/markdown-preview--source source
                        my/markdown-preview--pandoc pandoc
                        quit-window-kill-buffer t
                        display-line-numbers nil)
            (set-buffer-modified-p nil)
            (add-hook 'kill-buffer-hook #'my/markdown-preview--cleanup nil t)
            (add-hook 'window-size-change-functions #'xwidget-webkit-auto-adjust-size nil t))
          (set-window-buffer window preview)
          (set-window-dedicated-p window t)
          (setq my/markdown-preview--buffer preview)
          (add-hook 'window-state-change-functions #'my/markdown-preview--reap)
          (add-hook 'after-delete-frame-functions #'my/markdown-preview--reap)
          ;; Redraw in the new colors when the theme changes.
          (add-hook 'enable-theme-functions #'my/markdown-preview--schedule)
          (add-hook 'disable-theme-functions #'my/markdown-preview--schedule)
          (add-hook 'after-change-functions #'my/markdown-preview--schedule nil t)
          (add-hook 'change-major-mode-hook #'my/markdown-preview--close nil t)
          (add-hook 'kill-buffer-hook #'my/markdown-preview--close nil t)
          (my/markdown-preview--render preview)
          (setq ready t))
      (unless ready
        (kill-buffer preview)
        (when (window-live-p window)
          (delete-window window))))))

(defun my/markdown-toggle-preview ()
  "Toggle a live Pandoc preview to the right, or use `markdown-preview'."
  (interactive)
  (let ((preview my/markdown-preview--buffer)
        (pandoc (and (display-graphic-p) (featurep 'xwidget-internal)
                     (fboundp 'xwidget-webkit-load-html) (executable-find "pandoc"))))
    (cond ((not pandoc) (call-interactively #'markdown-preview))
          ((and (buffer-live-p preview)
                (eq (buffer-local-value 'my/markdown-preview--source preview) (current-buffer))
                (my/markdown-preview--visible-p preview))
           (my/markdown-preview--close))
          (t
           (my/markdown-preview--close)
           (my/markdown-preview--open pandoc)))))
