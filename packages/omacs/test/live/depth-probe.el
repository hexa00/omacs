;;; depth-probe.el --- Extra observations for live depth scenarios -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Antoine Tremblay
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Supply a synthetic Flymake finding and observe visual properties that buffer
;; text alone cannot show.  Never let a live test launch an external browser.

;;; Code:

(require 'flymake)

(defun omacs-live--record-browser (_open url &rest _args)
  (omacs-live--log "meta" (omacs-live--object "browserSuppressed" url)))

(advice-add 'browse-url :around #'omacs-live--record-browser)

(defun omacs-live--diagnostic-backend (report &rest _args)
  (funcall report (list (flymake-make-diagnostic
                         (current-buffer) (point-min) (1+ (point-min))
                         :warning "Synthetic live-check diagnostic"))))

(defun omacs-live--enable-diagnostic ()
  (omacs-live--select 'code)
  (setq-local flymake-diagnostic-functions '(omacs-live--diagnostic-backend))
  (flymake-mode 1)
  (flymake-start))

(defun omacs-live--ask-point (id option)
  (omacs-live--select 'form)
  (let* ((view (seq-find
                (lambda (view)
                  (equal id (omacs-form--field-name (omacs-form--control-view-field view))))
                omacs-form--views))
         (widget (cond
                  ((not view) nil)
                  ((not option) (omacs-form--control-view-other-entry view))
                  ((equal option "Other") (omacs-form--control-view-other-toggle view))
                  (t (cdr (seq-find
                           (lambda (pair) (equal option (omacs-form--option-label (car pair))))
                           (omacs-form--control-view-options view)))))))
    (unless widget (error "No question widget %s/%s" id option))
    (goto-char (if option (widget-get widget :from) (widget-field-start widget)))))

(defun omacs-live--depth-window-state ()
  (let (images ghost diagnostics)
    (let ((position (point-min)))
      (while (< position (point-max))
        (let ((display (get-text-property position 'display)))
          (when (and (consp display) (eq (car display) 'image))
            (push (vector position (symbol-name (plist-get (cdr display) :type))) images)))
        (setq position (next-single-property-change position 'display nil (point-max)))))
    (when (eq omacs-buffer-kind 'composer)
      (dolist (overlay (overlays-in (point-min) (point-max)))
        (let ((display (overlay-get overlay 'after-string)))
          (when (and (stringp display) (> (length display) 0)
                     (eq (get-text-property 0 'face display) 'completion-preview))
            (setq ghost (substring-no-properties display))))))
    (when (bound-and-true-p flymake-mode)
      (setq diagnostics (mapcar #'flymake-diagnostic-text (flymake-diagnostics))))
    (omacs-live--object "images" (vconcat (nreverse images)) "ghost" ghost
                        "diagnostics" (vconcat diagnostics))))

;;; depth-probe.el ends here
