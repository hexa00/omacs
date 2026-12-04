;;; startup.el --- Recorder observers -*- lexical-binding: t; -*-
;; Copyright (C) 2026  Antoine Tremblay
;; SPDX-License-Identifier: GPL-3.0-or-later

(defvar omacs-demo-errors nil)
(defvar omacs-demo--command-error-function command-error-function)

(defun omacs-demo--command-error (data context caller)
  (unless (memq 'quit (get (if (consp data) (car data) data) 'error-conditions))
    (push data omacs-demo-errors))
  (funcall omacs-demo--command-error-function data context caller))

(defun omacs-demo--timer-error (format-string &rest args)
  (when (and (stringp format-string)
             (string-prefix-p "Error running timer" format-string))
    (push (apply #'format-message format-string args) omacs-demo-errors)))

(setq command-error-function #'omacs-demo--command-error)
(advice-add 'message :before #'omacs-demo--timer-error)
(blink-cursor-mode -1)
