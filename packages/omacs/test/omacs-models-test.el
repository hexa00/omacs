;;; omacs-models-test.el --- Session model and role models  -*- lexical-binding: t; -*-
;; Copyright (C) 2026  Antoine Tremblay
;; SPDX-License-Identifier: GPL-3.0-or-later

;; This file is part of omacs.
;; omacs is free software: you can redistribute it and/or modify it under the
;; terms of the GNU General Public License as published by the Free Software
;; Foundation, either version 3 of the License, or (at your option) any later
;; version.  omacs is distributed WITHOUT ANY WARRANTY; without even the implied
;; warranty of MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;;; Commentary:

;; The stand-in keeps the modelRoles record in OMACS_FAKE_CONFIG and answers
;; `get_model_picker' from the capture, whose role holders never change.

;;; Code:

(require 'ert)
(require 'omacs-test)
(require 'omacs-models)

(defconst omacs-models-test--main "prompt-lifecycle-main.jsonl")

(defun omacs-models-test--row (role)
  "Return the printed columns of ROLE's row in the current buffer."
  (goto-char (point-min))
  (while (and (not (eobp)) (not (equal (tabulated-list-get-id) role)))
    (forward-line 1))
  (should (equal (tabulated-list-get-id) role))
  (append (tabulated-list-get-entry) nil))

(defun omacs-models-test--saved ()
  "Return the roles that the stand-in's configuration holds."
  (with-temp-buffer
    (insert-file-contents (getenv "OMACS_FAKE_CONFIG"))
    (json-parse-buffer :object-type 'alist)))

(defmacro omacs-models-test--with-list (roles &rest body)
  "Run BODY in the model list of a session whose configuration holds ROLES."
  (declare (indent 1))
  `(omacs-test-with-replay (omacs-models-test--main)
     (setenv "OMACS_FAKE_CONFIG" (expand-file-name "../roles.json"))
     (write-region ,roles nil (getenv "OMACS_FAKE_CONFIG") nil 'silent)
     (let ((session (omacs-session-start default-directory))
           (omacs-models--apply-delay 1000))
       (should (omacs-test-wait-until (lambda () (omacs-test-ready-p session))))
       (save-window-excursion
         (with-temp-buffer
           (setq-local omacs-buffer-session session)
           (omacs-models))
         (with-current-buffer (omacs-session-get session :omacs-models-buffer)
           (unwind-protect
               (progn ,@body)
             (cancel-function-timers #'omacs-models--reread-holders)
             (kill-buffer)))))))

(ert-deftest omacs-models-test-lists-session-configured-and-automatic-roles ()
  (omacs-models-test--with-list
      "{\"slow\":\"anthropic/claude-opus-5-5:high\",\"smol\":\"@default\",\"gone\":\"nowhere/none\"}"
    (should (equal (omacs-models-test--row 'session)
                   '("session" "openai-codex/gpt-6.1-sol" "low" "this session only")))
    (should (equal (omacs-models-test--row "slow")
                   '("slow" "anthropic/claude-opus-5-5" "high" "configured")))
    ;; The session resolves an alias; an unknown model is shown as written.
    (should (equal (omacs-models-test--row "smol")
                   '("smol" "openai-codex/gpt-6.1-sol" "" "configured as @default")))
    (should (equal (omacs-models-test--row "gone")
                   '("gone" "nowhere/none" "" "configured as nowhere/none")))
    (should (equal (omacs-models-test--row "widget")
                   '("widget" "openai-codex/gpt-6.1-sol" "" "auto")))
    (goto-char (point-min))
    (forward-line 2)
    (should (equal (tabulated-list-get-id) "default"))))

(ert-deftest omacs-models-test-saves-a-role-and-keeps-the-others ()
  (omacs-models-test--with-list
      "{\"slow\":\"anthropic/claude-opus-5-5:high\",\"task\":\"openai-codex/gpt-6.1-sol\"}"
    (cl-letf (((symbol-function 'completing-read)
               (lambda (prompt table &rest _)
                 (pcase (completion-metadata-get (completion-metadata "" table nil) 'category)
                   ('omacs-model
                    (should (equal prompt "Model for task: "))
                    "anthropic/claude-opus-5-5")
                   ('omacs-thinking "max")))))
      (omacs-models-test--row "task")
      (omacs-models-set)
      (should (equal (omacs-models-test--saved)
                     '((slow . "anthropic/claude-opus-5-5:high")
                       (task . "anthropic/claude-opus-5-5:max"))))
      ;; A role that omp chose by itself becomes a configured one.
      (omacs-models-test--row "widget")
      (omacs-models-set-thinking)
      (should (equal (alist-get 'widget (omacs-models-test--saved))
                     "openai-codex/gpt-6.1-sol:max"))
      (should (equal (omacs-models-test--row "widget")
                     '("widget" "openai-codex/gpt-6.1-sol" "max" "configured"))))
    (should-not (omacs-test-received "set_model"))))

(ert-deftest omacs-models-test-clears-only-a-configured-role ()
  (omacs-models-test--with-list
      "{\"slow\":\"anthropic/claude-opus-5-5:high\",\"task\":\"openai-codex/gpt-6.1-sol\"}"
    (omacs-models-test--row "slow")
    (omacs-models-clear)
    (should (equal (omacs-models-test--saved) '((task . "openai-codex/gpt-6.1-sol"))))
    (omacs-models-test--row "widget")
    (should-error (omacs-models-clear) :type 'user-error)
    (omacs-models-test--row 'session)
    (should-error (omacs-models-clear) :type 'user-error)
    (should (equal (omacs-models-test--saved) '((task . "openai-codex/gpt-6.1-sol"))))))

(provide 'omacs-models-test)
;;; omacs-models-test.el ends here
