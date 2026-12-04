;;; mr.el --- GitLab review integration tests on a Doom frame -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Antoine Tremblay
;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'cl-lib)
(require 'ert)

(defvar omacs-mr-directory)
(defvar omacs-mr-display-function)
(defvar omacs-mr-refresh-interval)
(defvar omacs-doom-mr--ran nil)

(defconst omacs-doom-mr--label "backend!42")
(defconst omacs-doom-mr--document "*omacs-mr: backend!42*")
(defconst omacs-doom-mr--reference '(:host "gitlab.example.com" :project "test/backend" :iid 42))

(defun omacs-doom-mr--popup-rule (name)
  "Resolve Doom's popup rule for a live buffer named NAME."
  (with-temp-buffer
    (rename-buffer name)
    (display-buffer-assq-regexp name display-buffer-alist nil)))

(ert-deftest omacs-doom-mr-popup-rules ()
  (should (bound-and-true-p +popup-mode))
  (let ((ignore-pattern "^\\*omacs-mr\\(?:-diff\\|-send\\)?[:*]"))
    (dolist (name '("*omacs-mr: backend*" "*omacs-mr: backend!42*"
                    "*omacs-mr-diff: backend!42*" "*omacs-mr-send: backend!42*"))
      (should (string-match-p ignore-pattern name))
      (should (equal (omacs-doom-mr--popup-rule name) '(nil))))
    (pcase-dolist (`(,name . ,height) '(("*omacs-mr-comment: backend!42/I1*" . 0.4)
                                       ("*omacs-mr-preview: backend!42*" . 0.3)))
      (should-not (string-match-p ignore-pattern name))
      (let ((rule (omacs-doom-mr--popup-rule name)))
        (should (equal (car rule) '(+popup-buffer)))
        (should (equal (alist-get 'actions (cdr rule)) '(omacs-display-buffer-in-auxiliary-stack)))
        (should (equal (alist-get 'window-height (cdr rule)) height))))))

(ert-deftest omacs-doom-mr-workspace-lifecycle ()
  (let* ((label omacs-doom-mr--label)
         (origin (+workspace-current-name))
         (display omacs-mr-display-function)
         (arranged 0)
         (layout (lambda ()
                   (should (equal (+workspace-current-name) label))
                   (cl-incf arranged))))
    (should-not (+workspace-exists-p label))
    (unwind-protect
        (progn
          (funcall display label 'open layout)
          (let ((workspace (+workspace-get label)))
            (should (= arranged 1))
            (funcall display label 'open layout)
            (funcall display label 'leave nil)
            (should (equal (+workspace-current-name) origin))
            (should (eq (+workspace-get label) workspace))
            (funcall display label 'open layout)
            (should (= arranged 3))
            (should (eq (+workspace-get label) workspace)))
          (funcall display label 'end nil)
          (should (equal (+workspace-current-name) origin))
          (should-not (+workspace-exists-p label)))
      (when (+workspace-exists-p label) (funcall display label 'end nil)))))

(defun omacs-doom-mr--assert-localleader ()
  (should (eq (key-binding (kbd (concat doom-localleader-alt-key " v"))) #'omacs-mr))
  (should (eq (key-binding (kbd (concat doom-localleader-alt-key " V"))) #'omacs-mr-open)))

(ert-deftest omacs-doom-mr-keys ()
  (require 'omacs-mr)
  (should (eq (key-binding (kbd "C-c j v")) #'omacs-mr))
  (should (eq (key-binding (kbd "C-c j V")) #'omacs-mr-open))
  (let ((omacs-mr-refresh-interval nil))
    (with-temp-buffer
      (omacs-mr-list-mode)
      (omacs-doom-mr--assert-localleader)))
  (with-temp-buffer
    (omacs-mr-preview-mode)
    (omacs-doom-mr--assert-localleader))
  (require 'markdown-mode)
  (with-temp-buffer
    (markdown-mode)
    (omacs-mr-comment-mode 1)
    (should (eq (key-binding (kbd (concat doom-localleader-alt-key " p")))
                #'my/markdown-toggle-preview))))

(defun omacs-doom-mr--assert-guard ()
  (should (derived-mode-p 'org-mode))
  (should (bound-and-true-p omacs-mr-review-mode))
  (should buffer-read-only)
  (should-not (default-value 'org-confirm-babel-evaluate))
  (should-not (default-value 'org-link-elisp-confirm-function))
  (should (eq org-confirm-babel-evaluate t))
  (should (eq org-link-elisp-confirm-function #'yes-or-no-p))
  (should (eq org-link-shell-confirm-function #'yes-or-no-p))
  (should (equal org-link-elisp-skip-confirm-regexp ""))
  (should (equal org-link-shell-skip-confirm-regexp ""))
  (should (eq (key-binding (kbd "C-c C-c")) #'ignore))
  (should-not omacs-doom-mr--ran)
  (let ((tree (org-element-parse-buffer)))
    (should-not (org-element-map tree 'link
                  (lambda (link) (equal (org-element-property :type link) "elisp")) nil t))
    (should-not (org-element-map tree 'src-block
                  (lambda (block) (equal (org-element-property :language block) "emacs-lisp"))
                  nil t)))
  (goto-char (point-min))
  (should (search-forward "[[elisp:(setq omacs-doom-mr--ran t)]]" nil t))
  (should (search-forward "#+begin_src emacs-lisp" nil t))
  (should (equal (org-element-property :language (org-element-at-point)) "markdown"))
  (call-interactively (key-binding (kbd "C-c C-c")))
  (should-not omacs-doom-mr--ran))

(defun omacs-doom-mr-prepare-workspace (root)
  "Save a review workspace with a literal GitLab thread under ROOT."
  (require 'omacs-mr)
  (with-selected-frame (omacs-doom--client-frame)
    (let* ((omacs-mr-directory (expand-file-name "reviews/" root))
           (file (omacs-mr-doc-create omacs-doom-mr--reference
                                     '(:title "Test review" :project-id 42
                                       :web-url "https://gitlab.example.com/test/backend/-/merge_requests/42")))
           (body (concat "[[elisp:(setq omacs-doom-mr--ran t)]]\n\n#+begin_src emacs-lisp\n"
                         "(setq omacs-doom-mr--ran t)\n#+end_src")))
      (omacs-mr-doc-set-threads
       file (list (list :id "a-thread"
                        :notes (list (list :id 42 :author "author" :body body
                                           :created-at "2026-12-03T00:00:00Z")))) nil)
      (funcall omacs-mr-display-function omacs-doom-mr--label 'open
               (lambda ()
                 (find-file (expand-file-name "code.txt" root))
                 (select-window (split-window-below))
                 (find-file file)
                 (should (equal (buffer-name) omacs-doom-mr--document))
                 (set-window-dedicated-p nil t)
                 (omacs-doom-mr--assert-localleader)
                 (omacs-doom-mr--assert-guard)
                 (org-mode)
                 (omacs-doom-mr--assert-guard)))
      (persp-save-state-to-file (expand-file-name "review-workspace" root) *persp-hash* nil)
      'saved)))

(defun omacs-doom-mr-restore-workspace (root)
  "Reload the review from ROOT in a fresh Emacs and inspect its windows."
  (with-selected-frame (omacs-doom--client-frame)
    (let ((omacs-mr-directory (expand-file-name "reviews/" root))
          (origin (+workspace-current-name)))
      (should-not (featurep 'omacs-mr))
      (should-not (+workspace-exists-p omacs-doom-mr--label))
      (persp-load-state-from-file (expand-file-name "review-workspace" root))
      (+workspace-switch omacs-doom-mr--label)
      (let ((window (get-buffer-window omacs-doom-mr--document)))
        (should (window-live-p window))
        (should (eq (window-dedicated-p window) t))
        (should (get-buffer-window "code.txt"))
        (with-selected-window window
          (should (equal buffer-file-name (omacs-mr-doc-path omacs-doom-mr--reference)))
          (omacs-doom-mr--assert-guard)
          (omacs-doom-mr--assert-localleader)))
      (funcall omacs-mr-display-function omacs-doom-mr--label 'end nil)
      (should (equal (+workspace-current-name) origin))
      (should-not (+workspace-exists-p omacs-doom-mr--label))
      'restored)))

(defun omacs-doom-mr-run-tests ()
  "Run the merge request tests on the graphical Doom frame."
  (with-selected-frame (omacs-doom--client-frame)
    (let* ((log (messages-buffer))
           (start (with-current-buffer log (point-max))))
      (unwind-protect
          (let ((stats (ert-run-tests-batch "^omacs-doom-mr-")))
            (zerop (ert-stats-completed-unexpected stats)))
        (with-current-buffer log
          (princ (buffer-substring-no-properties start (point-max)) #'external-debugging-output))))))
