;;; sched.el --- Scheduler integration tests on a Doom frame  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Antoine Tremblay
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Visit deliberately unscreened Org in the sandbox, without running omp or
;; starting a scheduler daemon.

;;; Code:

(defvar omacs-sched-directory)
(defvar omacs-sched-systemctl-program)

(defconst omacs-doom-sched--task-id "1496d49e-4e46-4abb-bd3a-3dac1fbdf6f6"
  "ID of the sandbox's manual task.")

(defconst omacs-doom-sched--run-name "20261127T120002Z-test.org"
  "File name that the scheduler recognizes as a run.")

(defun omacs-doom-sched--run-file (store)
  "Return the manual task's run file under STORE."
  (expand-file-name (concat "runs/" omacs-doom-sched--task-id "/"
                            omacs-doom-sched--run-name)
                    store))

(defun omacs-doom-sched--temp-name (prefix)
  "Return a temporary file name prefix PREFIX under the Doom sandbox."
  (expand-file-name prefix (file-name-as-directory (getenv "OMACS_DOOM_SCHED_TMPDIR"))))

(ert-deftest omacs-doom-01-sched-autoloads ()
  (should-not (featurep 'omacs-sched))
  (should (memq #'omacs-sched-org-guard-h org-mode-hook))
  (should (autoloadp (symbol-function 'omacs-sched-org-buffer-setup)))
  (should (autoloadp (symbol-function 'omacs-sched-run-file-mode)))
  (let ((file (omacs-doom-sched--run-file "/")))
    (should (cl-some (lambda (entry)
                       (and (eq (cdr-safe entry) 'omacs-sched-run-file-mode)
                            (string-match-p (car entry) file)))
                     auto-mode-alist))
    (should (cl-some (lambda (regexp) (string-match-p regexp file))
                     inhibit-local-variables-regexps)))
  (should-not (featurep 'omacs-sched)))

(defun omacs-doom-sched--store ()
  "Return the store configured by the repository, inside the sandbox HOME."
  (should (file-equal-p (expand-file-name "~")
                        (omacs-doom-sched--temp-name "../home")))
  (should (equal (expand-file-name omacs-sched-directory)
                 (expand-file-name "~/src/org/sched-tasks/")))
  (expand-file-name omacs-sched-directory))

(defmacro omacs-doom-sched--with-store (&rest body)
  "Run BODY with one manual task in the repository's configured store."
  (declare (indent 0))
  `(let* ((store (omacs-doom-sched--store))
          (definition (expand-file-name "doom-guard.org" store)))
     (should-not (file-exists-p store))
     (unwind-protect
         (save-window-excursion
           (make-directory store t)
           (with-temp-file definition
             (insert ":PROPERTIES:\n:ID: " omacs-doom-sched--task-id "\n"
                     ":SCHEDULE: manual\n:ENABLED: no\n:MODEL: fake/ok-org\n"
                     ":DIRECTORY: ~/\n:MAX_TIME: 1m\n:MAX_COST: 0.25\n:END:\n"
                     "#+title: Doom guard\n\n* Prompt\nWrite an Org report.\n"))
           ,@body)
       (dolist (name '("*omacs-sched: Doom guard*" "*omacs-sched*"))
         (when-let* ((buffer (get-buffer name))) (kill-buffer buffer)))
       (dolist (buffer (buffer-list))
         (when-let* ((file (buffer-file-name buffer))
                     ((file-in-directory-p file store)))
           (with-current-buffer buffer (set-buffer-modified-p nil))
           (kill-buffer buffer)))
       (when (file-directory-p store) (delete-directory store t)))))

(defun omacs-doom-sched--localleader-opens-list ()
  "Check that the buffer's localleader reaches the scheduler command map."
  (let ((keys (kbd (concat doom-localleader-alt-key " s"))))
    (should (eq (key-binding keys) 'omacs-sched))
    (execute-kbd-macro keys)
    (should (equal (buffer-name (window-buffer)) "*omacs-sched*"))))

(ert-deftest omacs-doom-sched-00-module-and-keys ()
  (should (modulep! :tools omacs))
  (should-not (featurep 'omacs-sched))
  (omacs-doom-sched--with-store
    (let ((window (selected-window))
          list-buffer view-buffer)
      (execute-kbd-macro (kbd "C-c j s"))
      (should (featurep 'omacs-sched))
      (should (eq window (selected-window)))
      (should (equal (buffer-name (window-buffer)) "*omacs-sched*"))
      (should (eq major-mode 'omacs-sched-mode))
      (should-not (+popup-window-p window))
      (setq list-buffer (window-buffer))
      (omacs-doom-sched--localleader-opens-list)
      (execute-kbd-macro (kbd "RET"))
      (should (eq window (selected-window)))
      (should (equal (buffer-name (window-buffer)) "*omacs-sched: Doom guard*"))
      (should (bound-and-true-p omacs-sched-view-mode))
      (should-not (+popup-window-p window))
      (setq view-buffer (window-buffer))
      (omacs-doom-sched--localleader-opens-list)
      (should (eq window (selected-window)))
      ;; Both buffers must also escape a catch-all Doom popup rule.
      (let ((display-buffer-alist
             (append display-buffer-alist
                     (list (+popup-make-rule "^\\*" '(:select t))))))
        (dolist (buffer (list view-buffer list-buffer))
          (should-not (get-buffer-window buffer))
          (should (eq (display-buffer buffer '(display-buffer-use-some-window)) window))
          (should-not (+popup-window-p window)))))))

(defun omacs-doom-sched--assert-doom-org ()
  "Check the ordinary Org policy which the scheduler must override."
  (require 'org)
  (should-not (default-value 'org-confirm-babel-evaluate))
  (should-not (default-value 'org-link-elisp-confirm-function)))

(defun omacs-doom-sched--write-run (file status babel link image &optional url)
  "Write an unscreened run with STATUS to FILE.
BABEL and LINK are execution marker paths; IMAGE is a local image path.
URL, if present, names a remote image."
  (make-directory (file-name-directory file) t)
  (with-temp-file file
    (when (equal status "running") (insert "# -*- mode: fundamental -*-\n"))
    (insert ":PROPERTIES:\n:TASK: " omacs-doom-sched--task-id "\n"
            ":RUN: " (file-name-base file) "\n:HOST: test\n:STARTED: 2026-11-27T12:00:02Z\n"
            ":STATUS: " status "\n:END:\n#+title: Doom guard run\n\n"
            "#+STARTUP: showeverything inlineimages\n\n"
            (format "#+begin_src emacs-lisp\n(write-region \"ran\" nil %S)\n#+end_src\n\n" babel)
            (format "[[elisp:(write-region \"ran\" nil %S)][Write a marker]]\n\n" link)
            (format "[[file:%s]]\n\n" image))
    (when url (insert (format "[[%s]]\n\n" url)))
    (insert "# Local Variables:\n# mode: fundamental\n# fill-column: 137\n# End:\n")
    (when (equal status "ok") (insert "\f\n"))))

(defun omacs-doom-sched--point-at (text)
  "Put point at TEXT, which must be present in the current buffer."
  (goto-char (point-min))
  (should (search-forward text nil t))
  (goto-char (match-beginning 0)))

(defun omacs-doom-sched--decline (keys question)
  "Type KEYS, require a minibuffer QUESTION and type the answer no."
  (let ((events unread-command-events)
        (timer nil) prompt)
    (unwind-protect
        (minibuffer-with-setup-hook
            (lambda ()
              (setq prompt (minibuffer-prompt)
                    timer (run-at-time
                           0 nil
                           (lambda ()
                             (setq unread-command-events
                                   (append (listify-key-sequence
                                            (kbd (if use-short-answers "n" "n o RET")))
                                           unread-command-events))))))
          (with-timeout (5 (ert-fail (format "Question did not exit: %S" prompt)))
            (condition-case err
                (execute-kbd-macro (kbd keys))
              (user-error (unless (equal (cadr err) "Abort")
                            (signal (car err) (cdr err)))))))
      (when timer (cancel-timer timer))
      (setq unread-command-events events))
    (should (stringp prompt))
    (should (string-match-p question prompt))))

(defun omacs-doom-sched--assert-questions (babel link)
  "Decline both execution questions and check for neither BABEL nor LINK marker."
  (omacs-doom-sched--point-at "(write-region")
  (omacs-doom-sched--decline "C-c C-c" "Evaluate this emacs-lisp code block")
  (should-not (file-exists-p babel))
  (omacs-doom-sched--point-at "elisp:")
  (omacs-doom-sched--decline "C-c C-o" "Execute .* as Elisp[?]")
  (should-not (file-exists-p link)))

(defun omacs-doom-sched--previews-p ()
  "Return non-nil if this Org buffer has a generated preview overlay."
  (cl-some (lambda (overlay) (overlay-get overlay 'org-image-overlay))
           (overlays-in (point-min) (point-max))))

(defun omacs-doom-sched--write-image (image)
  "Write a tiny image to IMAGE, for the Org startup preview test."
  (with-temp-file image (insert "P3\n1 1\n255\n255 0 0\n")))

(defun omacs-doom-sched--assert-run-guard (status)
  "Visit an unscreened scheduler run with STATUS and test its guards."
  (omacs-doom-sched--assert-doom-org)
  (omacs-doom-sched--with-store
    (let* ((file (omacs-doom-sched--run-file store))
           (babel (expand-file-name "babel-marker" store))
           (link (expand-file-name "link-marker" store))
           (image (expand-file-name "test.ppm" store))
           (requests 0)
           (server (make-network-process
                    :name "doom-image-test" :server t :noquery t :family 'ipv4
                    :host "127.0.0.1" :service t
                    :log (lambda (_server client _message)
                           (cl-incf requests)
                           (delete-process client)))))
      (unwind-protect
          (progn
            (omacs-doom-sched--write-image image)
            (omacs-doom-sched--write-run
             file status babel link image
             (format "http://127.0.0.1:%d/test.ppm" (process-contact server :service)))
            (find-file file)
            (should (eq major-mode 'org-mode))
            (should buffer-read-only)
            (should-not (eql fill-column 137))
            (should (equal org-startup-folded (default-value 'org-startup-folded)))
            (should-not org-startup-with-inline-images)
            (omacs-doom-sched--assert-questions babel link)
            (accept-process-output nil 0.1)
            (should (zerop requests))
            (should-not (omacs-doom-sched--previews-p)))
        (delete-process server)))))

(ert-deftest omacs-doom-sched-final-file-guards ()
  (omacs-doom-sched--assert-run-guard "ok"))

(ert-deftest omacs-doom-sched-running-file-guards ()
  (omacs-doom-sched--assert-run-guard "running"))

(defun omacs-doom-sched--assert-keyword-inert (keyword)
  "Activate KEYWORD in the view and check that the view is unchanged."
  (omacs-doom-sched--point-at keyword)
  (let ((before (buffer-chars-modified-tick))
        (position (point)))
    (execute-kbd-macro (kbd "C-c C-c"))
    (should (= position (point)))
    (should (= before (buffer-chars-modified-tick)))
    (should (bound-and-true-p omacs-sched-view-mode))
    (should-not org-startup-with-inline-images)))

(ert-deftest omacs-doom-sched-view-guards ()
  (omacs-doom-sched--assert-doom-org)
  (omacs-doom-sched--with-store
    (let* ((file (omacs-doom-sched--run-file store))
           (babel (expand-file-name "babel-marker" store))
           (link (expand-file-name "link-marker" store))
           (image (expand-file-name "test.ppm" store)))
      (omacs-doom-sched--write-image image)
      (omacs-doom-sched--write-run file "ok" babel link image)
      (execute-kbd-macro (kbd "C-c j s RET"))
      (should (bound-and-true-p omacs-sched-view-mode))
      (should (eq major-mode 'org-mode))
      (should buffer-read-only)
      (should-not buffer-file-name)
      (omacs-doom-sched--assert-questions babel link)
      (omacs-doom-sched--assert-keyword-inert "#+title: Doom guard")
      (omacs-doom-sched--assert-keyword-inert "#+STARTUP:")
      (let* ((view (current-buffer))
             (reentered nil)
             (record (lambda ()
                       (when (eq (current-buffer) view) (setq reentered t)))))
        (add-hook 'org-mode-hook record)
        (unwind-protect
            (execute-kbd-macro (kbd "M-x o r g - m o d e RET"))
          (remove-hook 'org-mode-hook record))
        (should reentered))
      (should (eq major-mode 'org-mode))
      (should (bound-and-true-p omacs-sched-view-mode))
      (should buffer-read-only)
      (omacs-doom-sched--assert-questions babel link))))

(ert-deftest omacs-doom-sched-outside-store-is-ordinary-org ()
  (omacs-doom-sched--assert-doom-org)
  (let* ((outside (make-temp-file (omacs-doom-sched--temp-name "ordinary-org-") t))
         (file (omacs-doom-sched--run-file outside))
         (babel (expand-file-name "babel-marker" outside))
         (link (expand-file-name "link-marker" outside))
         (image (expand-file-name "test.ppm" outside)))
    (unwind-protect
        (save-window-excursion
          (omacs-doom-sched--write-image image)
          (omacs-doom-sched--write-run file "ok" babel link image)
          (find-file file)
          (should (eq major-mode 'org-mode))
          (should-not buffer-read-only)
          (should (eq org-startup-folded 'showeverything))
          (should org-startup-with-inline-images)
          (should (omacs-doom-sched--previews-p))
          (omacs-doom-sched--point-at "(write-region")
          (minibuffer-with-setup-hook
              (lambda () (ert-fail (minibuffer-prompt)))
            (execute-kbd-macro (kbd "C-c C-c")))
          (should (file-exists-p babel))
          (omacs-doom-sched--point-at "elisp:")
          (minibuffer-with-setup-hook
              (lambda () (ert-fail (minibuffer-prompt)))
            (execute-kbd-macro (kbd "C-c C-o")))
          (should (file-exists-p link)))
      (when-let* ((buffer (get-file-buffer file)))
        (with-current-buffer buffer (set-buffer-modified-p nil))
        (kill-buffer buffer))
      (delete-directory outside t))))

(ert-deftest omacs-doom-sched-service-files ()
  (let* ((omacs-sched-systemctl-program (executable-find "systemctl"))
         (default-directory doom-user-dir)
         (xdg (getenv "XDG_CONFIG_HOME"))
         (unit (expand-file-name "systemd/user/omacs-sched.service" xdg))
         (init (expand-file-name "~/.local/state/omacs-sched/daemon-init.el"))
         (checkout-package (file-truename (expand-file-name "packages/omacs/" doom-user-dir)))
         (calls (getenv "OMACS_DOOM_SYSTEMCTL_LOG"))
         (copy (make-temp-file (omacs-doom-sched--temp-name "daemon-init-") nil ".el")))
    (should (file-in-directory-p omacs-sched-systemctl-program
                                 (file-name-directory calls)))
    (should-not (file-exists-p unit))
    (should-not (file-exists-p init))
    (unwind-protect
        (progn
          (call-interactively #'omacs-sched-install-service)
          (with-temp-buffer
            (insert-file-contents unit)
            (should (re-search-forward "^ExecStart=.* -Q --fg-daemon=omacs-sched .* -l " nil t))
            (should (looking-at-p (regexp-quote init))))
          (with-temp-buffer
            (insert-file-contents calls)
            (should (equal (buffer-string)
                           (concat "--user daemon-reload\n--user enable omacs-sched\n"
                                   "--user is-active omacs-sched\n--user start omacs-sched\n"))))
          (with-temp-buffer
            (insert-file-contents init)
            (should (equal (read (current-buffer)) '(setq native-comp-jit-compilation nil)))
            (should (equal (read (current-buffer)) `(add-to-list 'load-path ,checkout-package)))
            (goto-char (point-max))
            (skip-chars-backward "\n \t")
            (beginning-of-line)
            (should (equal (read (current-buffer)) '(omacs-sched-daemon-main)))
            (beginning-of-line)
            (delete-region (point) (point-max))
            (write-region nil nil copy nil 'silent))
          (with-temp-buffer
            (let ((status (call-process (expand-file-name invocation-name invocation-directory)
                                        nil t nil "-Q" "--batch" "-l" copy
                                        "--eval"
                                        "(dolist (feature '(omacs-sched-time omacs-sched-store omacs-sched-run omacs-sched-daemon)) (unless (featurep feature) (error \"Not loaded: %s\" feature)))")))
              (ert-info ((buffer-string)) (should (eql 0 status))))))
      (delete-file copy)
      (dolist (file (list unit init calls))
        (when (file-exists-p file) (delete-file file)))
      (when (file-directory-p (omacs-doom-sched--store))
        (delete-directory (omacs-doom-sched--store) t)))))

;;; sched.el ends here
