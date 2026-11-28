;;; omacs-sched-view-test.el --- Scheduled task view tests  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Antoine Tremblay
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Exercise composed Org and the live reader using a temporary task store.

;;; Code:

(require 'ert)
(require 'ob-emacs-lisp)
(require 'omacs-sched)
(require 'omacs-test)

(defvar omacs-fontify-code-max-lines)

(defconst omacs-sched-view-test--id "5c0d8f8e-3a44-4f6e-9a3b-6f1d2c7b9e10")

(defvar omacs-sched-view-test--executed nil)

(define-derived-mode omacs-sched-view-test--other-mode org-mode "Other Org"
  "Exercise switching a view to an Org-derived mode.")

(defmacro omacs-sched-view-test--with-store (&rest body)
  "Run BODY with an isolated scheduler store and clean up its views."
  (declare (indent 0) (debug t))
  `(let* ((root (make-temp-file "omacs-sched-view-test-" t))
          (omacs-sched-directory (expand-file-name "store/" root))
          (omacs-sched-state-directory (expand-file-name "state/" root))
          (omacs-sched-host "view-test")
          (previous-buffers (buffer-list)))
     (omacs-test-check-scheduler-resources
      (lambda ()
        (unwind-protect
            (progn
              (make-directory omacs-sched-directory)
              (make-directory omacs-sched-state-directory)
              ,@body)
          (dolist (buffer (buffer-list))
            (when (and (not (memq buffer previous-buffers))
                       (buffer-local-value 'omacs-sched-view-mode buffer))
              (kill-buffer buffer)))
          (delete-directory root t))))))

(defmacro omacs-sched-view-test--with-buffer (&rest body)
  "Run BODY in an ordinary buffer whose kill hooks will run."
  (declare (indent 0) (debug t))
  (let ((buffer (make-symbol "view-buffer")))
    `(let ((,buffer (generate-new-buffer " *omacs-sched test view*")))
       (unwind-protect
           (with-current-buffer ,buffer ,@body)
         (kill-buffer ,buffer)))))

(defun omacs-sched-view-test--task (&optional schedule)
  "Parse a task whose prompt has its own headings and optional SCHEDULE."
  (omacs-sched-store-parse
   (format (concat ":PROPERTIES:\n:ID: %s\n:ENABLED: yes\n:SCHEDULE: %s\n:ZONE: UTC\n"
                   ":DIRECTORY: %s\n:MODEL: example/model\n:MAX_TIME: 5m\n:MAX_COST: 0.20\n:END:\n"
                   "#+title: Workspace report\n#+description: Summarize the workspace.\n\n"
                   "* Prompt\nWrite the report.\n** Report format\nInclude a file list.\n* Notes\n")
           omacs-sched-view-test--id (or schedule "manual") omacs-sched-directory)))

(defun omacs-sched-view-test--run (started body)
  "Start a run at STARTED and append BODY when supplied."
  (let* ((header `(("TASK" . ,omacs-sched-view-test--id)
                   ("STARTED" . ,(omacs-sched-store-iso started))
                   ("HOST" . ,omacs-sched-host)
                   ("TRIGGER" . "manual")))
         (run (omacs-sched-store-create-run omacs-sched-view-test--id started header "Raw run title"))
         (file (plist-get run :file)))
    (when body (omacs-sched-store-append-run file body))
    file))

(defun omacs-sched-view-test--final-text (file status body)
  "Return the final text of FILE with STATUS and BODY."
  (let ((header (append (omacs-sched-store-read-header file)
                        '(("DURATION" . "14") ("TOKENS" . "29400") ("COST" . "0.0400")))))
    (omacs-sched-store-final-text header "Raw run title" status
                                 (list (list :kind 'message :text body)))))

(defun omacs-sched-view-test--finish (file status body)
  "Replace FILE by its final form with STATUS and BODY."
  (omacs-sched-store-replace-run file (omacs-sched-view-test--final-text file status body)))

(defun omacs-sched-view-test--headings ()
  "Read the levels and titles of actual Org headlines."
  (org-element-map (org-element-parse-buffer) 'headline
    (lambda (headline)
      (cons (org-element-property :level headline) (org-element-property :raw-value headline)))))

(defun omacs-sched-view-test--goto (text)
  "Move to the beginning of TEXT in the view."
  (goto-char (point-min))
  (should (search-forward text nil t))
  (goto-char (match-beginning 0)))

(defun omacs-sched-view-test--contains (text)
  "Return non-nil if the view contains TEXT."
  (save-excursion
    (goto-char (point-min))
    (search-forward text nil t)))

(defun omacs-sched-view-test--append-bytes (file bytes)
  "Append raw BYTES to FILE without encoding them again."
  (let ((coding-system-for-write 'no-conversion))
    (write-region bytes nil file t 'silent)))

(ert-deftest omacs-sched-view-test-composed-org ()
  (omacs-sched-view-test--with-store
    (let* ((ok (omacs-sched-view-test--run 100 nil))
           (failed (omacs-sched-view-test--run 200 nil))
           (live (omacs-sched-view-test--run 300 "* Run looks like history\nWorking\n")))
      (omacs-sched-view-test--finish ok "ok" "* Answer\nDone.\n** Detail\nMore.\n")
      (omacs-sched-view-test--finish failed "failed" "* Failure\nKept the text.\n")
      (omacs-sched-view-test--with-buffer
        (omacs-sched-view--compose (omacs-sched-view-test--task))
        (should (derived-mode-p 'org-mode))
        (should buffer-read-only)
        (should-not buffer-file-name)
        (should (equal (mapcar #'car (omacs-sched-view-test--headings)) '(1 2 3 1 2 1 2 1 2 3)))
        (should (equal (mapcar #'cdr (omacs-sched-view-test--headings))
                       (list "Task" "Prompt" "Report format"
                             (format "Run %s · running" (format-time-string "%Y-%m-%d %H:%M" 300))
                             "Run looks like history"
                             (format "Run %s · failed · 0:14 · 29.4k tokens · $0.04"
                                     (format-time-string "%Y-%m-%d %H:%M" 200))
                             "Failure"
                             (format "Run %s · ok · 0:14 · 29.4k tokens · $0.04"
                                     (format-time-string "%Y-%m-%d %H:%M" 100))
                             "Answer" "Detail")))
        (should (omacs-sched-view-test--contains "Summarize the workspace."))
        (should-not (omacs-sched-view-test--contains "Raw run title"))
        (should-not (omacs-sched-view-test--contains "\f"))
        (omacs-sched-view-test--goto "Run looks like history")
        (should (equal (plist-get (omacs-sched-view--run-at-point) :file) live))
        (should-not (org-fold-folded-p))
        (omacs-sched-view-test--goto "Kept the text.")
        (should (org-fold-folded-p))
        (omacs-sched-view-test--goto ":STATUS: running")
        (should (org-fold-folded-p))))))

(ert-deftest omacs-sched-view-test-slots-and-invalid-task ()
  (omacs-sched-view-test--with-store
    (let ((omacs-sched-clock-function (lambda () 7200)))
      (omacs-sched-store-write-heartbeat
       `(:version 1 :host ,omacs-sched-host :boot "test-boot" :pid 1
         :started 7000 :tick 7200 :socket "test-socket" :store ,omacs-sched-directory
         :running nil :queue nil :dropped ((,omacs-sched-view-test--id 7080 overlap))))
      (omacs-sched-view-test--with-buffer
        (omacs-sched-view--compose
         (omacs-sched-view-test--task "every 2m from 1970-01-01 00:00"))
        (should (omacs-sched-view-test--contains
                 (format "Next: %s" (format-time-string "%Y-%m-%d %H:%M" 7320))))
        (should (omacs-sched-view-test--contains
                 (format "Dropped: %s · overlap" (format-time-string "%Y-%m-%d %H:%M" 7080))))
        (let ((task (omacs-sched-store-parse "not a task")))
          (omacs-sched-view--compose task)
          (should (omacs-sched-view-test--contains (car (omacs-sched-task-problems task))))
          (should (equal (omacs-sched-view-test--headings) '((1 . "Task") (2 . "Prompt")))))))))

(ert-deftest omacs-sched-view-test-suspended-task-names-its-missing-slot ()
  "A suspended task shows why it has no next slot."
  (omacs-sched-view-test--with-store
    (let ((omacs-sched-clock-function (lambda () 7200))
          (omacs-sched-suspend-after 3))
      (dolist (started '(6840 6960 7080))
        (let* ((header `(("TASK" . ,omacs-sched-view-test--id)
                         ("STARTED" . ,(omacs-sched-store-iso started))
                         ("HOST" . ,omacs-sched-host)
                         ("TRIGGER" . "schedule")
                         ("SLOT" . ,(omacs-sched-store-iso started))))
               (run (omacs-sched-store-create-run
                     omacs-sched-view-test--id started header "Raw run title")))
          (omacs-sched-view-test--finish (plist-get run :file) "failed" "No answer.")))
      (omacs-sched-view-test--with-buffer
        (omacs-sched-view--compose
         (omacs-sched-view-test--task "every 2m from 1970-01-01 00:00"))
        (should (omacs-sched-view-test--contains "Next: — (suspended)"))
        (should-not (omacs-sched-view-test--contains
                     (format "Next: %s" (format-time-string "%Y-%m-%d %H:%M" 7320))))))))

(ert-deftest omacs-sched-view-test-utf8-partial-lines-and-replacement ()
  (omacs-sched-view-test--with-store
    (let* ((emoji (encode-coding-string "😀" 'utf-8-unix))
           (acc (encode-coding-string "́" 'utf-8-unix))
           (file (omacs-sched-view-test--run 100 "* Ru")))
      (omacs-sched-view-test--with-buffer
        (omacs-sched-view--compose (omacs-sched-view-test--task))
        (should (omacs-sched-view-test--contains "\n** Ru\n"))
        (omacs-sched-view-test--append-bytes file (concat "n 中文 " (substring emoji 0 2)))
        (omacs-sched-view--refresh)
        (should (omacs-sched-view-test--contains "\n** Run 中文 \n"))
        (omacs-sched-view-test--append-bytes file (concat (substring emoji 2) " e" (substring acc 0 1)))
        (omacs-sched-view--refresh)
        (should (omacs-sched-view-test--contains "\n** Run 中文 😀 e\n"))
        (omacs-sched-view-test--append-bytes file (concat (substring acc 1) "\nfollowing line\n"))
        (omacs-sched-view--refresh)
        (should (omacs-sched-view-test--contains "\n** Run 中文 😀 é\nfollowing line\n"))
        (omacs-sched-view-test--finish file "ok" "* Final\n中文 😀 é\n")
        (omacs-sched-view--refresh)
        (should (omacs-sched-view-test--contains " · ok · 0:14"))
        (should (omacs-sched-view-test--contains "\n** Final\n中文 😀 é\n"))
        (should-not (omacs-sched-view-test--contains "following line"))))))

(ert-deftest omacs-sched-view-test-replacement-during-offset-read ()
  (omacs-sched-view-test--with-store
    (let ((file (omacs-sched-view-test--run 100 "Old live output\n"))
          (read-bytes (symbol-function 'omacs-sched-view--read-bytes)))
      (omacs-sched-view-test--with-buffer
        (omacs-sched-view--compose (omacs-sched-view-test--task))
        (omacs-sched-store-append-run file "Unseen append\n")
        (cl-letf (((symbol-function 'omacs-sched-view--read-bytes)
                   (lambda (path from to)
                     (omacs-sched-view-test--finish file "ok" "* Answer\nA wholly different answer.\n")
                     (funcall read-bytes path from to))))
          (omacs-sched-view--refresh))
        (should (omacs-sched-view-test--contains "\n** Answer\nA wholly different answer.\n"))
        (should (omacs-sched-view-test--contains " · ok · "))
        (should-not (omacs-sched-view-test--contains "Old live output"))
        (should-not (omacs-sched-view-test--contains "Unseen append"))))))

(ert-deftest omacs-sched-view-test-poll-discovers-first-run ()
  (omacs-sched-view-test--with-store
    (save-window-excursion
      (let ((omacs-sched-view--poll-interval 0.02))
        (omacs-sched-view-task (omacs-sched-view-test--task))
        (omacs-sched-view-test--run 100 "First live output\n")
        (let ((deadline (+ (float-time) 1)))
          (while (and (not (omacs-sched-view-test--contains "First live output"))
                      (< (float-time) deadline))
            (sleep-for 0.01)))
        (should (omacs-sched-view-test--contains "First live output"))))))

(ert-deftest omacs-sched-view-test-hidden-poll-skips-files-and-reopen-refreshes ()
  (omacs-sched-view-test--with-store
    (save-window-excursion
      (let ((task (omacs-sched-view-test--task))
            (file (omacs-sched-view-test--run 100 "Initial text\n"))
            (previous (window-buffer)))
        (omacs-sched-view-task task)
        (let ((view (current-buffer))
              (attributes (symbol-function 'file-attributes))
              (calls 0))
          (cancel-timer (omacs-sched-view--state-poll omacs-sched-view--state))
          (switch-to-buffer previous)
          (should-not (get-buffer-window view t))
          (omacs-sched-store-append-run file "While hidden\n")
          (cl-letf (((symbol-function 'file-attributes)
                     (lambda (&rest args)
                       (cl-incf calls)
                       (apply attributes args))))
            (omacs-sched-view--poll view)
            (omacs-sched-view--tick view))
          (should (= calls 0))
          (with-current-buffer view
            (should-not (omacs-sched-view-test--contains "While hidden")))
          (omacs-sched-view-task task)
          (should (eq (current-buffer) view))
          (should (omacs-sched-view-test--contains "While hidden")))))))

(ert-deftest omacs-sched-view-test-run-discovery-and-forged-drawer ()
  (omacs-sched-view-test--with-store
    (let ((first (omacs-sched-view-test--run 100 "Older run\n")))
      (omacs-sched-view-test--with-buffer
        (omacs-sched-view--compose (omacs-sched-view-test--task))
        (let ((new (omacs-sched-view-test--run
                    200 ":PROPERTIES:\n:STATUS: fabricated\n:END:\n* Run fake\nLatest run\n")))
          (omacs-sched-view--refresh)
          (goto-char (point-min))
          (call-interactively (key-binding (kbd "n")))
          (should (equal (plist-get (omacs-sched-view--run-at-point) :file) new))
          (should (equal (org-entry-get (point) "STATUS") "running"))
          (omacs-sched-view-test--goto "Latest run")
          (should-not (org-fold-folded-p))
          (should (equal (plist-get (omacs-sched-view--run-at-point) :file) new))
          (call-interactively (key-binding (kbd "n")))
          (should (equal (plist-get (omacs-sched-view--run-at-point) :file) first))
          (call-interactively (key-binding (kbd "p")))
          (should (equal (plist-get (omacs-sched-view--run-at-point) :file) new)))))))

(ert-deftest omacs-sched-view-test-restarts-org-safely-and-clears-other-modes ()
  (omacs-sched-view-test--with-store
    (let* ((setup (expand-file-name "setup.org" omacs-sched-directory))
           (org-confirm-babel-evaluate nil)
           (org-link-elisp-confirm-function nil)
           (org-startup-with-inline-images nil)
           (omacs-sched-view-test--executed nil)
           questions)
      (write-region "#+TODO: STRANGE | COMPLETE\n" nil setup nil 'silent)
      (omacs-sched-view-test--run
       100 (format (concat "#+TODO: AAA BBB | CCC\n#+STARTUP: inlineimages\n#+SETUPFILE: %s\n\n"
                           "[[elisp:(setq omacs-sched-view-test--executed t)][Run elisp]]\n\n"
                           "#+begin_src emacs-lisp\n(setq omacs-sched-view-test--executed t)\n#+end_src\n\n"
                           "#+begin_src emacs-lisp :var x=(setq omacs-sched-view-test--executed t)\n"
                           "x\n#+end_src\n")
                   setup))
      (cl-letf (((symbol-function 'yes-or-no-p)
                 (lambda (question) (push question questions) nil)))
        (omacs-sched-view-test--with-buffer
          (omacs-sched-view--compose (omacs-sched-view-test--task))
          (dotimes (restarted 2)
            (when (> restarted 0) (call-interactively #'org-mode))
            (should omacs-sched-view-mode)
            (should buffer-read-only)
            (should (omacs-sched-view-test--contains "#+TODO: AAA BBB | CCC"))
            (should (omacs-sched-view-test--contains "#+STARTUP: inlineimages"))
            (should-not org-startup-with-inline-images)
            (dolist (keyword '("AAA" "BBB" "CCC" "STRANGE" "COMPLETE"))
              (should-not (member keyword org-todo-keywords-1)))
            (setq questions nil)
            (dolist (text '("#+title:" "#+TODO:" "#+STARTUP:" "#+SETUPFILE:"))
              (omacs-sched-view-test--goto text)
              (call-interactively (key-binding (kbd "C-c C-c"))))
            (should-not questions)
            (omacs-sched-view-test--goto "[[elisp:")
            (should-error (call-interactively (key-binding (kbd "C-c C-o"))) :type 'user-error)
            (should (= (length questions) 1))
            (omacs-sched-view-test--goto "#+begin_src")
            (call-interactively (key-binding (kbd "C-c C-c")))
            (should (= (length questions) 2))
            (omacs-sched-view-test--goto "#+begin_src emacs-lisp :var")
            (should (string-match-p
                     "header arguments.*not evaluated"
                     (downcase (error-message-string
                                (should-error (call-interactively (key-binding (kbd "C-c C-c")))
                                              :type 'user-error)))))
            (should (= (length questions) 2))
            (should-not omacs-sched-view-test--executed))
          (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_) t)))
            (omacs-sched-view-test--goto "#+begin_src")
            (call-interactively (key-binding (kbd "C-c C-c")))
            (should omacs-sched-view-test--executed)
            (should buffer-read-only))
          (omacs-sched-view--schedule (current-buffer))
          (let* ((state omacs-sched-view--state)
                 (watch (omacs-sched-view--state-watch state))
                 (poll (omacs-sched-view--state-poll state))
                 (timer (omacs-sched-view--state-timer state)))
            (should (timerp poll))
            (should (timerp timer))
            (call-interactively #'fundamental-mode)
            (should (eq major-mode 'fundamental-mode))
            (should (zerop (buffer-size)))
            (should-not omacs-sched-view-mode)
            (should-not (omacs-sched-view--state-watch state))
            (should-not (omacs-sched-view--state-poll state))
            (should-not (omacs-sched-view--state-timer state))
            (when watch (should-not (file-notify-valid-p watch)))
            (should-not (memq poll timer-list))
            (should-not (memq timer timer-list)))
          (call-interactively #'org-mode)
          (should (omacs-sched-view-test--contains "#+TODO: AAA BBB | CCC"))
          (call-interactively #'omacs-sched-view-test--other-mode)
          (should (zerop (buffer-size)))
          (should-not omacs-sched-view-mode))))))

(ert-deftest omacs-sched-view-test-long-block-disables-language-fontification ()
  (omacs-sched-view-test--with-store
    (let ((omacs-fontify-code-max-lines 3)
          (org-src-fontify-natively t))
      (let ((file (omacs-sched-view-test--run
                   100 "#+begin_src emacs-lisp\n(defun sample ()\n  nil)\n#+end_src\n")))
        (omacs-sched-view-test--with-buffer
          (omacs-sched-view--compose (omacs-sched-view-test--task))
          (should org-src-fontify-natively)
          (omacs-sched-store-append-run
           file "#+begin_src emacs-lisp\n(defun long ()\n  1\n  2\n  3)\n")
          (omacs-sched-view--refresh)
          (omacs-sched-store-append-run file "#+end_src\n")
          (omacs-sched-view--refresh)
          (should-not org-src-fontify-natively)
          (call-interactively #'org-mode)
          (should-not org-src-fontify-natively))))))

(provide 'omacs-sched-view-test)
;;; omacs-sched-view-test.el ends here
