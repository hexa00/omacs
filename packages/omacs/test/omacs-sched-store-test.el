;;; omacs-sched-store-test.el --- Tests of scheduled task and run files  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Antoine Tremblay
;; SPDX-License-Identifier: GPL-3.0-or-later

;; This file is free software: you can redistribute it and/or modify it
;; under the terms of the GNU General Public License as published by the
;; Free Software Foundation, either version 3 of the License, or (at your
;; option) any later version.
;; This file is distributed in the hope that it will be useful, but
;; WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU
;; General Public License for more details.
;; You should have received a copy of the GNU General Public License
;; along with this file.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Exercise the store against private temporary files and a fixed clock.

;;; Code:

(require 'ert)
(require 'omacs-sched-store)

(defconst omacs-sched-store-test--id "5c0d8f8e-3a44-4f6e-9a3b-6f1d2c7b9e10")
(defconst omacs-sched-store-test--time 1795780802)
(defconst omacs-sched-store-test--task
  ":PROPERTIES:
:ID: 5c0d8f8e-3a44-4f6e-9a3b-6f1d2c7b9e10
:ENABLED: yes
:SCHEDULE: manual
:MODEL: fake/example:high
:DIRECTORY: ~/workspace
:MAX_TIME: 20m
:MAX_COST: 1.0001
:END:
#+title: Digest
#+description: A report.

* Prompt
Write the report.

* Notes
Do not send these notes.
")

(defconst omacs-sched-store-test--fixtures
  (expand-file-name "fixtures/" (file-name-directory load-file-name)))

(defmacro omacs-sched-store-test--with-store (&rest body)
  "Evaluate BODY with a private store, state directory and fixed clock."
  (declare (indent 0) (debug t))
  `(let* ((root (make-temp-file "omacs-sched-store-test-" t))
          (omacs-sched-directory (expand-file-name "store/" root))
          (omacs-sched-state-directory (expand-file-name "state/" root))
          (omacs-sched-host "local")
          (omacs-sched-clock-function (lambda () omacs-sched-store-test--time)))
     (unwind-protect
         (progn
           (make-directory omacs-sched-directory)
           (make-directory omacs-sched-state-directory)
           ,@body)
       (delete-directory root t))))

(defun omacs-sched-store-test--put (file text)
  "Write TEXT to FILE as UTF-8, creating its directory when needed."
  (make-directory (file-name-directory file) t)
  (let ((coding-system-for-write 'utf-8-unix))
    (write-region text nil file nil 'silent)))

(defun omacs-sched-store-test--text (file)
  "Return the plain text of FILE."
  (with-temp-buffer
    (let ((coding-system-for-read 'utf-8-unix))
      (insert-file-contents file))
    (buffer-string)))

(defun omacs-sched-store-test--task-text (properties)
  "Insert extra PROPERTIES into the standard definition."
  (string-replace ":END:\n" (concat properties ":END:\n") omacs-sched-store-test--task))

(defun omacs-sched-store-test--problem (text field)
  "Return the first problem prefixed by FIELD in definition TEXT."
  (cl-find-if (lambda (problem) (string-prefix-p (concat field ": ") problem))
              (omacs-sched-task-problems (omacs-sched-store-parse text))))

(defun omacs-sched-store-test--run (started status &optional host slot cost denied)
  "Make a run at STARTED with STATUS, optionally HOST, SLOT, COST and DENIED."
  (let* ((omacs-sched-host (or host omacs-sched-host))
         (header `(("TASK" . ,omacs-sched-store-test--id) ("HOST" . ,omacs-sched-host)
                   ("STARTED" . ,(omacs-sched-store-iso started))
                   ("TRIGGER" . ,(if slot "schedule" "manual"))
                   ("SLOT" . ,(and slot (omacs-sched-store-iso slot)))
                   ("COST" . ,cost) ("DENIED" . ,denied)))
         (run (omacs-sched-store-create-run omacs-sched-store-test--id started header "Digest"))
         (file (plist-get run :file)))
    (unless (equal status "running")
      (omacs-sched-store-replace-run
       file (omacs-sched-store-final-text
             (cons (cons "RUN" (plist-get run :id)) header) "Digest" status nil)))
    run))

(defun omacs-sched-store-test--stored-run-p (run)
  "Return non-nil when the file of RUN still exists."
  (file-exists-p (plist-get run :file)))

(ert-deftest omacs-sched-store-test-definition-prompt-and-metadata ()
  (let* ((prompt "  Preserve this indentation.  \n** Reporting\n#+title: not the title\n:PROPERTIES:\n:ENABLED: no\n:END:\n#+begin_src text\n,* escaped\n#+end_src  ")
         (text (string-replace "Write the report." (concat "\n \n" prompt "\n \t")
                               omacs-sched-store-test--task))
         (task (omacs-sched-store-parse text)))
    (should (omacs-sched-store-task-valid-p task))
    (should (equal (omacs-sched-task-prompt task) prompt))
    (should (equal (omacs-sched-task-title task) "Digest"))
    (should (omacs-sched-task-enabled task))
    (should (equal (omacs-sched-task-model task) "fake/example:high"))
    (should (= (omacs-sched-task-max-time task) 1200))
    (should (equal (omacs-sched-task-max-cost task) "1.0001"))))

(ert-deftest omacs-sched-store-test-definition-keywords-before-first-heading ()
  (let ((text omacs-sched-store-test--task))
    (let ((task (omacs-sched-store-parse (string-replace "#+description: A report.\n" "" text))))
      (should (omacs-sched-store-task-valid-p task))
      (should-not (omacs-sched-task-description task)))
    (let* ((keywords "\n# comment\n#+Description: A report.\n#+TITLE: Digest\n#+title: Later\n#+description: Later.")
           (task (omacs-sched-store-parse
                  (string-replace "#+title: Digest\n#+description: A report." keywords text))))
      (should (omacs-sched-store-task-valid-p task))
      (should (equal (omacs-sched-task-title task) "Digest"))
      (should (equal (omacs-sched-task-description task) "A report.")))
    (let ((missing-title (string-replace "#+title: Digest\n" "" text)))
      (should (omacs-sched-store-test--problem missing-title "Title"))
      (let ((task (omacs-sched-store-parse
                   (string-replace "* Prompt\n" "* Prompt\n#+title: Forged\n" missing-title))))
        (should-not (omacs-sched-store-task-valid-p task))
        (should-not (omacs-sched-task-title task))
        (should (string-prefix-p "Title: " (car (omacs-sched-task-problems task))))))))

(ert-deftest omacs-sched-store-test-captured-model-selectors ()
  (let* ((file (expand-file-name "sched-models.json" omacs-sched-store-test--fixtures))
         (models (gethash "models" (json-parse-string (omacs-sched-store-test--text file)
                                                     :array-type 'list))))
    (should models)
    (dolist (model models)
      (let ((selector (gethash "selector" model)))
        (should (omacs-sched-store-model-value-p selector))
        (should (omacs-sched-store-model-value-p (concat selector ":high"))))))
  (dolist (selector '("qwen" "a/b c" "" "a/" "a/b\0c" "a/b\tc" "a/b\nc"))
    (should-not (omacs-sched-store-model-value-p selector))))

(ert-deftest omacs-sched-store-test-definition-drawer-bound-and-syntax ()
  (dolist (text (list (concat "\n" omacs-sched-store-test--task)
                      (concat "\ufeff" omacs-sched-store-test--task)
                      (string-replace ":END:" ":END: bad" omacs-sched-store-test--task)
                      (string-replace ":END:" "broken\n:END:" omacs-sched-store-test--task)
                      (omacs-sched-store-test--task-text (concat ":TOOLS: " (make-string 1000 ?界) "\n"))))
    (should (omacs-sched-store-test--problem text "File")))
  (should (omacs-sched-store-test--problem (omacs-sched-store-test--task-text ":enabled: no\n")
                                          "ENABLED"))
  (should (omacs-sched-store-test--problem (omacs-sched-store-test--task-text ":SCHEDULED: today\n")
                                          "SCHEDULED")))

(ert-deftest omacs-sched-store-test-definition-field-validation ()
  (dolist (case '((":ID: 5c0d8f8e-3a44-4f6e-9a3b-6f1d2c7b9e10" ":ID: bad" "ID")
                  (":ENABLED: yes\n" "" "ENABLED")
                  (":ENABLED: yes" ":ENABLED: maybe" "ENABLED")
                  (":SCHEDULE: manual" ":SCHEDULE: cron 61 * * * *" "SCHEDULE")
                  (":DIRECTORY: ~/workspace" ":DIRECTORY: workspace" "DIRECTORY")
                  (":MAX_TIME: 20m" ":MAX_TIME: 1441m" "MAX_TIME")
                  (":MAX_COST: 1.0001" ":MAX_COST: 1.00001" "MAX_COST")
                  (":MODEL: fake/example:high\n" "" "MODEL")
                  (":MODEL: fake/example:high" ":MODEL: qwen" "MODEL")
                  ("#+title: Digest" "#+title:" "Title")
                  ("Write the report." " \t" "Prompt")
                  ("* Prompt" "* Notes" "Prompt")
                  ("* Notes" "* Prompt" "Prompt")
                  ("Write the report." "#+begin_src text\n* Not a note\n#+end_src" "Prompt")))
    (pcase-let ((`(,old ,new ,field) case))
      (should (omacs-sched-store-test--problem
               (string-replace old new omacs-sched-store-test--task) field))))
  (dolist (case '(("ZONE" . "Not/AZone") ("APPROVAL" . "always-ask-cached") ("CATCH_UP" . "all")
                  ("OVERLAP" . "queue-one") ("HOST" . "local ../other") ("KEEP" . "-1")
                  ("MODEL_DEFAULT" . "fake/example") ("MODEL_TASK" . "qwen")
                  ("ARGS" . "--config --auto-approve") ("ARGS" . "--max-time 10h")
                  ("ARGS" . "--config 'unterminated") ("ARGS" . "--no-tools; --no-lsp")))
    (should (omacs-sched-store-test--problem
             (omacs-sched-store-test--task-text (format ":%s: %s\n" (car case) (cdr case)))
             (car case))))
  (let ((task (omacs-sched-store-parse
               (omacs-sched-store-test--task-text
                ":ARGS: --config './file with spaces' --no-tools @\"one file\" --warn-cost 0.50\n:HOST: local remote\n"))))
    (should (omacs-sched-store-task-valid-p task))
    (should (equal (omacs-sched-task-args task)
                   '("--config" "./file with spaces" "--no-tools" "@one file" "--warn-cost" "0.50")))
    (let ((omacs-sched-host "another")) (should-not (omacs-sched-store-host-allowed-p task)))))

(ert-deftest omacs-sched-store-test-preset-merge-and-warnings ()
  (omacs-sched-store-test--with-store
    (let ((preset (expand-file-name "presets/night-cheap.org" omacs-sched-directory)))
      (omacs-sched-store-test--put
       preset ":PROPERTIES:\n:MODEL: fake/preset\n:MODEL_SMOL: fake/cheap\n:MODEL_REVIEW_AGENT: @unknown\n:END:\n:MODEL_TASK: after-drawer\n")
      (omacs-sched-store-test--put
       (expand-file-name "presets/default.org" omacs-sched-directory)
       ":PROPERTIES:\n:MODEL: fake/reserved\n:END:\n")
      (let* ((source (omacs-sched-store-test--task-text
                      ":PRESET: night-cheap\n:MODEL_SMOL: @slow\n:MODEL_TASK: fake/worker:off\n"))
             (task (omacs-sched-store-parse source))
             (inherited (omacs-sched-store-parse (string-replace ":MODEL: fake/example:high\n" "" source))))
        (should (omacs-sched-store-task-valid-p task))
        (should (equal (omacs-sched-task-main-model task) "fake/example:high"))
        (should (omacs-sched-store-task-valid-p inherited))
        (should (equal (omacs-sched-task-main-model inherited) "fake/preset"))
        (should (equal (omacs-sched-task-roles task)
                       '(("review-agent" . "@unknown") ("smol" . "@slow") ("task" . "fake/worker:off"))))
        (should-not (cl-find-if (lambda (warning) (string-prefix-p "MODEL:" warning))
                                (omacs-sched-store-task-warnings task)))
        (should (cl-some (lambda (warning) (string-search "unknown role unknown" warning))
                         (omacs-sched-store-task-warnings task '("review-agent")))))
      (should (= 2 (length (omacs-sched-store-preset-files))))
      (should-not (plist-get (omacs-sched-store-read-preset "default") :model))
      (dolist (name '("Missing" "missing" "../night-cheap"))
        (should (omacs-sched-store-test--problem
                 (omacs-sched-store-test--task-text (format ":PRESET: %s\n" name)) "PRESET")))
      (dolist (definition '(":MODEL: qwen\n" ":MODEL_DEFAULT: fake/example\n" ":MAX_COST: 0.2\n"))
        (omacs-sched-store-test--put preset (concat ":PROPERTIES:\n" definition ":END:\n"))
        (should (omacs-sched-store-test--problem
                 (omacs-sched-store-test--task-text ":PRESET: night-cheap\n") "PRESET"))))))

(ert-deftest omacs-sched-store-test-template-and-other-warnings ()
  (omacs-sched-store-test--with-store
    (let* ((text (omacs-sched-store-template
                  (list :id omacs-sched-store-test--id :title "A report" :model "fake/worker"
                        :directory (expand-file-name "missing" omacs-sched-directory))))
           (task (omacs-sched-store-parse (string-replace "* Prompt\n" "* Prompt\nWrite it.\n" text)))
           (past (omacs-sched-store-parse
                  (string-replace "* Prompt\n" "* Prompt\n/command\n"
                                  (string-replace ":SCHEDULE: manual" ":SCHEDULE: once 2000-01-01 09:00" text)))))
      (should (omacs-sched-store-task-valid-p task))
      (should-not (omacs-sched-task-enabled task))
      (should (equal (omacs-sched-task-hosts task) '("local")))
      (should (omacs-sched-store-task-valid-p past))
      (should (equal (mapcar (lambda (warning) (car (split-string warning ":")))
                             (omacs-sched-store-task-warnings past))
                     '("DIRECTORY" "SCHEDULE" "Prompt"))))))

(ert-deftest omacs-sched-store-test-discovery-and-duplicate-id ()
  (omacs-sched-store-test--with-store
    (dolist (name '("z.org" "a.draft.org" "#z.org#" ".#z.org" "z.org~" "z.org.tmp"
                    "z.sync-conflict-clock.org" "subdir/hidden.org"))
      (omacs-sched-store-test--put (expand-file-name name omacs-sched-directory) omacs-sched-store-test--task))
    (should (equal (mapcar #'file-name-nondirectory (omacs-sched-store-task-files)) '("a.draft.org" "z.org")))
    (should (= (length (omacs-sched-store-conflict-copies)) 1))
    (let ((tasks (omacs-sched-store-tasks)))
      (should (= (length tasks) 2))
      (dolist (task tasks)
        (should (string-prefix-p "ID: duplicate" (car (omacs-sched-task-problems task))))
        (should (floatp (omacs-sched-task-mtime task)))))))

(ert-deftest omacs-sched-store-test-screen-and-example-round-trip ()
  (let* ((clean (omacs-sched-store-test--text
                 (expand-file-name "sched-screen-clean.org" omacs-sched-store-test--fixtures)))
         (hostile (omacs-sched-store-test--text
                   (expand-file-name "sched-screen-hostile.org" omacs-sched-store-test--fixtures)))
         (original (concat hostile "\n Local Variables:\n ,#+end_example\n   ,,** heading\n   \n"))
         (example (omacs-sched-store-example-block original)))
    (should-not (omacs-sched-store-screen clean))
    (should (equal (sort (omacs-sched-store-screen original) #'string<)
                   '("drawer" "header-argument" "inline-code" "keyword" "link" "local-variables"
                     "macro" "planning" "unclosed-block")))
    (with-temp-buffer
      (require 'org)
      (insert example)
      (let ((org-inhibit-startup t)) (org-mode))
      (goto-char (point-min))
      (let* ((element (org-element-at-point)) (value (org-element-property :value element)))
        (should (eq (org-element-type element) 'example-block))
        (should (equal (substring value 0 -1) original))))))

(ert-deftest omacs-sched-store-test-screen-greater-block-and-heading-boundary ()
  (should (equal (omacs-sched-store-screen "#+begin_quote\n[[elisp:example]]\n#+end_quote\n") '("link")))
  (should-not (omacs-sched-store-screen "#+begin_example\n[[elisp:example]]\n#+end_example\n"))
  (should (member "unclosed-block"
                  (omacs-sched-store-screen "#+begin_src sh\n* Heading\n#+end_src\n")))
  (should (member "unclosed-block"
                  (omacs-sched-store-screen "#+begin_quote\n#+begin_src sh\n#+end_quote\n#+end_src\n")))
  (should (equal (omacs-sched-store-demote "* Topic\n*** deeper\n * indented\n*bold*\n,* escaped\n#+begin_src text\n* heading\n#+end_src\n")
                 "** Topic\n**** deeper\n * indented\n*bold*\n,* escaped\n#+begin_src text\n** heading\n#+end_src\n")))

(ert-deftest omacs-sched-store-test-run-drawer-order-and-alignment ()
  (omacs-sched-store-test--with-store
    (let* ((id omacs-sched-store-test--id)
           (time omacs-sched-store-test--time)
           (stamp (omacs-sched-store-iso time))
           (start `(("TASK" . ,id) ("TRIGGER" . "schedule") ("SLOT" . ,stamp)
                    ("HOST" . "local") ("PID" . "10") ("BOOT" . "boot")
                    ("STARTED" . ,stamp) ("DIRECTORY" . "/tmp/example")
                    ("MODEL" . "fake/main") ("PRESET" . "night") ("ROLES" . "task=fake/worker")))
           (extras '(("Z_EXTRA" . "first extra") ("A_EXTRA" . "second extra")))
           (run (omacs-sched-store-create-run id time (append (reverse start) extras) "Digest"))
           (file (plist-get run :file))
           (run-id (plist-get run :id))
           (expected-start (append `(("TASK" . ,id) ("RUN" . ,run-id) ("STATUS" . "running"))
                                   (cdr start) extras))
           (final `(("TASK" . ,id) ("RUN" . ,run-id) ("STATUS" . "ok")
                    ("TRIGGER" . "schedule") ("SLOT" . ,stamp)
                    ("HOST" . "local") ("PID" . "10") ("BOOT" . "boot")
                    ("STARTED" . ,stamp) ("ENDED" . ,stamp) ("DURATION" . "0")
                    ("DIRECTORY" . "/tmp/example") ("MODEL" . "fake/main")
                    ("USED_MODEL" . "fake/main") ("PRESET" . "night") ("ROLES" . "task=fake/worker")
                    ("TOKENS" . "5") ("TOKENS_IN" . "2") ("TOKENS_OUT" . "2")
                    ("TOKENS_CACHE_READ" . "0") ("TOKENS_CACHE_WRITE" . "1")
                    ("COST" . "0.1000") ("EXIT" . "0") ("STOP" . "stop") ("ERROR" . "Example")
                    ("TOOL_CALLS" . "1") ("DENIED" . "0") ("SESSION" . "/tmp/example.jsonl")))
           (items `((:kind tool :time ,time :text "bash git log")
                    (:kind message :time ,time :text "#+include: private")))
           (expected-final (append final '(("SCREENED" . "keyword") ("ACTIVITY" . "yes")) extras)))
      (should (equal (omacs-sched-store-read-header file) expected-start))
      (should (string-prefix-p (concat ":PROPERTIES:\n:TASK:        " id "\n:RUN:         " run-id "\n")
                               (omacs-sched-store-test--text file)))
      (omacs-sched-store-replace-run
       file (omacs-sched-store-final-text (append (reverse final) extras) "Digest" "ok" items))
      (should (equal (omacs-sched-store-read-header file) expected-final))
      (let ((text (omacs-sched-store-test--text file)))
        (should (string-search "\n:STATUS:      ok\n:TRIGGER:     schedule\n" text))
        (should (string-search "\n:TOKENS_CACHE_WRITE: 1\n:COST:        0.1000\n" text))))))

(ert-deftest omacs-sched-store-test-final-text-and-run-header ()
  (omacs-sched-store-test--with-store
    (let* ((file (expand-file-name "run.org" omacs-sched-directory))
           (time omacs-sched-store-test--time)
           (items `((:kind message :time ,time :text "Checking.\nMore detail.")
                    (:kind tool :time ,time :text "bash git log")
                    (:kind message :time ,time :text "* Summary\nA result.")))
           (text (omacs-sched-store-final-text nil "Genuine" "ok" items)))
      (omacs-sched-store-test--put file text)
      (let* ((run (omacs-sched-store-read-run file)) (body (plist-get run :body)))
        (should (plist-get run :final))
        (should (equal (omacs-sched-store-header-get (plist-get run :header) "ACTIVITY") "yes"))
        (should (string-prefix-p ":ACTIVITY:\n" body))
        (should (string-search "note: Checking." body))
        (should-not (string-search "More detail." body))
        (should (string-suffix-p ":END:\n\n* Summary\nA result.\n" body))
        (should (string-suffix-p "\n\f\n" text)))
      (let* ((forged ":PROPERTIES:\n:STATUS: ok\n:END:\n#+title: Not genuine\n* Earlier runs\n\f\n")
             (run (omacs-sched-store-test--run time "running")))
        (setq file (plist-get run :file))
        (omacs-sched-store-append-run file forged)
        (should (equal (omacs-sched-store-header-get (omacs-sched-store-read-header file) "STATUS") "running"))
        (let ((snapshot (omacs-sched-store-read-run file)))
          (should (equal (plist-get snapshot :title) "Digest"))
          (should (equal (plist-get snapshot :body) forged))
          (should-not (plist-get snapshot :final))))
      (let ((header `(("HOST" . "local") ("ERROR" . ,(make-string 2300 ?x))
                      ("ROLES" . ,(make-string 2000 ?界)) ("SESSION" . "/tmp/example.jsonl"))))
        (omacs-sched-store-test--put file (omacs-sched-store-final-text header "Digest" "timeout" items))
        (let* ((run (omacs-sched-store-read-run file)) (props (plist-get run :header)))
          (should-not (assoc "ERROR" props))
          (should-not (assoc "ROLES" props))
          (should (assoc "SESSION" props))
          (should-not (assoc "ACTIVITY" props))
          (should (equal (plist-get run :body)
                         (format "Checking.\nMore detail.\n\n- [%s] bash git log\n* Summary\nA result.\n\n"
                                 (format-time-string "%H:%M:%S" time)))))))))

(ert-deftest omacs-sched-store-test-final-text-screens-trail-and-messages ()
  (omacs-sched-store-test--with-store
    (let ((file (expand-file-name "run.org" omacs-sched-directory))
          (time omacs-sched-store-test--time))
      (dolist (status '("ok" "failed"))
        (let* ((items `((:kind message :time ,time :text "#+include: private\nanother line")
                        (:kind tool :time ,time :text "elisp:example")
                        (:kind message :time ,time :text "#+todo: Surprise\n")))
               (text (omacs-sched-store-final-text nil "Genuine" status items)))
          (omacs-sched-store-test--put file text)
          (let* ((run (omacs-sched-store-read-run file)) (body (plist-get run :body)))
            (should (equal (omacs-sched-store-header-get (plist-get run :header) "SCREENED") "keyword link"))
            (should (string-search "(screened)" body))
            (should (string-search ",#+todo: Surprise" body))
            (if (equal status "ok")
                (should-not (string-search "another line" body))
              (should (string-search ",#+include: private\nanother line" body)))
            (should (string-suffix-p "\n\f\n" text))))))))

(ert-deftest omacs-sched-store-test-exclusive-run-and-torn-append-reconciliation ()
  (omacs-sched-store-test--with-store
    (let* ((time omacs-sched-store-test--time)
           (first (omacs-sched-store-test--run time "running" nil time))
           (file (plist-get first :file))
           (body "A good emoji: 🙂; partial: ") last)
      (omacs-sched-store-append-run file body)
      (let ((coding-system-for-write 'no-conversion))
        (write-region (unibyte-string #xf0 #x9f) nil file t 'silent))
      (dotimes (_ 10) (setq last (omacs-sched-store-test--run time "ok")))
      (should (file-exists-p file))
      (should (equal (plist-get last :id) (concat (plist-get first :id) "-11")))
      (should (equal (plist-get (car (omacs-sched-store-runs omacs-sched-store-test--id)) :id)
                     (plist-get last :id)))
      (should (omacs-sched-store-close-left-run file))
      (let* ((run (omacs-sched-store-read-run file)) (header (plist-get run :header)))
        (should (equal (plist-get run :body) (concat body "\n")))
        (should (equal (omacs-sched-store-header-get header "STATUS") "interrupted"))
        (should-not (assoc "ENDED" header))
        (should (string-suffix-p "\n\f\n" (omacs-sched-store-test--text file)))
        (should (omacs-sched-store-slot-taken-p omacs-sched-store-test--id time))))))

(ert-deftest omacs-sched-store-test-ignore-conflicting-and-mismatched-runs ()
  (omacs-sched-store-test--with-store
    (let* ((time omacs-sched-store-test--time)
           (id omacs-sched-store-test--id)
           (run (omacs-sched-store-test--run time "ok" nil nil "0.2500"))
           (file (plist-get run :file))
           (stem (file-name-sans-extension file))
           (conflict (concat stem ".sync-conflict-20261127-101500-X.org"))
           (mismatch (concat stem "-2.org")))
      (copy-file file conflict)
      (copy-file file mismatch)
      (should (= (omacs-sched-store-day-cost) 0.25))
      (should (equal (mapcar (lambda (record) (plist-get record :id)) (omacs-sched-store-runs id))
                     (list (plist-get run :id))))
      (should (= (omacs-sched-store-purge id) 1))
      (should (file-exists-p conflict))
      (should (file-exists-p mismatch)))))

(ert-deftest omacs-sched-store-test-run-header-byte-bound ()
  (omacs-sched-store-test--with-store
    (let ((file (expand-file-name "bounded.org" omacs-sched-directory))
          (prefix ":PROPERTIES:\n:STATUS: running\n:LARGE: ")
          (suffix "\n:END:\n"))
      (let* ((size (- 2048 (length prefix) (length suffix)))
             (text (concat prefix (make-string size ?x) suffix)))
        (omacs-sched-store-test--put file (concat text "\n" (make-string 8192 ?界)))
        (should (equal (omacs-sched-store-header-get (omacs-sched-store-read-header file) "STATUS") "running"))
        (omacs-sched-store-test--put file (concat prefix (make-string (/ size 2) ?界) suffix))
        (should-not (omacs-sched-store-read-header file))))))

(defun omacs-sched-store-test--heartbeat (&rest entries)
  "Return valid heartbeat data updated by ENTRIES."
  (let ((heartbeat (list :version 1 :host "local" :pid 10 :boot "this-boot" :started 1.0
                         :tick omacs-sched-store-test--time :socket "/tmp/private/socket"
                         :store omacs-sched-directory :store-found t :running nil :queue nil
                         :kept nil :dropped nil :budget-left nil)))
    (while entries (setq heartbeat (plist-put heartbeat (pop entries) (pop entries))))
    heartbeat))

(ert-deftest omacs-sched-store-test-heartbeat-read-write-and-status ()
  (omacs-sched-store-test--with-store
    (let ((heartbeat (omacs-sched-store-test--heartbeat))
          (now omacs-sched-store-test--time))
      (cl-letf (((symbol-function 'omacs-sched-store-boot-id) (lambda () "this-boot"))
                ((symbol-function 'process-attributes) (lambda (pid) (when (= pid 10) '((state . "S"))))))
        (omacs-sched-store-write-heartbeat heartbeat)
        (should (equal (omacs-sched-store-read-heartbeat) heartbeat))
        (should (eq (omacs-sched-store-heartbeat-status (omacs-sched-store-read-heartbeat)) 'up))
        (should (eq (omacs-sched-store-heartbeat-status (omacs-sched-store-test--heartbeat :pid 11)) 'down))
        (should (eq (omacs-sched-store-heartbeat-status (omacs-sched-store-test--heartbeat :boot "previous")) 'down))
        (dolist (tick (list (- now 151) (+ now 1)))
          (should (eq (omacs-sched-store-heartbeat-status (omacs-sched-store-test--heartbeat :tick tick)) 'stalled)))
        (should (eq (omacs-sched-store-heartbeat-status (omacs-sched-store-test--heartbeat :tick (- now 150))) 'up)))
      (dolist (text (list "(:version 1 . bad)" "#1=(:version 1 . #1#)" "#.(error \"bad\")"
                         (concat (prin1-to-string heartbeat) " t")))
        (omacs-sched-store-test--put (omacs-sched-store-heartbeat-file) text)
        (should-not (omacs-sched-store-read-heartbeat))))))

(ert-deftest omacs-sched-store-test-first-heartbeat-read ()
  "Read a heartbeat before any other code loads cl-extra."
  (omacs-sched-store-test--with-store
    (let* ((heartbeat (omacs-sched-store-test--heartbeat))
           (package-directory (file-name-directory (locate-library "omacs-sched-store")))
           (emacs (expand-file-name invocation-name invocation-directory))
           (check `(progn
                     (when (featurep 'cl-extra)
                       (error "Expected cl-extra to be unloaded"))
                     (setq omacs-sched-state-directory ,omacs-sched-state-directory)
                     (let ((actual (omacs-sched-store-read-heartbeat)))
                       (unless (equal actual ',heartbeat)
                         (error "Unexpected heartbeat: %S" actual)))
                     (unless (eql (cl-some #'identity '(1)) 1)
                       (error "Expected cl-some to return 1")))))
      (omacs-sched-store-write-heartbeat heartbeat)
      (with-temp-buffer
        (let ((status (call-process emacs nil '(t t) nil "-Q" "--batch"
                                    "--init-directory" root "-L" package-directory
                                    "-l" "omacs-sched-store" "--eval" (prin1-to-string check))))
          (ert-info ((buffer-string))
            (should (eql status 0))))))))

(ert-deftest omacs-sched-store-test-rows-and-precedence ()
  (omacs-sched-store-test--with-store
    (let* ((task (omacs-sched-store-parse omacs-sched-store-test--task))
           (invalid (omacs-sched-store-parse (omacs-sched-store-test--task-text ":SCHEDULED: now\n")))
           (disabled (omacs-sched-store-parse
                      (string-replace ":SCHEDULE: manual" ":SCHEDULE: cron 0 7 * * *"
                                      (string-replace ":ENABLED: yes" ":ENABLED: no" omacs-sched-store-test--task))))
           (scheduled (omacs-sched-store-parse
                       (string-replace ":SCHEDULE: manual" ":SCHEDULE: cron 0 7 * * *"
                                       omacs-sched-store-test--task)))
           (time omacs-sched-store-test--time)
           (id omacs-sched-store-test--id)
           (omacs-sched-suspend-after 2))
      (cl-labels ((status (task &optional heartbeat) (plist-get (omacs-sched-store-row task heartbeat) :status)))
        (should (eq (status task) 'new))
        (should (eq (status invalid) 'invalid))
        (should (eq (status disabled) 'disabled))
        (should (eq (plist-get (omacs-sched-store-row task nil) :next) 'manual))
        (should-not (plist-get (omacs-sched-store-row disabled nil) :next))
        (should (integerp (plist-get (omacs-sched-store-row scheduled nil) :next)))
        (dolist (outcome '(ok denied failed timeout budget aborted interrupted))
          (cl-incf time)
          (omacs-sched-store-test--run time (if (eq outcome 'denied) "ok" (symbol-name outcome))
                                      nil nil nil (when (eq outcome 'denied) "1"))
          (should (eq (status task) outcome)))
        (omacs-sched-store-test--run (cl-incf time) "failed" nil time)
        (omacs-sched-store-test--run (cl-incf time) "budget" nil time)
        (should (eq (status disabled) 'suspended))
        ;; The daemon drops the slots of a suspended task, so the row promises none.
        (should (eq (status scheduled) 'suspended))
        (should-not (plist-get (omacs-sched-store-row scheduled nil) :next))
        (let* ((active (omacs-sched-store-test--run (cl-incf time) "running"))
               (live (omacs-sched-store-test--heartbeat :running (list (cons id (plist-get active :id)))))
               (queue (omacs-sched-store-test--heartbeat :queue (list id))))
          (cl-letf (((symbol-function 'omacs-sched-store-boot-id) (lambda () "this-boot"))
                    ((symbol-function 'process-attributes) (lambda (_) '((state . "S")))))
            (should (eq (status invalid queue) 'queued))
            (should (eq (status invalid live) 'running))
            (should (eq (status task (plist-put (copy-sequence live) :tick 0)) 'suspended))
            (let ((row (omacs-sched-store-row task live)))
              (should (= (plist-get row :since) time))
              (should (equal (omacs-sched-store-header-get (plist-get (plist-get row :last) :header) "STATUS") "budget"))))
          (let ((omacs-sched-suspend-after nil))
            (should (eq (status task) 'interrupted)))
          (omacs-sched-store-test--run (cl-incf time) "running" "away")
          (should (equal (plist-get (omacs-sched-store-row task nil) :run-host) "away")))))))

(ert-deftest omacs-sched-store-test-guard-history-and-retention ()
  (omacs-sched-store-test--with-store
    (let* ((today (time-convert (encode-time 0 0 12 5 2 2026) 'integer))
           (yesterday (- today 86400))
           (omacs-sched-clock-function (lambda () today))
           (omacs-sched-daily-budget 0.3)
           (omacs-sched-suspend-after 3)
           (id omacs-sched-store-test--id)
           (task (omacs-sched-store-parse (omacs-sched-store-test--task-text ":KEEP: 0\n")))
           (prunable (omacs-sched-store-test--run (- yesterday 5) "failed" nil (- yesterday 6) "2.0000"))
           (last-ok (omacs-sched-store-test--run (- yesterday 4) "ok"))
           (latest (omacs-sched-store-test--run (- yesterday 3) "failed" nil (+ today 40)))
           (day-run (omacs-sched-store-test--run (- today 50) "failed" nil nil "0.1000"))
           (away (omacs-sched-store-test--run (- today 40) "ok" "away" (+ today 41) "7.0000"))
           (guard-one (omacs-sched-store-test--run (- yesterday 2) "failed" nil (- yesterday 3)))
           (guard-two (omacs-sched-store-test--run (- yesterday 1) "timeout" nil (- yesterday 2)))
           (guard-three (omacs-sched-store-test--run (- today 10) "budget" nil (- today 11) "0.2000"))
           (active (omacs-sched-store-test--run (- today 1) "running")))
      ;; First retain yesterday's two failures needed by suspension, even with KEEP = 0.
      (delete-file (plist-get day-run :file))
      (should (omacs-sched-store-suspended-p task))
      (should (equal (omacs-sched-store-prune task) (list (plist-get prunable :id))))
      (dolist (run (list last-ok latest away guard-one guard-two guard-three active))
        (should (omacs-sched-store-test--stored-run-p run)))
      (should (= (omacs-sched-store-latest-slot id) (+ today 40)))
      (should-not (omacs-sched-store-slot-taken-p id (+ today 41)))
      (setf (omacs-sched-task-mtime task) (- yesterday 2))
      (should-not (omacs-sched-store-suspended-p task))
      (setq day-run (omacs-sched-store-test--run (- today 50) "ok" nil nil "0.1000"))
      (should (= (omacs-sched-store-day-cost) omacs-sched-daily-budget))
      (let ((omacs-sched-suspend-after nil))
        (omacs-sched-store-prune task)
        (should (omacs-sched-store-test--stored-run-p day-run))
        (should (omacs-sched-store-test--stored-run-p guard-three))
        (should-not (omacs-sched-store-test--stored-run-p guard-one))
        (should (= (omacs-sched-store-day-cost) omacs-sched-daily-budget)))
      (should (equal (omacs-sched-store-orphan-run-directories) (list id)))
      (let ((state (omacs-sched-store-run-state-directory id (plist-get active :id)))
            (orphan (omacs-sched-store-run-state-directory id "20261128T100000Z-local")))
        (make-directory state t)
        (make-directory orphan t)
        (should (> (omacs-sched-store-purge id (plist-get active :id)) 0))
        (should-not (file-directory-p orphan))
        (should (file-directory-p state))
        (should (omacs-sched-store-test--stored-run-p active))
        (should (= (omacs-sched-store-purge id) 1))
        (should-not (file-directory-p state))
        (should (omacs-sched-store-test--stored-run-p away))
        (should (= (omacs-sched-store-day-cost) 0.0))))))

(provide 'omacs-sched-store-test)
;;; omacs-sched-store-test.el ends here
