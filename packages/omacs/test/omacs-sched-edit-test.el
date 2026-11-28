;;; omacs-sched-edit-test.el --- Scheduled task editor tests  -*- lexical-binding: t; -*-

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

;; Test completion, task editing and the schedule helper against the real store.

;;; Code:

(require 'ert)
(require 'omacs-sched)

(defconst omacs-sched-edit-test--fixtures
  (expand-file-name "fixtures/" (file-name-directory (or load-file-name buffer-file-name)))
  "Directory of the recorded model catalog and user roles.")

(defconst omacs-sched-edit-test--now
  (time-convert (encode-time '(0 0 12 29 11 2026 nil nil t)) 'integer)
  "Fixed test clock: 2026-11-29 at noon UTC.")

(defun omacs-sched-edit-test--fixture (name)
  "Return the text of catalog fixture NAME."
  (with-temp-buffer
    (insert-file-contents (expand-file-name name omacs-sched-edit-test--fixtures))
    (buffer-string)))

(defun omacs-sched-edit-test--catalog ()
  "Return a populated catalog using the two recorded CLI responses."
  (let ((catalog (make-omacs-sched-edit--catalog
                  :models (omacs-sched-edit--parse-models
                           (omacs-sched-edit-test--fixture "sched-models.json"))
                  :roles (omacs-sched-edit--parse-roles
                          (omacs-sched-edit-test--fixture "sched-roles.json")))))
    (omacs-sched-edit--fill-catalog catalog)
    catalog))

(defun omacs-sched-edit-test--matches (input)
  "Return model completions for INPUT in display order."
  (let* ((table #'omacs-sched-edit--model-table)
         (metadata (completion-metadata input table nil))
         (matches (completion-all-completions input table nil (length input))))
    (when matches
      (setcdr (last matches) nil)
      (funcall (completion-metadata-get metadata 'display-sort-function) matches))))

(ert-deftest omacs-sched-edit-test-model-candidates ()
  (let* ((omacs-sched-edit--catalog (omacs-sched-edit-test--catalog))
         (candidates (all-completions "" #'omacs-sched-edit--model-table))
         (metadata (completion-metadata "" #'omacs-sched-edit--model-table nil))
         (annotation (completion-metadata-get metadata 'annotation-function)))
    (should (= (length candidates) 599))
    (should (eq (completion-metadata-get metadata 'category) 'omacs-sched-model))
    (dolist (candidate '("anthropic/claude-opus-5-5" "anthropic/claude-opus-5-5:max"
                         "neuralwatt/qwen3.6-35b-fast" "@slow" "@review-agent"))
      (should (member candidate candidates)))
    (should-not (member "neuralwatt/qwen3.6-35b-fast:high" candidates))
    (should (equal (funcall annotation "anthropic/claude-opus-5-5:high") "  Claude Opus 5.5"))
    (should (equal (funcall annotation "@slow") "  anthropic/claude-opus-5-5:high"))
    (should (member "review-agent" (omacs-sched-edit-known-roles)))))

(ert-deftest omacs-sched-edit-test-model-ranking ()
  (let ((omacs-sched-edit--catalog (omacs-sched-edit-test--catalog))
        (completion-styles '(basic))
        (completion-category-overrides nil))
    (dolist (case '(("opus5hi" "anthropic/claude-opus-5:high" "anthropic/claude-opus-5:xhigh"
                    "anthropic/claude-opus-4-5:high")
                   ("opus55high" "anthropic/claude-opus-5-5:high" "anthropic/claude-opus-5-5:xhigh"
                    "anthropic/claude-opus-4-5-20251101:high")
                   ("kimi" "fireworks/kimi-k3" "fireworks/kimi-k2.5" "fireworks/kimi-k2.6")
                   ("kimipro" "fireworks/kimi-k3.1-pro" "neuralwatt/kimi-k3.1-pro"
                    "fireworks/kimi-k3.1-pro:low")
                   ("qw36fast" "neuralwatt/qwen3.6-35b-fast")
                   ("dsflash" "fireworks/deepseek-v4-flash" "fireworks/deepseek-v4-flash:low"
                    "fireworks/deepseek-v4-flash:max")
                   ("@sl" "@slow" "@smol")))
      (should (equal (seq-take (omacs-sched-edit-test--matches (car case)) 3) (cdr case))))))

(ert-deftest omacs-sched-edit-test-model-completion-positions ()
  (let ((omacs-sched-edit--catalog (omacs-sched-edit-test--catalog)))
    (with-temp-buffer
      (org-mode)
      (omacs-sched-edit-mode 1)
      (insert ":PROPERTIES:\n:MODEL:  opus55high\n:MODEL_REVIEW_AGENT: @sl\n:MODEL_TINY: \n"
              ":SCHEDULE: manual\n:END:\n:MODEL: after\n* Prompt\n:MODEL: inside\n")
      (dolist (case '((":MODEL:  opus55high" . "opus55high")
                     (":MODEL_REVIEW_AGENT: @sl" . "@sl")
                     (":MODEL_TINY: " . "")))
        (goto-char (point-min))
        (search-forward (car case))
        (pcase-let ((`(,beg ,end ,table . ,_) (omacs-sched-edit--model-capf)))
          (should (equal (buffer-substring beg end) (cdr case)))
          (should (eq (completion-metadata-get (completion-metadata "" table nil) 'category)
                      'omacs-sched-model))))
      (dolist (line '(":MODEL" ":SCHEDULE: manual" ":MODEL: after" ":MODEL: inside"))
        (goto-char (point-min))
        (search-forward line)
        (should-not (omacs-sched-edit--model-capf))))))

(defun omacs-sched-edit-test--await-catalog ()
  "Wait for the test catalog processes and their sentinels to finish."
  (let ((deadline (+ (float-time) 5))
        (owned (lambda (process) (string-prefix-p "omacs-sched catalog" (process-name process)))))
    (while (and (cl-some owned (process-list)) (< (float-time) deadline))
      (accept-process-output nil 0.05))
    (should-not (cl-some owned (process-list)))))

(defun omacs-sched-edit-test--install-catalog-stub (program)
  "Write a catalog stub to PROGRAM and set up its fixture environment."
  (setenv "SCHED_MODELS" (expand-file-name "sched-models.json" omacs-sched-edit-test--fixtures))
  (setenv "SCHED_ROLES" (expand-file-name "sched-roles.json" omacs-sched-edit-test--fixtures))
  (setenv "SCHED_MODEL_GATE" nil)
  (setenv "SCHED_MODEL_DELAY" nil)
  (setenv "SCHED_ROLE_DELAY" nil)
  (setenv "SCHED_ROLE_EXIT" "0")
  (with-temp-file program
    (insert "#!/bin/sh\ncase \"$*\" in\n"
            "  'models --json')\n"
            "    waited=0\n"
            "    until [ -z \"$SCHED_MODEL_GATE\" ] || [ -e \"$SCHED_MODEL_GATE\" ]; do\n"
            "      waited=$((waited + 1)); [ \"$waited\" -lt 500 ] || exit 1\n"
            "      sleep 0.01\n"
            "    done\n"
            "    [ -z \"$SCHED_MODEL_DELAY\" ] || sleep \"$SCHED_MODEL_DELAY\"\n"
            "    cat \"$SCHED_MODELS\";;\n"
            "  'config get modelRoles --json')\n"
            "    [ -z \"$SCHED_ROLE_DELAY\" ] || sleep \"$SCHED_ROLE_DELAY\"\n"
            "    cat \"$SCHED_ROLES\"; exit \"$SCHED_ROLE_EXIT\";;\n"
            "  *) exit 1;;\nesac\n"))
  (set-file-modes program #o700))

(ert-deftest omacs-sched-edit-test-background-catalog ()
  (let* ((tmp (make-temp-file "omacs-sched-edit-catalog-" t))
         (program (expand-file-name "omp" tmp))
         (process-environment (copy-sequence process-environment))
         (omacs-sched-omp-program program)
         (omacs-sched-edit--catalog nil))
    (unwind-protect
        (progn
          (omacs-sched-edit-test--install-catalog-stub program)
          (should-not (omacs-sched-edit-test--matches "@sl"))
          (omacs-sched-refresh-models)
          (should-not (omacs-sched-edit-test--matches "@sl"))
          (omacs-sched-edit-test--await-catalog)
          (should (equal (omacs-sched-edit-test--matches "@sl") '("@slow" "@smol")))
          (setenv "SCHED_ROLE_EXIT" "1")
          (omacs-sched-refresh-models)
          (omacs-sched-edit-test--await-catalog)
          (should-not (all-completions "" #'omacs-sched-edit--model-table))
          (should-not (omacs-sched-edit-known-roles)))
      (delete-directory tmp t))))

(ert-deftest omacs-sched-edit-test-schedule-kinds-and-round-trips ()
  (let ((now omacs-sched-edit-test--now))
    (dolist (case '(("manual" manual)
                   ("once 2026-12-01 09:00" once :date "2026-12-01 09:00")
                   ("cron 45 14 * * *" daily :hour 14 :minute 45)
                   ("cron 0 9 * * 1-5" weekly :hour 9 :minute 0 :days (1 2 3 4 5))
                   ("cron 25 8 * * 1,6-7" weekly :hour 8 :minute 25 :days (1 6 7))
                   ("cron 0 9 31 * *" monthly :hour 9 :minute 0 :month-day 31)
                   ("every 2h from 2026-12-01 09:00" interval :count 2 :unit h :date "2026-12-01 09:00")
                   ("every 1mo from 2026-12-31 17:23" interval :count 1 :unit mo :date "2026-12-31 17:23")
                   ("cron */15 * * * *" cron :cron "*/15 * * * *")
                   ("cron 0 9 1 * 1" cron :cron "0 9 1 * 1")))
      (pcase-let* ((`(,line ,kind . ,fields) case)
                   (state (omacs-sched-edit--open-schedule line "UTC" now)))
        (should (eq (omacs-sched-edit--schedule-kind state) kind))
        (while fields
          (let* ((name (substring (symbol-name (pop fields)) 1))
                 (accessor (intern (concat "omacs-sched-edit--schedule-" name))))
            (should (equal (funcall accessor state) (pop fields)))))
        (should (equal (omacs-sched-edit--schedule-line state) line)))))
  (let* ((state (omacs-sched-edit--open-schedule "cron 0 9 1-31 * 1" "UTC" omacs-sched-edit-test--now)))
    ;; A full range still uses cron's OR when the day fields do not start with *.
    (should (eq (omacs-sched-edit--schedule-kind state) 'daily))
    (should (equal (omacs-sched-edit--schedule-line state) "cron 0 9 * * *")))
  (let ((state (omacs-sched-edit--open-schedule "once [2026-12-01 Tue 09:00]" "UTC"
                                                omacs-sched-edit-test--now)))
    (should (equal (omacs-sched-edit--schedule-line state) "once 2026-12-01 09:00"))))

(ert-deftest omacs-sched-edit-test-schedule-unavailable-slots ()
  (let* ((now omacs-sched-edit-test--now)
         (state (omacs-sched-edit--open-schedule "cron 0 9 31 2 *" "UTC" now)))
    (should (eq (omacs-sched-edit--schedule-kind state) 'manual))
    (should (string-match-p "never occurs" (omacs-sched-edit--schedule-note state)))
    (setf (omacs-sched-edit--schedule-kind state) 'cron
          (omacs-sched-edit--schedule-cron state) "0 9 31 2 *")
    (should (string-match-p "never occurs" (cdr (omacs-sched-edit--preview state now))))
    (setf (omacs-sched-edit--schedule-kind state) 'once
          (omacs-sched-edit--schedule-date state) "2026-11-01 12:00")
    (should (string-match-p "no upcoming slots" (cdr (omacs-sched-edit--preview state now))))))

(defmacro omacs-sched-edit-test--with-store (&rest body)
  "Run BODY against an empty temporary store with a fixed clock."
  (declare (indent 0))
  `(let* ((root (make-temp-file "omacs-sched-edit-" t))
          (default-directory (file-name-as-directory root))
          (omacs-sched-directory (expand-file-name "store/" root))
          (omacs-sched-state-directory (expand-file-name "state/" root))
          (omacs-sched-host "test")
          (omacs-sched-default-thinking nil)
          (omacs-sched-default-model "provider/model")
          (omacs-sched-edit--catalog (make-omacs-sched-edit--catalog))
          (omacs-sched-edit--thinking-history nil)
          (omacs-sched-edit--model-history nil)
          (omacs-sched-clock-function (lambda () omacs-sched-edit-test--now))
          (enable-local-variables nil)
          (enable-local-eval nil)
          returned)
     (unwind-protect
         (save-window-excursion
           (cl-letf (((symbol-function 'omacs-sched) (lambda () (setq returned t))))
             ,@body))
       (dolist (buffer (buffer-list))
         (when-let* ((file (buffer-file-name buffer))
                     ((string-prefix-p omacs-sched-directory file)))
           (with-current-buffer buffer (set-buffer-modified-p nil))
           (kill-buffer buffer)))
       (delete-directory root t))))

(defun omacs-sched-edit-test--new (title)
  "Create a task named TITLE accepting the default model."
  (cl-letf (((symbol-function 'read-string) (lambda (&rest _) title))
            ((symbol-function 'completing-read) (lambda (_ _ &rest args) (nth 4 args))))
    (omacs-sched-edit-new)))

(ert-deftest omacs-sched-edit-test-new-task-prefetches-catalog ()
  (omacs-sched-edit-test--with-store
    (let* ((omacs-sched-edit--catalog nil)
           (omacs-sched-omp-program (expand-file-name "omp" root))
           (gate (expand-file-name "respond" root))
           (process-environment (copy-sequence process-environment))
           (model "anthropic/claude-opus-5-5:high"))
      (omacs-sched-edit-test--install-catalog-stub omacs-sched-omp-program)
      (setenv "SCHED_MODEL_GATE" gate)
      (unwind-protect
          (cl-letf (((symbol-function 'read-string)
                     (lambda (&rest _)
                       (should
                        (cl-some (lambda (process)
                                   (and (process-live-p process)
                                        (equal (process-command process)
                                               (list omacs-sched-omp-program "models" "--json"))))
                                 (process-list)))
                       "Prefetched task"))
                    ((symbol-function 'completing-read)
                     (lambda (prompt table &rest _)
                       (should (equal prompt "Model (loading the list…): "))
                       (should-not (all-completions "" table))
                       (write-region "" nil gate nil 'silent)
                       (omacs-sched-edit-test--await-catalog)
                       (should (member model (all-completions model table)))
                       model)))
            (omacs-sched-edit-new)
            (should (equal (omacs-sched-edit--property "MODEL") model)))
        (write-region "" nil gate nil 'silent)
        (omacs-sched-edit-test--await-catalog))
      (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "Another task"))
                ((symbol-function 'completing-read)
                 (lambda (prompt table &rest _)
                   (should (equal prompt "Model: "))
                   (should (member model (all-completions model table)))
                   model)))
        (omacs-sched-edit-new)))))

(defun omacs-sched-edit-test--key (key)
  "Invoke the editing command bound to KEY in the current buffer."
  (call-interactively (key-binding (kbd key))))

(defun omacs-sched-edit-test--type (keys &rest prompts)
  "Type KEYS and require exactly the minibuffer PROMPTS in that order."
  (let ((noninteractive nil)
        (minibuffer-setup-hook
         (cons (lambda ()
                 (should (equal (minibuffer-prompt) (pop prompts)))
                 (should (equal (minibuffer-contents-no-properties) "")))
               minibuffer-setup-hook)))
    (execute-kbd-macro keys)
    (should-not prompts)))

(defun omacs-sched-edit-test--create (title model &optional thinking-keys loading)
  "Type c, TITLE and MODEL, then THINKING-KEYS, expecting LOADING if non-nil."
  (let ((list-buffer (generate-new-buffer " *omacs-sched-edit-test list*")))
    (unwind-protect
        (progn
          (switch-to-buffer list-buffer)
          ;; Unlike `omacs-sched', the mode alone does not install file watches.
          (omacs-sched-mode)
          (apply #'omacs-sched-edit-test--type
                 (vconcat "c" title "\r" model "\r" thinking-keys)
                 "Task title: " (if loading "Model (loading the list…): " "Model: ")
                 (when thinking-keys (list "Thinking level: ")))
          (should omacs-sched-edit-mode))
      (kill-buffer list-buffer))))

(defmacro omacs-sched-edit-test--with-delayed-catalog (delay &rest body)
  "Run BODY with a catalog stub pausing for DELAY seconds after GATE opens."
  (declare (indent 1))
  `(omacs-sched-edit-test--with-store
     (let ((omacs-sched-edit--catalog nil)
           (omacs-sched-omp-program (expand-file-name "omp" root))
           (process-environment (copy-sequence process-environment))
           (gate (expand-file-name "respond" root)))
       (omacs-sched-edit-test--install-catalog-stub omacs-sched-omp-program)
       (setenv "SCHED_MODEL_GATE" gate)
       (setenv "SCHED_MODEL_DELAY" ,delay)
       (unwind-protect
           (progn ,@body)
         (unless (file-exists-p gate)
           (write-region "" nil gate nil 'silent))
         (omacs-sched-edit-test--await-catalog)))))

(defmacro omacs-sched-edit-test--echo-log (&rest body)
  "Run BODY and return the messages it logged."
  (declare (indent 0))
  `(let ((message-log-max t)
         (text-quoting-style 'straight)
         (start (with-current-buffer (messages-buffer) (point-max))))
     ,@body
     (with-current-buffer (messages-buffer)
       (buffer-substring-no-properties start (point-max)))))

(ert-deftest omacs-sched-edit-test-new-thinking-waits-for-models ()
  (omacs-sched-edit-test--with-delayed-catalog "0.3"
    (let ((model "openai-codex/gpt-6.2-sol"))
      (let ((messages
             (omacs-sched-edit-test--echo-log
               (let ((minibuffer-setup-hook
                      (cons (lambda ()
                              (when (equal (minibuffer-prompt) "Model (loading the list…): ")
                                (write-region "" nil gate nil 'silent)))
                            minibuffer-setup-hook)))
                 (omacs-sched-edit-test--create "Fast task" model "high\r" t)))))
        (should (string-search "Waiting for omp's model list…" messages))
        (should (equal (omacs-sched-edit--property "MODEL") (concat model ":high"))))
      (let ((messages
             (omacs-sched-edit-test--echo-log
               (omacs-sched-edit-test--create "Catalog ready" model "low\r"))))
        (should-not (string-search "Waiting for omp's model list…" messages))
        (should (equal (omacs-sched-edit--property "MODEL") (concat model ":low")))))))

(ert-deftest omacs-sched-edit-test-new-thinking-continues-after-catalog-timeout ()
  (omacs-sched-edit-test--with-delayed-catalog nil
    (let* ((omacs-sched-catalog-wait 0.2)
           (model "openai-codex/gpt-6.2-sol")
           (start (float-time))
           (messages
            (omacs-sched-edit-test--echo-log
              (omacs-sched-edit-test--create "Catalog unavailable" model nil t))))
      (should (< (- (float-time) start) 2))
      (should (string-search "Waiting for omp's model list…" messages))
      (should (string-search "omp's model list is not available; no thinking level was asked"
                             messages))
      (should (equal (omacs-sched-edit--property "MODEL") model)))))

(ert-deftest omacs-sched-edit-test-new-thinking-does-not-wait-for-roles ()
  (omacs-sched-edit-test--with-delayed-catalog nil
    (setenv "SCHED_ROLE_DELAY" "2")
    (write-region "" nil gate nil 'silent)
    (let* ((omacs-sched-catalog-wait 1)
           (model "openai-codex/gpt-6.2-sol")
           (start (float-time))
           (messages
            (omacs-sched-edit-test--echo-log
              (omacs-sched-edit-test--create "Roles still loading" model "high\r" t))))
      (should (< (- (float-time) start) omacs-sched-catalog-wait))
      (should-not (string-search "omp's model list is not available; no thinking level was asked"
                                 messages))
      (should (equal (omacs-sched-edit--property "MODEL") (concat model ":high"))))))

(ert-deftest omacs-sched-edit-test-set-thinking-waits-for-models ()
  (omacs-sched-edit-test--with-delayed-catalog "0.3"
    (let ((model "openai-codex/gpt-6.2-sol")
          (file (expand-file-name "thinking.org" omacs-sched-directory)))
      (make-directory omacs-sched-directory)
      (omacs-sched-edit--visit file)
      (insert ":PROPERTIES:\n:MODEL: " model ":low\n:END:\n* Prompt\n")
      (write-region "" nil gate nil 'silent)
      (let ((messages
             (omacs-sched-edit-test--echo-log
               (omacs-sched-edit-test--type (vconcat (kbd "C-c C-t") "high\r") "Thinking level: "))))
        (should (string-search "Waiting for omp's model list…" messages))
        (should (equal (omacs-sched-edit--property "MODEL") (concat model ":high")))))))

(ert-deftest omacs-sched-edit-test-new-thinking-asks-and-remembers ()
  (omacs-sched-edit-test--with-store
    (let ((omacs-sched-edit--catalog (omacs-sched-edit-test--catalog))
          (omacs-sched-default-model nil)
          (model "openai-codex/gpt-6.2-sol"))
      (omacs-sched-edit-test--create
       "Explicit level" model (vconcat "unsupported\r" (kbd "C-a C-k") "high\r"))
      (should (equal (omacs-sched-edit--property "MODEL") (concat model ":high")))
      (omacs-sched-edit-test--create "Use previous model and level" "" "\r")
      (should (equal (omacs-sched-edit--property "MODEL") (concat model ":high")))
      (omacs-sched-edit-test--create "Omp chooses" model "default\r")
      (should (equal (omacs-sched-edit--property "MODEL") model)))))

(ert-deftest omacs-sched-edit-test-new-thinking-offered-answer ()
  (omacs-sched-edit-test--with-store
    (let ((omacs-sched-edit--catalog (omacs-sched-edit-test--catalog))
          (model "openai-codex/gpt-6.2-sol"))
      (dolist (case '((nil nil "")
                      ("medium" ("high") ":medium")
                      ("minimal" ("minimal" "xhigh") ":xhigh")
                      ("minimal" ("minimal") "")
                      (nil ("high") ":high")))
        (pcase-let* ((`(,omacs-sched-default-thinking ,omacs-sched-edit--thinking-history ,suffix)
                       case))
          (omacs-sched-edit-test--create "Use offered level" model "\r")
          (should (equal (omacs-sched-edit--property "MODEL") (concat model suffix))))))))

(ert-deftest omacs-sched-edit-test-new-thinking-not-asked ()
  (omacs-sched-edit-test--with-store
    (let ((omacs-sched-edit--catalog (omacs-sched-edit-test--catalog)))
      (dolist (model '("openai-codex/gpt-6.2-sol:high" "@smol" "other/model"
                       "neuralwatt/qwen3.6-35b-fast" "synthetic/infinite:small:vision:high"))
        (omacs-sched-edit-test--create "Keep model as typed" model)
        (should (equal (omacs-sched-edit--property "MODEL") model))))))

(ert-deftest omacs-sched-edit-test-new-thinking-literal-colons ()
  (omacs-sched-edit-test--with-store
    (let ((omacs-sched-edit--catalog (omacs-sched-edit-test--catalog))
          (model "synthetic/infinite:small:vision"))
      (omacs-sched-edit-test--create "Model selector has colons" model "xhigh\r")
      (should (equal (omacs-sched-edit--property "MODEL") (concat model ":xhigh"))))))

(ert-deftest omacs-sched-edit-test-set-thinking-model ()
  (omacs-sched-edit-test--with-store
    (let* ((omacs-sched-edit--catalog (omacs-sched-edit-test--catalog))
           (omacs-sched-default-thinking "max")
           (omacs-sched-edit--thinking-history '("medium"))
           (model "openai-codex/gpt-6.2-sol")
           (before (concat ":PROPERTIES:\n:model:\t" model ":low  \t\n"
                           ":END:\n* Prompt\n:MODEL_SMOL: some/other-model\n"))
           (file (expand-file-name "thinking.org" omacs-sched-directory))
           echo)
      (make-directory omacs-sched-directory)
      (omacs-sched-edit--visit file)
      (insert before)
      (goto-char (point-min))
      (search-forward ":model:")
      (let ((minibuffer-setup-hook
             (cons (lambda ()
                     (let* ((table minibuffer-completion-table)
                            (metadata (completion-metadata "" table nil))
                            (annotation (completion-metadata-get metadata 'annotation-function))
                            (candidates (all-completions "" table)))
                       (should (eq (completion-metadata-get metadata 'category) 'omacs-thinking))
                       (dolist (sorter '(display-sort-function cycle-sort-function))
                         (should (equal (funcall (completion-metadata-get metadata sorter)
                                                 (copy-sequence candidates))
                                        '("default" "low" "medium" "high" "xhigh" "max"))))
                       (should (equal (funcall annotation "default") "  omp's own setting"))
                       (should (equal (funcall annotation "low") "  Current"))))
                   minibuffer-setup-hook)))
        (omacs-sched-edit-test--type (kbd "C-c C-t RET") "Thinking level: "))
      (should (equal (buffer-string) before))
      (cl-letf (((symbol-function 'message)
                 (lambda (format &rest args)
                   (when format (setq echo (apply #'format format args))))))
        (omacs-sched-edit-test--type (vconcat (kbd "C-c C-t") "high\r") "Thinking level: "))
      (should (equal echo (concat "MODEL: " model ":high")))
      (should (equal (buffer-string) (string-replace ":low  " ":high  " before)))
      ;; A model-like line in the prompt is not part of the drawer.
      (goto-char (point-max))
      (forward-line -1)
      (omacs-sched-edit-test--type (vconcat (kbd "C-c C-t") "default\r") "Thinking level: ")
      (should (equal (buffer-string) (string-replace ":low  " "  " before)))
      (should-not (file-exists-p file)))))

(ert-deftest omacs-sched-edit-test-set-thinking-role-in-preset ()
  (omacs-sched-edit-test--with-store
    (let* ((omacs-sched-edit--catalog (omacs-sched-edit-test--catalog))
           (presets (expand-file-name "presets/" omacs-sched-directory))
           (file (expand-file-name "night.org" presets))
           (before (concat ":PROPERTIES:\n:MODEL: openai-codex/gpt-6.2-sol:high\n"
                           ":MODEL_SMOL:  synthetic/infinite:small:vision:obsolete  \n"
                           ":END:\n#+title: Night\n")))
      (make-directory presets t)
      (omacs-sched-edit--visit file)
      (insert before)
      (goto-char (point-min))
      (search-forward ":MODEL_SMOL:")
      (omacs-sched-edit-test--type (kbd "C-c C-t RET") "Thinking level: ")
      (should (equal (buffer-string) (string-replace ":obsolete  " "  " before)))
      (omacs-sched-edit-test--type (vconcat (kbd "C-c C-t") "low\r") "Thinking level: ")
      (should (equal (buffer-string) (string-replace ":obsolete  " ":low  " before)))
      (should-not (file-exists-p file)))))

(ert-deftest omacs-sched-edit-test-set-thinking-refusals ()
  (let ((catalog (omacs-sched-edit-test--catalog))
        (omacs-sched-catalog-wait 0)
        (text-quoting-style 'straight))
    (dolist (case '(("" ready "MODEL: no such property in the first drawer")
                    (":MODEL: @smol\n" ready
                     "MODEL: thinking level belongs to the role's model")
                    (":MODEL: openai-codex/gpt-6.2-sol\n" pending
                     "MODEL: no model catalog; run M-x omacs-sched-refresh-models")
                    (":MODEL: openai-codex/gpt-6.2-sol\n" empty
                     "MODEL: no model catalog; run M-x omacs-sched-refresh-models")
                    (":MODEL: other/model\n" ready
                     "MODEL: model is not in the catalog: other/model")
                    (":MODEL: neuralwatt/qwen3.6-35b-fast\n" ready
                     "MODEL: model has no thinking levels: neuralwatt/qwen3.6-35b-fast")))
      (pcase-let* ((`(,line ,status ,reason) case)
                   (omacs-sched-edit--catalog
                    (pcase status
                      ('ready catalog)
                      ('pending (make-omacs-sched-edit--catalog :pending 2))
                      ('empty (make-omacs-sched-edit--catalog
                               :models (omacs-sched-edit--parse-models "{\"models\":[]}")))))
                   (before (concat ":PROPERTIES:\n" line ":END:\n* Prompt\n")))
        (with-temp-buffer
          (org-mode)
          (omacs-sched-edit-mode 1)
          (insert before)
          (cl-letf (((symbol-function 'completing-read)
                     (lambda (&rest _) (ert-fail "Unexpected thinking level question"))))
            (let ((err (should-error (omacs-sched-edit-test--key "C-c C-t") :type 'user-error)))
              (should (equal (cadr err) reason))))
          (should (equal (buffer-string) before)))))))

(ert-deftest omacs-sched-edit-test-new-task-saves-with-next-slots ()
  (omacs-sched-edit-test--with-store
    (let ((omacs-sched-default-approval "write")
          (omacs-sched-default-max-time "17m")
          (omacs-sched-default-max-cost "0.50"))
      (omacs-sched-edit-test--new "First task"))
    (let ((file buffer-file-name)
          (buffer (current-buffer))
          echo)
      (should (file-directory-p omacs-sched-directory))
      (should-not (file-exists-p file))
      (should (derived-mode-p 'org-mode))
      (insert "Review changes.\n")
      (let ((task (car (omacs-sched-edit--validate))))
        (should-not (omacs-sched-task-problems task))
        (should (equal (omacs-sched-task-model task) "provider/model"))
        (should (equal (omacs-sched-task-approval task) "write"))
        (should (equal (omacs-sched-task-max-time-text task) "17m"))
        (should (equal (omacs-sched-task-max-cost task) "0.50"))
        (should (equal (omacs-sched-task-hosts task) '("test")))
        (should (equal (omacs-sched-task-directory task) root)))
      (goto-char (point-min))
      (re-search-forward "^:ENABLED:.*$")
      (replace-match ":ENABLED: yes" t t)
      (re-search-forward "^:SCHEDULE:.*$")
      (replace-match ":SCHEDULE: cron 0 9 * * 1-5\n:ZONE: UTC" t t)
      (cl-letf (((symbol-function 'message)
                 (lambda (format &rest args) (setq echo (and format (apply #'format format args))))))
        (omacs-sched-edit-test--key "C-c C-c"))
      (should returned)
      (should (file-exists-p file))
      (should (buffer-live-p buffer))
      (should (string-match-p "2026-11-30 09:00.*2026-12-01 09:00.*2026-12-02 09:00" echo)))))

(ert-deftest omacs-sched-edit-test-missing-model-refuses-save ()
  (omacs-sched-edit-test--with-store
    (omacs-sched-edit-test--new "Needs model")
    (insert "Review changes.\n")
    (goto-char (point-min))
    (re-search-forward "^:MODEL:.*\n")
    (replace-match "")
    (let ((problem (should-error (omacs-sched-edit-test--key "C-c C-c") :type 'user-error)))
      (should (string-match-p "MODEL" (cadr problem))))
    (should-not (file-exists-p buffer-file-name))
    (should-not returned)
    (let (echo)
      (cl-letf (((symbol-function 'message)
                 (lambda (format &rest args) (setq echo (and format (apply #'format format args))))))
        (save-buffer))
      (should (string-match-p "MODEL" echo)))
    (should (file-exists-p buffer-file-name))
    (should-not returned)))

(ert-deftest omacs-sched-edit-test-duplicate-id-refuses-save ()
  (omacs-sched-edit-test--with-store
    (omacs-sched-edit-test--new "Unique task")
    (insert "Review changes.\n")
    (write-region (point-min) (point-max) (expand-file-name "other.org" omacs-sched-directory))
    (let ((problem (should-error (omacs-sched-edit-test--key "C-c C-c") :type 'user-error)))
      (should (string-match-p "duplicate task ID" (cadr problem))))
    (should-not (file-exists-p buffer-file-name))))

(ert-deftest omacs-sched-edit-test-new-task-cancels-and-slugs ()
  (omacs-sched-edit-test--with-store
    (omacs-sched-edit-test--new " Café, déjà vu! ")
    (let* ((first (current-buffer))
           (file buffer-file-name))
      (should (equal (file-name-nondirectory file) "café-déjà-vu.org"))
      (omacs-sched-edit-test--new "Café déjà-vu")
      (should (equal (file-name-nondirectory buffer-file-name) "café-déjà-vu-2.org"))
      (should-not (equal (omacs-sched-edit--property "ID")
                         (with-current-buffer first (omacs-sched-edit--property "ID"))))
      (switch-to-buffer first)
      (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) nil)))
        (omacs-sched-edit-test--key "C-c C-k"))
      (should (buffer-live-p first))
      (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t)))
        (omacs-sched-edit-test--key "C-c C-k"))
      (should returned)
      (should-not (buffer-live-p first))
      (should-not (file-exists-p file)))))

(ert-deftest omacs-sched-edit-test-preset-validation ()
  (omacs-sched-edit-test--with-store
    (let* ((presets (expand-file-name "presets/" omacs-sched-directory))
           (file (expand-file-name "night.org" presets)))
      (make-directory presets t)
      (omacs-sched-edit--visit file)
      (insert ":PROPERTIES:\n:MODEL_TASK: bare\n:END:\n#+title: Night\n")
      (let ((problem (should-error (omacs-sched-edit-test--key "C-c C-c") :type 'user-error)))
        (should (string-match-p "MODEL_TASK" (cadr problem))))
      (should-error (omacs-sched-edit-test--key "C-c C-s") :type 'user-error)
      (should-not (file-exists-p file))
      (goto-char (point-min))
      (search-forward "bare")
      (should (omacs-sched-edit--model-capf))
      (replace-match "provider/night")
      (omacs-sched-edit-test--key "C-c C-c")
      (should returned)
      (should (equal (plist-get (omacs-sched-store-read-preset "night") :roles)
                     '(("task" . "provider/night")))))))

(ert-deftest omacs-sched-edit-test-helper-only-changes-schedule ()
  (omacs-sched-edit-test--with-store
    (omacs-sched-edit-test--new "Task")
    (insert ":SCHEDULE: example in prompt\n")
    (goto-char (point-min))
    (re-search-forward "^:SCHEDULE:.*$")
    (replace-match ":schedule:\tmanual  \n:ZONE: America/New_York" t t)
    (let ((before (buffer-string)))
      ;; Toggle all five default weekdays off.  RET must not apply and q
      ;; must leave the definition untouched.
      (execute-kbd-macro (kbd "C-c C-s k k k 1 2 3 4 5 RET q"))
      (should (equal (buffer-string) before))
      (execute-kbd-macro (kbd "C-c C-s k k k 6 RET"))
      (should
       (equal (buffer-string)
              (string-replace ":schedule:\tmanual  " ":schedule:\tcron 0 9 * * 1-6  " before))))))

(ert-deftest omacs-sched-edit-test-preview-uses-task-zone ()
  (let* ((now omacs-sched-edit-test--now)
         (rule "cron 0 9 * * *")
         (system-time-locale "C")
         (ny (omacs-sched-edit--open-schedule rule "America/New_York" now))
         (utc (omacs-sched-edit--open-schedule rule "UTC" now)))
    (should (string-prefix-p "Next: Sun 2026-11-29 09:00"
                             (car (omacs-sched-edit--preview ny now))))
    (should (string-prefix-p "Next: Mon 2026-11-30 09:00"
                             (car (omacs-sched-edit--preview utc now))))))

(provide 'omacs-sched-edit-test)
;;; omacs-sched-edit-test.el ends here
