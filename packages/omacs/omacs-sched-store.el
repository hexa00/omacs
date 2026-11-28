;;; omacs-sched-store.el --- Scheduled task and run files  -*- lexical-binding: t; -*-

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

;; Read and write the scheduler's files without visiting them or loading Org.
;; The definition reader is shared by the daemon and the interactive editor.

;;; Code:

(require 'cl-lib)
(require 'rx)
(require 'subr-x)
(require 'omacs-sched-time)

(defgroup omacs-sched nil
  "Unattended scheduled omp runs."
  :group 'omacs
  :prefix "omacs-sched-")

;;;###autoload
(defcustom omacs-sched-directory "~/org/sched-tasks/"
  "Directory of task definitions, presets and run files."
  :type 'directory)

(defcustom omacs-sched-state-directory "~/.local/state/omacs-sched/"
  "Local directory of the heartbeat and generated files for runs."
  :type 'directory)

(defcustom omacs-sched-host (car (split-string (system-name) "\\."))
  "Name of this host in task definitions and run files."
  :type 'string)

(defcustom omacs-sched-omp-program nil
  "Program to start for a run.
When nil, `omacs-sched-install-service' writes the absolute name of
`omacs-omp-program' into the daemon's init file; a daemon started
without that setting finds omp using variable `exec-path'."
  :type '(choice (const nil) file))

(defcustom omacs-sched-omp-extra-args nil
  "Extra arguments for all runs, restricted to the task's allowed arguments."
  :type '(repeat string))

(defcustom omacs-sched-max-parallel 4
  "Maximum number of runs in progress at once."
  :type 'natnum)

(defcustom omacs-sched-late-limit 300
  "Seconds after which a scheduled slot counts as missed."
  :type 'natnum)

(defcustom omacs-sched-daily-budget 10.00
  "Recorded daily spend in dollars at which to stop scheduling, or nil."
  :type '(choice (const nil) number))

(defcustom omacs-sched-suspend-after 3
  "Consecutive scheduled failures before suspension, or nil for never."
  :type '(choice (const nil) integer))

(defcustom omacs-sched-flush-interval 0.25
  "Seconds between appends to a run in progress."
  :type 'number)

(defcustom omacs-sched-keep-runs 30
  "Target number of finished runs to keep per task and host."
  :type 'natnum)

(defcustom omacs-sched-instructions
  "This is an unattended scheduled run. No user is present, and no approval or input will arrive. Do not ask questions and do not wait for confirmation. Where something is unclear, make a conservative assumption and state it. If an approval, a credential or an essential decision is missing, stop that part and report it as blocked. Your last message is the result the user will read: make it complete on its own.

Write every message in Org mode syntax, never in Markdown:
- Headings are lines that start with stars: \"* Heading\", \"** Subheading\". Start at one star. Never write \"#\" headings.
- Code blocks are \"#+begin_src LANG\" and \"#+end_src\" lines without header arguments. Never write ``` fences. Inside a block, put a comma before a line that would start with \"*\" or \"#+\".
- Inline code is ~code~ or =verbatim=, bold is *bold*, italic is /italic/. Never write backticks or **double stars**.
- Links are [[https://example.org][text]], with http or https targets only. Never write [text](url).
- Tables are Org tables: \"| a | b |\" rows with a \"|---+---|\" rule line.
- List items start with \"- \" or \"1. \". Never start a list item with \"*\".
- Put source blocks and tables at the left margin, never inside a list item.
- Do not write property drawers, other drawers, \"#+\" keyword lines other than block delimiters, TODO keywords, tags, SCHEDULED or DEADLINE lines, macros, or a \"Local Variables\" block.
"
  "Instruction appended to the system prompt of every run."
  :type 'string)

(defcustom omacs-sched-default-model nil
  "Model offered when creating a task, or nil to offer the last one used."
  :type '(choice (const nil) string))

(defcustom omacs-sched-default-thinking nil
  "Thinking level offered for a new task's model, if that model accepts it.
If nil or unsupported, offer the last answer accepted by the model."
  :type '(choice (const nil) string))

(defcustom omacs-sched-default-approval "yolo"
  "Approval mode in a new task definition."
  :type '(choice (const "yolo") (const "write") (const "always-ask")))

(defcustom omacs-sched-default-max-time "30m"
  "Time limit in a new task definition."
  :type 'string)

(defcustom omacs-sched-default-max-cost "1.00"
  "Cost limit in a new task definition."
  :type 'string)

(defconst omacs-sched-daemon-options
  '(omacs-sched-directory omacs-sched-state-directory omacs-sched-host
    omacs-sched-omp-program omacs-sched-omp-extra-args omacs-sched-max-parallel
    omacs-sched-late-limit omacs-sched-daily-budget omacs-sched-suspend-after
    omacs-sched-flush-interval omacs-sched-keep-runs omacs-sched-instructions)
  "Options copied into the daemon's init file.")

(defvar omacs-sched-clock-function #'float-time
  "Function returning the current epoch time in seconds.")

(defun omacs-sched-now ()
  "Return the current epoch time in seconds."
  (float (funcall omacs-sched-clock-function)))

(defun omacs-sched-store--log-to-stderr (line)
  "Write LINE and a newline to standard error."
  (princ (concat line "\n") #'external-debugging-output))

(defvar omacs-sched-log-function #'omacs-sched-store--log-to-stderr
  "Function receiving one scheduler log line without a newline.")

(defun omacs-sched-log (format-string &rest args)
  "Log one line from FORMAT-STRING and ARGS."
  (funcall omacs-sched-log-function
           (replace-regexp-in-string "[\r\n]+" " " (apply #'format format-string args))))

(defun omacs-sched-store-directory ()
  "Return the absolute store directory with a trailing slash."
  (file-name-as-directory (expand-file-name omacs-sched-directory)))

(defun omacs-sched-store-state-directory ()
  "Return the absolute local state directory with a trailing slash."
  (file-name-as-directory (expand-file-name omacs-sched-state-directory)))

(defun omacs-sched-store-iso (time)
  "Format TIME as a UTC timestamp with whole seconds."
  (format-time-string "%Y-%m-%dT%H:%M:%SZ" time t))

(defun omacs-sched-store-parse-iso (string)
  "Return the epoch second of UTC timestamp STRING, or nil."
  (when (and string
             (let ((case-fold-search nil))
               (string-match
                (rx string-start (group (= 4 digit)) "-" (group (= 2 digit)) "-"
                    (group (= 2 digit)) "T" (group (= 2 digit)) ":" (group (= 2 digit))
                    ":" (group (= 2 digit)) "Z" string-end)
                string)))
    (let* ((parts (mapcar (lambda (i) (string-to-number (match-string i string)))
                          '(6 5 4 3 2 1)))
           (time (time-convert (apply #'encode-time (append parts '(t))) 'integer)))
      (and (equal (omacs-sched-store-iso time) string) time))))

(defun omacs-sched-store--read-text (file &optional bytes)
  "Read FILE as UTF-8, limited to BYTES when non-nil."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally file nil 0 bytes)
    (decode-coding-string (buffer-string) 'utf-8-unix)))

(defun omacs-sched-store-boot-id ()
  "Read the local machine's boot ID, or return nil."
  (condition-case nil
      (string-trim (omacs-sched-store--read-text "/proc/sys/kernel/random/boot_id"))
    (file-error nil)))

(defconst omacs-sched-store--drawer-limit 2048
  "Maximum byte length of a file's property drawer.")

(defconst omacs-sched-store--uuid-re
  (rx string-start (= 8 hex) "-" (= 4 hex) "-" (= 4 hex) "-" (= 4 hex) "-"
      (= 12 hex) string-end))

(defconst omacs-sched-store--host-re
  (rx string-start (any "A-Za-z0-9") (* (any "A-Za-z0-9_.-")) string-end))

(defconst omacs-sched-store--role-re
  (rx string-start "MODEL_" (group (any "A-Z0-9") (* (any "A-Z0-9_-"))) string-end))

(defconst omacs-sched-store--preset-re (rx string-start (+ (any "a-z0-9-")) string-end))
(defconst omacs-sched-store--heading-re (rx bol (+ "*") " "))
(defconst omacs-sched-store--level-one-re (rx bol "* " (group (* nonl)) eol))

(defconst omacs-sched-store--usd-re
  (rx string-start (group (+ digit)) (optional "." (group (** 1 4 digit))) string-end))

(defun omacs-sched-store--usd-units (string)
  "Return STRING in units of one ten-thousandth of a dollar, or nil."
  (when (and string (string-match omacs-sched-store--usd-re string))
    (let ((whole (match-string 1 string))
          (fraction (match-string 2 string)))
      (+ (* 10000 (string-to-number whole))
         (if fraction
             (* (string-to-number fraction) (expt 10 (- 4 (length fraction))))
           0)))))

(defun omacs-sched-store--drawer (text)
  "Parse the first drawer of TEXT into a plist, or report its problem."
  (catch 'bad-drawer
    (let ((case-fold-search t) properties position)
      (unless (string-match (rx string-start ":PROPERTIES:" (* (any " \t")) "\n") text)
        (throw 'bad-drawer '(:problem "File: expected :PROPERTIES: at the first byte")))
      (setq position (match-end 0))
      (while (and (<= position omacs-sched-store--drawer-limit)
                  (eq position (string-match
                                (rx bol ":" (group (any "A-Za-z_")
                                                 (* (any "A-Za-z0-9_+-")))
                                    ":" (* (any " \t")) (group (* (not (any "\r\n\0")))) "\n")
                                text position)))
        (let ((key (upcase (match-string 1 text)))
              (value (string-trim (match-string 2 text))))
          (setq position (match-end 0))
          (cond
           ((equal key "END")
            (unless (and (string-empty-p value)
                         (<= (string-bytes (substring text 0 position))
                             omacs-sched-store--drawer-limit))
              (throw 'bad-drawer '(:problem "File: invalid :END: or drawer exceeds 2048 bytes")))
            (throw 'bad-drawer (list :end position :properties (nreverse properties))))
           ((assoc key properties)
            (throw 'bad-drawer (list :problem (format "%s: duplicate property" key))))
           (t (push (cons key value) properties)))))
      '(:problem "File: malformed drawer or missing :END: within 2048 bytes"))))

(defun omacs-sched-store--files (directory regexp)
  "Return sorted regular files of DIRECTORY whose names match REGEXP."
  (let ((case-fold-search nil))
    (condition-case nil
        (cl-remove-if-not (lambda (file) (and (not (file-symlink-p file))
                                            (file-regular-p file)))
                          (directory-files directory t regexp))
      (file-error nil))))

(defun omacs-sched-store-task-files ()
  "Return the sorted paths of definition files in the store."
  (cl-remove-if (lambda (file) (string-search ".sync-conflict-" (file-name-nondirectory file)))
                (omacs-sched-store--files (omacs-sched-store-directory)
                                         (rx string-start (not (any ".#"))
                                             (* nonl) ".org" string-end))))

(defun omacs-sched-store-conflict-copies ()
  "Return paths of conflict copies directly in the store."
  (omacs-sched-store--files (omacs-sched-store-directory) (regexp-quote ".sync-conflict-")))

(defun omacs-sched-store--preset-directory ()
  "Return the absolute directory of presets."
  (expand-file-name "presets/" (omacs-sched-store-directory)))

(defun omacs-sched-store-preset-files ()
  "Return the sorted paths of presets, including any reserved default file."
  (omacs-sched-store--files (omacs-sched-store--preset-directory)
                           (rx string-start (+ (any "a-z0-9-")) ".org" string-end)))

(defconst omacs-sched-store-builtin-roles
  '("default" "smol" "slow" "vision" "plan" "commit" "tiny" "memory" "task"
    "advisor" "widget" "image" "web" "speech" "dictation" "judge")
  "Built-in omp role names.")

(defun omacs-sched-store-model-value-p (string)
  "Return non-nil if STRING is a provider/model selector or an @role."
  (let ((case-fold-search nil))
    (and string
         (string-match-p
          (rx string-start
              (or (seq "@" (+ (any "a-z0-9")) (* (any "a-z0-9-")))
                  (seq (+ (any "A-Za-z0-9_.-")) "/"
                       (+ (not (or (any "\0") space)))))
              string-end)
          string))))

(defun omacs-sched-store--role-name (key)
  "Return the normalized role name of property KEY, or nil."
  (when (string-match omacs-sched-store--role-re key)
    (downcase (string-replace "_" "-" (match-string 1 key)))))

(defun omacs-sched-store--validate-model (key value)
  "Return the problem with model property KEY and VALUE, or nil."
  (cond
   ((equal (omacs-sched-store--role-name key) "default")
    (format "%s: use MODEL for the main model" key))
   ((not (omacs-sched-store-model-value-p value))
    (format "%s: expected provider/model, provider/model:thinking or @role" key))))

(defun omacs-sched-store--preset-file (name)
  "Return the path of preset NAME, assumed to be a valid name."
  (expand-file-name (concat name ".org") (omacs-sched-store--preset-directory)))

(defun omacs-sched-store--preset-name-p (name)
  "Return non-nil for a syntactically valid preset NAME."
  (let ((case-fold-search nil))
    (string-match-p omacs-sched-store--preset-re name)))

(defun omacs-sched-store-parse-preset (text name)
  "Validate the preset NAME from its TEXT, without visiting the file."
  (cond
   ((equal name "default")
    (list :name name :problems '("PRESET: default is reserved and has no file")))
   ((not (omacs-sched-store--preset-name-p name))
    (list :name name :problems '("PRESET: expected lower-case letters, digits and hyphens")))
   (t
    (let* ((case-fold-search nil)
           (drawer (omacs-sched-store--drawer text))
           (problem (plist-get drawer :problem))
           model roles problems)
      (if problem
          (push problem problems)
        (dolist (pair (plist-get drawer :properties))
          (let* ((key (car pair))
                 (value (cdr pair))
                 (role (omacs-sched-store--role-name key)))
            (cond
             ((not (or role (equal key "MODEL")))
              (push (format "%s: unknown preset property" key) problems))
             ((setq problem (omacs-sched-store--validate-model key value))
              (push problem problems))
             ((not role) (setq model value))
             ((assoc role roles) (push (format "%s: duplicate role %s" key role) problems))
             (t (push (cons role value) roles))))))
      (list :name name :file (omacs-sched-store--preset-file name)
            :model model :roles (nreverse roles)
            :problems (mapcar (lambda (problem) (format "PRESET: %s: %s" name problem))
                             (nreverse problems)))))))

(defun omacs-sched-store-read-preset (name)
  "Read the preset NAME and return its model, roles and problems."
  (cond
   ((equal name "default") (list :name name))
   ((not (omacs-sched-store--preset-name-p name)) (omacs-sched-store-parse-preset "" name))
   (t
    (let ((file (omacs-sched-store--preset-file name)))
      (condition-case nil
          (omacs-sched-store-parse-preset
           (omacs-sched-store--read-text file omacs-sched-store--drawer-limit) name)
        (file-error
         (list :name name :file file :problems (list (format "PRESET: %s: missing or unreadable" name)))))))))

(defun omacs-sched-store-parse-duration (string)
  "Return the seconds of duration STRING, or nil outside 1 second to 24 hours."
  (let ((case-fold-search nil))
    (when (and string (string-match (rx string-start (group (+ digit))
                                       (group (any "smh")) string-end) string))
      (let ((seconds (* (string-to-number (match-string 1 string))
                        (pcase (match-string 2 string) ("s" 1) ("m" 60) ("h" 3600)))))
        (and (<= 1 seconds 86400) seconds)))))

(defun omacs-sched-store--split-args (text)
  "Split TEXT with shell quoting but without evaluating or expanding it."
  (let ((position 0) (size (length text)) words parts)
    (while (< position size)
      (unless (eq position
                  (string-match
                   (rx (or (group (+ (any " \t")))
                           (seq "'" (group (* (not (any "'")))) "'")
                           (seq "\"" (group (* (or (not (any "\"\\")) (seq "\\" nonl)))) "\"")
                           (seq "\\" (group nonl))
                           (group (+ (not (any " \t'\"\\;&|<>()"))))))
                   text position))
        (error "Invalid quoting or shell operator"))
      (setq position (match-end 0))
      (cond
       ((match-beginning 1)
        (when parts (push (apply #'concat (nreverse parts)) words))
        (setq parts nil))
       ((match-beginning 3)
        (push (replace-regexp-in-string (rx "\\" (group (any "\"\\$`"))) "\\1"
                                        (match-string 3 text)) parts))
       (t (push (or (match-string 2 text) (match-string 4 text) (match-string 5 text)) parts))))
    (when parts (push (apply #'concat (nreverse parts)) words))
    (nreverse words)))

(defun omacs-sched-store-args-problem (args)
  "Return a diagnostic if any of the command-line ARGS are not allowed."
  (catch 'bad-arg
    (while args
      (let ((arg (pop args)))
        (cond
         ((member arg '("--no-extensions" "--no-skills" "--no-context-files" "--no-lsp" "--no-tools")))
         ((equal arg "--config")
          (let ((file (pop args)))
            (unless (and file (not (string-empty-p file)) (not (string-prefix-p "-" file)))
              (throw 'bad-arg "--config requires a file"))))
         ((equal arg "--warn-cost")
          (unless (omacs-sched-store--usd-units (pop args))
            (throw 'bad-arg "--warn-cost requires a dollar amount")))
         ((and (string-prefix-p "@" arg) (> (length arg) 1)))
         (t (throw 'bad-arg (format "argument not allowed: %s" arg))))))
    nil))

(cl-defstruct omacs-sched-task
  "A task definition and the result of validating it."
  file mtime properties title description prompt problems id enabled schedule-text schedule zone
  model preset main-model roles directory approval max-time max-time-text max-cost catch-up
  overlap hosts tools args keep)

(defconst omacs-sched-store--task-fields
  '("ID" "ENABLED" "SCHEDULE" "ZONE" "MODEL" "PRESET" model-roles "DIRECTORY"
    "APPROVAL" "MAX_TIME" "MAX_COST" "CATCH_UP" "OVERLAP" "HOST" "TOOLS" "ARGS" "KEEP"))

(defun omacs-sched-store--enum-problem (value allowed)
  "Return a problem if VALUE is not one of the ALLOWED strings."
  (unless (member value allowed) (concat "expected " (string-join allowed ", "))))

(defun omacs-sched-store--field-problem (key value)
  "Return the problem with task property KEY and VALUE, or nil."
  (cond
   ((not value)
    (when (member key '("ID" "ENABLED" "SCHEDULE" "DIRECTORY" "MAX_TIME" "MAX_COST"))
      "required property is missing"))
   ((string-empty-p value) "property must not be blank")
   (t
    (pcase key
      ("ID" (unless (string-match-p omacs-sched-store--uuid-re value) "expected a UUID"))
      ("ENABLED" (omacs-sched-store--enum-problem value '("yes" "no")))
      ("ZONE" (unless (omacs-sched-time-zone-p value) "expected UTC or an installed IANA zone"))
      ("DIRECTORY" (unless (and (string-match-p (rx string-start (or "~/" "/")) value)
                                (not (file-remote-p value)))
                     "expected a local absolute or ~/ path"))
      ("APPROVAL" (omacs-sched-store--enum-problem value '("yolo" "write" "always-ask")))
      ("MAX_TIME" (unless (omacs-sched-store-parse-duration value) "expected 1s to 24h (s, m or h)"))
      ("MAX_COST" (unless (> (or (omacs-sched-store--usd-units value) 0) 0)
                    "expected a positive dollar amount with at most four decimals"))
      ("CATCH_UP" (omacs-sched-store--enum-problem value '("skip" "once")))
      ("OVERLAP" (omacs-sched-store--enum-problem value '("skip" "queue")))
      ("HOST" (let ((hosts (split-string value "[ \t]+" t)))
                 (cond
                  ((cl-find-if-not (lambda (host) (string-match-p omacs-sched-store--host-re host)) hosts)
                   "expected host names separated by spaces")
                  ((not (equal hosts (delete-dups (copy-sequence hosts)))) "duplicate host name"))))
      ("KEEP" (unless (string-match-p (rx string-start (+ digit) string-end) value)
                 "expected a non-negative integer"))))))

(defun omacs-sched-store--validate-fields (task)
  "Validate and populate the property values of TASK."
  (let* ((properties (omacs-sched-task-properties task))
         (case-fold-search nil) problems roles)
    (cl-labels ((value (key) (omacs-sched-store-header-get properties key))
                (problem (key reason) (push (concat key ": " reason) problems)))
      (dolist (key omacs-sched-store--task-fields)
        (let* ((raw (value key))
               (invalid (omacs-sched-store--field-problem key raw)))
          (if invalid
              (problem key invalid)
            (pcase key
              ("ID" (setf (omacs-sched-task-id task) (downcase raw)))
              ("ENABLED" (setf (omacs-sched-task-enabled task) (equal raw "yes")))
              ("SCHEDULE"
               (setf (omacs-sched-task-schedule-text task) raw)
               (let ((zone (value "ZONE")))
                 (when (or (not zone) (omacs-sched-time-zone-p zone))
                   (condition-case err
                       (setf (omacs-sched-task-schedule task) (omacs-sched-time-parse raw zone))
                     (omacs-sched-time-error (problem key (cadr err)))))))
              ("ZONE" (setf (omacs-sched-task-zone task) raw))
              ("MODEL" (when raw
                         (if-let* ((model-problem (omacs-sched-store--validate-model key raw)))
                             (push model-problem problems)
                           (setf (omacs-sched-task-model task) raw))))
              ('model-roles
               (dolist (pair properties)
                 (when-let* ((role (omacs-sched-store--role-name (car pair))))
                   (cond
                    ((when-let* ((invalid (omacs-sched-store--validate-model (car pair) (cdr pair))))
                       (push invalid problems)))
                    ((assoc role roles) (problem (car pair) (concat "duplicate role " role)))
                    (t (push (cons role (cdr pair)) roles))))))
              ("DIRECTORY" (setf (omacs-sched-task-directory task) raw))
              ("APPROVAL" (setf (omacs-sched-task-approval task) (or raw "yolo")))
              ("MAX_TIME" (setf (omacs-sched-task-max-time-text task) raw
                                 (omacs-sched-task-max-time task) (omacs-sched-store-parse-duration raw)))
              ("MAX_COST" (setf (omacs-sched-task-max-cost task) raw))
              ("CATCH_UP" (setf (omacs-sched-task-catch-up task) (if (equal raw "once") 'once 'skip)))
              ("OVERLAP" (setf (omacs-sched-task-overlap task) (if (equal raw "queue") 'queue 'skip)))
              ("HOST" (when raw
                        (setf (omacs-sched-task-hosts task) (split-string raw "[ \t]+" t))))
              ("TOOLS" (setf (omacs-sched-task-tools task) raw))
              ("ARGS" (when raw
                        (condition-case nil
                            (let* ((args (omacs-sched-store--split-args raw))
                                   (args-problem (omacs-sched-store-args-problem args)))
                              (if args-problem
                                  (problem key args-problem)
                                (setf (omacs-sched-task-args task) args)))
                          (error (problem key "invalid quoting or shell operator")))))
              ("KEEP" (when raw (setf (omacs-sched-task-keep task) (string-to-number raw))))))))
      (dolist (pair properties)
        (let ((key (car pair)))
          (unless (or (member key omacs-sched-store--task-fields)
                      (omacs-sched-store--role-name key))
            (problem key "unknown property")))))
    (setf (omacs-sched-task-roles task) (nreverse roles)
          (omacs-sched-task-problems task) (nreverse problems))))

(defun omacs-sched-store--definition-body (task text position)
  "Read the title and prompt of TASK from TEXT after POSITION."
  (let ((case-fold-search t) title description first-heading problems prompt-start prompt-end)
    (while (and (not first-heading)
                (string-match (rx bol (or (group "* ")
                                          (seq "#+" (group (or "title" "description"))
                                               ":" (group (* nonl)) eol)))
                              text position))
      (if (match-beginning 1)
          (setq first-heading (match-beginning 1))
        (setq position (match-end 0))
        (if (string-equal-ignore-case (match-string 2 text) "title")
            (unless title (setq title (string-trim (match-string 3 text))))
          (unless description (setq description (string-trim (match-string 3 text)))))))
    (cond
     ((not title) (push "Title: missing #+title: before the first heading" problems))
     ((string-blank-p title) (push "Title: must not be blank" problems))
     (t (setf (omacs-sched-task-title task) title)))
    (setf (omacs-sched-task-description task) description)
    (setq position (or first-heading (length text)))
    (while (string-match omacs-sched-store--level-one-re text position)
      (let ((heading (string-trim (match-string 1 text))))
        (when (and prompt-start (not prompt-end)) (setq prompt-end (match-beginning 0)))
        (setq position (min (length text) (1+ (match-end 0))))
        (cond
         ((string-equal-ignore-case heading "Prompt")
          (if prompt-start
              (push "Prompt: duplicate level-1 * Prompt heading" problems)
            (setq prompt-start position)))
         ((not (string-equal-ignore-case heading "Notes"))
          (push (format "Prompt: unexpected level-1 heading * %s" heading) problems)))))
    (if (not prompt-start)
        (push "Prompt: missing level-1 * Prompt heading" problems)
      (let ((prompt (replace-regexp-in-string
                     (rx (or (seq string-start (+ (* (any " \t")) "\n"))
                             (seq (+ "\n" (* (any " \t"))) string-end)))
                     "" (substring text prompt-start prompt-end))))
        (if (string-blank-p prompt)
            (push "Prompt: must not be blank" problems)
          (setf (omacs-sched-task-prompt task) prompt))))
    (setf (omacs-sched-task-problems task)
          (nconc (omacs-sched-task-problems task) (nreverse problems)))))

(defun omacs-sched-store--merge-preset (task)
  "Apply the preset to TASK, preserving task overrides."
  (let* ((name (or (omacs-sched-store-header-get (omacs-sched-task-properties task) "PRESET") "default"))
         (preset (omacs-sched-store-read-preset name))
         (roles (omacs-sched-task-roles task))
         (model (or (omacs-sched-task-model task) (plist-get preset :model)))
         (preset-problems (plist-get preset :problems))
         (problems (omacs-sched-task-problems task)))
    (cond
     (preset-problems (setq problems (append preset-problems problems)))
     ((not (or model (assoc "MODEL" (omacs-sched-task-properties task))))
      (setq problems (append problems '("MODEL: state a main model in the task or its preset")))))
    (setf (omacs-sched-task-preset task) name
          (omacs-sched-task-main-model task) model
          (omacs-sched-task-roles task)
          (append (cl-remove-if (lambda (pair) (assoc (car pair) roles)) (plist-get preset :roles)) roles)
          (omacs-sched-task-problems task) problems)))

(defun omacs-sched-store-parse (text &optional file)
  "Parse definition TEXT for FILE, returning a task with any problems."
  (let* ((drawer (omacs-sched-store--drawer text))
         (problem (plist-get drawer :problem))
         (task (make-omacs-sched-task :file (and file (expand-file-name file)) :preset "default"
                                     :properties (plist-get drawer :properties))))
    (if problem
        (setf (omacs-sched-task-problems task) (list problem))
      (omacs-sched-store--validate-fields task)
      (omacs-sched-store--definition-body task text (plist-get drawer :end))
      (omacs-sched-store--merge-preset task))
    task))

(defun omacs-sched-store-read-task (file)
  "Read and validate the definition FILE."
  (let ((path (expand-file-name file)))
    (condition-case nil
        (let* ((attrs (file-attributes path))
               (task (omacs-sched-store-parse (omacs-sched-store--read-text path) path)))
          (when attrs
            (setf (omacs-sched-task-mtime task)
                  (float-time (file-attribute-modification-time attrs))))
          task)
      (file-error (make-omacs-sched-task :file path :preset "default"
                                        :problems '("File: missing or unreadable definition"))))))

(defun omacs-sched-store-tasks ()
  "Read every task in the store and flag all duplicated IDs."
  (let ((tasks (mapcar #'omacs-sched-store-read-task (omacs-sched-store-task-files)))
        (counts (make-hash-table :test #'equal)))
    (dolist (task tasks)
      (when-let* ((id (omacs-sched-task-id task)))
        (cl-incf (gethash id counts 0))))
    (dolist (task tasks)
      (when (> (gethash (omacs-sched-task-id task) counts 0) 1)
        (setf (omacs-sched-task-problems task)
              (append (omacs-sched-task-problems task)
                      (list (format "ID: duplicate task ID %s" (omacs-sched-task-id task)))))))
    tasks))

(defun omacs-sched-store-task-valid-p (task)
  "Return non-nil if TASK has no validation problems."
  (null (omacs-sched-task-problems task)))

(defun omacs-sched-store-task-warnings (task &optional known-roles)
  "Return warnings about TASK, checking role names against KNOWN-ROLES when set."
  (let ((schedule (omacs-sched-task-schedule task))
        (directory (omacs-sched-task-directory task))
        (prompt (omacs-sched-task-prompt task)) warnings)
    (when (and directory (not (file-directory-p (expand-file-name directory))))
      (push (format "DIRECTORY: does not exist on %s: %s" omacs-sched-host directory) warnings))
    (when (and schedule (eq (omacs-sched-time-schedule-kind schedule) 'once)
               (< (omacs-sched-time-schedule-anchor schedule) (omacs-sched-now)))
      (push "SCHEDULE: one-shot time is in the past" warnings))
    (when (and prompt (string-prefix-p "/" prompt))
      (push "Prompt: the first line may be taken as an omp command" warnings))
    (when known-roles
      (let* ((role-models (omacs-sched-task-roles task))
             (roles (mapcar #'car role-models)))
        (dolist (model (cons (omacs-sched-task-main-model task) (mapcar #'cdr role-models)))
          (when (and model (string-prefix-p "@" model))
            (push (substring model 1) roles)))
        (dolist (role (delete-dups roles))
          (unless (or (member role known-roles) (member role omacs-sched-store-builtin-roles))
            (push (format "MODEL: unknown role %s on %s" role omacs-sched-host) warnings)))))
    (nreverse warnings)))

(defun omacs-sched-store-host-allowed-p (task)
  "Return non-nil when this host may run TASK."
  (let ((hosts (omacs-sched-task-hosts task)))
    (or (not hosts) (member omacs-sched-host hosts))))

(defun omacs-sched-store--format-drawer (properties &optional value-column)
  "Format PROPERTIES as a file-level property drawer.
When VALUE-COLUMN is set, try to align values at that zero-based column."
  (concat ":PROPERTIES:\n"
          (mapconcat (lambda (pair)
                       (let* ((key (car pair))
                              (width (if value-column (max 1 (- value-column 2 (length key))) 1)))
                         (concat ":" key ":" (make-string width ?\s) (cdr pair) "\n")))
                     properties)
          ":END:\n"))

(defun omacs-sched-store-template (plist)
  "Return a new disabled task definition from PLIST."
  (let* ((properties `(("ID" . ,(plist-get plist :id)) ("ENABLED" . "no") ("SCHEDULE" . "manual")
                       ("MODEL" . ,(plist-get plist :model)) ("DIRECTORY" . ,(plist-get plist :directory))
                       ("APPROVAL" . ,(or (plist-get plist :approval) omacs-sched-default-approval))
                       ("MAX_TIME" . ,(or (plist-get plist :max-time) omacs-sched-default-max-time))
                       ("MAX_COST" . ,(or (plist-get plist :max-cost) omacs-sched-default-max-cost))
                       ("HOST" . ,(or (plist-get plist :host) omacs-sched-host))))
         (title (plist-get plist :title)))
    (dolist (pair (cons (cons "Title" title) properties))
      (when (string-match-p "[\r\n\0]" (cdr pair))
        (error "%s: expected one line with no NUL" (car pair))))
    (concat (omacs-sched-store--format-drawer properties)
            "#+title: " title "\n#+description:\n\n* Prompt\n\n* Notes\n")))

;;; Run files

(defconst omacs-sched-store--running "running")
(defconst omacs-sched-store--finished-statuses
  '("ok" "failed" "timeout" "budget" "aborted" "interrupted"))

(defconst omacs-sched-store--run-stamp-re
  (rx (= 8 digit) "T" (= 6 digit) "Z"))

(defconst omacs-sched-store--run-file-re
  (concat "\\`" omacs-sched-store--run-stamp-re
          (rx "-" (any "A-Za-z0-9") (* (any "A-Za-z0-9_.-")) ".org" string-end)))

(defconst omacs-sched-store--form-feed "\f\n"
  "Last line of a finished run file.")

(defun omacs-sched-store-runs-directory (task-id)
  "Return the absolute directory of TASK-ID's run files."
  (expand-file-name (concat "runs/" task-id "/") (omacs-sched-store-directory)))

(defun omacs-sched-store-run-state-directory (task-id run-id)
  "Return the absolute state directory of RUN-ID for TASK-ID."
  (expand-file-name (concat "runs/" task-id "/" run-id "/")
                    (omacs-sched-store-state-directory)))

(defun omacs-sched-store-read-header (file)
  "Read FILE's first property drawer within 2048 bytes, or return nil."
  (condition-case nil
      (plist-get (omacs-sched-store--drawer
                  (omacs-sched-store--read-text file omacs-sched-store--drawer-limit))
                 :properties)
    (file-error nil)))

(defun omacs-sched-store-header-get (header key)
  "Return the string for KEY in HEADER, or nil."
  (cdr (assoc key header)))

(defun omacs-sched-store--run-get (run key)
  "Return the string for KEY in RUN's header, or nil."
  (omacs-sched-store-header-get (plist-get run :header) key))

(defun omacs-sched-store--run-time (run key)
  "Return the epoch second for KEY in RUN's header, or nil."
  (omacs-sched-store-parse-iso (omacs-sched-store--run-get run key)))

(defun omacs-sched-store--run-order (run)
  "Return the collision counter of RUN within its host and start second."
  (let* ((id (plist-get run :id))
         (host (omacs-sched-store--run-get run "HOST"))
         (prefix-length (+ 17 (length host))))
    (if (> (length id) prefix-length)
        (string-to-number (substring id (1+ prefix-length)))
      1)))

(defun omacs-sched-store--newer-p (a b)
  "Return non-nil when run file A sorts newer than B."
  (let* ((a-id (plist-get a :id))
         (b-id (plist-get b :id))
         (order (compare-strings a-id 0 16 b-id 0 16)))
    (if (eq order t)
        (let ((a-suffix (omacs-sched-store--run-order a))
              (b-suffix (omacs-sched-store--run-order b)))
          (if (= a-suffix b-suffix) (string> a-id b-id) (> a-suffix b-suffix)))
      (> order 0))))

(defun omacs-sched-store--run-name-p (id host)
  "Return non-nil if run ID is named for HOST."
  (let ((case-fold-search nil))
    (and host (string-match-p omacs-sched-store--host-re host)
         (string-match-p
          (concat "\\`" omacs-sched-store--run-stamp-re "-" (regexp-quote host)
                  (rx (optional "-" (or (any "2-9") (seq (any "1-9") (+ digit)))) string-end))
          id))))

(defun omacs-sched-store--directory-link-p (directory)
  "Return non-nil if DIRECTORY itself is a symbolic link."
  (file-symlink-p (directory-file-name directory)))

(defun omacs-sched-store-runs (task-id)
  "Return the run files and headers for TASK-ID, newest first."
  (when-let* ((directory (and task-id (omacs-sched-store-runs-directory task-id)))
              ((not (omacs-sched-store--directory-link-p directory))))
    (let (runs)
      (dolist (file (omacs-sched-store--files directory omacs-sched-store--run-file-re))
        (when-let* ((id (file-name-base file))
                    ((not (string-search ".sync-conflict-" id)))
                    (header (omacs-sched-store-read-header file))
                    ((equal id (omacs-sched-store-header-get header "RUN")))
                    ((omacs-sched-store--run-name-p id (omacs-sched-store-header-get header "HOST")))
                    (status (omacs-sched-store-header-get header "STATUS"))
                    ((or (equal status omacs-sched-store--running)
                         (member status omacs-sched-store--finished-statuses))))
          (push (list :id id :file file :header header) runs)))
      (sort runs #'omacs-sched-store--newer-p))))

(defun omacs-sched-store--local-run-p (run)
  "Return non-nil when RUN was written by this host."
  (equal (omacs-sched-store--run-get run "HOST") omacs-sched-host))

(defun omacs-sched-store--latest-slot-run (runs)
  "Return the run in RUNS with this host's latest slot, or nil."
  (let (latest-run latest-time)
    (dolist (run runs)
      (when-let* (((omacs-sched-store--local-run-p run))
                  (slot (omacs-sched-store--run-time run "SLOT"))
                  ((or (not latest-time) (> slot latest-time))))
        (setq latest-run run latest-time slot)))
    latest-run))

(defun omacs-sched-store-latest-slot (task-id)
  "Return the latest recorded slot of TASK-ID on this host, or nil."
  (when-let* ((run (omacs-sched-store--latest-slot-run (omacs-sched-store-runs task-id))))
    (omacs-sched-store--run-time run "SLOT")))

(defun omacs-sched-store-slot-taken-p (task-id slot)
  "Return non-nil when a run of TASK-ID on this host recorded SLOT."
  (let ((timestamp (omacs-sched-store-iso slot)))
    (cl-some (lambda (run)
               (and (omacs-sched-store--local-run-p run)
                    (equal timestamp (omacs-sched-store--run-get run "SLOT"))))
             (omacs-sched-store-runs task-id))))

(defun omacs-sched-store--one-line (text)
  "Return the first line of TEXT, without any NULs."
  (replace-regexp-in-string "\0" "" (substring text 0 (string-match "[\r\n]" text))))

(defconst omacs-sched-store--run-field-order
  (let ((order (make-hash-table :test #'equal)))
    (cl-loop for key in '("TASK" "RUN" "STATUS" "TRIGGER" "SLOT" "HOST" "PID" "BOOT"
                          "STARTED" "ENDED" "DURATION" "DIRECTORY" "MODEL" "USED_MODEL"
                          "PRESET" "ROLES" "TOKENS" "TOKENS_IN" "TOKENS_OUT"
                          "TOKENS_CACHE_READ" "TOKENS_CACHE_WRITE" "COST" "EXIT" "STOP"
                          "ERROR" "TOOL_CALLS" "DENIED" "SESSION" "SCREENED" "ACTIVITY")
             for position from 0
             do (puthash key position order))
    order)
  "Map run drawer fields to their position in the drawer.")

(defconst omacs-sched-store--run-value-column 14
  "Preferred zero-based column of a value in the run drawer.")

(defun omacs-sched-store--run-field-before-p (a b)
  "Return non-nil if run property A precedes B in the drawer."
  (< (gethash (car a) omacs-sched-store--run-field-order most-positive-fixnum)
     (gethash (car b) omacs-sched-store--run-field-order most-positive-fixnum)))

(defun omacs-sched-store--run-prefix (header title)
  "Format HEADER and TITLE as a run prefix with a bounded drawer."
  (let* ((properties
          (cl-loop for (key . value) in header
                   when value
                   collect
                   (let ((line (omacs-sched-store--one-line value)))
                     (cons key (if (equal key "ERROR") (substring line 0 (min 160 (length line))) line)))))
         (ordered (sort properties #'omacs-sched-store--run-field-before-p))
         (drawer (omacs-sched-store--format-drawer ordered omacs-sched-store--run-value-column)))
    (dolist (key '("ERROR" "ROLES" "SESSION"))
      (when (> (string-bytes drawer) omacs-sched-store--drawer-limit)
        (setq ordered (assoc-delete-all key ordered)
              drawer (omacs-sched-store--format-drawer ordered omacs-sched-store--run-value-column))))
    (when (> (string-bytes drawer) omacs-sched-store--drawer-limit)
      (error "Run property drawer exceeds 2048 bytes"))
    (concat drawer "#+title: " (omacs-sched-store--one-line title) "\n\n")))

(defun omacs-sched-store--atomic-write (file text replace)
  "Write TEXT to FILE by rename, overwriting only when REPLACE is non-nil."
  (let* ((temporary (make-temp-file (expand-file-name ".omacs-sched-" (file-name-directory file))))
         (coding-system-for-write 'utf-8-unix))
    (unwind-protect
        (progn
          (write-region text nil temporary nil 'silent)
          (rename-file temporary file replace)
          (setq temporary nil))
      (when temporary (delete-file temporary)))))

(defun omacs-sched-store-create-run (task-id started header title)
  "Create the running file of TASK-ID from STARTED, HEADER and TITLE.
Return its run id and path, adding a counter when the name is taken."
  (let ((directory (omacs-sched-store-runs-directory task-id))
        (base (concat (format-time-string "%Y%m%dT%H%M%SZ" started t) "-" omacs-sched-host))
        (counter 1) result)
    (unless (file-directory-p (omacs-sched-store-directory))
      (signal 'file-missing (list "Scheduled task store not found" (omacs-sched-store-directory))))
    (when (omacs-sched-store--directory-link-p directory)
      (error "Run directory for %s is a symbolic link" task-id))
    (make-directory directory t)
    (while (not result)
      (let* ((id (if (= counter 1) base (format "%s-%d" base counter)))
             (file (expand-file-name (concat id ".org") directory))
             (new-header (cons (cons "RUN" id)
                               (cons (cons "STATUS" omacs-sched-store--running)
                                     (assoc-delete-all "STATUS" (copy-sequence header))))))
        (condition-case nil
            (progn
              (omacs-sched-store--atomic-write file (omacs-sched-store--run-prefix new-header title) nil)
              (setq result (list :id id :file file)))
          (file-already-exists (cl-incf counter)))))
    result))

(defun omacs-sched-store-append-run (file text)
  "Append TEXT as UTF-8 to the live run FILE."
  (let ((coding-system-for-write 'utf-8-unix)
        (write-region-inhibit-fsync t))
    (write-region text nil file t 'silent)))

(defun omacs-sched-store-replace-run (file text)
  "Replace FILE with TEXT by an atomic rename."
  (omacs-sched-store--atomic-write file text t))

(defun omacs-sched-store-trail-line (time text)
  "Format the first line of TEXT as one trail item stamped with local TIME."
  (format "- [%s] %s\n" (format-time-string "%H:%M:%S" time)
          (omacs-sched-store--one-line text)))

(defconst omacs-sched-store--block-re
  (rx bol (* (any " \t")) "#+" (group (or "begin" "end")) "_"
      (group (+ (any "a-z"))) (group (or "" (seq (+ (any " \t")) (* nonl)))) eol))

(defconst omacs-sched-store--block-names '("src" "example" "quote" "verse" "center"))

(defconst omacs-sched-store--screen-rules
  `(("drawer" . ,(rx bol (* (any " \t")) ":" (+ (any "A-Za-z0-9_@#%-"))
                     ":" (* (any " \t")) eol))
    ("planning" . ,(rx bol (* (any " \t")) (or "SCHEDULED" "DEADLINE" "CLOSED") ":"))
    ("macro" . "{{{")
    ("local-variables" . "Local Variables:")
    ("link" . ,(rx (or bol (not alnum))
                   (or "elisp" "shell" "file" "file+sys" "file+emacs" "help" "info" "man"
                       "woman" "eww" "doi" "news" "mailto" "attachment" "id" "shortdoc" "ftp")
                   ":" (not (any " \t\n"))))
    ("inline-code" . ,(rx (or (seq "src_" (+ (any "A-Za-z0-9-")) (any "[{"))
                              (seq "call_" (+ (not (any " \t\n(["))) (any "[(")))))))

(defun omacs-sched-store--bracket-link-p (line)
  "Return non-nil if LINE opens a bracket link with a non-web target."
  (let ((start 0))
    (catch 'non-web
      (while (string-match (rx "[[" (optional (group (or "http://" "https://")))) line start)
        (setq start (match-end 0))
        (unless (match-beginning 1) (throw 'non-web t)))
      nil)))

(defun omacs-sched-store--screen-line (line findings)
  "Return FINDINGS updated with any active Org in LINE."
  (when (string-match-p (rx bol (* (any " \t")) "#+") line)
    (cl-pushnew "keyword" findings :test #'equal))
  (when (omacs-sched-store--bracket-link-p line)
    (cl-pushnew "link" findings :test #'equal))
  (dolist (rule omacs-sched-store--screen-rules findings)
    (when (string-match-p (cdr rule) line)
      (cl-pushnew (car rule) findings :test #'equal))))

(defun omacs-sched-store--block-boundary (lines name parents)
  "Scan LINES to the end of literal block NAME or an enclosing PARENTS boundary."
  (let ((names (cons name parents)))
    (while (and lines
                (not (string-match-p omacs-sched-store--heading-re (car lines)))
                (not (and (string-match omacs-sched-store--block-re (car lines))
                          (string-equal-ignore-case (match-string 1 (car lines)) "end")
                          (string-empty-p (string-trim (match-string 3 (car lines))))
                          (member (downcase (match-string 2 (car lines))) names))))
      (setq lines (cdr lines)))
    lines))

(defun omacs-sched-store-screen (text)
  "Return the kinds of active Org found in TEXT, in detection order."
  (let ((case-fold-search t) (lines (split-string text "\n")) opened findings)
    (while lines
      (let* ((line (pop lines))
             (block (string-match omacs-sched-store--block-re line))
             (name (and block (downcase (match-string 2 line))))
             (begin (and name (string-equal-ignore-case (match-string 1 line) "begin")))
             (rest (and name (string-trim (match-string 3 line)))))
        (cond
         ((and opened (string-match-p omacs-sched-store--heading-re line))
          (cl-pushnew "unclosed-block" findings :test #'equal)
          (setq opened nil)
          (setq findings (omacs-sched-store--screen-line line findings)))
         ((and (not begin) name (string-empty-p rest) (member name opened))
          (unless (equal name (car opened))
            (cl-pushnew "unclosed-block" findings :test #'equal))
          (setq opened (cdr (member name opened))))
         ((and begin (member name '("src" "example")))
          (when (and (equal name "src")
                     (not (string-match-p (rx string-start (* (any "A-Za-z0-9+_-")) string-end) rest)))
            (cl-pushnew "header-argument" findings :test #'equal))
          (let ((end (omacs-sched-store--block-boundary lines name opened)))
            (if (and end
                     (string-match-p (concat (rx bol (* (any " \t")) "#+end_")
                                             name (rx (* (any " \t")) eol))
                                     (car end)))
                (setq lines (cdr end))
              (cl-pushnew "unclosed-block" findings :test #'equal)
              (while (not (eq lines end))
                (setq findings (omacs-sched-store--screen-line (pop lines) findings))))))
         ((and begin (member name omacs-sched-store--block-names))
          ;; Unlike literal blocks, greater blocks parse the Org inside them.
          (when (member name opened) (cl-pushnew "unclosed-block" findings :test #'equal))
          (push name opened))
         (t
          (setq findings (omacs-sched-store--screen-line line findings))))))
    (when opened (cl-pushnew "unclosed-block" findings :test #'equal))
    (nreverse findings)))

(defun omacs-sched-store-example-block (text)
  "Wrap TEXT in an example block using Org's comma-escaping rule."
  (concat "#+begin_example\n"
          (replace-regexp-in-string (rx bol (* (any " \t")) (group (* ",") (or "*" "#+")))
                                    ",\\1" text nil nil 1)
          "\n#+end_example\n"))

(defun omacs-sched-store-demote (text)
  "Add one star to every Org heading in TEXT."
  (replace-regexp-in-string omacs-sched-store--heading-re "*\\&" text))

(defun omacs-sched-store--screen-notice (kinds text)
  "Return TEXT in an example block with a notice naming KINDS."
  (concat "Screened Org: " (string-join kinds ", ") "\n\n"
          (omacs-sched-store-example-block text)))

(defun omacs-sched-store--finish (header title status activity kinds body)
  "Format a final run with HEADER, TITLE, STATUS, ACTIVITY, KINDS and BODY."
  (let ((properties (cl-remove-if (lambda (pair) (member (car pair) '("STATUS" "SCREENED" "ACTIVITY")))
                                  header)))
    (push (cons "STATUS" status) properties)
    (when activity (push '("ACTIVITY" . "yes") properties))
    (when kinds (push (cons "SCREENED" (string-join kinds " ")) properties))
    (concat (omacs-sched-store--run-prefix properties title)
            (when activity (concat ":ACTIVITY:\n" (apply #'concat activity) ":END:\n\n"))
            body
            (unless (or (string-empty-p body) (string-suffix-p "\n" body)) "\n")
            omacs-sched-store--form-feed)))

(defun omacs-sched-store-final-text (header title status items)
  "Format the final run with HEADER, TITLE, STATUS and the ordered ITEMS."
  (let ((ok (equal status "ok")) final-message activity body findings)
    (when ok
      (dolist (item items)
        (when (eq (plist-get item :kind) 'message) (setq final-message item))))
    (dolist (item items)
      (let* ((message-p (eq (plist-get item :kind) 'message))
             (trail-p (or (not message-p) (and ok (not (eq item final-message)))))
             (text (plist-get item :text))
             (time (plist-get item :time)))
        (if trail-p
            (let* ((line (omacs-sched-store--one-line text))
                   (kinds (omacs-sched-store-screen line))
                   (trail (omacs-sched-store-trail-line
                           time (cond (kinds "(screened)") (message-p (concat "note: " line)) (t line)))))
              (dolist (kind kinds) (cl-pushnew kind findings :test #'equal))
              (if ok (push trail activity) (push trail body)))
          (let ((kinds (omacs-sched-store-screen text)))
            (dolist (kind kinds) (cl-pushnew kind findings :test #'equal))
            (push (if kinds (omacs-sched-store--screen-notice kinds text) text) body)
            (unless (or ok (string-suffix-p "\n\n" (car body)))
              (push (if (string-suffix-p "\n" (car body)) "\n" "\n\n") body))))))
    (omacs-sched-store--finish header title status (nreverse activity) (nreverse findings)
                              (apply #'concat (nreverse body)))))

(defun omacs-sched-store--read-run-text (text attributes)
  "Parse run TEXT and attach file ATTRIBUTES to the returned record."
  (let* ((drawer (omacs-sched-store--drawer text))
         (header (plist-get drawer :properties))
         (position (plist-get drawer :end))
         (status (omacs-sched-store-header-get header "STATUS"))
         (final (and (member status omacs-sched-store--finished-statuses) t))
         (case-fold-search nil))
    (when (and (or final (equal status omacs-sched-store--running)) position
               (eq position (string-match (rx "#+title: " (group (* nonl)) "\n\n") text position)))
      (let ((title (match-string 1 text))
            (body (substring text (match-end 0)
                             (when (and final (string-suffix-p omacs-sched-store--form-feed text))
                               (- (length text) (length omacs-sched-store--form-feed))))))
        (list :header header :title title :body body :final final
              :inode (file-attribute-inode-number attributes) :size (file-attribute-size attributes))))))

(defun omacs-sched-store-read-run (file)
  "Return a snapshot of FILE's header, title and body, or nil."
  (condition-case nil
      (let (answer done)
        (while (not done)
          (let ((before (file-attributes file)))
            (if (not before)
                (setq done t)
              (let* ((text (omacs-sched-store--read-text file (file-attribute-size before)))
                     (after (file-attributes file)))
                (when (and after (equal (file-attribute-file-identifier before)
                                        (file-attribute-file-identifier after)))
                  (setq answer (omacs-sched-store--read-run-text text before)
                        done t))))))
        answer)
    (file-error nil)))

(defun omacs-sched-store-close-left-run (file)
  "Close the unfinished run FILE as interrupted, keeping its readable text."
  (when-let* ((run (omacs-sched-store-read-run file))
              ((not (plist-get run :final))))
    (let* ((body (plist-get run :body))
           (end (length body)))
      ;; UTF-8 decoding leaves bytes of an incomplete last character raw.
      (while (and (> end 0) (eq (char-charset (aref body (1- end))) 'eight-bit))
        (cl-decf end))
      (unless (= end (length body)) (setq body (substring body 0 end)))
      (let ((kinds (omacs-sched-store-screen body)))
        (omacs-sched-store-replace-run
         file (omacs-sched-store--finish
               (plist-get run :header) (plist-get run :title) "interrupted" nil kinds
               (if kinds (omacs-sched-store--screen-notice kinds body) body))))
      t)))

;;; Heartbeat, projections and retention

(defun omacs-sched-store-heartbeat-file ()
  "Return the absolute path of the local daemon's heartbeat file."
  (expand-file-name "heartbeat.eld" (omacs-sched-store-state-directory)))

(defun omacs-sched-store--heartbeat-p (value)
  "Return non-nil when VALUE is a well-formed heartbeat record."
  (let ((length (proper-list-p value)))
    (and length (zerop (% length 2))
         (eql (plist-get value :version) 1)
         (stringp (plist-get value :host))
         (integerp (plist-get value :pid))
         (> (plist-get value :pid) 0)
         (or (null (plist-get value :boot)) (stringp (plist-get value :boot)))
         (numberp (plist-get value :started))
         (numberp (plist-get value :tick))
         (stringp (plist-get value :socket))
         (stringp (plist-get value :store))
         (memq (plist-get value :store-found) '(t nil))
         (or (null (plist-get value :budget-left)) (numberp (plist-get value :budget-left)))
         (cl-every (lambda (key)
                     (let ((names (plist-get value key)))
                       (and (proper-list-p names) (cl-every #'stringp names))))
                   '(:queue :kept))
         (let ((running (plist-get value :running)))
           (and (proper-list-p running)
                (cl-every (lambda (entry)
                            (and (consp entry) (stringp (car entry)) (stringp (cdr entry))))
                          running)))
         (let ((dropped (plist-get value :dropped)))
           (and (proper-list-p dropped)
                (cl-every (lambda (entry)
                            (pcase entry
                              (`(,(pred stringp) ,(pred integerp) ,reason)
                               (memq reason '(missed overlap budget suspended changed)))))
                          dropped))))))

(defun omacs-sched-store-read-heartbeat ()
  "Read one heartbeat plist without evaluating it, or return nil."
  (condition-case nil
      (let* ((text (omacs-sched-store--read-text (omacs-sched-store-heartbeat-file)))
             (form (let ((read-circle nil)
                         (read-symbol-shorthands nil))
                     (read-from-string text))))
        (when (and (string-blank-p (substring text (cdr form)))
                   (omacs-sched-store--heartbeat-p (car form)))
          (car form)))
    (error nil)))

(defun omacs-sched-store-write-heartbeat (plist)
  "Publish the heartbeat PLIST by atomic replacement."
  (let ((print-length nil) (print-level nil) (print-circle nil)
        (print-escape-newlines t))
    (omacs-sched-store--atomic-write (omacs-sched-store-heartbeat-file)
                                     (concat (prin1-to-string plist) "\n") t)))

(defun omacs-sched-store-heartbeat-status (heartbeat)
  "Return \\='up, \\='down or \\='stalled for HEARTBEAT."
  (let* ((boot (plist-get heartbeat :boot))
         (pid (plist-get heartbeat :pid))
         (tick (plist-get heartbeat :tick))
         (attributes (and (stringp boot) (equal boot (omacs-sched-store-boot-id))
                          (integerp pid) (> pid 0) (process-attributes pid))))
    (cond
     ((or (not attributes) (equal (alist-get 'state attributes) "Z") (not (numberp tick))) 'down)
     ((<= 0 (- (omacs-sched-now) tick) 150) 'up)
     (t 'stalled))))

(defun omacs-sched-store--status (run)
  "Return the list status of finished or left-behind RUN."
  (let ((status (omacs-sched-store--run-get run "STATUS")))
    (cond
     ((not status) 'new)
     ((equal status omacs-sched-store--running) 'interrupted)
     ((and (equal status "ok")
           (> (string-to-number (or (omacs-sched-store--run-get run "DENIED") "0")) 0)) 'denied)
     (t (intern status)))))

(defun omacs-sched-store--newest-finished (runs count)
  "Return at most COUNT of this host's newest finished RUNS."
  (let (finished)
    (while (and runs (> count 0))
      (let ((run (pop runs)))
        (when (and (omacs-sched-store--local-run-p run)
                   (not (equal (omacs-sched-store--run-get run "STATUS") omacs-sched-store--running)))
          (push run finished)
          (cl-decf count))))
    (nreverse finished)))

(defun omacs-sched-store--suspended-p (task runs)
  "Return non-nil when TASK is suspended according to RUNS."
  (when (and omacs-sched-suspend-after (> omacs-sched-suspend-after 0))
    (let ((finished (omacs-sched-store--newest-finished runs omacs-sched-suspend-after))
          (edited (or (omacs-sched-task-mtime task) 0)))
      (and (= (length finished) omacs-sched-suspend-after)
           (cl-every
            (lambda (run)
              (when-let* ((started (omacs-sched-store--run-time run "STARTED")))
                (and (> started edited)
                     (omacs-sched-store--run-time run "SLOT")
                     (member (omacs-sched-store--run-get run "TRIGGER") '("schedule" "catch-up"))
                     (member (omacs-sched-store--run-get run "STATUS") '("failed" "timeout" "budget")))))
            finished)))))

(defun omacs-sched-store-suspended-p (task)
  "Return non-nil when TASK's recent scheduled failures suspend it."
  (and omacs-sched-suspend-after
       (omacs-sched-store--suspended-p task (omacs-sched-store-runs (omacs-sched-task-id task)))))

(defun omacs-sched-store--next (task runs)
  "Return TASK's next slot that can run (or manual), accounting for RUNS.
A suspended task has none, since its slots are dropped."
  (let ((schedule (omacs-sched-task-schedule task)))
    (when (and schedule (omacs-sched-store-task-valid-p task))
      (cond
       ((eq (omacs-sched-time-schedule-kind schedule) 'manual) 'manual)
       ((and (omacs-sched-task-enabled task)
             (omacs-sched-store-host-allowed-p task)
             (not (omacs-sched-store--suspended-p task runs)))
        (let* ((latest (omacs-sched-store--latest-slot-run runs))
               (slot (and latest (omacs-sched-store--run-time latest "SLOT"))))
          (omacs-sched-time-next schedule (max (omacs-sched-now) (or slot 0)
                                               (or (omacs-sched-task-mtime task) 0)))))))))

(defun omacs-sched-store-row (task heartbeat)
  "Return the list row for TASK using the live state in HEARTBEAT."
  (let* ((id (omacs-sched-task-id task))
         (runs (omacs-sched-store-runs id))
         (named (cdr (assoc id (plist-get heartbeat :running))))
         (queued (member id (plist-get heartbeat :queue)))
         (up (and (or named queued) (eq (omacs-sched-store-heartbeat-status heartbeat) 'up)))
         (manual (and (omacs-sched-task-schedule task)
                      (eq (omacs-sched-time-schedule-kind (omacs-sched-task-schedule task)) 'manual)))
         live last)
    (dolist (run runs)
      (if (and (equal (omacs-sched-store--run-get run "STATUS") omacs-sched-store--running)
               (if (omacs-sched-store--local-run-p run)
                   (and up (equal named (plist-get run :id)))
                 t))
          (when (or (not live) (omacs-sched-store--local-run-p run))
            (setq live run))
        (unless last (setq last run))))
    (list :task task
          :status (cond (live 'running)
                        ((and up queued) 'queued)
                        ((not (omacs-sched-store-task-valid-p task)) 'invalid)
                        ((omacs-sched-store--suspended-p task runs) 'suspended)
                        ((and (not manual) (not (omacs-sched-task-enabled task))) 'disabled)
                        (t (omacs-sched-store--status last)))
          :run live
          :run-host (when (and live (not (omacs-sched-store--local-run-p live)))
                      (omacs-sched-store--run-get live "HOST"))
          :since (and live (omacs-sched-store--run-time live "STARTED"))
          :last last
          :next (omacs-sched-store--next task runs))))

(defun omacs-sched-store--todays-run-p (run day)
  "Return non-nil if RUN started on local calendar DAY."
  (when-let* ((started (omacs-sched-store--run-time run "STARTED")))
    (equal day (format-time-string "%Y-%m-%d" started))))

(defun omacs-sched-store-day-cost ()
  "Return this host's recorded spend on the current local day."
  (let ((day (format-time-string "%Y-%m-%d" (omacs-sched-now)))
        (units 0))
    (dolist (id (omacs-sched-store-run-task-ids))
      (dolist (run (omacs-sched-store-runs id))
        (when (and (omacs-sched-store--local-run-p run) (omacs-sched-store--todays-run-p run day))
          (cl-incf units (or (omacs-sched-store--usd-units (omacs-sched-store--run-get run "COST")) 0)))))
    (/ units 10000.0)))

(defun omacs-sched-store--delete-state-directory (directory)
  "Remove a generated state DIRECTORY without following a symbolic link."
  (if (omacs-sched-store--directory-link-p directory)
      (delete-file (directory-file-name directory))
    (when (file-directory-p directory)
      (delete-directory directory t))))

(defun omacs-sched-store--delete-run (task-id run)
  "Delete RUN and its local state for TASK-ID, but not its omp session."
  (let* ((state-directory (omacs-sched-store-run-state-directory task-id (plist-get run :id)))
         (task-state (file-name-directory (directory-file-name state-directory))))
    (delete-file (plist-get run :file))
    (unless (omacs-sched-store--directory-link-p task-state)
      (omacs-sched-store--delete-state-directory state-directory))))

(defun omacs-sched-store-prune (task)
  "Remove TASK's excess finished local runs, returning their run ids."
  (let* ((id (omacs-sched-task-id task))
         (keep (or (omacs-sched-task-keep task) omacs-sched-keep-runs))
         (runs (omacs-sched-store-runs id))
         (finished (omacs-sched-store--newest-finished runs (length runs)))
         (latest (omacs-sched-store--latest-slot-run runs))
         (ok (cl-find-if (lambda (run) (equal (omacs-sched-store--run-get run "STATUS") "ok")) finished))
         (day (and omacs-sched-daily-budget (format-time-string "%Y-%m-%d" (omacs-sched-now))))
         removed)
    (dolist (run (reverse (nthcdr (max keep (or omacs-sched-suspend-after 0)) finished)))
      (unless (or (eq run latest) (eq run ok) (and day (omacs-sched-store--todays-run-p run day)))
        (omacs-sched-store--delete-run id run)
        (push (plist-get run :id) removed)))
    (nreverse removed)))

(defun omacs-sched-store--remove-empty (directory)
  "Delete DIRECTORY if it exists and is empty."
  (when (and (file-directory-p directory)
             (not (omacs-sched-store--directory-link-p directory))
             (not (directory-files directory nil directory-files-no-dot-files-regexp)))
    (delete-directory directory)))

(defun omacs-sched-store-purge (task-id &optional protected-id)
  "Purge TASK-ID's local runs and state, leaving PROTECTED-ID if set."
  (let ((count 0)
        (state (expand-file-name (concat "runs/" task-id "/") (omacs-sched-store-state-directory))))
    (dolist (run (omacs-sched-store-runs task-id))
      (when (and (omacs-sched-store--local-run-p run)
                 (not (equal (plist-get run :id) protected-id)))
        (delete-file (plist-get run :file))
        (cl-incf count)))
    (omacs-sched-store--remove-empty (omacs-sched-store-runs-directory task-id))
    (cond
     ((not protected-id) (omacs-sched-store--delete-state-directory state))
     ((and (not (omacs-sched-store--directory-link-p state)) (file-directory-p state))
      (dolist (entry (directory-files state nil directory-files-no-dot-files-regexp))
        (unless (equal entry protected-id)
          (omacs-sched-store--delete-state-directory (expand-file-name entry state))))))
    count))

(defun omacs-sched-store-run-task-ids ()
  "Return the task IDs of run directories in the store."
  (let ((directory (expand-file-name "runs/" (omacs-sched-store-directory)))
        (case-fold-search nil))
    (condition-case nil
        (cl-remove-if-not (lambda (id)
                            (let ((path (expand-file-name id directory)))
                              (and (not (file-symlink-p path)) (file-directory-p path))))
                          (directory-files directory nil omacs-sched-store--uuid-re))
      (file-error nil))))

(defun omacs-sched-store-orphan-run-directories ()
  "Return task IDs that have a run directory but no definition."
  (let ((ids (make-hash-table :test #'equal)))
    (dolist (task (omacs-sched-store-tasks))
      (puthash (omacs-sched-task-id task) t ids))
    (cl-remove-if (lambda (id) (gethash id ids)) (omacs-sched-store-run-task-ids))))

(provide 'omacs-sched-store)
;;; omacs-sched-store.el ends here
