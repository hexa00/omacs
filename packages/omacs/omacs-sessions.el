;;; omacs-sessions.el --- Start, stop, and pick omp sessions  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Antoine Tremblay
;; SPDX-License-Identifier: GPL-3.0-or-later

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Read-only metadata for the resume picker.  The store can be changed
;; with `omacs-sessions-directory'.  `omacs-sessions-bucket-name' ports
;; omp's path encoding; `omacs-sessions-read-file' and
;; `omacs-sessions-list' only inspect the first 4 KiB of each journal.
;; `omacs-sessions-leases' observes ownership in one bounded CLI call
;; for a list of files; `omacs-sessions-lease' checks one file afresh.

;; `omacs-ensure-session' starts a project's session on demand.
;; `omacs-new-session', `omacs-resume', `omacs-kill-session',
;; `omacs-rename-session', and `omacs-restart-session' are its commands.
;; `omacs-tree' displays the current journal in `omacs-tree-mode'.
;; `omacs-rewind', `omacs-branch', `omacs-fork' and `omacs-label' work
;; on tree entries and transcript user messages, or ask for a prompt.

;;; Code:

(require 'cl-lib)
(require 'omacs)
(require 'json)
(require 'omacs-session)
(require 'seq)
(require 'subr-x)

(declare-function omacs-show-conversation "omacs" (session &optional layout))
(declare-function omacs-hide-conversation "omacs" (session))
(declare-function omacs-menu-read-model "omacs-menu" (data &optional prompt with-thinking))
(declare-function omacs-composer-insert "omacs-composer" (session text &optional front images))
(declare-function omacs-transcript-element-at "omacs-transcript" (&optional position))
(declare-function omacs-element-kind "omacs-transcript" (element))
(declare-function omacs-element-data "omacs-transcript" (element))

(defconst omacs-sessions--prefix-bytes 4096)
(defconst omacs-sessions--title-slot-bytes 256)
(defconst omacs-sessions--picker-lease-seconds 0.75)
(defconst omacs-sessions--open-lease-seconds 3)

(defvar omacs-sessions--rows (make-hash-table :test #'equal)
  "Read-only row metadata keyed by absolute file name.")

(defun omacs-sessions--nonempty (value)
  (and (stringp value) (not (string-empty-p value)) value))

(defun omacs-sessions--temp-root ()
  ;; Node's os.tmpdir follows its environment, not `temporary-file-directory'.
  (if (eq system-type 'windows-nt)
      (or (omacs-sessions--nonempty (getenv "TEMP"))
          (omacs-sessions--nonempty (getenv "TMP"))
          (expand-file-name "temp" (or (getenv "SystemRoot")
                                        (getenv "windir") "C:/Windows")))
    (or (omacs-sessions--nonempty (getenv "TMPDIR"))
        (omacs-sessions--nonempty (getenv "TMP"))
        (omacs-sessions--nonempty (getenv "TEMP"))
        "/tmp")))

(defun omacs-sessions--canonical-directory (directory)
  (let ((path (directory-file-name (expand-file-name directory))))
    ;; omp uses the resolved spelling if the full path cannot be realpathed.
    (condition-case nil
        (if (file-exists-p path) (directory-file-name (file-truename path)) path)
      (file-error path))))

(defun omacs-sessions--path-equal-p (a b)
  (eq t (compare-strings a nil nil b nil nil (eq system-type 'windows-nt))))

(defun omacs-sessions--relative-within (base path)
  (if (omacs-sessions--path-equal-p base path)
      ""
    (let ((prefix (file-name-as-directory base)))
      (when (string-prefix-p prefix path (eq system-type 'windows-nt))
        (let ((relative (substring path (length prefix))))
          ;; omp rejects even an in-tree component starting with two dots.
          (unless (string-prefix-p ".." relative) relative))))))

(defun omacs-sessions--encode (path)
  (replace-regexp-in-string "[/\\\\:]" "-" path t t))

(defun omacs-sessions--bucket (canonical-root)
  ;; getDefaultSessionDirName in omp's session/session-paths.ts.  Temp
  ;; comes first because it can be inside home.  Never migrate buckets.
  (let* ((temp (omacs-sessions--canonical-directory (omacs-sessions--temp-root)))
         (tmp-relative (omacs-sessions--relative-within temp canonical-root)))
    (cond
     ((equal tmp-relative "") "-tmp")
     (tmp-relative (concat "-tmp-" (omacs-sessions--encode tmp-relative)))
     ((when-let* ((home (omacs-sessions--canonical-directory "~"))
                  (relative (omacs-sessions--relative-within home canonical-root)))
        (concat "-" (omacs-sessions--encode relative))))
     (t (let ((absolute (replace-regexp-in-string "\\`[/\\\\]" "" canonical-root)))
          (concat "--" (omacs-sessions--encode absolute) "--"))))))

(defun omacs-sessions-bucket-name (root)
  "Return the omp session bucket name for project directory ROOT."
  (omacs-sessions--bucket (omacs-sessions--canonical-directory root)))

(defun omacs-sessions--parse-json (text)
  (condition-case nil
      (json-parse-string text :null-object nil :false-object nil)
    (json-error nil)))

(defun omacs-sessions--next-record ()
  (let ((start (point)))
    (if (search-forward "\n" nil t)
        (omacs-sessions--parse-json
         (decode-coding-string (buffer-substring-no-properties start (1- (point)))
                               'utf-8-unix))
      ;; A prefix can end in the middle of a journal record or UTF-8 sequence.
      (goto-char (point-max))
      nil)))

(defun omacs-sessions--user-message-text (message &optional separator)
  "Extract MESSAGE's user text, joining blocks with SEPARATOR or a space."
  (when (equal (omacs-get message "role") "user")
    (let ((content (omacs-get message "content")))
      (cond
       ((stringp content) (omacs-sessions--nonempty content))
       ((vectorp content)
        (let (parts)
          (seq-doseq (block content)
            (when (equal (omacs-get block "type") "text")
              (when-let* ((text (omacs-sessions--nonempty (omacs-get block "text"))))
                (push text parts))))
          (when parts (string-join (nreverse parts) (or separator " ")))))))))

(defun omacs-sessions--user-text (record)
  (when (equal (omacs-get record "type") "message")
    (omacs-sessions--user-message-text (omacs-get record "message"))))

(defun omacs-sessions--metadata (file size)
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally file nil 0 (min size omacs-sessions--prefix-bytes))
    (goto-char (point-min))
    (let* ((first (omacs-sessions--next-record))
           (type (omacs-get first "type"))
           (slot-p (equal type "title"))
           (header (cond
                    ((equal type "session") first) ; Header-first legacy file.
                    ((or slot-p (= (point) (1+ omacs-sessions--title-slot-bytes)))
                     ;; A corrupt slot need not hide an intact header.
                     (omacs-sessions--next-record))))
           (header (and (equal (omacs-get header "type") "session") header))
           user-text)
      (when header
        (while (and (not user-text) (not (eobp)))
          (setq user-text (omacs-sessions--user-text (omacs-sessions--next-record)))))
      (list :id (omacs-sessions--nonempty (omacs-get header "id"))
            :timestamp (omacs-sessions--nonempty (omacs-get header "timestamp"))
            :cwd (omacs-sessions--nonempty (omacs-get header "cwd"))
            :title (and header (omacs-sessions--nonempty (omacs-get (if slot-p first header) "title")))
            :first-user-text user-text))))

(defun omacs-sessions--row (file attributes)
  ;; Avoid reading directories, symlinks, and special files such as FIFOs.
  (when (and attributes (= (aref (file-attribute-modes attributes) 0) ?-))
    (let ((size (file-attribute-size attributes))
          (mtime (file-attribute-modification-time attributes))
          (cached (gethash file omacs-sessions--rows)))
      (if (and cached (= size (plist-get cached :size))
               (equal mtime (plist-get cached :mtime)))
          cached
        (let ((row (list :file file :size size :mtime mtime)))
          (condition-case nil
              (puthash file (nconc row (omacs-sessions--metadata file size))
                       omacs-sessions--rows)
            ;; A transient I/O failure can clear without a size or mtime change.
            (file-error (nconc row (list :id nil :timestamp nil :cwd nil
                                         :title nil :first-user-text nil)))))))))

(defun omacs-sessions-read-file (file)
  "Return a read-only metadata plist for regular session FILE, or nil.
Keys are :file (absolute path), :id, :timestamp (as stored), :cwd,
:title, :first-user-text, :size (in bytes), and :mtime (an Emacs time
value).  An unreadable journal still has its path, size and date if
it can be statted; use its basename and mtime for display."
  (when (omacs-local-file-name-p file)
    (let* ((file (expand-file-name file))
           (attributes (condition-case nil (file-attributes file) (file-error nil))))
      (omacs-sessions--row file attributes))))

(defun omacs-sessions--directory-entries (directory pattern)
  (condition-case nil
      (directory-files-and-attributes directory t pattern t)
    (file-error nil)))

(defun omacs-sessions--buckets (store)
  (let (buckets)
    (dolist (entry (omacs-sessions--directory-entries store directory-files-no-dot-files-regexp))
      (when (eq (file-attribute-type (cdr entry)) t)
        (push (car entry) buckets)))
    buckets))

(defun omacs-sessions--pins (store)
  (let ((file (expand-file-name "session-pins.json" (file-name-directory store)))
        (pins (make-hash-table :test #'equal)))
    (when (file-regular-p file)
      (with-temp-buffer
        (set-buffer-multibyte nil)
        (condition-case nil
            (progn
              (insert-file-contents-literally file)
              (let ((ids (omacs-sessions--parse-json (decode-coding-string (buffer-string) 'utf-8-unix))))
                (when (vectorp ids)
                  (seq-doseq (id ids)
                    (when (stringp id) (puthash id t pins))))))
          (file-error nil))))
    pins))

(defun omacs-sessions--row-in-project-p (row root bucket-known-p)
  (let ((cwd (plist-get row :cwd)))
    (cond
     ;; Nothing can place a damaged row in a project outside its own bucket.
     ((not cwd) bucket-known-p)
     ((and (omacs-local-file-name-p cwd) (file-name-absolute-p cwd) (not (string-prefix-p "~" cwd)))
      (or (omacs-sessions--path-equal-p root (directory-file-name cwd))
          (omacs-sessions--path-equal-p root (omacs-sessions--canonical-directory cwd)))))))

(defun omacs-sessions-list (root &optional all-projects)
  "Return read-only session rows for ROOT in picker order.
Each row is a plist as returned by `omacs-sessions-read-file'.
Pinned ids come first, newest modification time first within each group.
With ALL-PROJECTS non-nil, skip the cwd filter and scan every bucket.
If ROOT's bucket is missing, scan every bucket for its header cwd."
  (let* ((store (directory-file-name (expand-file-name omacs-sessions-directory)))
         (root (unless all-projects (omacs-sessions--canonical-directory root)))
         (bucket (and root (expand-file-name (omacs-sessions--bucket root) store)))
         (bucket-exists-p (and bucket (file-directory-p bucket)))
         (directories (if bucket-exists-p (list bucket) (omacs-sessions--buckets store)))
         (pins (omacs-sessions--pins store))
         rows)
    (dolist (directory directories)
      (dolist (entry (omacs-sessions--directory-entries directory "\\.jsonl\\'"))
        (when-let* ((row (omacs-sessions--row (car entry) (cdr entry))))
          (when (or all-projects (omacs-sessions--row-in-project-p row root bucket-exists-p))
            (push row rows)))))
    (sort rows
          (lambda (a b)
            (let ((a-pinned (gethash (plist-get a :id) pins))
                  (b-pinned (gethash (plist-get b :id) pins))
                  (a-time (plist-get a :mtime))
                  (b-time (plist-get b :mtime)))
              (cond
               ((not (eq a-pinned b-pinned)) a-pinned)
               ((time-equal-p a-time b-time)
                (string< (plist-get a :file) (plist-get b :file)))
               (t (time-less-p b-time a-time))))))))

(defun omacs-sessions--lease-report (ids seconds)
  (when ids
    (with-temp-buffer
      (let ((output (current-buffer)))
        (with-temp-buffer
          (let ((default-directory (file-name-as-directory (expand-file-name "~")))
                (deadline (+ (float-time) seconds))
                process)
            (unwind-protect
                (condition-case nil
                    (progn
                      (setq process
                            (make-process :name "omacs-session-lease" :buffer output
                                          :stderr (current-buffer) :connection-type 'pipe
                                          :coding 'utf-8-unix :noquery t :sentinel #'ignore
                                          :command (append (list omacs-omp-program "session" "lease" "--json" "--") ids)))
                      (let (remaining)
                        (while (and (> (setq remaining (- deadline (float-time))) 0)
                                    (accept-process-output process remaining))))
                      (when (and (eq (process-status process) 'exit)
                                 (zerop (process-exit-status process)))
                        (with-current-buffer output
                          (omacs-sessions--parse-json (buffer-string)))))
                  (file-error nil))
              (when (and process (process-live-p process)) (delete-process process)))))))))

(defun omacs-sessions-leases (files)
  "Return a hash table of observed leases for session FILES.
Keys are the supplied file names; values are `held', `free' or
`unknown'.  Check all known header ids with one `omp session lease'
process and a shared time limit.  A missing id, timeout or failed probe
is `unknown', not `free'.  No lease is taken and nothing is written."
  (omacs-sessions--leases files omacs-sessions--picker-lease-seconds))

(defun omacs-sessions--leases (files seconds)
  (let ((leases (make-hash-table :test #'equal))
        (by-id (make-hash-table :test #'equal))
        ids)
    (dolist (file files)
      (let ((id (plist-get (omacs-sessions-read-file file) :id)))
        (puthash file 'unknown leases)
        (when (and id (not (string-search "\0" id)))
          (unless (gethash id by-id) (push id ids))
          (push file (gethash id by-id)))))
    (let* ((report (omacs-sessions--lease-report ids seconds))
           (held (omacs-get report "held"))
           (unknown (omacs-get report "unknown")))
      (when (and (vectorp held) (vectorp unknown))
        (let ((states (make-hash-table :test #'equal)))
          (seq-doseq (id held) (puthash id 'held states))
          (seq-doseq (id unknown) (puthash id 'unknown states))
          (maphash (lambda (id paths)
                     (let ((status (gethash id states 'free)))
                       (dolist (file paths) (puthash file status leases))))
                   by-id))))
    leases))

(defun omacs-sessions-lease (file)
  "Observe FILE's current lease as `held', `free' or `unknown'."
  (gethash file (omacs-sessions--leases (list file) omacs-sessions--open-lease-seconds)))

;; Commands

(defun omacs-sessions--continue-p ()
  (pcase omacs-start-behavior
    ('continue t)
    ('ask (y-or-n-p "Continue the last omp session in this project? "))))

(defun omacs-ensure-session (&optional root)
  "Return the current session of ROOT, including one stopped on a journal.
ROOT defaults to the current buffer's project.  With no current session or
after a file-less failure, start one according to `omacs-start-behavior'."
  (let* ((root (or root (omacs-project-root)))
         (current (omacs-session-current root)))
    (cond
     ((not current)
      (omacs-session-start root :continue (omacs-sessions--continue-p)))
     ((and (eq (omacs-session-activity current) 'stopped)
           (not (omacs-session-file current)))
      (omacs-session-retry-start current (omacs-sessions--continue-p)))
     (t current))))

(defun omacs-sessions--reusable-p (session)
  (or (omacs-session-idle-p session)
      (and (omacs-session-live-p session)
           (not (omacs-session-startup-ready session))
           (not (omacs-session-stopping session))
           (memq (omacs-session-activity session) '(starting idle)))))

;;;###autoload
(defun omacs-new-session (&optional separate)
  "Start a new conversation for this project and show it.
With prefix argument SEPARATE, or when the current process is busy,
start a new process.  Otherwise reuse a live idle or starting process.
If the current conversation is stopped, replace its displayed pair."
  (interactive "P")
  (let* ((current (omacs-session-for-buffer))
         (reuse (and (not separate) (omacs-sessions--reusable-p current)))
         (session (if reuse current
                    (omacs-session-start (if current (omacs-session-root current)
                                           (omacs-project-root))))))
    (when reuse (omacs-session-request session "new_session"))
    (when (and current (eq (omacs-session-activity current) 'stopped))
      (omacs-hide-conversation current))
    (omacs-show-conversation session)
    session))

(defun omacs-sessions--open-row (session)
  (let* ((file (omacs-session-file session))
         (journal (and file (omacs-sessions-read-file file))))
    (list :session session :file file :id (omacs-session-id session)
          :cwd (omacs-session-cwd session)
          :title (or (omacs-sessions--nonempty (omacs-session-name session))
                     (plist-get journal :title))
          :first-user-text (or (plist-get journal :first-user-text)
                               (seq-some (lambda (message)
                                           (omacs-sessions--user-message-text (omacs-message-data message)))
                                         (omacs-session-messages session)))
          :mtime (or (plist-get journal :mtime) (omacs-session-activity-since session))
          :size (or (plist-get journal :size) 0))))

(defun omacs-sessions--in-scope-p (session root all-projects)
  (or all-projects
      (omacs-sessions--path-equal-p root (omacs-sessions--canonical-directory (omacs-session-root session)))
      (omacs-sessions--path-equal-p root (omacs-sessions--canonical-directory (omacs-session-cwd session)))))

(defun omacs-sessions--picker-rows (root all-projects)
  (let ((open-files (make-hash-table :test #'equal))
        (open-ids (make-hash-table :test #'equal))
        (root (omacs-sessions--canonical-directory root))
        open saved)
    (dolist (session (omacs-sessions t))
      (when (and (or (omacs-session-live-p session) (omacs-session-file session))
                 (omacs-sessions--in-scope-p session root all-projects))
        (let ((row (omacs-sessions--open-row session)))
          (when-let* ((file (plist-get row :file))) (puthash file t open-files))
          (when-let* ((id (plist-get row :id))) (puthash id t open-ids))
          (push row open))))
    (dolist (row (omacs-sessions-list root all-projects))
      (unless (or (gethash (plist-get row :file) open-files) (gethash (plist-get row :id) open-ids))
        (push row saved)))
    (nconc (nreverse open) (nreverse saved))))

(defun omacs-sessions--row-title (row)
  (string-trim
   (replace-regexp-in-string
    "[[:space:]]+" " "
    (or (plist-get row :title) (plist-get row :first-user-text)
        (when-let* ((file (plist-get row :file))) (file-name-nondirectory file))
        (when-let* ((session (plist-get row :session))) (omacs-session-label session))))))

(defun omacs-sessions--row-age (mtime now)
  (if (not mtime) "unknown age"
    (let ((age (max 0 (floor (float-time (time-subtract now mtime))))))
      (cond ((>= age 86400) (format "%dd ago" (/ age 86400)))
            ((>= age 3600) (format "%dh ago" (/ age 3600)))
            ((>= age 60) (format "%dm ago" (/ age 60)))
            (t (format "%ds ago" age))))))

(defun omacs-sessions--row-annotation (row now leases all-projects)
  (let ((session (plist-get row :session))
        (cwd (plist-get row :cwd)))
    (concat
     "  " (omacs-sessions--row-age (plist-get row :mtime) now)
     "  " (file-size-human-readable (plist-get row :size)) "B"
     (cond ((omacs-session-live-p session) "  live")
           (session "  stopped")
           ((eq (gethash (plist-get row :file) leases) 'held) "  in use"))
     (when (and all-projects cwd) (concat "  " (abbreviate-file-name cwd))))))

(defun omacs-sessions--read (root all-projects current)
  (let* ((rows (omacs-sessions--picker-rows root all-projects))
         (leases (omacs-sessions-leases
                  (delq nil (mapcar (lambda (row) (unless (plist-get row :session)
                                                   (plist-get row :file)))
                                    rows))))
         (by-label (make-hash-table :test #'equal))
         (now (current-time))
         candidates)
    (unless rows (user-error "No omp sessions found"))
    (dolist (row rows)
      (let* ((title (omacs-sessions--row-title row))
             (label title)
             (number 1))
        (while (gethash label by-label)
          (setq label (format "%s <%d>" title (cl-incf number))))
        (puthash label row by-label)
        (push (propertize label 'omacs-session-target
                          (list :row row :show (apply-partially #'omacs-sessions--show-row
                                                              current root all-projects row)))
              candidates)))
    (setq candidates (nreverse candidates))
    (gethash
     (completing-read
      "Resume omp session: "
      (lambda (string predicate action)
        (if (eq action 'metadata)
            `(metadata
              (category . omacs-session)
              (display-sort-function . identity)
              (cycle-sort-function . identity)
              (annotation-function
               . ,(lambda (label)
                    (omacs-sessions--row-annotation (gethash label by-label) now leases all-projects)))
              (group-function
               . ,(lambda (label transform)
                    (if transform label
                      (let ((session (plist-get (gethash label by-label) :session)))
                        (cond ((omacs-session-live-p session) "Live")
                              (session "Stopped")
                              (t "Saved")))))))
          (complete-with-action action candidates string predicate)))
      nil t)
     by-label)))

(defun omacs-sessions--resume-root (root row)
  (let ((cwd (plist-get row :cwd)))
    (if (and (omacs-local-file-name-p cwd) (file-name-absolute-p cwd)
             (not (string-prefix-p "~" cwd)) (file-directory-p cwd))
        cwd
      root)))

(defun omacs-sessions--start-saved (root row &optional model)
  (let* ((file (plist-get row :file))
         (session (omacs-session-start
                   (omacs-sessions--resume-root root row) :resume file
                   :model (or model omacs-default-model))))
    (omacs-show-conversation session)
    session))

(defun omacs-sessions--resume-error (session text)
  (omacs-session-notify session 'notice (list :level 'error :source "switch_session" :text text))
  (message "omacs: %s" text))

(defun omacs-sessions--retry-switch (session connection id root row data refusal)
  ;; The picker runs outside the filter, which must continue receiving frames.
  (condition-case err
      (when-let* ((model (omacs-menu-read-model data (concat refusal "; choose a model: "))))
        (if (and (eq connection (omacs-session-rpc session))
                 (equal id (omacs-session-id session)) (omacs-session-idle-p session))
            (omacs-sessions--switch session root row model)
          (omacs-sessions--start-saved
           root row (concat (plist-get model :provider) "/" (plist-get model :modelId)))))
    (quit (message "omacs: resume cancelled"))
    (error (omacs-sessions--resume-error session (error-message-string err)))))

(defun omacs-sessions--switch (session root row &optional model)
  (let ((connection (omacs-session-rpc session))
        (id (omacs-session-id session))
        (file (plist-get row :file)))
    (omacs-session-request
     session "switch_session"
     (if model
         (list :sessionPath file :provider (plist-get model :provider)
               :modelId (plist-get model :modelId))
       (list :sessionPath file))
     :else
     (lambda (text response)
       (when response
         (if (and (not model) (stringp text) (string-prefix-p "Could not restore model " text))
             (omacs-session-request
              session "get_model_picker" nil
              :then (lambda (data _response)
                      (run-at-time 0 nil #'omacs-sessions--retry-switch session connection id
                                   root row data text))
              :else (lambda (error response)
                      (when response (omacs-sessions--resume-error session error))))
           (omacs-sessions--resume-error session text)))))))

(defun omacs-sessions--confirm-lease (file)
  (pcase (omacs-sessions-lease file)
    ('free t)
    ('held (yes-or-no-p
            "Another omp owns this session.  Open it and continue in a copy on first write? "))
    (_ (yes-or-no-p
        "Could not check whether another omp owns this session.  Open it anyway? "))))

(defun omacs-sessions--show-row (current root all-projects row)
  "Show ROW with the original picker context CURRENT, ROOT and ALL-PROJECTS."
  (let ((file (plist-get row :file))
        (session (plist-get row :session)))
    (cond
     (session
      (omacs-show-conversation session)
      session)
     ((omacs-sessions--confirm-lease file)
      (if (and (not all-projects) (omacs-sessions--reusable-p current))
          (progn
            ;; Capture the connection and its session id only after startup.
            (if (omacs-session-startup-ready current)
                (omacs-sessions--switch current root row)
              (omacs-session-defer current (lambda () (omacs-sessions--switch current root row))))
            (omacs-show-conversation current)
            current)
        (omacs-sessions--start-saved root row))))))

;;;###autoload
(defun omacs-resume (&optional all-projects)
  "Pick and show a live, stopped, or saved omp session for this project.
With prefix argument ALL-PROJECTS, include other projects and open
a saved choice in a separate process.  A busy process is never reused.
Choosing a stopped conversation shows it without restarting it."
  (interactive "P")
  (let* ((current (omacs-session-for-buffer))
         (root (if current (omacs-session-root current) (omacs-project-root))))
    (when-let* ((row (omacs-sessions--read root all-projects current)))
      (omacs-sessions--show-row current root all-projects row))))

(defun omacs-sessions--require-session (session)
  (or session (omacs-session-for-buffer) (user-error "No omp session for this project")))

(defun omacs-sessions--require-live (session)
  (let ((session (omacs-sessions--require-session session)))
    (unless (omacs-session-live-p session) (user-error "The omp session is stopped"))
    session))

;;;###autoload
(defun omacs-kill-session (&optional session)
  "Stop and forget SESSION without deleting its journal or draft.
SESSION defaults to the conversation of the current buffer or project."
  (interactive)
  (omacs-session-stop (omacs-sessions--require-session session)
                      (lambda (stopped _description)
                        (omacs-session-forget stopped))))

;;;###autoload
(defun omacs-rename-session (name &optional session)
  "Set SESSION's persisted name to NAME.
SESSION defaults to the conversation of the current buffer or project."
  (interactive
   (let ((session (omacs-sessions--require-live nil)))
     (list (read-string "Name this omp session: " (omacs-session-name session)) session)))
  (let ((session (omacs-sessions--require-live session))
        (name (string-trim name)))
    (when (string-empty-p name) (user-error "The session name cannot be empty"))
    (omacs-session-request session "set_session_name" (list :name name))))

(defun omacs-sessions--restart-after-stop (session)
  (condition-case err
      (omacs-session-restart session)
    (error
     (let ((text (error-message-string err)))
       (omacs-session-notify session 'notice (list :level 'error :source 'restart :text text))
       (message "omacs: %s" text)))))

;;;###autoload
(defun omacs-restart-session (&optional session)
  "Restart omp on SESSION's journal without resending any prompts.
If SESSION has stopped without a journal, try starting omp again instead,
according to `omacs-start-behavior'.  Preserve the unsent draft.
SESSION defaults to the conversation of the current buffer or project."
  (interactive)
  (let ((session (omacs-sessions--require-session session)))
    (cond
     ((omacs-session-live-p session)
      (unless (omacs-session-file session) (user-error "No saved session file to restart"))
      (omacs-session-stop
       session (lambda (stopped _description)
                 ;; Let the old connection finish failing pending requests first.
                 (run-at-time 0 nil #'omacs-sessions--restart-after-stop stopped))))
     ((omacs-session-file session) (omacs-session-restart session))
     (t (omacs-session-retry-start session (omacs-sessions--continue-p))))
    (omacs-show-conversation session)
    session))

;; Conversation tree

(defvar-local omacs-sessions--tree-request nil)

(defvar-keymap omacs-tree-mode-map
  :doc "Keymap for the session tree."
  "RET" #'omacs-rewind
  "B" #'omacs-branch
  "F" #'omacs-fork
  "L" #'omacs-label
  "g" #'omacs-sessions--tree-refresh-command)

(define-derived-mode omacs-tree-mode special-mode "Om Tree"
  "Inspect the prompts and current leaf of an omp conversation."
  (setq-local omacs-buffer-kind 'tree
              header-line-format " Session tree   RET Rewind   B Branch   F Fork   L Label"
              truncate-lines t))

(defun omacs-sessions--tree-ready (session)
  "Return SESSION if available for tree commands, or signal a user error."
  (let ((session (omacs-sessions--require-live session)))
    (unless (and (omacs-session-startup-ready session)
                 (not (omacs-session-sync session))
                 (zerop (omacs-session-transitions session))
                 (not (omacs-session-stopping session)))
      (user-error "The omp conversation is not ready for tree commands"))
    session))

(defun omacs-sessions--walk-tree (data function)
  "Call FUNCTION with each node of DATA, its entry and its displayed depth.
Only user messages contribute to the outline's indentation."
  (let ((nodes (omacs-get data "tree")) (index 0) (depth 0) pending)
    (while (or (< index (length nodes)) pending)
      (if (>= index (length nodes))
          (pcase-let ((`(,siblings ,next ,parent-depth) (pop pending)))
            (setq nodes siblings index next depth parent-depth))
        (let* ((node (aref nodes index))
               (entry (omacs-get node "entry"))
               (children (omacs-get node "children")))
          (cl-incf index)
          (funcall function node entry depth)
          (unless (seq-empty-p children)
            (when (< index (length nodes))
              (push (list nodes index depth) pending))
            (setq nodes children index 0)
            (when (equal (omacs-get entry "message" "role") "user")
              (cl-incf depth))))))))

(defun omacs-sessions--tree-preview (text)
  "Return TEXT as a compact single-line preview."
  (truncate-string-to-width (string-clean-whitespace (or text "")) 120 nil nil "…"))

(defun omacs-sessions--tree-row (entry id label depth current)
  "Insert ENTRY with ID, LABEL and DEPTH, marking it if CURRENT."
  (let* ((start (point))
         (message (omacs-get entry "message"))
         (user (equal (omacs-get message "role") "user")))
    (insert (make-string (* 2 depth) ?\s))
    (insert (if current (propertize "Current leaf" 'face 'bold) "-"))
    (when (and current (or label user)) (insert ":"))
    (when label
      (insert " " (propertize (format "[%s]" (omacs-sessions--tree-preview label))
                              'face 'font-lock-constant-face)))
    (cond
     (user (insert " " (or (omacs-sessions--nonempty (omacs-sessions--tree-preview
                                                     (omacs-sessions--user-message-text message "")))
                           "(No prompt text)")))
     ((equal (omacs-get message "toolName") "ask")
      (insert (propertize " · answered ask" 'face 'shadow))))
    (insert "\n")
    (add-text-properties start (point) (list 'omacs-tree-entry-id id 'omacs-tree-label label))
    start))

(defun omacs-sessions--draw-tree (data)
  "Draw DATA in the current tree buffer, keeping the entry at point."
  (let ((inhibit-read-only t)
        (previous (get-text-property (line-beginning-position) 'omacs-tree-entry-id))
        (leaf (omacs-get data "leafId"))
        current selected has-user)
    (erase-buffer)
    (unless leaf (insert "Current leaf: start of conversation\n"))
    (omacs-sessions--walk-tree
     data (lambda (node entry depth)
            (when-let* ((id (omacs-get entry "id")))
              (let ((label (omacs-get node "label"))
                    (user (equal (omacs-get entry "message" "role") "user")))
                (when user (setq has-user t))
                (when (or label (equal id leaf) user)
                  (let ((position (omacs-sessions--tree-row entry id label depth (equal id leaf))))
                    (when (equal id leaf) (setq current position))
                    (when (equal id previous) (setq selected position))))))))
    (unless has-user
      (insert "No user messages yet.\n"))
    (set-buffer-modified-p nil)
    (goto-char (or selected current (point-min)))))

(defun omacs-sessions--tree-status (text)
  "Replace the current tree buffer with status TEXT."
  (let ((inhibit-read-only t))
    (erase-buffer)
    (insert text "\n")
    (set-buffer-modified-p nil)
    (goto-char (point-min))))

(defun omacs-sessions--tree-result (buffer request data error)
  "Draw DATA or report ERROR in BUFFER if REQUEST is still current."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when (eq omacs-sessions--tree-request request)
        (setq omacs-sessions--tree-request nil)
        (if error
            (omacs-sessions--tree-status (format "Cannot read session tree: %s" error))
          (omacs-sessions--draw-tree data))))))

(defun omacs-sessions--refresh-tree (session)
  "Request the current tree if SESSION has a live tree view."
  (let ((buffer (omacs-session-get session :omacs-tree-buffer)))
    (when (and (buffer-live-p buffer) (omacs-session-live-p session)
               (not (omacs-session-stopping session)))
      (let ((request (list 'tree)))
        (with-current-buffer buffer
          (setq default-directory (omacs-session-cwd session)
                omacs-sessions--tree-request request))
        (omacs-session-request
         session "get_tree" nil
         :then (lambda (data _) (omacs-sessions--tree-result buffer request data nil))
         :else (lambda (reason _) (omacs-sessions--tree-result buffer request nil reason)))))))

(defun omacs-sessions--tree-refresh-command ()
  "Fetch and redraw the current session tree."
  (interactive)
  (omacs-sessions--refresh-tree (omacs-sessions--tree-ready nil)))

(defun omacs-sessions--tree-changed (session what data)
  "Follow SESSION's history changes, described by WHAT and DATA."
  (when (eq what 'resync)
    (pcase data
      ('start
       (omacs-session-put session :omacs-tree-generation (cons nil nil))
       (when-let* ((buffer (omacs-session-get session :omacs-tree-buffer)) ((buffer-live-p buffer)))
         (with-current-buffer buffer (setq omacs-sessions--tree-request 'resync))))
      ('end (omacs-sessions--refresh-tree session)))))

(defun omacs-sessions--tree-settled (session _frame)
  "Refresh the tree of SESSION after a completed turn."
  (unless (or (omacs-session-sync session) (> (omacs-session-transitions session) 0))
    (omacs-sessions--refresh-tree session)))

(add-hook 'omacs-session-change-functions #'omacs-sessions--tree-changed)
(omacs-session-add-frame-handler "session_settled" #'omacs-sessions--tree-settled)

;;;###autoload
(defun omacs-tree (&optional session)
  "Show the session tree of SESSION in an auxiliary buffer and return it.
SESSION defaults to the conversation of the current buffer or project."
  (interactive)
  (let* ((session (omacs-sessions--tree-ready session))
         (buffer (omacs-session-get session :omacs-tree-buffer)))
    (unless (buffer-live-p buffer)
      (setq buffer (generate-new-buffer (omacs-session-buffer-name session 'tree)))
      (omacs-session-put session :omacs-tree-buffer buffer)
      (with-current-buffer buffer
        (omacs-tree-mode)
        (setq-local omacs-buffer-session session)
        (omacs-sessions--tree-status "Reading session tree…")))
    (omacs-display-auxiliary buffer)
    (omacs-sessions--refresh-tree session)
    buffer))

(defun omacs-sessions--tree-query (session command)
  "Read a tree-related COMMAND from SESSION within the calling command."
  ;; Keep the next minibuffer inside the user command, outside the filter.
  (let (done data failure)
    (omacs-session-request session command nil
                           :then (lambda (value _) (setq data value done t))
                           :else (lambda (error _) (setq failure error done t)))
    (with-timeout (30 (user-error "No response from omp for %s" command))
      (while (and (not done) (omacs-session-live-p session))
        (accept-process-output nil 0.05)))
    (cond (failure (user-error "%s" failure))
          ((not done) (user-error "The omp process stopped while reading %s" command))
          (t data))))

(defun omacs-sessions--branch-read (prompt messages)
  "Read an entry ID from branch MESSAGES with PROMPT."
  (when (seq-empty-p messages)
    (user-error "No user messages to choose from"))
  (let ((entries (make-hash-table :test #'equal)) candidates)
    (cl-loop for row across messages for index from 1
             for label = (format "%d. %s" index (omacs-sessions--tree-preview (omacs-get row "text")))
             do (puthash label (omacs-get row "entryId") entries)
             do (push label candidates))
    (setq candidates (nreverse candidates))
    (gethash (completing-read
              prompt
              (lambda (string predicate action)
                (if (eq action 'metadata)
                    '(metadata (category . omacs-branch-message)
                               (display-sort-function . identity)
                               (cycle-sort-function . identity))
                  (complete-with-action action candidates string predicate)))
              nil t)
             entries)))

(defun omacs-sessions--branch-match (session message messages)
  "Resolve a transcript MESSAGE to one of SESSION's durable branch MESSAGES."
  (let ((text (omacs-sessions--user-message-text message ""))
        (time (omacs-get message "timestamp"))
        (ids (make-hash-table :test #'equal))
        matches)
    (seq-doseq (row messages)
      (when (equal text (omacs-get row "text"))
        (puthash (omacs-get row "entryId") t ids)))
    ;; The branch list spans abandoned paths and can contain identical prompts.
    ;; Match the original message timestamp, not its stream ID or turn number.
    (when (> (hash-table-count ids) 0)
      (omacs-sessions--walk-tree
       (omacs-sessions--tree-query session "get_tree")
       (lambda (node entry _depth)
         (let ((id (omacs-get entry "id")))
           (when (and (gethash id ids)
                      (or (not time) (equal time (omacs-get entry "message" "timestamp"))))
             (push (cons id (omacs-get node "label")) matches))))))
    (unless (and matches (not (cdr matches)))
      (user-error "Cannot identify this user message; choose its entry in the session tree"))
    (car matches)))

(defun omacs-sessions--tree-target (session prompt entry-id)
  "Find the target for SESSION at point, with PROMPT as the picker fallback.
Use ENTRY-ID directly when supplied.  Return a pair of entry ID and label."
  (let ((element (and (eq omacs-buffer-session session)
                      (eq omacs-buffer-kind 'transcript)
                      (omacs-transcript-element-at))))
    (cond
     (entry-id (cons entry-id nil))
     ((and (eq omacs-buffer-session session) (eq omacs-buffer-kind 'tree))
      (when omacs-sessions--tree-request
        (user-error "The session tree is refreshing"))
      (let ((start (line-beginning-position)))
        (cons (or (get-text-property start 'omacs-tree-entry-id)
                  (user-error "No entry on this line"))
              (get-text-property start 'omacs-tree-label))))
     (t
      (let ((messages (omacs-get (omacs-sessions--tree-query session "get_branch_messages") "messages")))
        (if (and element (eq (omacs-element-kind element) 'user))
            (omacs-sessions--branch-match session (omacs-element-data element) messages)
          (cons (omacs-sessions--branch-read prompt messages) nil)))))))

(defun omacs-sessions--tree-origin (session)
  "Identify SESSION's process and conversation when an action starts."
  (list (omacs-session-rpc session) (omacs-session-id session)
        (omacs-session-get session :omacs-tree-generation)))

(defun omacs-sessions--check-tree-origin (session origin)
  "Ensure SESSION has not moved from ORIGIN while choosing an action."
  (omacs-sessions--tree-ready session)
  (unless (and (eq (nth 0 origin) (omacs-session-rpc session))
               (equal (nth 1 origin) (omacs-session-id session))
               (eq (nth 2 origin) (omacs-session-get session :omacs-tree-generation)))
    (user-error "The omp conversation changed; select the entry again")))

(defun omacs-sessions--tree-error (session command reason)
  "Show SESSION's refusal of COMMAND, given as REASON by omp."
  (omacs-session-notify session 'notice (list :level 'error :source command :text reason))
  (message "omacs: %s" reason))

(defun omacs-sessions--transition (session command params action &optional draft-key)
  "Send SESSION a transition COMMAND with PARAMS and echo its ACTION if cancelled.
On success, prepend returned text under DRAFT-KEY to the draft."
  (omacs-session-request
   session command params
   :then (lambda (data _)
           (cond
            ((or (omacs-get data "cancelled") (omacs-get data "aborted"))
             (message "%s cancelled" action))
            (draft-key
             (when-let* ((text (omacs-sessions--nonempty (omacs-get data draft-key))))
               (omacs-composer-insert session text t)))))
   :else (lambda (reason _) (omacs-sessions--tree-error session command reason))))

;;;###autoload
(defun omacs-rewind (&optional session entry-id)
  "Rewind SESSION's conversation to ENTRY-ID, optionally with a summary.
With no ENTRY-ID, use the current tree entry or transcript prompt, or
ask which user message to rewind to.  Project files are not changed."
  (interactive)
  (let* ((session (omacs-sessions--tree-ready session))
         (origin (omacs-sessions--tree-origin session))
         (target (omacs-sessions--tree-target session "Rewind conversation to: " entry-id))
         (summarize (yes-or-no-p
                     "Rewind conversation (project files stay unchanged).  Summarize the abandoned branch? ")))
    (omacs-sessions--check-tree-origin session origin)
    (omacs-sessions--transition session "navigate_tree"
                               (list :entryId (car target) :summarize (if summarize t :false))
                               "Rewind conversation" "editorText")))

;;;###autoload
(defun omacs-branch (&optional session entry-id)
  "Branch SESSION's conversation into a new session before ENTRY-ID.
With no ENTRY-ID, use the current tree entry or transcript prompt, or
ask which user message to branch from.  Project files are not changed."
  (interactive)
  (let* ((session (omacs-sessions--tree-ready session))
         (origin (omacs-sessions--tree-origin session))
         (target (omacs-sessions--tree-target session "Branch conversation from: " entry-id)))
    (when (yes-or-no-p "Branch conversation into a new session (project files stay unchanged)? ")
      (omacs-sessions--check-tree-origin session origin)
      (omacs-sessions--transition session "branch" (list :entryId (car target))
                                 "Branch conversation" "text"))))

(defun omacs-sessions--require-idle-fork (session)
  "Refuse to fork SESSION while work or a transition is pending."
  (unless (omacs-session-idle-p session)
    (user-error "Cannot fork conversation while the omp session is busy")))

;;;###autoload
(defun omacs-fork (&optional session entry-id)
  "Fork idle SESSION's conversation into a new session through ENTRY-ID.
With no ENTRY-ID, use the current tree entry or transcript prompt, or
ask which user message to fork through.  Project files are not changed."
  (interactive)
  (let* ((session (omacs-sessions--tree-ready session))
         (origin (omacs-sessions--tree-origin session)))
    (omacs-sessions--require-idle-fork session)
    (let ((target (omacs-sessions--tree-target session "Fork conversation through: " entry-id)))
      (when (yes-or-no-p "Fork conversation into a new session (project files stay unchanged)? ")
        (omacs-sessions--check-tree-origin session origin)
        (omacs-sessions--require-idle-fork session)
        (omacs-sessions--transition session "fork" (list :entryId (car target))
                                   "Fork conversation")))))

;;;###autoload
(defun omacs-label (&optional session entry-id)
  "Set or clear the label on ENTRY-ID in SESSION's conversation.
With no ENTRY-ID, use the current tree entry or transcript prompt, or
ask which user message to label."
  (interactive)
  (let* ((session (omacs-sessions--tree-ready session))
         (origin (omacs-sessions--tree-origin session))
         (target (omacs-sessions--tree-target session "Label user message: " entry-id))
         (label (read-string "Label (empty to clear): " (cdr target))))
    (omacs-sessions--check-tree-origin session origin)
    (omacs-session-request
     session "set_label" (append (list :entryId (car target))
                                 (unless (string-empty-p label) (list :label label)))
     :then (lambda (_data _response)
             (unless (omacs-session-sync session)
               (omacs-sessions--refresh-tree session)))
     :else (lambda (reason _) (omacs-sessions--tree-error session "set_label" reason)))))

(provide 'omacs-sessions)
;;; omacs-sessions.el ends here
