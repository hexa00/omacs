;;; omacs-mr-git.el --- Git repository and worktree operations for reviews  -*- lexical-binding: t; -*-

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

;; Git operations use local directories and asynchronous child processes.  A
;; CALLBACK receives one value; ordinary failures are (:error MESSAGE), not
;; Lisp errors.  SHAs are full object ids.  REFERENCE is (:host HOST :project
;; PROJECT :iid IID); TRIPLE is (:base SHA :start SHA :head SHA).  A PLACE is
;; (:path PATH :line-start FIRST :line-end LAST), one-based and inclusive.
;; A RECORD is (:repository DIR :path DIR :branch NAME :commit SHA :created t
;; :fallback BOOL).  Save it in local.eld; keep it unchanged on reuse.  A
;; path-only record may retain :repository and :path after removal.  Git
;; returns true directory names without a trailing slash.
;;
;; (omacs-mr-git-run DIRECTORY ARGS CALLBACK) -> (:status EXIT :stdout TEXT
;;   :stderr TEXT); EXIT is 0 on success, -1 when the process cannot start.
;; (omacs-mr-git-repository DIRECTORY) -> true path to the main repository
;;   of DIRECTORY, or nil outside a local checkout.  Synchronous.
;; (omacs-mr-git-parse-remote ADDRESS) -> (:host HOST :project PROJECT) or nil.
;; (omacs-mr-git-read-remotes DIRECTORY CALLBACK) -> list of remotes, each
;;   (:name NAME :host HOST :project PROJECT); nil if none, or :error.
;; (omacs-mr-git-scan CACHE-FILE FORCE CALLBACK) -> (:repositories REPOS
;;   :hosts COUNTS :total N), where each repo is (:directory DIR :remotes REMOTES)
;;   and COUNTS is an alist of (HOST . NUMBER-OF-REPOSITORIES).  Repos list
;;   only the configured hosts and COUNTS lists all hosts found.  CACHE-FILE
;;   can be nil; FORCE bypasses the cache.  Cache write errors return :error.
;; (omacs-mr-git-cached-projects CACHE-FILE) -> project paths on configured
;;   hosts from an existing scan cache, without starting a scan.
;; (omacs-mr-git-find-remote REMOTES HOST PROJECT &optional ALIASES) ->
;;   (:remote NAME :remotes (NAME)) if unique, (:remote nil :remotes NAMES)
;;   otherwise.  ALIASES are known aliases of HOST listed in `omacs-mr-hosts'.
;; (omacs-mr-git-pick-repository REPOS HOST PROJECT &optional PREFERRED ALIASES)
;;   -> (:repository REPO :others REPOS) or nil; PREFERRED is a directory
;;   to use instead of the lexical first if it still matches.
;;
;; (omacs-mr-git-fetch REPOSITORY REMOTE REFERENCE SOURCE SAME-PROJECT EXPECTED
;;   CALLBACK) -> (:commit SHA :ref REF) or :error; a ref whose tip does not
;;   match EXPECTED also returns :mismatch t, :commit, :ref and :expected.
;;   The caller re-reads the MR and retries the fetch once on that result.
;; (omacs-mr-git-create-worktree REPOSITORY REMOTE REFERENCE SOURCE SAME-PROJECT
;;   COMMIT RECORD CALLBACK) -> RECORD, possibly with :reused t and :state
;;   (below) on reuse, or :error.  A missing owned worktree is re-created at
;;   the branch's current tip, not moved to COMMIT.  :commit still records the
;;   last tip omacs set, not one the user advanced it to.
;; (omacs-mr-git-worktree-state PATH CALLBACK) -> (:missing BOOL :branch NAME
;;   :commit SHA :detached BOOL), or :error if the directory is not a working
;;   checkout.  The branch is nil when detached; branch and commit are nil
;;   when missing.
;; (omacs-mr-git-plan-update RECORD DOCUMENT-HEAD NEW-HEAD VERSION-HEADS
;;   CALLBACK) -> PLAN or :error.  PLAN has :action (nothing, adopt,
;;   fast-forward, move, switch-back, recreate or refused), :from and :to
;;   (commits), :record, :state (the observed checkout), :document-head and
;;   :version-heads (a list of commits).  Move requires confirmation.
;;   Switch-back and recreate have :next (the subsequent action, including
;;   move if applicable).  Refusals have :reason and may have :files or
;;   :commits (lists of strings).
;; (omacs-mr-git-execute-update PLAN CALLBACK) -> (:action ACTION :state STATE
;;   :record RECORD :recreated BOOL) or :error.  It checks the plan again;
;;   the caller checks unsaved buffers, active sessions and any confirmations.
;;
;; (omacs-mr-git-position-map REPOSITORY TRIPLE PATH-PAIRS CALLBACK) -> MAP or
;;   :error.  PATH-PAIRS is a list/vector of plists with :old-path, :new-path,
;;   :new-file, :renamed-file, :deleted-file, :too-large and :empty-diff; nil
;;   uses local pairs only, [] means an authoritative empty list.  MAP has
;;   :triple, :diff (the full patch), :files (local FILEs in patch order), and
;;   :positions (hash table of authoritative FILEs by new path).  A FILE is
;;   (:old-path PATH :new-path PATH :status STRING :hunks HUNKS :binary BOOL
;;   :too-large BOOL :empty-diff BOOL).  Status is git's code, e.g. "R100".
;;   A HUNK has :old-before, :new-before (numbers of lines preceding the
;;   hunk), :old-count, :new-count, :text (original patch) and :rows (list of
;;   (KIND OLD NEW), where KIND is added, removed, or unchanged, counters as
;;   GitLab counts them).  Treat cached data as read-only.
;; (omacs-mr-git-line-location MAP PATH LINE) -> (:kind added|unchanged
;;   :old-line COUNTER :new-line LINE) or nil if no text diff for PATH.
;; (omacs-mr-git-line-code PATH OLD NEW) -> GitLab's SHA1(PATH)_OLD_NEW.
;; (omacs-mr-git-comment-position MAP PLACE &optional UNPLACED) ->
;;   (:position POSITION :line-code CODE) or (:reason SYMBOL).  POSITION
;;   uses JSON keys :position_type, :base_sha, :start_sha, :head_sha,
;;   :old_path, :new_path, :new_line and, if unchanged, :old_line.  Reasons:
;;   unplaced, unchanged-file, deleted-file, too-large, binary, type-change
;;   or empty-diff.
;;   The caller validates the range against the head before building a note.
;; (omacs-mr-git-range-hunks MAP PATH FIRST LAST) -> exact hunk text (string),
;;   empty when none.  A zero-length deletion touches the following line.
;; (omacs-mr-git-carry-function REPOSITORY OLD NEW CALLBACK) -> a function
;;   (PATH FIRST LAST) -> PLACE or the symbol `moved'; or :error.
;; (omacs-mr-git-read-file REPOSITORY COMMIT PATH CALLBACK) -> (:text TEXT),
;;   (:missing t) for no blob, or :error.  A symlink blob is its link text.
;; (omacs-mr-git-read-lines REPOSITORY COMMIT PLACE CALLBACK) -> (:text TEXT),
;;   (:missing t) for an absent file or invalid range, or :error.
;; (omacs-mr-git-read-places REPOSITORY COMMIT PLACES CALLBACK) -> (:places
;;   RESULTS), one result of read-lines per place, in input order; or :error.
;; (omacs-mr-git-place-exists-p REPOSITORY COMMIT PLACE CALLBACK) -> t, nil,
;;   or :error.  Blobs and patch text are decoded as UTF-8.
;;
;; (omacs-mr-git-config-changes REPOSITORY BASE HEAD CALLBACK) -> (:files
;;   ENTRIES :digest DIGEST) or :error; ENTRIES are (:status CODE :old-path
;;   PATH :new-path PATH) and DIGEST is a SHA-256 of sorted path/blob pairs.
;; (omacs-mr-git-worktree-config PATH BASE CALLBACK) -> (:commit SHA :files
;;   ENTRIES :status STATUS :digest DIGEST) or :error.  STATUS is a list of
;;   (:status XY :path PATH :old-path PATH-IF-RENAME) for edited, new or
;;   ignored configuration files; :files compares BASE with worktree HEAD.
;; The synchronous launch hook uses worktree-config-sync (PATH BASE) and
;; worktree-state-sync (PATH), with the same results as their async twins.
;; Other synchronous reads: config-changes-sync, read-places-sync and
;; position-map-sync take the same arguments minus CALLBACK.
;;
;; (omacs-mr-git-look-removal RECORD CALLBACK) -> (:state STATE :tracked
;;   FILES :untracked FILES :ignored FILES :submodules FILES :nested FILES
;;   :unreferenced COMMITS :reflog-only COMMITS), or :error.  FILES is a list
;;   of paths relative to the worktree, COMMITS is a list of full ids.
;; (omacs-mr-git-remove-worktree RECORD REFERENCE DOCUMENT-HEAD LOOK CALLBACK)
;;   -> (:removed t :branch-deleted BOOL :branch NAME) or :error; :changed
;;   contains the new look result if LOOK changed after confirmation.  On an
;;   error deleting the branch after removal the result also has :removed t.

;;; Code:

(require 'cl-lib)
(require 'subr-x)

(defcustom omacs-mr-repository-roots '("~/src/")
  "Directories to scan for clone lookup and the review doctor."
  :type '(repeat directory)
  :group 'omacs-mr)

(defcustom omacs-mr-scan-depth 4
  "Maximum depth below each repository root, which is at depth zero."
  :type 'natnum
  :group 'omacs-mr)

(defcustom omacs-mr-hosts '("gitlab.com")
  "GitLab hosts and SSH aliases on which repositories count as projects."
  :type '(repeat string)
  :group 'omacs-mr)

(defcustom omacs-mr-worktree-directory nil
  "Parent directory for review worktrees, or nil for repository siblings."
  :type '(choice (const nil) directory)
  :group 'omacs-mr)

(defcustom omacs-mr-max-parallel 4
  "Maximum concurrent Git child processes and doctor host checks."
  :type 'natnum
  :group 'omacs-mr)

(defcustom omacs-mr-config-patterns
  (append
   (mapcar (lambda (directory) (concat ":(glob)**/" directory "/**"))
           '(".omp" ".claude" ".codex" ".gemini" ".cursor" ".windsurf"
             ".opencode" ".agent" ".agents" ".github/instructions"
             ".github/prompts" ".github/skills"))
   (mapcar (lambda (file) (concat ":(glob)**/" file))
           '("AGENTS.md" "CLAUDE.md" ".clinerules" ".github/copilot-instructions.md"
             "WATCHDOG.md" "WATCHDOG.yml" "WATCHDOG.yaml" "mcp.json" ".mcp.json"
             ".vscode/mcp.json" "opencode.json" "opencode.jsonc"
             "lsp.json" ".lsp.json" "dap.json" ".dap.json" "lsp.yml" ".lsp.yml"
             "dap.yml" ".dap.yml" "lsp.yaml" ".lsp.yaml" "dap.yaml" ".dap.yaml"
             "ssh.json" ".ssh.json" ".env" ".env.*" ".envrc")))
  "Git pathspecs for files omp reads as workspace configuration."
  :type '(repeat string)
  :group 'omacs-mr)

(defvar omacs-mr-git--running 0)
(defvar omacs-mr-git--queued nil)
(defvar omacs-mr-git--incoming nil)

(defun omacs-mr-git--pump ()
  (while (and (< omacs-mr-git--running (max 1 omacs-mr-max-parallel))
              (or omacs-mr-git--queued omacs-mr-git--incoming))
    (unless omacs-mr-git--queued
      (setq omacs-mr-git--queued (nreverse omacs-mr-git--incoming)
            omacs-mr-git--incoming nil))
    (cl-incf omacs-mr-git--running)
    (funcall (pop omacs-mr-git--queued))))

(defun omacs-mr-git--finish (callback result)
  (cl-decf omacs-mr-git--running)
  (unwind-protect (funcall callback result)
    (omacs-mr-git--pump)))

(defun omacs-mr-git--text (bytes)
  (decode-coding-string bytes 'utf-8-unix))

(defconst omacs-mr-git--argv
  '("git" "--no-pager" "--no-optional-locks" "-c" "core.hooksPath=/dev/null"
    "-c" "core.fsmonitor=false" "-c" "submodule.recurse=false"))

(defvar omacs-mr-git--synchronous nil)

(defun omacs-mr-git--environment ()
  (let ((process-environment (copy-sequence process-environment)))
    (dolist (variable '("GIT_DIR" "GIT_WORK_TREE" "GIT_COMMON_DIR" "GIT_INDEX_FILE"
                        "GIT_OBJECT_DIRECTORY" "GIT_ALTERNATE_OBJECT_DIRECTORIES"
                        "GIT_NAMESPACE" "GIT_PREFIX" "GIT_LITERAL_PATHSPECS"
                        "GIT_GLOB_PATHSPECS" "GIT_NOGLOB_PATHSPECS" "GIT_ICASE_PATHSPECS"))
      (setenv variable nil))
    (setenv "GIT_TERMINAL_PROMPT" "0")
    (setenv "LC_ALL" "C")
    process-environment))

(defun omacs-mr-git--check-directory (directory)
  (when (file-remote-p directory)
    (error "Git review requires a local directory: %s" directory))
  (unless (file-directory-p directory)
    (error "Git directory is missing: %s" directory)))

(defun omacs-mr-git--run-sync (directory args input binary)
  (condition-case failure
      (let ((default-directory (file-name-as-directory (expand-file-name directory)))
            (process-environment (omacs-mr-git--environment))
            (coding-system-for-read 'binary)
            (coding-system-for-write 'utf-8-unix)
            (err (make-temp-file "omacs-mr-git-err")))
        (unwind-protect
            (progn
              (omacs-mr-git--check-directory default-directory)
              (with-temp-buffer
                (set-buffer-multibyte nil)
                (when input (insert (encode-coding-string input 'utf-8-unix)))
                (let* ((status (apply #'call-process-region (point-min) (point-max)
                                      (car omacs-mr-git--argv) t (list t err) nil
                                      (append (cdr omacs-mr-git--argv) args)))
                       (stdout (buffer-string)))
                  (erase-buffer)
                  (insert-file-contents-literally err)
                  (list :status (if (integerp status) status -1)
                        :stdout (if binary stdout (omacs-mr-git--text stdout))
                        :stderr (omacs-mr-git--text (buffer-string))))))
          (delete-file err)))
    (error (list :status -1 :stdout "" :stderr (error-message-string failure)))))

(defun omacs-mr-git--defer (callback value)
  (if omacs-mr-git--synchronous (funcall callback value)
    (run-at-time 0 nil callback value)))

(defun omacs-mr-git--spawn (directory args callback input binary)
  (let ((default-directory (file-name-as-directory (expand-file-name directory)))
        (process-environment (omacs-mr-git--environment))
        (out (generate-new-buffer " *omacs-mr-git-out*"))
        (err (generate-new-buffer " *omacs-mr-git-err*"))
        child stderr status stderr-ended)
    (cl-labels ((finish ()
                  (when (and status stderr-ended)
                    (let ((stdout (with-current-buffer out (buffer-string)))
                          (message (omacs-mr-git--text (with-current-buffer err (buffer-string)))))
                      (kill-buffer out)
                      (kill-buffer err)
                      (omacs-mr-git--finish
                       callback (list :status status :stderr message
                                      :stdout (if binary stdout (omacs-mr-git--text stdout))))))))
      (condition-case failure
          (progn
            (omacs-mr-git--check-directory default-directory)
            (with-current-buffer out (set-buffer-multibyte nil))
            (with-current-buffer err (set-buffer-multibyte nil))
            (setq stderr
                  (make-pipe-process
                   :name "omacs-mr-git-stderr" :buffer err :noquery t :coding 'binary
                   :sentinel (lambda (pipe _event)
                               (when (memq (process-status pipe) '(closed failed exit signal))
                                 (setq stderr-ended t)
                                 (finish)))))
            (setq child
                  (make-process
                   :name "omacs-mr-git" :buffer out :stderr stderr :noquery t
                   :connection-type 'pipe :coding '(binary . utf-8-unix)
                   :command (append omacs-mr-git--argv args)
                   :sentinel (lambda (process _event)
                               (when (memq (process-status process) '(exit signal failed))
                                 (setq status (process-exit-status process))
                                 (finish)))))
            (condition-case send-error
                (when (process-live-p child)
                  (when input (process-send-string child input))
                  (process-send-eof child))
              (error
               ;; A short-lived git command can exit before we close stdin.
               ;; Its sentinel still reports Git's own status and stderr.
               (when (process-live-p child) (signal (car send-error) (cdr send-error))))))
        (error
         (when child (set-process-sentinel child #'ignore) (delete-process child))
         (when stderr (set-process-sentinel stderr #'ignore) (delete-process stderr))
         (kill-buffer out)
         (kill-buffer err)
         (run-at-time 0 nil #'omacs-mr-git--finish callback
                      (list :status -1 :stdout "" :stderr (error-message-string failure))))))))

(defun omacs-mr-git--run (directory args callback &optional input binary)
  (if omacs-mr-git--synchronous
      (funcall callback (omacs-mr-git--run-sync directory args input binary))
    (let ((environment process-environment)
          (path exec-path)
          (directory (expand-file-name directory)))
      (push (lambda ()
              (let ((process-environment environment) (exec-path path))
                (omacs-mr-git--spawn directory args callback input binary)))
            omacs-mr-git--incoming)
      (omacs-mr-git--pump)))
  nil)

(defun omacs-mr-git-run (directory args callback)
  "Run git with ARGS in DIRECTORY.
Pass CALLBACK (:status N :stdout TEXT :stderr TEXT); status -1 means git
did not start.  ARGS is a list of strings, not a shell command."
  (omacs-mr-git--run directory args callback))

(defun omacs-mr-git-repository (directory)
  "Return the main repository of the local checkout holding DIRECTORY, or nil."
  (unless (file-remote-p directory)
    (let ((top (omacs-mr-git--run-sync directory '("rev-parse" "--show-toplevel") nil nil)))
      (when (zerop (plist-get top :status))
        (let* ((root (omacs-mr-git--true (string-remove-suffix "\n" (plist-get top :stdout))))
               (git-dir (expand-file-name ".git" root)))
          (if (file-directory-p git-dir) root
            (let* ((args '("rev-parse" "--path-format=absolute" "--git-dir" "--git-common-dir"))
                   (result (omacs-mr-git--run-sync root args nil nil)))
              (when (zerop (plist-get result :status))
                (pcase (omacs-mr-git--lines (plist-get result :stdout))
                  (`(,git ,common)
                   (if (equal git common) root
                     (omacs-mr-git--true (file-name-directory common)))))))))))))

(defun omacs-mr-git--diagnostic (args result)
  (let ((text (string-trim (plist-get result :stderr))))
    (if (string-empty-p text)
        (format "git %s exited with status %s" (car args) (plist-get result :status))
      text)))

(defmacro omacs-mr-git--with-output (binding &rest body)
  "Run git as specified by BINDING, then run BODY with its output bound.
BINDING is (VAR DIRECTORY ARGS CALLBACK &optional INPUT BINARY).  On
failure send CALLBACK (:error MESSAGE) instead."
  (declare (indent 1) (debug ((symbolp form form form &optional form form) body)))
  (pcase-let ((`(,var ,directory ,args ,callback . ,options) binding)
              (result (make-symbol "result"))
              (command (make-symbol "command")))
    `(let ((,command ,args))
       (omacs-mr-git--run
        ,directory ,command
        (lambda (,result)
          (if (zerop (plist-get ,result :status))
              (let ((,var (plist-get ,result :stdout))) ,@body)
            (funcall ,callback (list :error (omacs-mr-git--diagnostic ,command ,result)))))
        ,@options))))

(defmacro omacs-mr-git--on-success (var callback &rest body)
  "Return a callback binding VAR for BODY, or forwarding errors to CALLBACK."
  (declare (indent 2) (debug (symbolp form body)))
  `(lambda (,var)
     (if (eq (car-safe ,var) :error) (funcall ,callback ,var) ,@body)))

(defun omacs-mr-git--error (callback format-string &rest args)
  (omacs-mr-git--defer callback (list :error (apply #'format format-string args)))
  nil)

(defun omacs-mr-git--sha-p (sha)
  (and (stringp sha)
       (string-match-p "\\`\\(?:[a-f0-9]\\{40\\}\\|[a-f0-9]\\{64\\}\\)\\'" sha)))

(defun omacs-mr-git--true (path)
  (directory-file-name (file-truename (expand-file-name path))))

(defun omacs-mr-git--exists (path)
  (or (file-exists-p path) (file-symlink-p path)))

(defun omacs-mr-git--lines (text)
  (split-string text "\n" t))

(defun omacs-mr-git--host (host)
  (downcase (replace-regexp-in-string ":[0-9]+\\'" "" host)))

(defun omacs-mr-git-parse-remote (address)
  "Return ADDRESS as (:host HOST :project PROJECT), or nil for non-network URLs.
SSH aliases are not resolved and credentials are not retained."
  (let (host project)
    (cond
     ((string-match
       "\\`\\(?:ssh\\|https?\\)://\\(?:[^/@]+@\\)?\\(\\[[^]]+\\]\\|[^:/]+\\)\\(?::[0-9]+\\)?/+\\(.+\\)\\'"
       address)
      (setq host (match-string 1 address) project (match-string 2 address)))
     ((and (not (string-match-p "://" address))
           (string-match "\\`\\(?:[^/@:]+@\\)?\\(\\[[^]]+\\]\\|[^/:@]+\\):/+\\(.+\\)\\'" address))
      (setq host (match-string 1 address) project (match-string 2 address)))
     ((and (not (string-match-p "://" address))
           (string-match "\\`\\(?:[^/@:]+@\\)?\\(\\[[^]]+\\]\\|[^/:@]+\\):\\([^:].*\\)\\'" address))
      (setq host (match-string 1 address) project (match-string 2 address))))
    (when (and host (not (string-match-p "[[:space:]]" host)))
      (setq project (replace-regexp-in-string "\\.git\\'" "" (string-trim-right project "/+")))
      (unless (string-empty-p project)
        (list :host (omacs-mr-git--host host) :project project)))))

(defun omacs-mr-git-read-remotes (directory callback)
  "Read DIRECTORY's fetch remotes; call CALLBACK with their plists or :error."
  (omacs-mr-git--with-output (output directory '("remote" "-v") callback)
    (let (names remotes)
      (dolist (line (omacs-mr-git--lines output))
        (when (string-match "\\`\\([^\t]+\\)\t\\(.*\\) (fetch)\\'" line)
          (let ((name (match-string 1 line)) (url (match-string 2 line)))
            (unless (member name names)
              (push name names)
              (when-let* ((remote (omacs-mr-git-parse-remote url)))
                (push (cons :name (cons name remote)) remotes))))))
      (funcall callback (nreverse remotes)))))

(defun omacs-mr-git-find-remote (remotes host project &optional aliases)
  "Find names in REMOTES matching HOST or its ALIASES, and PROJECT.
Only aliases listed in `omacs-mr-hosts' count.  Return (:remote NAME :remotes
NAMES), with NAME nil for no match or more than one."
  (let* ((configured (mapcar #'omacs-mr-git--host omacs-mr-hosts))
         (hosts (cons (omacs-mr-git--host host)
                      (cl-intersection configured (mapcar #'omacs-mr-git--host aliases) :test #'equal)))
         (names (cl-loop for remote in remotes
                         when (and (member (plist-get remote :host) hosts)
                                   (equal (plist-get remote :project) project))
                         collect (plist-get remote :name))))
    (list :remote (and (not (cdr names)) (car names)) :remotes names)))

(defun omacs-mr-git-pick-repository (repos host project &optional preferred aliases)
  "Choose a clone in REPOS for HOST and PROJECT, optionally matching ALIASES.
Use PREFERRED when it still matches, otherwise sort by directory.  Return
(:repository REPO :others OTHER-REPOS), or nil when none matches."
  (let* ((matches
          (cl-loop for repo in repos
                   when (plist-get (omacs-mr-git-find-remote (plist-get repo :remotes) host project aliases)
                                   :remotes)
                   collect repo))
         (ordered (sort matches (lambda (a b) (string< (plist-get a :directory) (plist-get b :directory)))))
         (chosen (or (and preferred (cl-find (omacs-mr-git--true preferred) ordered
                                            :key (lambda (entry) (plist-get entry :directory)) :test #'equal))
                     (car ordered))))
    (when chosen (list :repository chosen :others (delq chosen ordered)))))

(defun omacs-mr-git--stamp (directory)
  (when-let* ((attrs (file-attributes (expand-file-name ".git/config" directory) 'integer)))
    (list (file-attribute-modification-time attrs) (file-attribute-size attrs))))

(defun omacs-mr-git--read-cache (file)
  (let ((cache (make-hash-table :test #'equal)))
    (when (and file (file-readable-p file))
      (condition-case nil
          (with-temp-buffer
            (insert-file-contents file)
            (let ((data (let ((read-circle nil)) (read (current-buffer)))))
              (when (eq (car-safe data) 1)
                (dolist (entry (cdr data))
                  (when (and (consp entry) (stringp (car entry)) (listp (cdr entry)))
                    (puthash (car entry) (cdr entry) cache))))))
        (error (clrhash cache))))
    cache))

(defun omacs-mr-git-cached-projects (file)
  "Return the GitLab project paths of the configured hosts in scan cache FILE."
  (let ((hosts (mapcar #'omacs-mr-git--host omacs-mr-hosts))
        projects)
    (maphash (lambda (_ entry)
               (dolist (remote (cdr entry))
                 (when (member (plist-get remote :host) hosts)
                   (cl-pushnew (plist-get remote :project) projects :test #'equal))))
             (omacs-mr-git--read-cache file))
    projects))

(defun omacs-mr-git--write-cache (file entries)
  (when file
    (let ((file (expand-file-name file)))
      (make-directory (file-name-directory file) t)
      (let ((tmp (make-temp-file (concat file "."))))
        (unwind-protect
            (progn
              (let ((coding-system-for-write 'utf-8-unix)
                    (print-length nil) (print-level nil))
                (write-region (concat (prin1-to-string (cons 1 entries)) "\n") nil tmp nil 'silent))
              (rename-file tmp file t))
          (when (file-exists-p tmp) (delete-file tmp)))))))

(defun omacs-mr-git--walk-slice (queue seen depth collect done)
  (let ((deadline (+ (float-time) 0.006)))
    (while (and queue (< (float-time) deadline))
      (pcase-let* ((`(,directory . ,level) (pop queue))
                   (git (expand-file-name ".git" directory)))
        (let ((previous (gethash directory seen)))
          (when (or (null previous) (< level previous))
            (puthash directory level seen)
            (condition-case nil
                (cond
                 ((file-directory-p git) (unless previous (funcall collect directory)))
                 ((and (< level depth) (not (omacs-mr-git--exists git)))
                  (dolist (subdir (directory-files directory t directory-files-no-dot-files-regexp t))
                    (when (and (not (file-symlink-p subdir)) (file-directory-p subdir))
                      (push (cons subdir (1+ level)) queue)))))
              (file-error nil))))))
    (if queue
        (run-at-time 0 nil #'omacs-mr-git--walk-slice queue seen depth collect done)
      (funcall done))))

(defun omacs-mr-git-scan (cache-file force callback)
  "Scan `omacs-mr-repository-roots' for GitLab clones.
Pass CALLBACK (:repositories REPOS :hosts COUNTS :total N).  Use CACHE-FILE to
skip repos whose .git/config is unchanged unless FORCE is non-nil.
A cache write failure is returned as :error."
  (let ((cache (unless force (omacs-mr-git--read-cache cache-file)))
        (hosts (mapcar #'omacs-mr-git--host omacs-mr-hosts))
        (roots (cl-loop for root in omacs-mr-repository-roots
                        when (and (not (file-remote-p root)) (file-directory-p root))
                        collect (cons (omacs-mr-git--true root) 0)))
        (pending 1)
        entries)
    (cl-labels ((finish ()
                  (when (zerop (cl-decf pending))
                    (let ((counts (make-hash-table :test #'equal)) repos host-counts result)
                      (dolist (entry entries)
                        (let* ((remotes (cddr entry))
                               (kept (cl-remove-if-not (lambda (remote) (member (plist-get remote :host) hosts)) remotes)))
                          (dolist (host (delete-dups (mapcar (lambda (remote) (plist-get remote :host)) remotes)))
                            (puthash host (1+ (gethash host counts 0)) counts))
                          (when kept (push (list :directory (car entry) :remotes kept) repos))))
                      (maphash (lambda (host count) (push (cons host count) host-counts)) counts)
                      (setq result
                            (condition-case failure
                                (progn
                                  (omacs-mr-git--write-cache cache-file entries)
                                  (list :repositories (sort repos (lambda (a b) (string< (plist-get a :directory) (plist-get b :directory))))
                                        :total (length entries)
                                        :hosts (sort host-counts (lambda (a b) (string< (car a) (car b))))))
                              (file-error (list :error (error-message-string failure)))))
                      (funcall callback result))))
                (collect (directory)
                  (let ((stamp (omacs-mr-git--stamp directory))
                        (entry (and cache (gethash directory cache))))
                    (if (and entry stamp (equal stamp (car entry)))
                        (push (cons directory entry) entries)
                      (cl-incf pending)
                      (omacs-mr-git-read-remotes
                       directory
                       (lambda (remotes)
                         (unless (eq (car-safe remotes) :error)
                           (push (cons directory (cons stamp remotes)) entries))
                         (finish)))))))
      (run-at-time 0 nil #'omacs-mr-git--walk-slice roots (make-hash-table :test #'equal)
                   omacs-mr-scan-depth #'collect #'finish)))
  nil)

(defun omacs-mr-git--mr-ref (reference)
  (let ((iid (plist-get reference :iid)))
    (when (and (integerp iid) (> iid 0))
      (format "refs/omacs-mr/%d" iid))))

(defun omacs-mr-git--oid (directory ref callback)
  ;; A missing ref is not an error for optional refs.  Other failures are.
  (let ((args (list "rev-parse" "--verify" "--quiet" "--end-of-options" ref)))
    (omacs-mr-git--run
     directory args
     (lambda (result)
       (funcall callback
                (pcase (plist-get result :status)
                  (0 (string-trim-right (plist-get result :stdout)))
                  (1 nil)
                  (_ (list :error (omacs-mr-git--diagnostic args result)))))))))

(defun omacs-mr-git-fetch (repository remote reference source same-project expected callback)
  "Fetch REFERENCE from REMOTE in REPOSITORY and check its EXPECTED full id.
Also fetch SOURCE without a destination if SAME-PROJECT.  Call CALLBACK
with (:commit SHA :ref REF), :error, or an error with :mismatch t, :expected,
:commit (the fetched SHA) and :ref when the server ref has not caught up."
  (let ((ref (omacs-mr-git--mr-ref reference)))
    (if (and ref (omacs-mr-git--sha-p expected)
             ;; SOURCE is data from GitLab, never a fetch refspec.
             (or (not same-project) (and (stringp source) (not (string-match-p "[:*]" source)))))
        (omacs-mr-git--with-output
            (_ repository
               (append
                (list "fetch" "--no-write-fetch-head" "--no-recurse-submodules"
                      "--no-tags" "--no-prune" "--no-prune-tags" "--no-auto-maintenance"
                      "--end-of-options" remote
                      (format "+refs/merge-requests/%d/head:%s" (plist-get reference :iid) ref))
                (when same-project (list (concat "refs/heads/" source))))
               callback)
          (omacs-mr-git--with-output
              (out repository (list "rev-parse" "--verify" "--end-of-options" (concat ref "^{commit}")) callback)
            (let* ((commit (string-trim-right out))
                   (result (list :commit commit :ref ref)))
              (funcall callback
                       (if (equal commit expected) result
                         (append (list :error (format "Fetched %s at %s, expected %s" ref commit expected)
                                       :mismatch t :expected expected)
                                 result))))))
      (omacs-mr-git--error callback "Invalid merge request number, expected commit or source branch"))))

(defun omacs-mr-git--registrations (repository callback)
  (omacs-mr-git--with-output (output repository '("worktree" "list" "--porcelain" "-z") callback)
    (let (record records)
      (dolist (field (split-string output "\0"))
        (cond
         ((string-empty-p field)
          (when record (push record records) (setq record nil)))
         ((string-prefix-p "worktree " field)
          (setq record (list :path (omacs-mr-git--true (substring field 9)))))
         ((string-prefix-p "branch refs/heads/" field)
          (setq record (plist-put record :branch (substring field 18))))
         ((string-prefix-p "HEAD " field)
          (setq record (plist-put record :commit (substring field 5))))
         ((or (equal field "locked") (string-prefix-p "locked " field))
          (setq record (plist-put record :locked t)))
         ((or (equal field "prunable") (string-prefix-p "prunable " field))
          (setq record (plist-put record :prunable t)))))
      (funcall callback (nreverse records)))))

(defun omacs-mr-git--at-path (path registrations)
  (cl-find path registrations :key (lambda (entry) (plist-get entry :path)) :test #'equal))

(defun omacs-mr-git--at-branch (branch registrations)
  (cl-remove-if-not (lambda (entry) (equal (plist-get entry :branch) branch)) registrations))

(defun omacs-mr-git--descendant (repository ancestor descendant callback)
  (if (equal ancestor descendant)
      (funcall callback t)
    (let ((args (list "merge-base" "--is-ancestor" "--end-of-options" ancestor descendant)))
      (omacs-mr-git--run
       repository args
       (lambda (result)
         (funcall callback
                  (pcase (plist-get result :status)
                    (0 t)
                    (1 nil)
                    (_ (list :error (omacs-mr-git--diagnostic args result))))))))))

(defun omacs-mr-git--branch-tip (record callback)
  "Call CALLBACK with the possibly nil branch tip, or an error plist."
  (omacs-mr-git--oid (plist-get record :repository)
                    (concat "refs/heads/" (plist-get record :branch)) callback))

(defun omacs-mr-git--owned (record tip callback)
  "Pass CALLBACK t if RECORD still owns the branch at TIP, nil or an error."
  (if (and (plist-get record :created) tip (omacs-mr-git--sha-p (plist-get record :commit)))
      (omacs-mr-git--descendant (plist-get record :repository) (plist-get record :commit) tip callback)
    (funcall callback nil)))

(defun omacs-mr-git--safe-path-p (path)
  (and (stringp path)
       (not (file-name-absolute-p path))
       (not (string-match-p "\0" path))
       (cl-every (lambda (piece) (not (member piece '("" "." ".."))))
                 (split-string path "/"))))

(defun omacs-mr-git--destination (repository reference record)
  (let ((host (plist-get reference :host))
        (project (plist-get reference :project))
        (suffix (format "-mr-%d" (plist-get reference :iid))))
    (cond
     ((plist-get record :path) (directory-file-name (expand-file-name (plist-get record :path))))
     ((not omacs-mr-worktree-directory)
      (concat (directory-file-name repository) suffix))
     ((and (omacs-mr-git--safe-path-p host) (not (string-search "/" host))
           (omacs-mr-git--safe-path-p project))
      (expand-file-name (concat host "/" project suffix) omacs-mr-worktree-directory)))))

(defun omacs-mr-git-worktree-state (path callback)
  "Read the branch and commit at PATH and pass one state plist to CALLBACK.
Keys are :missing, :branch, :commit and :detached.  A broken checkout or
PATH that is not a checkout root returns :error."
  (cond
   ((not (omacs-mr-git--exists path))
    (omacs-mr-git--defer callback (list :missing t :branch nil :commit nil :detached nil)))
   ((not (omacs-mr-git--exists (expand-file-name ".git" path)))
    (omacs-mr-git--error callback "Not a git checkout: %s" path))
   (t
    (omacs-mr-git--with-output (output path '("rev-parse" "--verify" "HEAD") callback)
      (let ((commit (string-trim-right output))
            (args '("symbolic-ref" "--short" "-q" "HEAD")))
        (omacs-mr-git--run
         path args
         (lambda (result)
           (funcall callback
                    (pcase (plist-get result :status)
                      (0 (list :missing nil :branch (string-trim-right (plist-get result :stdout))
                               :commit commit :detached nil))
                      (1 (list :missing nil :branch nil :commit commit :detached t))
                      (_ (list :error (omacs-mr-git--diagnostic args result)))))))))))
  nil)

(defun omacs-mr-git--record-state (record callback)
  "Verify the checkout at RECORD's path actually belongs to its repository."
  (let ((path (plist-get record :path))
        (repository (plist-get record :repository)))
    (omacs-mr-git-worktree-state
     path
     (omacs-mr-git--on-success state callback
       (if (plist-get state :missing)
           (funcall callback state)
         (omacs-mr-git--with-output
             (common path '("rev-parse" "--path-format=absolute" "--git-common-dir") callback)
           (if (and (not (equal (omacs-mr-git--true path) (omacs-mr-git--true repository)))
                    (equal (omacs-mr-git--true (string-remove-suffix "\n" common))
                           (omacs-mr-git--true (expand-file-name ".git" repository))))
               (funcall callback state)
             (omacs-mr-git--error callback "Not a linked worktree of %s: %s" repository path))))))))

(defun omacs-mr-git--branch-conflict-p (name existing)
  (cl-some (lambda (other)
             (or (equal name other)
                 (string-prefix-p (concat name "/") other)
                 (string-prefix-p (concat other "/") name)))
           existing))

(defun omacs-mr-git--settle-branch (repository source fallback callback)
  (omacs-mr-git--with-output (out repository
                                 '("for-each-ref" "--format=%(refname:strip=2)" "refs/heads") callback)
    (let ((branches (omacs-mr-git--lines out)))
      (omacs-mr-git--run
       repository (list "check-ref-format" "--branch" source)
       (lambda (result)
         (cond
          ((and (zerop (plist-get result :status))
                ;; Do not let Git expand a previous-checkout shorthand.
                (equal source (string-remove-suffix "\n" (plist-get result :stdout)))
                (not (omacs-mr-git--branch-conflict-p source branches)))
           (funcall callback (list :branch source :fallback nil)))
          ((omacs-mr-git--branch-conflict-p fallback branches)
           (funcall callback (list :error (format "Neither branch %s nor %s is available" source fallback))))
          (t (funcall callback (list :branch fallback :fallback t)))))))))

(defun omacs-mr-git--verify-worktree (record tip callback)
  (let ((path (plist-get record :path)) (branch (plist-get record :branch)))
    (omacs-mr-git--registrations
     (plist-get record :repository)
     (omacs-mr-git--on-success registrations callback
       (let ((registration (omacs-mr-git--at-path path registrations)))
         (if (and (equal branch (plist-get registration :branch))
                  (equal tip (plist-get registration :commit))
                  (not (plist-get registration :prunable)))
             (omacs-mr-git--record-state
              record
              (omacs-mr-git--on-success state callback
                (if (and (equal branch (plist-get state :branch))
                         (equal tip (plist-get state :commit)))
                    (funcall callback record)
                  (omacs-mr-git--error callback "Worktree %s is not on %s at %s" path branch tip))))
           (omacs-mr-git--error callback "Git did not register %s on %s at %s" path branch tip)))))))

(defun omacs-mr-git--cleanup-failed-add (record tip error-result callback)
  (let ((repository (plist-get record :repository)) (branch (plist-get record :branch)))
    (omacs-mr-git--registrations
     repository
     (lambda (registrations)
       (if (or (eq (car-safe registrations) :error)
               (omacs-mr-git--at-branch branch registrations))
           (funcall callback error-result)
         (omacs-mr-git--branch-tip
          record
          (lambda (actual)
            (if (not (equal actual tip))
                (funcall callback error-result)
              (omacs-mr-git--run
               repository (list "branch" "-D" "--end-of-options" branch)
               (lambda (result)
                 (funcall callback
                          (if (zerop (plist-get result :status)) error-result
                            (list :error (format "%s\n%s" (plist-get error-result :error)
                                                 (omacs-mr-git--diagnostic '("branch") result)))))))))))))))

(defun omacs-mr-git--set-upstream (record remote source callback)
  (let ((path (plist-get record :path)) (tracking (concat remote "/" source)))
    (omacs-mr-git--oid
     path (concat "refs/remotes/" tracking)
     (lambda (tip)
       (cond
        ((eq (car-safe tip) :error) (funcall callback tip))
        (tip
         ;; Use the full ref so a local branch can never shadow the upstream.
         (omacs-mr-git--with-output
             (_ path (list "branch" (concat "--set-upstream-to=refs/remotes/" tracking)) callback)
           (funcall callback record)))
        (t (funcall callback record)))))))

(defun omacs-mr-git--new-worktree (repository path remote source same-project commit fallback callback)
  (omacs-mr-git--settle-branch
   repository source fallback
   (omacs-mr-git--on-success name callback
     (let* ((branch (plist-get name :branch))
            (record (list :repository repository :path path :branch branch :commit commit
                          :created t :fallback (plist-get name :fallback)))
            (args (list "worktree" "add" "--no-track" "-b" branch "--end-of-options" path commit)))
       (if (omacs-mr-git--exists path)
           (omacs-mr-git--error callback "Worktree path already exists: %s" path)
         (omacs-mr-git--run
          repository args
          (lambda (result)
            (if (zerop (plist-get result :status))
                (omacs-mr-git--verify-worktree
                 record commit
                 (omacs-mr-git--on-success verified callback
                   (if (and same-project (not (plist-get record :fallback)))
                       (omacs-mr-git--set-upstream verified remote source callback)
                     (funcall callback verified))))
              (omacs-mr-git--cleanup-failed-add
               record commit (list :error (omacs-mr-git--diagnostic args result)) callback)))))))))

(defun omacs-mr-git--reattach-mode (record registrations)
  "Return plain or force for a missing RECORD, or nil if occupied."
  (let* ((branch (plist-get record :branch))
         (path (plist-get record :path))
         (at-path (omacs-mr-git--at-path path registrations))
         (at-branch (omacs-mr-git--at-branch branch registrations)))
    (cond
     ((not (or at-path at-branch)) 'plain)
     ((and at-path (eq at-path (car at-branch)) (not (cdr at-branch))
           (plist-get at-path :prunable) (not (plist-get at-path :locked))) 'force))))

(defun omacs-mr-git--reattach (record callback)
  (let ((repository (plist-get record :repository))
        (path (plist-get record :path))
        (branch (plist-get record :branch)))
    (omacs-mr-git--registrations
     repository
     (omacs-mr-git--on-success registrations callback
       (let ((mode (omacs-mr-git--reattach-mode record registrations)))
         (if (or (not mode) (omacs-mr-git--exists path))
             (omacs-mr-git--error callback "Worktree at %s cannot be re-created: path or branch %s is occupied" path branch)
           (omacs-mr-git--branch-tip
            record
            (omacs-mr-git--on-success tip callback
              (omacs-mr-git--owned
               record tip
               (lambda (owned)
                 (cond
                  ((eq (car-safe owned) :error) (funcall callback owned))
                  ((not owned) (omacs-mr-git--error callback "Branch %s no longer belongs to this review" branch))
                  (t
                   (omacs-mr-git--with-output
                       (_ repository
                          (append '("worktree" "add" "--no-guess-remote") (when (eq mode 'force) '("--force"))
                                  (list "--end-of-options" path branch))
                          callback)
                     (omacs-mr-git--verify-worktree record tip callback))))))))))))))

(defun omacs-mr-git-create-worktree (repository remote reference source same-project commit record callback)
  "Create or reuse the worktree for REFERENCE, and pass its record to CALLBACK.
REPOSITORY is the base clone, REMOTE is its target-project remote, SOURCE
is the MR branch and SAME-PROJECT means the MR is not from a fork.  COMMIT
is the fetched full id.  RECORD is nil or the persisted local record.
Existing worktrees are returned unchanged, with :reused t and :state.
Re-created worktrees keep the branch's current commit.  Failure is :error."
  (if (not (and (omacs-mr-git--mr-ref reference) (omacs-mr-git--sha-p commit)))
      (omacs-mr-git--error callback "Invalid merge request number or worktree commit")
    (let* ((repository (omacs-mr-git--true repository))
           (destination (omacs-mr-git--destination repository reference record))
           (path (and destination (omacs-mr-git--true destination)))
           (fallback (format "mr/%d" (plist-get reference :iid)))
           (owned (and (plist-get record :created) (plist-get record :branch) (plist-get record :path)
                       (equal repository (omacs-mr-git--true (plist-get record :repository))))))
      (cond
       ((or (not path) (equal path repository) (string-prefix-p (file-name-as-directory repository) path))
        (omacs-mr-git--error callback "Invalid review worktree path: %s" path))
       ((file-symlink-p destination)
        (omacs-mr-git--error callback "Worktree path already exists: %s" destination))
       (owned
        (let* ((canonical (plist-put (plist-put (copy-sequence record) :path path) :repository repository)))
          (if (omacs-mr-git--exists path)
              (omacs-mr-git--registrations
               repository
               (omacs-mr-git--on-success registrations callback
                 (if (omacs-mr-git--at-path path registrations)
                     (omacs-mr-git--record-state
                      canonical
                      (omacs-mr-git--on-success state callback
                        (funcall callback (append canonical (list :reused t :state state)))))
                   (omacs-mr-git--error callback "Worktree path already exists: %s" path))))
            (omacs-mr-git--reattach canonical callback))))
       ((omacs-mr-git--exists path) (omacs-mr-git--error callback "Worktree path already exists: %s" path))
       (t
        (omacs-mr-git--registrations
         repository
         (omacs-mr-git--on-success registrations callback
           (if (omacs-mr-git--at-path path registrations)
               (omacs-mr-git--error callback "Worktree path is already registered: %s" path)
             (omacs-mr-git--new-worktree repository path remote source same-project commit fallback callback))))))))
  nil)

(defun omacs-mr-git--status-rows (output)
  (let ((fields (split-string output "\0" t)) rows)
    (while fields
      (let* ((field (pop fields))
             (xy (substring field 0 2))
             ;; -z puts a rename's new path before the old one.
             (old (and (string-match-p "[RC]" xy) (pop fields))))
        (push (list :status xy :path (substring field 3) :old-path old) rows)))
    (nreverse rows)))

(defun omacs-mr-git--paths (rows)
  (delete-dups (cl-loop for row in rows
                        collect (plist-get row :path)
                        when (plist-get row :old-path)
                        collect (plist-get row :old-path))))

(defun omacs-mr-git--tracked (path callback)
  (omacs-mr-git--with-output
      (out path '("status" "--porcelain" "-z" "--untracked-files=no" "--ignore-submodules=all") callback)
    (funcall callback (omacs-mr-git--paths (omacs-mr-git--status-rows out)))))

(defconst omacs-mr-git--named-refs
  '("--not" "--branches" "--tags" "--remotes" "--glob=refs/omacs-mr/*"))

(defun omacs-mr-git--unreferenced (path commits callback)
  (if (not commits)
      (funcall callback nil)
    (omacs-mr-git--with-output
        (out path (cons "rev-list" (cons "--stdin" omacs-mr-git--named-refs)) callback
             (concat (string-join commits "\n") "\n"))
      (funcall callback (sort (omacs-mr-git--lines out) #'string<)))))

(defun omacs-mr-git--head-action (directory from document new versions callback)
  (if (equal from new)
      (funcall callback (list :action (if (equal document new) 'nothing 'adopt)))
    (omacs-mr-git--descendant
     directory from new
     (lambda (forward)
       (cond
        ((eq (car-safe forward) :error) (funcall callback forward))
        (forward (funcall callback '(:action fast-forward)))
        ((or (equal from document) (member from versions)) (funcall callback '(:action move)))
        (t
         ;; GitLab lists heads that this clone may never have fetched.
         (omacs-mr-git--with-output
             (out directory
                  (append (list "rev-list" "--ignore-missing" "--end-of-options" from)
                          (mapcar (lambda (sha) (concat "^" sha))
                                  (delete-dups (delq nil (cons new (cons document (copy-sequence versions))))))
                          '("--"))
                  callback)
           (funcall callback (list :action 'refused :reason "The review branch has commits of its own"
                                   :commits (or (omacs-mr-git--lines out) (list from)))))))))))

(defun omacs-mr-git--plan-branch (record state document new versions callback)
  (let* ((repository (plist-get record :repository))
         (branch (plist-get record :branch))
         (path (plist-get record :path))
         (missing (plist-get state :missing))
         (prefix (cond (missing 'recreate)
                       ((not (equal branch (plist-get state :branch))) 'switch-back))))
    (cl-labels
        ((complete (tip action &rest details)
           (funcall callback
                    (append (list :action action :from tip :to new :record record :state state
                                  :document-head document :version-heads versions)
                            details)))
         (classify (tip owned)
           (cond
            ((eq (car-safe owned) :error) (funcall callback owned))
            ;; Merely adopting a commit does not claim ownership of the branch.
            ((and (not owned) (or prefix (not (equal tip new))))
             (complete tip 'refused :reason (format "Branch %s no longer belongs to this review" branch)
                       :commits (and tip (list tip))))
            (t
             (omacs-mr-git--head-action
              repository tip document new versions
              (omacs-mr-git--on-success decision callback
                (let ((action (plist-get decision :action)))
                  (cond
                   ((eq action 'refused) (apply #'complete tip 'refused (cddr decision)))
                   ((and (not missing) (or prefix (memq action '(move fast-forward))))
                    (omacs-mr-git--tracked
                     path
                     (lambda (files)
                       (cond
                        ((eq (car-safe files) :error) (funcall callback files))
                        (files (complete tip 'refused :reason "Tracked files have changed" :files files))
                        (prefix (complete tip prefix :next action))
                        (t (complete tip action))))))
                   (prefix (complete tip prefix :next action))
                   (t (complete tip action)))))))))
         (check-tip ()
           (omacs-mr-git--branch-tip
            record
            (lambda (tip)
              (if (eq (car-safe tip) :error)
                  (funcall callback tip)
                (if (and (not prefix) (not (equal tip (plist-get state :commit))))
                    (complete tip 'refused :reason "Worktree HEAD changed while it was being inspected")
                  (omacs-mr-git--owned record tip (lambda (owned) (classify tip owned)))))))))
      (cond
       (missing
        (omacs-mr-git--registrations
         repository
         (omacs-mr-git--on-success registrations callback
           (if (omacs-mr-git--reattach-mode record registrations)
               (check-tip)
             (complete nil 'refused :reason (format "Worktree path %s or branch %s is occupied" path branch))))))
       ((plist-get state :detached)
        (omacs-mr-git--unreferenced
         path (list (plist-get state :commit))
         (lambda (commits)
           (cond
            ((eq (car-safe commits) :error) (funcall callback commits))
            (commits (complete (plist-get state :commit) 'refused
                               :reason "Detached HEAD has commits that no ref names" :commits commits))
            (t (check-tip))))))
       (t (check-tip))))))

(defun omacs-mr-git-plan-update (record document-head new-head version-heads callback)
  "Plan an update of RECORD to NEW-HEAD without changing any files.
DOCUMENT-HEAD and VERSION-HEADS are the current and earlier MR heads.
Pass CALLBACK a plan with :action, :record, :from and :to.  A switch-back
or a recreation has the subsequent :next action; a move needs user
confirmation.  A refusal has :reason and may have :files or :commits.
An inspection failure is returned as :error."
  (if (not (and (omacs-mr-git--sha-p new-head)
                (or (null document-head) (omacs-mr-git--sha-p document-head))
                (cl-every #'omacs-mr-git--sha-p version-heads)))
      (omacs-mr-git--error callback "Invalid update commit")
    (omacs-mr-git--record-state
     record
     (omacs-mr-git--on-success state callback
       (omacs-mr-git--plan-branch record state document-head new-head version-heads callback)))))

(defun omacs-mr-git--perform-update (plan callback)
  (let* ((action (plist-get plan :action))
         (next (or (plist-get plan :next) action))
         (record (plist-get plan :record))
         (branch (plist-get record :branch))
         (path (plist-get record :path))
         (from (plist-get plan :from))
         (to (plist-get plan :to)))
    (cl-labels ((verify (expected moved)
                  (omacs-mr-git--record-state
                   record
                   (omacs-mr-git--on-success state callback
                     (if (and (equal expected (plist-get state :commit))
                              (equal branch (plist-get state :branch)))
                         (funcall callback
                                  (list :action action :state state
                                        :record (if moved (plist-put (copy-sequence record) :commit to) record)
                                        :recreated (eq action 'recreate)))
                       (omacs-mr-git--error callback "Worktree did not reach %s at %s" branch expected)))))
                (advance ()
                  (let ((args (pcase next
                                ('fast-forward (list "merge" "--ff-only" "--no-overwrite-ignore"
                                                     "--no-autostash" "--end-of-options" to))
                                ('move (list "switch" "--no-overwrite-ignore" "-C" branch
                                             "--end-of-options" to)))))
                    (if (not args)
                        (verify from nil)
                      (omacs-mr-git--record-state
                       record
                       (omacs-mr-git--on-success state callback
                         (if (not (and (equal branch (plist-get state :branch))
                                       (equal from (plist-get state :commit))))
                             (omacs-mr-git--error callback "The worktree changed before the update")
                           (omacs-mr-git--tracked
                            path
                            (lambda (files)
                              (cond
                               ((eq (car-safe files) :error) (funcall callback files))
                               (files (omacs-mr-git--error callback "Tracked files have changed: %s"
                                                          (string-join files ", ")))
                               (t (omacs-mr-git--with-output (_ path args callback)
                                    (verify to t)))))))))))))
      (pcase action
        ('recreate
         (omacs-mr-git--reattach record (omacs-mr-git--on-success reattached callback (advance))))
        ('switch-back
         (omacs-mr-git--with-output
             (_ path (list "switch" "--no-overwrite-ignore" "--no-guess" "--end-of-options" branch) callback)
           (advance)))
        (_ (advance))))))

(defun omacs-mr-git-execute-update (plan callback)
  "Execute a confirmed PLAN and pass CALLBACK the verified state and record.
Callback data are (:action ACTION :state STATE :record RECORD :recreated
BOOL), or :error.  Refuse a plan whose checkout has changed in the meantime."
  (if (eq (plist-get plan :action) 'refused)
      (omacs-mr-git--error callback "%s" (plist-get plan :reason))
    (omacs-mr-git-plan-update
     (plist-get plan :record) (plist-get plan :document-head)
     (plist-get plan :to) (plist-get plan :version-heads)
     (omacs-mr-git--on-success fresh callback
       (if (equal fresh plan)
           (omacs-mr-git--perform-update plan callback)
         (omacs-mr-git--error callback "The worktree changed since the update was planned: %s"
                              (or (plist-get fresh :reason) "plan again")))))))

(defconst omacs-mr-git--diff-args
  '("-c" "core.quotePath=false" "-c" "diff.suppressBlankEmpty=false"
    "-c" "diff.algorithm=myers" "diff" "--no-ext-diff" "--no-textconv"
    "--no-color" "--src-prefix=a/" "--dst-prefix=b/" "--find-renames=30%"
    "--submodule=short" "--ignore-submodules=none" "--inter-hunk-context=0"
    "--output-indicator-new=+" "--output-indicator-old=-" "--output-indicator-context= "))

(defun omacs-mr-git--name-status (output)
  (let ((fields (split-string output "\0" t)) files)
    (while fields
      (let* ((status (pop fields))
             (old (pop fields))
             (new (if (memq (aref status 0) '(?R ?C)) (pop fields) old)))
        (push (list :status status :old-path old :new-path new) files)))
    (nreverse files)))

(defconst omacs-mr-git--hunk-header
  "^@@ -\\([0-9]+\\)\\(?:,\\([0-9]+\\)\\)? +\\+\\([0-9]+\\)\\(?:,\\([0-9]+\\)\\)? @@")

(defun omacs-mr-git--parse-hunks (end)
  (let (hunks)
    (while (re-search-forward omacs-mr-git--hunk-header end t)
      (let* ((start (match-beginning 0))
             (old (string-to-number (match-string 1)))
             (old-count (string-to-number (or (match-string 2) "1")))
             (new (string-to-number (match-string 3)))
             (new-count (string-to-number (or (match-string 4) "1")))
             (old-before (- old (if (zerop old-count) 0 1)))
             (new-before (- new (if (zerop new-count) 0 1)))
             rows)
        (forward-line 1)
        ;; Count the two cursors as in the send prototype, before incrementing.
        (while (and (< (point) end) (not (looking-at-p "^@@ ")))
          (pcase (char-after)
            (?+ (push (list 'added old new) rows) (cl-incf new))
            (?- (push (list 'removed old new) rows) (cl-incf old))
            (?\s (push (list 'unchanged old new) rows) (cl-incf old) (cl-incf new)))
          (forward-line 1))
        (unless (and (= old (+ old-before old-count (if (zerop old-count) 0 1)))
                     (= new (+ new-before new-count (if (zerop new-count) 0 1))))
          (error "Git patch hunk header and body disagree"))
        (push (list :old-before old-before :new-before new-before
                    :old-count old-count :new-count new-count
                    :text (buffer-substring-no-properties start (point)) :rows (nreverse rows))
              hunks)))
    (nreverse hunks)))

(defun omacs-mr-git--patch-files (text)
  (with-temp-buffer
    (insert text)
    (goto-char (point-min))
    (let ((case-fold-search nil) files)
      (while (re-search-forward "^diff --git " nil t)
        (let* ((end (save-excursion
                      (if (re-search-forward "^diff --git " nil t) (match-beginning 0) (point-max))))
               (binary (save-excursion (re-search-forward "^\\(?:Binary files .* differ\\|GIT binary patch\\)" end t)))
               (hunks (unless binary (omacs-mr-git--parse-hunks end))))
          (push (list :hunks hunks :binary (and binary t) :empty-diff (not hunks)) files)
          (goto-char end)))
      (nreverse files))))

(defun omacs-mr-git--pair-patch (sections files)
  (let (paired)
    (dolist (file files)
      (unless sections (error "Git patch has fewer files than name-status"))
      (let ((section (pop sections)))
        ;; A type change is encoded as two patches but one name-status record.
        (when (equal (plist-get file :status) "T")
          (unless sections (error "Git patch is missing a type change's new file"))
          (let* ((new (pop sections))
                 (hunks (nconc (plist-get section :hunks) (plist-get new :hunks))))
            (setq section (list :hunks hunks :empty-diff (not hunks)
                                :binary (or (plist-get section :binary) (plist-get new :binary))))))
        (push (append file section) paired)))
    (when sections (error "Git patch has more files than name-status"))
    (nreverse paired)))

(defun omacs-mr-git--get-patch (repository base head callback)
  (if (not (and (omacs-mr-git--sha-p base) (omacs-mr-git--sha-p head)))
      (omacs-mr-git--error callback "Invalid diff commit")
    (let ((revs (list "--end-of-options" base head "--")))
      (omacs-mr-git--with-output
          (patch repository (append omacs-mr-git--diff-args '("--patch" "-U3") revs) callback)
        (omacs-mr-git--with-output
            (names repository (append omacs-mr-git--diff-args '("--name-status" "-z") revs) callback)
          (let ((result
                 (condition-case failure
                     (list :diff patch :files (omacs-mr-git--pair-patch
                                               (omacs-mr-git--patch-files patch)
                                               (omacs-mr-git--name-status names)))
                   (error (list :error (error-message-string failure))))))
            (funcall callback result)))))))

(defun omacs-mr-git--status-kind (file)
  (aref (plist-get file :status) 0))

(defun omacs-mr-git--index-files (files)
  (let ((index (make-hash-table :test #'equal)))
    (dolist (file files)
      (let ((path (plist-get file :new-path)))
        (unless (and (eq (omacs-mr-git--status-kind file) ?D) (gethash path index))
          (puthash path file index))))
    index))

(defun omacs-mr-git--api-status (entry)
  (cond ((eq (plist-get entry :new-file) t) "A")
        ((eq (plist-get entry :deleted-file) t) "D")
        ((eq (plist-get entry :renamed-file) t) "R")
        (t "M")))

(defun omacs-mr-git--api-file (file entry)
  (let ((file (copy-sequence file)))
    (setq file (plist-put file :too-large (eq (plist-get entry :too-large) t)))
    (plist-put file :empty-diff (or (eq (plist-get entry :empty-diff) t)
                                    (not (plist-get file :hunks))))))

(defun omacs-mr-git--patch-pair (repository triple entry status callback)
  (let* ((old (plist-get entry :old-path)) (new (plist-get entry :new-path))
         (base (plist-get triple :base)) (head (plist-get triple :head))
         (single (member status '("A" "D")))
         (revs (if single
                   (list base head "--" (concat ":(literal)" new))
                 (list (concat base ":" old) (concat head ":" new)))))
    (omacs-mr-git--with-output
        (patch repository (append omacs-mr-git--diff-args '("--no-renames" "--patch" "-U3" "--end-of-options") revs)
               callback)
      (let ((parsed
             (condition-case failure
                 (omacs-mr-git--api-file
                  (append (list :old-path old :new-path new :status status)
                          (car (omacs-mr-git--patch-files patch)))
                  entry)
               (error (list :error (error-message-string failure))))))
        (funcall callback parsed)))))

(defun omacs-mr-git--reconcile (repository triple api-files index callback)
  (if (null api-files)
      (funcall callback index)
    (let ((positions (make-hash-table :test #'equal)) mismatches)
      (cl-labels ((keep (file)
                    (let ((path (plist-get file :new-path)))
                      (unless (and (eq (omacs-mr-git--status-kind file) ?D) (gethash path positions))
                        (puthash path file positions))))
                  (next ()
                    (if-let* ((entry (pop mismatches)))
                        (omacs-mr-git--patch-pair
                         repository triple entry (omacs-mr-git--api-status entry)
                         (omacs-mr-git--on-success file callback
                           (keep file)
                           (next)))
                      (funcall callback positions))))
        (dolist (entry (append api-files nil))
          (let* ((path (plist-get entry :new-path))
                 (status (aref (omacs-mr-git--api-status entry) 0))
                 (local (gethash path index)))
            (if (and local (equal (plist-get entry :old-path) (plist-get local :old-path))
                     (let ((kind (omacs-mr-git--status-kind local)))
                       (or (eq status kind) (and (eq status ?M) (eq kind ?T)))))
                (keep (omacs-mr-git--api-file local entry))
              (push entry mismatches))))
        (next)))))

(defvar omacs-mr-git--maps nil)

(defun omacs-mr-git-position-map (repository triple path-pairs callback)
  "Call CALLBACK with the cached diff map for REPOSITORY, TRIPLE and PATH-PAIRS.
PATH-PAIRS is a list or vector of GitLab path/flag plists, or nil to use
local pairs only.  Result has :triple, :diff, :files and :positions, or :error.
See Commentary for fields of files, hunks and rows.  Treat the map as read-only."
  (let* ((key (list (omacs-mr-git--true repository)
                    (plist-get triple :base) (plist-get triple :start) (plist-get triple :head)
                    path-pairs))
         (cached (assoc key omacs-mr-git--maps)))
    (if cached
        (progn
          (setq omacs-mr-git--maps (cons cached (delq cached omacs-mr-git--maps)))
          (omacs-mr-git--defer callback (cdr cached)))
      (omacs-mr-git--get-patch
       repository (plist-get triple :base) (plist-get triple :head)
       (omacs-mr-git--on-success patch callback
         (omacs-mr-git--reconcile
          repository triple path-pairs (omacs-mr-git--index-files (plist-get patch :files))
          (omacs-mr-git--on-success positions callback
            (let ((map (append (list :triple triple :positions positions) patch)))
              (push (cons key map) omacs-mr-git--maps)
              (when-let* ((last (nthcdr 7 omacs-mr-git--maps))) (setcdr last nil))
              (funcall callback map))))))))
  nil)

(defun omacs-mr-git--locate (file line reverse)
  ;; Return the row, with its two counters, or an unchanged row outside hunks.
  (let ((delta 0)
        (before-key (if reverse :old-before :new-before))
        (count-key (if reverse :old-count :new-count))
        (other-before (if reverse :new-before :old-before))
        (other-count (if reverse :new-count :old-count))
        (skip (if reverse 'added 'removed))
        (column (if reverse 1 2)))
    (catch 'row
      (dolist (hunk (plist-get file :hunks))
        (let* ((before (plist-get hunk before-key))
               (end (+ before (plist-get hunk count-key))))
          (when (<= line before) (throw 'row (if reverse (list 'unchanged line (+ line delta))
                                              (list 'unchanged (+ line delta) line))))
          (when (<= line end)
            (dolist (row (plist-get hunk :rows))
              (when (and (not (eq (car row) skip)) (= (nth column row) line))
                (throw 'row row))))
          (setq delta (- (+ (plist-get hunk other-before) (plist-get hunk other-count)) end))))
      (if reverse (list 'unchanged line (+ line delta)) (list 'unchanged (+ line delta) line)))))

(defun omacs-mr-git--position-reason (file)
  (cond ((not file) 'unchanged-file)
        ((eq (omacs-mr-git--status-kind file) ?D) 'deleted-file)
        ((plist-get file :too-large) 'too-large)
        ((plist-get file :binary) 'binary)
        ((eq (omacs-mr-git--status-kind file) ?T) 'type-change)
        ((plist-get file :empty-diff) 'empty-diff)))

(defun omacs-mr-git-line-location (map path line)
  "Look up existing new-side LINE of PATH in MAP, or return nil.
Return (:kind added|unchanged :old-line COUNTER :new-line LINE).  The old
counter of an added line is for the line code, not a valid old position."
  (let ((file (gethash path (plist-get map :positions))))
    (unless (omacs-mr-git--position-reason file)
      (pcase-let ((`(,kind ,old ,new) (omacs-mr-git--locate file line nil)))
        (list :kind kind :old-line old :new-line new)))))

(defun omacs-mr-git-line-code (path old new)
  "Return GitLab's line code for UTF-8 PATH and counters OLD and NEW."
  (format "%s_%d_%d" (secure-hash 'sha1 (encode-coding-string path 'utf-8-unix)) old new))

(defun omacs-mr-git-comment-position (map place &optional unplaced)
  "Build a GitLab text position and line code from MAP and validated PLACE.
Return (:position POSITION :line-code CODE), or (:reason SYMBOL) when
UNPLACED or there is no anchor for the place's last line."
  (let* ((path (plist-get place :path))
         (file (gethash path (plist-get map :positions)))
         (reason (if unplaced 'unplaced (omacs-mr-git--position-reason file))))
    (if reason (list :reason reason)
      (pcase-let* ((triple (plist-get map :triple))
                   (`(,kind ,old ,new) (omacs-mr-git--locate file (plist-get place :line-end) nil)))
        (list :position (append (list :position_type "text" :base_sha (plist-get triple :base)
                                     :start_sha (plist-get triple :start) :head_sha (plist-get triple :head)
                                     :old_path (plist-get file :old-path) :new_path path :new_line new)
                                (when (eq kind 'unchanged) (list :old_line old)))
              :line-code (omacs-mr-git-line-code path old new))))))

(defun omacs-mr-git-range-hunks (map path first last)
  "Return the exact diff hunk text in MAP touching PATH from FIRST to LAST."
  (let ((file (or (gethash path (plist-get map :positions))
                  (cl-find path (plist-get map :files) :test #'equal
                           :key (lambda (entry) (plist-get entry :new-path))))))
    (mapconcat
     #'identity
     (cl-loop for hunk in (plist-get file :hunks)
              for before = (plist-get hunk :new-before)
              for count = (plist-get hunk :new-count)
              when (and (<= (1+ before) last) (<= first (+ before (max count 1))))
              collect (plist-get hunk :text)))))

(defun omacs-mr-git--carry-place (files path first last)
  (let* ((file (gethash path files))
         (kind (and file (omacs-mr-git--status-kind file))))
    (cond
     ((or (memq kind '(?D ?T)) (plist-get file :binary)) 'moved)
     ((cl-some (lambda (hunk)
                 (cl-some (lambda (row) (and (eq (car row) 'removed) (<= first (nth 1 row) last)))
                          (plist-get hunk :rows)))
               (plist-get file :hunks))
      'moved)
     (t (list :path (if file (plist-get file :new-path) path)
              :line-start (nth 2 (omacs-mr-git--locate file first t))
              :line-end (nth 2 (omacs-mr-git--locate file last t)))))))

(defun omacs-mr-git-carry-function (repository old new callback)
  "Prepare carrying places between OLD and NEW in REPOSITORY.
Pass CALLBACK a function of (PATH FIRST LAST) that returns a new place or
the symbol `moved', or an :error if the diff could not be read."
  (omacs-mr-git-position-map
   repository (list :base old :start old :head new) nil
   (omacs-mr-git--on-success patch callback
     (let ((files (make-hash-table :test #'equal)))
       (dolist (file (plist-get patch :files))
         (unless (memq (omacs-mr-git--status-kind file) '(?A ?C))
           (puthash (plist-get file :old-path) file files)))
       (funcall callback (lambda (path first last) (omacs-mr-git--carry-place files path first last)))))))

(defun omacs-mr-git--batch-blobs (output paths)
  (let ((position 0) (blobs (make-hash-table :test #'equal)))
    (dolist (path paths)
      (let* ((end (or (string-search "\0" output position) (error "Incomplete git cat-file header")))
             (header (substring output position end)))
        (setq position (1+ end))
        (unless (string-suffix-p " missing" header)
          (unless (string-match "\\`[a-f0-9]+ \\([^ ]+\\) \\([0-9]+\\)\\'" header)
            (error "Invalid git cat-file header: %s" header))
          (let ((next (+ position (string-to-number (match-string 2 header)))))
            (unless (and (< next (length output)) (eq (aref output next) 0))
              (error "Incomplete git cat-file object"))
            (when (equal (match-string 1 header) "blob")
              (puthash path (omacs-mr-git--text (substring output position next)) blobs))
            (setq position (1+ next))))))
    blobs))

(defun omacs-mr-git--read-blobs (repository commit paths callback)
  (cond
   ((not (omacs-mr-git--sha-p commit))
    (omacs-mr-git--error callback "Invalid commit for file lookup"))
   ((not paths) (omacs-mr-git--defer callback (list :blobs (make-hash-table :test #'equal))))
   (t
    (let ((input (mapconcat (lambda (path) (concat commit ":" path "\0")) paths "")))
      (omacs-mr-git--with-output
          (out repository '("cat-file" "--batch" "--buffer" "-Z") callback input t)
        (let ((result (condition-case failure
                          (list :blobs (omacs-mr-git--batch-blobs out paths))
                        (error (list :error (error-message-string failure))))))
          (funcall callback result)))))))

(defun omacs-mr-git--line-text (text first last)
  (when (and text (integerp first) (integerp last) (<= 1 first last))
    (let ((start 0) (line 1))
      (while (and start (< line first))
        (setq start (when-let* ((newline (string-search "\n" text start))) (1+ newline)))
        (cl-incf line))
      (when start
        (let ((end start) (length (length text)))
          (while (and end (<= line last))
            (setq end (when (< end length)
                        (if-let* ((newline (string-search "\n" text end))) (1+ newline) length)))
            (cl-incf line))
          (when end (substring text start end)))))))

(defun omacs-mr-git-read-file (repository commit path callback)
  "Read the blob of PATH at COMMIT in REPOSITORY and pass one result to CALLBACK.
Return (:text TEXT), (:missing t) for a non-blob or absent path, or :error."
  (omacs-mr-git--read-blobs
   repository commit (and (omacs-mr-git--safe-path-p path) (list path))
   (omacs-mr-git--on-success result callback
     (if-let* ((text (gethash path (plist-get result :blobs))))
         (funcall callback (list :text text))
       (funcall callback '(:missing t))))))

(defun omacs-mr-git-read-places (repository commit places callback)
  "Read PLACES at COMMIT in REPOSITORY with one git process.
Pass CALLBACK (:places RESULTS) in input order, each (:text TEXT) or
(:missing t) for an invalid or absent place, or pass a single :error."
  (let ((paths (delete-dups (cl-loop for place in places
                                    for path = (plist-get place :path)
                                    when (omacs-mr-git--safe-path-p path) collect path))))
    (omacs-mr-git--read-blobs
     repository commit paths
     (omacs-mr-git--on-success result callback
       (let ((blobs (plist-get result :blobs)))
         (funcall callback
                  (list :places
                        (mapcar (lambda (place)
                                  (if-let* ((text (omacs-mr-git--line-text
                                                   (gethash (plist-get place :path) blobs)
                                                   (plist-get place :line-start) (plist-get place :line-end))))
                                      (list :text text)
                                    '(:missing t)))
                                places))))))))

(defun omacs-mr-git-read-lines (repository commit place callback)
  "Read PLACE at COMMIT in REPOSITORY.
Pass CALLBACK a :text, :missing or :error plist."
  (omacs-mr-git-read-places
   repository commit (list place)
   (omacs-mr-git--on-success result callback
     (funcall callback (car (plist-get result :places))))))

(defun omacs-mr-git-place-exists-p (repository commit place callback)
  "Test PLACE at COMMIT in REPOSITORY; call CALLBACK with t, nil or :error."
  (omacs-mr-git-read-lines
   repository commit place
   (omacs-mr-git--on-success result callback
     (funcall callback (not (plist-get result :missing))))))

(defun omacs-mr-git--config-diff (repository base head patterns callback)
  (cond
   ((not (and (omacs-mr-git--sha-p base) (omacs-mr-git--sha-p head)))
    (omacs-mr-git--error callback "Invalid commit for configuration comparison"))
   ((null patterns) (funcall callback nil))
   (t
    (omacs-mr-git--with-output
        (out repository (append '("diff" "--no-ext-diff" "--no-textconv" "--name-status" "-z"
                                  "--end-of-options")
                                (list base head "--") patterns)
             callback)
      (funcall callback (omacs-mr-git--name-status out))))))

(defun omacs-mr-git--config-digest (entries)
  ;; NUL separates both the path and the id; neither can contain it.
  (secure-hash 'sha256
               (encode-coding-string
                (mapconcat (lambda (entry) (concat (car entry) "\0" (cdr entry) "\0"))
                           (sort entries (lambda (a b) (string< (car a) (car b)))) "")
                'utf-8-unix)))

(defun omacs-mr-git--tree-config (repository commit patterns callback)
  (if (not patterns)
      (funcall callback (omacs-mr-git--config-digest nil))
    ;; The empty tree's id is recognized by Git, even without storing it.
    (omacs-mr-git--with-output
        (empty repository '("hash-object" "-t" "tree" "--stdin") callback)
      (omacs-mr-git--with-output
          (out repository (append '("diff" "--no-ext-diff" "--no-textconv" "--raw" "--no-abbrev"
                                    "--no-renames" "-z" "--ignore-submodules=all" "--end-of-options")
                                  (list (string-trim-right empty) commit "--") patterns)
               callback)
        (let ((fields (split-string out "\0" t)) entries)
          (while fields
            (let ((metadata (split-string (pop fields) " " t))
                  (path (pop fields)))
              (push (cons path (nth 3 metadata)) entries)))
          (funcall callback (omacs-mr-git--config-digest entries)))))))

(defun omacs-mr-git-config-changes (repository base head callback)
  "Compare the omp config files of BASE and HEAD in REPOSITORY.
Pass CALLBACK (:files ENTRIES :digest DIGEST), or :error.  Each entry has
:status, :old-path and :new-path; DIGEST is the configuration at HEAD."
  (let ((patterns omacs-mr-config-patterns))
    (omacs-mr-git--config-diff
     repository base head patterns
     (lambda (files)
       (if (eq (car-safe files) :error)
           (funcall callback files)
         (omacs-mr-git--tree-config
          repository head patterns
          (lambda (digest)
            (funcall callback (if (eq (car-safe digest) :error) digest
                                (list :files files :digest digest))))))))))

(defun omacs-mr-git--file-config (directory patterns callback)
  (if (not patterns)
      (funcall callback (omacs-mr-git--config-digest nil))
    (omacs-mr-git--with-output
        (out directory (append '("ls-files" "--cached" "--others" "-z" "--") patterns) callback)
      (let (regular links entries)
        (dolist (path (delete-dups (split-string out "\0" t)))
          (let ((file (expand-file-name path directory)))
            (when (file-in-directory-p (file-name-directory file) directory)
              (if-let* ((link (file-symlink-p file)))
                  (push (cons path link) links)
                (when (file-regular-p file) (push path regular))))))
        (cl-labels ((hash-links ()
                      (if-let* ((entry (pop links)))
                          (omacs-mr-git--with-output
                              (oid directory '("hash-object" "--stdin") callback (cdr entry))
                            (push (cons (car entry) (string-trim-right oid)) entries)
                            (hash-links))
                        (funcall callback (omacs-mr-git--config-digest entries))))
                    (hash-files ()
                      (if (not regular)
                          (hash-links)
                        (let ((batch (cl-loop repeat 128 while regular collect (pop regular))))
                          (omacs-mr-git--with-output
                              (out directory (append '("hash-object" "--end-of-options") batch) callback)
                            (setq entries (nconc (cl-mapcar #'cons batch (omacs-mr-git--lines out)) entries))
                            (hash-files))))))
          (hash-files))))))

(defun omacs-mr-git-worktree-config (path base callback)
  "Check the worktree at PATH for configuration changes against BASE.
Pass CALLBACK (:commit SHA :files ENTRIES :status ROWS :digest DIGEST)
or :error.  ROWS hold :status, :path and :old-path for changed files."
  (let ((patterns omacs-mr-config-patterns))
    (omacs-mr-git-worktree-state
     path
     (omacs-mr-git--on-success state callback
       (let ((head (plist-get state :commit)))
         (if (not head)
             (omacs-mr-git--error callback "Worktree is missing: %s" path)
           (omacs-mr-git--config-diff
            path base head patterns
            (lambda (files)
              (if (eq (car-safe files) :error)
                  (funcall callback files)
                (if (not patterns)
                    (funcall callback (list :commit head :files nil :status nil
                                            :digest (omacs-mr-git--config-digest nil)))
                  (omacs-mr-git--with-output
                      (out path (append '("status" "--porcelain" "-z" "--untracked-files=all" "--ignored" "--")
                                        patterns)
                           callback)
                    (let ((rows (omacs-mr-git--status-rows out)))
                      (omacs-mr-git--file-config
                       path patterns
                       (lambda (digest)
                         (funcall callback (if (eq (car-safe digest) :error) digest
                                             (list :commit head :files files :status rows :digest digest)))))))))))))))))

(defun omacs-mr-git--sync (function &rest arguments)
  "Run the existing read pipeline without yielding inside a session callback."
  (let ((omacs-mr-git--synchronous t) value)
    (apply function (append arguments (list (lambda (result) (setq value result)))))
    value))

(defun omacs-mr-git-worktree-config-sync (path base)
  "Return the configuration of PATH compared with BASE before process launch."
  (omacs-mr-git--sync #'omacs-mr-git-worktree-config path base))

(defun omacs-mr-git-worktree-state-sync (path)
  "Return the branch and commit of PATH before process launch."
  (omacs-mr-git--sync #'omacs-mr-git-worktree-state path))

(defun omacs-mr-git-config-changes-sync (repository base head)
  "Return the configuration change in REPOSITORY between BASE and HEAD."
  (omacs-mr-git--sync #'omacs-mr-git-config-changes repository base head))

(defun omacs-mr-git-read-places-sync (repository commit places)
  "Return the text of PLACES in COMMIT without yielding to RPC handlers."
  (omacs-mr-git--sync #'omacs-mr-git-read-places repository commit places))

(defun omacs-mr-git-position-map-sync (repository triple path-pairs)
  "Return the diff position map for TRIPLE with PATH-PAIRS in REPOSITORY."
  (omacs-mr-git--sync #'omacs-mr-git-position-map repository triple path-pairs))

(defun omacs-mr-git--nested-slice (root queue nested submodules callback)
  (let ((deadline (+ (float-time) 0.006)))
    (while (and queue (< (float-time) deadline))
      (let* ((directory (pop queue))
             (relative (file-relative-name directory root))
             (git (expand-file-name ".git" directory)))
        (unless (member relative submodules)
          (condition-case failure
              (if (and (not (equal directory root))
                       (or (omacs-mr-git--exists git)
                           (and (file-regular-p (expand-file-name "HEAD" directory))
                                (file-directory-p (expand-file-name "objects" directory))
                                (file-directory-p (expand-file-name "refs" directory)))))
                  (push relative nested)
                (dolist (child (directory-files directory t directory-files-no-dot-files-regexp t))
                  (when (and (not (equal child git)) (not (file-symlink-p child)) (file-directory-p child))
                    (push child queue))))
            (file-error (setq queue nil nested (list :error (error-message-string failure))))))))
    (if queue
        (run-at-time 0 nil #'omacs-mr-git--nested-slice root queue nested submodules callback)
      (funcall callback (if (eq (car-safe nested) :error) nested (sort nested #'string<))))))

(defun omacs-mr-git--submodules (path callback)
  (omacs-mr-git--with-output (out path '("submodule" "status") callback)
    (if (not (string-match-p "^[-+ U]" out))
        (funcall callback nil)
      (omacs-mr-git--with-output (index path '("ls-files" "--stage" "-z") callback)
        (let (modules)
          (dolist (field (split-string index "\0" t))
            (when (string-match "\\`160000 [0-9a-f]+ [0-3]\t" field)
              (let ((name (substring field (match-end 0))))
                (when (omacs-mr-git--exists (expand-file-name (concat name "/.git") path))
                  (push name modules)))))
          (funcall callback (sort (delete-dups modules) #'string<)))))))

(defun omacs-mr-git--reflog-only (record state callback)
  (let* ((path (plist-get record :path))
         (branch (concat "refs/heads/" (plist-get record :branch)))
         (head (plist-get state :commit)))
    (omacs-mr-git--with-output (head-log path '("log" "-g" "--format=%H" "HEAD" "--") callback)
      (cl-labels ((finish (branch-log)
                    (omacs-mr-git--unreferenced
                     path (delete-dups (append (omacs-mr-git--lines head-log) (omacs-mr-git--lines branch-log)))
                     (lambda (commits)
                       (if (eq (car-safe commits) :error)
                           (funcall callback commits)
                         (omacs-mr-git--unreferenced
                          path (list head)
                          (lambda (unreferenced)
                            (funcall callback
                                     (if (eq (car-safe unreferenced) :error) unreferenced
                                       (list :unreferenced unreferenced
                                             :reflog-only (cl-set-difference commits unreferenced :test #'equal)))))))))))
        (omacs-mr-git--oid
         path branch
         (lambda (tip)
           (cond
            ((eq (car-safe tip) :error) (funcall callback tip))
            ((not tip) (finish ""))
            (t (omacs-mr-git--with-output
                   (log path (list "log" "-g" "--format=%H" "--end-of-options" branch "--") callback)
                 (finish log))))))))))

(defun omacs-mr-git-look-removal (record callback)
  "Inspect RECORD before removal and pass CALLBACK a single inventory or :error.
The inventory has :state, :tracked, :untracked, :ignored, :submodules,
:nested, :unreferenced and :reflog-only; see Commentary."
  (let ((path (plist-get record :path)))
    (omacs-mr-git--record-state
     record
     (omacs-mr-git--on-success state callback
       (if (plist-get state :missing)
           (funcall callback (list :state state))
         (omacs-mr-git--with-output
             (out path '("status" "--porcelain" "-z" "--untracked-files=all" "--ignored"
                         "--ignore-submodules=none")
                  callback)
           (let (tracked untracked ignored)
             (dolist (row (omacs-mr-git--status-rows out))
               (pcase (plist-get row :status)
                 ("??" (push (plist-get row :path) untracked))
                 ("!!" (push (plist-get row :path) ignored))
                 (_ (setq tracked (nconc (omacs-mr-git--paths (list row)) tracked)))))
             (omacs-mr-git--submodules
              path
              (lambda (modules)
                (if (eq (car-safe modules) :error)
                    (funcall callback modules)
                  (let ((root (omacs-mr-git--true path)))
                    (run-at-time
                     0 nil #'omacs-mr-git--nested-slice root (list root) nil modules
                     (lambda (nested)
                       (if (eq (car-safe nested) :error)
                           (funcall callback nested)
                         (omacs-mr-git--reflog-only
                          record state
                          (omacs-mr-git--on-success commits callback
                            (funcall callback
                                     (append (list :state state :tracked (sort (delete-dups tracked) #'string<)
                                                   :untracked (sort untracked #'string<) :ignored (sort ignored #'string<)
                                                   :submodules modules :nested nested)
                                             commits))))))))))))))))))

(defun omacs-mr-git--delete-review-branch (record reference document-head callback)
  (let* ((repository (plist-get record :repository))
         (branch (plist-get record :branch))
         (ref (omacs-mr-git--mr-ref reference))
         (answer (list :removed t :branch-deleted nil :branch branch)))
    (cl-labels ((failed (result) (funcall callback (append result answer)))
                (delete-owned (tip)
                  (omacs-mr-git--owned
                   record tip
                   (lambda (owned)
                     (cond
                      ((eq (car-safe owned) :error) (failed owned))
                      ((not owned) (funcall callback answer))
                      (t
                       (let ((args (list "branch" "-D" "--end-of-options" branch)))
                         (omacs-mr-git--run
                          repository args
                          (lambda (result)
                            (if (zerop (plist-get result :status))
                                (funcall callback (plist-put answer :branch-deleted t))
                              (failed (list :error (omacs-mr-git--diagnostic args result)))))))))))))
      (omacs-mr-git--branch-tip
       record
       (lambda (tip)
         (cond
          ((eq (car-safe tip) :error) (failed tip))
          ((not (and tip (plist-get record :created))) (funcall callback answer))
          ((equal tip document-head) (delete-owned tip))
          (t (omacs-mr-git--oid
              repository ref
              (lambda (head)
                (cond
                 ((eq (car-safe head) :error) (failed head))
                 ((equal tip head) (delete-owned tip))
                 (t (funcall callback answer))))))))))))

(defun omacs-mr-git-remove-worktree (record reference document-head look callback)
  "Remove RECORD's worktree after comparing it to the confirmed inventory LOOK.
REFERENCE and DOCUMENT-HEAD govern branch deletion.  Pass CALLBACK
(:removed t :branch-deleted BOOL :branch NAME), or :error; :changed contains
the fresh inventory if it differs from LOOK.  If only branch deletion fails
the :error also has :removed t.  The caller stops the session beforehand."
  (if (not (omacs-mr-git--mr-ref reference))
      (omacs-mr-git--error callback "Invalid merge request number")
    (omacs-mr-git-look-removal
     record
     (omacs-mr-git--on-success actual callback
       (let* ((state (plist-get actual :state))
              (path (plist-get record :path))
              (tracked (plist-get actual :tracked))
              (commits (plist-get actual :unreferenced)))
         (cond
          ((not (equal look actual)) (funcall callback (list :error "The worktree inventory changed" :changed actual)))
          ((plist-get state :missing) (omacs-mr-git--error callback "Worktree is missing: %s" path))
          (tracked (omacs-mr-git--error callback "Tracked files have changed: %s" (string-join tracked ", ")))
          (commits (omacs-mr-git--error callback "HEAD has commits that no ref names: %s" (string-join commits ", ")))
          ((not (equal (plist-get state :branch) (plist-get record :branch)))
           (omacs-mr-git--error callback "Worktree is not on the review branch"))
          (t
           (omacs-mr-git--with-output
               (_ (plist-get record :repository)
                  (append '("worktree" "remove")
                          (when (or (plist-get actual :untracked) (plist-get actual :submodules)) '("--force"))
                          (list "--end-of-options" path))
                  callback)
             (omacs-mr-git--delete-review-branch record reference document-head callback)))))))))

(provide 'omacs-mr-git)
;;; omacs-mr-git.el ends here
