;;; omacs-mr-gitlab.el --- GitLab merge request API  -*- lexical-binding: t; -*-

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

;; The asynchronous read API calls CALLBACK once with a plist:
;; (:ok BOOL :status HTTP-CODE-OR-NIL :data DATA :headers ALIST :error STRING-OR-NIL
;;  :kind KIND).  Headers have lower-case string keys; the status and headers
;; are those of the last response processed.  Failure kinds are `http',
;; `transport', `invalid-response', `timeout' and (MR only) `diff-refs-pending'.
;; Failed reads have nil data except the latter, which returns the latest MR.
;; DIRECTORY is a local repository root; when nil, the reference's :host and
;; :project are used explicitly.  HOST is a host with an optional port.
;;
;; - `omacs-mr-gitlab-call' (DIRECTORY HOST METHOD PATH CALLBACK &optional
;;   BODY PAGINATE): glab API call with a JSON-serializable BODY (nil omits it).
;;   DATA is JSON (plists, vectors, nil for null, :false for false), or a list
;;   of rows from every page when PAGINATE is non-nil.  A 204 has nil data.
;;   Returns the child process, or nil if it could not start.
;; - `omacs-mr-gitlab-user' (DIRECTORY HOST CALLBACK): a person plist
;;   (:id :username :name :web-url).
;; - `omacs-mr-gitlab-version' (DIRECTORY HOST CALLBACK): API object as-is.
;; - `omacs-mr-gitlab-project' (DIRECTORY CALLBACK &optional REFERENCE): plist
;;   (:id :project :web-url :http-url-to-repo :ssh-url-to-repo).
;; - `omacs-mr-gitlab-list' (DIRECTORY CALLBACK): DATA is the first page of
;;   MR rows; the result also has :next-page (boolean).  A row has :iid,
;;   :project-id, :title, :author (person), :reviewers and :assignees (lists
;;   of people), :draft, :head, :merge-status, :notes-count,
;;   :blocking-discussions-resolved, :updated-at, :source-branch, :target-branch,
;;   :source-project-id, :target-project-id, :reference and :web-url.
;; - `omacs-mr-gitlab-mr' (DIRECTORY REFERENCE CALLBACK &optional NO-WAIT):
;;   an MR row with :description, :state (GitLab's string), and :triple
;;   (:base :start :head).  Poll for a complete triple with a head that
;;   matches the MR's own head, unless NO-WAIT.  An unready :triple is nil.
;; - `omacs-mr-gitlab-diffs' (DIRECTORY REFERENCE CALLBACK): list of file
;;   plists (:old-path :new-path :new-file :renamed-file :deleted-file
;;   :too-large :collapsed :empty), with Lisp booleans.
;; - `omacs-mr-gitlab-versions' (DIRECTORY REFERENCE CALLBACK): head SHA list.
;; - `omacs-mr-gitlab-discussions' (DIRECTORY REFERENCE CALLBACK): a list of
;;   thread plists (:id :resolved :resolvable :notes).  A note plist has
;;   :id, :author (person), :created-at, :body and :position.  The latter is
;;   nil or a GitLab position plist (below), augmented with :head, :path,
;;   :line-start and :line-end for display.  System notes are left out;
;;   :highest-note-id in the result does include their ids (0 if no notes).
;; - `omacs-mr-gitlab-draft-notes' (DIRECTORY REFERENCE CALLBACK): pending
;;   draft objects as-is, a list of plists including :id, :note, :line_code,
;;   :position, :author_id and :discussion_id.
;;
;; Pure helpers (no I/O):
;; - `omacs-mr-gitlab-parse-reference' (TEXT &optional DEFAULT): reference
;;   (:host :project :iid), or nil for invalid input.  Missing host/project
;;   take those of DEFAULT when applicable, otherwise are nil.
;; - `omacs-mr-gitlab-mr-url' (REFERENCE &optional WEB-URL): the canonical
;;   web URL, HTTPS by default, or nil for an incomplete reference.
;; - `omacs-mr-gitlab-note-url' (REFERENCE NOTE-ID &optional WEB-URL): the
;;   MR URL with #note_ID, or nil if no MR URL.
;; - `omacs-mr-gitlab-classify-threads' (THREADS ISSUES HEAD): plist with
;;   :sent (alist (issue-id . thread)) and :other (thread list).  Issue
;;   plists have :id, :note-id and :discussion-id.  Each returned thread
;;   gains :earlier-version, a Lisp boolean.
;; - `omacs-mr-gitlab-digest' (BODY POSITION): hex SHA-256 of exact text and
;;   the position's paths and lines, independent of key order and SHAs.
;;
;; A position to send is nil or a GitLab JSON object with :position_type
;; ("text"), :base_sha, :start_sha, :head_sha, :old_path, :new_path and
;; :old_line and/or :new_line.  Comments have :id (issue id), :body (exact
;; text as sent), :position, :line-code (expected or nil), and :digest.
;; Records are plists for ALL issues in the document, including those not
;; selected for this send.  They have :id, :draft-id, :draft-sum, :draft-by
;; (username), :note-id and the current :body and :position when available.
;; IDs returned by GitLab are integers, except discussion ids (strings).
;;
;; - `omacs-mr-gitlab-send' (DIRECTORY REFERENCE TRIPLE COMMENTS CALLBACK):
;;   start a send in preview order, returning an opaque handle.  The caller
;;   must compare the preview first.  CALLBACK receives the events below.
;; - `omacs-mr-gitlab-settle' (DIRECTORY REFERENCE RECORDS SEND-FLOOR CALLBACK):
;;   settle an interrupted send, under the caller's lock, without publishing.
;;   SEND-FLOOR is the recorded highest note id, or nil before the first send.
;;   Returns an opaque handle and uses the same callback protocol.
;; - `omacs-mr-gitlab-cancel' (HANDLE): request cancellation of a send;
;;   returns t if accepted, nil after publication started or for settle.
;;
;; Event plists have :type and these additional keys:
;;   confirm       :account (username), :continue (call once with yes or nil;
;;                 acquire the document lock before answering yes)
;;   recheck       :continue (call once with (:records LIST :send-floor ID)
;;                 after comparing the locked document, or nil to stop)
;;   floor         :send-floor
;;   draft-created :issue-id :draft-id :draft-sum :draft-by
;;   draft-cleared :issue-id :draft-id (persist before DELETE)
;;   placed-no     :issue-id
;;   sent          :issue-id :note-id :discussion-id :sent-at :sent-by :thread
;;                 (persist together with removing the draft record)
;;   unconfirmed   :issue-id (persist together with removing the draft record)
;;   leftover      :draft (pending GitLab object), :continue (one-shot yes/nil)
;;   progress      :done :total (drafts checked, excluding recovered issues)
;;   finished      no other fields; release the lock
;;   failed        :kind :message, with optional :status :issue-id; release lock
;; Send-specific failure kinds are `stale-mr', `preview-changed', `cancelled',
;; `account-changed', `missing-floor', `unexpected-status', `missing-line-code',
;; `wrong-position', `missing-draft' and `unmatched'.
;; The caller must finish writing each effect before returning from CALLBACK.
;; If publication fails, its effect is unknown: draft records are retained.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'rx)
(require 'seq)
(require 'subr-x)
(require 'url-util)

(defcustom omacs-mr-glab-program "glab"
  "Program for GitLab API calls."
  :type 'string
  :group 'omacs-mr)

(defcustom omacs-mr-request-timeout 30
  "Seconds before killing a glab process."
  :type 'number
  :group 'omacs-mr)

(defcustom omacs-mr-diff-refs-timeout 30
  "Seconds to wait for GitLab to compute a merge request's diff refs."
  :type 'number
  :group 'omacs-mr)

(defconst omacs-mr-gitlab--status-line
  (rx "HTTP/" (+ (any "0-9.")) " " (group (= 3 digit))
      (optional (any " \t") (* (not (any "\r\n")))) (optional "\r") "\n"))

(defun omacs-mr-gitlab--log (method path result started)
  (let ((status (or (plist-get result :status) (plist-get result :kind)))
        (duration (- (float-time) started)))
    (if (fboundp 'omacs-log)
        (omacs-log "glab %s %s %s %.3fs" method path status duration)
      (with-current-buffer (get-buffer-create "*omacs-log*")
        (let ((inhibit-read-only t))
          (save-excursion
            (goto-char (point-max))
            (insert (format-time-string "%Y-%m-%d %H:%M:%S ")
                    (format "glab %s %s %s %.3fs\n" method
                            (replace-regexp-in-string "[\r\n]+" " " path)
                            status duration))))))))

(declare-function omacs-log "omacs" (format-string &rest args))

(defun omacs-mr-gitlab--result (kind &optional status headers error data)
  (list :ok (not kind) :status status :data data :headers headers
        :error error :kind kind))

(defun omacs-mr-gitlab--headers ()
  (let (headers)
    (while (looking-at (rx (group (+ (not (any ":\r\n")))) ":"
                           (group (* (not (any "\r\n")))) (optional "\r") "\n"))
      (let ((name (match-string 1)) (value (match-string 2)))
        (goto-char (match-end 0))
        (push (cons (downcase name) (string-trim value)) headers)))
    (unless (looking-at "\r?\n")
      (throw 'invalid-response "Incomplete HTTP headers from glab"))
    (goto-char (match-end 0))
    (nreverse headers)))

(defun omacs-mr-gitlab--json ()
  (json-parse-buffer :object-type 'plist :null-object nil :false-object :false))

(defun omacs-mr-gitlab--http-error (status)
  (let* ((body (condition-case nil
                   (omacs-mr-gitlab--json)
                 (json-error
                  (let ((start (point)))
                    (save-excursion
                      (if (re-search-forward (concat "^" omacs-mr-gitlab--status-line) nil t)
                          (string-trim (buffer-substring-no-properties start (match-beginning 0)))
                        (string-trim (buffer-substring-no-properties start (point-max)))))))))
         (value (if (and (consp body) (keywordp (car body)))
                    (or (plist-get body :message) (plist-get body :error) body)
                  body)))
    (cond ((or (null value) (equal value "")) (format "HTTP %d" status))
          ((stringp value) value)
          (t (json-serialize value :null-object nil :false-object :false)))))

(defun omacs-mr-gitlab--read-output (stdout stderr paginate)
  (with-current-buffer stdout
    (goto-char (point-min))
    (if (not (looking-at omacs-mr-gitlab--status-line))
        (let ((message (with-current-buffer stderr (string-trim (buffer-string)))))
          (omacs-mr-gitlab--result 'transport nil nil
                                  (if (string-empty-p message) "No HTTP response from glab" message)))
      (let (status headers data pages)
        (catch 'http-error
          (let ((invalid
                 (catch 'invalid-response
                   (while (looking-at omacs-mr-gitlab--status-line)
                     (setq status (string-to-number (match-string 1))
                           headers nil)
                     (goto-char (match-end 0))
                     (setq headers (omacs-mr-gitlab--headers))
                     (unless (<= 200 status 299)
                       (throw 'http-error
                              (omacs-mr-gitlab--result 'http status headers
                                                      (omacs-mr-gitlab--http-error status))))
                     (setq data (unless (= status 204)
                                  (condition-case nil
                                      (omacs-mr-gitlab--json)
                                    (json-error
                                     (throw 'invalid-response "Incomplete or invalid JSON from glab")))))
                     (when (and paginate (/= status 204))
                       (unless (vectorp data)
                         (throw 'invalid-response "Expected a JSON array from glab"))
                       (push (append data nil) pages))
                     (skip-chars-forward " \t\r\n"))
                   (cond
                    ((not (eobp)) "Unexpected data after JSON response from glab")
                    ((and paginate
                          (cl-some (lambda (header)
                                     (pcase (car header)
                                       ("x-next-page" (not (string-empty-p (cdr header))))
                                       ("link" (string-match-p (rx "rel=" (optional "\"") "next" word-end)
                                                               (cdr header)))))
                                   headers))
                     "Incomplete paginated response from glab")))))
            (if invalid
                (omacs-mr-gitlab--result 'invalid-response status headers invalid)
              (omacs-mr-gitlab--result nil status headers nil
                                      (if paginate (apply #'nconc (nreverse pages)) data)))))))))

(defun omacs-mr-gitlab-call (directory host method path callback &optional body paginate)
  "Run glab asynchronously and give CALLBACK one result plist.
Run in DIRECTORY, or outside a clone with HOST.  Send METHOD to PATH with
JSON BODY on standard input when non-nil.  For PAGINATE, concatenate page
arrays as a list.  Result keys: :ok, :status, :data, :headers, :error, :kind."
  (let* ((argv (append (list omacs-mr-glab-program "api")
                       (unless (equal method "GET") (list "-X" method))
                       (list path)
                       (when paginate (list "--paginate"))
                       (list "--include")
                       (when body (list "--input" "-" "-H" "Content-Type: application/json"))))
         (input (when body (json-serialize body :null-object nil :false-object :false)))
         (process-environment (copy-sequence process-environment))
         (default-directory (if directory (file-name-as-directory (expand-file-name directory)) "/"))
         (stdout (generate-new-buffer " *omacs-mr stdout*"))
         (stderr (generate-new-buffer " *omacs-mr stderr*"))
         (started (float-time))
         process pipe timer done)
    (dolist (setting '(("GLAB_NO_PROMPT" . "true") ("GLAB_CHECK_UPDATE" . "false")
                       ("GLAB_SEND_TELEMETRY" . "false") ("GLAB_PAGER" . "cat")
                       ("NO_COLOR" . "1")))
      (setenv (car setting) (cdr setting)))
    (setenv "GITLAB_HOST" (unless directory host))
    (cl-labels ((finish (result)
                  (unless done
                    (setq done t)
                    (when timer (cancel-timer timer))
                    (when (process-live-p process) (delete-process process))
                    (when (process-live-p pipe) (delete-process pipe))
                    (kill-buffer stdout)
                    (kill-buffer stderr)
                    (omacs-mr-gitlab--log method path result started)
                    (funcall callback result)))
                (ended (_process _event)
                  ;; Each pipe has delivered its own data before its sentinel runs.
                  (when (and (not done) process
                             (not (process-live-p process)) (not (process-live-p pipe)))
                    (finish (omacs-mr-gitlab--read-output stdout stderr paginate)))))
      (let ((startup-error
             (condition-case err
                 (progn
                   (setq pipe (make-pipe-process :name "omacs-mr glab stderr" :buffer stderr
                                                 :coding 'utf-8-unix :noquery t :sentinel #'ended))
                   (setq process (make-process :name "omacs-mr glab" :buffer stdout
                                               :command argv :connection-type 'pipe :stderr pipe
                                               :coding 'utf-8-unix :noquery t :sentinel #'ended))
                   nil)
               (file-error (error-message-string err)))))
        (if startup-error
            (run-at-time 0 nil #'finish (omacs-mr-gitlab--result 'transport nil nil startup-error))
          (setq timer (run-at-time omacs-mr-request-timeout nil
                                   (lambda ()
                                     (finish (omacs-mr-gitlab--result 'timeout nil nil
                                                                     "GitLab request timed out")))))
          ;; A child that exits while receiving input still has an HTTP/transport
          ;; result; the sentinel, not a broken stdin pipe, is authoritative.
          (condition-case nil
              (progn
                (when input (process-send-string process input))
                (process-send-eof process))
            (error nil))))
      process)))

(defun omacs-mr-gitlab--project-route (directory reference)
  (concat "projects/" (if directory ":fullpath"
                        (url-hexify-string (plist-get reference :project)))))

(defun omacs-mr-gitlab--route (directory reference suffix)
  (concat (omacs-mr-gitlab--project-route directory reference)
          (format "/merge_requests/%d" (plist-get reference :iid)) suffix))

(defun omacs-mr-gitlab--map-result (callback transform)
  (lambda (result)
    (when (plist-get result :ok)
      (setf (plist-get result :data) (funcall transform (plist-get result :data))))
    (funcall callback result)))

(defun omacs-mr-gitlab--person (person)
  (when person
    (list :id (plist-get person :id) :username (plist-get person :username)
          :name (plist-get person :name) :web-url (plist-get person :web_url))))

(defun omacs-mr-gitlab-user (directory host callback)
  "Read the active account, calling CALLBACK with a result whose data is a person.
Use DIRECTORY or, when nil, HOST, as in `omacs-mr-gitlab-call'."
  (omacs-mr-gitlab-call directory host "GET" "user"
                        (omacs-mr-gitlab--map-result callback #'omacs-mr-gitlab--person)))

(defun omacs-mr-gitlab-version (directory host callback)
  "Read GitLab's version in DIRECTORY or for HOST; CALLBACK gets the API result."
  (omacs-mr-gitlab-call directory host "GET" "version" callback))

(defun omacs-mr-gitlab-project (directory callback &optional reference)
  "Read DIRECTORY's project, or the explicit REFERENCE when DIRECTORY is nil.
CALLBACK gets a GitLab result whose data has :id, :project, :web-url,
:http-url-to-repo and :ssh-url-to-repo."
  (omacs-mr-gitlab-call directory (plist-get reference :host) "GET"
                        (omacs-mr-gitlab--project-route directory reference)
                        (omacs-mr-gitlab--map-result
                         callback
                         (lambda (project)
                           (list :id (plist-get project :id)
                                 :project (plist-get project :path_with_namespace)
                                 :web-url (plist-get project :web_url)
                                 :http-url-to-repo (plist-get project :http_url_to_repo)
                                 :ssh-url-to-repo (plist-get project :ssh_url_to_repo))))))

(defun omacs-mr-gitlab--mr-row (mr)
  (list :iid (plist-get mr :iid) :project-id (plist-get mr :project_id)
        :title (plist-get mr :title) :author (omacs-mr-gitlab--person (plist-get mr :author))
        :reviewers (mapcar #'omacs-mr-gitlab--person (plist-get mr :reviewers))
        :assignees (mapcar #'omacs-mr-gitlab--person (plist-get mr :assignees))
        :draft (eq t (plist-get mr :draft)) :head (plist-get mr :sha)
        :merge-status (plist-get mr :detailed_merge_status)
        :notes-count (plist-get mr :user_notes_count)
        :blocking-discussions-resolved (eq t (plist-get mr :blocking_discussions_resolved))
        :updated-at (plist-get mr :updated_at)
        :source-branch (plist-get mr :source_branch) :target-branch (plist-get mr :target_branch)
        :source-project-id (plist-get mr :source_project_id)
        :target-project-id (plist-get mr :target_project_id)
        :reference (plist-get (plist-get mr :references) :full)
        :web-url (plist-get mr :web_url)))

(defun omacs-mr-gitlab-list (directory callback)
  "List one page of open MRs in DIRECTORY, most recently updated first.
CALLBACK gets a GitLab result whose data is a list of MR rows (see the
Commentary).  The result has :next-page non-nil if older MRs are hidden."
  (omacs-mr-gitlab-call
   directory nil "GET"
   (concat "projects/:fullpath/merge_requests?scope=all&state=opened"
           "&order_by=updated_at&sort=desc&per_page=100")
   (lambda (result)
     (when (plist-get result :ok)
       (let ((next (cdr (assoc "x-next-page" (plist-get result :headers)))))
         (setq result (plist-put result :next-page (and next (not (string-empty-p next))))))
       (setf (plist-get result :data) (mapcar #'omacs-mr-gitlab--mr-row (plist-get result :data))))
     (funcall callback result))))

(defun omacs-mr-gitlab--triple (position)
  (let ((base (plist-get position :base_sha)) (start (plist-get position :start_sha))
        (head (plist-get position :head_sha)))
    (when (cl-every (lambda (value) (and (stringp value) (not (string-empty-p value))))
                    (list base start head))
      (list :base base :start start :head head))))

(defun omacs-mr-gitlab--mr-detail (mr)
  (let ((triple (omacs-mr-gitlab--triple (plist-get mr :diff_refs))))
    (nconc (omacs-mr-gitlab--mr-row mr)
           (list :description (plist-get mr :description) :state (plist-get mr :state)
                 :triple (and (equal (plist-get triple :head) (plist-get mr :sha)) triple)))))

(defun omacs-mr-gitlab-mr (directory reference callback &optional no-wait)
  "Read REFERENCE in DIRECTORY, polling for its current triple unless NO-WAIT.
CALLBACK gets a GitLab result with MR detail data.  If polling cannot obtain
current refs in time, :kind is `diff-refs-pending' and data is the latest MR."
  (let ((deadline (+ (float-time) omacs-mr-diff-refs-timeout))
        (request-timeout omacs-mr-request-timeout)
        (host (plist-get reference :host))
        (route (omacs-mr-gitlab--route directory reference ""))
        latest)
    (cl-labels ((read-mr ()
                  (let* ((remaining (- deadline (float-time)))
                         (bounded (and latest (< remaining request-timeout))))
                    (if (and latest (<= remaining 0))
                        (pending latest)
                      (let ((omacs-mr-request-timeout (if bounded remaining request-timeout)))
                        (omacs-mr-gitlab-call directory host "GET" route
                                              (lambda (result) (received result bounded)))))))
                (pending (result)
                  (setf (plist-get result :ok) nil
                        (plist-get result :kind) 'diff-refs-pending
                        (plist-get result :error) "GitLab has not computed the diff yet")
                  (funcall callback result))
                (received (result bounded)
                  (if (not (plist-get result :ok))
                      (if (and bounded (eq (plist-get result :kind) 'timeout))
                          (pending latest)
                        (funcall callback result))
                    (let* ((mr (omacs-mr-gitlab--mr-detail (plist-get result :data)))
                           (url (plist-get mr :web-url))
                           (actual (and directory (stringp url) (omacs-mr-gitlab-parse-reference url))))
                      ;; :fullpath may resolve to another remote's project in a
                      ;; multi-remote clone. Never act on another MR with the same IID.
                      (if (and directory
                               (not (and (equal (plist-get actual :host) (downcase host))
                                         (equal (plist-get actual :project) (plist-get reference :project))
                                         (eql (plist-get actual :iid) (plist-get reference :iid)))))
                          (funcall callback
                                   (omacs-mr-gitlab--result
                                    'wrong-merge-request (plist-get result :status) (plist-get result :headers)
                                    (format "glab did not resolve %s/%s!%d from this repository"
                                            host (plist-get reference :project) (plist-get reference :iid))))
                        (let ((remaining (- deadline (float-time))))
                          (setf (plist-get result :data) mr)
                          (setq latest result)
                          (cond ((or no-wait (plist-get mr :triple)) (funcall callback result))
                                ((> remaining 1) (run-at-time 1 nil #'read-mr))
                                ((> remaining 0) (run-at-time remaining nil #'pending result))
                                (t (pending result)))))))))
      (read-mr))))

(defun omacs-mr-gitlab--pages (directory reference resource callback)
  (omacs-mr-gitlab-call directory (plist-get reference :host) "GET"
                        (omacs-mr-gitlab--route directory reference (concat "/" resource "?per_page=100"))
                        callback nil t))

(defun omacs-mr-gitlab--diff (diff)
  (list :old-path (plist-get diff :old_path) :new-path (plist-get diff :new_path)
        :new-file (eq t (plist-get diff :new_file)) :renamed-file (eq t (plist-get diff :renamed_file))
        :deleted-file (eq t (plist-get diff :deleted_file)) :too-large (eq t (plist-get diff :too_large))
        :collapsed (eq t (plist-get diff :collapsed)) :empty (equal "" (plist-get diff :diff))))

(defun omacs-mr-gitlab-diffs (directory reference callback)
  "Read REFERENCE's diffs in DIRECTORY.  CALLBACK gets a result with file plists."
  (omacs-mr-gitlab--pages directory reference "diffs"
                         (omacs-mr-gitlab--map-result
                          callback (lambda (diffs) (mapcar #'omacs-mr-gitlab--diff diffs)))))

(defun omacs-mr-gitlab-versions (directory reference callback)
  "Read REFERENCE's versions in DIRECTORY.  CALLBACK gets a result with head SHAs."
  (omacs-mr-gitlab--pages directory reference "versions"
                         (omacs-mr-gitlab--map-result
                          callback (lambda (versions)
                                     (mapcar (lambda (version) (plist-get version :head_commit_sha)) versions)))))

(defun omacs-mr-gitlab--note-position (position)
  (when position
    (let* ((new-line (plist-get position :new_line))
           (range (plist-get position :line_range))
           (side (if new-line :new_line :old_line))
           (line (or new-line (plist-get position :old_line))))
      (append position
              (list :head (plist-get position :head_sha)
                    :path (plist-get position (if (or new-line (not line)) :new_path :old_path))
                    :line-start (or (plist-get (plist-get range :start) side) line)
                    :line-end (or (plist-get (plist-get range :end) side) line))))))

(defun omacs-mr-gitlab--note (note)
  (list :id (plist-get note :id) :author (omacs-mr-gitlab--person (plist-get note :author))
        :created-at (plist-get note :created_at) :body (plist-get note :body)
        :position (omacs-mr-gitlab--note-position (plist-get note :position))))

(defun omacs-mr-gitlab-discussions (directory reference callback)
  "Read REFERENCE's discussions in DIRECTORY.  CALLBACK gets a result whose
 data is a thread list and whose :highest-note-id includes system notes."
  (omacs-mr-gitlab--pages
   directory reference "discussions"
   (lambda (result)
     (when (plist-get result :ok)
       (let ((highest 0) threads)
         (dolist (thread (plist-get result :data))
           (let (notes root)
             (seq-doseq (note (plist-get thread :notes))
               (setq highest (max highest (plist-get note :id)))
               (unless (eq t (plist-get note :system))
                 (unless root (setq root note))
                 (push (omacs-mr-gitlab--note note) notes)))
             (when root
               (push (list :id (plist-get thread :id)
                           :resolved (eq t (plist-get root :resolved))
                           :resolvable (eq t (plist-get root :resolvable))
                           :notes (nreverse notes))
                     threads))))
         (setf (plist-get result :data) (nreverse threads))
         (setq result (plist-put result :highest-note-id highest))))
     (funcall callback result))))

(defun omacs-mr-gitlab-draft-notes (directory reference callback)
  "Read pending drafts of REFERENCE in DIRECTORY.
CALLBACK gets a GitLab result with a list of the drafts' original JSON plists."
  (omacs-mr-gitlab--pages directory reference "draft_notes" callback))

(defconst omacs-mr-gitlab--project-pattern
  (rx (+ (any "a-zA-Z0-9_.-")) (+ "/" (+ (any "a-zA-Z0-9_.-")))))

(defun omacs-mr-gitlab-parse-reference (text &optional default)
  "Parse TEXT as a merge request reference with :host, :project and :iid.
Inherit missing fields from DEFAULT; return nil if TEXT is not a reference."
  (let ((text (string-trim text))
        (case-fold-search nil)
        host project iid)
    (cond
     ((string-match (rx string-start "http" (optional "s") "://"
                        (group (or (+ (any "a-zA-Z0-9.-"))
                                   (seq "[" (+ (any "a-fA-F0-9:.")) "]"))
                               (optional ":" (+ digit)))
                        "/" (group (+ (not (any "?# \t\r\n")))) "/-/merge_requests/"
                        (group (+ digit)) (optional "/") (optional (any "?#") (* nonl)) string-end)
                    text)
      (setq host (downcase (match-string 1 text))
            iid (string-to-number (match-string 3 text))
            project (url-unhex-string (match-string 2 text))))
     ((string-match (concat "\\`\\(" omacs-mr-gitlab--project-pattern "\\)!\\([0-9]+\\)\\'") text)
      (setq host (plist-get default :host)
            project (match-string 1 text)
            iid (string-to-number (match-string 2 text))))
     ((string-match (rx string-start (optional "!") (group (+ digit)) string-end) text)
      (setq host (plist-get default :host)
            project (plist-get default :project)
            iid (string-to-number (match-string 1 text)))))
    (when (and iid (> iid 0)
               (or (not project)
                   (and (string-match-p (concat "\\`" omacs-mr-gitlab--project-pattern "\\'") project)
                        (not (seq-some (lambda (part) (member part '("." "..")))
                                       (split-string project "/"))))))
      (list :host host :project project :iid iid))))

(defun omacs-mr-gitlab-mr-url (reference &optional web-url)
  "Return the MR's WEB-URL, or its HTTPS URL from REFERENCE, or nil."
  (or web-url
      (let ((host (plist-get reference :host)) (project (plist-get reference :project))
            (iid (plist-get reference :iid)))
        (when (and host project iid)
          (format "https://%s/%s/-/merge_requests/%d" host
                  (mapconcat #'url-hexify-string (split-string project "/") "/") iid)))))

(defun omacs-mr-gitlab-note-url (reference note-id &optional web-url)
  "Return a URL to NOTE-ID on REFERENCE's MR, using WEB-URL when provided."
  (when-let* ((url (omacs-mr-gitlab-mr-url reference web-url)))
    (format "%s#note_%d" url note-id)))

(defun omacs-mr-gitlab-classify-threads (threads issues head)
  "Split THREADS by ISSUES' :note-id or :discussion-id, relative to HEAD.
Return (:sent ((ISSUE-ID . THREAD) ...) :other (THREAD ...)); each thread
has :earlier-version non-nil if its position names an older head."
  (let (sent other)
    (dolist (thread threads)
      (let* ((position (plist-get (car (plist-get thread :notes)) :position))
             (position-head (plist-get position :head))
             (thread (plist-put (copy-sequence thread) :earlier-version
                                (and position-head (not (equal position-head head)))))
             linked)
        (dolist (issue issues)
          (when (or (equal (plist-get issue :discussion-id) (plist-get thread :id))
                    (cl-find (plist-get issue :note-id) (plist-get thread :notes)
                             :key (lambda (note) (plist-get note :id)) :test #'equal))
            (setq linked t)
            (push (cons (plist-get issue :id) thread) sent)))
        (unless linked (push thread other))))
    (list :sent (nreverse sent) :other (nreverse other))))

(defun omacs-mr-gitlab--place (position)
  (when position
    (vector (plist-get position :old_path) (plist-get position :new_path)
            (plist-get position :old_line) (plist-get position :new_line))))

(defun omacs-mr-gitlab-digest (body position)
  "Return the SHA-256 digest of BODY and the paths and lines of POSITION."
  (secure-hash 'sha256
               (json-serialize (vector body (omacs-mr-gitlab--place position)) :null-object nil)))

(cl-defstruct (omacs-mr-gitlab--operation (:constructor omacs-mr-gitlab--make-operation))
  directory reference triple callback comments records floor account
  phase cancelled created done total)

(defun omacs-mr-gitlab--event (operation type &rest fields)
  (funcall (omacs-mr-gitlab--operation-callback operation) (cons :type (cons type fields))))

(defun omacs-mr-gitlab--finish (operation &optional failure)
  (setf (omacs-mr-gitlab--operation-phase operation) 'done)
  (if failure
      (apply #'omacs-mr-gitlab--event operation 'failed failure)
    (omacs-mr-gitlab--event operation 'finished)))

(defun omacs-mr-gitlab--pause (operation type fields next)
  (setf (omacs-mr-gitlab--operation-phase operation) type)
  (let (answered)
    (apply #'omacs-mr-gitlab--event operation type
           :continue (lambda (answer)
                       (unless (or answered (not (eq type (omacs-mr-gitlab--operation-phase operation))))
                         (setq answered t)
                         (funcall next answer)))
           fields)))

(defun omacs-mr-gitlab--operation-request (operation method suffix callback &optional body)
  (let ((directory (omacs-mr-gitlab--operation-directory operation))
        (reference (omacs-mr-gitlab--operation-reference operation)))
    (omacs-mr-gitlab-call directory (plist-get reference :host) method
                          (omacs-mr-gitlab--route directory reference suffix) callback body)))

(defun omacs-mr-gitlab--operation-read (operation reader callback)
  (funcall reader (omacs-mr-gitlab--operation-directory operation)
           (omacs-mr-gitlab--operation-reference operation) callback))

(defun omacs-mr-gitlab--failure (result &optional expected issue-id)
  (let ((status (plist-get result :status)))
    (cond
     ((not (plist-get result :ok))
      (list :kind (plist-get result :kind) :message (plist-get result :error)
            :status status :issue-id issue-id))
     ((and expected (not (eql status expected)))
      (list :kind 'unexpected-status :message (format "Expected HTTP %d, got %s" expected status)
            :status status :issue-id issue-id)))))

(defun omacs-mr-gitlab--cancelled ()
  (list :kind 'cancelled :message "Send cancelled before publication"))

(defun omacs-mr-gitlab--delete (operation draft-id callback)
  (omacs-mr-gitlab--operation-request
   operation "DELETE" (format "/draft_notes/%d" draft-id)
   (lambda (result)
     ;; Already absent is sufficient for a cleanup DELETE.
     (funcall callback (unless (eql (plist-get result :status) 404)
                         (omacs-mr-gitlab--failure result 204))))))

(defun omacs-mr-gitlab--abort (operation failure)
  (setf (omacs-mr-gitlab--operation-phase operation) 'cleanup)
  (let ((created (nreverse (omacs-mr-gitlab--operation-created operation))))
    (setf (omacs-mr-gitlab--operation-created operation) nil)
    (cl-labels ((remove-draft (remaining)
                  (if (null remaining)
                      (omacs-mr-gitlab--finish operation failure)
                    (let* ((comment (car remaining))
                           (id (plist-get comment :draft-id)))
                      (omacs-mr-gitlab--event operation 'draft-cleared
                                            :issue-id (plist-get comment :id) :draft-id id)
                      (omacs-mr-gitlab--delete
                       operation id
                       (lambda (deletion)
                         (when deletion
                           (setf (plist-get failure :message)
                                 (format "%s; cannot delete draft %d: %s"
                                         (plist-get failure :message) id (plist-get deletion :message))))
                         (remove-draft (cdr remaining))))))))
      (remove-draft created))))

(defun omacs-mr-gitlab--before-publication (operation next &optional status)
  (lambda (result)
    (if-let* ((failure (or (and (omacs-mr-gitlab--operation-cancelled operation)
                                (omacs-mr-gitlab--cancelled))
                           (omacs-mr-gitlab--failure result status))))
        (omacs-mr-gitlab--abort operation failure)
      (funcall next result))))

(defun omacs-mr-gitlab-cancel (handle)
  "Cancel the send HANDLE before it publishes, deleting its created drafts.
Return t if accepted, nil for a settle or after publication starts."
  (let ((phase (omacs-mr-gitlab--operation-phase handle)))
    (when (and (omacs-mr-gitlab--operation-triple handle)
               (not (memq phase '(publish match cleanup done))))
      (setf (omacs-mr-gitlab--operation-cancelled handle) t)
      (when (memq phase '(confirm recheck leftover))
        (omacs-mr-gitlab--abort handle (omacs-mr-gitlab--cancelled)))
      t)))

(defun omacs-mr-gitlab--with-account (operation next)
  (omacs-mr-gitlab-user
   (omacs-mr-gitlab--operation-directory operation)
   (plist-get (omacs-mr-gitlab--operation-reference operation) :host)
   (omacs-mr-gitlab--before-publication
    operation
    (lambda (result)
      (if-let* ((account (plist-get (plist-get result :data) :username)))
          (progn
            (setf (omacs-mr-gitlab--operation-account operation) account)
            (funcall next))
        (omacs-mr-gitlab--abort operation
                               (list :kind 'invalid-response :message "GitLab did not return an account")))))))

(defun omacs-mr-gitlab--check-mr (operation next)
  (setf (omacs-mr-gitlab--operation-phase operation) 'preflight)
  (omacs-mr-gitlab-mr
   (omacs-mr-gitlab--operation-directory operation)
   (omacs-mr-gitlab--operation-reference operation)
   (omacs-mr-gitlab--before-publication
    operation
    (lambda (result)
      (let ((mr (plist-get result :data)) (expected (omacs-mr-gitlab--operation-triple operation)))
        (if (and (equal "opened" (plist-get mr :state))
                 (cl-every (lambda (key)
                             (equal (plist-get expected key) (plist-get (plist-get mr :triple) key)))
                           '(:base :start :head)))
            (funcall next)
          (omacs-mr-gitlab--abort
           operation (list :kind 'stale-mr :mr mr
                           :message (if (member (plist-get mr :state) '("closed" "merged"))
                                        (format "Merge request %s" (plist-get mr :state))
                                      "Merge request changed on GitLab; U comes first")))))))
   t))

(defun omacs-mr-gitlab--text-position-p (position)
  (or (not position)
      (and (equal "text" (plist-get position :position_type))
           (not (plist-get position :line_range)))))

(defun omacs-mr-gitlab--draft-position (draft)
  ;; GitLab represents a general draft as a text position with null fields.
  (let ((position (plist-get draft :position)))
    (when (cl-some (lambda (key) (plist-get position key))
                   '(:base_sha :start_sha :head_sha :old_path :new_path :old_line :new_line :line_range))
      position)))

(defun omacs-mr-gitlab--candidates (operation threads)
  (let ((claimed (make-hash-table :test #'eql))
        (floor (omacs-mr-gitlab--operation-floor operation))
        (account (omacs-mr-gitlab--operation-account operation))
        candidates)
    (dolist (record (omacs-mr-gitlab--operation-records operation))
      (when-let* ((note-id (plist-get record :note-id)))
        (puthash note-id t claimed)))
    (dolist (thread threads)
      (dolist (note (plist-get thread :notes))
        (let ((position (plist-get note :position)) (id (plist-get note :id)))
          (when (and (> id floor) (not (gethash id claimed))
                     (equal account (plist-get (plist-get note :author) :username))
                     (omacs-mr-gitlab--text-position-p position))
            (push (cons thread note) candidates)))))
    (sort candidates :key (lambda (row) (plist-get (cdr row) :id)) :reverse t :in-place t)))

(defun omacs-mr-gitlab--matches (operation attempts threads)
  "Match ATTEMPTS with THREADS, first by digest, then by uniquely moved text."
  (let ((matches (make-hash-table :test #'equal))
        (by-digest (make-hash-table :test #'equal))
        (used (make-hash-table :test #'eql))
        (body-counts (make-hash-table :test #'equal))
        (candidates (omacs-mr-gitlab--candidates operation threads)))
    ;; Index candidates in reverse id order so each digest's queue is ascending.
    (dolist (row candidates)
      (let* ((note (cdr row))
             (digest (omacs-mr-gitlab-digest (plist-get note :body) (plist-get note :position))))
        (push row (gethash digest by-digest))))
    (dolist (attempt attempts)
      (let ((body (plist-get attempt :body)) (digest (plist-get attempt :digest)))
        (cl-incf (gethash body body-counts 0))
        (when-let* ((row (car (gethash digest by-digest))))
          (puthash digest (cdr (gethash digest by-digest)) by-digest)
          (puthash (plist-get attempt :id) row matches)
          (puthash (plist-get (cdr row) :id) t used))))
    ;; A recovered attempt with unknown original text cannot prove uniqueness.
    (unless (gethash nil body-counts)
      (dolist (attempt attempts)
        (let ((id (plist-get attempt :id)) (body (plist-get attempt :body)))
          (when (and (not (gethash id matches)) (plist-get attempt :position)
                     (= 1 (gethash body body-counts)))
            (let (match ambiguous)
              (dolist (row candidates)
                (let ((note (cdr row)))
                  (when (and (not (gethash (plist-get note :id) used))
                             (plist-get note :position)
                             (equal body (plist-get note :body)))
                    (if match (setq ambiguous t) (setq match row)))))
              (when (and match (not ambiguous))
                (puthash id match matches)
                (puthash (plist-get (cdr match) :id) t used)))))))
    matches))

(defun omacs-mr-gitlab--sent (operation issue-id row)
  (let ((note (cdr row)))
    (omacs-mr-gitlab--event operation 'sent :issue-id issue-id :note-id (plist-get note :id)
                          :discussion-id (plist-get (car row) :id) :sent-at (plist-get note :created-at)
                          :thread (car row)
                          :sent-by (omacs-mr-gitlab--operation-account operation))))

(defun omacs-mr-gitlab--prior-attempt (record pending)
  (let* ((digest (plist-get record :draft-sum))
         (body (plist-get record :body))
         (position (plist-get record :position))
         (draft-body (plist-get pending :note))
         (draft-position (omacs-mr-gitlab--draft-position pending)))
    ;; The recorded digest, not a later edit of the comment or draft, is
    ;; authoritative.  Recover its original text when either copy still agrees.
    (unless (and body (equal digest (omacs-mr-gitlab-digest body position)))
      (if (and draft-body (equal digest (omacs-mr-gitlab-digest draft-body draft-position)))
          (setq body draft-body position draft-position)
        (setq body nil position nil)))
    (list :id (plist-get record :id) :digest digest :body body :position position
          :draft-id (plist-get record :draft-id))))

(defun omacs-mr-gitlab--drop-comment (operation issue-id)
  (setf (omacs-mr-gitlab--operation-comments operation)
        (cl-remove issue-id (omacs-mr-gitlab--operation-comments operation)
                   :test #'equal :key (lambda (comment) (plist-get comment :id)))))

(defun omacs-mr-gitlab--settle-known (operation attempts pending matches next)
  (cond
   ((omacs-mr-gitlab--operation-cancelled operation)
    (omacs-mr-gitlab--abort operation (omacs-mr-gitlab--cancelled)))
   ((null attempts) (funcall next))
   (t
    (let* ((attempt (car attempts))
           (id (plist-get attempt :id))
           (draft-id (plist-get attempt :draft-id))
           (row (gethash id matches))
           (draft (gethash draft-id pending)))
      (cond (row
             (omacs-mr-gitlab--sent operation id row)
             (omacs-mr-gitlab--drop-comment operation id))
            (draft
             (omacs-mr-gitlab--event operation 'draft-cleared :issue-id id :draft-id draft-id))
            (t
             (omacs-mr-gitlab--event operation 'unconfirmed :issue-id id)
             (omacs-mr-gitlab--drop-comment operation id)))
      (if draft
          (omacs-mr-gitlab--delete
           operation draft-id
           (lambda (failure)
             (if failure
                 (omacs-mr-gitlab--abort operation (plist-put failure :issue-id id))
               (omacs-mr-gitlab--settle-known operation (cdr attempts) pending matches next))))
        (omacs-mr-gitlab--settle-known operation (cdr attempts) pending matches next))))))

(defun omacs-mr-gitlab--settle-leftovers (operation drafts comment-sums next)
  (if (omacs-mr-gitlab--operation-cancelled operation)
      (omacs-mr-gitlab--abort operation (omacs-mr-gitlab--cancelled))
    (while (and drafts
                (let* ((draft (car drafts)) (position (omacs-mr-gitlab--draft-position draft)))
                  (not (and (omacs-mr-gitlab--text-position-p position)
                            (gethash (omacs-mr-gitlab-digest (plist-get draft :note) position)
                                     comment-sums)))))
      (setq drafts (cdr drafts)))
    (if (not drafts)
        (funcall next)
      (let ((draft (car drafts)) (remaining (cdr drafts)))
        (omacs-mr-gitlab--pause
         operation 'leftover (list :draft draft)
         (lambda (yes)
           (setf (omacs-mr-gitlab--operation-phase operation) 'settle)
           (if yes
               (omacs-mr-gitlab--delete
                operation (plist-get draft :id)
                (lambda (failure)
                  (if failure
                      (omacs-mr-gitlab--abort operation failure)
                    (omacs-mr-gitlab--settle-leftovers operation remaining comment-sums next))))
             (omacs-mr-gitlab--settle-leftovers operation remaining comment-sums next))))))))

(defun omacs-mr-gitlab--settle-pending (operation drafts next)
  (let ((pending (make-hash-table :test #'eql))
        (known (make-hash-table :test #'eql))
        (comment-sums (make-hash-table :test #'equal))
        (account (omacs-mr-gitlab--operation-account operation))
        attempts foreign-account)
    (dolist (draft drafts)
      (puthash (plist-get draft :id) draft pending))
    (dolist (record (omacs-mr-gitlab--operation-records operation))
      (let ((body (plist-get record :body)) (draft-id (plist-get record :draft-id)))
        (when body
          (puthash (omacs-mr-gitlab-digest body (plist-get record :position)) t comment-sums))
        (when draft-id
          (puthash draft-id t known)
          (unless (equal account (plist-get record :draft-by))
            (setq foreign-account (or (plist-get record :draft-by) "an unknown account")))
          (push (omacs-mr-gitlab--prior-attempt record (gethash draft-id pending)) attempts))))
    (dolist (comment (omacs-mr-gitlab--operation-comments operation))
      (puthash (plist-get comment :digest) t comment-sums))
    (let ((unrecorded (cl-remove-if (lambda (draft) (gethash (plist-get draft :id) known)) drafts)))
      (cond
       (foreign-account
        (omacs-mr-gitlab--abort
         operation (list :kind 'account-changed
                         :message (format "An unfinished send belongs to %s, not %s" foreign-account account))))
       ((null attempts)
        (omacs-mr-gitlab--settle-leftovers operation unrecorded comment-sums next))
       ((not (numberp (omacs-mr-gitlab--operation-floor operation)))
        (omacs-mr-gitlab--abort operation (list :kind 'missing-floor :message "An unfinished send has no SEND_FLOOR")))
       (t
        ;; Stable correspondence for identical comments follows creation order.
        (setq attempts (sort attempts :key (lambda (attempt) (plist-get attempt :draft-id)) :in-place t))
        (omacs-mr-gitlab--operation-read
         operation #'omacs-mr-gitlab-discussions
         (omacs-mr-gitlab--before-publication
          operation
          (lambda (result)
            (let ((matches (omacs-mr-gitlab--matches operation attempts (plist-get result :data))))
              (omacs-mr-gitlab--settle-known
               operation attempts pending matches
               (lambda () (omacs-mr-gitlab--settle-leftovers operation unrecorded comment-sums next))))))))))))

(defun omacs-mr-gitlab--settle (operation next)
  (setf (omacs-mr-gitlab--operation-phase operation) 'settle)
  (omacs-mr-gitlab--operation-read
   operation #'omacs-mr-gitlab-draft-notes
   (omacs-mr-gitlab--before-publication
    operation (lambda (result) (omacs-mr-gitlab--settle-pending operation (plist-get result :data) next)))))

(defun omacs-mr-gitlab-settle (directory reference records send-floor callback)
  "Settle earlier sends for REFERENCE in DIRECTORY under the caller's lock.
Use RECORDS and SEND-FLOOR as described in the Commentary.  CALLBACK gets
one event plist per effect, and finally a `finished' or `failed' event.
Return an opaque operation handle.  Never publish pending drafts."
  (let ((operation (omacs-mr-gitlab--make-operation
                    :directory directory :reference reference :records records
                    :floor send-floor :callback callback :phase 'settle)))
    (omacs-mr-gitlab--with-account
     operation
     (lambda ()
       (omacs-mr-gitlab--settle operation (lambda () (omacs-mr-gitlab--finish operation)))))
    operation))

(defun omacs-mr-gitlab--match-send (operation)
  (setf (omacs-mr-gitlab--operation-phase operation) 'match)
  (omacs-mr-gitlab--operation-read
   operation #'omacs-mr-gitlab-discussions
   (lambda (result)
     (if-let* ((failure (omacs-mr-gitlab--failure result)))
         (omacs-mr-gitlab--finish operation failure)
       (let* ((comments (omacs-mr-gitlab--operation-comments operation))
              (matches (omacs-mr-gitlab--matches operation comments (plist-get result :data)))
              unmatched)
         (dolist (comment comments)
           (let ((id (plist-get comment :id)))
             (if-let* ((row (gethash id matches)))
                 (omacs-mr-gitlab--sent operation id row)
               (push id unmatched))))
         (omacs-mr-gitlab--finish
          operation (when unmatched
                      (list :kind 'unmatched
                            :message (format "Published notes not found for %s"
                                             (mapconcat (lambda (id) (format "%s" id))
                                                        (nreverse unmatched) ", "))))))))))

(defun omacs-mr-gitlab--publish (operation drafts bulk)
  (if (not drafts)
      (omacs-mr-gitlab--match-send operation)
    (let* ((draft (car drafts))
           (route (if bulk "/draft_notes/bulk_publish"
                    (format "/draft_notes/%d/publish" (plist-get draft :draft-id)))))
      (omacs-mr-gitlab--operation-request
       operation (if bulk "POST" "PUT") route
       (lambda (result)
         (if-let* ((failure (omacs-mr-gitlab--failure result 204 (unless bulk (plist-get draft :id)))))
             ;; An error can mean the note exists and its draft still exists.
             (omacs-mr-gitlab--finish operation failure)
           (omacs-mr-gitlab--publish operation (unless bulk (cdr drafts)) nil)))))))

(defun omacs-mr-gitlab--check-pending (operation)
  (setf (omacs-mr-gitlab--operation-phase operation) 'pending)
  (omacs-mr-gitlab--operation-read
   operation #'omacs-mr-gitlab-draft-notes
   (omacs-mr-gitlab--before-publication
    operation
    (lambda (result)
      (let ((drafts (reverse (omacs-mr-gitlab--operation-created operation)))
            (pending (make-hash-table :test #'eql)))
        (dolist (draft (plist-get result :data))
          (puthash (plist-get draft :id) t pending))
        (if (cl-every (lambda (draft) (gethash (plist-get draft :draft-id) pending)) drafts)
            (progn
              (setf (omacs-mr-gitlab--operation-phase operation) 'publish)
              (omacs-mr-gitlab--publish operation drafts (= (hash-table-count pending) (length drafts))))
          (omacs-mr-gitlab--abort operation
                                 (list :kind 'missing-draft :message "A draft disappeared before publication"))))))))

(defun omacs-mr-gitlab--draft-check (operation comment result)
  (let* ((id (plist-get comment :id))
         (draft (plist-get result :data))
         (draft-id (plist-get draft :id))
         (position (plist-get comment :position))
         (actual (omacs-mr-gitlab--draft-position draft))
         (code (plist-get draft :line_code))
         (status (plist-get result :status))
         (failure (omacs-mr-gitlab--failure result 201 id)))
    (when (and (plist-get result :ok) (integerp draft-id) (> draft-id 0))
      (push (cons :draft-id (cons draft-id comment)) (omacs-mr-gitlab--operation-created operation))
      (omacs-mr-gitlab--event operation 'draft-created :issue-id id :draft-id draft-id
                            :draft-sum (plist-get comment :digest)
                            :draft-by (omacs-mr-gitlab--operation-account operation)))
    (cond
     (failure failure)
     ((not (and (integerp draft-id) (> draft-id 0)))
      (list :kind 'invalid-response :message "GitLab did not return a draft id" :status status :issue-id id))
     ((and position (null code))
      (omacs-mr-gitlab--event operation 'placed-no :issue-id id)
      (list :kind 'missing-line-code :message "GitLab returned no line code for the draft"
            :status status :issue-id id))
     ((not (if position
               (and (equal code (plist-get comment :line-code))
                    (equal (omacs-mr-gitlab--place actual) (omacs-mr-gitlab--place position))
                    (equal (omacs-mr-gitlab--triple actual) (omacs-mr-gitlab--triple position))
                    (equal (plist-get actual :position_type) (plist-get position :position_type))
                    (not (plist-get actual :line_range)))
             (and (null code) (null actual))))
      (list :kind 'wrong-position :message "GitLab returned a different line code, path or line"
            :status status :issue-id id)))))

(defun omacs-mr-gitlab--create (operation remaining)
  (cond
   ((omacs-mr-gitlab--operation-cancelled operation)
    (omacs-mr-gitlab--abort operation (omacs-mr-gitlab--cancelled)))
   ((not remaining) (omacs-mr-gitlab--check-pending operation))
   (t
    (let* ((comment (car remaining))
           (position (plist-get comment :position))
           (body (if position
                     (list :note (plist-get comment :body) :position position)
                   (list :note (plist-get comment :body)))))
      (omacs-mr-gitlab--operation-request
       operation "POST" "/draft_notes"
       (lambda (result)
         (if-let* ((failure (omacs-mr-gitlab--draft-check operation comment result)))
             (omacs-mr-gitlab--abort operation failure)
           (cl-incf (omacs-mr-gitlab--operation-done operation))
           (omacs-mr-gitlab--event operation 'progress :done (omacs-mr-gitlab--operation-done operation)
                                 :total (omacs-mr-gitlab--operation-total operation))
           (omacs-mr-gitlab--create operation (cdr remaining))))
       body)))))

(defun omacs-mr-gitlab--record-floor (operation)
  (if-let* ((comments (omacs-mr-gitlab--operation-comments operation)))
      (progn
        (setf (omacs-mr-gitlab--operation-phase operation) 'floor)
        (omacs-mr-gitlab--operation-read
         operation #'omacs-mr-gitlab-discussions
         (omacs-mr-gitlab--before-publication
          operation
          (lambda (result)
            (let ((floor (plist-get result :highest-note-id))
                  (total (length comments)))
              (setf (omacs-mr-gitlab--operation-floor operation) floor
                    (omacs-mr-gitlab--operation-phase operation) 'create
                    (omacs-mr-gitlab--operation-done operation) 0
                    (omacs-mr-gitlab--operation-total operation) total)
              (omacs-mr-gitlab--event operation 'floor :send-floor floor)
              (omacs-mr-gitlab--event operation 'progress :done 0 :total total)
              (omacs-mr-gitlab--create operation comments))))))
    (omacs-mr-gitlab--finish operation)))

(defun omacs-mr-gitlab--recheck (operation)
  (omacs-mr-gitlab--pause
   operation 'recheck nil
   (lambda (snapshot)
     (if (not snapshot)
         (omacs-mr-gitlab--abort operation
                                (list :kind 'preview-changed :message "The preview changed; review it before sending"))
       (setf (omacs-mr-gitlab--operation-records operation) (plist-get snapshot :records)
             (omacs-mr-gitlab--operation-floor operation) (plist-get snapshot :send-floor))
       (omacs-mr-gitlab--settle operation (lambda () (omacs-mr-gitlab--record-floor operation)))))))

(defun omacs-mr-gitlab-send (directory reference triple comments callback)
  "Start sending COMMENTS on REFERENCE in DIRECTORY against TRIPLE.
Return an opaque handle for `omacs-mr-gitlab-cancel'.  The caller compares
the preview first and handles confirmation, locking, and persistence.
CALLBACK receives one event plist at a time (see Commentary), ending with
`finished' or `failed'.  No failed publication is retried."
  (let ((operation (omacs-mr-gitlab--make-operation
                    :directory directory :reference reference :triple triple
                    :comments comments :callback callback :phase 'preflight)))
    (omacs-mr-gitlab--with-account
     operation
     (lambda ()
       (omacs-mr-gitlab--check-mr
        operation
        (lambda ()
          (omacs-mr-gitlab--pause
           operation 'confirm (list :account (omacs-mr-gitlab--operation-account operation))
           (lambda (yes)
             (if yes
                 (omacs-mr-gitlab--check-mr operation (lambda () (omacs-mr-gitlab--recheck operation)))
               (omacs-mr-gitlab--abort operation (omacs-mr-gitlab--cancelled)))))))))
    operation))

(provide 'omacs-mr-gitlab)
;;; omacs-mr-gitlab.el ends here
