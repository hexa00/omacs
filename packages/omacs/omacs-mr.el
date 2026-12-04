;;; omacs-mr.el --- Review GitLab merge requests -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Antoine Tremblay
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; `omacs-mr' lists open merge requests in the current repository.
;; `omacs-mr-open' opens one by reference.  A review uses an Org document,
;; a linked worktree and an ordinary omacs conversation.  Only the preview
;; can send to GitLab.

;;; Code:

(require 'cl-lib)
(require 'diff-mode)
(require 'org)
(require 'tabulated-list)
(require 'xml)
(require 'omacs)
(require 'omacs-files)
(require 'omacs-markdown)
(require 'omacs-mr-doc)
(require 'omacs-mr-git)
(require 'omacs-mr-gitlab)
(require 'omacs-mr-agent)

(declare-function gfm-mode "markdown-mode" ())

(defvar omacs-mr-review-mode)

(defcustom omacs-mr-refresh-interval 300
  "Seconds between GitLab reads while the list is visible, or nil for manual reads."
  :type '(choice (const nil) (integer :tag "Seconds"))
  :group 'omacs-mr)

(defcustom omacs-mr-side-by-side-width 160
  "Width in columns at which the code area is split horizontally."
  :type 'natnum
  :group 'omacs-mr)

(defcustom omacs-mr-context-lines 3
  "Number of lines before a diff comment's anchor to show in the preview."
  :type 'natnum
  :group 'omacs-mr)

(defcustom omacs-mr-ask-for-forks t
  "Ask before checking out each new head of a merge request from a fork."
  :type 'boolean
  :group 'omacs-mr)

(defcustom omacs-mr-display-function nil
  "Optional review display function called with (LABEL ACTION DISPLAY).
For `open', select or create LABEL's workspace, then call DISPLAY there
with no arguments; it starts the conversation if needed and lays it out.
For `leave' and `end', DISPLAY is nil; switch back to the previous
workspace, and on `end' also close LABEL's workspace.  The function must
call DISPLAY synchronously for `open'.  With nil, use the selected frame
and restore its previous configuration on leaving."
  :type '(choice (const nil) function)
  :group 'omacs-mr)

(cl-defstruct (omacs-mr--review (:constructor omacs-mr--make-review))
  ref repository remote mr record state document map threads
  notice readonly blocker opening updating round-starting ended send editors)

(cl-defstruct (omacs-mr--preview (:constructor omacs-mr--make-preview))
  review scope single entries triple account remote-note generation changed-count read-state)

(cl-defstruct (omacs-mr--sending (:constructor omacs-mr--make-sending))
  preview buffer stamp selected lock handle ids done total sent changes)

(defvar omacs-mr--reviews (make-hash-table :test #'equal))
(defvar-local omacs-mr--current nil)
(defvar-local omacs-mr--editor-id nil)
(defvar-local omacs-mr--preview nil)
(defvar-local omacs-mr--preview-stamp nil)
(defvar-local omacs-mr--list-repository nil)
(defvar-local omacs-mr--list-project nil)
(defvar-local omacs-mr--list-account nil)
(defvar-local omacs-mr--list-rows nil)
(defvar-local omacs-mr--list-error nil)
(defvar-local omacs-mr--list-time nil)
(defvar-local omacs-mr--list-reading nil)
(defvar-local omacs-mr--list-hide-drafts nil)
(defvar-local omacs-mr--list-mine nil)
(defvar-local omacs-mr--list-timer nil)
(defvar-local omacs-mr--list-clock nil)
(defvar-local omacs-mr--round-clock nil)

(defun omacs-mr--ref (host project iid)
  (list :host host :project project :iid iid))

(defun omacs-mr--ref-name (ref)
  (format "%s!%d" (plist-get ref :project) (plist-get ref :iid)))

(defun omacs-mr--host (host)
  (downcase (replace-regexp-in-string ":[0-9]+\\'" "" host)))

(defun omacs-mr--same-host-p (a b)
  (and a b (equal (omacs-mr--host a) (omacs-mr--host b))))

(defun omacs-mr--label-project (project projects)
  "Return the shortest suffix of PROJECT that distinguishes it in PROJECTS."
  (let ((pieces (reverse (split-string project "/" t))) suffix)
    (while (and pieces
                (progn
                  (setq suffix (concat (pop pieces) (and suffix (concat "/" suffix))))
                  (cl-some (lambda (other)
                             (and (not (equal project other))
                                  (or (equal other suffix)
                                      (string-suffix-p (concat "/" suffix) other))))
                           projects))))
    suffix))

(defun omacs-mr--review (ref)
  (or (gethash ref omacs-mr--reviews)
      (let ((record (omacs-mr-doc-read-local ref)))
        (puthash ref (omacs-mr--make-review :ref ref :record record
                                          :repository (plist-get record :repository)
                                          :remote (plist-get record :remote)
                                          :mr (when-let* ((closed (plist-get record :closed)))
                                                (list :state closed)))
                 omacs-mr--reviews))))

(defun omacs-mr--document (review &optional refresh)
  (let* ((file (omacs-mr-doc-path (omacs-mr--review-ref review)))
         (data (omacs-mr-doc-read file refresh)))
    (when-let* ((reason (plist-get data :error)))
      (user-error "Review document: %s (line %s)" reason (plist-get data :line)))
    data))

(defun omacs-mr--file (review)
  (omacs-mr-doc-path (omacs-mr--review-ref review)))

(defun omacs-mr--triple (data)
  (when (plist-get data :head)
    (list :base (plist-get data :base) :start (plist-get data :start)
          :head (plist-get data :head))))

(defun omacs-mr--short-sha (sha)
  (if sha (substring sha 0 (min 7 (length sha))) "—"))

(defun omacs-mr--elapsed (round)
  (let ((seconds (max 0 (floor (float-time (time-since (plist-get round :started)))))))
    (format "reviewing %d:%02d" (/ seconds 60) (% seconds 60))))

(defun omacs-mr--counts (states)
  (delq nil (list (when-let* ((n (+ (cl-count 'OPEN states) (cl-count 'WAIT states))) ((> n 0)))
                    (format "%d open" n))
                  (when-let* ((n (cl-count 'DRAFT states)) ((> n 0))) (format "%d draft" n))
                  (when-let* ((n (cl-count 'SENT states)) ((> n 0))) (format "%d sent" n)))))

(defun omacs-mr--issue-by-id (data id)
  (cl-find id (plist-get data :issues) :test #'equal
           :key (lambda (issue) (plist-get issue :id))))

(defun omacs-mr--label (review)
  (or (and (file-exists-p (omacs-mr--file review))
           (plist-get (omacs-mr--document review) :label))
      (let ((ref (omacs-mr--review-ref review)))
        (format "%s!%d" (omacs-mr--label-project (plist-get ref :project) (omacs-mr--projects review))
                (plist-get ref :iid)))))

(defun omacs-mr--record (review properties &optional remove)
  ;; Agent events may have changed the journal since this command started.
  (let* ((ref (omacs-mr--review-ref review))
         (data (copy-sequence (omacs-mr-doc-read-local ref))))
    (while properties
      (setq data (plist-put data (pop properties) (pop properties))))
    (when remove
      (setq data (cl-loop for (key value) on data by #'cddr
                          unless (memq key remove) append (list key value))))
    (setf (omacs-mr--review-record review) (omacs-mr-doc-write-local ref data))))

(defun omacs-mr--message (format-string &rest args)
  (apply #'message (concat "Review: " format-string) args))

(defun omacs-mr--error (result)
  (plist-get result :error))

(defun omacs-mr--report (reason)
  (omacs-mr--message "%s" reason))

(defun omacs-mr--safely (function)
  (condition-case problem
      (funcall function)
    (quit (omacs-mr--report "Cancelled"))
    (error (omacs-mr--report (error-message-string problem)))))

(defun omacs-mr--api (review function callback &rest arguments)
  (apply function (omacs-mr--review-repository review)
         (omacs-mr--review-ref review) callback arguments))

(defun omacs-mr--title (text)
  (replace-regexp-in-string "[\n\r\t]+" " " (or text "")))

;;; List

(defun omacs-mr--scan-cache ()
  (expand-file-name "repositories.eld" omacs-mr-state-directory))

(defun omacs-mr--scan (callback)
  (omacs-mr-git-scan (omacs-mr--scan-cache) nil callback))

(defun omacs-mr--projects (review)
  (cons (plist-get (omacs-mr--review-ref review) :project)
        (append (omacs-mr-git-cached-projects (omacs-mr--scan-cache))
                (cl-loop for ref being the hash-keys of omacs-mr--reviews
                         collect (plist-get ref :project)))))

(defun omacs-mr--list-buffers ()
  (cl-remove-if-not (lambda (buffer)
                      (with-current-buffer buffer (derived-mode-p 'omacs-mr-list-mode)))
                    (buffer-list)))

(defun omacs-mr--list-buffer (repository)
  (when repository
    (cl-find repository (omacs-mr--list-buffers) :test #'equal
             :key (lambda (buffer) (buffer-local-value 'omacs-mr--list-repository buffer)))))

(defun omacs-mr--make-list-buffer (repository)
  (let* ((basename (file-name-nondirectory repository))
         (buffers (cl-remove-if-not
                   (lambda (buffer)
                     (when-let* ((path (buffer-local-value 'omacs-mr--list-repository buffer)))
                       (equal basename (file-name-nondirectory path))))
                   (omacs-mr--list-buffers)))
         (paths (cons repository (mapcar (lambda (buffer)
                                           (buffer-local-value 'omacs-mr--list-repository buffer))
                                         buffers)))
         (buffer (generate-new-buffer (format "*omacs-mr: %s*" (omacs-mr--label-project repository paths)))))
    (dolist (existing buffers)
      (with-current-buffer existing
        (rename-buffer (format "*omacs-mr: %s*" (omacs-mr--label-project omacs-mr--list-repository paths)) t)))
    (with-current-buffer buffer
      (omacs-mr-list-mode)
      (setq-local omacs-mr--list-repository repository
                  default-directory (file-name-as-directory repository)))
    buffer))

(defun omacs-mr--session-reference-here ()
  (and omacs-buffer-session (omacs-mr-agent-session-reference omacs-buffer-session)))

(defun omacs-mr--repository-here ()
  (or omacs-mr--list-repository
      (when-let* ((review (or omacs-mr--current
                             (when-let* ((ref (omacs-mr--session-reference-here)))
                               (omacs-mr--review ref)))))
        (when-let* ((repository (or (plist-get (omacs-mr--review-record review) :repository)
                                   (omacs-mr--review-repository review)))
                    ((not (file-remote-p repository))))
          (directory-file-name (file-truename repository))))
      (omacs-mr-git-repository default-directory)))

(defun omacs-mr--list-cleanup ()
  (dolist (timer (list omacs-mr--list-timer omacs-mr--list-clock))
    (when timer (cancel-timer timer))))

(defun omacs-mr--list-visible (buffer refresh)
  (when (get-buffer-window buffer t)
    (with-current-buffer buffer
      (if refresh (omacs-mr--list-refresh) (omacs-mr--list-redraw)))))

(defun omacs-mr--list-clock-needed-p ()
  (and omacs-mr--list-rows
       (cl-loop for ref being the hash-keys of omacs-mr--list-rows
                thereis (and (plist-get ref :iid) (omacs-mr-agent-round ref)))))

(defun omacs-mr--list-review (ref row)
  (let* ((file (omacs-mr-doc-read-fast (omacs-mr-doc-path ref)))
         (head (plist-get file :head))
         (round (omacs-mr-agent-round ref))
         (counts (omacs-mr--counts (plist-get file :states))))
    (concat (cond (round (omacs-mr--elapsed round))
                  (counts (string-join counts " · "))
                  ((plist-get file :reviewed) "clean")
                  (t "—"))
            (when (and head (plist-get row :head) (not (equal head (plist-get row :head))))
              (concat " · " (propertize "changed" 'face 'warning))))))

(defun omacs-mr--list-age (stamp)
  (if (not stamp) "—"
    (condition-case nil
        (let ((seconds (max 0 (floor (float-time (time-since (date-to-time stamp)))))))
          (cond ((>= seconds 86400) (format "%d d" (/ seconds 86400)))
                ((>= seconds 3600) (format "%d h" (/ seconds 3600)))
                ((>= seconds 60) (format "%d m" (/ seconds 60)))
                (t "now")))
      (error "—"))))

(defun omacs-mr--list-compare (column a b)
  (let* ((field (pcase column ("MR" :iid) ("Notes" :notes-count) (_ :updated-at)))
         (left (plist-get (gethash (car a) omacs-mr--list-rows) field))
         (right (plist-get (gethash (car b) omacs-mr--list-rows) field)))
    (cond ((not left) nil)
          ((not right) t)
          ((eq field :updated-at) (string< right left))
          (t (< left right)))))

(defun omacs-mr--list-format ()
  (let* ((window (get-buffer-window (current-buffer) t))
         (width (if window (window-body-width window) 120)))
    (vector (list "MR" 7 (apply-partially #'omacs-mr--list-compare "MR"))
            (list "Title" (max 22 (- width 88)) t)
            '("Author" 9 t)
            (list "Updated" 7 (apply-partially #'omacs-mr--list-compare "Updated"))
            '("Status" 24 t)
            (list "Notes" 5 (apply-partially #'omacs-mr--list-compare "Notes") :right-align t)
            '("Review" 29 t))))

(defun omacs-mr--list-account-name ()
  (plist-get (plist-get omacs-mr--list-account :data) :username))

(defun omacs-mr--list-display-p (ref row)
  (or (not (plist-get ref :iid))
      (and (not (and omacs-mr--list-hide-drafts (plist-get row :draft)))
           (or (not omacs-mr--list-mine)
               (when-let* ((name (omacs-mr--list-account-name)))
                 (cl-some (lambda (person) (equal (plist-get person :username) name))
                          (append (plist-get row :reviewers) (plist-get row :assignees))))))))

(defun omacs-mr--list-entry (ref row)
  (list ref
        (if-let* ((iid (plist-get ref :iid)))
            (let ((columns
                   (vector (format "!%d" iid) (omacs-mr--title (plist-get row :title))
                           (or (plist-get (plist-get row :author) :username) "")
                           (omacs-mr--list-age (plist-get row :updated-at))
                           (string-replace "_" " " (or (plist-get row :merge-status) ""))
                           (number-to-string (or (plist-get row :notes-count) 0))
                           (omacs-mr--list-review ref row))))
              (when (plist-get row :draft)
                (dotimes (index (length columns))
                  (let ((value (copy-sequence (aref columns index))))
                    (add-face-text-property 0 (length value) 'shadow t value)
                    (aset columns index value))))
              columns)
          (vector "" (omacs-mr--title (plist-get row :message)) "" "" "" "" ""))))

(defun omacs-mr--list-print (id columns)
  (if (plist-get id :iid) (tabulated-list-print-entry id columns)
    (let ((begin (point))
          (project (plist-get id :project))
          (inhibit-read-only t))
      (insert " ")
      (when project (insert (propertize (file-name-nondirectory project) 'face 'shadow) " · "))
      (insert (aref columns 1) "\n")
      (add-text-properties begin (point) `(tabulated-list-id ,id tabulated-list-entry ,columns)))))

(defun omacs-mr--list-header ()
  (let ((host (plist-get omacs-mr--list-project :host))
        (project (plist-get omacs-mr--list-project :project))
        (open (cl-loop for ref being the hash-keys of omacs-mr--list-rows
                       count (plist-get ref :iid))))
    (string-join
     (delq nil
           (list (or omacs-mr--list-error
                     (cond ((plist-get omacs-mr--list-account :ok)
                            (format "%s as %s" host (omacs-mr--list-account-name)))
                           ((memq (plist-get omacs-mr--list-account :status) '(401 403))
                            (format "not logged in to %s · glab auth login" host))
                           (t host)))
                 project
                 (format "%d open" open)
                 (when omacs-mr--list-mine "assigned to me / reviewing")
                 (when omacs-mr--list-hide-drafts "drafts hidden")
                 (if omacs-mr--list-reading "reading…"
                   (when omacs-mr--list-time (format "read %s" (format-time-string "%H:%M" omacs-mr--list-time))))
                 "RET review · o open · g read again · ? keys"))
     " · ")))

(defun omacs-mr--list-redraw (&optional _window)
  (when (derived-mode-p 'omacs-mr-list-mode)
    (setq tabulated-list-entries
          (cl-loop for ref being the hash-keys of omacs-mr--list-rows using (hash-values row)
                   when (omacs-mr--list-display-p ref row)
                   collect (omacs-mr--list-entry ref row))
          tabulated-list-format (omacs-mr--list-format))
    (tabulated-list-init-header)
    (tabulated-list-print t)
    (force-mode-line-update)
    (cond ((and (not omacs-mr--list-clock) (omacs-mr--list-clock-needed-p))
           (setq omacs-mr--list-clock
                 (run-at-time 1 1 #'omacs-mr--list-visible (current-buffer) nil)))
          ((and omacs-mr--list-clock (not (omacs-mr--list-clock-needed-p)))
           (cancel-timer omacs-mr--list-clock)
           (setq omacs-mr--list-clock nil)))))

(defun omacs-mr--listed-remote-p (remote)
  (cl-some (lambda (host) (omacs-mr--same-host-p host (plist-get remote :host)))
           omacs-mr-hosts))

(defun omacs-mr--project-reference (data)
  (when-let* ((project (plist-get data :project))
              (remote (omacs-mr-git-parse-remote (or (plist-get data :web-url) ""))))
    (list :host (plist-get remote :host) :project project)))

(defun omacs-mr--list-reference (row fallback)
  (or (omacs-mr-gitlab-parse-reference (or (plist-get row :web-url) "") fallback)
      (omacs-mr-gitlab-parse-reference (or (plist-get row :reference) "") fallback)
      (omacs-mr--ref (plist-get fallback :host) (plist-get fallback :project) (plist-get row :iid))))

(defun omacs-mr--list-message (project reason)
  (puthash (list :project (plist-get project :project) :message t)
           (list :message reason) omacs-mr--list-rows))

(defun omacs-mr--list-finish (project account result)
  (setq omacs-mr--list-project project
        omacs-mr--list-account account
        omacs-mr--list-reading nil
        omacs-mr--list-time (current-time))
  (clrhash omacs-mr--list-rows)
  (if-let* ((reason (omacs-mr--error result)))
      (omacs-mr--list-message project reason)
    (dolist (row (plist-get result :data))
      (puthash (omacs-mr--ref (plist-get project :host) (plist-get project :project) (plist-get row :iid))
               row omacs-mr--list-rows))
    (when (plist-get result :next-page)
      (omacs-mr--list-message project "older open merge requests are not shown")))
  (omacs-mr--list-redraw))

(defun omacs-mr--list-ref-for-remote (remote)
  (list :host (plist-get remote :host) :project (plist-get remote :project)))

(defun omacs-mr--list-fetch (repository remotes callback)
  (let* ((allowed (cl-remove-if-not #'omacs-mr--listed-remote-p remotes))
         (fallback (omacs-mr--list-ref-for-remote (car allowed))))
    (cl-labels ((finish (project account result)
                  (let ((match (and (plist-get result :ok)
                                    (omacs-mr--match-remote (list :remotes allowed) project))))
                    (when (and match (not (plist-get match :remote)))
                      (setq result (list :error (omacs-mr--remote-reason project match))))
                    (funcall callback project account result)))
                (received (account result)
                  (cond
                   ((plist-get result :data)
                    (finish (omacs-mr--list-reference (car (plist-get result :data)) fallback)
                            account result))
                   ((and (plist-get result :ok)
                         (cdr (delete-dups (mapcar #'omacs-mr--list-ref-for-remote remotes))))
                    ;; With no rows, the response cannot identify the project glab chose.
                    (omacs-mr-gitlab-project
                     repository
                     (lambda (metadata)
                       (if-let* ((project (omacs-mr--project-reference (plist-get metadata :data))))
                           (finish project account result)
                         (funcall callback fallback account
                                  (list :error (or (omacs-mr--error metadata)
                                                   "glab cannot resolve the project")))))))
                   (t (finish fallback account result)))))
      (if allowed
          (omacs-mr-gitlab-user repository nil
            (lambda (account)
              (omacs-mr-gitlab-list repository (apply-partially #'received account))))
        (funcall callback nil nil
                 (list :error
                       (format "No remote on omacs-mr-hosts (%s); remote hosts: %s"
                               (string-join omacs-mr-hosts ", ")
                               (if remotes
                                   (string-join (delete-dups (mapcar (lambda (remote) (plist-get remote :host))
                                                                     remotes)) ", ")
                                 "none"))))))))

(defun omacs-mr--parallel (items start finish)
  "Run START on ITEMS with a completion function, then call FINISH."
  (let ((pending items) (active 0) pumping)
    (cl-labels ((pump ()
                  (unless pumping
                    (setq pumping t)
                    (while (and pending (< active (max 1 omacs-mr-max-parallel)))
                      (cl-incf active)
                      (funcall start (pop pending) #'done))
                    (setq pumping nil)
                    (when (and (not pending) (zerop active)) (funcall finish))))
                (done () (cl-decf active) (pump)))
      (pump))))

(defun omacs-mr--list-refresh ()
  "Read the open merge requests from GitLab again."
  (interactive)
  (unless omacs-mr--list-reading
    (setq omacs-mr--list-error nil)
    (if (not (executable-find omacs-mr-glab-program))
        (progn
          (setq omacs-mr--list-error "glab not found · M-x omacs-mr-doctor")
          (omacs-mr--list-redraw))
      (setq omacs-mr--list-reading t)
      (force-mode-line-update)
      (let ((buffer (current-buffer))
            (repository omacs-mr--list-repository))
        (cl-labels ((finish (project account result)
                      (when (buffer-live-p buffer)
                        (with-current-buffer buffer
                          (when (derived-mode-p 'omacs-mr-list-mode)
                            (omacs-mr--list-finish project account result)))))
                    (read-remotes (remotes)
                      (when (buffer-live-p buffer)
                        (if (omacs-mr--error remotes) (finish nil nil remotes)
                          (omacs-mr--list-fetch repository remotes #'finish)))))
          (omacs-mr-git-read-remotes repository #'read-remotes))))))

(defun omacs-mr--list-toggle-drafts ()
  "Show or hide the merge requests that GitLab marks as drafts."
  (interactive)
  (setq omacs-mr--list-hide-drafts (not omacs-mr--list-hide-drafts))
  (omacs-mr--list-redraw))

(defun omacs-mr--list-toggle-mine ()
  "Show only the merge requests that name you as reviewer or assignee, or all."
  (interactive)
  (setq omacs-mr--list-mine (not omacs-mr--list-mine))
  (omacs-mr--list-redraw))

(defun omacs-mr--list-open ()
  "Open the review of the merge request at point."
  (interactive)
  (let* ((ref (tabulated-list-get-id))
         (row (and ref (gethash ref omacs-mr--list-rows))))
    (cond ((plist-get ref :iid) (omacs-mr--open ref omacs-mr--list-repository))
          ((plist-get row :message) (message "%s" (plist-get row :message)))
          (t (user-error "No merge request on this row")))))

(defun omacs-mr--list-browser ()
  "Open the merge request at point in the browser."
  (interactive)
  (let ((ref (tabulated-list-get-id)))
    (unless (plist-get ref :iid) (user-error "No merge request on this row"))
    (browse-url (omacs-mr-gitlab-mr-url ref (plist-get (gethash ref omacs-mr--list-rows) :web-url)))))

(defconst omacs-mr--list-keys
  '((nil omacs-mr-list-mode-map
         omacs-mr--list-open omacs-mr-open omacs-mr--list-refresh omacs-mr--list-toggle-drafts
         omacs-mr--list-toggle-mine omacs-mr--list-browser tabulated-list-sort
         next-line previous-line omacs-mr--help quit-window))
  "Sections of the list's help: a title, a keymap symbol and its commands.")

(defconst omacs-mr--review-keys
  '(("Move and read" omacs-mr-review-mode-map
     omacs-mr--next omacs-mr--previous omacs-mr--return omacs-mr--diff-issue omacs-mr--diff-all
     omacs-mr--browse)
    ("Decide" omacs-mr-review-mode-map
     omacs-mr--skip omacs-mr--comment omacs-mr--comments omacs-mr--edit omacs-mr--drop omacs-mr--ask)
    ("Preview, then send from the preview" omacs-mr-review-mode-map
     omacs-mr--preview-one omacs-mr--preview-all)
    ("In the preview" omacs-mr-preview-mode-map
     omacs-mr--send omacs-mr--cancel-send omacs-mr--preview-next omacs-mr--preview-prev
     omacs-mr--preview-return omacs-mr--preview-edit omacs-mr--preview-skip omacs-mr--preview-refresh
     omacs-mr--preview-close)
    ("In the comment editor" omacs-mr-comment-mode-map
     omacs-mr--editor-store omacs-mr--editor-abandon)
    ("Rounds and changes" omacs-mr-review-mode-map
     omacs-mr--round omacs-mr--update omacs-mr--refresh)
    ("Leave" omacs-mr-review-mode-map
     omacs-mr--leave omacs-mr--end omacs-mr--help))
  "Sections of the review's help: a title, a keymap symbol and its commands.")

(defun omacs-mr--help-keys (command map)
  "Describe the keys of COMMAND in MAP.
Leave out remappings, mouse events and keys under `omacs-command-map'."
  (let ((keys (cl-remove-if (lambda (key)
                              (let ((event (aref key 0)))
                                (or (eq event 'remap)
                                    (mouse-event-p event)
                                    (and (> (length key) 1)
                                         (eq (indirect-function (lookup-key map (substring key 0 -1)))
                                             omacs-command-map)))))
                            (where-is-internal command (list map)))))
    (if keys
        (mapconcat #'key-description keys ", ")
      (format "M-x %s" command))))

(defun omacs-mr--help-summary (command)
  "Return the first line of COMMAND's documentation."
  (car (split-string (or (documentation command t) "Not documented.") "\n")))

(defun omacs-mr--help ()
  "Show what each key of the merge request list or of the review does."
  (interactive)
  (let ((sections (if (derived-mode-p 'omacs-mr-list-mode) omacs-mr--list-keys omacs-mr--review-keys)))
    (with-help-window (help-buffer)
      (with-current-buffer standard-output
        (pcase-dolist (`(,title ,map . ,commands) sections)
          (when title
            (insert (propertize title 'face 'bold) "\n"))
          (dolist (command commands)
            (insert (format "  %-9s %s\n"
                            (omacs-mr--help-keys command (symbol-value map))
                            (omacs-mr--help-summary command))))
          (insert "\n"))))))

(defvar-keymap omacs-mr-list-mode-map
  :doc "Keys for the merge request list."
  "RET" #'omacs-mr--list-open
  "o" #'omacs-mr-open
  "g" #'omacs-mr--list-refresh
  "t" #'omacs-mr--list-toggle-drafts
  "m" #'omacs-mr--list-toggle-mine
  "b" #'omacs-mr--list-browser
  "s" #'tabulated-list-sort
  "n" #'next-line
  "p" #'previous-line
  "?" #'omacs-mr--help
  "q" #'quit-window
  "C-c j" omacs-command-map
  "C-c l" omacs-command-map)

(define-derived-mode omacs-mr-list-mode tabulated-list-mode "Om Merge Requests"
  "List open GitLab merge requests.\n\n\\{omacs-mr-list-mode-map}"
  (setq omacs-mr--list-rows (make-hash-table :test #'equal)
        tabulated-list-sort-key '("Updated" . nil)
        tabulated-list-printer #'omacs-mr--list-print
        tabulated-list-use-header-line nil
        tabulated-list-padding 1)
  (setq-local truncate-lines t
              header-line-format '(:eval (concat " " (omacs-mr--list-header))))
  (add-hook 'kill-buffer-hook #'omacs-mr--list-cleanup nil t)
  (add-hook 'change-major-mode-hook #'omacs-mr--list-cleanup nil t)
  (add-hook 'window-size-change-functions #'omacs-mr--list-redraw nil t)
  (when omacs-mr-refresh-interval
    (setq omacs-mr--list-timer
          (run-at-time omacs-mr-refresh-interval omacs-mr-refresh-interval
                       #'omacs-mr--list-visible (current-buffer) t))))

;;;###autoload
(defun omacs-mr ()
  "Show open GitLab merge requests for the current repository."
  (interactive)
  (let* ((repository (or (omacs-mr--repository-here)
                         (user-error "The merge request list belongs to a local Git repository; use C-c j V to open by reference or URL")))
         (buffer (or (omacs-mr--list-buffer repository) (omacs-mr--make-list-buffer repository))))
    (if (or omacs-mr--current (window-dedicated-p (selected-window)) (omacs-mr--session-reference-here))
        (if-let* ((window (omacs-files-display-buffer buffer))) (select-window window)
          (user-error "No code window for the merge request list"))
      (switch-to-buffer buffer))
    (omacs-mr--list-redraw)
    (omacs-mr--list-refresh)))

;;; Opening and layout

(defun omacs-mr--reference-here ()
  (or (and omacs-mr--current (omacs-mr--review-ref omacs-mr--current))
      (omacs-mr--session-reference-here)
      (when (derived-mode-p 'omacs-mr-list-mode)
        (let ((ref (tabulated-list-get-id)))
          (and (plist-get ref :iid) ref)))
      (unless (file-remote-p default-directory)
        (cl-loop for ref being the hash-keys of omacs-mr--reviews using (hash-values review)
                 for path = (plist-get (omacs-mr--review-record review) :path)
                 when (and path (file-directory-p path)
                           (or (equal (file-name-as-directory path) default-directory)
                               (file-in-directory-p default-directory path)))
                 return ref))))

(defun omacs-mr--choices (repository)
  (when-let* ((buffer (omacs-mr--list-buffer repository)))
    (with-current-buffer buffer
      (cl-loop for ref being the hash-keys of omacs-mr--list-rows
               when (plist-get ref :iid)
               collect (cons (omacs-mr--ref-name ref) ref)))))

(defun omacs-mr--read-project (repository callback)
  (if repository
      (omacs-mr-gitlab-project repository
        (lambda (result) (funcall callback (omacs-mr--project-reference (plist-get result :data)))))
    (funcall callback nil)))

(defun omacs-mr--complete-reference (parsed choices default)
  (let* ((project (plist-get parsed :project))
         (matches (delete-dups
                   (cl-loop for (_ . ref) in choices
                            when (equal project (plist-get ref :project))
                            collect (plist-get ref :host))))
         (host (or (plist-get parsed :host)
                   (and (= (length matches) 1) (car matches))
                   (and (equal project (plist-get default :project)) (plist-get default :host))
                   (if (= (length omacs-mr-hosts) 1) (car omacs-mr-hosts)
                     (completing-read "GitLab host: " (or matches omacs-mr-hosts) nil t)))))
    (unless (and host (not (string-empty-p host)) project)
      (user-error "Enter a project and a GitLab host"))
    (omacs-mr--ref (downcase host) project (plist-get parsed :iid))))

;;;###autoload
(cl-defun omacs-mr-open (reference &optional (default (omacs-mr--reference-here))
                                  (repository (omacs-mr--repository-here)))
  "Open a GitLab REFERENCE: !IID, IID, GROUP/PROJECT!IID, or an MR URL.
Use DEFAULT (normally the current review) to resolve !IID.
Use REPOSITORY (normally the current repository) for completion and when no
project was given.  Interactively, offer the current review before completing
against the merge requests already read in that repository by `omacs-mr'."
  (interactive
   (let* ((default (omacs-mr--reference-here))
          (text (and default (omacs-mr--ref-name default)))
          (repository (omacs-mr--repository-here)))
     (list (completing-read (if text (format "Merge request (default %s): " text) "Merge request: ")
                            (omacs-mr--choices repository) nil nil nil nil text)
           default repository)))
  (let* ((choices (omacs-mr--choices repository))
         (project (when-let* ((list (omacs-mr--list-buffer repository)))
                    (buffer-local-value 'omacs-mr--list-project list)))
         (parsed (if (listp reference) reference
                   (or (omacs-mr-gitlab-parse-reference reference)
                       (user-error "Use !IID, GROUP/PROJECT!IID, or a merge request URL")))))
    (cond
     ((plist-get parsed :project)
      (let ((ref (omacs-mr--complete-reference parsed choices (or default project))))
        (omacs-mr--open ref (and (equal (plist-get ref :project) (plist-get project :project))
                                 (omacs-mr--same-host-p (plist-get ref :host) (plist-get project :host))
                                 repository))))
     ((or default project)
      (let ((base (or default project)))
        (omacs-mr--open (omacs-mr--ref (plist-get base :host) (plist-get base :project)
                                     (plist-get parsed :iid))
                        repository)))
     (t
      (let ((frame (selected-frame)))
        (omacs-mr--read-project
         repository
         (lambda (project)
           (when (frame-live-p frame)
             (with-selected-frame frame
               (omacs-mr--safely
                (lambda ()
                  (let ((base (or project (list :project (completing-read "GitLab project (group/project): " nil)))))
                    (omacs-mr--open (omacs-mr--complete-reference
                                     (list :host (plist-get base :host) :project (plist-get base :project)
                                           :iid (plist-get parsed :iid))
                                     choices default)
                                    (and project repository))))))))))))))

(defun omacs-mr--remote-reason (ref match)
  (if (plist-get match :remotes)
      (format "Several remotes name %s: %s" (plist-get ref :project)
              (string-join (plist-get match :remotes) ", "))
    (format "No remote names %s on %s" (plist-get ref :project) (plist-get ref :host))))

(defun omacs-mr--match-remote (repository ref)
  (let* ((remotes (plist-get repository :remotes))
         (host (plist-get ref :host))
         (project (plist-get ref :project))
         (direct (omacs-mr-git-find-remote remotes host project)))
    (if (plist-get direct :remotes) direct
      (omacs-mr-git-find-remote remotes host project omacs-mr-hosts))))

(defun omacs-mr--locate (review repositories callback &optional current)
  (let* ((ref (omacs-mr--review-ref review))
         (preferred (omacs-mr--review-repository review))
         (candidates (cl-remove-if-not (lambda (repo) (plist-get (omacs-mr--match-remote repo ref) :remote))
                                       repositories)))
    (cl-labels ((candidate (directory)
                  (cl-find directory candidates :test #'equal :key (lambda (repo) (plist-get repo :directory))))
                (use (repository)
                  (let ((directory (plist-get repository :directory))
                        (match (omacs-mr--match-remote repository ref)))
                    (if-let* ((remote (plist-get match :remote)))
                        (progn
                          (setf (omacs-mr--review-repository review) directory
                                (omacs-mr--review-remote review) remote)
                          (omacs-mr--record review (list :repository directory :remote remote))
                          (funcall callback nil))
                      (funcall callback (omacs-mr--remote-reason ref match)))))
                (read-remotes (directory fallback)
                  (omacs-mr-git-read-remotes
                   directory
                   (lambda (remotes)
                     (let ((entry (list :directory (directory-file-name (file-truename directory))
                                        :remotes remotes)))
                       (if-let* ((error (omacs-mr--error remotes)))
                           (if fallback (funcall fallback) (funcall callback error))
                         (if (and fallback (not (plist-get (omacs-mr--match-remote entry ref) :remote)))
                             (funcall fallback)
                           (use entry)))))))
                (choose ()
                  (cond
                   ((and current (not (equal preferred current)))
                    (read-remotes current nil))
                   ((car candidates) (use (car candidates)))
                   (t
                    (let ((directory (read-directory-name
                                      (format "Directory of %s (not cloned automatically): " (plist-get ref :project))
                                      nil nil t)))
                      (when (file-remote-p directory)
                        (user-error "Review repositories must be local"))
                      (read-remotes directory nil))))))
      (if-let* ((entry (and preferred (candidate preferred))))
          (use entry)
        (if (and preferred (file-directory-p preferred))
            (read-remotes preferred (unless (equal preferred current) #'choose))
          (choose))))))

(defun omacs-mr--closed (review)
  (let ((state (plist-get (omacs-mr--review-mr review) :state)))
    (and (member state '("merged" "closed")) state)))

(defun omacs-mr--notice-mr (review mr)
  (setf (omacs-mr--review-mr review) mr)
  (when-let* ((closed (omacs-mr--closed review))
              ((file-exists-p (omacs-mr--file review)))
              ((not (equal closed (plist-get (omacs-mr--review-record review) :closed)))))
    (omacs-mr-doc-append-history (omacs-mr--file review) (format "Merge request %s." closed) nil t)
    (omacs-mr--record review (list :closed closed))
    (omacs-mr--changed review)))

(defun omacs-mr--mr-changed-p (review data)
  (let ((mr (omacs-mr--review-mr review))
        (triple (omacs-mr--triple data)))
    (and triple (or (and (plist-get mr :head) (not (equal (plist-get data :head) (plist-get mr :head))))
                    (and (plist-get mr :triple) (not (equal triple (plist-get mr :triple))))))))

(defun omacs-mr--same-project (mr)
  (equal (plist-get mr :source-project-id) (plist-get mr :target-project-id)))

(defun omacs-mr--fetch (review mr retry callback)
  (omacs-mr-git-fetch
   (omacs-mr--review-repository review) (omacs-mr--review-remote review)
   (omacs-mr--review-ref review) (plist-get mr :source-branch)
   (omacs-mr--same-project mr) (plist-get mr :head)
   (lambda (result)
     (if (and (plist-get result :mismatch) retry)
         (omacs-mr--api
          review #'omacs-mr-gitlab-mr
          (lambda (fresh)
            (if (plist-get fresh :ok)
                (let ((new (plist-get fresh :data)))
                  (omacs-mr--notice-mr review new)
                  (if (omacs-mr--closed review)
                      (funcall callback (list :error (format "Merge request %s" (omacs-mr--closed review))))
                    (omacs-mr--fetch review new nil callback)))
              (funcall callback (list :error (omacs-mr--error fresh))))))
       (funcall callback result)))))

(defun omacs-mr--confirm-worktree (review mr action callback)
  (let* ((ref (omacs-mr--review-ref review))
         (repository (omacs-mr--review-repository review))
         (head (plist-get mr :head))
         (fork (and omacs-mr-ask-for-forks (not (omacs-mr--same-project mr))
                    (not (equal head (plist-get (omacs-mr--review-record review) :fork-head))))))
    (if (and fork
             (not (yes-or-no-p (format "%s comes from a fork at %s. %s? "
                                       (omacs-mr--ref-name ref) (omacs-mr--short-sha head) action))))
        (funcall callback "Fork approval declined · g asks again")
      (when fork (omacs-mr--record review (list :fork-head head)))
      (omacs-mr-git-config-changes
       repository (plist-get (plist-get mr :triple) :base) head
       (lambda (config)
         (let* ((digest (plist-get config :digest))
                (files (delete-dups
                        (cl-loop for file in (plist-get config :files)
                                 append (delq nil (list (plist-get file :old-path) (plist-get file :new-path)))))))
           (cond
            ((omacs-mr--error config) (funcall callback (omacs-mr--error config)))
            ((and files (not (omacs-mr-agent-configuration-accepted-p ref repository digest))
                  (not (yes-or-no-p
                        (format "%s changes %s, which configure omp in its worktree. %s? "
                                (omacs-mr--ref-name ref) (string-join files ", ") action))))
             (funcall callback "Configuration approval declined · g asks again"))
            (t
             (when files (omacs-mr-agent-accept-configuration ref repository digest))
             (funcall callback nil)))))))))

(defun omacs-mr--path (review)
  (plist-get (omacs-mr--review-record review) :path))

(defun omacs-mr--project-root (buffer)
  "Return the worktree of BUFFER's review, else its ordinary project root.
Session commands in a review's own buffers then find the review's session."
  (or (when-let* ((review (buffer-local-value 'omacs-mr--current buffer))
                  (path (omacs-mr--path review)))
        (file-name-as-directory path))
      (funcall (default-value 'omacs-project-root-function) buffer)))

(defun omacs-mr--attach (review)
  "Make the current buffer one of REVIEW's own buffers."
  (setq-local omacs-mr--current review
              omacs-project-root-function #'omacs-mr--project-root))

(defun omacs-mr--branch (review)
  (plist-get (omacs-mr--review-record review) :branch))

(defun omacs-mr--planned-path (review)
  (or (omacs-mr--path review)
      (let* ((ref (omacs-mr--review-ref review))
             (suffix (format "-mr-%d" (plist-get ref :iid))))
        (if omacs-mr-worktree-directory
            (expand-file-name (concat (plist-get ref :host) "/" (plist-get ref :project) suffix)
                              omacs-mr-worktree-directory)
          (concat (omacs-mr--review-repository review) suffix)))))

(defun omacs-mr--visit (review)
  (let ((buffer (find-file-noselect (omacs-mr--file review))))
    (with-current-buffer buffer
      (omacs-mr--attach review)
      (setf (omacs-mr--review-document review) buffer)
      (unless omacs-mr-review-mode
        (omacs-mr-review-mode 1)))
    buffer))

(defun omacs-mr--code-window ()
  (or (and (omacs-code-window-p (selected-window)) (selected-window))
      (cl-find-if #'omacs-code-window-p (window-list nil 'nomini))))

(defun omacs-mr--split (window side &optional size)
  (let ((window-combination-limit t)
        (ignore-window-parameters t))
    (condition-case nil
        (split-window window size side)
      (error nil))))

(defun omacs-mr--layout (review &optional session)
  "Place REVIEW and its code window beside SESSION in the selected frame."
  (let* ((document (omacs-mr--visit review))
         (existing (get-buffer-window document))
         (code (omacs-mr--code-window))
         (layout (or (frame-parameter nil 'omacs-mr-layout) omacs-layout))
         (pair (and session (omacs-conversation-windows session)))
         main)
    (when (and (window-live-p (car pair))
               (or (not (eq layout (window-parameter (car pair) 'omacs--layout)))
                   (and (eq layout 'here) (not code) (not existing))))
      (omacs-hide-conversation session)
      (setq pair nil code (omacs-mr--code-window)))
    (when (and session (not (and (window-live-p (car pair)) (window-live-p (cdr pair)))))
      (when (and (eq layout 'here) (not code) existing)
        (setq code (omacs-mr--split existing 'right))
        (when code (set-window-dedicated-p code nil)))
      (when (and (eq layout 'here) code)
        (select-window code)
        (unless existing
          (setq main (omacs-mr--split code 'right (round (* 0.42 (window-total-width code)))))))
      (condition-case problem
          (omacs-show-conversation session layout)
        (user-error (omacs-mr--report (error-message-string problem)))))
    (setq code (omacs-mr--code-window))
    (unless existing
      (setq main (or main code))
      (when main
        (setq code (omacs-mr--split main (if (>= (window-total-width main) omacs-mr-side-by-side-width)
                                            'right 'below)))))
    (setq main (or existing main code))
    (when (and existing (not code))
      (setq code (omacs-mr--split existing (if (>= (window-total-width existing) omacs-mr-side-by-side-width)
                                              'right 'below))))
    (unless main
      (user-error "No ordinary window for the review document"))
    (when (and code (not (eq code main)) (eq (window-buffer code) document))
      (set-window-dedicated-p code nil)
      (set-window-buffer code (get-buffer-create "*scratch*")))
    (set-window-buffer main document)
    (set-window-dedicated-p main t)
    (select-window main)
    main))

(defun omacs-mr--display (review action &optional function)
  (if omacs-mr-display-function
      (funcall omacs-mr-display-function (omacs-mr--label review) action function)
    (pcase action
      ('open
       (let ((active (frame-parameter nil 'omacs-mr-active)))
         (unless (eq (car active) review)
           (set-frame-parameter nil 'omacs-mr-active
                                (list review (current-window-configuration) active
                                      (frame-parameter nil 'omacs-mr-layout)))
           (set-frame-parameter nil 'omacs-mr-layout omacs-layout)
           (when-let* ((other (car active))
                       (window (and (buffer-live-p (omacs-mr--review-document other))
                                    (get-buffer-window (omacs-mr--review-document other)))))
             (set-window-dedicated-p window nil))
           (dolist (session (omacs-sessions t))
             (omacs-hide-conversation session))
           (let ((ignore-window-parameters t))
             (delete-other-windows))))
       (funcall function))
      ((or 'leave 'end)
       (pcase (frame-parameter nil 'omacs-mr-active)
         (`(,active ,configuration ,previous ,layout)
          (when (eq active review)
            (set-window-configuration configuration)
            (set-frame-parameter nil 'omacs-mr-active previous)
            (set-frame-parameter nil 'omacs-mr-layout layout))))))))

(defun omacs-mr--opening-display (review frame start)
  (setf (omacs-mr--review-opening review) nil)
  (when (frame-live-p frame)
    (with-selected-frame frame
      (omacs-mr--message "8/11 select review workspace")
      (omacs-mr--display
       review 'open
       (lambda ()
         (let* ((ref (omacs-mr--review-ref review))
                (session
                 (when start
                   (omacs-mr--message "9/11 start the review session")
                   (condition-case problem
                       (prog1 (omacs-mr-agent-start ref (omacs-mr--path review) (omacs-mr--label review))
                         (setf (omacs-mr--review-ended review) nil))
                     (error
                      (setf (omacs-mr--review-notice review) (error-message-string problem))
                      nil)))))
           (omacs-mr--message "10/11 lay out the review")
           (omacs-mr--layout review session)
           (omacs-mr--changed review)
           (unless (or (omacs-mr--review-blocker review) (omacs-mr--closed review))
             (omacs-mr-agent-restore-wait ref))))))
    (unless (omacs-mr--closed review)
      (omacs-mr--message "11/11 read threads in the background")
      (omacs-mr--threads review))))

(defun omacs-mr--opening-guard (review function &rest args)
  (condition-case problem
      (apply function args)
    (quit
     (setf (omacs-mr--review-opening review) nil)
     (omacs-mr--report "Opening cancelled"))
    (error
     (setf (omacs-mr--review-opening review) nil)
     (omacs-mr--report (error-message-string problem)))))

(defun omacs-mr--write-metadata (review mr &optional stats)
  (let ((existing (plist-get (omacs-mr--document review t) :merge-request)))
    (omacs-mr-doc-set-merge-request
     (omacs-mr--file review)
     (append (or stats (cl-loop for key in '(:files :additions :deletions)
                                append (list key (plist-get existing key)))) mr)
     t)))

(defun omacs-mr--shortstat (result)
  (when (zerop (plist-get result :status))
    (let ((text (plist-get result :stdout)))
      (cl-loop for (key word) in '((:files "file") (:additions "insertion") (:deletions "deletion"))
               append (list key (if (string-match (concat "\\([0-9]+\\) " word) text)
                                    (string-to-number (match-string 1 text)) 0))))))

(defun omacs-mr--map-stats (map)
  (let ((added 0) (removed 0) (files (plist-get map :files)))
    (dolist (file files)
      (dolist (hunk (plist-get file :hunks))
        (dolist (row (plist-get hunk :rows))
          (pcase (car row)
            ('added (cl-incf added))
            ('removed (cl-incf removed))))))
    (list :files (length files) :additions added :deletions removed)))

(defun omacs-mr--open-approved (review frame reason)
  (omacs-mr--opening-guard
   review
   (lambda ()
     (if reason
         (progn
           (setf (omacs-mr--review-readonly review) t
                 (omacs-mr--review-notice review) reason)
           (omacs-mr--opening-display review frame nil))
       (omacs-mr--open-checkout review frame)))))

(defun omacs-mr--open-checkout (review frame)
  (let* ((ref (omacs-mr--review-ref review))
         (mr (omacs-mr--review-mr review))
         (record (omacs-mr--review-record review)))
    (omacs-mr--message "6/11 check whether another Emacs holds the session")
    (if-let* ((reason (omacs-mr-agent-session-blocker ref (omacs-mr--planned-path review)
                                                     (omacs-mr--label review))))
        (progn
          (setf (omacs-mr--review-blocker review) reason)
          (omacs-mr--opening-display review frame nil))
      (omacs-mr--message "7/11 create or reuse the worktree")
      (omacs-mr-git-create-worktree
       (omacs-mr--review-repository review) (omacs-mr--review-remote review) ref
       (plist-get mr :source-branch) (omacs-mr--same-project mr) (plist-get mr :head) record
       (lambda (result)
         (omacs-mr--opening-guard review
          (lambda ()
            (if-let* ((reason (omacs-mr--error result)))
                (progn
                  (setf (omacs-mr--review-notice review) reason)
                  (omacs-mr--opening-display review frame nil))
              (omacs-mr--record review
                                (cl-loop for key in '(:repository :path :branch :commit :created :fallback)
                                         append (list key (plist-get result key))))
              (setf (omacs-mr--review-state review)
                    (or (plist-get result :state)
                        (list :branch (plist-get result :branch) :commit (plist-get result :commit))))
              (when (and (plist-get result :fallback) (not (plist-get result :reused)))
                (omacs-mr-doc-append-history (omacs-mr--file review)
                                             (format "Using branch %s; source branch name unavailable."
                                                     (plist-get result :branch)) nil t))
              (omacs-mr--opening-display review frame t)))))))))

(defun omacs-mr--open-fetched (review frame result)
  (if-let* ((reason (omacs-mr--error result)))
      (progn
        (setf (omacs-mr--review-notice review) reason)
        (omacs-mr--opening-display review frame nil))
    (let* ((mr (omacs-mr--review-mr review))
           (triple (plist-get mr :triple))
           (known (omacs-mr--triple (omacs-mr--document review)))
           (record (omacs-mr--review-record review))
           (existing (and (plist-get record :created) (file-directory-p (plist-get record :path)))))
      (unless known (omacs-mr-doc-set-properties (omacs-mr--file review) triple t))
      (cl-labels ((proceed (&optional stats)
                    (omacs-mr--opening-guard
                     review
                     (lambda ()
                       (when stats (omacs-mr--write-metadata review mr stats))
                       (omacs-mr--message "5/11 check fork and omp configuration")
                       (if existing
                           (omacs-mr--open-checkout review frame)
                         (omacs-mr--confirm-worktree
                          review mr "Create the worktree and start a session"
                          (apply-partially #'omacs-mr--open-approved review frame)))))))
        (if (and known (not (equal known triple))) (proceed)
          (omacs-mr-git-run
           (omacs-mr--review-repository review)
           (list "diff" "--shortstat" "--no-ext-diff" "--no-textconv" "--end-of-options"
                 (plist-get triple :base) (plist-get triple :head) "--")
           (lambda (stat) (proceed (omacs-mr--shortstat stat)))))))))

(defun omacs-mr--open-document (review frame result)
  (let ((mr (plist-get result :data))
        (file (omacs-mr--file review)))
    (if (not mr)
        (if (file-exists-p file)
            (progn
              (setf (omacs-mr--review-notice review) (omacs-mr--error result))
              (omacs-mr--opening-display review frame nil))
          (setf (omacs-mr--review-opening review) nil)
          (omacs-mr--report (omacs-mr--error result)))
      (omacs-mr--message "3/11 open the review document")
      (if (file-exists-p file) (omacs-mr--write-metadata review mr)
        (omacs-mr-doc-create (omacs-mr--review-ref review)
                             (plist-put (copy-sequence mr) :label (omacs-mr--label review))))
      (omacs-mr--notice-mr review mr)
      (cond
       ((omacs-mr--closed review)
        (setf (omacs-mr--review-readonly review) t)
        (omacs-mr--opening-display review frame nil))
       ((not (plist-get mr :triple))
        (setf (omacs-mr--review-readonly review) t
              (omacs-mr--review-notice review) "GitLab has not computed the diff yet · g")
        (omacs-mr--opening-display review frame nil))
       (t
        (omacs-mr--message "4/11 fetch the merge request head")
        (omacs-mr--fetch review mr t
                          (lambda (fetch)
                            (omacs-mr--opening-guard review #'omacs-mr--open-fetched review frame fetch))))))))

(defun omacs-mr--open (ref &optional repository)
  (let ((review (omacs-mr--review ref))
        (frame (selected-frame)))
    (unless (omacs-mr--review-opening review)
      (setf (omacs-mr--review-opening review) t
            (omacs-mr--review-notice review) nil
            (omacs-mr--review-readonly review) nil
            (omacs-mr--review-blocker review) nil)
      (omacs-mr--message "1/11 find the repository")
      (cl-labels ((fail (reason)
                    (setf (omacs-mr--review-opening review) nil)
                    (omacs-mr--report reason))
                  (protect (function)
                    (condition-case problem
                        (funcall function)
                      (quit (fail "Opening cancelled"))
                      (error (fail (error-message-string problem)))))
                  (located (reason)
                    (if reason (fail reason)
                      (omacs-mr--message "2/11 read the merge request")
                      (omacs-mr--api review #'omacs-mr-gitlab-mr
                                     (lambda (result)
                                       (protect (lambda () (omacs-mr--open-document review frame result))))))))
        (protect
         (lambda ()
           (if repository (omacs-mr--locate review nil #'located repository)
             (omacs-mr--scan
              (lambda (scan)
                (protect
                 (lambda ()
                   (if-let* ((reason (omacs-mr--error scan))) (fail reason)
                     (when (frame-live-p frame)
                       (with-selected-frame frame
                         (omacs-mr--locate review (plist-get scan :repositories) #'located)))))))))))))
    review))

(defun omacs-mr--threads (review &optional callback)
  (omacs-mr--api
   review #'omacs-mr-gitlab-discussions
   (lambda (result)
     (omacs-mr--safely
      (lambda ()
        (if (not (plist-get result :ok))
            (if callback (funcall callback result) (omacs-mr--report (omacs-mr--error result)))
          (let* ((data (omacs-mr--document review t))
                 (threads (omacs-mr-gitlab-classify-threads
                           (plist-get result :data) (plist-get data :issues) (plist-get data :head))))
            (setf (omacs-mr--review-threads review) threads)
            (omacs-mr-doc-set-threads (omacs-mr--file review) (plist-get threads :other)
                                      (plist-get threads :sent) t)
            (omacs-mr--changed review)
            (when callback (funcall callback threads)))))))))

;;; The document and its commands

(defvar-local omacs-mr--header-data nil)
(defvar-local omacs-mr--withdrawn nil)

(defun omacs-mr--record-reference (data)
  (omacs-mr-gitlab-parse-reference (or (plist-get data :mr) "")
                                   (list :host (plist-get data :host))))

(defun omacs-mr--note-worktree (review state)
  (setf (omacs-mr--review-state review) state)
  (when (and (plist-get state :missing) (omacs-mr-agent-session (omacs-mr--review-ref review)))
    (omacs-mr-agent-stop (omacs-mr--review-ref review)))
  (when-let* ((buffer (omacs-mr--review-document review)) ((buffer-live-p buffer)))
    (with-current-buffer buffer (force-mode-line-update))))

(defun omacs-mr--worktree (review callback)
  (let ((path (omacs-mr--path review)))
    (cl-labels ((done (state)
                  (omacs-mr--note-worktree review state)
                  (funcall callback state)))
      (if path (omacs-mr-git-worktree-state path #'done)
        (done '(:missing t))))))

(defun omacs-mr--worktree-reason (review data)
  (let* ((state (omacs-mr--review-state review))
         (branch (plist-get state :branch))
         (head (plist-get state :commit)))
    (cond
     ((omacs-mr--error state))
     ((or (not state) (plist-get state :missing)) "worktree is missing · U creates it")
     ((not (equal branch (omacs-mr--branch review)))
      (format "worktree is on %s at %s · U switches it back"
              (or branch "detached HEAD") (omacs-mr--short-sha head)))
     ((not (equal head (plist-get data :head)))
      (format "worktree is at %s · U updates" (omacs-mr--short-sha head))))))

(defun omacs-mr--sending-status (review)
  (when-let* ((send (omacs-mr--review-send review))
              (total (omacs-mr--sending-total send)))
    (format "sending %d/%d" (or (omacs-mr--sending-done send) 0) total)))

(defun omacs-mr--review-header ()
  (let* ((review omacs-mr--current)
         (data omacs-mr--header-data)
         (metadata (plist-get data :merge-request))
         (round (and review (omacs-mr-agent-round (omacs-mr--review-ref review))))
         (counts (omacs-mr--counts (mapcar (lambda (issue) (plist-get issue :state))
                                          (plist-get data :issues)))))
    (if (not review)
        (or (plist-get data :error) "Review document unavailable")
      (string-join
       (delq nil
             (list (plist-get data :mr)
                   (format "%s → %s" (or (plist-get metadata :source-branch) "—")
                           (or (plist-get metadata :target-branch) "—"))
                   (format "head %s" (omacs-mr--short-sha (plist-get data :head)))
                   (and counts (string-join counts " · "))
                   (and round (omacs-mr--elapsed round))
                   (and (not round) (not (plist-get data :round))
                        (not (omacs-mr--closed review)) (not (omacs-mr--review-blocker review))
                        "not reviewed yet · r reviews")
                   (omacs-mr--sending-status review)
                   (and (omacs-mr--closed review) (format "merge request %s" (omacs-mr--closed review)))
                   (and (not (omacs-mr--closed review)) (omacs-mr--mr-changed-p review data)
                        (propertize "changed on GitLab · U updates" 'face 'warning))
                   (omacs-mr--review-notice review)
                   (omacs-mr--review-blocker review)
                   (and (not (omacs-mr--closed review))
                        (or (not (omacs-mr--review-notice review)) (omacs-mr--review-state review))
                        (not (omacs-mr--review-blocker review))
                        (omacs-mr--worktree-reason review data))
                   (and (plist-get (omacs-mr--review-record review) :fallback)
                        (format "branch %s" (omacs-mr--branch review)))
                   (and (omacs-mr--review-ended review) "the session ended · r starts it again")))
       " · "))))

(defun omacs-mr--round-tick (buffer)
  (when (get-buffer-window buffer t)
    (with-current-buffer buffer (force-mode-line-update))))

(defun omacs-mr--document-cleanup ()
  (mapc #'delete-overlay omacs-mr--withdrawn)
  (when omacs-mr--round-clock
    (cancel-timer omacs-mr--round-clock)
    (setq omacs-mr--round-clock nil))
  (when (and omacs-mr--current (eq (omacs-mr--review-document omacs-mr--current) (current-buffer)))
    (setf (omacs-mr--review-document omacs-mr--current) nil)))

(defun omacs-mr--document-redraw (data)
  (setq omacs-mr--header-data data)
  (mapc #'delete-overlay omacs-mr--withdrawn)
  (setq omacs-mr--withdrawn nil)
  (save-restriction
    (widen)
    (save-excursion
      (dolist (issue (plist-get data :issues))
        (when (plist-get issue :withdrawn)
          (goto-char (plist-get issue :begin))
          (let ((mark (make-overlay (line-end-position) (line-end-position))))
            (overlay-put mark 'after-string (propertize " · withdrawn" 'face 'shadow))
            (push mark omacs-mr--withdrawn))))))
  (let ((round (and omacs-mr--current
                    (omacs-mr-agent-round (omacs-mr--review-ref omacs-mr--current)))))
    (cond ((and round (not omacs-mr--round-clock))
           (setq omacs-mr--round-clock (run-at-time 1 1 #'omacs-mr--round-tick (current-buffer))))
          ((and (not round) omacs-mr--round-clock)
           (cancel-timer omacs-mr--round-clock)
           (setq omacs-mr--round-clock nil))))
  (force-mode-line-update))

(defun omacs-mr--changed (review)
  (when-let* ((buffer (omacs-mr--review-document review)) ((buffer-live-p buffer)))
    (with-current-buffer buffer
      (omacs-mr--document-redraw (omacs-mr-doc-read buffer))))
  (dolist (buffer (omacs-mr--list-buffers))
    (with-current-buffer buffer (omacs-mr--list-redraw))))

(defun omacs-mr--agent-changed (ref event)
  (when-let* ((review (gethash ref omacs-mr--reviews)))
    (when (eq (plist-get event :type) 'session-ended)
      (setf (omacs-mr--review-ended review) t))
    (omacs-mr--changed review)))

(defun omacs-mr--current-review ()
  (or omacs-mr--current (user-error "No readable merge request document in this buffer")))

(defun omacs-mr--editable (review)
  (when (or (omacs-mr--review-readonly review) (omacs-mr--closed review))
    (user-error "%s; reading only"
                (or (omacs-mr--closed review) (omacs-mr--review-notice review) "Review unavailable")))
  (when (omacs-mr--review-updating review)
    (user-error "The worktree is being updated"))
  (when (omacs-mr-doc-changed-p (omacs-mr--file review))
    (user-error "The review document changed on disk · g reads it again")))

(defun omacs-mr--issue-at (data &optional position)
  (save-excursion
    (goto-char (or position (point)))
    (when (ignore-errors (org-back-to-heading t) t)
      (while (> (org-outline-level) 2) (org-up-heading-safe))
      (let ((heading (point)))
        (cl-find heading (plist-get data :issues) :key (lambda (issue) (plist-get issue :begin)))))))

(defun omacs-mr--current-issue (review)
  (or (omacs-mr--issue-at (omacs-mr--document review))
      (user-error "No issue at point")))

(defun omacs-mr--walk (direction)
  (let* ((review (omacs-mr--current-review))
         (data (omacs-mr--document review))
         (here (omacs-mr--issue-at data))
         (position (or (plist-get here :begin) (point)))
         (issues (plist-get data :issues))
         (next (if (> direction 0)
                   (cl-find-if (lambda (issue) (> (plist-get issue :begin) position)) issues)
                 (cl-find-if (lambda (issue) (< (plist-get issue :begin) position)) (reverse issues)))))
    (if (not next)
        (message "No %s issue" (if (> direction 0) "next" "previous"))
      (when here
        (save-excursion
          (goto-char (plist-get here :begin))
          (org-fold-hide-subtree)))
      (goto-char (plist-get next :begin))
      (org-fold-show-context)
      (org-fold-show-subtree)
      (let ((token (list next)))
        (set-window-parameter (selected-window) 'omacs-mr-peek-token token)
        (when (and (omacs-mr--place next) (not (memq (plist-get next :placed) '(moved no))))
          (omacs-mr--visit-place review next token))))))

(defun omacs-mr--next ()
  "Go to the next issue and show its lines in the code window."
  (interactive)
  (omacs-mr--walk 1))

(defun omacs-mr--previous ()
  "Go to the previous issue and show its lines in the code window."
  (interactive)
  (omacs-mr--walk -1))

(defun omacs-mr--place (item)
  (let ((path (plist-get item :path))
        (first (plist-get item :line-start))
        (last (plist-get item :line-end)))
    (when (and path first last)
      (list :path path :line-start first :line-end last))))

(defun omacs-mr--safe-path-p (path)
  (and (stringp path) (not (file-name-absolute-p path))
       (not (string-match-p "\0" path))
       (not (cl-intersection (split-string path "/") '("" "." ".." ".git") :test #'equal))))

(defun omacs-mr--worktree-file (review path)
  (when (omacs-mr--safe-path-p path)
    (let* ((root (omacs-mr--path review))
           (file (and root (expand-file-name path root))))
      (when (and file (file-regular-p file) (file-in-directory-p file root))
        file))))

(defun omacs-mr--show-code (origin buffer line peek)
  (when (window-live-p origin)
    (let ((selected (eq origin (selected-window))) target)
      (with-selected-window origin
        (setq target (omacs-files-display-buffer buffer))
        (when (window-live-p target)
          (when line (omacs-files--show-line target line))))
      (when (and selected (not peek) (window-live-p target))
        (select-window target))
      target)))

(defun omacs-mr--show-worktree-file (origin file first peek)
  (when (window-live-p origin)
    (if (and (not peek) (eq origin (selected-window)))
        (omacs-files-visit file first)
      (with-selected-window origin (omacs-files-peek file first)))))

(defun omacs-mr--visit-place (review item &optional peek)
  (let* ((place (and (not (memq (plist-get item :placed) '(moved no))) (omacs-mr--place item)))
         (origin (selected-window))
         (data (omacs-mr--document review)))
    (unless (and place (omacs-mr--safe-path-p (plist-get place :path)))
      (user-error "This entry has no code place"))
    (when (and (not peek) (not (and (omacs-mr--path review) (file-directory-p (omacs-mr--path review)))))
      (omacs-mr--note-worktree review '(:missing t))
      (user-error "worktree is missing · U creates it"))
    (omacs-mr--worktree
     review
     (lambda (_state)
       (when (and (window-live-p origin)
                  (or (not peek) (eq peek (window-parameter origin 'omacs-mr-peek-token))))
         (if-let* ((reason (or (omacs-mr--worktree-reason review data)
                              (and (plist-get item :earlier-version) "Thread is on an earlier version"))))
             (unless peek (omacs-mr--report reason))
           (if-let* ((file (omacs-mr--worktree-file review (plist-get place :path))))
               (omacs-mr--show-worktree-file origin file (plist-get place :line-start) peek)
             (unless peek (omacs-mr--report "The file is missing or outside the worktree")))))))))

(defun omacs-mr--location-commit-p (review commit)
  (let* ((data (omacs-mr--document review))
         (summary (plist-get data :summary)))
    (or (member commit (list (plist-get data :head) (plist-get data :base) (plist-get data :start)))
        (member commit (plist-get (omacs-mr--review-record review) :known-heads))
        (cl-some (lambda (round)
                   (when-let* ((head (plist-get round :head)))
                     (string-prefix-p head commit)))
                 (cons summary (plist-get summary :earlier))))))

(defun omacs-mr--follow-location (commit path first last)
  (let* ((review (omacs-mr--current-review))
         (repo (or (omacs-mr--review-repository review) (user-error "No repository for this review")))
         (origin (selected-window))
         (place (list :path path :line-start first :line-end last)))
    (unless (and (omacs-mr--safe-path-p path) (integerp first) (integerp last) (<= 1 first last)
                 (string-match-p "\\`\\(?:[a-f0-9]\\{40\\}\\|[a-f0-9]\\{64\\}\\)\\'" commit)
                 (omacs-mr--location-commit-p review commit))
      (user-error "Invalid review code location"))
    (omacs-mr-git-place-exists-p
     repo commit place
     (lambda (exists)
       (if (not (eq exists t))
           (omacs-mr--report (or (omacs-mr--error exists) "Code location is not in this commit"))
         (omacs-mr--worktree
          review
          (lambda (state)
            (if-let* (((equal commit (plist-get state :commit)))
                      (file (omacs-mr--worktree-file review path)))
                (omacs-mr--show-worktree-file origin file first nil)
              (omacs-mr-git-read-file
               repo commit path
               (lambda (result)
                 (if-let* ((text (plist-get result :text)))
                     (let ((buffer (get-buffer-create (format "*omacs-mr: %s %s %s*"
                                                              (omacs-mr--label review) (omacs-mr--short-sha commit) path))))
                       (with-current-buffer buffer
                         (let ((inhibit-read-only t))
                           (erase-buffer)
                           (insert text)
                           (special-mode)
                           (omacs-mr--attach review)))
                       (omacs-mr--show-code origin buffer first nil))
                   (omacs-mr--report (or (omacs-mr--error result) "File is absent from this commit")))))))))))))

(defun omacs-mr--link-at-point ()
  (let ((node (org-element-context)))
    (if (eq (org-element-type node) 'link) node
      (org-element-lineage node '(link)))))

(defun omacs-mr--follow-link ()
  (when-let* ((link (omacs-mr--link-at-point)))
    (let ((type (org-element-property :type link))
          (path (org-element-property :path link)))
      (cond ((member type '("http" "https")) (browse-url (concat type ":" path)))
            ((equal type "omacs-mr")
             (funcall (org-link-get-parameter type :follow) path nil))
            (t (user-error "Link type %s is not allowed in a review" type))))
    t))

(defun omacs-mr--follow-mouse (event)
  "Follow the code location, thread or link at the click EVENT."
  (interactive "e")
  (mouse-set-point event)
  (when omacs-mr-review-mode (omacs-mr--follow-link)))

(defun omacs-mr--return ()
  "Visit the issue's lines, or follow the code location, thread or link at point."
  (interactive)
  (unless (omacs-mr--follow-link)
    (let* ((review (omacs-mr--current-review))
           (data (omacs-mr--document review))
           (item (or (omacs-mr--issue-at data)
                     (save-excursion
                       (when (ignore-errors (org-back-to-heading t) t)
                         (while (> (org-outline-level) 2) (org-up-heading-safe))
                         (when (looking-at-p "\\*\\* \\(?:open\\|resolved\\) · ")
                           (cl-find (org-entry-get nil "DISCUSSION_ID")
                                    (plist-get data :threads) :test #'equal
                                    :key (lambda (thread) (plist-get thread :id)))))))))
      (unless item (user-error "No issue, thread or link at point"))
      (omacs-mr--visit-place review item))))

(defun omacs-mr--with-map (review triple callback)
  (let* ((map (omacs-mr--review-map review))
         (repo (omacs-mr--review-repository review))
         (current (equal triple (plist-get (omacs-mr--review-mr review) :triple)))
         (history (plist-get (omacs-mr--review-record review) :position-pairs))
         (pairs (cdr (assoc triple history))))
    (cl-labels ((build (files)
                  (omacs-mr-git-position-map
                   repo triple files
                   (lambda (result)
                     (unless (omacs-mr--error result)
                       (setf (omacs-mr--review-map review) result))
                     (funcall callback result)))))
      (cond
       ((not (and triple repo)) (funcall callback '(:error "The diff is not available")))
       ((and (equal triple (plist-get map :triple)) (or pairs (not current))) (funcall callback map))
       (pairs (build pairs))
       (current
        (omacs-mr--api
         review #'omacs-mr-gitlab-diffs
         (lambda (result)
           (if (not (plist-get result :ok))
               (funcall callback (list :error (omacs-mr--error result)))
             (let ((files (vconcat (mapcar (lambda (file)
                                             (plist-put file :empty-diff (plist-get file :empty)))
                                           (plist-get result :data)))))
               (omacs-mr--record review (list :position-pairs (cons (cons triple files) (assoc-delete-all triple history))))
               (build files))))))
       (t (build nil))))))

(defun omacs-mr--diff-disabled ()
  "Refuse a command that would change files from the read-only diff."
  (interactive)
  (user-error "This diff is read-only"))

(defun omacs-mr--diff-source ()
  "Visit the worktree line of the diff line at point."
  (interactive)
  (let ((place (get-text-property (line-beginning-position) 'omacs-mr-place)))
    (unless place (user-error "No new line at point"))
    (omacs-mr--visit-place (omacs-mr--current-review) place)))

(defvar-keymap omacs-mr--diff-keys
  "RET" #'omacs-mr--diff-source
  "o" #'omacs-mr--diff-source
  "q" #'quit-window
  "<remap> <diff-goto-source>" #'omacs-mr--diff-source
  "<remap> <diff-apply-hunk>" #'omacs-mr--diff-disabled
  "<remap> <diff-apply-buffer>" #'omacs-mr--diff-disabled
  "<remap> <diff-revert-and-kill-hunk>" #'omacs-mr--diff-disabled
  "<remap> <diff-ediff-patch>" #'omacs-mr--diff-disabled
  "<remap> <diff-add-change-log-entries-other-window>" #'omacs-mr--diff-disabled
  "<remap> <vc-next-action>" #'omacs-mr--diff-disabled
  "<remap> <diff-hunk-kill>" #'omacs-mr--diff-disabled
  "<remap> <diff-file-kill>" #'omacs-mr--diff-disabled
  "<remap> <diff-reverse-direction>" #'omacs-mr--diff-disabled
  "<remap> <diff-split-hunk>" #'omacs-mr--diff-disabled
  "<remap> <diff-refresh-hunk>" #'omacs-mr--diff-disabled
  "<remap> <read-only-mode>" #'omacs-mr--diff-disabled)

(define-minor-mode omacs-mr--diff-mode
  "Read the review diff without file-changing keys."
  :keymap omacs-mr--diff-keys)

(defun omacs-mr--diff-mark (map issue)
  "Mark source locations in MAP's displayed patch, returning ISSUE's first hunk."
  ;; Match the original hunk text, not a path decoded from a patch header.
  (let ((inhibit-read-only t) target)
    (goto-char (point-min))
    (dolist (file (plist-get map :files))
      (dolist (hunk (plist-get file :hunks))
        (when (search-forward (plist-get hunk :text) nil t)
          (let ((end (point)) (path (plist-get file :new-path)))
            (goto-char (match-beginning 0))
            (when (and issue (not target) (equal path (plist-get issue :path))
                       (let ((before (plist-get hunk :new-before)))
                         (and (< before (plist-get issue :line-end))
                              (<= (plist-get issue :line-start)
                                  (+ before (max 1 (plist-get hunk :new-count)))))))
              (setq target (point)))
            (when-let* ((first (cl-loop for row in (plist-get hunk :rows)
                                       thereis (and (not (eq (car row) 'removed)) (nth 2 row)))))
              (put-text-property (point) (line-beginning-position 2) 'omacs-mr-place
                                 (list :path path :line-start first :line-end first)))
            (forward-line 1)
            (dolist (row (plist-get hunk :rows))
              (when (looking-at-p "\\\\ No newline") (forward-line 1))
              (when (and (< (point) end) (not (eq (car row) 'removed)))
                (let ((line (nth 2 row)))
                  (put-text-property (point) (line-beginning-position 2) 'omacs-mr-place
                                     (list :path path :line-start line :line-end line))))
              (forward-line 1))
            (goto-char end)))))
    target))

(defun omacs-mr--diff (&optional issue)
  (let* ((review (omacs-mr--current-review))
         (origin (selected-window))
         (triple (omacs-mr--triple (omacs-mr--document review))))
    (omacs-mr--with-map
     review triple
     (lambda (map)
       (omacs-mr--safely
        (lambda ()
          (when-let* ((reason (omacs-mr--error map))) (user-error "%s" reason))
          (let ((buffer (get-buffer-create (format "*omacs-mr-diff: %s*" (omacs-mr--label review)))))
            (with-current-buffer buffer
              (let ((inhibit-read-only t))
                (erase-buffer)
                (insert (plist-get map :diff))
                (diff-mode)
                (omacs-mr--diff-mode 1)
                (omacs-mr--attach review)
                (setq-local buffer-read-only t)
                (let ((target (omacs-mr--diff-mark map issue)))
                  (set-buffer-modified-p nil)
                  (when (and issue (not target))
                    (user-error "This issue has no place in the diff"))
                  (goto-char (or target (point-min))))))
            (when-let* ((window (omacs-mr--show-code origin buffer nil nil)))
              (set-window-point window (with-current-buffer buffer (point)))))))))))

(defun omacs-mr--diff-issue ()
  "Show the diff of the merge request at the hunk of the issue."
  (interactive)
  (let ((issue (omacs-mr--current-issue (omacs-mr--current-review))))
    (unless (and (omacs-mr--place issue) (not (memq (plist-get issue :placed) '(moved no))))
      (user-error "This issue has no place in the diff"))
    (omacs-mr--diff issue)))

(defun omacs-mr--diff-all ()
  "Show the diff of the whole merge request."
  (interactive)
  (omacs-mr--diff))

(defun omacs-mr--issue-busy (ref id)
  (when-let* ((review (gethash ref omacs-mr--reviews)))
    (cond
     ((omacs-mr--review-updating review) "The worktree is being updated")
     ((or (omacs-mr--review-readonly review) (omacs-mr--closed review)) "The review is reading only")
     ((buffer-live-p (cdr (assoc id (omacs-mr--review-editors review))))
      (format "Close the editor of %s first" id))
     ((member id (and (omacs-mr--review-send review)
                      (omacs-mr--sending-ids (omacs-mr--review-send review))))
      (format "%s is locked by a send" id))
     ((file-exists-p (omacs-mr--file review))
      (when (plist-get (omacs-mr--issue-by-id (omacs-mr--document review) id) :draft-id)
        (format "%s has an unfinished send · g settles it" id))))))

(defun omacs-mr--transition (review issue event &optional editing)
  (omacs-mr--editable review)
  (let* ((reason (unless editing
                   (omacs-mr--issue-busy (omacs-mr--review-ref review) (plist-get issue :id))))
         (next (omacs-mr-doc-transition (plist-get issue :state) event (plist-get issue :comment)
                                        nil reason)))
    (when-let* ((error (or reason (omacs-mr--error next)))) (user-error "%s" error))
    next))

(defun omacs-mr--skip-issue (review issue)
  (omacs-mr--transition review issue 'skip)
  (omacs-mr-doc-set-state (omacs-mr--file review) (plist-get issue :id) 'skip)
  (omacs-mr--changed review))

(defun omacs-mr--skip ()
  "Skip the issue; on a skipped issue, take the skip back."
  (interactive)
  (let ((review (omacs-mr--current-review)))
    (omacs-mr--skip-issue review (omacs-mr--current-issue review))))

(defun omacs-mr--drop ()
  "Drop the comment of a DRAFT issue, after a question."
  (interactive)
  (let* ((review (omacs-mr--current-review))
         (issue (omacs-mr--current-issue review))
         (id (plist-get issue :id))
         (file (omacs-mr--file review)))
    (omacs-mr--transition review issue 'drop)
    (when (y-or-n-p (format "Drop the comment of %s? " id))
      (let ((current (omacs-mr--issue-by-id (omacs-mr--document review) id)))
        (omacs-mr--transition review current 'drop)
        (unless (equal (plist-get issue :comment) (plist-get current :comment))
          (user-error "The comment changed; read it before dropping it"))
        (omacs-mr-doc-drop-comment file id)
        (omacs-mr--changed review)))))

(defun omacs-mr--need-session (review)
  (when-let* ((reason (omacs-mr--review-blocker review))) (user-error "%s" reason))
  (or (omacs-mr-agent-session (omacs-mr--review-ref review))
      (user-error "No review session")))

(defun omacs-mr--queue-comments (review issues instruction)
  (let ((data (omacs-mr--document review)) (ref (omacs-mr--review-ref review)))
    (dolist (issue issues) (omacs-mr--transition review issue 'request))
    (omacs-mr--need-session review)
    (omacs-mr--worktree
     review
     (lambda (_state)
       (omacs-mr--safely
        (lambda ()
          (when-let* ((reason (omacs-mr--worktree-reason review data))) (user-error "%s" reason))
          (dolist (issue issues)
            (let* ((id (plist-get issue :id))
                   (fresh (omacs-mr--issue-by-id (omacs-mr--document review) id)))
              (omacs-mr--transition review fresh 'request)
              (omacs-mr-agent-request-comment ref id instruction)))))))))

(defun omacs-mr--comment (prefix)
  "Have the review agent write a comment for the issue.
With PREFIX, ask for an instruction that goes with the request."
  (interactive "P")
  (let* ((review (omacs-mr--current-review))
         (issue (omacs-mr--current-issue review)))
    (omacs-mr--transition review issue 'request)
    (omacs-mr--need-session review)
    (omacs-mr--queue-comments review (list issue)
                              (and prefix (read-string "Instruction for the comment: ")))))

(defun omacs-mr--comments ()
  "Have the review agent write comments for every OPEN issue."
  (interactive)
  (let* ((review (omacs-mr--current-review))
         (open (cl-remove-if-not (lambda (item) (eq (plist-get item :state) 'OPEN))
                                 (plist-get (omacs-mr--document review) :issues))))
    (unless open (user-error "No OPEN issues"))
    (omacs-mr--queue-comments review open nil)))

(defun omacs-mr--ask ()
  "Put a reference to the issue into the composer and go there."
  (interactive)
  (let* ((review (omacs-mr--current-review))
         (id (plist-get (omacs-mr--current-issue review) :id))
         (session (omacs-mr--need-session review)))
    (unless (window-live-p (cdr (omacs-conversation-windows session)))
      (omacs-mr--layout review session))
    (select-window (cdr (omacs-conversation-windows session)))
    (omacs-composer-insert session (concat id " "))))

(defun omacs-mr--browse ()
  "Open the merge request in the browser; on a SENT issue, its thread."
  (interactive)
  (let* ((review (omacs-mr--current-review))
         (data (omacs-mr--document review))
         (ref (omacs-mr--review-ref review))
         (issue (omacs-mr--issue-at data))
         (note (and (eq (plist-get issue :state) 'SENT) (plist-get issue :note-id))))
    (browse-url (if note (omacs-mr-gitlab-note-url ref note (plist-get data :url))
                  (omacs-mr-gitlab-mr-url ref (plist-get data :url))))))

(defvar-keymap omacs-mr-review-mode-map
  :doc "Keys for the Org merge request document."
  "n" #'omacs-mr--next
  "p" #'omacs-mr--previous
  "RET" #'omacs-mr--return
  "<mouse-1>" #'omacs-mr--follow-mouse
  "<mouse-2>" #'omacs-mr--follow-mouse
  "<remap> <org-open-at-point>" #'omacs-mr--return
  "<remap> <org-open-at-mouse>" #'omacs-mr--follow-mouse
  "C-c C-c" #'ignore
  "=" #'omacs-mr--diff-issue
  "D" #'omacs-mr--diff-all
  "s" #'omacs-mr--skip
  "c" #'omacs-mr--comment
  "C" #'omacs-mr--comments
  "e" #'omacs-mr--edit
  "k" #'omacs-mr--drop
  "v" #'omacs-mr--preview-one
  "V" #'omacs-mr--preview-all
  "r" #'omacs-mr--round
  "U" #'omacs-mr--update
  "g" #'omacs-mr--refresh
  "a" #'omacs-mr--ask
  "b" #'omacs-mr--browse
  "?" #'omacs-mr--help
  "q" #'omacs-mr--leave
  "Q" #'omacs-mr--end
  "C-c j" omacs-command-map
  "C-c l" omacs-command-map)

;;;###autoload
(define-minor-mode omacs-mr-review-mode
  "Read an Org merge request document.

\\{omacs-mr-review-mode-map}"
  :keymap omacs-mr-review-mode-map
  (when (and omacs-mr-review-mode buffer-file-name)
    (let* ((data (omacs-mr-doc-read (current-buffer)))
           (ref (omacs-mr--record-reference data)))
      (when (and (plist-get ref :host)
                 (equal (expand-file-name buffer-file-name) (omacs-mr-doc-path ref)))
        (omacs-mr--attach (omacs-mr--review ref))
        (setf (omacs-mr--review-document omacs-mr--current) (current-buffer))
        (rename-buffer (format "*omacs-mr: %s*" (plist-get data :label)) t))
      (setq-local buffer-read-only t
                  header-line-format '(:eval (concat " " (omacs-mr--review-header))))
      (add-hook 'org-open-at-point-functions #'omacs-mr--follow-link nil t)
      (add-hook 'kill-buffer-hook #'omacs-mr--document-cleanup nil t)
      (add-hook 'change-major-mode-hook #'omacs-mr--document-cleanup nil t)
      (omacs-mr--document-redraw data)
      (unless (plist-get data :error)
        (org-fold-show-all)
        (save-excursion
          (dolist (issue (plist-get data :issues))
            (goto-char (plist-get issue :begin))
            (org-fold-hide-subtree))
          (goto-char (point-min))
          (when (re-search-forward "^\\* Threads$" nil t)
            (let ((limit (save-excursion (outline-next-heading)
                                         (while (looking-at-p "\\*\\* ") (outline-next-heading))
                                         (point))))
              (while (re-search-forward "^\\*\\* " limit t)
                (beginning-of-line)
                (org-fold-hide-subtree)
                (forward-line 1))))
          (dolist (title '("Merge request" "Threads"))
            (goto-char (point-min))
            (when (re-search-forward (format "^\\* %s$" title) nil t)
              (org-fold-hide-subtree)))
          (when-let* ((first (cl-find-if (lambda (issue) (memq (plist-get issue :state) '(OPEN WAIT)))
                                         (plist-get data :issues))))
            (goto-char (plist-get first :begin))
            (org-fold-show-subtree)))))))

;;; Comment editor and previews

(defun omacs-mr--place-name (issue &optional anchor)
  (if-let* ((path (plist-get issue :path))
            (first (plist-get issue :line-start))
            (last (plist-get issue :line-end)))
      (if (or anchor (= first last)) (format "%s:%d" path last)
        (format "%s:%d-%d" path first last))
    "No code place"))

(defun omacs-mr--place-reason (reason)
  (pcase reason
    ('unchanged-file "the file is not part of the diff")
    ('deleted-file "the file was deleted")
    ('too-large "GitLab left out the large diff")
    ('binary "the file is binary")
    ('type-change "the file changed type")
    ('empty-diff "the file has no text diff")
    ('invalid-place "the lines do not exist at this head")
    (_ "there is no validated code place")))

(defun omacs-mr--editor-release ()
  (when omacs-mr--current
    (setf (omacs-mr--review-editors omacs-mr--current)
          (assoc-delete-all omacs-mr--editor-id (omacs-mr--review-editors omacs-mr--current)))))

(defun omacs-mr--editor-store ()
  "Store the comment and close the editor."
  (interactive)
  (let* ((review (omacs-mr--current-review))
         (id omacs-mr--editor-id)
         (issue (omacs-mr--issue-by-id (omacs-mr--document review) id)))
    (omacs-mr--transition review issue 'edit t)
    (omacs-mr-doc-store-comment (omacs-mr--file review) id
                                (buffer-substring-no-properties (point-min) (point-max)))
    (set-buffer-modified-p nil)
    (omacs-close-auxiliary (current-buffer))
    (omacs-mr--changed review)
    (omacs-mr--redraw-previews review)))

(defun omacs-mr--editor-abandon ()
  "Close the editor without storing the comment."
  (interactive)
  (set-buffer-modified-p nil)
  (omacs-close-auxiliary (current-buffer)))

(defvar-keymap omacs-mr-comment-mode-map
  "C-c C-c" #'omacs-mr--editor-store
  "C-c C-k" #'omacs-mr--editor-abandon)

(define-minor-mode omacs-mr-comment-mode
  "Edit a Markdown review comment; store with \\[omacs-mr--editor-store]."
  :keymap omacs-mr-comment-mode-map)

(defun omacs-mr--editor-header (issue result)
  (concat (format " Comment for %s · %s · %s" (plist-get issue :id)
                  (omacs-mr--place-name issue (plist-get result :position))
                  (cond ((not result) "reading place…")
                        ((plist-get result :position) "on the diff")
                        (t (concat "general comment: " (omacs-mr--place-reason (plist-get result :reason))))))
          "   C-c C-c store · C-c C-k abandon"))

(defun omacs-mr--edit-issue (review issue)
  (let* ((id (plist-get issue :id))
         (existing (cdr (assoc id (omacs-mr--review-editors review)))))
    (if (buffer-live-p existing)
        (omacs-display-auxiliary existing)
      (omacs-mr--transition review issue 'edit)
      (let ((buffer (generate-new-buffer
                     (format "*omacs-mr-comment: %s/%s*" (omacs-mr--label review) id)))
            (triple (omacs-mr--triple (omacs-mr--document review))))
        (with-current-buffer buffer
          (if (or (fboundp 'gfm-mode) (require 'markdown-mode nil t)) (gfm-mode)
            (text-mode))
          (omacs-mr--attach review)
          (setq-local omacs-mr--editor-id id
                      omacs-buffer-kind 'edit
                      header-line-format (list (omacs-mr--editor-header issue nil)))
          (insert (or (plist-get issue :comment) ""))
          (goto-char (point-min))
          (set-buffer-modified-p nil)
          (omacs-mr-comment-mode 1)
          (add-hook 'kill-buffer-hook #'omacs-mr--editor-release nil t)
          (add-hook 'change-major-mode-hook #'omacs-mr--editor-release nil t))
        (if (not (omacs-display-auxiliary buffer))
            (progn (kill-buffer buffer) (user-error "No room for the comment editor"))
          (push (cons id buffer) (omacs-mr--review-editors review))
          (omacs-mr--with-map
           review triple
           (lambda (map)
             (when (buffer-live-p buffer)
               (with-current-buffer buffer
                 (setq header-line-format
                       (list (omacs-mr--editor-header
                              issue (if (omacs-mr--error map) '(:reason unplaced)
                                      (omacs-mr-git-comment-position
                                       map (omacs-mr--place issue) (plist-get issue :placed))))))
                 (force-mode-line-update))))))))))

(defun omacs-mr--edit ()
  "Edit the issue's comment; on an OPEN issue, write it yourself."
  (interactive)
  (let ((review (omacs-mr--current-review)))
    (omacs-mr--edit-issue review (omacs-mr--current-issue review))))

(defun omacs-mr--scoped-issues (preview data)
  (let ((scope (omacs-mr--preview-scope preview)))
    (if (omacs-mr--preview-single preview)
        (when-let* ((issue (omacs-mr--issue-by-id data scope)) ((plist-get issue :comment)))
          (list issue))
      (cl-loop for issue in (plist-get data :issues)
               for start = (plist-get issue :begin)
               when (and (eq (plist-get issue :state) 'DRAFT)
                         (or (eq scope t)
                             (and (marker-position (car scope)) (marker-position (cdr scope))
                                  (<= (marker-position (car scope)) start)
                                  (< start (marker-position (cdr scope))))))
               collect issue))))

(defun omacs-mr--preview-fingerprint (preview data)
  (cons (omacs-mr--triple data)
        (mapcar (lambda (issue)
                  (mapcar (lambda (key) (plist-get issue key))
                          '(:id :state :comment :path :line-start :line-end :placed :unconfirmed)))
                (omacs-mr--scoped-issues preview data))))

(defun omacs-mr--comment-text (issue place)
  (let* ((text (omacs-mr-doc-comment-normalize (plist-get issue :comment)))
         (anchor (plist-get place :new_line))
         (first (plist-get issue :line-start)) (last (plist-get issue :line-end))
         (path (plist-get issue :path)))
    (if anchor (omacs-mr-doc-suggestion-offsets text first last anchor)
      (if (not (and path first last)) text
        ;; A name with backticks needs a longer code span.
        (let ((fence "`") (name (omacs-mr--place-name issue)))
          (while (string-search fence name) (setq fence (concat fence "`")))
          (format "%s%s%s\n\n%s" fence name fence text))))))

(defun omacs-mr--suggestions (text anchor)
  "Return the suggestion blocks of TEXT and their resolved ranges at ANCHOR."
  (let ((case-fold-search nil) delimiter suggestion lines results)
    (dolist (line (split-string text "\n"))
      (cond
       (delimiter
        (if (string-match-p (concat "\\` \\{0,3\\}" (regexp-quote delimiter)
                                    (substring delimiter 0 1) "*[ \t]*\\'") line)
            (progn
              (when suggestion
                (push (append suggestion (list :text (string-join (nreverse lines) "\n"))) results))
              (setq delimiter nil suggestion nil lines nil))
          (when suggestion (push line lines))))
       ((string-match "\\` \\{0,3\\}\\(`\\{3,\\}\\|~\\{3,\\}\\)[ \t]*\\(.*?\\)[ \t]*\\'" line)
        (let ((candidate (match-string 1 line)) (info (match-string 2 line)))
          (when (or (= (aref candidate 0) ?~) (not (string-search "`" info)))
            (setq delimiter candidate)
            (when (string-match "\\`suggestion\\(?::-\\([0-9]+\\)[+]\\([0-9]+\\)\\)?\\'" info)
              (setq suggestion (if (and anchor (match-string 1 info))
                                   (list :first (- anchor (string-to-number (match-string 1 info)))
                                         :last (+ anchor (string-to-number (match-string 2 info))) :removed nil)
                                 (list :unplaced t)))))))))
    (nreverse results)))

(defun omacs-mr--entries (review map issues callback)
  "Build send records and preview details for ISSUES, using immutable Git data."
  (let ((repo (omacs-mr--review-repository review))
        (head (plist-get (plist-get map :triple) :head))
        reads entries)
    (cl-labels ((queue (place callback)
                  (push (cons place callback) reads))
                (lookup (issue)
                  (let* ((where (omacs-mr--place issue))
                         (position (omacs-mr-git-comment-position map where (plist-get issue :placed)))
                         (entry (list :issue issue :position nil :line-code nil :reason nil :body nil
                                      :not-sent nil :context nil :context-start nil :suggestions nil)))
                    (push entry entries)
                    (cl-labels ((build (mapped)
                                  (condition-case problem
                                      (let* ((place (plist-get mapped :position))
                                             (anchor (plist-get place :new_line))
                                             (body (omacs-mr--comment-text issue place))
                                             (suggestions (omacs-mr--suggestions body anchor)))
                                        (setf (plist-get entry :position) place
                                              (plist-get entry :line-code) (plist-get mapped :line-code)
                                              (plist-get entry :reason) (plist-get mapped :reason)
                                              (plist-get entry :body) body
                                              (plist-get entry :suggestions) suggestions))
                                    (omacs-mr-doc-error
                                     (setf (plist-get entry :not-sent) (error-message-string problem))))))
                      (cond
                       ((eq (plist-get issue :placed) 'moved)
                        (setf (plist-get entry :not-sent) "the issue's lines changed · r reviews them again"))
                       ((plist-get issue :unconfirmed)
                        (setf (plist-get entry :not-sent) "an earlier send could not be confirmed"))
                       ((not (plist-get issue :comment))
                        (setf (plist-get entry :not-sent) "there is no comment"))
                       ((plist-get position :position)
                        (build position)
                        (let* ((path (plist-get where :path)) (last (plist-get where :line-end))
                               (first (min (plist-get where :line-start) (max 1 (- last omacs-mr-context-lines))))
                               (context (max 1 (- last omacs-mr-context-lines))))
                          (queue (list :path path :line-start first :line-end last)
                                 (lambda (result)
                                   (if-let* ((text (plist-get result :text)))
                                       (setf (plist-get entry :context)
                                             (nthcdr (- context first) (split-string (string-remove-suffix "\n" text) "\n"))
                                             (plist-get entry :context-start) context)
                                     (build '(:reason invalid-place)))))
                          (dolist (suggestion (plist-get entry :suggestions))
                            (let ((start (plist-get suggestion :first)) (end (plist-get suggestion :last)))
                              (when (and start end (<= 1 start end))
                                (queue (list :path path :line-start start :line-end end)
                                       (lambda (result)
                                         (setf (plist-get suggestion :removed) (plist-get result :text)))))))))
                       (t (build position))))))
                (finish ()
                  (funcall callback (nreverse entries))))
      (dolist (issue issues) (lookup issue))
      (if (not reads) (finish)
        (omacs-mr-git-read-places
         repo head (mapcar #'car reads)
         (lambda (result)
           (if (omacs-mr--error result) (funcall callback result)
             (cl-mapc (lambda (lookup value) (funcall (cdr lookup) value))
                      reads (plist-get result :places))
             (finish))))))))

(defun omacs-mr--entry-id (entry)
  (plist-get (plist-get entry :issue) :id))

(defun omacs-mr--entry-compare (order left right)
  (let* ((a (plist-get left :position)) (b (plist-get right :position))
         (path-a (plist-get a :new_path)) (path-b (plist-get b :new_path)))
    (cond ((or (not a) (not b)) (and a (not b)))
          ((equal path-a path-b) (< (plist-get a :new_line) (plist-get b :new_line)))
          (t (< (gethash path-a order most-positive-fixnum)
                (gethash path-b order most-positive-fixnum))))))

(defun omacs-mr--preview-sort (map entries)
  (let ((order (make-hash-table :test #'equal)))
    (cl-loop for file in (plist-get map :files) for index from 0 do
             (puthash (plist-get file :new-path) index order))
    (cl-stable-sort entries (apply-partially #'omacs-mr--entry-compare order))))

(defun omacs-mr--preview-comment (map entry)
  (let* ((issue (plist-get entry :issue))
         (position (plist-get entry :position))
         (start (point))
         (path (plist-get issue :path)))
    (insert (propertize
             (format "%s · %s · %s%s · %s\n"
                     (omacs-mr--place-name issue position) (plist-get issue :id) (plist-get issue :severity)
                     (if (plist-get issue :withdrawn) " · withdrawn" "")
                     (if position "on the diff"
                       (concat "general comment: " (omacs-mr--place-reason (plist-get entry :reason)))))
             'face 'font-lock-function-name-face))
    (cl-loop for line in (plist-get entry :context)
             for number from (or (plist-get entry :context-start) 1)
             for added = (eq 'added (plist-get (omacs-mr-git-line-location map path number) :kind))
             do (insert (propertize (format "%5d %s %s\n" number (if added "+" " ") line)
                                    'face (if added 'diff-added 'shadow))))
    (omacs-markdown-insert (plist-get entry :body))
    (insert "\n")
    (dolist (suggestion (plist-get entry :suggestions))
      (cond
       ((not position) (insert (propertize "Suggestion will be shown as code in this general comment.\n"
                                          'face 'warning)))
       ((not (plist-get suggestion :removed))
        (insert (propertize "Suggestion range is outside this file.\n" 'face 'warning)))
       (t
        (when (and (plist-get issue :comment-line-start)
                   (not (equal (list (plist-get issue :comment-path) (plist-get issue :comment-line-start)
                                     (plist-get issue :comment-line-end))
                               (list path (plist-get issue :line-start) (plist-get issue :line-end)))))
          (insert (propertize "Suggestion's issue changed its lines since this comment was stored.\n"
                             'face 'warning)))
        (dolist (line (split-string (plist-get suggestion :removed) "\n"))
          (insert (propertize (concat "- " line "\n") 'face 'diff-removed)))
        (dolist (line (split-string (plist-get suggestion :text) "\n"))
          (insert (propertize (concat "+ " line "\n") 'face 'diff-added))))))
    (insert "\n")
    (put-text-property start (point) 'omacs-mr-issue (plist-get issue :id))
    (put-text-property start (1+ start) 'omacs-mr-comment-start t)))

(defun omacs-mr--preview-draw (buffer map entries)
  (with-current-buffer buffer
    (let* ((inhibit-read-only t)
           (id (get-text-property (point) 'omacs-mr-issue))
           (skipped (cl-remove-if-not (lambda (entry) (plist-get entry :not-sent)) entries)))
      (erase-buffer)
      (dolist (entry entries)
        (unless (plist-get entry :not-sent) (omacs-mr--preview-comment map entry)))
      (when skipped
        (insert (propertize "Not sent\n" 'face 'font-lock-warning-face))
        (dolist (entry skipped)
          (let ((start (point)) (issue (plist-get entry :issue)))
            (insert (format "%s · %s%s · %s\n"
                            (plist-get issue :id) (omacs-mr--title (plist-get issue :title))
                            (if (plist-get issue :withdrawn) " · withdrawn" "")
                            (plist-get entry :not-sent)))
            (put-text-property start (point) 'omacs-mr-issue (plist-get issue :id))
            (put-text-property start (1+ start) 'omacs-mr-comment-start t))))
      (when (zerop (buffer-size)) (insert "No comments in this preview.\n"))
      (goto-char (or (and id (text-property-any (point-min) (point-max) 'omacs-mr-issue id))
                     (point-min)))
      (set-buffer-modified-p nil)
      (force-mode-line-update))))

(defun omacs-mr--preview-read-comment (issue)
  (let ((inhibit-read-only t)
        (state (plist-get issue :state)))
    (erase-buffer)
    (insert (format "%s is %s · comment is not sendable%s\n\n"
                    (plist-get issue :id) state
                    (if (plist-get issue :withdrawn) " · withdrawn" "")))
    (omacs-markdown-insert (plist-get issue :comment))
    (put-text-property (point-min) (point-max) 'omacs-mr-issue (plist-get issue :id))
    (goto-char (point-min))
    (set-buffer-modified-p nil)
    (force-mode-line-update)))

(defun omacs-mr--preview-remote (buffer preview generation)
  (let* ((review (omacs-mr--preview-review preview))
         (ref (omacs-mr--review-ref review))
         (pending nil) (known nil) (notice nil))
    (cl-labels ((active ()
                  (and (buffer-live-p buffer) (eq preview (buffer-local-value 'omacs-mr--preview buffer))
                       (= generation (omacs-mr--preview-generation preview))))
                (redraw ()
                  (when (active)
                    (setf (omacs-mr--preview-remote-note preview)
                          (string-join (delq nil (list notice pending)) " · "))
                    (with-current-buffer buffer (force-mode-line-update)))))
      (omacs-mr-gitlab-user
       (omacs-mr--review-repository review) (plist-get ref :host)
       (lambda (user)
         (when (active)
           (setf (omacs-mr--preview-account preview) (plist-get (plist-get user :data) :username))
           (redraw))))
      (omacs-mr--api
       review #'omacs-mr-gitlab-mr
       (lambda (result)
         (when (active)
           (omacs-mr--safely
            (lambda ()
              (when-let* ((data (plist-get result :data)))
                (omacs-mr--notice-mr review data)
                (omacs-mr--changed review))
              (setq notice (cond ((omacs-mr--closed review) (format "merge request %s" (omacs-mr--closed review)))
                                 ((omacs-mr--mr-changed-p review (omacs-mr--document review))
                                  "changed on GitLab · U updates")
                                 ((not (plist-get result :ok)) (omacs-mr--error result))))
              (redraw))))) t)
      (omacs-mr--api
       review #'omacs-mr-gitlab-draft-notes
       (lambda (result)
         (when (active)
           (setq known (mapcar (lambda (issue) (plist-get issue :draft-id))
                               (plist-get (omacs-mr--document review) :issues)))
           (let ((others (cl-remove-if (lambda (draft) (memq (plist-get draft :id) known))
                                       (plist-get result :data))))
             (setq pending
                   (cond ((not (plist-get result :ok)) (omacs-mr--error result))
                         (others
                          (format "%d other draft %s will stay pending: %s" (length others)
                                  (if (= (length others) 1) "note" "notes")
                                  (mapconcat (lambda (draft)
                                               (truncate-string-to-width
                                                (car (split-string (or (plist-get draft :note) "") "\n")) 65 nil nil "…"))
                                             others "; ")))))
             (redraw))))))))

(defun omacs-mr--change-counts (data)
  (cl-loop for issue in (plist-get data :issues)
           when (plist-get issue :changes)
           collect (cons (plist-get issue :id) (length (plist-get issue :changes)))))

(defun omacs-mr--changes-since-send (review data)
  (let ((sent (plist-get (omacs-mr--review-record review) :last-sent-changes)))
    (cl-count-if (lambda (pair) (not (equal pair (assoc (car pair) sent))))
                 (omacs-mr--change-counts data))))

(defun omacs-mr--preview-header ()
  (let* ((preview omacs-mr--preview)
         (review (omacs-mr--preview-review preview))
         (entries (omacs-mr--preview-entries preview))
         (count (cl-count-if (lambda (entry) (not (plist-get entry :not-sent))) entries))
         (changed (or (omacs-mr--preview-changed-count preview) 0)))
    (if-let* ((state (omacs-mr--preview-read-state preview)))
        (format "%s · comment is not sendable · RET issue · q close" state)
      (string-join
       (delq nil
             (list (format "Review of %s%s" (omacs-mr--ref-name (omacs-mr--review-ref review))
                           (if-let* ((account (omacs-mr--preview-account preview))) (concat " as " account) ""))
                   (format "%d comments" count)
                   (format "head %s" (omacs-mr--short-sha (plist-get (omacs-mr--preview-triple preview) :head)))
                   (and (> changed 0) (format "%d issues changed by the conversation since the last send" changed))
                   (omacs-mr--sending-status review)
                   (let ((note (omacs-mr--preview-remote-note preview)))
                     (and note (not (string-empty-p note)) note))
                   (and (> count 0) "C-c C-c send")
                   (if entries "e edit · s skip · q close" "q close")))
       " · "))))

(defun omacs-mr--preview-redraw (buffer &optional remote)
  (with-current-buffer buffer
    (let* ((preview omacs-mr--preview)
           (review (omacs-mr--preview-review preview))
           (data (omacs-mr--document review))
           (triple (omacs-mr--triple data))
           (issues (omacs-mr--scoped-issues preview data))
           (reading (and (omacs-mr--preview-single preview)
                         (car issues)
                         (not (eq (plist-get (car issues) :state) 'DRAFT))))
           (generation (1+ (or (omacs-mr--preview-generation preview) 0))))
      (setf (omacs-mr--preview-changed-count preview) (omacs-mr--changes-since-send review data)
            (omacs-mr--preview-generation preview) generation
            (omacs-mr--preview-triple preview) triple
            (omacs-mr--preview-read-state preview) (and reading (plist-get (car issues) :state)))
      (cond
       ((or reading (not issues))
        (setf (omacs-mr--preview-entries preview) nil
              (omacs-mr--preview-remote-note preview) nil)
        (setq-local omacs-mr--preview-stamp (omacs-mr--preview-fingerprint preview data))
        (if reading (omacs-mr--preview-read-comment (car issues))
          (omacs-mr--preview-draw buffer nil nil)))
       (t
        (when remote
          (setf (omacs-mr--preview-remote-note preview) "reading GitLab…")
          (omacs-mr--preview-remote buffer preview generation))
        (cl-labels ((active ()
                      (and (buffer-live-p buffer) (eq preview (buffer-local-value 'omacs-mr--preview buffer))
                           (= generation (omacs-mr--preview-generation preview))))
                    (drawn (map entries)
                      (when (active)
                        (if-let* ((reason (omacs-mr--error entries))) (omacs-mr--report reason)
                          (setf (omacs-mr--preview-entries preview) (omacs-mr--preview-sort map entries))
                          (with-current-buffer buffer
                            (setq-local omacs-mr--preview-stamp (omacs-mr--preview-fingerprint preview data)))
                          (omacs-mr--preview-draw buffer map (omacs-mr--preview-entries preview)))))
                    (mapped (map)
                      (when (active)
                        (if-let* ((reason (omacs-mr--error map))) (omacs-mr--report reason)
                          (omacs-mr--entries review map issues (apply-partially #'drawn map))))))
          (omacs-mr--with-map review triple #'mapped)))))))

(defun omacs-mr--redraw-previews (review)
  (dolist (buffer (buffer-list))
    (when-let* ((preview (buffer-local-value 'omacs-mr--preview buffer))
                ((eq (omacs-mr--preview-review preview) review)))
      (omacs-mr--preview-redraw buffer))))

(defun omacs-mr--preview-refresh ()
  "Draw the preview again and read the pending draft notes from GitLab."
  (interactive)
  (omacs-mr--preview-redraw (current-buffer) t))

(defun omacs-mr--preview-show (review scope single)
  (let* ((buffer (get-buffer-create
                  (format "*omacs-mr-%s: %s*" (if single "preview" "send") (omacs-mr--label review))))
         (preview (omacs-mr--make-preview :review review :scope scope :single single)))
    (with-current-buffer buffer
      (omacs-mr-preview-mode)
      (omacs-mr--attach review)
      (setq-local omacs-mr--preview preview)
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert "Reading comments…\n")))
    (if single
        (unless (omacs-display-auxiliary buffer) (user-error "No room for the comment preview"))
      (unless (omacs-mr--show-code (selected-window) buffer nil nil) (user-error "No code window for the preview")))
    (omacs-mr--preview-redraw buffer t)))

(defun omacs-mr--preview-one ()
  "Preview the issue's comment and where GitLab will place it."
  (interactive)
  (let* ((review (omacs-mr--current-review))
         (issue (omacs-mr--current-issue review)))
    (unless (plist-get issue :comment) (user-error "This issue has no comment"))
    (omacs-mr--preview-show review (plist-get issue :id) t)))

(defun omacs-mr--preview-all ()
  "Preview the DRAFT comments, all or those in the region."
  (interactive)
  (let* ((review (omacs-mr--current-review))
         (data (omacs-mr--document review))
         (scope (if (use-region-p)
                    (cons (copy-marker (region-beginning)) (copy-marker (region-end) t))
                  t)))
    (unless (omacs-mr--scoped-issues (omacs-mr--make-preview :scope scope) data)
      (user-error "No DRAFT issues in scope"))
    (omacs-mr--preview-show review scope nil)))

(defun omacs-mr--preview-issue ()
  (let* ((review (omacs-mr--current-review))
         (id (or (get-text-property (point) 'omacs-mr-issue) (user-error "No comment at point"))))
    (or (omacs-mr--issue-by-id (omacs-mr--document review) id)
        (user-error "The issue is gone · g redraws the preview"))))

(defun omacs-mr--preview-next ()
  "Go to the next comment."
  (interactive)
  (goto-char (or (and (< (point) (point-max))
                      (text-property-any (1+ (point)) (point-max) 'omacs-mr-comment-start t))
                 (point))))

(defun omacs-mr--preview-prev ()
  "Go to the previous comment."
  (interactive)
  (let ((start (point)) (position (point-min)) last)
    (while (and (< position start) (setq position (text-property-any position start 'omacs-mr-comment-start t)))
      (setq last position position (1+ position)))
    (when last (goto-char last))))

(defun omacs-mr--preview-return ()
  "Go to the comment's issue in the review document."
  (interactive)
  (let* ((review (omacs-mr--current-review))
         (begin (plist-get (omacs-mr--preview-issue) :begin))
         (document (omacs-mr--visit review)))
    (unless (get-buffer-window document)
      (omacs-mr--layout review (omacs-mr-agent-session (omacs-mr--review-ref review))))
    (select-window (get-buffer-window document))
    (goto-char begin)
    (org-fold-show-context)
    (org-fold-show-subtree)))

(defun omacs-mr--preview-edit ()
  "Edit the comment at point."
  (interactive)
  (omacs-mr--edit-issue (omacs-mr--current-review) (omacs-mr--preview-issue)))

(defun omacs-mr--preview-skip ()
  "Skip the comment's issue and take it out of the preview."
  (interactive)
  (let ((issue (omacs-mr--preview-issue)))
    (unless (eq (plist-get issue :state) 'DRAFT)
      (user-error "%s is not DRAFT" (plist-get issue :id)))
    (omacs-mr--skip-issue (omacs-mr--current-review) issue)
    (when (omacs-mr--preview-single omacs-mr--preview)
      (setf (omacs-mr--preview-scope omacs-mr--preview) nil)))
  (omacs-mr--preview-redraw (current-buffer)))

(defun omacs-mr--preview-close ()
  "Close the preview."
  (interactive)
  (if (omacs-mr--preview-single omacs-mr--preview) (omacs-close-auxiliary (current-buffer))
    (quit-window)))

(defvar-keymap omacs-mr-preview-mode-map
  :doc "Keys common to the one-comment and send previews."
  "n" #'omacs-mr--preview-next
  "p" #'omacs-mr--preview-prev
  "RET" #'omacs-mr--preview-return
  "e" #'omacs-mr--preview-edit
  "s" #'omacs-mr--preview-skip
  "g" #'omacs-mr--preview-refresh
  "C-c C-c" #'omacs-mr--send
  "C-c C-k" #'omacs-mr--cancel-send
  "q" #'omacs-mr--preview-close
  "C-c j" omacs-command-map
  "C-c l" omacs-command-map)

(define-derived-mode omacs-mr-preview-mode special-mode "Om MR Preview"
  "Preview the Markdown and exact placement of review comments."
  (setq-local header-line-format '(:eval (when omacs-mr--preview (concat " " (omacs-mr--preview-header))))))

;;; Sending and settling

(defun omacs-mr--pending-p (data)
  (cl-some (lambda (issue) (plist-get issue :draft-id)) (plist-get data :issues)))

(defun omacs-mr--entry-comment (entry)
  (let ((body (plist-get entry :body)) (position (plist-get entry :position)))
    (list :id (omacs-mr--entry-id entry) :body body :position position
          :line-code (plist-get entry :line-code) :digest (omacs-mr-gitlab-digest body position))))

(defun omacs-mr--send-still-matches (send data)
  (let* ((buffer (omacs-mr--sending-buffer send))
         (preview (omacs-mr--sending-preview send))
         (review (omacs-mr--preview-review preview)))
    (and (buffer-live-p buffer)
         (eq preview (buffer-local-value 'omacs-mr--preview buffer))
         (not (omacs-mr-doc-changed-p (omacs-mr--file review)))
         (equal (omacs-mr--sending-stamp send) (omacs-mr--preview-fingerprint preview data))
         (not (omacs-mr--round-in-flight-p review))
         (not (omacs-mr--review-updating review))
         (not (cl-some (lambda (id) (buffer-live-p (cdr (assoc id (omacs-mr--review-editors review)))))
                       (omacs-mr--sending-selected send))))))

(defun omacs-mr--records (review data callback)
  (let ((issues (plist-get data :issues)))
    (cl-labels ((finish (entries)
                  (if-let* ((reason (omacs-mr--error entries)))
                      (funcall callback (list :error reason))
                    (funcall
                     callback
                     (list :send-floor (plist-get data :send-floor)
                           :records
                           (cl-mapcar (lambda (issue entry)
                                        (list :id (plist-get issue :id) :note-id (plist-get issue :note-id)
                                              :draft-id (plist-get issue :draft-id)
                                              :draft-sum (plist-get issue :draft-sum)
                                              :draft-by (plist-get issue :draft-by)
                                              :body (plist-get entry :body) :position (plist-get entry :position)))
                                      issues entries))))))
      (if (not (cl-some (lambda (issue) (plist-get issue :comment)) issues)) (finish (make-list (length issues) nil))
        (omacs-mr--with-map
         review (omacs-mr--triple data)
         (lambda (map)
           (if (omacs-mr--error map) (finish map)
             (omacs-mr--entries review map issues #'finish))))))))

(defun omacs-mr--send-confirm (review send event)
  (let* ((continue (plist-get event :continue))
         (ids (omacs-mr--sending-selected send))
         (ref (omacs-mr--review-ref review))
         yes)
    (unwind-protect
        (omacs-mr--safely
         (lambda ()
           (when (yes-or-no-p (format "Send %d %s to %s as %s? " (length ids)
                                      (if (= 1 (length ids)) "comment" "comments")
                                      (omacs-mr--ref-name ref) (plist-get event :account)))
             (let ((lock (omacs-mr-doc-acquire-send-lock ref)))
               (setf (omacs-mr--sending-lock send) lock
                     (omacs-mr--sending-ids send) ids
                     (omacs-mr--sending-total send) (length ids))
               (setq yes t)
               (omacs-mr--changed review)))))
      (funcall continue yes))))

(defun omacs-mr--send-recheck (review send event)
  (let ((continue (plist-get event :continue)))
    (condition-case problem
        (let ((data (omacs-mr--document review)))
          (if (not (omacs-mr--send-still-matches send data)) (funcall continue nil)
            (omacs-mr--records
             review data
             (lambda (result)
               (condition-case problem
                   (if (and (not (omacs-mr--error result))
                            (omacs-mr--send-still-matches send (omacs-mr--document review)))
                       (progn
                         (setf (omacs-mr--sending-changes send) (omacs-mr--change-counts data))
                         (funcall continue result))
                     (funcall continue nil))
                 (error
                  (funcall continue nil)
                  (omacs-mr--report (error-message-string problem))))))))
      (error
       (funcall continue nil)
       (omacs-mr--report (error-message-string problem))))))

(defun omacs-mr--send-end (review send event)
  (let ((lock (omacs-mr--sending-lock send)))
    (unwind-protect
        (progn
          (when-let* ((mr (plist-get event :mr)))
            (omacs-mr--notice-mr review mr))
          (when-let* ((ids (nreverse (omacs-mr--sending-sent send))))
            (when (omacs-mr--sending-preview send)
              (omacs-mr--record review (list :last-sent-changes (omacs-mr--sending-changes send))))
            (omacs-mr-doc-append-history (omacs-mr--file review)
                                         (format "Sent comments: %s." (string-join ids ", ")) nil t)))
      (when lock (omacs-mr-doc-release-send-lock lock))
      (setf (omacs-mr--review-send review) nil)))
  (omacs-mr--changed review)
  (when-let* ((buffer (omacs-mr--sending-buffer send)) ((buffer-live-p buffer)))
    (omacs-mr--preview-redraw buffer t))
  (when-let* ((reason (plist-get event :message)))
    (omacs-mr--report (if-let* ((id (plist-get event :issue-id))) (format "%s: %s" id reason) reason)))
  (when (or (omacs-mr--sending-lock send) (eq 'finished (plist-get event :type)))
    (omacs-mr--threads review)))

(defun omacs-mr--send-event (review send event)
  (let* ((file (omacs-mr--file review))
         (id (plist-get event :issue-id))
         (type (plist-get event :type))
         (clear '(:draft-id nil :draft-sum nil :draft-by nil)))
    (condition-case problem
        (pcase type
          ('confirm (omacs-mr--send-confirm review send event))
          ('recheck (omacs-mr--send-recheck review send event))
          ('floor (omacs-mr-doc-set-properties file (list :send-floor (plist-get event :send-floor)) t))
          ('draft-created
           (omacs-mr-doc-set-issue-properties file id
                                             (cl-loop for key in '(:draft-id :draft-sum :draft-by)
                                                      append (list key (plist-get event key))) t))
          ('draft-cleared
           (when (equal (plist-get event :draft-id)
                        (plist-get (omacs-mr--issue-by-id (omacs-mr--document review t) id) :draft-id))
             (omacs-mr-doc-set-issue-properties file id clear t)))
          ('placed-no (omacs-mr-doc-set-issue-properties file id '(:placed no) t))
          ('unconfirmed (omacs-mr-doc-set-issue-properties file id (append clear '(:unconfirmed t)) t))
          ('sent
           (omacs-mr-doc-mark-sent file id
                                   (cl-loop for key in '(:note-id :discussion-id :sent-at :sent-by)
                                            append (list key (plist-get event key)))
                                   (plist-get event :thread) t)
           (push id (omacs-mr--sending-sent send)))
          ('progress
           (setf (omacs-mr--sending-done send) (plist-get event :done)
                 (omacs-mr--sending-total send) (plist-get event :total))
           (force-mode-line-update t))
          ('leftover
           (let ((draft (plist-get event :draft)) yes)
             (unwind-protect
                 (setq yes
                       (y-or-n-p (format "Delete draft note %d from an earlier attempt (%s)? "
                                         (plist-get draft :id)
                                         (truncate-string-to-width
                                          (omacs-mr--title (plist-get draft :note)) 60 nil nil "…"))))
               (funcall (plist-get event :continue) yes))))
          ((or 'failed 'finished) (omacs-mr--send-end review send event)))
      ;; A failed durable write must never let the leaf advance to publishing.
      (error
       (when-let* ((lock (omacs-mr--sending-lock send)))
         (omacs-mr-doc-release-send-lock lock))
       (setf (omacs-mr--review-send review) nil)
       (signal (car problem) (cdr problem))))
    (when (memq type '(draft-created draft-cleared placed-no unconfirmed sent))
      (omacs-mr--changed review))))

(defun omacs-mr--send ()
  "Send the comments the preview shows to GitLab, after a question."
  (interactive)
  (let* ((preview omacs-mr--preview)
         (review (omacs-mr--current-review))
         (ref (omacs-mr--review-ref review))
         (data (omacs-mr--document review))
         (entries (cl-remove-if (lambda (entry) (plist-get entry :not-sent)) (omacs-mr--preview-entries preview)))
         (ids (mapcar #'omacs-mr--entry-id entries)))
    (when-let* ((state (omacs-mr--preview-read-state preview)))
      (user-error "This comment is %s and cannot be sent" state))
    (omacs-mr--editable review)
    (when (omacs-mr--round-in-flight-p review) (user-error "A review round is running"))
    (when (omacs-mr--review-send review) (user-error "A send is already running"))
    (unless (equal omacs-mr--preview-stamp (omacs-mr--preview-fingerprint preview data))
      (omacs-mr--preview-refresh)
      (user-error "The preview changed; review it before sending"))
    (when (omacs-mr--mr-changed-p review data)
      (user-error "Merge request changed on GitLab; U comes first"))
    (unless entries (user-error "No comments to send"))
    (dolist (entry entries)
      (let* ((id (omacs-mr--entry-id entry))
             (issue (omacs-mr--issue-by-id data id)))
        (unless (eq (plist-get issue :state) 'DRAFT)
          (user-error "%s is not DRAFT" id))
        (when (buffer-live-p (cdr (assoc id (omacs-mr--review-editors review))))
          (user-error "Close the editor of %s first" id))))
    (let ((send (omacs-mr--make-sending :preview preview :buffer (current-buffer)
                                       :stamp omacs-mr--preview-stamp :selected ids)))
      (setf (omacs-mr--review-send review) send
            (omacs-mr--sending-handle send)
            (omacs-mr-gitlab-send (omacs-mr--review-repository review) ref (omacs-mr--preview-triple preview)
                                  (mapcar #'omacs-mr--entry-comment entries)
                                  (apply-partially #'omacs-mr--send-event review send))))))

(defun omacs-mr--cancel-send ()
  "Stop the running send before it publishes."
  (interactive)
  (let* ((review (omacs-mr--current-review))
         (send (omacs-mr--review-send review)))
    (unless send (user-error "No send is running"))
    (unless (and (omacs-mr--sending-handle send)
                 (omacs-mr-gitlab-cancel (omacs-mr--sending-handle send)))
      (user-error "The send cannot be stopped after publication starts"))))

(defun omacs-mr--settle (review data)
  (when (and (not (omacs-mr--review-send review))
             (not (omacs-mr--round-in-flight-p review))
             (or (omacs-mr--pending-p data)
                 (cl-some (lambda (issue) (plist-get issue :comment)) (plist-get data :issues))))
    (let* ((ref (omacs-mr--review-ref review))
           (lock (omacs-mr-doc-acquire-send-lock ref))
           (send (omacs-mr--make-sending :lock lock
                                         :ids (cl-loop for issue in (plist-get data :issues)
                                                       when (or (plist-get issue :draft-id)
                                                                (eq 'DRAFT (plist-get issue :state)))
                                                       collect (plist-get issue :id)))))
      (setf (omacs-mr--review-send review) send)
      (omacs-mr--records
       review data
       (lambda (records)
         (if-let* ((reason (omacs-mr--error records)))
             (omacs-mr--send-end review send (list :type 'failed :message reason))
           (omacs-mr-gitlab-settle (omacs-mr--review-repository review) ref
                                   (plist-get records :records) (plist-get records :send-floor)
                                   (apply-partially #'omacs-mr--send-event review send))))))))

;;; Refresh, review rounds and bringing the worktree up to date

(defun omacs-mr--refresh ()
  "Read the file, the merge request and its threads again, and restore the windows."
  (interactive)
  (let* ((review (omacs-mr--current-review))
         (ref (omacs-mr--review-ref review))
         (data (omacs-mr--document review t)))
    (omacs-mr--changed review)
    (if (or (not (omacs-mr--review-repository review)) (not (plist-get data :head))
            (and (omacs-mr--review-readonly review) (not (omacs-mr--closed review)))
            (omacs-mr--review-blocker review))
        (omacs-mr--open ref)
      (omacs-mr--display review 'open (lambda () (omacs-mr--layout review (omacs-mr-agent-session ref))))
      (omacs-mr--worktree review #'ignore)
      (omacs-mr--api
       review #'omacs-mr-gitlab-mr
       (lambda (result)
         (omacs-mr--safely
          (lambda ()
            (if-let* ((mr (plist-get result :data)))
                (progn
                  (omacs-mr--notice-mr review mr)
                  (omacs-mr--write-metadata review mr)
                  (omacs-mr--changed review)
                  (omacs-mr--threads review)
                  (omacs-mr--settle review (omacs-mr--document review t)))
              (omacs-mr--report (omacs-mr--error result))))))
       t))))

(defun omacs-mr--round-in-flight-p (review)
  (or (omacs-mr--review-round-starting review)
      (omacs-mr-agent-round (omacs-mr--review-ref review))))

(defun omacs-mr--submodule-paths (result)
  (when (zerop (plist-get result :status))
    (delete-dups
     (cl-loop for row in (split-string (plist-get result :stdout) "\0" t)
              when (string-match "\\`160000 [0-9a-f]+ [0-3]\t\\(.+\\)\\'" row)
              collect (match-string 1 row)))))

(defun omacs-mr--round ()
  "Start a review round: the first one, or another after changes."
  (interactive)
  (let* ((review (omacs-mr--current-review))
         (ref (omacs-mr--review-ref review))
         (data (omacs-mr--document review))
         (frame (selected-frame)))
    (omacs-mr--editable review)
    (when (omacs-mr--round-in-flight-p review) (user-error "A review round is running"))
    (when (or (omacs-mr--review-send review) (omacs-mr--pending-p data))
      (user-error "A send runs or is unsettled · g settles it"))
    (when-let* ((blocker (omacs-mr--review-blocker review))) (user-error "%s" blocker))
    (unless (or (omacs-mr-agent-session ref) (omacs-mr--review-ended review))
      (user-error "No review session"))
    (setf (omacs-mr--review-round-starting review) t)
    (cl-labels ((fail (reason)
                  (setf (omacs-mr--review-round-starting review) nil)
                  (omacs-mr--report reason))
                (protect (function)
                  (condition-case problem (funcall function)
                    (quit (fail "Review cancelled"))
                    (error (fail (error-message-string problem)))))
                (start (mr map threads modules)
                  (protect
                   (lambda ()
                     (let ((latest (omacs-mr--document review)))
                       (omacs-mr--editable review)
                       (unless (equal (omacs-mr--triple latest) (omacs-mr--triple data))
                         (user-error "The review changed; start the round again"))
                       (when (or (omacs-mr--review-send review) (omacs-mr--pending-p latest))
                         (user-error "A send runs or is unsettled · g settles it")))
                     (when (and (plist-get data :round)
                                (equal (plist-get (plist-get data :summary) :head) (plist-get data :head))
                                (not (yes-or-no-p "The head did not move. Run another paid review round? ")))
                       (user-error "Review cancelled"))
                     (unless (omacs-mr-agent-session ref)
                       (let ((session (omacs-mr-agent-start ref (omacs-mr--path review) (omacs-mr--label review))))
                         (setf (omacs-mr--review-ended review) nil)
                         (when (frame-live-p frame)
                           (with-selected-frame frame (omacs-mr--layout review session)))))
                     (setf (omacs-mr--review-round-starting review) nil)
                     (omacs-mr-agent-review ref
                                            (list :repository (omacs-mr--review-repository review)
                                                  :worktree (omacs-mr--path review) :branch (omacs-mr--branch review)
                                                  :merge-request mr :threads threads :position-map map
                                                  :submodules (omacs-mr--submodule-paths modules)
                                                  :binary-files
                                                  (cl-loop for file in (plist-get map :files)
                                                           when (plist-get file :binary)
                                                           collect (plist-get file :new-path)))))))
                (mapped (mr map)
                  (if-let* ((reason (omacs-mr--error map))) (fail reason)
                    (if (string-empty-p (plist-get map :diff)) (fail "There is nothing to review")
                      (omacs-mr--threads
                       review (lambda (threads)
                                (if (omacs-mr--error threads) (fail (omacs-mr--error threads))
                                  (omacs-mr-git-run
                                   (omacs-mr--path review) '("ls-files" "--stage" "-z")
                                   (apply-partially #'start mr map threads))))))))
                (read-mr (result)
                  (protect
                   (lambda ()
                     (unless (plist-get result :ok) (user-error "%s" (omacs-mr--error result)))
                     (let ((mr (plist-get result :data)))
                       (omacs-mr--notice-mr review mr)
                       (omacs-mr--changed review)
                       (when (omacs-mr--closed review) (user-error "Merge request %s" (omacs-mr--closed review)))
                       (omacs-mr--with-map review (omacs-mr--triple data) (apply-partially #'mapped mr)))))))
      (omacs-mr--worktree
       review
       (lambda (_state)
         (if-let* ((reason (omacs-mr--worktree-reason review data))) (fail reason)
           (omacs-mr--api review #'omacs-mr-gitlab-mr #'read-mr t)))))))

(defun omacs-mr--worktree-buffers (review &optional modified)
  (let ((path (omacs-mr--path review)))
    (when path
      (cl-loop for buffer in (buffer-list)
               for file = (buffer-file-name buffer)
               when (and file (not (file-remote-p file))
                         (or (not modified) (buffer-modified-p buffer))
                         (or (file-in-directory-p file path)
                             (string-prefix-p (file-name-as-directory path) (expand-file-name file))))
               collect buffer))))

(defun omacs-mr--update-check (review &optional plan)
  (when (omacs-mr--round-in-flight-p review) (user-error "A review round is running"))
  (when (omacs-mr--review-send review) (user-error "A send is running"))
  (when-let* ((blocker (omacs-mr--review-blocker review))) (user-error "%s" blocker))
  (when (or (memq (plist-get plan :action) '(switch-back fast-forward move))
            (memq (plist-get plan :next) '(fast-forward move)))
    (when-let* ((session (omacs-mr-agent-session (omacs-mr--review-ref review)))
                ((omacs-session--working-p session)))
      (user-error "The review session is at work"))
    (when-let* ((buffers (omacs-mr--worktree-buffers review t)))
      (user-error "Unsaved worktree files: %s" (mapconcat #'buffer-file-name buffers ", "))))
  (when (omacs-mr-doc-changed-p (omacs-mr--file review))
    (user-error "The review document changed on disk · g reads it again")))

(defun omacs-mr--update-reason (plan)
  (string-join (delq nil (list (or (omacs-mr--error plan) (plist-get plan :reason))
                              (when-let* ((files (plist-get plan :files))) (string-join files ", "))
                              (when-let* ((commits (plist-get plan :commits))) (string-join commits ", "))))
               ": "))

(defun omacs-mr--carry (data function map)
  (cl-loop for issue in (plist-get data :issues)
           for old = (omacs-mr--place issue)
           for place = (and old (not (memq (plist-get issue :placed) '(no moved)))
                            (funcall function (plist-get old :path)
                                     (plist-get old :line-start) (plist-get old :line-end)))
           when old
           collect
           (cons (plist-get issue :id)
                 (cond ((eq place 'moved)
                        (append old (list :placed 'moved :code (plist-get issue :code))))
                       (place
                        (let ((code (omacs-mr-git-range-hunks map (plist-get place :path)
                                                             (plist-get place :line-start)
                                                             (plist-get place :line-end))))
                          (append place (list :placed nil :code (unless (string-empty-p code) code)))))
                       (t (append old (list :placed (plist-get issue :placed)
                                            :code (plist-get issue :code))))))))

(defun omacs-mr--update-document (review original mr map carry)
  (let* ((file (omacs-mr--file review))
         (data (omacs-mr--document review t))
         (triple (plist-get mr :triple))
         (old (plist-get data :head))
         (head (plist-get triple :head)))
    (unless (equal old (plist-get original :head))
      (user-error "The document's head changed during the update · g reads it again"))
    (unless (equal (omacs-mr--triple data) triple)
      (omacs-mr-doc-update-head file triple (when carry (omacs-mr--carry data carry map))
                                 (format "Updated from ~%s~ to ~%s~." (or old "uncomputed") head) t)
      (when old
        (omacs-mr--record review (list :known-heads (cl-adjoin old (plist-get (omacs-mr--review-record review)
                                                                             :known-heads) :test #'equal)))))
    (omacs-mr--write-metadata review mr (omacs-mr--map-stats map))
    (setf (omacs-mr--review-notice review)
          (unless (equal (omacs-mr--triple original) triple)
            (format "updated to %s · r reviews again" (omacs-mr--short-sha head)))
          (omacs-mr--review-readonly review) nil
          (omacs-mr--review-updating review) nil)
    (omacs-mr--changed review)
    (omacs-mr--threads review)))

(defun omacs-mr--update ()
  "Bring the worktree to the head of the merge request."
  (interactive)
  (let* ((review (omacs-mr--current-review))
         (ref (omacs-mr--review-ref review))
         (data (omacs-mr--document review))
         (old (plist-get data :head))
         (frame (selected-frame)))
    (when (omacs-mr--closed review) (user-error "Merge request %s" (omacs-mr--closed review)))
    (when (omacs-mr--review-updating review) (user-error "The worktree is being updated"))
    (unless (omacs-mr--review-remote review) (user-error "Open the review first · g"))
    (omacs-mr--update-check review)
    (setf (omacs-mr--review-updating review) t)
    (cl-labels
        ((fail (reason)
           (setf (omacs-mr--review-updating review) nil)
           (omacs-mr--report reason))
         (protect (function)
           (condition-case problem (funcall function)
             (quit (fail "Update cancelled"))
             (error (fail (error-message-string problem)))))
         (verified (mr map carry restart result)
           (protect
            (lambda ()
              (when-let* ((reason (omacs-mr--error result))) (user-error "%s" reason))
              (let ((record (or (plist-get result :record) result)))
                (omacs-mr--record review
                                  (cl-loop for key in '(:repository :path :branch :commit :created :fallback)
                                           append (list key (plist-get record key))))
                (omacs-mr--note-worktree
                 review (or (plist-get result :state)
                            (list :branch (plist-get record :branch) :commit (plist-get record :commit)))))
              (omacs-mr--update-document review data mr map carry)
              (when restart
                (let ((session (omacs-mr-agent-start ref (omacs-mr--path review) (omacs-mr--label review))))
                  (setf (omacs-mr--review-ended review) nil)
                  (when (and (frame-live-p frame)
                             (get-buffer-window (omacs-mr--review-document review) frame))
                    (with-selected-frame frame (omacs-mr--layout review session)))))
              (when (eq 'nothing (plist-get result :action))
                (omacs-mr--report "The merge request did not move")))))
         (execute (mr plan map carry)
           (protect
            (lambda ()
              (omacs-mr--update-check review plan)
              (let ((recreate (or (not plan) (eq 'recreate (plist-get plan :action)))))
                (cl-labels ((perform (&rest _)
                              (protect
                               (lambda ()
                                 (omacs-mr--update-check review plan)
                                 (if plan
                                     (omacs-mr-git-execute-update
                                      plan (apply-partially #'verified mr map carry recreate))
                                   (omacs-mr-git-create-worktree
                                    (omacs-mr--review-repository review) (omacs-mr--review-remote review)
                                    ref (plist-get mr :source-branch) (omacs-mr--same-project mr)
                                    (plist-get mr :head) (omacs-mr--review-record review)
                                    (apply-partially #'verified mr map carry t)))))))
                  (if recreate (omacs-mr-agent-stop ref #'perform) (perform)))))))
         (ready (mr plan)
           (protect
            (lambda ()
              (when (or (omacs-mr--error plan) (eq (plist-get plan :action) 'refused))
                (user-error "%s" (omacs-mr--update-reason plan)))
              (omacs-mr--update-check review plan)
              (when (and (memq 'move (list (plist-get plan :action) (plist-get plan :next)))
                         (not (y-or-n-p (format "MR history was rewritten. Move %s from %s to %s? "
                                                (omacs-mr--branch review) (omacs-mr--short-sha (plist-get plan :from))
                                                (omacs-mr--short-sha (plist-get plan :to))))))
                (user-error "Update cancelled"))
              (cl-labels ((with-map (map)
                            (if (omacs-mr--error map) (fail (omacs-mr--error map))
                              (if (and old (not (equal old (plist-get mr :head))))
                                  (omacs-mr-git-carry-function
                                   (omacs-mr--review-repository review) old (plist-get mr :head)
                                   (lambda (carry)
                                     (if (functionp carry) (execute mr plan map carry)
                                       (fail (omacs-mr--error carry)))))
                                (execute mr plan map nil))))
                          (approved (reason)
                            (if reason (fail reason)
                              (omacs-mr--with-map review (plist-get mr :triple) #'with-map))))
                (if (or (not plan) (memq (plist-get plan :action) '(recreate switch-back move fast-forward)))
                    (omacs-mr--confirm-worktree review mr "Update the worktree" #'approved)
                  (approved nil))))))
         (plan-update (mr)
           (if (not (omacs-mr--branch review)) (ready mr nil)
             (let ((record (omacs-mr--review-record review)) (head (plist-get mr :head)))
               (omacs-mr-git-plan-update
                record old head nil
                (lambda (plan)
                  (if (or (memq 'move (list (plist-get plan :action) (plist-get plan :next)))
                          (and (eq (plist-get plan :action) 'refused)
                               (equal (plist-get plan :reason) "The review branch has commits of its own")))
                      (omacs-mr--api
                       review #'omacs-mr-gitlab-versions
                       (lambda (versions)
                         (if (not (plist-get versions :ok)) (fail (omacs-mr--error versions))
                           (omacs-mr-git-plan-update
                            record old head (plist-get versions :data) (apply-partially #'ready mr)))))
                    (ready mr plan)))))))
         (fetched (result)
           (if-let* ((reason (omacs-mr--error result))) (fail reason)
             (plan-update (omacs-mr--review-mr review))))
         (read-mr (result)
           (protect
            (lambda ()
              (when-let* ((mr (plist-get result :data)))
                (omacs-mr--notice-mr review mr)
                (omacs-mr--changed review))
              (when (omacs-mr--closed review) (user-error "Merge request %s" (omacs-mr--closed review)))
              (unless (plist-get result :ok) (user-error "%s" (omacs-mr--error result)))
              (omacs-mr--fetch review (omacs-mr--review-mr review) t #'fetched)))))
      (omacs-mr--worktree
       review (lambda (_state) (omacs-mr--api review #'omacs-mr-gitlab-mr #'read-mr))))))

;;; Leaving and removing a worktree

(defun omacs-mr--leave ()
  "Leave the review; its session keeps running."
  (interactive)
  (omacs-mr--display (omacs-mr--current-review) 'leave))

(defun omacs-mr--removal-question (path look)
  (let ((reflog (length (plist-get look :reflog-only))))
    (format "Remove the worktree %s?%s%s "
            (abbreviate-file-name path)
            (mapconcat
             (lambda (pair)
               (when-let* ((files (plist-get look (car pair))))
                 (format " %s: %s." (cdr pair) (string-join files ", "))))
             '((:untracked . "Not tracked there") (:ignored . "Ignored there")
               (:submodules . "Initialised submodules") (:nested . "Nested repositories"))
             "")
            (if (> reflog 0) (format " %d reflog-only commits." reflog) ""))))

(defun omacs-mr--remove (review &optional inventory)
  (let ((record (omacs-mr--review-record review))
        (path (omacs-mr--path review))
        (ref (omacs-mr--review-ref review)))
    (when (and path (omacs-mr--branch review))
      (cl-labels ((complete (result)
                    (let ((reason (omacs-mr--error result)))
                      (when (plist-get result :removed)
                        (let ((buffers (omacs-mr--worktree-buffers review)))
                          (dolist (buffer buffers)
                            (unless (buffer-modified-p buffer) (kill-buffer buffer))))
                        (omacs-mr--record review nil '(:branch :commit :created :fallback))
                        (omacs-mr--note-worktree review '(:missing t))
                        (setf (omacs-mr--review-notice review) nil)
                        (omacs-mr--changed review)
                        (unless (plist-get result :branch-deleted)
                          (omacs-mr--message "Removed the worktree; kept branch %s" (plist-get result :branch))))
                      (if-let* ((changed (plist-get result :changed))) (inspect changed)
                        (when reason (omacs-mr--report reason)))))
                  (inspect (look)
                    (omacs-mr--safely
                     (lambda ()
                       (let ((state (plist-get look :state)) (buffers (omacs-mr--worktree-buffers review t)))
                         (cond
                          ((omacs-mr--error look) (omacs-mr--report (omacs-mr--error look)))
                          ((plist-get state :missing) (omacs-mr--report "Worktree is already missing"))
                          ((plist-get look :tracked)
                           (omacs-mr--message "Kept the worktree: tracked files changed: %s"
                                              (string-join (plist-get look :tracked) ", ")))
                          (buffers (omacs-mr--message "Kept the worktree: unsaved files: %s"
                                                     (mapconcat #'buffer-file-name buffers ", ")))
                          ((plist-get look :unreferenced)
                           (omacs-mr--message "Kept the worktree: unreferenced commits: %s"
                                              (string-join (plist-get look :unreferenced) ", ")))
                          ((not (equal (plist-get state :branch) (omacs-mr--branch review)))
                           (omacs-mr--message "Kept the worktree: on %s" (or (plist-get state :branch) "detached HEAD")))
                          ((yes-or-no-p (omacs-mr--removal-question path look))
                           (if-let* ((unsaved (omacs-mr--worktree-buffers review t)))
                               (omacs-mr--message "Kept the worktree: unsaved files: %s"
                                                  (mapconcat #'buffer-file-name unsaved ", "))
                             (omacs-mr-git-remove-worktree record ref
                                                           (plist-get (omacs-mr--document review) :head)
                                                           look #'complete)))))))))
        (if inventory (inspect inventory) (omacs-mr-git-look-removal record #'inspect))))))

(defun omacs-mr--end ()
  "End the review."
  (interactive)
  (let* ((review (omacs-mr--current-review))
         (ref (omacs-mr--review-ref review))
         (session (omacs-mr-agent-session ref))
         (frame (selected-frame)))
    (when (or (omacs-mr--review-send review) (omacs-mr--review-updating review))
      (user-error "Wait for the send or update before ending the review"))
    (when (or (not (and session (omacs-session--working-p session)))
              (yes-or-no-p "The review session is at work. Stop it and end the review? "))
      (omacs-mr-agent-stop
       ref
       (lambda (&rest _)
         (omacs-mr--safely
          (lambda ()
            (when (frame-live-p frame)
              (with-selected-frame frame (omacs-mr--display review 'end)))
            (unless (omacs-mr--review-blocker review) (omacs-mr--remove review)))))))))

;;; Doctor

(defun omacs-mr--doctor-git ()
  (let ((default-directory temporary-file-directory)
        (requirement "git 2.42 or newer is required for cat-file -Z and worktree list -z"))
    (if-let* ((program (executable-find "git")))
        (with-temp-buffer
          (let* ((status (call-process program nil t nil "--version"))
                 (output (string-trim (buffer-string)))
                 (version (and (eq status 0)
                               (string-match "\\`git version \\([0-9]+\\(?:\\.[0-9]+\\)+\\)" output)
                               (match-string 1 output))))
            (if (and version (not (version< version "2.42")))
                (cons 'ok output)
              (cons 'error (format "%s (%s)" requirement
                                   (if version output "could not read git --version"))))))
      (cons 'error (concat "git not found · " requirement)))))

(defun omacs-mr--doctor-glab (program)
  (let ((default-directory temporary-file-directory))
    (with-temp-buffer
      (let ((status (call-process program nil t nil "--version")))
        (cons (if (eq status 0) 'ok 'error)
              (format "glab: %s" (string-trim (buffer-string))))))))

(defun omacs-mr--doctor-api-flags (program)
  (let ((default-directory temporary-file-directory))
    (with-temp-buffer
      (let* ((status (call-process program nil t nil "api" "--help"))
             (help (buffer-string))
             (missing (cl-remove-if (lambda (flag) (string-search flag help))
                                    '("--include" "--method" "--paginate" "--input" "--header"))))
        (cond ((not (eq status 0)) (cons 'error (format "glab api --help: %s" (string-trim help))))
              (missing (cons 'warn (format "glab api is missing %s" (string-join missing ", "))))
              (t '(ok . "glab api has the required flags")))))))

(defun omacs-mr--doctor-version (host result)
  (let ((version (plist-get (plist-get result :data) :version)))
    (cond
     (version
      (let ((parsed (and (string-match "\\`[0-9]+\\(?:\\.[0-9]+\\)+" version) (match-string 0 version))))
        (cons (if (and parsed (version< parsed "16.3")) 'warn 'ok)
              (format "%s: GitLab %s%s" host version
                      (if (and parsed (version< parsed "16.3")) " (16.3 or newer recommended)" "")))))
     ((memq (plist-get result :status) '(401 403))
      (cons 'warn (format "Not logged in to %s · glab auth login" host)))
     (t (cons 'warn (format "%s: %s" host (omacs-mr--error result)))))))

(defun omacs-mr--syncthing-folders ()
  (let ((candidates (delete-dups
                     (delq nil (list (getenv "STCONFDIR") (getenv "STHOMEDIR")
                                     (expand-file-name "syncthing" (or (getenv "XDG_STATE_HOME") "~/.local/state"))
                                     (expand-file-name "syncthing" (or (getenv "XDG_CONFIG_HOME") "~/.config")))))))
    (cl-loop for candidate in candidates
             for config = (expand-file-name "config.xml" candidate)
             when (file-readable-p config)
             append (condition-case nil
                        (with-temp-buffer
                          (insert-file-contents config)
                          (let ((tree (car (xml-parse-region (point-min) (point-max)))))
                            (delq nil (mapcar (lambda (folder) (xml-get-attribute folder 'path))
                                             (xml-get-children tree 'folder)))))
                      (error nil)))))

(defun omacs-mr--doctor-local ()
  (let* ((folders (omacs-mr--syncthing-folders))
         (agent (expand-file-name (format "agents/%s.md" omacs-mr-agent)
                                  (or (getenv "PI_CODING_AGENT_DIR") "~/.omp/agent/"))))
    (append
     (cl-loop for root in omacs-mr-repository-roots
              for shared = (and (file-directory-p root)
                                (cl-find-if (lambda (folder)
                                              (or (file-equal-p root folder)
                                                  (file-in-directory-p root folder)))
                                            folders))
              collect (cond (shared (cons 'warn (format "Repository root %s is shared by Syncthing (%s)"
                                                       root shared)))
                            ((file-directory-p root) (cons 'ok (format "Repository root exists: %s" root)))
                            (t (cons 'warn (format "Repository root does not exist: %s" root)))))
     (list (cons (if (file-readable-p agent) 'ok 'warn)
                 (format "Reviewer definition %s: %s" (if (file-readable-p agent) "found" "not found") agent)))
     (cl-loop for file in (org-agenda-files t)
              when (file-in-directory-p file (omacs-mr-doc-directory))
              collect (cons 'warn (format "Review is read by the Org agenda: %s" file))))))

(defun omacs-mr--doctor-repositories (scan guard finish)
  (if-let* ((reason (omacs-mr--error scan))) (funcall finish (list (cons 'error reason)))
    (let ((repositories (plist-get scan :repositories))
          (resolved (make-hash-table :test #'equal))
          (count 0) diagnostics)
      (omacs-mr--parallel
       repositories
       (lambda (repo done)
         (let ((directory (plist-get repo :directory)))
           (omacs-mr-gitlab-project
            directory
            (funcall
             guard
             (lambda (result)
               (let* ((project (plist-get result :data))
                      (parsed (omacs-mr-git-parse-remote (or (plist-get project :web-url) "")))
                      (match (and parsed (omacs-mr--match-remote repo parsed))))
                 (if (not (plist-get match :remote))
                     (push (cons 'warn (format "%s: %s" directory
                                              (or (omacs-mr--error result)
                                                  (and parsed (omacs-mr--remote-reason parsed match))
                                                  "glab did not resolve a project"))) diagnostics)
                   (cl-incf count)
                   (push directory (gethash parsed resolved))))
               (funcall done))))))
       (lambda ()
         (maphash (lambda (project copies)
                    (when (cdr copies)
                      (let ((ordered (sort copies #'string<)))
                        (push (cons 'info (format "%s: using %s; also cloned in %s"
                                                  (plist-get project :project) (car ordered)
                                                  (string-join (cdr ordered) ", "))) diagnostics))))
                  resolved)
         (funcall finish (cons (cons 'info (format "%d repositories scanned, %d on configured hosts, %d resolved by glab"
                                                 (plist-get scan :total) (length repositories) count))
                               diagnostics)))))))

;;;###autoload
(defun omacs-mr-doctor ()
  "Return GitLab review findings as (LEVEL . MESSAGE) pairs, or display them."
  (interactive)
  (let* ((program (executable-find omacs-mr-glab-program))
         (findings (omacs-mr--doctor-local))
         done deadline)
    (push (omacs-mr--doctor-git) findings)
    (if (not program) (push '(error . "glab not found") findings)
      (push (omacs-mr--doctor-glab program) findings)
      (push (omacs-mr--doctor-api-flags program) findings)
      (cl-labels ((allow (count)
                    ;; Each phase gets a request timeout per wave of jobs.
                    (setq deadline (+ (float-time)
                                      (* omacs-mr-request-timeout
                                         (max 1 (ceiling count (max 1 omacs-mr-max-parallel)))))))
                  (guard (function)
                    (lambda (&rest arguments)
                      (unless done
                        (condition-case problem
                            (apply function arguments)
                          ((error quit)
                           (push (cons 'error (error-message-string problem)) findings)
                           (setq done t))))))
                  (finish (rows)
                    (setq findings (nconc (nreverse findings) rows) done t))
                  (scanned (scan)
                    (allow (length (plist-get scan :repositories)))
                    (omacs-mr--doctor-repositories scan #'guard #'finish))
                  (check-host (host next)
                    (omacs-mr-gitlab-version
                     nil host
                     (guard (lambda (result)
                              (push (omacs-mr--doctor-version host result) findings)
                              (funcall next)))))
                  (check-repositories ()
                    (allow 1)
                    (omacs-mr--scan (guard #'scanned))))
        (allow (length omacs-mr-hosts))
        (unwind-protect
            (progn
              (funcall (guard #'omacs-mr--parallel) omacs-mr-hosts #'check-host #'check-repositories)
              (while (and (not done) (< (float-time) deadline))
                (accept-process-output nil (max 0 (min 0.05 (- deadline (float-time))))))
              (unless done (push '(error . "Review doctor checks timed out") findings)))
          (setq done t))))
    (when (called-interactively-p 'interactive)
      (with-help-window "*omacs-mr doctor*"
        (dolist (finding findings)
          (princ (format "%s: %s\n" (car finding) (cdr finding))))))
    findings))

(add-hook 'omacs-mr-agent-change-functions #'omacs-mr--agent-changed)
(setq omacs-mr-agent-issue-busy-function #'omacs-mr--issue-busy
      omacs-mr-agent-open-function #'omacs-mr--open
      omacs-mr-doc-follow-function #'omacs-mr--follow-location)

(provide 'omacs-mr)
;;; omacs-mr.el ends here
