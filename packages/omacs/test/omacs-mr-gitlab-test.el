;;; omacs-mr-gitlab-test.el --- GitLab API and send recovery tests  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Antoine Tremblay
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(require 'ert)
(require 'omacs-mr-gitlab)

(defconst omacs-mr-gitlab-test--directory
  (file-name-directory (or load-file-name buffer-file-name)))

(defconst omacs-mr-gitlab-test--capture
  (with-temp-buffer
    (insert-file-contents (expand-file-name "fixtures/mr-gitlab-captures.json"
                                            omacs-mr-gitlab-test--directory))
    (json-parse-buffer :object-type 'plist :null-object nil :false-object :false)))

(defconst omacs-mr-gitlab-test--ref '(:host "example.test:8080" :project "acme/sub/backend" :iid 1))
(defconst omacs-mr-gitlab-test--root "projects/:fullpath/merge_requests/1")
(defconst omacs-mr-gitlab-test--list-path
  "projects/:fullpath/merge_requests?scope=all&state=opened&order_by=updated_at&sort=desc&per_page=100")
(defconst omacs-mr-gitlab-test--drafts "/draft_notes?per_page=100")
(defconst omacs-mr-gitlab-test--threads "/discussions?per_page=100")
(defconst omacs-mr-gitlab-test--account "review-reviewer")
(defvar omacs-mr-gitlab-test--repo)
(defvar omacs-mr-gitlab-test--log)

(defun omacs-mr-gitlab-test--capture (key)
  (let ((data (copy-tree (plist-get omacs-mr-gitlab-test--capture key) t)))
    (if (eq key :mr)
        (plist-put data :web_url
                   (concat "http://" (plist-get omacs-mr-gitlab-test--ref :host) "/"
                           (plist-get omacs-mr-gitlab-test--ref :project) "/-/merge_requests/1"))
      data)))

(defun omacs-mr-gitlab-test--step (method path status response &rest properties)
  (append (list :method method :path path)
          (when status (list :status status :response response)) properties))

(defun omacs-mr-gitlab-test--mr-step (method suffix status response &rest properties)
  (apply #'omacs-mr-gitlab-test--step method (concat omacs-mr-gitlab-test--root suffix) status response properties))

(defun omacs-mr-gitlab-test--read (suffix response)
  (omacs-mr-gitlab-test--mr-step "GET" suffix 200 response))

(defun omacs-mr-gitlab-test--user ()
  (omacs-mr-gitlab-test--step "GET" "user" 200 (omacs-mr-gitlab-test--capture :user)))

(defun omacs-mr-gitlab-test--draft (response request)
  (omacs-mr-gitlab-test--mr-step "POST" "/draft_notes" 201 response :request request))

(defun omacs-mr-gitlab-test--write (method suffix &optional status response)
  (omacs-mr-gitlab-test--mr-step method suffix (or status 204) response))

(defun omacs-mr-gitlab-test--preflight (&optional pending)
  (let ((mr (omacs-mr-gitlab-test--capture :mr)))
    (list (omacs-mr-gitlab-test--user)
          (omacs-mr-gitlab-test--read "" mr)
          (omacs-mr-gitlab-test--read "" mr)
          (omacs-mr-gitlab-test--read omacs-mr-gitlab-test--drafts (or pending [])))))

(defmacro omacs-mr-gitlab-test--with-script (steps &rest body)
  (declare (indent 1) (debug t))
  `(let* ((scratch (make-temp-file "omacs-fake-glab-" t))
          (omacs-mr-gitlab-test--repo (file-name-as-directory scratch))
          (omacs-mr-gitlab-test--log (expand-file-name "requests.jsonl" scratch))
          (script (expand-file-name "script.json" scratch))
          (process-environment (copy-sequence process-environment))
          (omacs-mr-glab-program (expand-file-name "fake-glab" omacs-mr-gitlab-test--directory))
          (omacs-mr-request-timeout 4)
          (coding-system-for-write 'utf-8-unix))
     (unwind-protect
         (progn
           (setenv "OMACS_FAKE_GLAB_LOG" omacs-mr-gitlab-test--log)
           (setenv "OMACS_FAKE_GLAB_SCRIPT" script)
           (with-temp-file script
             (insert (json-serialize (vconcat ,steps) :null-object nil :false-object :false)))
           ,@body)
       (delete-directory scratch t))))

(defun omacs-mr-gitlab-test--await (predicate)
  (let ((deadline (+ (float-time) 12)))
    (while (and (not (funcall predicate)) (< (float-time) deadline))
      (accept-process-output nil 0.05))
    (should (funcall predicate))))

(defun omacs-mr-gitlab-test--receive (start)
  (let (result)
    (funcall start (lambda (value) (setq result value)))
    (omacs-mr-gitlab-test--await (lambda () result))))

(defun omacs-mr-gitlab-test--call (path &optional paginate directory host)
  (omacs-mr-gitlab-test--receive
   (lambda (callback)
     (omacs-mr-gitlab-call directory host "GET" path callback nil paginate))))

(defun omacs-mr-gitlab-test--requests ()
  (when (file-exists-p omacs-mr-gitlab-test--log)
    (with-temp-buffer
      (insert-file-contents omacs-mr-gitlab-test--log)
      (mapcar (lambda (line) (json-parse-string line :object-type 'plist :null-object nil))
              (split-string (buffer-string) "\n" t)))))

(defun omacs-mr-gitlab-test--assert-requests (steps)
  (let ((requests (omacs-mr-gitlab-test--requests)))
    (should (= (length requests) (length steps)))
    (cl-mapc
     (lambda (step actual)
       (let* ((method (plist-get step :method)) (path (plist-get step :path))
              (body (plist-get step :request))
              (paginate (or (string-suffix-p "?per_page=100" path) (plist-get step :paginate)))
              (expected (append (list "api") (unless (equal method "GET") (list "-X" method))
                                (list path) (when paginate (list "--paginate")) (list "--include")
                                (when body (list "--input" "-" "-H" "Content-Type: application/json")))))
         ;; This checks the entire command line, including that it never contains a body.
         (should (equal expected (append (plist-get actual :argv) nil)))
         (should (equal (plist-get actual :body) body))
         (should (equal (plist-get actual :stdin)
                        (if body (decode-coding-string (json-serialize body :null-object nil) 'utf-8-unix)
                          "")))))
     steps requests)))

(defun omacs-mr-gitlab-test--setup-comments (&optional indices)
  (let ((capture (plist-get omacs-mr-gitlab-test--capture :send)))
    (mapcar (lambda (index) (copy-tree (aref capture index))) (or indices (number-sequence 0 7)))))

(defun omacs-mr-gitlab-test--comment (entry &optional id)
  (let* ((request (plist-get entry :request)) (body (plist-get request :note))
         (position (plist-get request :position)))
    (list :id (or id (plist-get entry :comment)) :body body :position position
          :line-code (plist-get (plist-get entry :draft) :line_code)
          :digest (omacs-mr-gitlab-digest body position))))

(defun omacs-mr-gitlab-test--record (entry &optional draft-id)
  (let ((comment (omacs-mr-gitlab-test--comment entry)))
    (list :id (plist-get comment :id) :body (plist-get comment :body)
          :position (plist-get comment :position)
          :draft-id (or draft-id (plist-get (plist-get entry :draft) :id))
          :draft-sum (plist-get comment :digest) :draft-by omacs-mr-gitlab-test--account)))

(defun omacs-mr-gitlab-test--triple ()
  (let ((refs (plist-get (omacs-mr-gitlab-test--capture :mr) :diff_refs)))
    (list :base (plist-get refs :base_sha) :start (plist-get refs :start_sha) :head (plist-get refs :head_sha))))

(defun omacs-mr-gitlab-test--events (start records floor &optional handler)
  (let (events terminal handle)
    (setq handle
          (funcall start
                   (lambda (event)
                     (push event events)
                     (when handler (funcall handler event handle))
                     (pcase (plist-get event :type)
                       ('confirm (funcall (plist-get event :continue) t))
                       ('recheck (funcall (plist-get event :continue) (list :records records :send-floor floor)))
                       ((or 'finished 'failed) (setq terminal t))))))
    (omacs-mr-gitlab-test--await (lambda () terminal))
    (nreverse events)))

(defun omacs-mr-gitlab-test--send (comments &optional records floor handler triple)
  (omacs-mr-gitlab-test--events
   (lambda (callback)
     (omacs-mr-gitlab-send omacs-mr-gitlab-test--repo omacs-mr-gitlab-test--ref
                           (or triple (omacs-mr-gitlab-test--triple)) comments callback))
   records floor handler))

(defun omacs-mr-gitlab-test--settle (records &optional floor handler)
  (omacs-mr-gitlab-test--events
   (lambda (callback)
     (omacs-mr-gitlab-settle omacs-mr-gitlab-test--repo omacs-mr-gitlab-test--ref records floor callback))
   records floor handler))

(defun omacs-mr-gitlab-test--types (events)
  (mapcar (lambda (event) (plist-get event :type)) events))

(defun omacs-mr-gitlab-test--of-type (type events)
  (cl-remove type events :key (lambda (event) (plist-get event :type)) :test-not #'eq))

(defun omacs-mr-gitlab-test--sent-ids (events)
  (mapcar (lambda (event) (plist-get event :note-id)) (omacs-mr-gitlab-test--of-type 'sent events)))

(ert-deftest omacs-mr-gitlab-test-reference-and-digest ()
  (dolist (text '("  !1 " "1" "acme/sub/backend!1" "https://example.test:8080/acme/sub/backend/-/merge_requests/1#note_4"))
    (should (equal (omacs-mr-gitlab-parse-reference text omacs-mr-gitlab-test--ref) omacs-mr-gitlab-test--ref)))
  (should (equal (omacs-mr-gitlab-parse-reference "!123") '(:host nil :project nil :iid 123)))
  (should (equal (omacs-mr-gitlab-parse-reference "group/name!5") '(:host nil :project "group/name" :iid 5)))
  (dolist (bad '("MR1" "!0" "acme/../backend!1" "acme//backend!1" "https://me@host/acme/backend/-/merge_requests/1"))
    (should-not (omacs-mr-gitlab-parse-reference bad)))
  (should (equal (omacs-mr-gitlab-mr-url omacs-mr-gitlab-test--ref)
                 "https://example.test:8080/acme/sub/backend/-/merge_requests/1"))
  (should (equal (omacs-mr-gitlab-note-url omacs-mr-gitlab-test--ref 4)
                 "https://example.test:8080/acme/sub/backend/-/merge_requests/1#note_4"))
  (should (equal (omacs-mr-gitlab-digest "é" '(:new_line 5 :new_path "x"))
                 (omacs-mr-gitlab-digest "é" '(:head_sha "old" :new_path "x" :new_line 5))))
  (should-not (equal (omacs-mr-gitlab-digest "é" '(:new_path "x" :new_line 5))
                     (omacs-mr-gitlab-digest "é" '(:new_path "x" :old_line 5)))))

(ert-deftest omacs-mr-gitlab-test-list-project-user-version ()
  (let* ((list-data (omacs-mr-gitlab-test--capture :list))
         (steps (list (omacs-mr-gitlab-test--step "GET" omacs-mr-gitlab-test--list-path 200 list-data
                                                :headers '(:X-Next-Page ""))
                      (omacs-mr-gitlab-test--step "GET" omacs-mr-gitlab-test--list-path 200 list-data
                                                :headers '(:X-NeXT-PaGe "2"))
                      (omacs-mr-gitlab-test--step "GET" "projects/:fullpath" 200
                                                '(:id 7 :path_with_namespace "group/proj"))
                      (omacs-mr-gitlab-test--user)
                      (omacs-mr-gitlab-test--step "GET" "version" 200 (omacs-mr-gitlab-test--capture :version)))))
    (omacs-mr-gitlab-test--with-script steps
      (setenv "GITLAB_HOST" "unrelated.test")
      (cl-flet ((list-mrs () (omacs-mr-gitlab-test--receive
                             (apply-partially #'omacs-mr-gitlab-list omacs-mr-gitlab-test--repo))))
        (let* ((first (list-mrs)) (row (car (plist-get first :data))) (captured (aref list-data 0)))
          (should (plist-get first :ok))
          (should-not (plist-get first :next-page))
          (should (equal (plist-get row :title) (plist-get captured :title)))
          (should (eql (plist-get row :iid) (plist-get captured :iid)))
          (should (equal (plist-get row :reference) (plist-get (plist-get captured :references) :full)))
          (should (equal (plist-get (car (plist-get row :reviewers)) :username) omacs-mr-gitlab-test--account)))
        (should (plist-get (list-mrs) :next-page)))
      (let ((project (omacs-mr-gitlab-test--receive
                      (apply-partially #'omacs-mr-gitlab-project omacs-mr-gitlab-test--repo)))
            (user (omacs-mr-gitlab-test--receive
                   (apply-partially #'omacs-mr-gitlab-user omacs-mr-gitlab-test--repo nil)))
            (version (omacs-mr-gitlab-test--receive
                      (apply-partially #'omacs-mr-gitlab-version nil "example.test:8080"))))
        (should (equal (plist-get (plist-get project :data) :project) "group/proj"))
        (should (equal (plist-get (plist-get user :data) :username) omacs-mr-gitlab-test--account))
        (should (equal (plist-get version :data) (omacs-mr-gitlab-test--capture :version))))
      (let* ((requests (omacs-mr-gitlab-test--requests))
             (repo (car requests)) (explicit (car (last requests))))
        (should (equal (file-name-as-directory (plist-get repo :cwd)) omacs-mr-gitlab-test--repo))
        (should-not (plist-get (plist-get repo :env) :GITLAB_HOST))
        (should (equal (plist-get (plist-get explicit :env) :GITLAB_HOST) "example.test:8080"))
        (should (equal (plist-get explicit :cwd) "/"))
        (should (equal (plist-get repo :env)
                       '(:GITLAB_HOST nil :GLAB_NO_PROMPT "true" :GLAB_CHECK_UPDATE "false"
                         :GLAB_SEND_TELEMETRY "false" :GLAB_PAGER "cat" :NO_COLOR "1"))))
      (omacs-mr-gitlab-test--assert-requests steps))))

(ert-deftest omacs-mr-gitlab-test-mr-diff-refs-poll-and-get-mr-by-url ()
  (let* ((mr (omacs-mr-gitlab-test--capture :mr))
         (missing (plist-put (copy-tree mr) :diff_refs nil))
         (incoherent (plist-put (copy-tree mr) :sha "new-head"))
         (route "projects/acme%2Fsub%2Fbackend/merge_requests/1")
         (steps (mapcar (lambda (body) (omacs-mr-gitlab-test--step "GET" route 200 body))
                        (list missing incoherent mr missing))))
    (omacs-mr-gitlab-test--with-script steps
      (let* ((started (float-time))
             (result (omacs-mr-gitlab-test--receive
                      (apply-partially #'omacs-mr-gitlab-mr nil omacs-mr-gitlab-test--ref))))
        (should (plist-get result :ok))
        (should (>= (- (float-time) started) 2))
        (should (equal (plist-get (plist-get result :data) :triple) (omacs-mr-gitlab-test--triple))))
      (let* ((omacs-mr-diff-refs-timeout 0.05)
             (result (omacs-mr-gitlab-test--receive
                      (apply-partially #'omacs-mr-gitlab-mr nil omacs-mr-gitlab-test--ref))))
        (should-not (plist-get result :ok))
        (should (eq (plist-get result :kind) 'diff-refs-pending))
        (should (equal (plist-get (plist-get result :data) :state) "opened")))
      (omacs-mr-gitlab-test--assert-requests steps))))

(ert-deftest omacs-mr-gitlab-test-refuses-another-project-selected-by-glab ()
  (let* ((mr (plist-put (omacs-mr-gitlab-test--capture :mr) :web_url
                        "http://example.test:8080/acme/fork/backend/-/merge_requests/1"))
         (steps (list (omacs-mr-gitlab-test--read "" mr))))
    (omacs-mr-gitlab-test--with-script steps
      (let ((result (omacs-mr-gitlab-test--receive
                     (apply-partially #'omacs-mr-gitlab-mr
                                      omacs-mr-gitlab-test--repo omacs-mr-gitlab-test--ref))))
        (should (eq (plist-get result :kind) 'wrong-merge-request))
        (should-not (plist-get result :ok))
        (should-not (plist-get result :data)))
      (omacs-mr-gitlab-test--assert-requests steps))))

(ert-deftest omacs-mr-gitlab-test-diffs-versions-discussions-and-drafts ()
  (let* ((diffs (omacs-mr-gitlab-test--capture :diffs))
         (versions (omacs-mr-gitlab-test--capture :versions))
         (threads (omacs-mr-gitlab-test--capture :discussions))
         (system '(:id "sys" :notes [(:id 101 :system t)]))
         (draft (plist-get (aref (omacs-mr-gitlab-test--capture :send) 0) :draft))
         (steps (list (omacs-mr-gitlab-test--read "/diffs?per_page=100" diffs)
                      (omacs-mr-gitlab-test--read "/versions?per_page=100" versions)
                      (omacs-mr-gitlab-test--read omacs-mr-gitlab-test--threads (vconcat threads (vector system)))
                      (omacs-mr-gitlab-test--read omacs-mr-gitlab-test--drafts (vector draft)))))
    (omacs-mr-gitlab-test--with-script steps
      (cl-flet ((receive (reader)
                  (omacs-mr-gitlab-test--receive
                   (apply-partially reader omacs-mr-gitlab-test--repo omacs-mr-gitlab-test--ref))))
        (let ((files (plist-get (receive #'omacs-mr-gitlab-diffs) :data)))
          (should (= (length files) (length diffs)))
          (should (equal (plist-get (car files) :new-path) (plist-get (aref diffs 0) :new_path))))
        (should (equal (plist-get (receive #'omacs-mr-gitlab-versions) :data)
                       (mapcar (lambda (version) (plist-get version :head_commit_sha)) versions)))
        (let* ((result (receive #'omacs-mr-gitlab-discussions))
               (data (plist-get result :data))
               (classified (omacs-mr-gitlab-classify-threads
                            data '((:id "I1" :note-id 53)) "a-new-head"))
               (thread (cdr (assoc "I1" (plist-get classified :sent))))
               (position (plist-get (car (plist-get thread :notes)) :position)))
          (should (= (length data) (length threads)))
          (should (= (plist-get result :highest-note-id) 101))
          (should (= (length (plist-get classified :other)) (1- (length data))))
          (should (plist-get thread :earlier-version))
          (should (equal (plist-get position :path) "sample.txt"))
          (should (= (plist-get position :line-end) 8)))
        (should (equal (plist-get (receive #'omacs-mr-gitlab-draft-notes) :data) (list draft))))
      (omacs-mr-gitlab-test--assert-requests steps))))

(ert-deftest omacs-mr-gitlab-test-http-paging-errors-and-truncation ()
  (dolist (version '("1.36.0" "1.135.0"))
    (let* ((page '(:status 200 :headers (:X-Next-Page "2") :response [(:id 2)]))
           (second '(:status 200 :response [(:id 5 :body "A string with \nHTTP/1.1 500 \n inside")]))
           (error-page '(:status 500 :response (:message "stub fails on page 2")))
           (steps (list (omacs-mr-gitlab-test--step "GET" "pages" nil nil :paginate t :adjacent t
                                                  :pages (vector page second) :exit 1)
                        (omacs-mr-gitlab-test--step "GET" "pages" nil nil :paginate t :pages (vector page error-page))
                        (omacs-mr-gitlab-test--step "GET" "pages" nil nil :paginate t :pages (vector page) :exit 1)
                        (omacs-mr-gitlab-test--step "GET" "plain" 400 nil :raw-response "position is invalid")
                        (omacs-mr-gitlab-test--step "GET" "cut" 200 [(:id 2)] :cut 2)
                        (omacs-mr-gitlab-test--step "GET" "garbage" 200 nil :raw-response "{}junk")
                        (omacs-mr-gitlab-test--step "GET" "transport" nil nil :exit 1 :stderr "Connection refused"))))
      (omacs-mr-gitlab-test--with-script steps
        (setenv "OMACS_FAKE_GLAB_VERSION" version)
        (let ((pages (omacs-mr-gitlab-test--call "pages" t))
              (failed (omacs-mr-gitlab-test--call "pages" t))
              (incomplete (omacs-mr-gitlab-test--call "pages" t))
              (plain (omacs-mr-gitlab-test--call "plain"))
              (cut (omacs-mr-gitlab-test--call "cut"))
              (garbage (omacs-mr-gitlab-test--call "garbage"))
              (transport (omacs-mr-gitlab-test--call "transport")))
          (should (plist-get pages :ok))
          (should (equal (mapcar (lambda (row) (plist-get row :id)) (plist-get pages :data)) '(2 5)))
          (should (eql (plist-get failed :status) 500))
          (should (eq (plist-get failed :kind) 'http))
          (should-not (plist-get failed :data))
          (should (equal (plist-get failed :error) "stub fails on page 2"))
          (should (eq (plist-get incomplete :kind) 'invalid-response))
          (should-not (plist-get incomplete :data))
          (should (equal (plist-get plain :error) "position is invalid"))
          (should (eq (plist-get cut :kind) 'invalid-response))
          (should (eq (plist-get garbage :kind) 'invalid-response))
          (should (eq (plist-get transport :kind) 'transport))
          (should (equal (plist-get transport :error) "Connection refused")))
        (omacs-mr-gitlab-test--assert-requests steps)))))

(ert-deftest omacs-mr-gitlab-test-timeout-kills-process ()
  (let ((steps (list (omacs-mr-gitlab-test--step "GET" "slow" nil nil :hang t))))
    (omacs-mr-gitlab-test--with-script steps
      (let* ((omacs-mr-request-timeout 0.4)
             calls
             (process (omacs-mr-gitlab-call nil "example.test" "GET" "slow"
                                             (lambda (result) (push result calls)))))
        (omacs-mr-gitlab-test--await (lambda () calls))
        (should (eq (plist-get (car calls) :kind) 'timeout))
        (should-not (process-live-p process))
        (should (null (cdr calls)))
        (omacs-mr-gitlab-test--assert-requests steps)))))

(ert-deftest omacs-mr-gitlab-test-no-body-in-log-or-command-line ()
  (let* ((comment "é line one\n\nprivate body")
         (request (list :note comment))
         (step (omacs-mr-gitlab-test--step "POST" "draft_notes" 201 (list :id 1 :note comment)
                                            :request request))
         (existing (get-buffer "*omacs-log*")))
    (when existing (with-current-buffer existing (rename-buffer " *saved MR log*" t)))
    (unwind-protect
        (omacs-mr-gitlab-test--with-script (list step)
          (let ((result
                 (omacs-mr-gitlab-test--receive
                  (lambda (callback)
                    (omacs-mr-gitlab-call nil "example.test" "POST" "draft_notes" callback request)))))
            (should (equal (plist-get (plist-get result :data) :note) comment)))
          (with-current-buffer "*omacs-log*"
            (should (= (count-lines (point-min) (point-max)) 1))
            (should (string-match-p "glab POST draft_notes 201 [0-9.]+s" (buffer-string)))
            (should-not (string-match-p "private body" (buffer-string))))
          (omacs-mr-gitlab-test--assert-requests (list step)))
      (when-let* ((buffer (get-buffer "*omacs-log*"))) (kill-buffer buffer))
      (when existing (with-current-buffer existing (rename-buffer "*omacs-log*"))))))

(ert-deftest omacs-mr-gitlab-test-bulk-send-recorded-positions ()
  (let* ((entries (omacs-mr-gitlab-test--setup-comments))
         (comments (mapcar #'omacs-mr-gitlab-test--comment entries))
         (drafts (mapcar (lambda (entry) (plist-get entry :draft)) entries))
         (system '(:id "sys" :notes [(:id 52 :system t)]))
         (steps (append (omacs-mr-gitlab-test--preflight)
                        (list (omacs-mr-gitlab-test--read omacs-mr-gitlab-test--threads (vector system)))
                        (cl-mapcar #'omacs-mr-gitlab-test--draft drafts
                                   (mapcar (lambda (entry) (plist-get entry :request)) entries))
                        (list (omacs-mr-gitlab-test--read omacs-mr-gitlab-test--drafts (vconcat drafts))
                              (omacs-mr-gitlab-test--write "POST" "/draft_notes/bulk_publish")
                              (omacs-mr-gitlab-test--read omacs-mr-gitlab-test--threads
                                                        (omacs-mr-gitlab-test--capture :discussions))))))
    (omacs-mr-gitlab-test--with-script steps
      (let* ((events (omacs-mr-gitlab-test--send comments))
             (created (omacs-mr-gitlab-test--of-type 'draft-created events))
             (progress (omacs-mr-gitlab-test--of-type 'progress events))
             (sent (omacs-mr-gitlab-test--of-type 'sent events)))
        (should (equal (omacs-mr-gitlab-test--types events)
                       (append '(confirm recheck floor progress)
                               (apply #'append (make-list 8 '(draft-created progress)))
                               (make-list 8 'sent) '(finished))))
        (should (= (plist-get (nth 2 events) :send-floor) 52))
        (should (equal (mapcar (lambda (event) (plist-get event :done)) progress) (number-sequence 0 8)))
        (should (equal (mapcar (lambda (event) (plist-get event :draft-id)) created) (number-sequence 14 21)))
        (should (equal (mapcar (lambda (event) (plist-get event :draft-sum)) created)
                       (mapcar (lambda (comment) (plist-get comment :digest)) comments)))
        (should (equal (omacs-mr-gitlab-test--sent-ids events) (number-sequence 53 60)))
        (should (cl-every (lambda (event)
                            (and (stringp (plist-get event :discussion-id)) (stringp (plist-get event :sent-at))
                                 (equal (plist-get event :sent-by) omacs-mr-gitlab-test--account))) sent)))
      (omacs-mr-gitlab-test--assert-requests steps))))

(ert-deftest omacs-mr-gitlab-test-stale-triple-before-and-after-confirmation ()
  (let* ((old (omacs-mr-gitlab-test--capture :mr))
         (changed (plist-put (copy-tree old) :sha "stale"))
         (comment (omacs-mr-gitlab-test--comment (car (omacs-mr-gitlab-test--setup-comments '(0))))))
    (dolist (after '(nil t))
      (let ((steps (append (list (omacs-mr-gitlab-test--user))
                           (when after (list (omacs-mr-gitlab-test--read "" old)))
                           (list (omacs-mr-gitlab-test--read "" changed)))))
        (omacs-mr-gitlab-test--with-script steps
          (let* ((events (omacs-mr-gitlab-test--send (list comment)))
                 (failure (car (last events))))
            (should (equal (omacs-mr-gitlab-test--types events) (if after '(confirm failed) '(failed))))
            (should (eq (plist-get failure :kind) 'stale-mr))
            (should (string-match-p "U comes first" (plist-get failure :message))))
          (omacs-mr-gitlab-test--assert-requests steps))))))

(ert-deftest omacs-mr-gitlab-test-position-check-rolls-back-before-delete ()
  (let* ((entries (omacs-mr-gitlab-test--setup-comments '(0 5)))
         (comments (mapcar #'omacs-mr-gitlab-test--comment entries))
         (rename (cadr entries)))
    (dolist (case '(missing wrong-code swapped-path))
      (let* ((bad (copy-tree (plist-get rename :draft)))
             (steps (append
                     (omacs-mr-gitlab-test--preflight)
                     (list (omacs-mr-gitlab-test--read omacs-mr-gitlab-test--threads [])
                           (omacs-mr-gitlab-test--draft (plist-get (car entries) :draft)
                                                       (plist-get (car entries) :request))
                           (omacs-mr-gitlab-test--draft bad (plist-get rename :request))
                           (omacs-mr-gitlab-test--write "DELETE" "/draft_notes/14")
                           (omacs-mr-gitlab-test--write "DELETE" "/draft_notes/19")))))
        (pcase case
          ('missing (setf (plist-get bad :line_code) nil))
          ('wrong-code (setf (plist-get bad :line_code) "wrong"))
          ('swapped-path
           (setf (plist-get (plist-get bad :position) :old_path) "new-name.txt"
                 (plist-get (plist-get bad :position) :new_path) "old-name.txt")))
        (omacs-mr-gitlab-test--with-script steps
          (let ((events (omacs-mr-gitlab-test--send
                         comments nil nil
                         (lambda (event _handle)
                           (when (eq (plist-get event :type) 'draft-cleared)
                             (should-not (cl-find (format "%s/draft_notes/%d" omacs-mr-gitlab-test--root
                                                           (plist-get event :draft-id))
                                                  (omacs-mr-gitlab-test--requests)
                                                  :test #'equal :key (lambda (row) (plist-get row :path)))))))))
            (should (equal (omacs-mr-gitlab-test--types events)
                           (append '(confirm recheck floor progress draft-created progress draft-created)
                                   (when (eq case 'missing) '(placed-no)) '(draft-cleared draft-cleared failed))))
            (should (eq (plist-get (car (last events)) :kind) (if (eq case 'missing) 'missing-line-code 'wrong-position))))
          (omacs-mr-gitlab-test--assert-requests steps))))))

(ert-deftest omacs-mr-gitlab-test-cancel-before-publication ()
  (let* ((entry (car (omacs-mr-gitlab-test--setup-comments '(0))))
         (steps (append (omacs-mr-gitlab-test--preflight)
                        (list (omacs-mr-gitlab-test--read omacs-mr-gitlab-test--threads [])
                              (omacs-mr-gitlab-test--draft (plist-get entry :draft) (plist-get entry :request))
                              (omacs-mr-gitlab-test--write "DELETE" "/draft_notes/14")))))
    (omacs-mr-gitlab-test--with-script steps
      (let ((events (omacs-mr-gitlab-test--send
                     (list (omacs-mr-gitlab-test--comment entry)) nil nil
                     (lambda (event handle)
                       (when (and (eq (plist-get event :type) 'progress) (= (plist-get event :done) 1))
                         (should (omacs-mr-gitlab-cancel handle)))))))
        (should (equal (omacs-mr-gitlab-test--types events)
                       '(confirm recheck floor progress draft-created progress draft-cleared failed)))
        (should (eq (plist-get (car (last events)) :kind) 'cancelled)))
      (omacs-mr-gitlab-test--assert-requests steps))))

(ert-deftest omacs-mr-gitlab-test-individual-publish-leaves-foreign-drafts ()
  (let* ((entries (omacs-mr-gitlab-test--setup-comments '(0 1)))
         (foreign '(:id 99 :note "Outside review" :position nil))
         (drafts (mapcar (lambda (entry) (plist-get entry :draft)) entries))
         (steps (append (omacs-mr-gitlab-test--preflight (vector foreign))
                        (list (omacs-mr-gitlab-test--read omacs-mr-gitlab-test--threads []))
                        (cl-mapcar #'omacs-mr-gitlab-test--draft drafts
                                   (mapcar (lambda (entry) (plist-get entry :request)) entries))
                        (list (omacs-mr-gitlab-test--read omacs-mr-gitlab-test--drafts (vconcat (list foreign) drafts))
                              (omacs-mr-gitlab-test--write "PUT" "/draft_notes/14/publish")
                              (omacs-mr-gitlab-test--write "PUT" "/draft_notes/15/publish")
                              (omacs-mr-gitlab-test--read omacs-mr-gitlab-test--threads
                                                        (seq-take (omacs-mr-gitlab-test--capture :discussions) 2))))))
    (omacs-mr-gitlab-test--with-script steps
      (let ((events (omacs-mr-gitlab-test--send (mapcar #'omacs-mr-gitlab-test--comment entries))))
        (should (equal (omacs-mr-gitlab-test--types events)
                       '(confirm recheck floor progress draft-created progress draft-created progress sent sent finished)))
        (should (equal (omacs-mr-gitlab-test--sent-ids events) '(53 54))))
      (omacs-mr-gitlab-test--assert-requests steps))))

(ert-deftest omacs-mr-gitlab-test-recovery-no-leftovers ()
  ;; Before creation, or after successful rollback, there is nothing to settle.
  (let ((steps (list (omacs-mr-gitlab-test--user)
                     (omacs-mr-gitlab-test--read omacs-mr-gitlab-test--drafts []))))
    (omacs-mr-gitlab-test--with-script steps
      (should (equal (omacs-mr-gitlab-test--types (omacs-mr-gitlab-test--settle nil)) '(finished)))
      (omacs-mr-gitlab-test--assert-requests steps))))

(ert-deftest omacs-mr-gitlab-test-recovery-orphans-after-creation-and-cleanup-fail ()
  (let* ((entries (omacs-mr-gitlab-test--setup-comments '(0 1)))
         (drafts (mapcar (lambda (entry) (plist-get entry :draft)) entries))
         (comments (mapcar #'omacs-mr-gitlab-test--comment entries))
         (records (mapcar (lambda (record) (plist-put record :draft-id nil))
                          (mapcar #'omacs-mr-gitlab-test--record entries)))
         (steps (append
                 (omacs-mr-gitlab-test--preflight)
                 (list (omacs-mr-gitlab-test--read omacs-mr-gitlab-test--threads [])
                       (omacs-mr-gitlab-test--draft (car drafts) (plist-get (car entries) :request))
                       (omacs-mr-gitlab-test--mr-step "POST" "/draft_notes" nil nil
                                                      :request (plist-get (cadr entries) :request)
                                                      :exit 1 :stderr "Connection lost after request")
                       (omacs-mr-gitlab-test--write "DELETE" "/draft_notes/14" 500 '(:message "Delete failed"))
                       (omacs-mr-gitlab-test--user)
                       (omacs-mr-gitlab-test--read omacs-mr-gitlab-test--drafts (vconcat drafts))
                       (omacs-mr-gitlab-test--write "DELETE" "/draft_notes/14")))))
    (omacs-mr-gitlab-test--with-script steps
      (let* ((events (omacs-mr-gitlab-test--send comments))
             (failure (car (last events))))
        (should (equal (omacs-mr-gitlab-test--types events)
                       '(confirm recheck floor progress draft-created progress draft-cleared failed)))
        (should (equal (plist-get failure :issue-id) "context"))
        (should (equal (plist-get failure :message)
                       "Connection lost after request; cannot delete draft 14: Delete failed")))
      (let ((events (omacs-mr-gitlab-test--settle
                     records 0
                     (lambda (event _handle)
                       (when (eq (plist-get event :type) 'leftover)
                         (let ((continue (plist-get event :continue)))
                           (funcall continue (= (plist-get (plist-get event :draft) :id) 14))
                           (funcall continue t)))))))
        (should (equal (omacs-mr-gitlab-test--types events) '(leftover leftover finished))))
      (omacs-mr-gitlab-test--assert-requests steps))))

(ert-deftest omacs-mr-gitlab-test-recovery-recreates-recorded-draft-not-updates ()
  (let* ((entry (car (omacs-mr-gitlab-test--setup-comments '(0))))
         (draft (plist-get entry :draft))
         (edited (plist-put (copy-tree draft) :note "The draft changed in GitLab"))
         (steps (append (omacs-mr-gitlab-test--preflight (vector edited))
                        (list (omacs-mr-gitlab-test--read omacs-mr-gitlab-test--threads [])
                              (omacs-mr-gitlab-test--write "DELETE" "/draft_notes/14")
                              (omacs-mr-gitlab-test--read omacs-mr-gitlab-test--threads [])
                              (omacs-mr-gitlab-test--draft draft (plist-get entry :request))
                              (omacs-mr-gitlab-test--read omacs-mr-gitlab-test--drafts (vector draft))
                              (omacs-mr-gitlab-test--write "POST" "/draft_notes/bulk_publish")
                              (omacs-mr-gitlab-test--read omacs-mr-gitlab-test--threads
                                                        (seq-take (omacs-mr-gitlab-test--capture :discussions) 1))))))
    ;; Earlier draft has id 14; the new creation receives a different id.
    (setf (plist-get draft :id) 22)
    (omacs-mr-gitlab-test--with-script steps
      (let ((events (omacs-mr-gitlab-test--send (list (omacs-mr-gitlab-test--comment entry))
                                               (list (omacs-mr-gitlab-test--record entry 14)) 0)))
        (should (equal (omacs-mr-gitlab-test--types events)
                       '(confirm recheck draft-cleared floor progress draft-created progress sent finished)))
        (should (= (plist-get (nth 2 events) :draft-id) 14))
        (should (= (plist-get (nth 5 events) :draft-id) 22)))
      (omacs-mr-gitlab-test--assert-requests steps))))

(ert-deftest omacs-mr-gitlab-test-recovery-publish-500-note-exists-and-drafts-remain ()
  (let* ((entries (omacs-mr-gitlab-test--setup-comments '(0 1)))
         (drafts (mapcar (lambda (entry) (plist-get entry :draft)) entries))
         (records (mapcar #'omacs-mr-gitlab-test--record entries))
         (comments (mapcar #'omacs-mr-gitlab-test--comment entries))
         (pending (vconcat drafts))
         (steps (append (omacs-mr-gitlab-test--preflight)
                        (list (omacs-mr-gitlab-test--read omacs-mr-gitlab-test--threads []))
                        (cl-mapcar #'omacs-mr-gitlab-test--draft drafts
                                   (mapcar (lambda (entry) (plist-get entry :request)) entries))
                        (list (omacs-mr-gitlab-test--read omacs-mr-gitlab-test--drafts pending)
                              (omacs-mr-gitlab-test--write "POST" "/draft_notes/bulk_publish" 500
                                                         '(:message "500 Internal Server Error"))
                              (omacs-mr-gitlab-test--user)
                              (omacs-mr-gitlab-test--read omacs-mr-gitlab-test--drafts pending)
                              (omacs-mr-gitlab-test--read omacs-mr-gitlab-test--threads
                                                        (seq-take (omacs-mr-gitlab-test--capture :discussions) 1))
                              (omacs-mr-gitlab-test--write "DELETE" "/draft_notes/14")
                              (omacs-mr-gitlab-test--write "DELETE" "/draft_notes/15")))))
    (omacs-mr-gitlab-test--with-script steps
      (let ((events (omacs-mr-gitlab-test--send comments)))
        (should (equal (omacs-mr-gitlab-test--types events)
                       '(confirm recheck floor progress draft-created progress draft-created progress failed)))
        (should (= (plist-get (car (last events)) :status) 500)))
      (let ((events (omacs-mr-gitlab-test--settle records 0)))
        (should (equal (omacs-mr-gitlab-test--types events) '(sent draft-cleared finished)))
        (should (equal (omacs-mr-gitlab-test--sent-ids events) '(53)))
        (should (equal (plist-get (nth 1 events) :issue-id) "context")))
      (omacs-mr-gitlab-test--assert-requests steps))))

(ert-deftest omacs-mr-gitlab-test-recovery-no-pending-drafts-requires-id-author-and-floor ()
  (let* ((entries (omacs-mr-gitlab-test--setup-comments '(0 1 2 3 4)))
         (records (mapcar #'omacs-mr-gitlab-test--record entries))
         (threads (seq-take (omacs-mr-gitlab-test--capture :discussions) 5))
         (wrong-author-note (aref (plist-get (aref threads 4) :notes) 0))
         (steps (list (omacs-mr-gitlab-test--user)
                      (omacs-mr-gitlab-test--read omacs-mr-gitlab-test--drafts [])
                      (omacs-mr-gitlab-test--read omacs-mr-gitlab-test--threads threads))))
    (setf (plist-get (plist-get wrong-author-note :author) :username) "elsewhere"
          (plist-get (car records) :body) "Updated locally after the interrupted send")
    (push '(:id "already-sent" :note-id 55) records)
    (omacs-mr-gitlab-test--with-script steps
      (let ((events (omacs-mr-gitlab-test--settle records 53)))
        (should (equal (omacs-mr-gitlab-test--types events)
                       '(unconfirmed sent unconfirmed sent unconfirmed finished)))
        (should (equal (omacs-mr-gitlab-test--sent-ids events) '(54 56)))
        (should (equal (mapcar (lambda (event) (plist-get event :issue-id))
                               (omacs-mr-gitlab-test--of-type 'unconfirmed events))
                       '("added" "far" "mixed-range"))))
      (omacs-mr-gitlab-test--assert-requests steps))))

(ert-deftest omacs-mr-gitlab-test-unmatched-at-step-eight-waits-for-settle ()
  (let* ((entry (car (omacs-mr-gitlab-test--setup-comments '(0))))
         (draft (plist-get entry :draft))
         (request (plist-get entry :request))
         (steps (append (omacs-mr-gitlab-test--preflight)
                        (list (omacs-mr-gitlab-test--read omacs-mr-gitlab-test--threads [])
                              (omacs-mr-gitlab-test--draft draft request)
                              (omacs-mr-gitlab-test--read omacs-mr-gitlab-test--drafts (vector draft))
                              (omacs-mr-gitlab-test--write "POST" "/draft_notes/bulk_publish")
                              (omacs-mr-gitlab-test--read omacs-mr-gitlab-test--threads [])
                              (omacs-mr-gitlab-test--user)
                              (omacs-mr-gitlab-test--read omacs-mr-gitlab-test--drafts [])
                              (omacs-mr-gitlab-test--read omacs-mr-gitlab-test--threads [])))))
    (omacs-mr-gitlab-test--with-script steps
      (let ((events (omacs-mr-gitlab-test--send (list (omacs-mr-gitlab-test--comment entry)))))
        (should (equal (omacs-mr-gitlab-test--types events)
                       '(confirm recheck floor progress draft-created progress failed)))
        (should (eq (plist-get (car (last events)) :kind) 'unmatched)))
      (should (equal (omacs-mr-gitlab-test--types
                      (omacs-mr-gitlab-test--settle (list (omacs-mr-gitlab-test--record entry)) 0))
                     '(unconfirmed finished)))
      (omacs-mr-gitlab-test--assert-requests steps))))

(ert-deftest omacs-mr-gitlab-test-identical-comments-and-moved-note ()
  (let* ((entries (omacs-mr-gitlab-test--setup-comments '(0 0 5)))
         (comments (cl-mapcar #'omacs-mr-gitlab-test--comment entries '("A" "B" "C")))
         (drafts (mapcar (lambda (entry) (plist-get entry :draft)) entries))
         (source (omacs-mr-gitlab-test--capture :discussions))
         (duplicate (copy-tree (aref source 0) t))
         (moved (aref source 5))
         (moved-position (plist-get (aref (plist-get moved :notes) 0) :position))
         (steps (append (omacs-mr-gitlab-test--preflight)
                        (list (omacs-mr-gitlab-test--read omacs-mr-gitlab-test--threads []))
                        (cl-mapcar #'omacs-mr-gitlab-test--draft drafts
                                   (mapcar (lambda (entry) (plist-get entry :request)) entries))
                        (list (omacs-mr-gitlab-test--read omacs-mr-gitlab-test--drafts (vconcat drafts))
                              (omacs-mr-gitlab-test--write "POST" "/draft_notes/bulk_publish")
                              (omacs-mr-gitlab-test--read omacs-mr-gitlab-test--threads
                                                        (vector duplicate moved (aref source 0)))))))
    (setf (plist-get (cadr drafts) :id) 15
          (plist-get duplicate :id) "duplicate"
          (plist-get (aref (plist-get duplicate :notes) 0) :id) 61
          (plist-get moved-position :new_line) 20
          (plist-get moved-position :head_sha) "head-on-next-version")
    (should-not (eq (car drafts) (cadr drafts)))
    (omacs-mr-gitlab-test--with-script steps
      (let ((events (omacs-mr-gitlab-test--send comments)))
        (should (equal (omacs-mr-gitlab-test--types events)
                       '(confirm recheck floor progress draft-created progress draft-created progress
                         draft-created progress sent sent sent finished)))
        (should (equal (omacs-mr-gitlab-test--sent-ids events) '(53 61 58))))
      (omacs-mr-gitlab-test--assert-requests steps))))

(provide 'omacs-mr-gitlab-test)
;;; omacs-mr-gitlab-test.el ends here
