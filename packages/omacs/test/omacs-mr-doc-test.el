;;; omacs-mr-doc-test.el --- Tests for the Org review store  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Antoine Tremblay
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Exercise the review store on local scratch files without GitLab or omp.

;;; Code:

(require 'ert)
(require 'omacs-mr-doc)

(defconst omacs-mr-doc-test--ref '(:host "gitlab.example.com" :project "acme/backend" :iid 123))
(defconst omacs-mr-doc-test--head "9b7d3a20c4e1f6a8b9c0d1e2f3a4b5c6d7e8f9a0")
(defconst omacs-mr-doc-test--new-head "c81e2f4312345623456734567845678956789012")
(defconst omacs-mr-doc-test--base "4f2a9c1e0b7d55aa0c1f0e9d8b7a6c5d4e3f2a1b")
(defconst omacs-mr-doc-test--time "[2026-12-03 Thu 10:42]")
(defvar omacs-mr-doc-test--local-eval-ran nil)

(defun omacs-mr-doc-test--metadata (&rest overrides)
  "Return the MR of the example, with OVERRIDES taking precedence."
  (append overrides
          (list :title "Add retry to the uploader" :project-id 4711
                :web-url "https://gitlab.example.com/acme/backend/-/merge_requests/123"
                :triple (list :base omacs-mr-doc-test--base :start omacs-mr-doc-test--base
                              :head omacs-mr-doc-test--head)
                :author "maria" :source-branch "feature/upload-retry" :target-branch "main"
                :files 12 :additions 340 :deletions 58 :time omacs-mr-doc-test--time
                :description "Retries uploads that fail with a transient error.\n\nCloses #418.")))

(cl-defmacro omacs-mr-doc-test--with-review ((file &rest overrides) &rest body)
  "Bind FILE to a scratch review created with metadata OVERRIDES and run BODY."
  (declare (indent 1))
  (let ((root (make-symbol "root")))
    `(let* ((,root (make-temp-file "omacs-mr-doc-test-" t))
            (omacs-mr-directory (expand-file-name "reviews/" ,root))
            (omacs-mr-state-directory (expand-file-name "state/" ,root))
            (,file (omacs-mr-doc-create omacs-mr-doc-test--ref (omacs-mr-doc-test--metadata ,@overrides))))
       (unwind-protect (progn ,@body)
         (when-let* ((buffer (get-file-buffer ,file))) (kill-buffer buffer))
         (delete-directory ,root t)))))

(defun omacs-mr-doc-test--valid (_path first last)
  "Validate FIRST..LAST for the fictitious files in the example."
  (<= 1 first last 200))

(defun omacs-mr-doc-test--issue (&rest overrides)
  "Return I1's data, with OVERRIDES taking precedence."
  (append overrides (list :title "Lost update when two uploads finish together" :severity 'critical
                          :path "app/uploader.py" :line-start 94 :line-end 97
                          :explanation "Two uploads count as one attempt.\n\nWhen both finish together, the second save overwrites the first."
                          :flow "Upload finishes → attempt counted → retry decided."
                          :walkthrough (list '(:claim "The row is read and changed in memory."
                                               :path "app/uploader.py" :line-start 94 :line-end 95
                                               :language "python" :code "row = jobs.get(job.id)\nrow.attempts += 1"
                                               :note "A second upload loads the same row."))
                          :suggestion "Add one in the database, in the statement that saves the row."
                          :code "@@ -94,2 +94,2 @@\n-  before\n+  after")))

(defun omacs-mr-doc-test--round (issues &rest overrides)
  "Return a round with ISSUES and OVERRIDES."
  (append overrides (list :number 1 :head omacs-mr-doc-test--head :time omacs-mr-doc-test--time
                          :summary "Retries failed uploads with exponential backoff."
                          :verdict "Not safe to merge: two uploads lose an increment of ~attempts~."
                          :positives '("The backoff has an upper bound and a test.") :issues issues
                          :duration 221 :cost 0.62 :call-id "call_7Hq2" :agent-source "user")))

(defun omacs-mr-doc-test--thread (&optional resolved)
  "Return a thread with hostile Markdown and optional RESOLVED status."
  (list :id "discussion-123" :resolved resolved :earlier-version t
        :notes (list '(:author (:username "maria") :created-at "2026-12-03T10:40:00Z"
                       :position (:path "app/uploader.py" :line-start 40 :line-end 40)
                       :body "[[elisp:(error \"activated\")]]\n#+begin_src emacs-lisp\n(error \"evaluated\")\n#+end_src\n* Heading"))))

(defun omacs-mr-doc-test--text (file)
  "Read FILE without visiting it."
  (with-temp-buffer (insert-file-contents file) (buffer-string)))

(defun omacs-mr-doc-test--read (file)
  "Read FILE and ensure its form feed stays last."
  (should (string-suffix-p "\n\f\n" (omacs-mr-doc-test--text file)))
  (let ((doc (omacs-mr-doc-read file)))
    (should-not (plist-get doc :error))
    doc))

(defun omacs-mr-doc-test--first (file)
  "Read FILE's first issue."
  (car (plist-get (omacs-mr-doc-test--read file) :issues)))

(ert-deftest omacs-mr-doc-test-state-table ()
  (dolist (row '((OPEN SKIP WAIT DRAFT refused DRAFT (OPEN FIXED OBSOLETE))
                 (WAIT SKIP refused refused refused DRAFT (WAIT FIXED OBSOLETE))
                 (DRAFT SKIP WAIT DRAFT OPEN DRAFT (DRAFT FIXED OBSOLETE))
                 (SKIP OPEN refused refused refused refused (SKIP SKIP SKIP))
                 (SENT refused refused refused refused refused (SENT FIXED OBSOLETE))
                 (FIXED refused refused refused refused refused (refused refused refused))
                 (OBSOLETE refused refused refused refused refused (refused refused refused))))
    (cl-loop for event in '(skip request edit drop comment) for wanted in (cdr row) do
             (ert-info ((format "%s %s" (car row) event))
               (let ((result (omacs-mr-doc-transition (car row) event)))
                 (if (eq wanted 'refused) (should (stringp (plist-get result :error)))
                   (should (eq wanted result))))))
    (cl-loop for status in '(open fixed obsolete) for wanted in (car (last row)) do
             (ert-info ((format "%s later %s" (car row) status))
               (let ((result (omacs-mr-doc-transition (car row) 'later nil status)))
                 (if (eq wanted 'refused) (should (stringp (plist-get result :error)))
                   (should (eq wanted result)))))))
  (should (eq 'DRAFT (omacs-mr-doc-transition 'SKIP 'skip t)))
  (should (eq 'OPEN (omacs-mr-doc-transition 'WAIT 'request-end)))
  (should (eq 'DRAFT (omacs-mr-doc-transition 'WAIT 'request-end t)))
  (should (eq 'SKIP (omacs-mr-doc-transition 'SKIP 'request-end t)))
  (should (eq 'SENT (omacs-mr-doc-transition 'DRAFT 'sent t)))
  (dolist (event '(skip request edit drop comment))
    (should (plist-get (omacs-mr-doc-transition 'DRAFT event t nil t) :error))))

(ert-deftest omacs-mr-doc-test-literal-codec ()
  (let ((sample (concat "* item at margin\n# Markdown heading\n\n```js\nconst n = 1;\n```\n"
                        "#+end_src\n,* literal comma\n\n```suggestion:-0+1\ncredit += 1;\n```\n"
                        "\n- outer\n  - inner\n    - nested\n\n    four spaces and UTF-8: crédit λ\t  ")))
    (dolist (language '("markdown" "diff" "python"))
      (dolist (body (list "" sample (concat sample "\n") (concat sample "\n\n")
                          "    all indented  \n        and eight\n" "\n\n leading blank  "))
        (with-temp-buffer
          (insert (omacs-mr-doc-literal-block body language))
          (org-mode)
          (let ((tree (org-element-parse-buffer)))
            (should-not (org-element-map tree 'headline #'identity nil t))
            (should (equal body (omacs-mr-doc-literal-body
                                 (org-element-map tree 'src-block #'identity nil t))))))))))

(ert-deftest omacs-mr-doc-test-comment-normalization ()
  (should (equal "\nα \t\nb" (omacs-mr-doc-comment-normalize "\r\nα \t\r\nb\r\n\t\f\v ")))
  (should (equal "x \u00a0" (omacs-mr-doc-comment-normalize "x \u00a0\t")))
  (should-error (omacs-mr-doc-comment-normalize "\r\t\f ") :type 'omacs-mr-doc-error)
  (let ((error (should-error (omacs-mr-doc-comment-normalize "abc\n\0") :type 'omacs-mr-doc-error)))
    (should (string-match-p "line 2" (error-message-string error))))
  (dolist (line '("/APPROVE" "\r/approve" "\t /title New title"))
    (let ((error (should-error (omacs-mr-doc-comment-normalize (concat "hello\n" line)) :type 'omacs-mr-doc-error)))
      (should (string-match-p "line 2" (error-message-string error)))))
  (dolist (body '("```md\n/approve\n```" "  ~~~~md\n  ~~~\n  /approve\n  ~~~~~" "````\n```\n/approve\n````"))
    (should (equal body (omacs-mr-doc-comment-normalize body))))
  (should-error (omacs-mr-doc-comment-normalize "```\n/approve\n```\n/approve"))
  (should-error (omacs-mr-doc-comment-normalize "```info`\n/approve\n```"))
  (dolist (body '("- Change this:\n\n  ```python\n/approve\n  ```"
                  "<div>\n```\n</div>\n\n/approve"
                  "- Change this:\n\n  ```python\n<div>\n  ```\n```\n</div>\n\n/approve"
                  "- Change this:\n\n  ```python\nOutside the item.\n  /approve\n  ```"))
    (should-error (omacs-mr-doc-comment-normalize body) :type 'omacs-mr-doc-error))
  (let ((body "```suggestion\nnext\n```\n```suggestion:-0+1\nx\n```\n~~~~text\n```suggestion\n~~~~"))
    (should (equal (omacs-mr-doc-suggestion-offsets body 94 97 nil) body))
    (should (equal (omacs-mr-doc-suggestion-offsets body 94 97 97)
                   (replace-regexp-in-string "suggestion\nnext" "suggestion:-3+0\nnext" body t t)))
    (should (equal (omacs-mr-doc-suggestion-offsets body 94 97 95)
                   (replace-regexp-in-string "suggestion\nnext" "suggestion:-1+2\nnext" body t t)))))

(ert-deftest omacs-mr-doc-test-full-document ()
  (omacs-mr-doc-test--with-review (file)
    (should-not (plist-get (omacs-mr-doc-read-fast file) :reviewed))
    (omacs-mr-doc-record-round-failure file 1 "Unstructured result" "The reviewer returned prose.")
    (should-not (plist-get (omacs-mr-doc-read-fast file) :reviewed))
    (let ((round (omacs-mr-doc-test--round
                  (list (omacs-mr-doc-test--issue :severity 'suggestion :title "Helper repeats what backoff does")
                        (omacs-mr-doc-test--issue :severity 'important :title "Missing test" :path "app/z.py")
                        (omacs-mr-doc-test--issue)
                        (omacs-mr-doc-test--issue :severity 'important :title "Retry before validation" :path "app/api.py")))))
      (should (equal '("I1" "I2" "I3" "I4") (omacs-mr-doc-write-round file round #'omacs-mr-doc-test--valid)))
      (should (equal "Keep trailing spaces  \nBreak" (omacs-mr-doc-store-comment file "I1" "Keep trailing spaces  \nBreak\n")))
      (omacs-mr-doc-store-comment file "I2" "Move it after validation.")
      (omacs-mr-doc-set-state file "I4" 'skip)
      (omacs-mr-doc-set-threads file (list (omacs-mr-doc-test--thread)) nil)
      (let* ((doc (omacs-mr-doc-test--read file))
             (issues (plist-get doc :issues))
             (issue (car issues))
             (step (car (plist-get issue :walkthrough)))
             (raw (omacs-mr-doc-test--text file)))
        (should (string-prefix-p ":PROPERTIES:\n:FORMAT: 1\n" raw))
        (with-temp-buffer
          (insert raw)
          (org-mode)
          (should (equal '("Merge request" "Summary" "Issues" "Threads" "History")
                         (mapcar #'omacs-mr-doc--headline-title
                                 (omacs-mr-doc--children (org-element-parse-buffer) 'headline)))))
        (should (equal 4711 (plist-get doc :project-id)))
        (should (equal "backend!123" (plist-get doc :label)))
        (should (equal (plist-get (omacs-mr-doc-test--metadata) :description)
                       (plist-get (plist-get doc :merge-request) :description)))
        (should (equal (plist-get round :summary) (plist-get (plist-get doc :summary) :summary)))
        (should (equal (plist-get round :positives) (plist-get (plist-get doc :summary) :positives)))
        (should (equal (plist-get round :verdict) (plist-get (plist-get doc :summary) :verdict)))
        (should (equal '(DRAFT DRAFT OPEN SKIP) (mapcar (lambda (row) (plist-get row :state)) issues)))
        (should (equal '(critical important important suggestion) (mapcar (lambda (row) (plist-get row :severity)) issues)))
        (should (equal (plist-get (omacs-mr-doc-test--issue) :explanation) (plist-get issue :explanation)))
        (should (equal (plist-get (omacs-mr-doc-test--issue) :code) (plist-get issue :code)))
        (should (equal (plist-get (omacs-mr-doc-test--issue) :flow) (plist-get issue :flow)))
        (should (equal "row = jobs.get(job.id)\nrow.attempts += 1" (plist-get step :code)))
        (should (equal "A second upload loads the same row." (plist-get step :note)))
        (should (equal "Keep trailing spaces  \nBreak" (plist-get issue :comment)))
        (should (equal 40 (plist-get (car (plist-get doc :threads)) :line-start)))
        (should (string-match-p "call_7Hq2" (car (last (plist-get doc :history)))))
        (should (equal (list :head omacs-mr-doc-test--head :states '(DRAFT DRAFT OPEN SKIP) :reviewed t)
                       (omacs-mr-doc-read-fast file)))))))

(ert-deftest omacs-mr-doc-test-hostile-texts-and-places ()
  (let ((description (concat "* I will not be an Org heading\n#+end_src\n# Local Variables:\n"
                             "# eval: (setq omacs-mr-doc-test--local-eval-ran t)\n# End:")))
    (omacs-mr-doc-test--with-review (file :title "Release :ARCHIVE:" :description description)
      (let* ((hostile "[[elisp:(error \"unsafe\")][click]]\n:PROPERTIES:\n:ROUND: 99\n:END:\n** OPEN [#A] I99 Counterfeit")
             (source "Example:\n#+begin_src emacs-lisp\n(error \"guarded\")\n#+end_src")
             (code (string-join (cons "* star" (mapcar #'number-to-string (number-sequence 2 23))) "\n"))
             (places "Use [[file:app/a:b.py::40-41][point]], not [[file:../bad::1][outside]] or [[file:/bad::1][absolute]].")
             (seen nil)
             (validator (lambda (path first last) (push (list path first last) seen) (<= last 100)))
             (step '(:claim "Missing claim" :note "Missing note" :path "gone" :line-start 103 :line-end 103 :code "not shown")))
        (omacs-mr-doc-write-round
         file (omacs-mr-doc-test--round
               (list (omacs-mr-doc-test--issue :title "Unsafe [[https://example.com][link]]" :explanation hostile
                                              :suggestion source :walkthrough nil)
                     (omacs-mr-doc-test--issue :title "Timestamp <2026-12-03 Thu>" :explanation places
                                              :path "../invalid" :walkthrough
                                              (list (list :claim "Good claim" :path "app/a:b.py" :line-start 1 :line-end 23
                                                          :code code :note "Explains a star.") step)))
               :summary hostile :verdict hostile :positives (list hostile)) validator)
        (let* ((doc (omacs-mr-doc-test--read file))
               (issues (plist-get doc :issues))
               (placed (cl-find-if (lambda (issue) (plist-get issue :walkthrough)) issues))
               (plain (cl-find-if-not (lambda (issue) (plist-get issue :walkthrough)) issues))
               (steps (plist-get placed :walkthrough))
               (raw (omacs-mr-doc-test--text file)))
          (should (equal 2 (length issues)))
          (should (equal "Release :ARCHIVE:" (plist-get doc :title)))
          (should (equal "Unsafe [[https://example.com][link]]" (plist-get plain :title)))
          (should (equal "Timestamp <2026-12-03 Thu>" (plist-get placed :title)))
          (should (equal hostile (plist-get plain :explanation)))
          (should (equal source (plist-get plain :suggestion)))
          (should (equal hostile (plist-get (plist-get doc :summary) :verdict)))
          (should (equal (list hostile) (plist-get (plist-get doc :summary) :positives)))
          (should (equal 'no (plist-get placed :placed)))
          (should-not (plist-get placed :path))
          (should (equal "Explains a star." (plist-get (car steps) :note)))
          (should (string-prefix-p "* star\n" (plist-get (car steps) :code)))
          (should (= 20 (length (split-string (plist-get (car steps) :code) "\n"))))
          (should (= 3 (plist-get (car steps) :omitted)))
          (should (equal '(:claim "Missing claim" :note "Missing note") (cadr steps)))
          (should (member '("app/a:b.py" 40 41) seen))
          (should-not (cl-some (lambda (place) (member (car place) '("/bad" "../bad"))) seen))
          (should (string-search "outside =../bad:1=" (plist-get placed :explanation)))
          (should (string-search "absolute =/bad:1=" (plist-get placed :explanation)))
          (should (string-search (concat "[[omacs-mr:" omacs-mr-doc-test--head ":app/a:b.py::40-41][point]]") raw))
          (let ((org-confirm-babel-evaluate nil) (org-link-elisp-confirm-function nil)
                (org-link-elisp-skip-confirm-regexp ".*") (enable-local-eval t)
                (omacs-mr-doc-test--local-eval-ran nil) followed)
            (with-current-buffer (find-file-noselect file)
              (should-not omacs-mr-doc-test--local-eval-ran)
              (org-mode)
              (should (eq org-confirm-babel-evaluate t))
              (should (eq org-link-elisp-confirm-function #'yes-or-no-p))
              (should (equal org-link-elisp-skip-confirm-regexp ""))
              (should buffer-read-only)
              (should (eq buffer-undo-list t))
              (let ((omacs-mr-doc-follow-function (lambda (&rest args) (setq followed args))))
                (goto-char (point-min))
                (search-forward "][point]")
                (org-open-at-point)
                (should (equal (list omacs-mr-doc-test--head "app/a:b.py" 40 41) followed))))))))))

(ert-deftest omacs-mr-doc-test-writers-and-wait-recovery ()
  (omacs-mr-doc-test--with-review (file)
    (omacs-mr-doc-set-merge-request file (omacs-mr-doc-test--metadata :title "New title" :description ""))
    (should (equal "New title" (plist-get (omacs-mr-doc-test--read file) :title)))
    (omacs-mr-doc-write-round file (omacs-mr-doc-test--round (list (omacs-mr-doc-test--issue))) #'omacs-mr-doc-test--valid)
    (should (eq 'WAIT (omacs-mr-doc-set-state file "I1" 'request)))
    (should (eq 'WAIT (plist-get (omacs-mr-doc-test--first file) :state)))
    (should (eq 'OPEN (omacs-mr-doc-set-state file "I1" 'request-end)))
    (omacs-mr-doc-store-comment file "I1" "First")
    (omacs-mr-doc-set-state file "I1" 'request)
    (should (equal "First" (plist-get (omacs-mr-doc-test--first file) :comment)))
    (should (eq 'DRAFT (omacs-mr-doc-set-state file "I1" 'request-end)))
    (omacs-mr-doc-store-comment file "I1" "Second")
    (should (equal "First" (plist-get (omacs-mr-doc-test--first file) :previous-comment)))
    (should (eq 'OPEN (omacs-mr-doc-drop-comment file "I1")))
    (should-not (plist-get (omacs-mr-doc-test--first file) :comment))
    (omacs-mr-doc-withdraw file "I1" t)
    (should (plist-get (omacs-mr-doc-test--first file) :withdrawn))
    (omacs-mr-doc-withdraw file "I1" nil)
    (should-not (plist-get (omacs-mr-doc-test--first file) :withdrawn))
    (omacs-mr-doc-write-issue file '(:id "I1" :severity suggestion :explanation "Changed explanation.") #'omacs-mr-doc-test--valid)
    (let ((issue (omacs-mr-doc-test--first file)))
      (should (eq 'suggestion (plist-get issue :severity)))
      (should (equal "Changed explanation." (plist-get issue :explanation)))
      (should (string-search "severity: critical" (car (last (plist-get issue :changes))))))
    (omacs-mr-doc-carry-issue file "I1" '(:path "app/api.py" :line-start 8 :line-end 9 :code "@@ -8 +8 @@\n-before\n+after"))
    (should (equal "app/api.py" (plist-get (omacs-mr-doc-test--first file) :path)))
    (omacs-mr-doc-store-comment file "I1" "Ready")
    (omacs-mr-doc-set-issue-properties file "I1" '(:draft-id 11 :draft-sum "digest" :draft-by "hexa" :unconfirmed "now"))
    (should (= 11 (plist-get (omacs-mr-doc-test--first file) :draft-id)))
    (should-error (omacs-mr-doc-set-state file "I1" 'skip) :type 'omacs-mr-doc-error)
    (omacs-mr-doc-mark-sent file "I1" '(:note-id 12 :discussion-id "discussion-123" :sent-at "now" :sent-by "hexa")
                           (omacs-mr-doc-test--thread t))
    (let ((issue (omacs-mr-doc-test--first file)))
      (should (eq 'SENT (plist-get issue :state)))
      (should-not (plist-get issue :draft-id))
      (should-not (plist-get issue :unconfirmed))
      (should (= 12 (plist-get issue :note-id)))
      (should (plist-get (plist-get issue :thread) :resolved)))
    (let* ((thread (omacs-mr-doc-test--thread))
           (reply '(:author (:username "reviewer") :created-at "2026-12-03T10:50:00Z" :body "Reply\n* item")))
      (setq thread (plist-put thread :notes (append (plist-get thread :notes) (list reply))))
      (omacs-mr-doc-set-threads file nil (list (cons "I1" thread)))
      (should (equal (list reply) (plist-get (plist-get (omacs-mr-doc-test--first file) :thread) :notes))))
    (should-not (plist-get (plist-get (omacs-mr-doc-test--first file) :thread) :resolved))
    (omacs-mr-doc-set-properties file (list :head omacs-mr-doc-test--new-head :send-floor 10))
    (should (= 10 (plist-get (omacs-mr-doc-test--read file) :send-floor)))
    (omacs-mr-doc-write-round
     file (omacs-mr-doc-test--round (list (omacs-mr-doc-test--issue)) :number 2 :head omacs-mr-doc-test--new-head
                                   :agent-source "project" :previous '((:id "I1" :status fixed :note "The defect is gone.")))
     #'omacs-mr-doc-test--valid)
    (let ((doc (omacs-mr-doc-test--read file)))
      (should (equal '(FIXED OPEN) (mapcar (lambda (issue) (plist-get issue :state)) (plist-get doc :issues))))
      (should (equal "fixed at c81e2f4" (plist-get (car (plist-get doc :issues)) :later)))
      (should (string-search "The defect is gone." (car (plist-get (car (plist-get doc :issues)) :later-rounds))))
      (should (= 1 (plist-get (car (plist-get (plist-get doc :summary) :earlier)) :number))))
    (should (equal "I3" (omacs-mr-doc-write-issue file (omacs-mr-doc-test--issue) #'omacs-mr-doc-test--valid)))
    (omacs-mr-doc-append-history file "Read again." omacs-mr-doc-test--time)
    (should (equal (concat omacs-mr-doc-test--time " Read again.")
                   (car (last (plist-get (omacs-mr-doc-test--read file) :history)))))))

(ert-deftest omacs-mr-doc-test-change-guard-and-folding ()
  (omacs-mr-doc-test--with-review (file)
    (omacs-mr-doc-write-round file (omacs-mr-doc-test--round (list (omacs-mr-doc-test--issue))) #'omacs-mr-doc-test--valid)
    (let ((buffer (find-file-noselect file)) (saves 0))
      (save-window-excursion
        (switch-to-buffer buffer)
        (setq-local before-save-hook (list (lambda () (cl-incf saves))))
        (goto-char (plist-get (omacs-mr-doc-test--first file) :begin))
        (org-fold-hide-subtree)
        (set-window-start (selected-window) (point))
        (set-mark (line-beginning-position 0))
        (setq mark-active t)
        (let ((point (point)) (mark (mark)) (start (window-start)))
          (omacs-mr-doc-set-state buffer "I1" 'skip)
          (should (= (point) point))
          (should (= (mark) mark))
          (should mark-active)
          (should (= (window-start) start))
          (should (org-fold-folded-p (line-end-position) 'outline)))
        (let ((old-time (file-attribute-modification-time (file-attributes file)))
              (text (omacs-mr-doc-test--text file)))
          (write-region (replace-regexp-in-string "\f\n\\'" "- External event.\n\f\n" text) nil file nil 'silent)
          (set-file-times file old-time))
        (should (omacs-mr-doc-changed-p buffer))
        (should-error (omacs-mr-doc-set-state buffer "I1" 'skip) :type 'omacs-mr-doc-error)
        (should (omacs-mr-doc-append-history buffer "Arrived asynchronously." omacs-mr-doc-test--time t))
        (should (string-search "External event." (omacs-mr-doc-test--text file)))
        (should-not (omacs-mr-doc-changed-p buffer))
        (should-not (buffer-modified-p))
        (should (zerop saves))))))

(ert-deftest omacs-mr-doc-test-broken-and-newer ()
  (omacs-mr-doc-test--with-review (file)
    (let ((text (omacs-mr-doc-test--text file)))
      (write-region (replace-regexp-in-string "^:FORMAT: 1$" ":FORMAT: 2" text) nil file nil 'silent)
      (let ((doc (omacs-mr-doc-read file)))
        (should (= 2 (plist-get doc :format)))
        (should (= 2 (plist-get doc :line)))
        (should (string-search "newer" (plist-get doc :error))))
      (should-error (omacs-mr-doc-append-history file "Refuse" nil t) :type 'omacs-mr-doc-error)
      (write-region (replace-regexp-in-string "^\\* Issues$" "* Missing" text) nil file nil 'silent)
      (should (string-search "Expected heading Issues" (plist-get (omacs-mr-doc-read file) :error)))
      (write-region (concat text "Not the form feed.\n") nil file nil 'silent)
      (should (string-search "form feed" (plist-get (omacs-mr-doc-read file) :error)))
      (should-error (omacs-mr-doc-append-history file "Refuse" nil t) :type 'omacs-mr-doc-error))))

(ert-deftest omacs-mr-doc-test-local-and-send-lock ()
  (omacs-mr-doc-test--with-review (_file)
    (let* ((directory (omacs-mr-doc-state-directory omacs-mr-doc-test--ref))
           (lock (expand-file-name "send.lock" directory))
           (interlock (expand-file-name ".#send.lock" directory))
           (data '(:repo "/a/repo" :worktree "/a/review" :fork-answer t)))
      (should (= #o700 (file-modes directory)))
      (should-not (omacs-mr-doc-read-local omacs-mr-doc-test--ref))
      (should (equal data (omacs-mr-doc-write-local omacs-mr-doc-test--ref data)))
      (should (equal data (omacs-mr-doc-read-local omacs-mr-doc-test--ref)))
      (let ((first (omacs-mr-doc-acquire-send-lock omacs-mr-doc-test--ref)))
        (unwind-protect
            (progn
              (should (equal (format "%d\n" (emacs-pid)) (omacs-mr-doc-test--text lock)))
              (should-error (omacs-mr-doc-acquire-send-lock omacs-mr-doc-test--ref) :type 'omacs-mr-doc-error))
          (omacs-mr-doc-release-send-lock first)))
      (should-not (file-exists-p lock))
      (should-not (file-symlink-p interlock))
      (write-region "2147483647\n" nil lock nil 'silent)
      (make-symbolic-link (format "%s@%s.2147483647" (user-login-name) (system-name)) interlock)
      (let ((second (omacs-mr-doc-acquire-send-lock omacs-mr-doc-test--ref)))
        (unwind-protect (should (equal (format "%d\n" (emacs-pid)) (omacs-mr-doc-test--text lock)))
          (omacs-mr-doc-release-send-lock second))))))

(ert-deftest omacs-mr-doc-test-later-round-places ()
  (omacs-mr-doc-test--with-review (file)
    (let ((bare (omacs-mr-doc-test--issue :walkthrough nil :flow nil :suggestion nil :code nil)))
      (omacs-mr-doc-write-round
       file (omacs-mr-doc-test--round (list bare (append '(:path "before/z.py") bare))) #'omacs-mr-doc-test--valid)
      (omacs-mr-doc-set-state file "I2" 'skip)
      (omacs-mr-doc-carry-issue file "I1" '(:placed moved))
      (omacs-mr-doc-carry-issue file "I2" '(:placed moved))
      (should (equal "app/uploader.py" (plist-get (omacs-mr-doc-test--first file) :path)))
      (should (eq 'moved (plist-get (omacs-mr-doc-test--first file) :placed)))
      (omacs-mr-doc-set-properties file (list :head omacs-mr-doc-test--new-head))
      (should (equal '("I3") (omacs-mr-doc-write-round
                             file (omacs-mr-doc-test--round
                                   (list bare) :number 2 :head omacs-mr-doc-test--new-head
                                   :previous '((:id "I1" :status open :note "New location" :path "new.py"
                                                     :line-start 3 :line-end 4 :code "diff at new.py")
                                               (:id "I2" :status open :note "Outside this version"
                                                     :path "touch.py" :line-start 99 :line-end 999)))
                             #'omacs-mr-doc-test--valid)))
      (pcase-let ((`(,first ,second ,third) (plist-get (omacs-mr-doc-test--read file) :issues)))
        (should (equal "new.py" (plist-get first :path)))
        (should (= 3 (plist-get first :line-start)))
        (should-not (plist-get first :placed))
        (should (equal "open at c81e2f4" (plist-get first :later)))
        (should (equal "diff at new.py" (plist-get first :code)))
        (should (eq 'SKIP (plist-get second :state)))
        (should (eq 'moved (plist-get second :placed)))
        (should (equal "before/z.py" (plist-get second :path)))
        (should (equal "I3" (plist-get third :id)))))))

(ert-deftest omacs-mr-doc-test-amend-flow-preserves-pinned-steps ()
  (omacs-mr-doc-test--with-review (file)
    (omacs-mr-doc-write-round file (omacs-mr-doc-test--round (list (omacs-mr-doc-test--issue))) #'omacs-mr-doc-test--valid)
    (let ((steps (plist-get (omacs-mr-doc-test--first file) :walkthrough))
          (flow "1. This flow is not a separate walkthrough step"))
      (omacs-mr-doc-set-properties file (list :head omacs-mr-doc-test--new-head))
      (omacs-mr-doc-write-issue file (list :id "I1" :flow flow)
                                (lambda (&rest _) (ert-fail "Flow amendment looked up old steps")))
      (let ((updated (omacs-mr-doc-test--first file)))
        (should (equal flow (plist-get updated :flow)))
        (should (equal steps (plist-get updated :walkthrough)))))))

(provide 'omacs-mr-doc-test)
;;; omacs-mr-doc-test.el ends here
