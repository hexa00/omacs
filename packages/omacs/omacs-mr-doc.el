;;; omacs-mr-doc.el --- Org store for merge request reviews  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Antoine Tremblay
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; All names below have the prefix `omacs-mr-doc-'.  FILE is a path or a
;; visiting buffer.  Writers signal `omacs-mr-doc-error' for refused edits,
;; broken documents or unknown ids, and propagate file errors.  A non-nil
;; REFRESH re-reads an externally changed file before writing; otherwise an
;; edit is refused.  `omacs-mr-doc-follow-function' is called in the review
;; buffer with (COMMIT PATH FIRST LAST) and must check the commit and place.
;;
;; directory () -> expanded store directory; path (REF) -> document path;
;; state-directory (REF) -> expanded, created private state directory.  REF
;; is (:host STRING :project STRING :iid INTEGER); invalid refs signal.
;; read-local (REF) -> local.eld plist or nil; write-local (REF DATA) -> DATA.
;; read-data (FILE) / write-data (FILE DATA) read or atomically replace one
;; Lisp value in a machine-local state file.
;; write-private-file (FILE TEXT) atomically writes UTF-8 text with mode 600.
;; acquire-send-lock (REF) -> opaque lock token, or signals when locked;
;; release-send-lock (TOKEN) releases only that acquisition.
;;
;; A place has :path, :line-start and :line-end.  It is checked against the
;; specified commit by a caller-supplied VALIDATE function (PATH FIRST LAST).
;; A nil validator means no place is known valid.  Data may include :code
;; (the diff text), and a walkthrough step has :claim, :note, a place,
;; :code (verbatim code, nil when absent) and :language (default "text").
;; A round is (:number N :head SHA :time TIME :summary STRING :verdict STRING
;; :positives STRINGS :issues ISSUES :previous RESULTS :duration SECONDS
;; :cost NUMBER :call-id STRING :agent-source STRING).  A previous result
;; has :id, :status (open, fixed or obsolete), :note and optional place/code.
;; TIME is an Emacs time value or an inactive timestamp string; nil is now.
;;
;; create (REF METADATA) -> file path (does not overwrite).  METADATA has
;; :label, :title, :project-id, :web-url, :triple (:base :start :head),
;; :author (username string or person plist with :username), :source-branch,
;; :target-branch, :files (count), :additions, :deletions, :description and
;; :time.  set-merge-request (FILE METADATA &optional REFRESH) -> t; it does
;; not change the triple or the fixed label.
;; read (FILE &optional REFRESH) -> document plist, or (:error STRING :line N)
;; for invalid documents (also :format N when newer).  It reads a visiting
;; buffer unless REFRESH is set and the file changed.  The document has
;; :format, :mr, :label, :host, :project-id, :url, :base, :start, :head,
;; :send-floor, :title, :merge-request, :round, :summary (with :number, :head,
;; :time, :count, :summary, :verdict, :positives, :earlier), :issues, :threads
;; and :history (lines without the list marker).  Issue plists have :id,
;; :state, :severity, :title, place, :round (number or `conversation'),
;; :placed (nil, `no' or `moved'), :later, :withdrawn, :draft-id, :draft-sum,
;; :draft-by, :unconfirmed, :note-id, :discussion-id, :sent-at, :sent-by,
;; :explanation, :flow, :walkthrough, :suggestion, :code, :later-rounds,
;; :changes, :thread, :previous-comment, :comment and :begin (buffer offset).
;; :comment-path, :comment-line-start and :comment-line-end preserve the
;; place where the current comment was written, independently of the issue.
;; read-fast (FILE-PATH) -> (:head SHA :states STATES :reviewed BOOL), or nil
;; if absent.  :reviewed is non-nil after a completed round.
;; changed-p (FILE) reports disk changes since a visit/read or write.
;;
;; transition (STATE EVENT &optional HAS-COMMENT STATUS LOCKED) -> state or
;; (:error STRING).  EVENTS: skip, request, edit, drop, comment, later,
;; request-end, sent.  For `edit' the result is the state on storing; opening
;; the editor does not change it.  A WAIT with a kept comment came from DRAFT.
;; set-state (FILE ID EVENT &optional REFRESH) applies the state-only events
;; skip, request, and request-end; returns the new state.
;; write-round (FILE ROUND VALIDATE &optional REFRESH) -> new issue ids.
;; record-round-failure (FILE NUMBER REASON &optional PROSE TIME REFRESH)
;; records a failed attempt and preserves any unstructured PROSE under Summary.
;; prose-places (TEXT) -> places of file: links for the caller to resolve.
;; write-issue (FILE ISSUE VALIDATE &optional REFRESH) -> id; no :id adds an
;; OPEN conversation issue, otherwise patch its supplied fields.  The optional
;; :status is `open' (unmark), `withdrawn' (mark), or nil (leave mark alone).
;; withdraw (FILE ID WITHDRAWN &optional REFRESH) -> id; log mark/unmark.
;; store-comment (FILE ID TEXT &optional REFRESH) -> normalized text; set DRAFT
;; and keep prior Comment.  drop-comment (FILE ID &optional REFRESH) -> OPEN;
;; the caller has confirmed.  The UI enforces editor and active-send locks.
;; set-issue-properties (FILE ID PROPS &optional REFRESH) -> t.  PROPS accepts
;; :placed, :later, :draft-id, :draft-sum, :draft-by, :unconfirmed, :note-id,
;; :discussion-id, :sent-at and :sent-by; nil removes a property.
;; set-properties (FILE PROPS &optional REFRESH) -> t; accepts :base, :start,
;; :head and :send-floor.  carry-issue (FILE ID PLACE &optional REFRESH) -> t;
;; PLACE patches the place, with optional :placed.  :code replaces Code (nil
;; or absent removes it).
;; update-head (FILE TRIPLE CARRIED HISTORY &optional REFRESH) updates all
;; three commits, carries the (ID . PLACE) entries and writes HISTORY atomically.
;; set-threads (FILE OTHER SENT &optional REFRESH) -> t; OTHER is a list and
;; SENT is an alist of (ISSUE-ID . THREAD); nil thread removes that section.
;; A thread has :id, :resolved, :earlier-version, :notes; a note has :author,
;; :created-at, :body and optionally :position (place plist).  An attached
;; issue Thread keeps only the replies.  A parsed thread also has :author and
;; place derived from its heading.  mark-sent (FILE ID
;; PROPS THREAD &optional REFRESH) -> SENT, atomically recording send props
;; and thread; it clears all draft and unconfirmed props.
;; append-history (FILE TEXT &optional TIME REFRESH) -> t; timestamped entry.
;;
;; literal-block (TEXT LANGUAGE &optional INDENT) -> Org source block
;; string; literal-body (BLOCK &optional INDENT) -> exact text or signals.
;; comment-normalize (TEXT) -> stored Markdown or `omacs-mr-doc-error' with
;; offending line when applicable.  suggestion-offsets (TEXT FIRST LAST
;; ANCHOR) -> Markdown rewritten for send, unchanged without ANCHOR.
;; file-mode () starts Org with start-up actions off for reviews;
;; guard-buffer () restores the safety settings and, when loaded, the review
;; minor mode.  Both are autoloaded; neither is intended as a review command.

;;; Code:

(require 'cl-lib)
(require 'org)
(require 'org-element)
(require 'org-fold)
(require 'org-src)
(require 'omacs-sched-store)
(require 'subr-x)

(declare-function omacs-mr-review-mode "omacs-mr" (&optional arg))

(defgroup omacs-mr nil
  "Review GitLab merge requests."
  :group 'omacs)

(defcustom omacs-mr-directory nil
  "Directory of merge request reviews, or nil for reviews/ beside scheduled tasks."
  :type '(choice (const :tag "Beside scheduled tasks" nil) directory)
  :group 'omacs-mr)

;;;###autoload
(defcustom omacs-mr-state-directory "~/.local/state/omacs-mr/"
  "Directory of machine-local merge request state."
  :type 'directory
  :group 'omacs-mr)

(define-error 'omacs-mr-doc-error "Review document")
(define-error 'omacs-mr-doc--parse-error "Invalid review document" 'omacs-mr-doc-error)

(defconst omacs-mr-doc--states '(OPEN WAIT DRAFT SKIP SENT FIXED OBSOLETE))
(defconst omacs-mr-doc--todo "#+todo: OPEN WAIT DRAFT | SKIP SENT FIXED OBSOLETE")
(defconst omacs-mr-doc--sections '("Merge request" "Summary" "Issues" "Threads" "History"))
(defconst omacs-mr-doc--issue-sections
  '("Code walkthrough" "Suggested fix" "Code" "Later rounds" "Changes by the conversation"
    "Thread" "Previous comment" "Comment"))
(defconst omacs-mr-doc--priorities '((?A . critical) (?B . important) (?C . suggestion)))
(defconst omacs-mr-doc--issue-re
  (concat "^\\*\\* \\(" (mapconcat #'symbol-name omacs-mr-doc--states "\\|")
          "\\) \\[#\\([ABC]\\)\\] \\(I[1-9][0-9]*\\) \\(.+\\)$"))
(defconst omacs-mr-doc--properties
  '((:format . "FORMAT") (:mr . "MR") (:label . "LABEL") (:host . "HOST")
    (:project-id . "PROJECT_ID") (:url . "URL") (:base . "BASE") (:start . "START")
    (:head . "HEAD") (:send-floor . "SEND_FLOOR")))
(defconst omacs-mr-doc--issue-properties
  '((:path . "PATH") (:lines . "LINES") (:round . "ROUND") (:placed . "PLACED")
    (:later . "LATER") (:withdrawn . "WITHDRAWN") (:draft-id . "DRAFT_ID")
    (:draft-sum . "DRAFT_SUM") (:draft-by . "DRAFT_BY") (:unconfirmed . "UNCONFIRMED")
    (:note-id . "NOTE_ID") (:discussion-id . "DISCUSSION_ID") (:sent-at . "SENT_AT")
    (:sent-by . "SENT_BY") (:comment-path . "COMMENT_PATH")
    (:comment-line-start . "COMMENT_LINE_START") (:comment-line-end . "COMMENT_LINE_END")))
(defconst omacs-mr-doc--footer "\f\n")
(defconst omacs-mr-doc--sha-re "\\(?:[0-9a-f]\\{40\\}\\|[0-9a-f]\\{64\\}\\)")
(defconst omacs-mr-doc--round-intro-re
  "Round \\([1-9][0-9]*\\) at ~\\([0-9a-f]+\\)~, \\(\\[[^]\n]+\\]\\): \\([0-9]+\\) issue")
(defvar omacs-mr-doc-follow-function nil
  "Function called with COMMIT, PATH, FIRST and LAST for a review link.")
(defvar-local omacs-mr-doc--stamp nil)
(put 'omacs-mr-doc--stamp 'permanent-local t)
(defvar omacs-mr-doc--locks (make-hash-table :test #'equal))

(defun omacs-mr-doc--refuse (message &rest args)
  "Refuse an operation with MESSAGE formatted using ARGS."
  (signal 'omacs-mr-doc-error (list (apply #'format message args))))

(defun omacs-mr-doc-directory ()
  "Return the expanded review store directory."
  (file-name-as-directory
   (expand-file-name (or omacs-mr-directory
                         (expand-file-name "reviews/" (file-name-directory
                                                       (directory-file-name
                                                        (expand-file-name omacs-sched-directory))))))))

(defun omacs-mr-doc--relative-name (ref)
  "Return the relative stem for the merge request REF."
  (let ((host (plist-get ref :host))
        (project (plist-get ref :project))
        (iid (plist-get ref :iid)))
    (unless (and (stringp host) (string-match-p "\\`[[:alnum:]][[:alnum:].:-]*\\'" host)
                 (stringp project)
                 (string-match-p "\\`[[:alnum:]_.-]+\\(?:/[[:alnum:]_.-]+\\)+\\'" project)
                 (not (cl-intersection '("." "..") (split-string project "/") :test #'equal))
                 (integerp iid) (> iid 0))
      (omacs-mr-doc--refuse "Invalid merge request reference: %S" ref))
    (format "%s/%s/%d" host project iid)))

(defun omacs-mr-doc-path (ref)
  "Return the review document path for REF."
  (expand-file-name (concat (omacs-mr-doc--relative-name ref) ".mr.org") (omacs-mr-doc-directory)))

(defun omacs-mr-doc-state-directory (ref)
  "Return the state directory of REF, creating it privately if needed."
  (let ((path (expand-file-name (omacs-mr-doc--relative-name ref) omacs-mr-state-directory)))
    (with-file-modes #o700 (make-directory path t))
    (file-name-as-directory path)))

(defun omacs-mr-doc--atomic-write (file text replace &optional mode)
  "Write TEXT, or the current buffer if nil, atomically to FILE.
REPLACE permits overwriting.  MODE overrides the existing file's mode."
  (let ((temporary (make-temp-file (expand-file-name ".omacs-mr-" (file-name-directory file))))
        (coding-system-for-write 'utf-8-unix)
        (write-region-annotate-functions nil)
        (write-region-post-annotation-function nil))
    (unwind-protect
        (progn
          (write-region text nil temporary nil 'silent)
          (when-let* ((modes (or mode (and replace (file-modes file)))))
            (set-file-modes temporary modes))
          (rename-file temporary file replace)
          (setq temporary nil))
      (when temporary (delete-file temporary)))))

(defun omacs-mr-doc-write-private-file (file text)
  "Atomically write UTF-8 TEXT with mode 600 to FILE."
  (omacs-mr-doc--atomic-write file text t #o600))

(defun omacs-mr-doc-read-data (file)
  "Read one Lisp value from machine-local state FILE, or nil if absent."
  (when (file-exists-p file)
    (with-temp-buffer
      (insert-file-contents file)
      (let ((value (let ((read-circle nil)) (read (current-buffer)))))
        (skip-chars-forward " \t\r\n")
        (unless (eobp)
          (omacs-mr-doc--refuse "Invalid machine-local state in %s" file))
        value))))

(defun omacs-mr-doc-write-data (file data)
  "Write DATA atomically to machine-local state FILE and return DATA."
  (omacs-mr-doc-write-private-file file (concat (prin1-to-string data) "\n"))
  data)

(defun omacs-mr-doc-read-local (ref)
  "Read REF's local.eld plist, or return nil if absent."
  (let* ((file (expand-file-name "local.eld" (omacs-mr-doc-state-directory ref)))
         (value (omacs-mr-doc-read-data file)))
    (unless (plistp value)
      (omacs-mr-doc--refuse "Invalid local state in %s" file))
    value))

(defun omacs-mr-doc-write-local (ref data)
  "Write local state plist DATA for REF and return DATA."
  (omacs-mr-doc-write-data (expand-file-name "local.eld" (omacs-mr-doc-state-directory ref)) data))

(defun omacs-mr-doc-acquire-send-lock (ref)
  "Acquire REF's send lock, or signal if this or another live Emacs holds it."
  (let* ((path (expand-file-name "send.lock" (omacs-mr-doc-state-directory ref)))
         (lock-file-name-transforms nil)
         (create-lockfiles t)
         (token (list path))
         acquired)
    (when (gethash path omacs-mr-doc--locks)
      (omacs-mr-doc--refuse "A send or settling is already under way"))
    ;; The Emacs interlock serializes ownership, including stale takeover.
    ;; Keep the documented send.lock as an owner record, not the interlock.
    (cl-letf (((symbol-function 'ask-user-about-lock)
               (lambda (_file owner) (omacs-mr-doc--refuse "Review send is locked by %s" owner))))
      (lock-file path))
    (unless (eq (file-locked-p path) t)
      (omacs-mr-doc--refuse "Could not lock this review for sending"))
    (unwind-protect
        (progn
          (omacs-mr-doc--atomic-write path (format "%d\n" (emacs-pid)) t)
          (puthash path token omacs-mr-doc--locks)
          (setq acquired t)
          token)
      (unless acquired (unlock-file path)))))

(defun omacs-mr-doc-release-send-lock (token)
  "Release the send lock associated with TOKEN."
  (let ((path (car token))
        (lock-file-name-transforms nil))
    (when (eq token (gethash path omacs-mr-doc--locks))
      (unwind-protect
          (when (eq (file-locked-p path) t)
            (delete-file path))
        (unlock-file path)
        (remhash path omacs-mr-doc--locks)))))

(defun omacs-mr-doc--store-buffer-p ()
  "Return non-nil for a local review file in the configured store."
  (and buffer-file-name
       (not (file-remote-p buffer-file-name))
       (string-match-p "/[0-9]+\\.mr\\.org\\'" buffer-file-name)
       (file-in-directory-p buffer-file-name (omacs-mr-doc-directory))))

;;;###autoload
(defun omacs-mr-doc-guard-buffer ()
  "Restore Org confirmations and read-only mode for reviews in the store."
  (when (omacs-mr-doc--store-buffer-p)
    (setq-local org-confirm-babel-evaluate t
                org-link-elisp-confirm-function #'yes-or-no-p
                org-link-shell-confirm-function #'yes-or-no-p
                org-link-elisp-skip-confirm-regexp ""
                org-link-shell-skip-confirm-regexp ""
                untrusted-content t
                local-enable-local-variables nil
                buffer-read-only t)
    (buffer-disable-undo)
    (unless omacs-mr-doc--stamp (omacs-mr-doc--record-stamp))
    (when (fboundp 'omacs-mr-review-mode)
      (omacs-mr-review-mode 1))))

;;;###autoload
(progn
  (defun omacs-mr-doc--org-guard-h ()
    "Load the review guard only for a file named like a review document."
    (when (and buffer-file-name
               (string-match-p "/[0-9]+\\.mr\\.org\\'" buffer-file-name))
      (omacs-mr-doc-guard-buffer)))
  (add-hook 'org-mode-hook #'omacs-mr-doc--org-guard-h))

;;;###autoload
(defun omacs-mr-doc-file-mode ()
  "Start Org without start-up actions for review documents in the store."
  (if (omacs-mr-doc--store-buffer-p)
      (let ((org-inhibit-startup t)
            (org-startup-options nil))
        (org-mode))
    (org-mode)))

;;;###autoload
(add-to-list 'auto-mode-alist '("/[0-9]+\\.mr\\.org\\'" . omacs-mr-doc-file-mode))
;;;###autoload
(add-to-list 'inhibit-local-variables-regexps "/[0-9]+\\.mr\\.org\\'")

(defun omacs-mr-doc-transition (state event &optional has-comment status locked)
  "Return the resulting STATE for EVENT, or (:error STRING).
HAS-COMMENT distinguishes the predecessor of WAIT and the destination of an
undone skip.  STATUS is the status reported by a later round.  LOCKED means
keys and model events on this issue cannot change it."
  (cond
   ((not (memq state omacs-mr-doc--states)) (list :error "Unknown issue state"))
   ((and locked (not (memq event '(request-end sent later))))
    (list :error "This issue is locked by a send"))
   ((and (eq state 'WAIT) (eq event 'request-end)) (if has-comment 'DRAFT 'OPEN))
   ((eq event 'request-end) state)
   ((eq event 'later)
    (cond ((memq state '(FIXED OBSOLETE)) (list :error "This issue is already closed"))
          ((not (memq status '(open fixed obsolete))) (list :error "Unknown later status"))
          ((or (eq state 'SKIP) (eq status 'open)) state)
          ((eq status 'fixed) 'FIXED)
          (t 'OBSOLETE)))
   ((and (eq state 'DRAFT) (eq event 'sent)) 'SENT)
   ((and (eq event 'skip) (memq state '(OPEN WAIT DRAFT))) 'SKIP)
   ((and (eq event 'skip) (eq state 'SKIP)) (if has-comment 'DRAFT 'OPEN))
   ((and (eq event 'request) (memq state '(OPEN DRAFT))) 'WAIT)
   ((and (eq event 'request) (eq state 'WAIT)) (list :error "A comment request is under way"))
   ((and (eq event 'edit) (memq state '(OPEN DRAFT))) 'DRAFT)
   ((and (eq event 'drop) (eq state 'DRAFT)) 'OPEN)
   ((and (eq event 'comment) (memq state '(OPEN WAIT DRAFT))) 'DRAFT)
   ((eq state 'SKIP) (list :error "Take the skip back first"))
   (t (list :error (format "%s is not allowed for a %s issue" event state)))))

(defun omacs-mr-doc--fence-line (line)
  "Return (DELIMITER . INFO) for a Markdown fence candidate LINE, or nil."
  (let ((case-fold-search nil))
    (when (string-match "\\` \\{0,3\\}\\(`\\{3,\\}\\|~\\{3,\\}\\)\\(.*\\)\\'" line)
      (cons (match-string 1 line) (match-string 2 line)))))

(defun omacs-mr-doc--fence-close-p (candidate delimiter)
  "Return non-nil when CANDIDATE closes the Markdown fence DELIMITER."
  (and candidate (string-prefix-p delimiter (car candidate))
       (string-match-p "\\`[ \t]*\\'" (cdr candidate))))

(defun omacs-mr-doc--fence-open-p (candidate)
  "Return non-nil when CANDIDATE opens a Markdown fence."
  (and candidate (or (= (aref (car candidate) 0) ?~)
                     (not (string-search "`" (cdr candidate))))))

(defun omacs-mr-doc-comment-normalize (text)
  "Return TEXT in the form kept by GitLab, or signal with the offending line."
  (let* ((body (string-trim-right (string-replace "\r" "" text) "[ \t\n\f\v]+"))
         (case-fold-search nil)
         (fence-indent 0)
         delimiter uncertain-fence html)
    (when (string-empty-p body) (omacs-mr-doc--refuse "The comment is empty"))
    (cl-loop for line in (split-string body "\n") for number from 1 do
             (when (string-search "\0" line)
               (omacs-mr-doc--refuse "NUL in comment on line %d" number))
             (let* ((blank (string-match-p "\\`[ \t]*\\'" line))
                    (indent (unless blank (string-match "[^ ]" line)))
                    (candidate (unless blank (omacs-mr-doc--fence-line line))))
               (when (and delimiter indent (< indent fence-indent))
                 ;; A list item may have ended.  Until the closing fence,
                 ;; do not assume that any subsequent line is code.
                 (setq uncertain-fence t))
               (cond
                (blank (setq html nil))
                ((and (or (not delimiter) uncertain-fence)
                      (string-match-p "\\`[ \t]*<" line))
                 (setq html t)))
               (cond
                (delimiter
                 (when (omacs-mr-doc--fence-close-p candidate delimiter)
                   (setq delimiter nil uncertain-fence nil)))
                ((and (not html) (omacs-mr-doc--fence-open-p candidate))
                 (setq delimiter (car candidate) fence-indent indent)))
               (when (and (or (not delimiter) uncertain-fence)
                          (string-match-p "\\`[ \t]*/[A-Za-z]" line))
                 (omacs-mr-doc--refuse "GitLab quick action on comment line %d" number))))
    body))

(defun omacs-mr-doc-suggestion-offsets (text first last anchor)
  "Rewrite bare suggestion fences in TEXT for FIRST..LAST at ANCHOR.
An absent ANCHOR leaves the comment unpositioned and TEXT unchanged."
  (if (not anchor) text
    (let (delimiter changed)
      (let ((lines
             (mapcar (lambda (line)
                       (let ((candidate (omacs-mr-doc--fence-line line)))
                         (cond (delimiter
                                (when (omacs-mr-doc--fence-close-p candidate delimiter)
                                  (setq delimiter nil))
                                line)
                               ((omacs-mr-doc--fence-open-p candidate)
                                (setq delimiter (car candidate))
                                (if (equal (string-trim (cdr candidate)) "suggestion")
                                    (let ((end (1+ (string-match "suggestion" line))))
                                      (setq changed t)
                                      (setq end (+ end (1- (length "suggestion"))))
                                      (concat (substring line 0 end)
                                              (format ":-%d+%d" (- anchor first) (- last anchor))
                                              (substring line end)))
                                  line))
                               (t line))))
                     (split-string text "\n"))))
        (if changed (string-join lines "\n") text)))))

(defun omacs-mr-doc-literal-block (text language &optional indent)
  "Encode TEXT as an Org source block with LANGUAGE and optional INDENT spaces."
  (let ((padding (make-string (or indent 0) ?\s))
        (language (if (string-match-p "\\`[A-Za-z0-9+_-]+\\'" language) language "text")))
    (concat padding "#+begin_src " language (when (equal language "markdown") " -i") "\n"
            (let ((escaped (org-escape-code-in-string text)))
              (if (zerop (length padding)) escaped
                (replace-regexp-in-string "^" padding escaped t t)))
            "\n" padding "#+end_src\n")))

(defun omacs-mr-doc-literal-body (block &optional indent)
  "Decode source or example BLOCK, removing any INDENT and one framing LF."
  (let ((value (org-element-property :value block)))
    (unless (and (memq (org-element-type block) '(src-block example-block))
                 (stringp value) (string-suffix-p "\n" value))
      (omacs-mr-doc--bad (org-element-property :begin block) "Expected a framed literal block"))
    (let ((body (substring value 0 -1)))
      (if indent (replace-regexp-in-string (format "^ \\{%d\\}" indent) "" body) body))))

(defun omacs-mr-doc--lines (first last)
  "Format FIRST and LAST as an Org line range."
  (if (= first last) (number-to-string first) (format "%d-%d" first last)))

(defun omacs-mr-doc--parse-lines (text)
  "Return (FIRST . LAST) for a line range TEXT, or nil."
  (when (and text (string-match "\\`\\([1-9][0-9]*\\)\\(?:-\\([1-9][0-9]*\\)\\)?\\'" text))
    (let* ((first (string-to-number (match-string 1 text)))
           (last (string-to-number (or (match-string 2 text) (match-string 1 text)))))
      (when (<= first last) (cons first last)))))

(defun omacs-mr-doc--safe-short-p (text)
  "Return non-nil if TEXT has no active Org or line delimiters."
  (not (or (string-match-p "[[:cntrl:]]\\|\\[\\[\\|<[0-9]\\|\\(?:^\\|[ \t]\\):[[:alnum:]_@#%:]+:[ \t]*\\'" text)
           (omacs-sched-store-screen text))))

(defun omacs-mr-doc--valid-path-p (path)
  "Return non-nil if PATH can be represented as an inside-repository path."
  (and (stringp path) (not (string-empty-p path))
       (not (or (file-name-absolute-p path) (file-remote-p path)
                (string-prefix-p "~" path) (string-match-p "[][\\\\]" path)
                (member ".." (split-string path "/"))))
       (omacs-mr-doc--safe-short-p path)))

(defun omacs-mr-doc--valid-place-p (path first last validate)
  "Check PATH and range FIRST..LAST with VALIDATE after lexical checks."
  (and (omacs-mr-doc--valid-path-p path) (integerp first) (integerp last)
       (<= 1 first last) validate (funcall validate path first last)))

(defun omacs-mr-doc--link (commit path lines description)
  "Format the checked code place COMMIT, PATH, LINES and DESCRIPTION."
  (format "[[omacs-mr:%s:%s::%s][%s]]" commit path
          (omacs-mr-doc--lines (car lines) (cdr lines)) description))

(defun omacs-mr-doc--link-target (target)
  "Parse TARGET into (COMMIT PATH FIRST LAST), or nil for an invalid place."
  (let ((case-fold-search nil))
    (when (string-match (concat "\\`\\(" omacs-mr-doc--sha-re "\\):\\(.+\\)::\\([0-9-]+\\)\\'") target)
      (let ((commit (match-string 1 target))
            (path (match-string 2 target))
            (lines (omacs-mr-doc--parse-lines (match-string 3 target))))
        (when (and lines (omacs-mr-doc--valid-path-p path))
          (list commit path (car lines) (cdr lines)))))))

(defun omacs-mr-doc--follow (target _arg)
  "Follow TARGET through the active review's function; ignore _ARG."
  (let ((place (omacs-mr-doc--link-target target)))
    (cond ((not place) (user-error "Invalid review code location"))
          (omacs-mr-doc-follow-function (apply omacs-mr-doc-follow-function place))
          (t (message "No code view is available for this review")))))

(org-link-set-parameters "omacs-mr" :follow #'omacs-mr-doc--follow)

;;; Rendering text

(defconst omacs-mr-doc--file-link-re "\\[\\[file:\\([^]\n]+\\)::\\([0-9-]+\\)\\]\\[\\([^]\n]*\\)\\]\\]")

(defun omacs-mr-doc-prose-places (text)
  "Return places from the file links in TEXT, in encounter order."
  (let ((start 0) (case-fold-search nil) places)
    (save-match-data
      (while (and text (string-match omacs-mr-doc--file-link-re text start))
        (let ((path (match-string 1 text))
              (range (match-string 2 text)))
          (setq start (match-end 0))
          (when-let* ((lines (omacs-mr-doc--parse-lines range))
                      ((omacs-mr-doc--valid-path-p path)))
            (push (list :path path :line-start (car lines) :line-end (cdr lines)) places)))))
    (nreverse places)))

(defun omacs-mr-doc--heading-in-text-p (text)
  "Return non-nil when a line of TEXT could start an Org heading."
  (string-match-p "^\\*+[ \t]" text))

(defun omacs-mr-doc--short (text name originals &optional title)
  "Return safe TEXT or a replacement, accumulating unsafe originals in ORIGINALS.
NAME identifies the original; TITLE limits a safe title to 100 characters."
  (let* ((text (or text ""))
         (shown (if (and title (> (length text) 100)) (substring text 0 100) text)))
    (if (and (omacs-mr-doc--safe-short-p text) (omacs-mr-doc--safe-short-p shown)
             (not (omacs-mr-doc--heading-in-text-p shown)))
        shown
      (push (cons name text) (car originals))
      "(see below)")))

(defun omacs-mr-doc--originals (originals)
  "Render the saved short strings in ORIGINALS as named literal examples."
  (mapconcat (lambda (pair)
               (concat "#+name: omacs-mr-" (car pair) "\n"
                       (omacs-sched-store-example-block (cdr pair)) "\n"))
             (reverse (car originals)) ""))

(defun omacs-mr-doc--verbatim (text)
  "Wrap TEXT in Org verbatim markers when it contains no such marker."
  (if (string-search "=" text)
      (if (string-search "~" text) text (concat "~" text "~"))
    (concat "=" text "=")))

(defun omacs-mr-doc--screen (text)
  "Return screening findings for prose TEXT with generated links removed."
  (let ((findings (omacs-sched-store-screen text)))
    (when (omacs-mr-doc--heading-in-text-p text) (push "heading" findings))
    (when (string-match-p "[\0\f\v\r]" text) (push "control character" findings))
    (when (string-match-p "^\\(?:\\*Verdict\\.\\*\\|\\*Positives\\.\\*\\|Screened Org: \\|# omacs-mr:\\)" text)
      (push "reserved line" findings))
    findings))

(defun omacs-mr-doc--prose (text commit validate)
  "Screen TEXT and render code locations for COMMIT checked by VALIDATE."
  (if (or (not text) (string-empty-p text)) ""
    (let ((case-fold-search nil) (start 0) checked rendered originals)
      (while (and commit (string-match omacs-mr-doc--file-link-re text start))
        (let* ((prefix (substring text start (match-beginning 0)))
               (next (match-end 0))
               (path (match-string 1 text))
               (range (match-string 2 text))
               (description (match-string 3 text))
               (lines (omacs-mr-doc--parse-lines range)))
          (setq start next)
          (push prefix checked)
          (push prefix rendered)
          (if (and lines (omacs-mr-doc--valid-place-p path (car lines) (cdr lines) validate))
              (let ((short (omacs-mr-doc--short description "link-text" (list nil))))
                (unless (equal short description) (push description originals))
                (push (omacs-mr-doc--link commit path lines short) rendered)
                (push "code location" checked))
            (let* ((short-name (omacs-mr-doc--short description "link-text" (list nil)))
                   (short-path (omacs-mr-doc--short path "path" (list nil)))
                   (plain (concat short-name " " (omacs-mr-doc--verbatim (concat short-path ":" range)))))
              (unless (equal short-name description) (push description originals))
              (unless (equal short-path path) (push path originals))
              (push plain rendered)
              (push plain checked)))))
      (let* ((suffix (substring text start))
             (findings (omacs-mr-doc--screen (string-join (nreverse (cons suffix checked)) ""))))
        (if findings
            (concat "Screened Org: " (string-join findings ", ") "\n\n"
                    (omacs-sched-store-example-block text))
          (let ((result (string-join (nreverse (cons suffix rendered)) "")))
            (if originals
                (concat result "\n\n"
                        (mapconcat #'omacs-sched-store-example-block (nreverse originals) "\n"))
              result)))))))

(defun omacs-mr-doc--timestamp (&optional time)
  "Format TIME or the current time as an inactive Org timestamp."
  (if (stringp time)
      (progn
        (unless (string-match-p "\\`\\[[0-9][^]\n\r]*\\]\\'" time)
          (omacs-mr-doc--refuse "Invalid timestamp %S" time))
        time)
    (let ((system-time-locale "C"))
      (format-time-string "[%Y-%m-%d %a %H:%M]" time))))

(defun omacs-mr-doc--short-sha (sha)
  "Return the display abbreviation of SHA."
  (substring sha 0 (min 7 (length sha))))

(defun omacs-mr-doc--number (value)
  "Parse a nonnegative integer VALUE, or return nil."
  (and value (string-match-p "\\`[0-9]+\\'" value) (string-to-number value)))

(defun omacs-mr-doc--drawer (properties keys)
  "Render the non-nil PROPERTIES from the ordered KEYS map."
  (concat ":PROPERTIES:\n"
          (mapconcat (lambda (key)
                       (when-let* ((value (plist-get properties (car key))))
                         (format ":%s: %s\n" (cdr key) (omacs-mr-doc--property-text value))))
                     keys "")
          ":END:\n"))

(defun omacs-mr-doc--property-text (value)
  "Render VALUE for a single property line."
  (let ((text (format "%s" value)))
    (when (string-match-p "[[:cntrl:]]" text)
      (omacs-mr-doc--refuse "Invalid line break or control character in property value"))
    text))

(defun omacs-mr-doc--username (author)
  "Return the username in AUTHOR, or AUTHOR if it is already a string."
  (if (stringp author) author (or (plist-get author :username) (plist-get author :name) "unknown")))

(defun omacs-mr-doc--merge-request-text (metadata)
  "Return the document title and Merge request body for METADATA."
  (let* ((originals (list nil))
         (title (omacs-mr-doc--short (plist-get metadata :title) "title" originals t))
         (author (omacs-mr-doc--short (omacs-mr-doc--username (plist-get metadata :author))
                                     "author" originals))
         (source (omacs-mr-doc--short (plist-get metadata :source-branch) "source-branch" originals))
         (target (omacs-mr-doc--short (plist-get metadata :target-branch) "target-branch" originals))
         (time (omacs-mr-doc--timestamp (plist-get metadata :time))))
    (cons title
          (concat (omacs-mr-doc--originals originals)
                  (format "~%s~ wants to merge ~%s~ into ~%s~. %d files, +%d −%d. Read %s.\n"
                          author source target (or (plist-get metadata :files) 0)
                          (or (plist-get metadata :additions) 0) (or (plist-get metadata :deletions) 0)
                          time)
                  (omacs-mr-doc-literal-block (or (plist-get metadata :description) "") "markdown")
                  "\n"))))

(defun omacs-mr-doc-create (ref metadata)
  "Create REF's review using METADATA and return its path without overwriting."
  (let* ((file (omacs-mr-doc-path ref))
         (iid (plist-get ref :iid))
         (project (plist-get ref :project))
         (triple (plist-get metadata :triple))
         (properties (append
                      (list :format 1 :mr (format "%s!%d" project iid)
                            :label (or (plist-get metadata :label)
                                       (format "%s!%d" (file-name-nondirectory project) iid))
                            :host (plist-get ref :host) :project-id (plist-get metadata :project-id)
                            :url (plist-get metadata :web-url)) triple))
         (section (omacs-mr-doc--merge-request-text metadata)))
    (dolist (key '(:base :start :head))
      (when-let* ((sha (plist-get triple key))) (omacs-mr-doc--check-sha sha)))
    (make-directory (file-name-directory file) t)
    (omacs-mr-doc--atomic-write
     file
     (concat (omacs-mr-doc--drawer properties omacs-mr-doc--properties)
             (format "#+title: !%d %s\n%s\n\n" iid (car section) omacs-mr-doc--todo)
             "* Merge request\n" (cdr section)
             "* Summary\n\n* Issues\n\n* Threads\n\n* History\n"
             (omacs-mr-doc--history-text
              (if-let* ((head (plist-get triple :head)))
                  (format "Opened at ~%s~." (omacs-mr-doc--short-sha head))
                "Opened.") (plist-get metadata :time))
             omacs-mr-doc--footer)
     nil)
    file))

(defun omacs-mr-doc--indent (text width)
  "Indent every nonempty line of TEXT by WIDTH spaces."
  (replace-regexp-in-string "^\\(.\\)" (concat (make-string width ?\s) "\\1") text))

(defun omacs-mr-doc--excerpt (code)
  "Return (SHOWN . OMITTED) for at most 20 lines of CODE."
  (let* ((lines (split-string (string-remove-suffix "\n" code) "\n"))
         (count (length lines)))
    (if (<= count 20) (cons (string-remove-suffix "\n" code) 0)
      (cons (string-join (seq-take lines 20) "\n") (- count 20)))))

(defun omacs-mr-doc--render-step (step number commit validate)
  "Render walkthrough STEP NUMBER for COMMIT with place validator VALIDATE."
  (let* ((originals (list nil))
         (claim (omacs-mr-doc--short (plist-get step :claim) "claim" originals))
         (path (plist-get step :path))
         (first (plist-get step :line-start))
         (last (plist-get step :line-end))
         (code (plist-get step :code))
         (placed (and code (omacs-mr-doc--valid-place-p path first last validate)))
         (indent (+ 2 (length (number-to-string number))))
         (note (omacs-mr-doc--prose (plist-get step :note) commit validate)))
    (concat (format "%d. *%s*" number claim)
            (when placed
              (concat " " (omacs-mr-doc--link commit path (cons first last)
                                              (concat (file-name-nondirectory path) ":"
                                                      (omacs-mr-doc--lines first last)))))
            "\n"
            (omacs-mr-doc--indent (omacs-mr-doc--originals originals) indent)
            (when placed
              (pcase-let ((`(,shown . ,omitted) (omacs-mr-doc--excerpt code)))
                (concat (omacs-mr-doc-literal-block shown (or (plist-get step :language) "text") indent)
                        (unless (zerop omitted)
                          (format "%s%d more lines not shown.\n" (make-string indent ?\s) omitted)))))
            (unless (string-empty-p note) (concat (omacs-mr-doc--indent note indent) "\n")))))

(defun omacs-mr-doc--subsection-text (name body)
  "Render issue subsection NAME if BODY has content."
  (when (and body (not (string-empty-p body)))
    (concat "*** " name "\n" (string-remove-suffix "\n" body) "\n\n")))

(defun omacs-mr-doc--issue-title (id state severity title)
  "Format a heading for issue ID with STATE, SEVERITY and TITLE."
  (let ((priority (car (rassq severity omacs-mr-doc--priorities))))
    (unless priority (omacs-mr-doc--refuse "Invalid severity: %S" severity))
    (when (string-empty-p title) (omacs-mr-doc--refuse "Issue %s has an empty title" id))
    (format "** %s [#%c] %s %s\n" state priority id title)))

(defun omacs-mr-doc--place-line (path lines)
  "Return the visible location line for PATH and LINES."
  (when path (concat (omacs-mr-doc--verbatim (concat path ":" lines)) "\n\n")))

(defun omacs-mr-doc--issue-place (issue validate originals)
  "Check ISSUE's place with VALIDATE and collect unsafe paths in ORIGINALS.
Return a plist containing :path, Org :lines, :placed and :code."
  (let* ((path (plist-get issue :path))
         (first (plist-get issue :line-start))
         (last (plist-get issue :line-end))
         (show (and (omacs-mr-doc--valid-path-p path) (integerp first) (integerp last)
                    (<= 1 first last)))
         (valid (and show validate (funcall validate path first last))))
    (when (and path (not show)) (push (cons "path" path) (car originals)))
    (list :path (and show path) :lines (and show (omacs-mr-doc--lines first last))
          :placed (unless valid 'no) :code (and valid (plist-get issue :code)))))

(defun omacs-mr-doc--flow-text (flow)
  "Render short FLOW text that may not accidentally open a list or block."
  (when (and flow (not (string-empty-p flow)))
    (let* ((originals (list nil))
           (shown (if (string-match-p "\\`[ \t]*\\(?:[-+] \\|[0-9]+[.)] \\|[:|#] \\)" flow)
                      (progn (push (cons "flow" flow) (car originals)) "(see below)")
                    (omacs-mr-doc--short flow "flow" originals))))
      (concat shown "\n\n" (omacs-mr-doc--originals originals)))))

(defun omacs-mr-doc--walkthrough (issue commit validate)
  "Render ISSUE's walkthrough for COMMIT, using VALIDATE."
  (concat (omacs-mr-doc--flow-text (plist-get issue :flow))
          (cl-loop for step in (plist-get issue :walkthrough) for number from 1
                   concat (omacs-mr-doc--render-step step number commit validate))))

(defun omacs-mr-doc--render-issue (issue id round commit validate &optional withdrawn)
  "Render issue ID from ISSUE in ROUND at COMMIT using VALIDATE.
WITHDRAWN is an optional timestamp for a new conversation issue."
  (let* ((originals (list nil))
         (title (omacs-mr-doc--short (plist-get issue :title) "title" originals t))
         (place (omacs-mr-doc--issue-place issue validate originals)))
    (concat (omacs-mr-doc--issue-title id 'OPEN (plist-get issue :severity) title)
            (omacs-mr-doc--drawer (append (list :round round :withdrawn withdrawn) place)
                                 omacs-mr-doc--issue-properties)
            (omacs-mr-doc--place-line (plist-get place :path) (plist-get place :lines))
            (omacs-mr-doc--originals originals)
            (omacs-mr-doc--prose (plist-get issue :explanation) commit validate) "\n\n"
            (omacs-mr-doc--subsection-text "Code walkthrough" (omacs-mr-doc--walkthrough issue commit validate))
            (omacs-mr-doc--subsection-text "Suggested fix"
                                          (omacs-mr-doc--prose (plist-get issue :suggestion) commit validate))
            (omacs-mr-doc--subsection-text "Code"
                                          (when-let* ((code (plist-get place :code)))
                                            (omacs-mr-doc-literal-block code "diff"))))))

;;; Reading Org

(defun omacs-mr-doc--bad (position message &rest args)
  "Signal a document error at POSITION with MESSAGE and ARGS."
  (let ((line (line-number-at-pos (or position (point-min)) t)))
    (signal 'omacs-mr-doc--parse-error (list (apply #'format message args) line))))

(defun omacs-mr-doc--prop (node key)
  "Read KEY from Org NODE."
  (org-element-property key node))

(defun omacs-mr-doc--begin (node)
  "Return the beginning position of NODE."
  (omacs-mr-doc--prop node :begin))

(defun omacs-mr-doc--end (node)
  "Return the end position of NODE."
  (omacs-mr-doc--prop node :end))

(defun omacs-mr-doc--children (node type)
  "Return the direct children of NODE with TYPE."
  (cl-remove-if-not (lambda (child) (eq (org-element-type child) type))
                    (org-element-contents node)))

(defun omacs-mr-doc--section (node)
  "Return the section directly inside NODE."
  (car (omacs-mr-doc--children node 'section)))

(defun omacs-mr-doc--headline-title (node)
  "Return the raw title of headline NODE."
  (omacs-mr-doc--prop node :raw-value))

(defun omacs-mr-doc--line-after (position)
  "Return the beginning of the line following POSITION."
  (save-excursion (goto-char position) (line-beginning-position 2)))

(defun omacs-mr-doc--body-start (node)
  "Return the first position after NODE's heading line."
  (omacs-mr-doc--line-after (omacs-mr-doc--begin node)))

(defun omacs-mr-doc--body-end (node)
  "Return the end of NODE's own body, before its first subheading."
  (if-let* ((child (car (omacs-mr-doc--children node 'headline))))
      (omacs-mr-doc--begin child)
    (omacs-mr-doc--end node)))

(defun omacs-mr-doc--text (start end)
  "Read the text between START and END without surrounding blank lines."
  (string-trim (buffer-substring-no-properties start end) "\n[ \t\n]*" "[ \t\n]*"))

(defun omacs-mr-doc--position-text (node)
  "Read raw source text of NODE's own body."
  (omacs-mr-doc--text (omacs-mr-doc--body-start node) (omacs-mr-doc--body-end node)))

(defun omacs-mr-doc--parse-drawer (drawer keys)
  "Read Org DRAWER's properties according to KEYS."
  (let (properties seen)
    (dolist (child (omacs-mr-doc--children drawer 'node-property))
      (let* ((name (omacs-mr-doc--prop child :key))
             (key (car (rassoc name keys)))
             (text (omacs-mr-doc--prop child :value))
             (value
              (pcase key
                ((or :format :project-id :send-floor :draft-id :note-id :comment-line-start :comment-line-end)
                 (or (omacs-mr-doc--number text)
                     (omacs-mr-doc--bad (omacs-mr-doc--begin child) "Invalid %s" name)))
                (:round (cond ((equal text "conversation") 'conversation)
                              ((omacs-mr-doc--number text))
                              (t (omacs-mr-doc--bad (omacs-mr-doc--begin child) "Invalid ROUND"))))
                (:placed (pcase text
                           ("no" 'no) ("moved" 'moved)
                           (_ (omacs-mr-doc--bad (omacs-mr-doc--begin child) "Invalid PLACED"))))
                (_ text))))
        (when key
          (when (memq key seen)
            (omacs-mr-doc--bad (omacs-mr-doc--begin child) "Duplicate %s" name))
          (push key seen)
          (setq properties (plist-put properties key value)))))
    properties))

(defun omacs-mr-doc--section-drawer (node)
  "Return NODE's property drawer, if present."
  (car (omacs-mr-doc--children (omacs-mr-doc--section node) 'property-drawer)))

(defun omacs-mr-doc--original (parent key &optional indent)
  "Return the original text labelled KEY under PARENT, undoing INDENT."
  (when-let* ((block (cl-find (concat "omacs-mr-" key) (omacs-mr-doc--children parent 'example-block)
                            :test #'equal :key (lambda (node) (omacs-mr-doc--prop node :name)))))
    (omacs-mr-doc-literal-body block indent)))

(defun omacs-mr-doc--original-end (parent fallback)
  "Return the position after the last saved short string under PARENT, or FALLBACK."
  (cl-loop for block in (omacs-mr-doc--children parent 'example-block)
           when (string-prefix-p "omacs-mr-" (or (omacs-mr-doc--prop block :name) ""))
           maximize (omacs-mr-doc--end block) into end
           finally return (max (or end 0) fallback)))

(defun omacs-mr-doc--read-prose (start end elements &optional indent)
  "Read prose from START to END, undoing INDENT or decoding a screened example."
  (let* ((raw (omacs-mr-doc--text start end))
         (text (if indent (replace-regexp-in-string (format "^ \\{%d\\}" indent) "" raw) raw)))
    (if (string-prefix-p "Screened Org: " text)
        (if-let* ((block (cl-find-if (lambda (node)
                                       (and (eq (org-element-type node) 'example-block)
                                            (<= start (omacs-mr-doc--begin node))
                                            (< (omacs-mr-doc--begin node) end)))
                                     elements)))
            (omacs-mr-doc-literal-body block indent)
          text)
      text)))

(defun omacs-mr-doc--subsection-prose (node)
  "Read prose in subsection NODE."
  (when node
    (omacs-mr-doc--read-prose (omacs-mr-doc--body-start node) (omacs-mr-doc--body-end node)
                              (org-element-contents (omacs-mr-doc--section node)))))

(defun omacs-mr-doc--source (node language)
  "Read the only source block of LANGUAGE in NODE, or diagnose broken structure."
  (when node
    (let* ((section (omacs-mr-doc--section node))
           (source (car (org-element-contents section))))
      (unless (and (eq (org-element-type source) 'src-block)
                   (equal (omacs-mr-doc--prop source :language) language)
                   (not (cdr (org-element-contents section))))
        (omacs-mr-doc--bad (omacs-mr-doc--body-start node) "Expected one %s source block" language))
      (omacs-mr-doc-literal-body source))))

(defun omacs-mr-doc--walk-item (item)
  "Read a walkthrough list ITEM."
  (save-excursion
    (goto-char (omacs-mr-doc--begin item))
    (unless (looking-at "[0-9]+\\. \\*\\(.*?\\)\\*\\(?: \\(\\[\\[omacs-mr:.*\\)\\)?$")
      (omacs-mr-doc--bad (point) "Invalid walkthrough step"))
    (let* ((claim (match-string-no-properties 1))
           (link (match-string-no-properties 2))
           (place (when (and link (string-match "\\`\\[\\[omacs-mr:\\([^]]+\\)\\]\\[" link))
                    (omacs-mr-doc--link-target (match-string 1 link))))
           (code (when place (car (omacs-mr-doc--children item 'src-block))))
           (start (omacs-mr-doc--original-end item (line-beginning-position 2)))
           (indent (length (omacs-mr-doc--prop item :bullet)))
           (omitted 0))
      (when (and link (not (and place code)))
        (omacs-mr-doc--bad (point) "Invalid walkthrough code link or missing code"))
      (when code
        (setq start (omacs-mr-doc--end code))
        (goto-char start)
        (when (looking-at "[ \t]+\\([0-9]+\\) more lines not shown\\.$")
          (setq omitted (string-to-number (match-string 1))
                start (line-beginning-position 2))))
      (let ((note (omacs-mr-doc--read-prose start (omacs-mr-doc--end item) (org-element-contents item) indent)))
        (append (when place (list :commit (car place) :path (nth 1 place)
                                  :line-start (nth 2 place) :line-end (nth 3 place)
                                  :code (omacs-mr-doc-literal-body code indent)
                                  :language (omacs-mr-doc--prop code :language) :omitted omitted))
                (list :claim (or (omacs-mr-doc--original item "claim" indent) claim)
                      :note note))))))

(defun omacs-mr-doc--read-walkthrough (node)
  "Return (FLOW . STEPS) from walkthrough NODE."
  (when node
    (let* ((section (omacs-mr-doc--section node))
           (steps (car (omacs-mr-doc--children section 'plain-list)))
           (flow-node (car (omacs-mr-doc--children section 'paragraph))))
      (cons (or (omacs-mr-doc--original section "flow")
                (and flow-node (omacs-mr-doc--text (omacs-mr-doc--begin flow-node)
                                                   (omacs-mr-doc--end flow-node))))
            (mapcar #'omacs-mr-doc--walk-item (omacs-mr-doc--children steps 'item))))))

(defun omacs-mr-doc--render-note (note)
  "Render a thread NOTE's author, date and literal body."
  (let* ((originals (list nil))
         (author (omacs-mr-doc--short (omacs-mr-doc--username (plist-get note :author)) "author" originals))
         (created (omacs-mr-doc--short (plist-get note :created-at) "time" originals)))
    (concat (format "~%s~ · %s\n" author created)
            (omacs-mr-doc--originals originals)
            (omacs-mr-doc-literal-block (or (plist-get note :body) "") "markdown") "\n")))

(defun omacs-mr-doc--thread-text (thread &optional attached)
  "Render THREAD as a section.  ATTACHED means an issue's Thread body."
  (let* ((notes (plist-get thread :notes))
         (first (car notes))
         (state (if (plist-get thread :resolved) "resolved" "open"))
         (originals (list nil))
         (author (omacs-mr-doc--short (omacs-mr-doc--username (plist-get first :author)) "author" originals))
         (position (plist-get first :position))
         (path (plist-get position :path))
         (line (plist-get position :line-start))
         (place (if (and path line)
                    (let ((location (format "%s:%d" path line)))
                      (if (string-search " · " location)
                          (progn (push (cons "place" location) (car originals)) "(see below)")
                        (omacs-mr-doc--short location "place" originals)))
                  "general"))
         (id (plist-get thread :id)))
    (concat (unless attached
              (format "** %s · %s · %s · %d notes%s\n" state author place (length notes)
                      (if (plist-get thread :earlier-version) " · on an earlier version" "")))
            (when id (omacs-mr-doc--drawer (list :id id) '((:id . "DISCUSSION_ID"))))
            (when attached (concat (capitalize state) ".\n\n"))
            (omacs-mr-doc--originals originals)
            (mapconcat #'omacs-mr-doc--render-note (if attached (cdr notes) notes) ""))))

(defun omacs-mr-doc--read-thread (node &optional attached)
  "Read thread NODE.  ATTACHED means it is the Thread of an issue."
  (when node
    (let* ((section (omacs-mr-doc--section node))
           (children (org-element-contents section))
           (id (plist-get (omacs-mr-doc--parse-drawer (omacs-mr-doc--section-drawer node)
                                                     '((:id . "DISCUSSION_ID"))) :id))
           (title (omacs-mr-doc--headline-title node))
           (parts (split-string title " · "))
           (resolved (if attached
                         (save-excursion
                           (goto-char (or (and (omacs-mr-doc--section-drawer node)
                                               (omacs-mr-doc--end (omacs-mr-doc--section-drawer node)))
                                          (omacs-mr-doc--body-start node)))
                           (looking-at-p "Resolved\\.$"))
                       (equal (car parts) "resolved")))
           notes author created old-author old-time)
      (unless (or attached (and (member (car parts) '("open" "resolved")) (>= (length parts) 4)))
        (omacs-mr-doc--bad (omacs-mr-doc--begin node) "Invalid thread heading"))
      (dolist (child children)
        (pcase (org-element-type child)
          ('paragraph
           (save-excursion
             (goto-char (omacs-mr-doc--begin child))
             (when (looking-at "~\\(.*\\)~ · \\(.*\\)$")
               (setq author (match-string-no-properties 1) created (match-string-no-properties 2)))))
          ('example-block
           (when author
             (pcase (omacs-mr-doc--prop child :name)
               ("omacs-mr-author" (setq old-author (omacs-mr-doc-literal-body child)))
               ("omacs-mr-time" (setq old-time (omacs-mr-doc-literal-body child))))))
          ('src-block
           (unless (and author (equal (omacs-mr-doc--prop child :language) "markdown"))
             (omacs-mr-doc--bad (omacs-mr-doc--begin child) "Expected a thread note with author and time"))
           (push (list :author (list :username (or old-author author)) :created-at (or old-time created)
                       :body (omacs-mr-doc-literal-body child)) notes)
           (setq author nil created nil old-author nil old-time nil))))
      (when author (omacs-mr-doc--bad (omacs-mr-doc--end node) "Expected the text of a thread note"))
      (let* ((location (or (omacs-mr-doc--original section "place") (nth 2 parts)))
             (place (when (and location (string-match "\\`\\(.+\\):\\([0-9]+\\)\\'" location))
                      (let ((line (string-to-number (match-string 2 location))))
                        (list :path (match-string 1 location) :line-start line :line-end line))))
             (notes (nreverse notes)))
        (when (and place notes) (setcar notes (append (car notes) (list :position place))))
        (append (list :id id :resolved resolved :earlier-version (equal (car (last parts)) "on an earlier version")
                      :author (or (plist-get (car notes) :author) (when (nth 1 parts) (list :username (nth 1 parts))))
                      :notes notes) place)))))

(defun omacs-mr-doc--read-issue (node)
  "Read one issue from headline NODE."
  (let* ((start (omacs-mr-doc--begin node))
         (where (omacs-mr-doc--body-start node))
         (case-fold-search nil)
         (heading (save-excursion (goto-char start)
                                 (when (looking-at omacs-mr-doc--issue-re)
                                   (mapcar #'match-string-no-properties '(1 2 3 4)))))
         (section (omacs-mr-doc--section node))
         (drawer (omacs-mr-doc--section-drawer node))
         (properties (omacs-mr-doc--parse-drawer drawer omacs-mr-doc--issue-properties))
         (path (plist-get properties :path))
         (lines (omacs-mr-doc--parse-lines (plist-get properties :lines)))
         (children (omacs-mr-doc--children node 'headline))
         (headings (mapcar #'omacs-mr-doc--headline-title children)))
    (unless heading (omacs-mr-doc--bad start "Invalid issue heading"))
    (unless (and drawer (= where (omacs-mr-doc--begin drawer)) (plist-get properties :round))
      (omacs-mr-doc--bad where "Expected issue property drawer with ROUND"))
    (unless (and (eq (not path) (not lines))
                 (or path (and (eq (plist-get properties :placed) 'no) (not (plist-get properties :lines)))))
      (omacs-mr-doc--bad where "Expected PATH and valid LINES, or PLACED: no"))
    (let ((remaining omacs-mr-doc--issue-sections))
      (cl-mapc (lambda (child name)
                 (unless (and (= (omacs-mr-doc--prop child :level) 3)
                              (not (omacs-mr-doc--children child 'headline))
                              (member name remaining))
                   (omacs-mr-doc--bad (omacs-mr-doc--begin child) "Unexpected or misplaced issue subsection"))
                 (setq remaining (cdr (member name remaining))))
               children headings))
    (let* ((sections (cl-mapcar #'cons headings children))
           (after-place (omacs-mr-doc--after-place drawer path (plist-get properties :lines)))
           (walkthrough (omacs-mr-doc--read-walkthrough (cdr (assoc "Code walkthrough" sections)))))
      (append (list :id (nth 2 heading) :state (intern (car heading))
                    :severity (alist-get (aref (nth 1 heading) 0) omacs-mr-doc--priorities)
                    :title (or (omacs-mr-doc--original section "title") (nth 3 heading))
                    :line-start (car lines) :line-end (cdr lines)
                    :explanation (omacs-mr-doc--read-prose
                                  (omacs-mr-doc--original-end section after-place)
                                  (omacs-mr-doc--body-end node) (org-element-contents section))
                    :flow (car walkthrough) :walkthrough (cdr walkthrough)
                    :suggestion (omacs-mr-doc--subsection-prose (cdr (assoc "Suggested fix" sections)))
                    :code (omacs-mr-doc--source (cdr (assoc "Code" sections)) "diff")
                    :later-rounds (omacs-mr-doc--list-text (cdr (assoc "Later rounds" sections)))
                    :changes (omacs-mr-doc--list-text (cdr (assoc "Changes by the conversation" sections)))
                    :thread (omacs-mr-doc--read-thread (cdr (assoc "Thread" sections)) t)
                    :previous-comment (omacs-mr-doc--source (cdr (assoc "Previous comment" sections)) "markdown")
                    :comment (omacs-mr-doc--source (cdr (assoc "Comment" sections)) "markdown")
                    :begin start)
              properties))))

(defun omacs-mr-doc--after-place (drawer path lines)
  "Find the end of the visible PATH and LINES after DRAWER."
  (save-excursion
    (goto-char (omacs-mr-doc--end drawer))
    (when (and path (looking-at-p (regexp-quote (string-trim-right (omacs-mr-doc--place-line path lines)))))
      (forward-line 1)
      (skip-chars-forward "\n"))
    (point)))

(defun omacs-mr-doc--list-text (node)
  "Read NODE's list items in order without bullet and continuation indent."
  (cl-loop for list in (omacs-mr-doc--children (omacs-mr-doc--section node) 'plain-list)
           append (mapcar #'omacs-mr-doc--item-text (omacs-mr-doc--children list 'item))))

(defun omacs-mr-doc--item-text (item &optional prose)
  "Read list ITEM, decoding screened PROSE when requested."
  (let* ((indent (length (omacs-mr-doc--prop item :bullet)))
         (start (+ (omacs-mr-doc--begin item) indent))
         (end (min (omacs-mr-doc--end item) (omacs-mr-doc--footer-position))))
    (if prose
        (omacs-mr-doc--read-prose start end (org-element-contents item) indent)
      (replace-regexp-in-string (format "^ \\{%d\\}" indent) "" (omacs-mr-doc--text start end)))))

(defun omacs-mr-doc--read-merge-request (node)
  "Return metadata from Merge request NODE."
  (let* ((section (omacs-mr-doc--section node))
         (description (car (omacs-mr-doc--children section 'src-block)))
         (intro (car (omacs-mr-doc--children section 'paragraph))))
    (unless (and description intro (equal (omacs-mr-doc--prop description :language) "markdown"))
      (omacs-mr-doc--bad (omacs-mr-doc--body-start node) "Expected merge request metadata and Markdown description"))
    (save-excursion
      (goto-char (omacs-mr-doc--begin intro))
      (unless (looking-at "~\\(.*\\)~ wants to merge ~\\(.*\\)~ into ~\\(.*\\)~\\. \\([0-9]+\\) files, \\+\\([0-9]+\\) [−-]\\([0-9]+\\)\\. Read \\(\\[[^]\n]+\\]\\)\\.$")
        (omacs-mr-doc--bad (point) "Invalid merge request information line"))
      (list :author (or (omacs-mr-doc--original section "author") (match-string-no-properties 1))
            :source-branch (or (omacs-mr-doc--original section "source-branch") (match-string-no-properties 2))
            :target-branch (or (omacs-mr-doc--original section "target-branch") (match-string-no-properties 3))
            :files (string-to-number (match-string 4)) :additions (string-to-number (match-string 5))
            :deletions (string-to-number (match-string 6)) :time (match-string-no-properties 7)
            :description (omacs-mr-doc-literal-body description)))))

(defun omacs-mr-doc--read-summary (node &optional archived)
  "Read summary NODE, whose headline names its round if ARCHIVED."
  (let ((start (omacs-mr-doc--body-start node))
        (end (omacs-mr-doc--body-end node))
        (elements (org-element-contents (omacs-mr-doc--section node)))
        summary-start number head time count verdict positives)
    (save-excursion
      (goto-char start)
      (skip-chars-forward "\n" end)
      (when (< (point) end)
        (unless (looking-at omacs-mr-doc--round-intro-re)
          (omacs-mr-doc--bad (point) "Invalid round information line"))
        (setq number (string-to-number (match-string 1)) head (match-string-no-properties 2)
              time (match-string-no-properties 3) count (string-to-number (match-string 4))
              summary-start (line-beginning-position 2))
        (dolist (child elements)
          (when (eq (org-element-type child) 'paragraph)
            (goto-char (omacs-mr-doc--begin child))
            (cond ((looking-at "\\*Verdict\\.\\* ?") (setq verdict (cons (point) (match-end 0))))
                  ((looking-at-p "\\*Positives\\.\\*") (setq positives (cons (point) (omacs-mr-doc--end child)))))))
        (unless (and verdict positives)
          (omacs-mr-doc--bad summary-start "Expected Verdict and Positives in round summary"))
        (list :number number :head head :time time :count count
              :summary (omacs-mr-doc--read-prose summary-start (car verdict) elements)
              :verdict (omacs-mr-doc--read-prose (cdr verdict) (car positives) elements)
              :positives (cl-loop for child in elements
                                 when (and (eq (org-element-type child) 'plain-list)
                                           (>= (omacs-mr-doc--begin child) (cdr positives)))
                                 append (mapcar (lambda (item) (omacs-mr-doc--item-text item t))
                                                (omacs-mr-doc--children child 'item)))
              :earlier (unless archived
                         (delq nil (mapcar #'omacs-mr-doc--read-archived-summary
                                           (omacs-mr-doc--children node 'headline)))))))))

(defun omacs-mr-doc--read-archived-summary (node)
  "Read a previous round summary from NODE."
  (unless (equal (omacs-mr-doc--headline-title node) "Unstructured review")
    (unless (and (= (omacs-mr-doc--prop node :level) 2)
                 (string-match-p "\\`Round [1-9][0-9]* at [0-9a-f]+\\'" (omacs-mr-doc--headline-title node)))
      (omacs-mr-doc--bad (omacs-mr-doc--begin node) "Invalid archived round heading"))
    (omacs-mr-doc--read-summary node t)))

(defun omacs-mr-doc--footer-position ()
  "Return the position of the final form feed or signal a broken document."
  (let ((start (- (point-max) (length omacs-mr-doc--footer))))
    (unless (and (> start (point-min)) (eq (char-before start) ?\n)
                 (equal (buffer-substring-no-properties start (point-max)) omacs-mr-doc--footer))
      (omacs-mr-doc--bad (max (point-min) start) "The final line must be a form feed"))
    start))

(defun omacs-mr-doc--parse ()
  "Return (DOCUMENT TREE), or signal a structural error with its line."
  (let* ((case-fold-search nil)
         (tree (org-element-parse-buffer))
         (preamble (omacs-mr-doc--section tree))
         (drawer (omacs-mr-doc--section-drawer tree))
         (keywords (omacs-mr-doc--children preamble 'keyword))
         (title (car keywords))
         (todo (cadr keywords))
         (properties (omacs-mr-doc--parse-drawer drawer omacs-mr-doc--properties))
         (format (plist-get properties :format))
         (headings (omacs-mr-doc--children tree 'headline)))
    (unless (and drawer (= (omacs-mr-doc--begin drawer) (point-min)) format)
      (omacs-mr-doc--bad (point-min) "Expected a property drawer with FORMAT at the first byte"))
    (when (> format 1)
      (signal 'omacs-mr-doc--parse-error (list "A newer omacs wrote this review document" 2 format)))
    (unless (= format 1) (omacs-mr-doc--bad (point-min) "Unsupported FORMAT %s" format))
    (omacs-mr-doc--footer-position)
    (unless (and (equal (omacs-mr-doc--prop title :key) "TITLE")
                 (equal (omacs-mr-doc--prop todo :key) "TODO")
                 (equal (omacs-mr-doc--prop todo :value) (substring omacs-mr-doc--todo (length "#+todo: "))))
      (omacs-mr-doc--bad (omacs-mr-doc--end drawer) "Expected title and review TODO declaration"))
    (cl-loop for name in omacs-mr-doc--sections for index from 0
             for node = (nth index headings)
             unless (and node (= (omacs-mr-doc--prop node :level) 1)
                         (equal name (omacs-mr-doc--headline-title node)))
             do (omacs-mr-doc--bad (if node (omacs-mr-doc--begin node) (omacs-mr-doc--footer-position))
                                   "Expected heading %s" name))
    (when-let* ((extra (nth 5 headings)))
      (omacs-mr-doc--bad (omacs-mr-doc--begin extra) "Unexpected top-level heading"))
    (pcase-let* ((`(,mr ,summary ,issues ,threads ,history) headings)
                 (metadata (omacs-mr-doc--read-merge-request mr))
                 (summary-data (omacs-mr-doc--read-summary summary))
                 (issue-data (mapcar #'omacs-mr-doc--read-issue (omacs-mr-doc--children issues 'headline)))
                 (mr-title (or (omacs-mr-doc--original (omacs-mr-doc--section mr) "title")
                               (replace-regexp-in-string "\\`![0-9]+ " "" (omacs-mr-doc--prop title :value))))
                 (ids (make-hash-table :test #'equal)))
      (dolist (issue issue-data)
        (let ((id (plist-get issue :id)))
          (when (gethash id ids) (omacs-mr-doc--bad (plist-get issue :begin) "Duplicate issue %s" id))
          (puthash id t ids)))
      (list (append properties
                    (list :title mr-title :merge-request (cons :title (cons mr-title metadata))
                          :round (plist-get summary-data :number) :summary summary-data
                          :issues issue-data
                          :threads (mapcar #'omacs-mr-doc--read-thread (omacs-mr-doc--children threads 'headline))
                          :history (omacs-mr-doc--list-text history)))
            tree))))

;;; Visits and edits

(defvar omacs-mr-doc--stamps (make-hash-table :test #'equal))
(defvar omacs-mr-doc--document)
(defvar omacs-mr-doc--tree)
(defvar omacs-mr-doc--edits)

(defun omacs-mr-doc--file-stamp (file)
  "Return FILE's modification time and byte size, or nil when absent."
  (when-let* ((attributes (file-attributes file)))
    (cons (file-attribute-modification-time attributes) (file-attribute-size attributes))))

(defun omacs-mr-doc--record-stamp ()
  "Record the current buffer's on-disk stamp."
  (when buffer-file-name
    (setq-local omacs-mr-doc--stamp (omacs-mr-doc--file-stamp buffer-file-name))
    (puthash buffer-file-name omacs-mr-doc--stamp omacs-mr-doc--stamps)))

(defun omacs-mr-doc-changed-p (file)
  "Return non-nil when FILE differs from its most recent read or write."
  (let* ((path (if (bufferp file) (buffer-file-name file) (expand-file-name file)))
         (buffer (if (bufferp file) file (find-buffer-visiting path)))
         (known (or (and buffer (buffer-local-value 'omacs-mr-doc--stamp buffer))
                    (gethash path omacs-mr-doc--stamps))))
    (and known (not (equal known (omacs-mr-doc--file-stamp path))))))

(defun omacs-mr-doc--reload ()
  "Replace the current review's text from disk without save or revert hooks."
  (let ((destination (current-buffer))
        (source (generate-new-buffer " *omacs-mr-reload*"))
        (file buffer-file-name))
    (unwind-protect
        (progn
          (with-current-buffer source (insert-file-contents file))
          (with-current-buffer destination
            (let ((inhibit-read-only t) (create-lockfiles nil))
              (set-visited-file-modtime)
              (replace-region-contents (point-min) (point-max)
                                       (lambda () (with-current-buffer source (buffer-string))) 0.1)
              (set-buffer-modified-p nil)
              (omacs-mr-doc--record-stamp)
              (org-set-regexps-and-options))))
      (kill-buffer source))))

(defun omacs-mr-doc--visit (file function)
  "Call FUNCTION in the widened Org buffer for FILE, keeping existing visits."
  (let* ((path (if (bufferp file) (buffer-file-name file) (expand-file-name file)))
         (existing (if (bufferp file) file (find-buffer-visiting path)))
         (buffer (or existing
                     (progn
                       (unless (file-exists-p path) (signal 'file-missing (list "Review not found" path)))
                       (find-file-noselect path)))))
    (unwind-protect
        (with-current-buffer buffer
          (save-restriction
            (widen)
            (unless omacs-mr-doc--stamp (omacs-mr-doc--record-stamp))
            (funcall function)))
      (unless existing (kill-buffer buffer)))))

(defun omacs-mr-doc-read (file &optional refresh)
  "Read FILE's Org review data or return a diagnostic plist.
If REFRESH is non-nil, incorporate external changes to a visiting buffer."
  (condition-case diagnosis
      (omacs-mr-doc--visit file (lambda ()
                                 (when (and refresh (omacs-mr-doc-changed-p (current-buffer)))
                                   (omacs-mr-doc--reload))
                                 (car (omacs-mr-doc--parse))))
    (omacs-mr-doc--parse-error
     (append (list :error (nth 1 diagnosis) :line (nth 2 diagnosis))
             (when (nth 3 diagnosis) (list :format (nth 3 diagnosis)))))))

(defun omacs-mr-doc-read-fast (file)
  "Read FILE's HEAD, its issue states and whether a round finished.
FILE is not visited."
  (let ((case-fold-search nil))
    (when (file-readable-p file)
      (with-temp-buffer
        (insert-file-contents file)
        (let (head end states reviewed)
          (when (looking-at ":PROPERTIES:$")
            (when (re-search-forward "^:END:$" nil t)
              (setq end (point))
              (goto-char (point-min))
              (when (re-search-forward "^:HEAD:[ \t]+\\([^ \t\n]+\\)[ \t]*$" end t)
                (setq head (match-string-no-properties 1)))))
          (goto-char (point-min))
          (when (re-search-forward "^\\* Summary\n" nil t)
            (skip-chars-forward "\n")
            (setq reviewed (looking-at-p omacs-mr-doc--round-intro-re)))
          (goto-char (point-min))
          (when (re-search-forward "^\\* Issues$" nil t)
            (setq end (save-excursion (and (re-search-forward "^\\* " nil t) (match-beginning 0))))
            (while (re-search-forward omacs-mr-doc--issue-re end t)
              (push (intern (match-string 1)) states)))
          (list :head head :states (nreverse states) :reviewed reviewed))))))

(defun omacs-mr-doc--top (name)
  "Return top-level heading NAME from the current edit's tree."
  (cl-find name (omacs-mr-doc--children omacs-mr-doc--tree 'headline)
           :key #'omacs-mr-doc--headline-title :test #'equal))

(defun omacs-mr-doc--issue (id)
  "Return (ISSUE . HEADLINE) for ID in the current edit or signal."
  (let* ((issues (plist-get omacs-mr-doc--document :issues))
         (index (cl-position id issues :key (lambda (issue) (plist-get issue :id)) :test #'equal)))
    (unless index (omacs-mr-doc--refuse "Unknown issue %s" id))
    (cons (nth index issues) (nth index (omacs-mr-doc--children (omacs-mr-doc--top "Issues") 'headline)))))

(defun omacs-mr-doc--queue (start end text &optional order)
  "Queue original START..END replacement with TEXT.
ORDER positions insertions sharing an anchor, from lowest to highest."
  (push (list start end (or text "") (or order 0)) omacs-mr-doc--edits))

(defun omacs-mr-doc--queue-body (node text)
  "Queue replacement of NODE's own body with TEXT."
  (omacs-mr-doc--queue (omacs-mr-doc--body-start node) (omacs-mr-doc--body-end node) text))

(defun omacs-mr-doc--queue-section (issue name body)
  "Replace or insert subsection NAME of ISSUE with BODY, or delete when empty."
  (let* ((children (omacs-mr-doc--children issue 'headline))
         (same (cl-find name children :key #'omacs-mr-doc--headline-title :test #'equal))
         (text (omacs-mr-doc--subsection-text name body)))
    (if same
        (if text
            (omacs-mr-doc--queue-body same (substring text (+ 5 (length name))))
          (omacs-mr-doc--queue (omacs-mr-doc--begin same) (omacs-mr-doc--end same) nil))
      (when text
        (let* ((later (cdr (member name omacs-mr-doc--issue-sections)))
               (next (cl-find-if (lambda (node) (member (omacs-mr-doc--headline-title node) later)) children))
               (position (if next (omacs-mr-doc--begin next) (omacs-mr-doc--end issue))))
          (omacs-mr-doc--queue position position text (+ 10 (cl-position name omacs-mr-doc--issue-sections :test #'equal))))))))

(defun omacs-mr-doc--queue-flow (node flow)
  "Replace FLOW of NODE's walkthrough, leaving its original steps intact."
  (let* ((walk (cl-find "Code walkthrough" (omacs-mr-doc--children node 'headline)
                        :test #'equal :key #'omacs-mr-doc--headline-title))
         (steps (car (omacs-mr-doc--children (omacs-mr-doc--section walk) 'plain-list)))
         (text (omacs-mr-doc--flow-text flow)))
    (if steps
        (omacs-mr-doc--queue (omacs-mr-doc--body-start walk) (omacs-mr-doc--begin steps) text)
      (omacs-mr-doc--queue-section node "Code walkthrough" text))))

(defun omacs-mr-doc--later-edit-p (left right)
  "Return non-nil when edit LEFT must be applied before RIGHT."
  (cond ((/= (car left) (car right)) (> (car left) (car right)))
        ((/= (cadr left) (cadr right)) (> (cadr left) (cadr right)))
        (t (> (nth 3 left) (nth 3 right)))))

(defun omacs-mr-doc--fold-markers ()
  "Capture the starts of headings whose bodies are folded."
  (delq nil (org-element-map omacs-mr-doc--tree 'headline
              (lambda (node)
                (when (and (not (org-fold-folded-p (omacs-mr-doc--begin node) 'outline))
                           (org-fold-folded-p (1- (omacs-mr-doc--body-start node)) 'outline))
                  (copy-marker (omacs-mr-doc--begin node) t))))))

(defun omacs-mr-doc--apply-edits ()
  "Apply queued edits in one group, write the file and preserve the view."
  (let ((file buffer-file-name)
        (inhibit-read-only t)
        (create-lockfiles nil)
        (deactivate-mark nil)
        (window-starts (mapcar (lambda (window) (cons window (copy-marker (window-start window) t)))
                               (get-buffer-window-list (current-buffer) nil t)))
        (folds (omacs-mr-doc--fold-markers)))
    (unwind-protect
        (save-mark-and-excursion
          (atomic-change-group
            ;; Later positions first; replace a shared anchor before inserting.
            (dolist (edit (cl-stable-sort omacs-mr-doc--edits #'omacs-mr-doc--later-edit-p))
              (pcase-let ((`(,start ,end ,text ,_order) edit))
                (if (= start end) (progn (goto-char start) (insert text))
                  (replace-region-contents start end (lambda () text) 0.05))))
            (omacs-mr-doc--footer-position)
            (when (omacs-mr-doc-changed-p (current-buffer))
              (omacs-mr-doc--refuse "The review changed on disk; read it again with g"))
            (omacs-mr-doc--atomic-write file nil t)
            (set-visited-file-modtime)
            (set-buffer-modified-p nil)
            (omacs-mr-doc--record-stamp))
          (dolist (marker folds)
            (goto-char marker)
            (when (org-at-heading-p) (org-fold-hide-subtree))))
      (dolist (marker folds) (set-marker marker nil))
      (dolist (entry window-starts)
        (when (window-live-p (car entry)) (set-window-start (car entry) (cdr entry) t))
        (set-marker (cdr entry) nil)))))

(defun omacs-mr-doc--edit (file refresh function)
  "Run FUNCTION's edits for FILE, optionally REFRESHing it first."
  (when (and (not refresh) (omacs-mr-doc-changed-p file))
    (omacs-mr-doc--refuse "The review changed on disk; read it again with g"))
  (condition-case diagnosis
      (omacs-mr-doc--visit
       file (lambda ()
              (when (and refresh (omacs-mr-doc-changed-p (current-buffer))) (omacs-mr-doc--reload))
              (pcase-let* ((`(,omacs-mr-doc--document ,omacs-mr-doc--tree) (omacs-mr-doc--parse))
                           (omacs-mr-doc--edits nil)
                           (result (funcall function)))
                (when omacs-mr-doc--edits (omacs-mr-doc--apply-edits))
                result)))
    (omacs-mr-doc--parse-error
     (omacs-mr-doc--refuse "%s (line %s)" (nth 1 diagnosis) (nth 2 diagnosis)))))

(defun omacs-mr-doc--queue-props (drawer properties keys)
  "Change the specified PROPERTIES in DRAWER, validating against KEYS."
  (let ((nodes (omacs-mr-doc--children drawer 'node-property))
        insertions)
    (while properties
      (let* ((key (pop properties))
             (value (pop properties))
             (name (alist-get key keys))
             (node (cl-find name nodes :test #'equal :key (lambda (entry) (omacs-mr-doc--prop entry :key))))
             (text (when value (format ":%s: %s\n" name (omacs-mr-doc--property-text value)))))
        (unless name (omacs-mr-doc--refuse "Unknown property %s" key))
        (cond (node (omacs-mr-doc--queue (omacs-mr-doc--begin node) (omacs-mr-doc--end node) text))
              (text (push text insertions)))))
    (when insertions
      (let ((end-line (save-excursion
                        (goto-char (omacs-mr-doc--begin drawer))
                        (re-search-forward "^:END:$" (omacs-mr-doc--end drawer))
                        (line-beginning-position))))
        (omacs-mr-doc--queue end-line end-line (string-join (nreverse insertions) ""))))))

(defun omacs-mr-doc--check-sha (sha)
  "Reject a SHA that is not a full hexadecimal commit id."
  (unless (and (stringp sha) (let ((case-fold-search nil))
                             (string-match-p (concat "\\`" omacs-mr-doc--sha-re "\\'") sha)))
    (omacs-mr-doc--refuse "Expected a full commit id, got %S" sha)))

(defun omacs-mr-doc--queue-state (issue node event &optional status)
  "Queue ISSUE NODE's state transition for EVENT and optional later STATUS."
  (let* ((before (plist-get issue :state))
         (after (omacs-mr-doc-transition before event (plist-get issue :comment) status
                                         (plist-get issue :draft-id))))
    (when (consp after) (omacs-mr-doc--refuse "%s" (plist-get after :error)))
    (unless (eq before after)
      (let ((start (+ (omacs-mr-doc--begin node) 3)))
        (omacs-mr-doc--queue start (+ start (length (symbol-name before))) (symbol-name after))))
    after))

(defun omacs-mr-doc-set-merge-request (file metadata &optional refresh)
  "Refresh FILE's title and Merge request section from METADATA."
  (omacs-mr-doc--edit
   file refresh
   (lambda ()
     (let* ((mr (plist-get omacs-mr-doc--document :mr))
            (iid (and (string-match "![0-9]+\\'" mr) (match-string 0 mr)))
            (title (car (omacs-mr-doc--children (omacs-mr-doc--section omacs-mr-doc--tree) 'keyword)))
            (rendered (omacs-mr-doc--merge-request-text metadata)))
       (omacs-mr-doc--queue (omacs-mr-doc--begin title) (omacs-mr-doc--line-after (omacs-mr-doc--begin title))
                           (format "#+title: %s %s\n" iid (car rendered)))
       (omacs-mr-doc--queue-body (omacs-mr-doc--top "Merge request") (cdr rendered))
       t))))

(defun omacs-mr-doc-set-state (file id event &optional refresh)
  "Apply the state-only EVENT to issue ID in FILE."
  (unless (memq event '(skip request request-end)) (omacs-mr-doc--refuse "Not a state-only event: %s" event))
  (omacs-mr-doc--edit file refresh (lambda ()
                                    (pcase-let ((`(,issue . ,node) (omacs-mr-doc--issue id)))
                                      (omacs-mr-doc--queue-state issue node event)))))

(defun omacs-mr-doc-store-comment (file id text &optional refresh)
  "Normalize and store a comment TEXT on ID in FILE, retaining its predecessor."
  (let ((body (omacs-mr-doc-comment-normalize text)))
    (omacs-mr-doc--edit
     file refresh
     (lambda ()
       (pcase-let ((`(,issue . ,node) (omacs-mr-doc--issue id)))
         (omacs-mr-doc--queue-state issue node 'comment)
         (let ((placed (not (plist-get issue :placed))))
           (omacs-mr-doc--queue-props (omacs-mr-doc--section-drawer node)
                                      (list :unconfirmed nil
                                            :comment-path (and placed (plist-get issue :path))
                                            :comment-line-start (and placed (plist-get issue :line-start))
                                            :comment-line-end (and placed (plist-get issue :line-end)))
                                      omacs-mr-doc--issue-properties))
         (when-let* ((previous (plist-get issue :comment)))
           (omacs-mr-doc--queue-section node "Previous comment" (omacs-mr-doc-literal-block previous "markdown")))
         (omacs-mr-doc--queue-section node "Comment" (omacs-mr-doc-literal-block body "markdown"))
         body)))))

(defun omacs-mr-doc-drop-comment (file id &optional refresh)
  "Drop ID's Comment in FILE and return OPEN."
  (omacs-mr-doc--edit
   file refresh
   (lambda ()
     (pcase-let ((`(,issue . ,node) (omacs-mr-doc--issue id)))
       (prog1 (omacs-mr-doc--queue-state issue node 'drop)
         (omacs-mr-doc--queue-props (omacs-mr-doc--section-drawer node)
                                    '(:comment-path nil :comment-line-start nil :comment-line-end nil)
                                    omacs-mr-doc--issue-properties)
         (omacs-mr-doc--queue-section node "Comment" nil))))))

(defun omacs-mr-doc-set-issue-properties (file id properties &optional refresh)
  "Write or remove send, placement and later-status PROPERTIES on issue ID."
  (omacs-mr-doc--edit
   file refresh
   (lambda ()
     (let ((drawer (omacs-mr-doc--section-drawer (cdr (omacs-mr-doc--issue id)))))
       (omacs-mr-doc--queue-props drawer properties (nthcdr 3
                                                            (assq-delete-all :withdrawn
                                                                             (copy-sequence omacs-mr-doc--issue-properties))))
       t))))

(defun omacs-mr-doc-set-properties (file properties &optional refresh)
  "Write or remove document PROPERTIES from FILE."
  (cl-loop for (key value) on properties by #'cddr
           when (and value (memq key '(:base :start :head))) do (omacs-mr-doc--check-sha value))
  (omacs-mr-doc--edit
   file refresh
   (lambda ()
     (omacs-mr-doc--queue-props (omacs-mr-doc--section-drawer omacs-mr-doc--tree)
                               properties (nthcdr 6 omacs-mr-doc--properties))
     t)))

(defun omacs-mr-doc--history-text (text &optional time)
  "Render TEXT as a history item at TIME, screening its prose."
  (concat "- " (omacs-mr-doc--timestamp time) " "
          (let ((rendered (omacs-mr-doc--prose text nil nil)))
            (replace-regexp-in-string "\n\\(.\\)" "\n  \\1" (string-trim-right rendered)))
          "\n"))

(defun omacs-mr-doc--queue-history (text &optional time)
  "Queue history TEXT at TIME at the end of the current review."
  (let ((end (omacs-mr-doc--footer-position)))
    (omacs-mr-doc--queue end end (omacs-mr-doc--history-text text time))))

(defun omacs-mr-doc-append-history (file text &optional time refresh)
  "Append an event TEXT to FILE's History at TIME."
  (omacs-mr-doc--edit file refresh (lambda () (omacs-mr-doc--queue-history text time) t)))

(defun omacs-mr-doc-set-threads (file other sent &optional refresh)
  "Refresh OTHER threads and issue threads in SENT for FILE."
  (omacs-mr-doc--edit
   file refresh
   (lambda ()
     (let ((top (omacs-mr-doc--top "Threads")))
       (omacs-mr-doc--queue (omacs-mr-doc--body-start top) (omacs-mr-doc--end top)
                           (if other (mapconcat #'omacs-mr-doc--thread-text other "") "\n")))
     (dolist (pair sent)
       (omacs-mr-doc--queue-section (cdr (omacs-mr-doc--issue (car pair))) "Thread"
                                   (when (cdr pair) (omacs-mr-doc--thread-text (cdr pair) t))))
     t)))

(defun omacs-mr-doc-mark-sent (file id properties thread &optional refresh)
  "Record the send PROPERTIES and THREAD of ID in FILE, returning SENT."
  (omacs-mr-doc--edit
   file refresh
   (lambda ()
     (pcase-let ((`(,issue . ,node) (omacs-mr-doc--issue id)))
       (omacs-mr-doc--queue-props (omacs-mr-doc--section-drawer node)
                                 (append '(:draft-id nil :draft-sum nil :draft-by nil :unconfirmed nil) properties)
                                 (nthcdr 6 omacs-mr-doc--issue-properties))
       (when thread (omacs-mr-doc--queue-section node "Thread" (omacs-mr-doc--thread-text thread t)))
       (omacs-mr-doc--queue-state issue node 'sent)))))

(defun omacs-mr-doc--queue-place (issue node place originals)
  "Queue PLACE and Code updates for an ISSUE at NODE.
ORIGINALS holds any rejected path for the issue's literal examples."
  (let* ((drawer (omacs-mr-doc--section-drawer node))
         (start (omacs-mr-doc--end drawer))
         (end (omacs-mr-doc--after-place drawer (plist-get issue :path) (plist-get issue :lines))))
    (omacs-mr-doc--queue-props drawer
                              (append (list :path (plist-get place :path) :lines (plist-get place :lines)
                                            :placed (plist-get place :placed))
                                      (when (plist-member place :later) (list :later (plist-get place :later))))
                              omacs-mr-doc--issue-properties)
    (omacs-mr-doc--queue start end (omacs-mr-doc--place-line (plist-get place :path) (plist-get place :lines)) -2)
    (omacs-mr-doc--queue-original node "path" (cdr (assoc "path" (car originals))) end)
    (omacs-mr-doc--queue-section node "Code" (when-let* ((code (plist-get place :code)))
                                             (omacs-mr-doc-literal-block code "diff")))))

(defun omacs-mr-doc--queue-original (node key value position)
  "Set or remove the literal original KEY of NODE near POSITION."
  (let* ((name (concat "omacs-mr-" key))
         (previous (cl-find name (omacs-mr-doc--children (omacs-mr-doc--section node) 'example-block)
                            :test #'equal :key (lambda (element) (omacs-mr-doc--prop element :name))))
         (text (when value (omacs-mr-doc--originals (list (list (cons key value)))))))
    (cond (previous (omacs-mr-doc--queue (omacs-mr-doc--begin previous) (omacs-mr-doc--end previous) text))
          (text (omacs-mr-doc--queue position position text -1)))))

(defun omacs-mr-doc--queue-carry (id place)
  "Queue moving issue ID to PLACE and refreshing its Code section."
  (pcase-let* ((`(,issue . ,node) (omacs-mr-doc--issue id))
               (originals (list nil))
               (checked (omacs-mr-doc--issue-place
                         (cons :code (cons (plist-get place :code)
                                           (omacs-mr-doc--patched issue place '(:path :line-start :line-end))))
                         (lambda (&rest _) t) originals)))
    (when (plist-member place :placed)
      (setq checked (plist-put checked :placed (if (plist-get checked :path) (plist-get place :placed) 'no))))
    (omacs-mr-doc--queue-place issue node checked originals)
    t))

(defun omacs-mr-doc-carry-issue (file id place &optional refresh)
  "Carry issue ID in FILE to PLACE and rewrite the Code section."
  (omacs-mr-doc--edit file refresh (lambda () (omacs-mr-doc--queue-carry id place))))

(defun omacs-mr-doc-update-head (file triple carried history &optional refresh)
  "Write TRIPLE, the issue places in CARRIED and HISTORY in one edit to FILE."
  (let ((properties (cl-loop for key in '(:base :start :head)
                             for sha = (plist-get triple key)
                             do (omacs-mr-doc--check-sha sha)
                             append (list key sha))))
    (omacs-mr-doc--edit
     file refresh
     (lambda ()
       (omacs-mr-doc--queue-props (omacs-mr-doc--section-drawer omacs-mr-doc--tree)
                                 properties (nthcdr 6 omacs-mr-doc--properties))
       (dolist (entry carried)
         (omacs-mr-doc--queue-carry (car entry) (cdr entry)))
       (omacs-mr-doc--queue-history history nil)
       t))))

(defun omacs-mr-doc--round-source (round)
  "Return a visible review definition credit for ROUND when not from the user."
  (let* ((source (plist-get round :agent-source))
         (name (plist-get round :agent-name))
         (name (if (and (stringp name) (string-match-p "\\`[[:alnum:]_.-]+\\'" name))
                   name
                 "the review agent")))
    (pcase source
      ((or 'project "project") (format " Reviewed by the project's definition of %s." name))
      ((or 'bundled "bundled") (format " Reviewed by the bundled definition of %s." name)))))

(defun omacs-mr-doc--round-intro (round)
  "Return the first line of ROUND's summary."
  (let ((count (length (plist-get round :issues))))
    (format "Round %d at ~%s~, %s: %d issue%s.%s\n\n"
            (plist-get round :number) (plist-get round :head)
            (omacs-mr-doc--timestamp (plist-get round :time)) count (if (= count 1) "" "s")
            (or (omacs-mr-doc--round-source round) ""))))

(defun omacs-mr-doc--round-summary (round validate)
  "Render ROUND's summary, checking prose links with VALIDATE."
  (let* ((head (plist-get round :head))
         (verdict (omacs-mr-doc--prose (plist-get round :verdict) head validate)))
    (concat (omacs-mr-doc--round-intro round)
            (omacs-mr-doc--prose (plist-get round :summary) head validate) "\n\n"
            "*Verdict.*" (if (string-match-p "\n" verdict) "\n\n" " ") verdict "\n\n"
            "*Positives.*\n"
            (mapconcat (lambda (positive)
                         (let ((text (omacs-mr-doc--prose positive head validate)))
                           (concat "- " (replace-regexp-in-string "\n\\(.\\)" "\n  \\1" (string-trim-right text)) "\n")))
                       (plist-get round :positives) "")
            "\n")))

(defun omacs-mr-doc--round-history (round)
  "Return the history text of ROUND including its provenance."
  (let ((counts (mapcar (lambda (entry)
                         (cl-count (cdr entry) (plist-get round :issues)
                                   :key (lambda (issue) (plist-get issue :severity))))
                       omacs-mr-doc--priorities))
        (duration (plist-get round :duration))
        (cost (plist-get round :cost))
        (call (plist-get round :call-id)))
    (concat (format "Round %d at ~%s~: %d issues (%d critical, %d important, %d suggestion)."
                    (plist-get round :number) (omacs-mr-doc--short-sha (plist-get round :head))
                    (length (plist-get round :issues)) (nth 0 counts) (nth 1 counts) (nth 2 counts))
            (when (or duration cost)
              (concat " Reviewer"
                      (when duration (let ((seconds (truncate duration)))
                                       (format " %d:%02d" (/ seconds 60) (% seconds 60))))
                      (when cost (format "%s $%.2f" (if duration "," "") cost)) "."))
            (when call (format " Task call ~%s~." call))
            (omacs-mr-doc--round-source round))))

(defun omacs-mr-doc--maximum-id ()
  "Return the highest issue number in the current document."
  (cl-loop for issue in (plist-get omacs-mr-doc--document :issues)
           maximize (string-to-number (substring (plist-get issue :id) 1)) into maximum
           finally return (or maximum 0)))

(defun omacs-mr-doc--issue-before-p (a b)
  "Compare new issues A and B by severity, path and line."
  (let ((priority-a (car (rassq (plist-get a :severity) omacs-mr-doc--priorities)))
        (priority-b (car (rassq (plist-get b :severity) omacs-mr-doc--priorities)))
        (path-a (or (plist-get a :path) ""))
        (path-b (or (plist-get b :path) "")))
    (unless (and priority-a priority-b) (omacs-mr-doc--refuse "Invalid issue severity"))
    (cond ((/= priority-a priority-b) (< priority-a priority-b))
          ((not (equal path-a path-b)) (string-lessp path-a path-b))
          (t (< (or (plist-get a :line-start) 0) (or (plist-get b :line-start) 0))))))

(defun omacs-mr-doc--append-entry (node heading text)
  "Append one item TEXT to subsection HEADING of issue NODE."
  (let ((existing (cl-find heading (omacs-mr-doc--children node 'headline)
                           :test #'equal :key #'omacs-mr-doc--headline-title)))
    (omacs-mr-doc--queue-section
     node heading (concat (when existing (concat (omacs-mr-doc--position-text existing) "\n")) text))))

(defun omacs-mr-doc--queue-later (round result validate)
  "Queue previous RESULT of ROUND, validating any new place with VALIDATE."
  (pcase-let* ((`(,issue . ,node) (omacs-mr-doc--issue (plist-get result :id)))
               (head (plist-get round :head))
               (short (omacs-mr-doc--short-sha head))
               (status (plist-get result :status))
               (originals (list nil)))
    (omacs-mr-doc--queue-state issue node 'later status)
    (let ((properties (list :later (format "%s at %s" status short))))
      (if (and (eq status 'open)
               (omacs-mr-doc--valid-place-p (plist-get result :path) (plist-get result :line-start)
                                            (plist-get result :line-end) validate))
          (let ((place (omacs-mr-doc--issue-place result (lambda (&rest _) t) originals)))
            ;; Keep both property changes in the same drawer edit.
            (omacs-mr-doc--queue-place issue node (append place properties) originals))
        (omacs-mr-doc--queue-props (omacs-mr-doc--section-drawer node) properties
                                  omacs-mr-doc--issue-properties)))
    (omacs-mr-doc--append-entry
     node "Later rounds"
     (format "- Round %d at ~%s~: %s.\n%s\n" (plist-get round :number) short status
             (omacs-mr-doc--indent (omacs-mr-doc--prose (plist-get result :note) head validate) 2)))))

(defun omacs-mr-doc-write-round (file round validate &optional refresh)
  "Write ROUND to FILE in one edit; VALIDATE checks its places."
  (omacs-mr-doc--check-sha (plist-get round :head))
  (omacs-mr-doc--edit
   file refresh
   (lambda ()
     (let* ((old (plist-get omacs-mr-doc--document :summary))
            (number (plist-get round :number))
            (head (plist-get round :head))
            (last (omacs-mr-doc--maximum-id))
            (section (omacs-mr-doc--top "Summary"))
            (issues (cl-stable-sort (copy-sequence (plist-get round :issues)) #'omacs-mr-doc--issue-before-p))
            (start (omacs-mr-doc--end (omacs-mr-doc--top "Issues")))
            (seen (make-hash-table :test #'equal))
            ids)
       (unless (= number (1+ (or (plist-get old :number) 0)))
         (omacs-mr-doc--refuse "Unexpected round number %s" number))
       (unless (equal head (plist-get omacs-mr-doc--document :head))
         (omacs-mr-doc--refuse "The round is for another head"))
       (dolist (result (plist-get round :previous))
         (let ((id (plist-get result :id)))
           (when (gethash id seen) (omacs-mr-doc--refuse "Duplicate later result for %s" id))
           (puthash id t seen)
           (omacs-mr-doc--queue-later round result validate)))
       (omacs-mr-doc--queue-body
        section (concat (omacs-mr-doc--round-summary round validate)
                        (when old
                          (format "** Round %d at %s\n%s"
                                  (plist-get old :number) (plist-get old :head)
                                  (buffer-substring-no-properties (omacs-mr-doc--body-start section)
                                                                  (omacs-mr-doc--body-end section))))))
       (dolist (issue issues)
         (let ((id (format "I%d" (cl-incf last))))
           (push id ids)
           (omacs-mr-doc--queue start start (omacs-mr-doc--render-issue issue id number head validate) 100)))
       (omacs-mr-doc--queue-history (omacs-mr-doc--round-history round) (plist-get round :time))
       (nreverse ids)))))

(defun omacs-mr-doc-record-round-failure (file number reason &optional prose time refresh)
  "Record a failed round NUMBER in FILE, preserving PROSE when nonempty."
  (omacs-mr-doc--edit
   file refresh
   (lambda ()
     (when (and prose (not (string-empty-p (string-trim prose))))
       (let ((end (omacs-mr-doc--end (omacs-mr-doc--top "Summary"))))
         (omacs-mr-doc--queue end end
                              (concat "** Unstructured review\n"
                                      (omacs-mr-doc-literal-block prose "text") "\n"))))
     (omacs-mr-doc--queue-history (format "Round %d failed: %s." number reason) time)
     t)))

(defun omacs-mr-doc--check-conversation (issue)
  "Refuse a conversation change to a closed or locked ISSUE."
  (when (or (memq (plist-get issue :state) '(SENT FIXED OBSOLETE)) (plist-get issue :draft-id))
    (omacs-mr-doc--refuse "Issue %s is closed or locked by a send" (plist-get issue :id))))

(defun omacs-mr-doc--queue-withdrawal (issue node status)
  "Set ISSUE NODE's withdrawal mark for a conversation STATUS."
  (unless (memq status '(withdrawn open)) (omacs-mr-doc--refuse "Invalid conversation status %s" status))
  (let ((time (omacs-mr-doc--timestamp)))
    (omacs-mr-doc--queue-props (omacs-mr-doc--section-drawer node)
                              (list :withdrawn (when (eq status 'withdrawn) time))
                              omacs-mr-doc--issue-properties)
    (omacs-mr-doc--append-entry node "Changes by the conversation"
                               (format "- %s %s.\n" time (if (eq status 'withdrawn) "Withdrawn" "Withdrawal cleared")))
    (omacs-mr-doc--queue-history (format "%s %s by the conversation."
                                         (if (eq status 'withdrawn) "Withdrew" "Reopened") (plist-get issue :id)) time)))

(defun omacs-mr-doc-withdraw (file id withdrawn &optional refresh)
  "Mark ID in FILE as WITHDRAWN or clear the mark, retaining its state."
  (omacs-mr-doc--edit
   file refresh
   (lambda ()
     (pcase-let ((`(,issue . ,node) (omacs-mr-doc--issue id)))
       (omacs-mr-doc--check-conversation issue)
       (omacs-mr-doc--queue-withdrawal issue node (if withdrawn 'withdrawn 'open))
       id))))

(defun omacs-mr-doc--patched (before patch keys)
  "Return BEFORE plus any KEYS explicitly provided in PATCH."
  (let ((merged (copy-sequence before)))
    (dolist (key keys)
      (when (plist-member patch key) (setq merged (plist-put merged key (plist-get patch key)))))
    merged))

(defun omacs-mr-doc--amend (before node patch head validate)
  "Queue amendment of BEFORE at NODE with PATCH, checking places at HEAD."
  (omacs-mr-doc--check-conversation before)
  (let* ((keys '(:title :severity :path :line-start :line-end :explanation :flow :walkthrough :suggestion :code))
         (merged (omacs-mr-doc--patched before patch keys))
         (originals (list nil))
         (drawer (omacs-mr-doc--section-drawer node))
         (after-place (omacs-mr-doc--after-place drawer (plist-get before :path) (plist-get before :lines)))
         (section (omacs-mr-doc--section node))
         (id (plist-get before :id))
         (status (plist-get patch :status))
         (current-withdrawn (plist-get before :withdrawn))
         (time (omacs-mr-doc--timestamp))
         changed)
    (when (and status (not (memq status '(open withdrawn))))
      (omacs-mr-doc--refuse "Invalid conversation status %s" status))
    (dolist (key keys)
      (when (and (plist-member patch key) (not (equal (plist-get before key) (plist-get patch key))))
        (push key changed)))
    (when (cl-intersection '(:title :severity) changed)
      (let ((title (omacs-mr-doc--short (plist-get merged :title) "title" originals t)))
        (omacs-mr-doc--queue (omacs-mr-doc--begin node) (omacs-mr-doc--body-start node)
                            (omacs-mr-doc--issue-title id (plist-get before :state) (plist-get merged :severity) title))
        (omacs-mr-doc--queue-original node "title" (cdr (assoc "title" (car originals))) after-place)))
    (when (memq :explanation changed)
      (omacs-mr-doc--queue (omacs-mr-doc--original-end section after-place) (omacs-mr-doc--body-end node)
                          (concat (omacs-mr-doc--prose (plist-get merged :explanation) head validate) "\n\n")))
    (cond ((memq :walkthrough changed)
           (omacs-mr-doc--queue-section node "Code walkthrough" (omacs-mr-doc--walkthrough merged head validate)))
          ((memq :flow changed)
           (omacs-mr-doc--queue-flow node (plist-get merged :flow))))
    (when (memq :suggestion changed)
      (omacs-mr-doc--queue-section node "Suggested fix"
                                  (omacs-mr-doc--prose (plist-get merged :suggestion) head validate)))
    (when (cl-intersection '(:path :line-start :line-end :code) changed)
      (let ((paths (list nil)))
        (unless (or (plist-member patch :code)
                    (not (cl-intersection '(:path :line-start :line-end) changed)))
          (setq merged (plist-put merged :code nil)))
        (omacs-mr-doc--queue-place before node (omacs-mr-doc--issue-place merged validate paths) paths)))
    (when (and status (or (eq status 'withdrawn) current-withdrawn))
      (omacs-mr-doc--queue-props drawer (list :withdrawn (when (eq status 'withdrawn) time))
                                omacs-mr-doc--issue-properties))
    (omacs-mr-doc--append-entry
     node "Changes by the conversation"
     (concat (format "- %s %s\n" time
                     (cond ((eq status 'withdrawn) "Withdrawn.")
                           (current-withdrawn (if (eq status 'open) "Withdrawal cleared." "Amended."))
                           (changed "Amended.") (t "No fields changed.")))
             (when changed
               (omacs-mr-doc--indent
                (omacs-sched-store-example-block
                 (mapconcat (lambda (key) (format "%s: %S" (substring (symbol-name key) 1) (plist-get before key)))
                            (nreverse changed) "\n"))
                2))))
    (omacs-mr-doc--queue-history (format "Changed %s by the conversation." id) time)
    id))

(defun omacs-mr-doc-write-issue (file issue validate &optional refresh)
  "Add or amend ISSUE in FILE, checking its places with VALIDATE."
  (omacs-mr-doc--edit
   file refresh
   (lambda ()
     (let ((id (plist-get issue :id))
           (head (plist-get omacs-mr-doc--document :head)))
       (if id
           (pcase-let ((`(,before . ,node) (omacs-mr-doc--issue id)))
             (omacs-mr-doc--amend before node issue head validate))
         (let* ((id (format "I%d" (1+ (omacs-mr-doc--maximum-id))))
                (time (omacs-mr-doc--timestamp))
                (end (omacs-mr-doc--end (omacs-mr-doc--top "Issues")))
                (withdrawn (eq (plist-get issue :status) 'withdrawn)))
           (when (and (plist-get issue :status) (not (memq (plist-get issue :status) '(open withdrawn))))
             (omacs-mr-doc--refuse "Invalid conversation issue status"))
           (omacs-mr-doc--queue
            end end (concat (omacs-mr-doc--render-issue issue id 'conversation head validate (and withdrawn time))
                            "*** Changes by the conversation\n"
                            (format "- %s %s\n\n" time (if withdrawn "Added and withdrawn." "Added."))) 100)
           (omacs-mr-doc--queue-history (format "Added %s by the conversation." id) time)
           id))))))

(provide 'omacs-mr-doc)
;;; omacs-mr-doc.el ends here
