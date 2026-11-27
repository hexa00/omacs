;;; omacs-files.el --- Changed files and code window display  -*- lexical-binding: t; -*-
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

;; `omacs-code-window-p' recognizes windows where code can be displayed.
;; `omacs-files-display-buffer' chooses a code window for a non-file buffer.
;; `omacs-files-visit', `omacs-files-peek', and `omacs-files-visit-here' open
;; files at a line.  Their interactive counterparts are `omacs-visit',
;; `omacs-peek', and `omacs-visit-here', with file lookup customizable via
;; `omacs-file-at-point-functions'.  `omacs-files-follow' queues a background
;; peek on a frame showing the session's transcript.
;; `omacs-files-refresh-visitors' updates unmodified visitors after an
;; editor-initiated disk change without recording a ledger edit.
;; `omacs-files-visitors' finds all direct visitors, including aliases.
;;
;; `omacs-ledger' returns the in-memory ledger of a session id.
;; `omacs-ledger-entries', `omacs-ledger-entry', `omacs-ledger-summary',
;; `omacs-ledger-edits-of-call', `omacs-ledger-baseline' and
;; `omacs-ledger-mark-reviewed' are its public interface.
;; `omacs-ledger-baseline-note' explains a Git baseline that cannot yet
;; supply bytes.  `omacs-ledger-await-baseline' resumes a view when a pending
;; read completes.  `omacs-ledger-edited-since-p' compares the file to the
;; last edit or observation.
;; `omacs-files-entry-at-point' finds the ledger entry in the changed-files view.
;; `omacs-files-visit-entry' also opens deleted entries' last-known contents.
;; The interactive views are `omacs-changed-files', `omacs-visit-last-edit'
;; and `omacs-follow-mode'.
;;
;; Pre-tool snapshots are best effort.  The write path is checked in the
;; toolcall_delta that completes it, but live runs measured only 6.3 ms,
;; 32 ms, or 209 ms between that frame and the completed write.
;;
;; An `omacs-ledger-entry' has:
;;   ledger        Owning ledger.
;;   key           Current true name; the lookup key, not the display path.
;;   path          Absolute reported path (possibly through a symbolic link).
;;   previous-path Absolute previous path after a rename, otherwise nil.
;;   state         Display state: `created', `modified', `deleted', `renamed',
;;                 or `unreported'.  An unknown baseline can display as new.
;;   edits         `omacs-ledger-edit' records, newest first.
;;   baseline      (ORIGIN . BYTES) before the first edit in this session.
;;   seen-absent   Omacs saw the path absent before creation and each move.
;;                 Unlike the display state, this can authorize deletion.
;;   rename-collision  A rename crossed another entry or an unproven target.
;;   turn-baselines Table keyed by turn; the same pair before its first edit.
;;   reviewed-hash Marked fingerprint; cleared by another edit.
;;   agent-hash    SHA-256 the agent left, `:absent', or nil if not known.
;;   agent-stat    File attributes used when hashing would require a large read.
;;   conflict      Non-nil if an edit encountered a modified visiting buffer.
;;   size, binary  Byte size and binary flag for the current or deleted file.
;;   added, removed  Cumulative known line counts.
;;   unseen        Number of live edits not yet shown for this entry.
;;
;; An `omacs-ledger-edit' has:
;;   entry         The containing entry, which can later change path.
;;   call-id, agent, turn  The tool call's id, agent (nil for main), and turn.
;;   path, previous-path  Absolute target and rename source of this edit.
;;   operation     `create', `update', `delete', `rename', or `unreported'.
;;   line, time    One-based first changed line and seconds since the epoch.
;;   baseline      (ORIGIN . BYTES) immediately before this edit.
;;   after         Literal bytes immediately after this edit, if available.
;;   diff          The tool's numbered display diff, not a unified patch.
;;
;; Baseline origins are `old-text', `snapshot', `git' and `none'.

;;; Code:

(require 'cl-lib)
(require 'omacs)
(require 'pulse)
(require 'rx)
(require 'json)
(require 'omacs-session)
(require 'subr-x)
(require 'tabulated-list)

(declare-function omacs-display-auxiliary "omacs" (buffer))
(declare-function omacs-local-file-name-p "omacs" (name))
(declare-function omacs-review-file "omacs-review")
(declare-function omacs-review-session "omacs-review")
(declare-function omacs-review-ediff "omacs-review")
(declare-function omacs-review-revert-file "omacs-review")

(defvar omacs-transcript-header-functions)

(defvar omacs-files--follow-transcript nil
  "Transcript for the follow peek currently being displayed.")

(defvar omacs-files-display-functions nil
  "Hook run with the live window returned by `omacs-files-display-buffer'.")

(defun omacs-files--ordinary-window-p (window)
  "Return non-nil if WINDOW is live and outside minibuffers and popups."
  (and (window-live-p window)
       (not (window-minibuffer-p window))
       (not (window-parameter window 'window-side))
       (not (window-parameter window 'popup))
       (not (window-parameter window 'no-other-window))))

(defun omacs-code-window-p (window)
  "Return non-nil if WINDOW is eligible for displaying code.
Review buffers and sub-agent transcripts can occupy code windows."
  (and (omacs-files--ordinary-window-p window)
       (not (window-dedicated-p window))
       (not (omacs-conversation-buffer-p (window-buffer window)))))

(defun omacs-files--code-receiver (buffer windows avoid)
  "Find a code window for BUFFER among WINDOWS, excluding AVOID.
Prefer a window that already shows BUFFER, then the most recently used."
  (let (recent)
    (catch 'receiver
      (dolist (window windows)
        (when (and (not (eq window avoid)) (omacs-code-window-p window))
          (when (eq (window-buffer window) buffer)
            (throw 'receiver window))
          (when (or (not recent)
                    (> (window-use-time window) (window-use-time recent)))
            (setq recent window))))
      recent)))

(defun omacs-files--here-transcript (windows origin transcript)
  "Find an ordinary transcript window among WINDOWS.
Use TRANSCRIPT when supplied; otherwise prefer the session of ORIGIN."
  (let ((session (buffer-local-value 'omacs-buffer-session (window-buffer origin)))
        fallback)
    (catch 'transcript
      (dolist (window windows)
        (when (omacs-files--ordinary-window-p window)
          (let ((buffer (window-buffer window)))
            (when (eq (buffer-local-value 'omacs-buffer-kind buffer) 'transcript)
              (cond
               ((eq buffer transcript) (throw 'transcript window))
               ((not transcript)
                (when (eq (buffer-local-value 'omacs-buffer-session buffer) session)
                  (throw 'transcript window))
                (unless fallback
                  (setq fallback window))))))))
      fallback)))

(defun omacs-files--largest-main-window (windows)
  "Return the largest of WINDOWS outside the side windows."
  (let ((largest-area 0) largest)
    (dolist (window windows largest)
      (unless (window-parameter window 'window-side)
        (let ((area (* (window-total-width window) (window-total-height window))))
          (when (> area largest-area)
            (setq largest window
                  largest-area area)))))))

(defun omacs-files--split-receiver (windows origin transcript)
  "Split a code window off one of WINDOWS, or return nil.
ORIGIN is the selected window; TRANSCRIPT is non-nil only for follow."
  (let* ((follow-from-code (and transcript (omacs-code-window-p origin)))
         (here (unless follow-from-code
                 (omacs-files--here-transcript windows origin transcript)))
         (base (or (and follow-from-code origin)
                   here
                   (omacs-files--largest-main-window windows)))
         (window (and base
                      (condition-case nil
                          (split-window base nil (if here omacs-file-split-direction 'right))
                        (error nil)))))
    (when (and (omacs-files--ordinary-window-p window) (not (memq window windows)))
      (set-window-dedicated-p window nil)
      window)))

(defun omacs--display-in-code-window (buffer alist)
  "Display BUFFER in a code window and return that window, or nil.
This is a `display-buffer' action function.  In ALIST,
`inhibit-same-window' excludes the selected window."
  (let* ((frame (selected-frame))
         (origin (selected-window))
         (windows (window-list frame 'nomini))
         (avoid (and (alist-get 'inhibit-same-window alist) origin))
         (receiver (omacs-files--code-receiver buffer windows avoid)))
    (if receiver
        (window--display-buffer buffer receiver 'reuse alist)
      (when-let* ((created (omacs-files--split-receiver
                            windows origin omacs-files--follow-transcript)))
        (window--display-buffer buffer created 'window (cons '(dedicated) alist))))))

(defun omacs-files-display-buffer (buffer &optional peek)
  "Display BUFFER by the code window policy and return its window, or nil.
Do not select the window.  If PEEK is non-nil, avoid the selected window.
`omacs-display-file-function' may supply a different policy; its function
receives (BUFFER PEEK), must not select a window, and must respect PEEK.
With the built-in policy, `display-buffer-alist' retains its usual precedence."
  (let ((window (if omacs-display-file-function
                    (funcall omacs-display-file-function buffer peek)
                  (display-buffer
                   buffer
                   `((omacs--display-in-code-window display-buffer-no-window)
                     (allow-no-window . t)
                     (inhibit-same-window . ,peek)
                     (inhibit-switch-frame . ,peek))))))
    (when (window-live-p window)
      (run-hook-with-args 'omacs-files-display-functions window))
    window))

(defun omacs-files--show-line (window line)
  "Move WINDOW to one-based LINE and pulse it, without selecting WINDOW.
With nil LINE, pulse the line at WINDOW's existing point."
  (with-current-buffer (window-buffer window)
    (let ((position
           (save-excursion
             (goto-char (window-point window))
             (when line
               (goto-char (point-min))
               (forward-line (1- (max 1 line))))
             (let ((overlay (make-overlay (line-beginning-position)
                                          (line-beginning-position 2))))
               (overlay-put overlay 'window window)
               (overlay-put overlay 'pulse-delete t)
               (pulse-momentary-highlight-overlay overlay))
             (point))))
      (set-window-point window position)))
  window)

(defun omacs-files--present (file buffer line peek)
  "Display FILE's visiting BUFFER at LINE, without selecting if PEEK."
  (let* ((origin (selected-window))
         (window (omacs-files-display-buffer buffer peek)))
    (if (and (window-live-p window) (or (not peek) (not (eq window origin))))
        (progn
          (unless peek
            (select-window window))
          (omacs-files--show-line window line))
      (message "No window for %s; use C-u RET to visit here" (file-name-nondirectory file))
      nil)))

(defun omacs-files--visiting-buffer (file)
  "Visit FILE without offering to discard a modified visitor."
  (unless (setq file (omacs-files--path default-directory file))
    (user-error "Not a local file name"))
  (or (when-let* ((buffer (find-buffer-visiting file))
                  ((buffer-modified-p buffer)))
        buffer)
      (find-file-noselect file)))

(defun omacs-files--open (file line peek)
  "Visit FILE at LINE, leaving focus untouched when PEEK is non-nil."
  (omacs-files--present file (omacs-files--visiting-buffer file) line peek))

(defun omacs-files-visit (file &optional line)
  "Visit FILE in a code window, select it, and pulse its one-based LINE.
If LINE is nil, pulse the line already at point.  Return the window,
or nil if no receiver is available."
  (omacs-files--open file line nil))

(defun omacs-files-peek (file &optional line)
  "Display FILE at one-based LINE and pulse it without selecting its window.
Avoid the selected window, even if it already shows FILE.  If LINE is nil,
pulse the line already at point.  Return the window, or nil if no receiver
is available."
  (omacs-files--open file line t))

(defun omacs-files--show-here (buffer line)
  "Show BUFFER in the selected window and pulse LINE."
  (when (window-minibuffer-p)
    (user-error "Cannot visit a file in the minibuffer"))
  (let ((window (selected-window))
        (switch-to-buffer-obey-display-actions nil))
    (unless (eq buffer (window-buffer window))
      (set-window-dedicated-p window nil))
    (switch-to-buffer buffer nil t)
    (omacs-files--show-line window line)))

(defun omacs-files-visit-here (file &optional line)
  "Visit FILE in the selected window and pulse its one-based LINE.
If LINE is nil, pulse the line already at point.  Return the window."
  (omacs-files--show-here (omacs-files--visiting-buffer file) line))

(defun omacs-files--file-properties ()
  "Return the file and line encoded as text properties at point."
  (when-let* ((file (get-text-property (point) 'omacs-file)))
    (cons file (get-text-property (point) 'omacs-line))))

(defvar omacs-file-at-point-functions '(omacs-files--file-properties)
  "Abnormal hook for finding an omacs file reference at point.
Each function is called with no arguments and should return (FILE . LINE)
with an absolute file name and a one-based line number (or nil for LINE),
or nil to allow the next function to try.")

(defun omacs-files--file-at-point ()
  "Return the file and line at point, or report that there is no reference."
  (or (run-hook-with-args-until-success 'omacs-file-at-point-functions)
      (user-error "No omacs file reference at point")))

(defun omacs-visit (&optional here)
  "Visit the omacs file reference at point.
With prefix argument HERE, visit the file in the selected window."
  (interactive "P")
  (pcase-let ((`(,file . ,line) (omacs-files--file-at-point)))
    (if here
        (omacs-files-visit-here file line)
      (omacs-files-visit file line))))

(defun omacs-peek ()
  "Peek at the omacs file reference at point without moving focus."
  (interactive)
  (pcase-let ((`(,file . ,line) (omacs-files--file-at-point)))
    (omacs-files-peek file line)))

(defun omacs-visit-here ()
  "Visit the omacs file reference at point in the selected window."
  (interactive)
  (omacs-visit t))

(defconst omacs-files--follow-interval 0.3
  "Seconds between automatic file displays.")

(defvar-local omacs-files--follow-pending nil
  "Latest (FILE LINE ON-DISPLAY) scheduled to follow in this transcript.")

(defvar-local omacs-files--follow-timer nil
  "Timer waiting to display this transcript's pending edit, or nil.
Remains non-nil while its callback runs, to handle edits that arrive then.")

(defun omacs-files--follow-frame (transcript)
  "Return the most recently selected visible frame showing TRANSCRIPT."
  (let ((selected (selected-frame)) (latest -1) recent)
    (catch 'frame
      (dolist (frame (visible-frame-list))
        ;; Saved workspace configurations do not count as live windows.
        (when (get-buffer-window transcript frame)
          (when (eq frame selected)
            (throw 'frame frame))
          (let ((time (if (fboundp 'frame-use-time)
                          (frame-use-time frame)
                        (window-use-time (frame-selected-window frame)))))
            (when (> time latest)
              (setq latest time
                    recent frame)))))
      recent)))

(defun omacs-files--follow-visit (file)
  "Visit FILE unless Emacs would ask about its local variables."
  (let ((existing (buffer-list))
        provisional)
    (unwind-protect
        (or (catch 'omacs-files--local-variable-question
              ;; Emacs selects the mode and classifies both kinds of locals
              ;; using the user's settings. Stop only at confirmation.
              (cl-letf (((symbol-function 'hack-local-variables-confirm)
                         (lambda (&rest _)
                           (setq provisional (find-buffer-visiting file))
                           (throw 'omacs-files--local-variable-question nil))))
                (find-file-noselect file 'nowarn)))
            (progn
              (message "omacs follow skipped %s; visit it explicitly"
                       (file-name-nondirectory file))
              nil))
      (when (and (buffer-live-p provisional) (not (memq provisional existing))
                 (not (buffer-modified-p provisional)))
        (with-current-buffer provisional
          (let ((kill-buffer-query-functions nil)
                (kill-buffer-hook nil)
                (delete-auto-save-files nil))
            (kill-buffer provisional)))))))

(defun omacs-files--follow-file (transcript file line)
  "Show FILE at LINE in a visible frame of TRANSCRIPT, without taking focus."
  (when-let* ((frame (omacs-files--follow-frame transcript))
              ((file-regular-p file))
              (size (file-attribute-size (file-attributes (file-truename file)))))
    (if (and large-file-warning-threshold (> size large-file-warning-threshold))
        (progn
          (message "omacs follow skipped large file: %s" (file-name-nondirectory file))
          nil)
      (let ((buffer (or (find-buffer-visiting file)
                        (omacs-files--follow-visit file)))
            (omacs-files--follow-transcript transcript))
        (when buffer
          (with-selected-frame frame
            (omacs-files--present file buffer line t)))))))

(defun omacs-files--follow-flush (transcript)
  "Display TRANSCRIPT's latest pending edit unless a minibuffer is active."
  (when (buffer-live-p transcript)
    (with-current-buffer transcript
      (unwind-protect
          (cond
           ((not (omacs-files--follow-frame transcript))
            (setq omacs-files--follow-pending nil))
           ((not (active-minibuffer-window))
            (pcase-let ((`(,file ,line ,on-display) omacs-files--follow-pending))
              (setq omacs-files--follow-pending nil)
              (condition-case err
                  (when-let* ((window (omacs-files--follow-file transcript file line))
                              (on-display))
                    (funcall on-display window))
                (file-error
                 (message "omacs follow: %s" (error-message-string err)))))))
        (setq omacs-files--follow-timer nil)
        (when omacs-files--follow-pending
          (omacs-files--schedule-follow transcript))))))

(defun omacs-files--schedule-follow (transcript)
  "Start a single follow timer for TRANSCRIPT in its buffer."
  (setq omacs-files--follow-timer
        (run-at-time omacs-files--follow-interval nil #'omacs-files--follow-flush transcript)))

(defun omacs-files-follow (transcript file &optional line on-display)
  "Queue a background peek of FILE at one-based LINE for TRANSCRIPT.
Call this for a successful edit when the session's follow mode is on.
The latest edit within a 300 ms interval wins.  Do nothing when no visible
window shows TRANSCRIPT; defer while the minibuffer is active.  Apply the
same display policy as `omacs-files-peek', from the transcript's frame.
Call ON-DISPLAY with the receiving window if the peek succeeds."
  (when-let* (((buffer-live-p transcript))
              (file (omacs-files--path default-directory file))
              ((omacs-files--follow-frame transcript)))
    (with-current-buffer transcript
      (setq omacs-files--follow-pending (list file line on-display))
      (unless omacs-files--follow-timer
        (omacs-files--schedule-follow transcript)))))

(cl-defstruct (omacs-ledger (:constructor omacs-files--make-ledger))
  "In-memory edits attributed to one session identity."
  session (follow omacs-follow) (unseen 0) (snapshot-bytes 0)
  (index (make-hash-table :test #'equal)) order tail last-edit
  (named (make-hash-table :test #'equal))
  (completed (make-hash-table :test #'equal))
  (pending (make-hash-table :test #'equal))
  (by-call (make-hash-table :test #'equal))
  (ast-previews (make-hash-table :test #'equal))
  git-note git-jobs git-reading)

(cl-defstruct (omacs-ledger-entry (:constructor omacs-files--make-entry))
  "One edited file.  See the commentary for the field meanings."
  ledger key path previous-path state edits baseline seen-absent rename-collision
  (turn-baselines (make-hash-table :test #'eql))
  reviewed-hash agent-hash agent-stat conflict size binary (added 0) (removed 0) (unseen 0))

(cl-defstruct (omacs-ledger-edit (:constructor omacs-files--make-edit))
  "One operation on one file.  See the commentary for the field meanings."
  entry call-id agent turn path previous-path operation line time baseline after diff)

(cl-defstruct (omacs-files--image (:constructor omacs-files--make-image))
  hash stat size binary bytes)

(cl-defstruct (omacs-files--candidate (:constructor omacs-files--make-candidate))
  key absent hash bytes)

(defvar omacs-files--ledgers (make-hash-table :test #'equal)
  "The file ledgers indexed by omp session id.")

(defun omacs-ledger (session)
  "Return the ledger for SESSION's current id."
  (let* ((id (omacs-session-id session))
         (provisional (omacs-session-get session :files-provisional))
         (ledger (or (and id (gethash id omacs-files--ledgers))
                     provisional
                     (omacs-files--make-ledger))))
    (setf (omacs-ledger-session ledger) session)
    (if id
        (progn
          (puthash id ledger omacs-files--ledgers)
          (when provisional
            (omacs-session-put session :files-provisional nil)))
      (omacs-session-put session :files-provisional ledger))
    ledger))

(defun omacs-ledger-entries (ledger)
  "Return LEDGER's entries in first-edit order.  Do not mutate the list."
  (omacs-ledger-order ledger))

(defun omacs-files--path (directory path)
  "Expand plain local PATH relative to DIRECTORY, or return nil."
  (when (and (omacs-local-file-name-p path)
             (not (string-match-p "\\`[[:alpha:]][[:alnum:]+.-]*://" path)))
    (let ((file (expand-file-name path directory)))
      (when (omacs-local-file-name-p file)
        file))))

(defun omacs-files--true-name (file)
  "Return FILE's true name, including when its last component is absent."
  (condition-case nil
      (file-truename file)
    (file-error file)))

(defun omacs-ledger-entry (ledger file)
  "Look up FILE, absolute or relative to LEDGER's session directory."
  (when-let* ((session (omacs-ledger-session ledger))
              (path (omacs-files--path (omacs-session-cwd session) file)))
    (gethash (omacs-files--true-name path) (omacs-ledger-index ledger))))

(defun omacs-ledger-edits-of-call (ledger call-id)
  "Return LEDGER's edits from CALL-ID in result order."
  (reverse (gethash call-id (omacs-ledger-by-call ledger))))

(defun omacs-ledger-baseline (entry &optional turn)
  "Return ENTRY's (ORIGIN . BYTES) baseline for the session or for TURN.
Return nil if TURN is supplied and did not edit ENTRY."
  (if turn
      (gethash turn (omacs-ledger-entry-turn-baselines entry))
    (omacs-ledger-entry-baseline entry)))

(defun omacs-ledger-summary (session)
  "Return SESSION's :files, :unreviewed, :added, :removed and :unseen totals."
  (let* ((ledger (omacs-ledger session))
         (unreviewed 0) (added 0) (removed 0))
    (dolist (entry (omacs-ledger-order ledger))
      (unless (omacs-ledger-entry-reviewed-hash entry)
        (cl-incf unreviewed))
      (cl-incf added (omacs-ledger-entry-added entry))
      (cl-incf removed (omacs-ledger-entry-removed entry)))
    (list :files (hash-table-count (omacs-ledger-index ledger))
          :unreviewed unreviewed :added added :removed removed
          :unseen (omacs-ledger-unseen ledger))))

(defun omacs-files--snapshot-room (ledger)
  "Return the maximum byte size of another snapshot in LEDGER."
  (min omacs-baseline-max-file-bytes
       (- omacs-baseline-max-total-bytes (omacs-ledger-snapshot-bytes ledger))))

(defun omacs-files--read-snapshot (file limit)
  "Read at most LIMIT literal bytes from regular FILE, or return nil."
  (when (and (>= limit 0) (file-regular-p file))
    (condition-case nil
        (let ((size (file-attribute-size (file-attributes file))))
          (when (and size (<= size limit))
            (with-temp-buffer
              (set-buffer-multibyte nil)
              (insert-file-contents-literally file nil 0 (1+ limit))
              (when (<= (buffer-size) limit)
                (buffer-string)))))
      (file-error nil))))

(defun omacs-files--binary-p (bytes)
  "Return non-nil for BYTES containing NUL or a non-UTF-8 prefix."
  (or (string-search "\0" bytes)
      (let* ((end (min 4096 (length bytes)))
             (prefix (decode-coding-string (substring bytes 0 end) 'utf-8-unix)))
        (cl-loop for index below (max 0 (- (length prefix) (if (< end (length bytes)) 3 0)))
                 thereis (eq (char-charset (aref prefix index)) 'eight-bit)))))

(defun omacs-files--observed-absent-p (file)
  "Check that FILE is missing, not a dangling link or inaccessible path."
  (unless (file-symlink-p file)
    (let ((dir (file-name-directory file)))
      (while (and (not (file-exists-p dir))
                  (not (file-symlink-p (directory-file-name dir)))
                  (not (equal dir (file-name-directory (directory-file-name dir)))))
        (setq dir (file-name-directory (directory-file-name dir))))
      (file-accessible-directory-p dir))))

(defun omacs-files--disk-image (file &optional room fingerprint-only)
  "Read a bounded image of FILE, retaining bytes within ROOM.
Beyond the per-file limit keep file attributes instead of a content hash.
With FINGERPRINT-ONLY, do not sample large files for binary content.
A missing file has hash `:absent'; an unreadable file has no image."
  (condition-case nil
      (let* ((target (omacs-files--true-name file))
             (attrs (file-attributes target))
             (size (and attrs (file-attribute-size attrs)))
             (limit omacs-baseline-max-file-bytes))
        (cond
         ((not attrs)
          (when (omacs-files--observed-absent-p file)
            (omacs-files--make-image :hash :absent)))
         ((and fingerprint-only (> size limit) (file-regular-p target))
          (omacs-files--make-image :stat (omacs-files--attribute-mark attrs)))
         ((file-regular-p target)
          (with-temp-buffer
            (set-buffer-multibyte nil)
            (insert-file-contents-literally target nil 0
                                            (if (> size limit) (min size 4100) (1+ limit)))
            (let ((complete (and (<= size limit) (= size (buffer-size)))))
              (omacs-files--make-image
               :hash (and complete (secure-hash 'sha256 (current-buffer)))
               :stat (omacs-files--attribute-mark attrs)
               :size size
               :binary (or (search-forward "\0" nil t)
                           (omacs-files--binary-p
                            (buffer-substring-no-properties (point-min)
                                                            (min (point-max) 4100))))
               :bytes (and complete room (<= size room) (buffer-string))))))))
    (file-error nil)))

(defun omacs-files--disk-fingerprint (file)
  "Return a bounded content or attribute fingerprint for FILE, or nil."
  (when-let* ((image (omacs-files--disk-image file nil t)))
    (or (omacs-files--image-hash image) (omacs-files--image-stat image))))

(defconst omacs-files--git-timeout 3
  "Seconds allowed for a single Git subprocess.")

(defconst omacs-files--git-status-limit 512
  "Maximum paths whose attributes a Git status snapshot examines.")

(defconst omacs-files--git-output-limit (* 512 1024)
  "Maximum bytes of porcelain output retained per status snapshot.")

(defvar omacs-files--baseline-notes (make-hash-table :test #'eq :weakness 'key)
  "Diagnostics for Git baselines that cannot supply bytes.")

(defvar omacs-files--baseline-waiters (make-hash-table :test #'eq :weakness 'key)
  "Callbacks waiting for a queued Git baseline to resolve.")

(defun omacs-ledger-baseline-note (baseline)
  "Return the diagnostic for BASELINE when its Git bytes are unavailable."
  (if (eq (gethash baseline omacs-files--baseline-waiters :ready) :ready)
      (gethash baseline omacs-files--baseline-notes)
    "Git baseline is still being read."))

(defun omacs-ledger-await-baseline (baseline callback)
  "If BASELINE is pending, register CALLBACK and return non-nil.
Call CALLBACK without arguments when the lookup finishes, even on failure."
  (let ((waiters (gethash baseline omacs-files--baseline-waiters :ready)))
    (unless (eq waiters :ready)
      (puthash baseline (cons callback waiters) omacs-files--baseline-waiters)
      t)))

(defun omacs-files--baseline-ready (baseline)
  "Resume views waiting on BASELINE."
  (let ((waiters (gethash baseline omacs-files--baseline-waiters)))
    (remhash baseline omacs-files--baseline-waiters)
    (dolist (callback waiters)
      (funcall callback))))

(defun omacs-files--git-root (directory)
  "Return the root of DIRECTORY's local Git work tree, or nil."
  (when (and directory (not (file-remote-p directory)))
    (locate-dominating-file directory ".git")))

(defun omacs-files--git (root args limit callback &optional input)
  "Run Git ARGS in ROOT asynchronously, retaining at most LIMIT bytes.
Send INPUT to stdin when supplied.  Call CALLBACK with the outcome and
stdout after closing the process."
  (let ((default-directory root)
        (exe (executable-find "git"))
        (chunks nil)
        (size 0)
        process stderr timer outcome)
    (if (not exe)
        (funcall callback 'unavailable nil)
      (condition-case err
          (progn
            ;; A pipe process makes a buffer named after itself when it
            ;; is given none.  This one is hidden and stays empty.
            (setq stderr (make-pipe-process :name "omacs-git-stderr" :noquery t
                                            :buffer (get-buffer-create " *omacs-git-stderr*" t)
                                            :filter #'ignore :sentinel #'ignore))
            (setq process
                  (make-process
                   :name "omacs-git" :connection-type 'pipe :coding 'no-conversion
                   :noquery t :command (append (list exe "--no-optional-locks") args)
                   :stderr stderr
                   :filter
                   (lambda (proc chunk)
                     (let ((remaining (- limit size)))
                       (if (> (length chunk) remaining)
                           (progn
                             (when (> remaining 0) (push (substring chunk 0 remaining) chunks))
                             (setq outcome 'limited)
                             (delete-process proc))
                         (cl-incf size (length chunk))
                         (push chunk chunks))))
                   :sentinel
                   (lambda (proc _)
                     (when (memq (process-status proc) '(exit signal closed failed))
                       (when timer (cancel-timer timer))
                       (delete-process stderr)
                       (let ((status (or outcome (if (= 0 (process-exit-status proc)) 'ok 'failed))))
                         (funcall callback status
                                  (when (memq status '(ok limited))
                                    (apply #'concat (nreverse chunks)))))))))
            (setq timer
                  (run-at-time omacs-files--git-timeout nil
                               (lambda ()
                                 (when (process-live-p process)
                                   (setq outcome 'timeout)
                                   (delete-process process)))))
            (when input
              (process-send-string process input)
              (process-send-eof process)))
        (file-error
         (when timer (cancel-timer timer))
         (when (processp process)
           (set-process-sentinel process #'ignore)
           (delete-process process))
         (when (processp stderr) (delete-process stderr))
         (omacs-log "Could not start Git: %s" (error-message-string err))
         (funcall callback 'unavailable nil))))))

(defun omacs-files--read-git-baseline (ledger root path baseline absent-ok callback)
  "Load BASELINE for PATH in ROOT within LEDGER's remaining byte budget.
When ABSENT-OK is non-nil, an absent Git object changes the origin to `none'.
Call CALLBACK when the baseline is resolved."
  (let* ((spec (encode-coding-string
                (concat "HEAD:" (file-relative-name path root))
                (or file-name-coding-system default-file-name-coding-system 'utf-8-unix)))
         (limit (max (+ 128 (omacs-files--snapshot-room ledger)) (+ 10 (length spec)))))
    (omacs-files--git
     root '("cat-file" "--batch" "-z") limit
     (lambda (status output)
       (let* ((header (when (eq status 'ok) (string-search "\n" output)))
              (size (when (and header
                               (string-match "\\`[[:xdigit:]]+ blob \\([0-9]+\\)\n" output))
                      (string-to-number (match-string 1 output)))))
         (cond
          ((and size (= (length output) (+ header size 2)))
           (if (<= size (omacs-files--snapshot-room ledger))
               (progn
                 (setcdr baseline (substring output (1+ header) (1- (length output))))
                 (cl-incf (omacs-ledger-snapshot-bytes ledger) size)
                 (remhash baseline omacs-files--baseline-notes))
             (puthash baseline "Git baseline exceeds the remaining byte budget."
                      omacs-files--baseline-notes)))
          ((and absent-ok (eq status 'ok) (equal output (concat spec " missing\n")))
           (setcar baseline 'none)
           (remhash baseline omacs-files--baseline-notes))
          (t
           (puthash baseline
                    (pcase status
                      ('limited "Git baseline exceeds the byte limit.")
                      ('timeout "Reading the Git baseline timed out.")
                      (_ "Could not read the Git baseline."))
                    omacs-files--baseline-notes))))
       (funcall callback))
     (concat spec "\0"))))

(defun omacs-files--read-next-baseline (ledger)
  "Start the next queued Git lookup for LEDGER, with only one active."
  (unless (omacs-ledger-git-reading ledger)
    (when-let* ((job (pop (omacs-ledger-git-jobs ledger))))
      (setf (omacs-ledger-git-reading ledger) t)
      (funcall job))))

(defun omacs-files--queue-baseline (ledger root path baseline absent-ok callback)
  "Queue a Git lookup of BASELINE for PATH in LEDGER and ROOT.
See `omacs-files--read-git-baseline' for ABSENT-OK and CALLBACK."
  (puthash baseline nil omacs-files--baseline-waiters)
  (push (lambda ()
          (omacs-files--read-git-baseline
           ledger root path baseline absent-ok
           (lambda ()
             (unwind-protect
                 (unwind-protect
                     (funcall callback)
                   (omacs-files--baseline-ready baseline))
               (setf (omacs-ledger-git-reading ledger) nil)
               (omacs-files--read-next-baseline ledger)))))
        (omacs-ledger-git-jobs ledger))
  (omacs-files--read-next-baseline ledger))

(defun omacs-files--wire-bytes (text)
  "Return the UTF-8 bytes of wire TEXT, or nil for an absent field."
  (when (stringp text)
    (encode-coding-string text 'utf-8-unix)))

(defconst omacs-files--streamed-path
  (rx (any "{,") (* whitespace) "\"path\"" (* whitespace) ":" (* whitespace)
      (group "\"" (* (or (not (any "\"" "\\")) (seq "\\" anything))) "\""))
  "A complete JSON string in the streamed write object's path field.")

(defun omacs-files--write-path (call)
  "Return CALL's path as soon as its write arguments supply it."
  (or (omacs-get (omacs-tool-call-args call) "path")
      (when-let* ((text (omacs-tool-call-args-text call))
                  ((string-match omacs-files--streamed-path text)))
        (condition-case nil
            (json-parse-string (match-string 1 text))
          (json-error nil)))))

(defun omacs-files--call-paths (call)
  "Return paths known from CALL's arguments or preview, not inferred from patches."
  (let* ((args (omacs-tool-call-args call))
         (path (if (equal (omacs-tool-call-name call) "write")
                   (omacs-files--write-path call)
                 (omacs-get args "path")))
         (paths (when path (list path))))
    (seq-doseq (file (omacs-get (omacs-tool-call-preview call) "files"))
      (dolist (key '("path" "rename"))
        (when-let* ((name (omacs-get file key)))
          (push name paths))))
    paths))

(defun omacs-files--call-key (call)
  "Return the stable identity of CALL, including its agent."
  (let ((id (omacs-tool-call-id call))
        (agent (omacs-tool-call-agent call)))
    (if agent (cons agent id) id)))

(defun omacs-files--capture (session ledger call key &optional paths)
  "Snapshot PATHS, or CALL's first-sighted paths, in SESSION's LEDGER under KEY."
  (let ((directory (omacs-session-cwd session))
        (candidates (gethash key (omacs-ledger-pending ledger))))
    ;; The argument stream can keep growing after the write path is known.
    (unless (and candidates (equal (omacs-tool-call-name call) "write")
                 (not (omacs-tool-call-args call)))
      (dolist (path (or paths (omacs-files--call-paths call)))
        (when-let* ((file (omacs-files--path directory path))
                    ((not (assoc file candidates))))
          (let* ((true-name (omacs-files--true-name file))
                 (existing (omacs-files--candidate-at file true-name candidates))
                 (image (unless existing
                          (omacs-files--disk-image file (omacs-files--snapshot-room ledger))))
                 (bytes (and image (omacs-files--image-bytes image)))
                 (candidate
                  (or existing
                      (omacs-files--make-candidate
                       :key true-name :bytes bytes
                       :absent (and image (eq (omacs-files--image-hash image) :absent))
                       :hash (and image (omacs-files--image-hash image))))))
            (when bytes
              (cl-incf (omacs-ledger-snapshot-bytes ledger) (length bytes)))
            (push (cons file candidate) candidates)
            (puthash key candidates (omacs-ledger-pending ledger))))))))

(defun omacs-files--candidate-at (path key candidates)
  "Return the captured candidate for PATH or its true name KEY in CANDIDATES."
  (or (cdr (assoc path candidates))
      (cl-loop for (_ . candidate) in candidates
               when (equal key (omacs-files--candidate-key candidate)) return candidate)))

(defun omacs-files--candidate-proves-absence-p (candidate key)
  "Whether CANDIDATE observed an absent path that still resolves to KEY."
  (and candidate (omacs-files--candidate-absent candidate)
       (equal key (omacs-files--candidate-key candidate))))

(defun omacs-files--release-candidates (ledger key)
  "Release snapshots of KEY not stored in LEDGER's edit records."
  (dolist (row (gethash key (omacs-ledger-pending ledger)))
    (let* ((candidate (cdr row))
           (bytes (omacs-files--candidate-bytes candidate)))
      (when bytes
        (cl-decf (omacs-ledger-snapshot-bytes ledger) (length bytes))
        (setf (omacs-files--candidate-bytes candidate) nil))))
  (remhash key (omacs-ledger-pending ledger)))

(defun omacs-files--prior-bytes (entry candidate)
  "Return prior ENTRY bytes if CANDIDATE proves they were still on disk."
  (when-let* ((edit (and entry (car (omacs-ledger-entry-edits entry))))
              (bytes (omacs-ledger-edit-after edit))
              (hash (and candidate (omacs-files--candidate-hash candidate)))
              ((equal hash (omacs-ledger-entry-agent-hash entry)))
              ((equal hash (secure-hash 'sha256 bytes))))
    bytes))

(defun omacs-files--baseline-for-result (old-text candidate post-hash prior)
  "Choose before bytes from OLD-TEXT, CANDIDATE or proven PRIOR bytes.
POST-HASH rejects snapshots that arrived after the edit."
  (let ((bytes (and candidate (omacs-files--candidate-bytes candidate))))
    (cond
     ((and bytes (not (equal post-hash (omacs-files--candidate-hash candidate)))
           (or (not old-text)
               (and (not (equal old-text bytes)) (omacs-files--binary-p bytes))))
      ;; Transfer the snapshot's reservation to the completed edit.
      (setf (omacs-files--candidate-bytes candidate) nil)
      (cons 'snapshot bytes))
     (old-text (cons 'old-text old-text))
     (prior (cons 'snapshot prior)))))

(defun omacs-files--add-entry (ledger key)
  "Append a new entry with KEY to LEDGER and return it."
  (let* ((entry (omacs-files--make-entry :ledger ledger :key key))
         (node (list entry)))
    (if-let* ((tail (omacs-ledger-tail ledger)))
        (setcdr tail node)
      (setf (omacs-ledger-order ledger) node))
    (setf (omacs-ledger-tail ledger) node)
    (puthash key entry (omacs-ledger-index ledger))
    entry))

(defun omacs-files--remove-entry (ledger entry)
  "Remove a superseded ENTRY from LEDGER's list and index."
  (remhash (omacs-ledger-entry-key entry) (omacs-ledger-index ledger))
  (cl-decf (omacs-ledger-unseen ledger) (omacs-ledger-entry-unseen entry))
  (let ((order (delq entry (omacs-ledger-order ledger))))
    (setf (omacs-ledger-order ledger) order
          (omacs-ledger-tail ledger) (last order))))

(defun omacs-files--state (entry operation)
  "Return ENTRY's new session state after OPERATION."
  (let ((state (omacs-ledger-entry-state entry)))
    (pcase operation
      ('delete 'deleted)
      ('rename 'renamed)
      ('create
       (cond
        ((omacs-ledger-entry-previous-path entry) 'renamed)
        ((or (not (omacs-ledger-entry-edits entry))
             (eq state 'created)
             (and (eq state 'deleted)
                  (eq (omacs-ledger-edit-operation (car (last (omacs-ledger-entry-edits entry))))
                      'create)))
         'created)
        (t 'modified)))
      (_ (if (memq state '(created renamed)) state 'modified)))))

(defun omacs-files--line-count (bytes)
  "Count lines in literal BYTES, including a final unterminated line."
  (if (or (not bytes) (string-empty-p bytes))
      0
    (+ (cl-count ?\n bytes) (if (string-suffix-p "\n" bytes) 0 1))))

(defun omacs-files--count-diff (diff regexp)
  "Return (ADDED . REMOVED) from DIFF lines matching REGEXP."
  (let ((start 0) (added 0) (removed 0))
    (while (string-match regexp diff start)
      (if (eq (aref diff (match-beginning 0)) ?+)
          (cl-incf added)
        (cl-incf removed))
      (setq start (match-end 0)))
    (cons added removed)))

(defun omacs-files--compare-bytes (before after)
  "Count changed lines between bounded BEFORE and AFTER byte strings."
  (when-let* ((diff (executable-find "diff")))
    (let ((file (make-temp-file "omacs-diff-")))
      (unwind-protect
          (let ((coding-system-for-write 'no-conversion)
                (coding-system-for-read 'no-conversion)
                (write-region-inhibit-fsync t))
            (write-region after nil file nil 'silent)
            (with-temp-buffer
              (set-buffer-multibyte nil)
              (insert before)
              (when (memq (call-process-region (point-min) (point-max)
                                               diff t '(t nil) nil "-U0" "--" "-" file)
                          '(0 1))
                (goto-char (point-min))
                (forward-line 2)
                (omacs-files--count-diff
                 (buffer-substring-no-properties (point) (point-max)) "^[+-].*"))))
        (delete-file file)))))

(defun omacs-files--edit-line-counts (operation diff before after binary)
  "Calculate line counts for OPERATION using DIFF or BEFORE and AFTER.
BINARY files have no line count."
  (unless binary
    (cond
     ((and diff (not (string-empty-p diff)))
      (omacs-files--count-diff diff "^[+-][0-9]+|"))
     ((eq operation 'delete) (cons 0 (omacs-files--line-count before)))
     ((and before after (not (equal before after))
           (<= (length before) omacs-baseline-max-file-bytes)
           (<= (length after) omacs-baseline-max-file-bytes))
      (omacs-files--compare-bytes before after)))))

(defun omacs-files--finish-tool-baseline (edit counts addition-lines)
  "Update EDIT when its Git baseline resolves.
COUNTS is non-nil if the result already supplied its line counts.
ADDITION-LINES is the count to use if this first write or creation
has no Git baseline."
  (let* ((entry (omacs-ledger-edit-entry edit))
         (baseline (omacs-ledger-edit-baseline edit))
         (bytes (cdr baseline))
         (binary (and bytes (omacs-files--binary-p bytes)))
         (latest (eq edit (car (omacs-ledger-entry-edits entry)))))
    (when (and latest binary)
      (setf (omacs-ledger-entry-binary entry) t))
    (when (and latest bytes (eq (omacs-ledger-edit-operation edit) 'delete))
      (setf (omacs-ledger-entry-size entry) (length bytes)))
    (when (and addition-lines (eq (car baseline) 'none))
      (setf (omacs-ledger-edit-operation edit) 'create)
      (when (and (eq baseline (omacs-ledger-entry-baseline entry))
                 (eq (omacs-ledger-entry-state entry) 'modified))
        (setf (omacs-ledger-entry-state entry) 'created)))
    (unless counts
      (when-let* ((lines (if (and addition-lines (eq (car baseline) 'none))
                            (cons addition-lines 0)
                          (omacs-files--edit-line-counts
                           (omacs-ledger-edit-operation edit) (omacs-ledger-edit-diff edit)
                           bytes (omacs-ledger-edit-after edit)
                           (or binary (omacs-ledger-entry-binary entry))))))
        (cl-incf (omacs-ledger-entry-added entry) (car lines))
        (cl-incf (omacs-ledger-entry-removed entry) (cdr lines))))
    (omacs-files--notify entry)))

(defun omacs-files--record-result (session ledger call detail candidates)
  "Append a successful per-file DETAIL from CALL to the SESSION's LEDGER.
Use CANDIDATES as the before snapshots.  Return the resulting edit."
  (let* ((directory (omacs-session-cwd session))
         (write (equal (omacs-tool-call-name call) "write"))
         (path (omacs-files--path directory (omacs-get detail (if write "resolvedPath" "path"))))
         (source-name (omacs-get detail "sourcePath"))
         (source (omacs-files--path directory source-name))
         (kind (omacs-get detail "op")))
    (when (and path (or (not source-name) source) (not (omacs-get detail "isError")))
      (let* ((turn (omacs-tool-call-turn call))
             (time (omacs-tool-call-ended call))
             (key (omacs-files--true-name path))
             (before-path (or source path))
             (before-key (if source (omacs-files--true-name source) key))
             (candidate (omacs-files--candidate-at before-path before-key candidates))
             ;; Only a reported move may bring another path's ledger entry
             ;; with it.  A retargeted alias has no capture for its new key.
             (before-key (if (and source candidate) (omacs-files--candidate-key candidate) before-key))
             (candidate (when (and candidate (equal before-key (omacs-files--candidate-key candidate)))
                          candidate))
             (index (omacs-ledger-index ledger))
             (origin-entry (gethash before-key index))
             (target-entry (gethash key index))
             (collision (and source target-entry (not (eq target-entry origin-entry))))
             (destination (and source (omacs-files--candidate-at path key candidates)))
             ;; A source baseline cannot authorize removing or moving back
             ;; an overwritten destination.  No capture is not evidence.
             (unsafe-rename (and source
                                 (or collision (equal key before-key)
                                     (not (omacs-files--candidate-proves-absence-p destination key)))))
             (existing (or target-entry origin-entry))
             (first-in-turn (not (and existing (omacs-ledger-baseline existing turn))))
             (old (unless (equal kind "create")
                    (omacs-files--wire-bytes (omacs-get detail "oldText"))))
             (new (omacs-files--wire-bytes (omacs-get detail "newText")))
             (deleted (equal kind "delete"))
             (creation (and (not source) (not deleted) (or write (equal kind "create"))))
             ;; Neither the tool's claim nor a missing baseline is proof
             ;; the file was absent when the agent began writing it.
             (seen-absent (and creation (omacs-files--candidate-proves-absence-p candidate key)))
             (image (and time (not deleted)
                         (omacs-files--disk-image path (and (not new) (omacs-files--snapshot-room ledger)))))
             (post-hash (cond
                         (deleted :absent)
                         (image (omacs-files--image-hash image))
                         (new (secure-hash 'sha256 new))))
             (post-stat (and image (not post-hash) (omacs-files--image-stat image)))
             (snapshot (unless seen-absent
                         (omacs-files--baseline-for-result
                          old candidate post-hash
                          (and (not old) (omacs-files--prior-bytes origin-entry candidate)))))
             (root (and (not snapshot) first-in-turn (not seen-absent)
                        (omacs-files--git-root (file-name-directory before-key))))
             (baseline (or snapshot (list (if root 'git 'none))))
             (after (or new (and image (omacs-files--image-bytes image))))
             (addition (and creation (not existing) (not snapshot)))
             (operation (cond
                         (source 'rename)
                         (deleted 'delete)
                         ((or seen-absent (and addition (eq (car baseline) 'none))) 'create)
                         (t 'update)))
             (diff (omacs-get detail "diff"))
             (bytes (if deleted (cdr baseline) after))
             (binary (or (and image (omacs-files--image-binary image))
                         (and (not image) bytes (omacs-files--binary-p bytes))
                         (and (cdr baseline) (omacs-files--binary-p (cdr baseline)))))
             (addition-lines (when (or (eq operation 'create) (and addition root))
                               (if binary 0
                                 (omacs-files--line-count
                                  (or after (and write (omacs-get (omacs-tool-call-args call) "content")))))))
             (counts (cond
                      ((eq operation 'create) (cons addition-lines 0))
                      ((not (and addition root))
                       (omacs-files--edit-line-counts operation diff (cdr baseline) after binary))))
             (entry (or existing (omacs-files--add-entry ledger key)))
             (edit (omacs-files--make-edit
                    :entry entry :call-id (omacs-tool-call-id call)
                    :agent (omacs-tool-call-agent call) :turn turn :path path
                    :previous-path source :operation operation
                    :line (omacs-get detail "firstChangedLine") :time time
                    :baseline baseline :after after :diff diff)))
        (when (and after (not new))
          (cl-incf (omacs-ledger-snapshot-bytes ledger) (length after)))
        (when (and collision origin-entry)
          (omacs-files--remove-entry ledger origin-entry))
        (when unsafe-rename
          (setf (omacs-ledger-entry-rename-collision entry) t
                (omacs-ledger-entry-seen-absent entry) nil))
        (puthash key t (omacs-ledger-named ledger))
        (puthash before-key t (omacs-ledger-named ledger))
        (unless (equal key (omacs-ledger-entry-key entry))
          (remhash (omacs-ledger-entry-key entry) index)
          (puthash key entry index))
        (unless existing
          (setf (omacs-ledger-entry-baseline entry) baseline
                (omacs-ledger-entry-seen-absent entry) seen-absent))
        (when first-in-turn
          (puthash turn baseline (omacs-ledger-entry-turn-baselines entry)))
        (setf (omacs-ledger-entry-key entry) key
              (omacs-ledger-entry-path entry) path
              (omacs-ledger-entry-state entry) (omacs-files--state entry operation)
              (omacs-ledger-entry-reviewed-hash entry) nil
              (omacs-ledger-entry-agent-hash entry) post-hash
              (omacs-ledger-entry-agent-stat entry) post-stat
              (omacs-ledger-entry-binary entry) (and binary t)
              (omacs-ledger-entry-size entry) (or (and image (omacs-files--image-size image))
                                                 (and bytes (length bytes)))
              (omacs-ledger-last-edit ledger) edit)
        (when source
          (setf (omacs-ledger-entry-previous-path entry) source))
        (when counts
          (cl-incf (omacs-ledger-entry-added entry) (car counts))
          (cl-incf (omacs-ledger-entry-removed entry) (cdr counts)))
        (push edit (omacs-ledger-entry-edits entry))
        (push edit (gethash (omacs-tool-call-id call) (omacs-ledger-by-call ledger)))
        (when root
          (omacs-files--queue-baseline
           ledger root before-key baseline t
           (lambda () (omacs-files--finish-tool-baseline edit counts addition-lines))))
        edit))))

(cl-defstruct (omacs-files--refresh (:constructor omacs-files--make-refresh))
  entry file edit)

(defvar omacs-files--refreshes (make-hash-table :test #'eq)
  "Pending file-buffer refreshes, indexed by visiting buffer.")
(defvar omacs-files--views (make-hash-table :test #'eq)
  "Sessions whose visible files view needs updating.")
(defvar omacs-files--refresh-timer nil)
(defvar-local omacs-files--deleted nil
  "Non-nil when the file visited by this buffer has been deleted.")

(defun omacs-files--schedule-refresh ()
  "Schedule one flush for pending visiting buffers and views."
  (unless omacs-files--refresh-timer
    (setq omacs-files--refresh-timer (run-at-time 0 nil #'omacs-files--flush))))

(defun omacs-files--schedule-view (session)
  "Refresh SESSION's changed-files view if it has been created."
  (when (buffer-live-p (omacs-session-get session :files-buffer))
    (puthash session t omacs-files--views)
    (omacs-files--schedule-refresh)))

(defun omacs-files--notify (entry)
  "Notify the active session about its ledger ENTRY."
  (let* ((ledger (omacs-ledger-entry-ledger entry))
         (session (omacs-ledger-session ledger)))
    (when (eq ledger (omacs-ledger session))
      (omacs-session-notify session 'ledger entry))))

(defun omacs-files--seen (entry)
  "Acknowledge ENTRY's unseen edits."
  (let ((count (omacs-ledger-entry-unseen entry)))
    (when (> count 0)
      (cl-decf (omacs-ledger-unseen (omacs-ledger-entry-ledger entry)) count)
      (setf (omacs-ledger-entry-unseen entry) 0)
      (omacs-files--notify entry))))

(defun omacs-files--conflict (entry)
  "Mark ENTRY as having conflicted with unsaved edits."
  (unless (omacs-ledger-entry-conflict entry)
    (setf (omacs-ledger-entry-conflict entry) t)
    (message "omacs: unsaved buffer conflicts with the edit to %s"
             (omacs-ledger-entry-path entry))
    (omacs-files--notify entry)))

(defun omacs-files--sync-edit (edit)
  "Queue visiting buffers affected by successful EDIT."
  (let* ((entry (omacs-ledger-edit-entry edit))
         (path (omacs-ledger-edit-path edit))
         (source (omacs-ledger-edit-previous-path edit))
         (key (omacs-ledger-entry-key entry))
         (source-key (and source (omacs-files--true-name source))))
    (dolist (buffer (buffer-list))
      (when (omacs-files--local-visitor-p buffer)
        (let* ((pending (gethash buffer omacs-files--refreshes))
               (target (and pending (omacs-files--refresh-file pending)))
               (name (or target (buffer-local-value 'buffer-file-name buffer)))
               (true-name (if target (omacs-files--true-name target)
                            (buffer-local-value 'buffer-file-truename buffer)))
               (renamed (and source (omacs-files--visitor-matches-p source source-key name true-name))))
          (when (or renamed (omacs-files--visitor-matches-p path key name true-name))
            (if (buffer-modified-p buffer)
                (omacs-files--conflict entry)
              (puthash buffer
                       (omacs-files--make-refresh
                        :entry entry :file (if renamed path target)
                        :edit edit)
                       omacs-files--refreshes)
              (omacs-files--schedule-refresh))))))))

(defun omacs-files--local-visitor-p (buffer)
  "Return non-nil if BUFFER owns a visiting buffer for a local file."
  (let ((file (buffer-local-value 'buffer-file-name buffer)))
    (and file (not (buffer-base-buffer buffer)) (not (file-remote-p file)))))

(defun omacs-files--visitor-matches-p (name key visited true)
  "Compare NAME and its KEY with a visitor's VISITED path and saved TRUE name."
  (or (equal name (expand-file-name visited))
      (and true (equal key (expand-file-name true)))
      ;; The saved truename can be stale after a link changes.  Also
      ;; compare current paths so hard-link visitors are not missed.
      (file-equal-p name visited)))

(defun omacs-files-visitors (file)
  "Return the direct local buffers visiting FILE, including its aliases."
  (let* ((name (expand-file-name file))
         (key (omacs-files--true-name name)))
    (cl-loop for buffer in (buffer-list)
             when (and (omacs-files--local-visitor-p buffer)
                       (omacs-files--visitor-matches-p
                        name key
                        (buffer-local-value 'buffer-file-name buffer)
                        (buffer-local-value 'buffer-file-truename buffer)))
             collect buffer)))

(defun omacs-files--queue-stale (buffer)
  "Queue the unmodified BUFFER for a modtime refresh unless already queued."
  (unless (or (gethash buffer omacs-files--refreshes) (buffer-modified-p buffer))
    (unless (verify-visited-file-modtime buffer)
      (puthash buffer (omacs-files--make-refresh) omacs-files--refreshes)
      (omacs-files--schedule-refresh))))

(defun omacs-files--scan-open (session &optional named)
  "Check open local files for SESSION, or only the files in NAMED."
  (let ((keys (mapcar #'omacs-files--true-name named)))
    (dolist (buffer (buffer-list))
      (when (and (omacs-files--local-visitor-p buffer)
                 (or (not named)
                     (member (expand-file-name (buffer-local-value 'buffer-file-name buffer)) named)
                     (when-let* ((true (buffer-local-value 'buffer-file-truename buffer)))
                       (member (expand-file-name true) keys))))
        (omacs-files--queue-stale buffer))))
  (omacs-files--schedule-view session))

(defun omacs-files--position (position)
  "Save POSITION as a marker and a fallback line and column."
  (save-excursion
    (goto-char position)
    (list (copy-marker position) (line-number-at-pos) (current-column))))

(defun omacs-files--restore-position (saved fine)
  "Return SAVED's tracked position if FINE succeeded, or its line and column."
  (pcase-let ((`(,marker ,line ,column) saved))
    (unwind-protect
        (if fine
            (marker-position marker)
          (save-excursion
            (goto-char (point-min))
            (forward-line (1- line))
            (move-to-column column)
            (point)))
      (set-marker marker nil))))

(defun omacs-files--revert-fine (windows)
  "Revert the current buffer, preserving point and each window in WINDOWS."
  (let (positions own fine)
    (save-restriction
      (widen)
      (setq own (omacs-files--position (point)))
      (dolist (window windows)
        (push (list window
                    (omacs-files--position (window-point window))
                    (omacs-files--position (window-start window)))
              positions)))
    (unwind-protect
        (progn
          (undo-boundary)
          (setq fine (revert-buffer-with-fine-grain t t))
          (undo-boundary))
      (save-restriction
        (widen)
        (goto-char (omacs-files--restore-position own fine))
        (pcase-dolist (`(,window ,point ,start) positions)
          (let ((point (omacs-files--restore-position point fine))
                (start (omacs-files--restore-position start fine)))
            (when (and (window-live-p window) (eq (window-buffer window) (current-buffer)))
              (set-window-start window start t)
              (set-window-point window point))))))))

(defun omacs-files--pulse-changes (edit &optional window)
  "Pulse EDIT's changed range, optionally only in WINDOW."
  (unless (eq pulse-flag 'never)
    (let* ((diff (omacs-ledger-edit-diff edit))
           (first (max 1 (or (omacs-ledger-edit-line edit) 1)))
           (last first)
           (offset 0))
      (while (and diff (string-match "^\\+\\([0-9]+\\)|" diff offset))
        (setq last (max last (string-to-number (match-string 1 diff)))
              offset (match-end 0)))
      (save-excursion
        (save-restriction
          (widen)
          (goto-char (point-min))
          (forward-line (1- first))
          ;; Pulse supports a single overlay; all windows showing this buffer
          ;; can see it without any change to their point or window start.
          (let ((overlay (make-overlay (point) (line-beginning-position (+ 2 (- last first))))))
            (when window (overlay-put overlay 'window window))
            (overlay-put overlay 'pulse-delete t)
            (pulse-momentary-highlight-overlay overlay)))))))

(defun omacs-files--mark-deleted ()
  "Keep the visiting buffer's contents and visibly mark the deletion."
  (let ((mark '(omacs-files--deleted " [omacs: deleted]")))
    (unless (member mark mode-line-misc-info)
      (setq-local mode-line-misc-info (cons mark mode-line-misc-info))))
  (setq omacs-files--deleted t)
  (force-mode-line-update))

(defun omacs-files--retarget-buffer (target)
  "Retarget the current buffer to TARGET without overwriting auto-save data."
  (let ((auto-save buffer-auto-save-file-name))
    (let ((buffer-auto-save-file-name nil)
          (auto-save-default nil)
          (change-major-mode-with-file-name nil))
      (set-visited-file-name target t t))
    (when auto-save
      (setq buffer-auto-save-file-name (make-auto-save-file-name)))))

(defun omacs-files--reread-buffer (size windows)
  "Reread the current unmodified buffer of SIZE, preserving WINDOWS if possible."
  (let ((read-only buffer-read-only))
    (unwind-protect
        (if (and (fboundp 'revert-buffer-with-fine-grain)
                 (not (and size large-file-warning-threshold
                           (> size large-file-warning-threshold))))
            (omacs-files--revert-fine windows)
          (revert-buffer t t t))
      (when read-only (setq buffer-read-only t)))))

(defun omacs-files--refresh-buffer (buffer refresh &optional force)
  "Apply one disk REFRESH to BUFFER, never discarding user edits.
With FORCE, reread the file even if its modtime appears unchanged."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (let* ((entry (omacs-files--refresh-entry refresh))
             (target (omacs-files--refresh-file refresh)))
        (when (and target (not (buffer-modified-p)))
          (if (seq-some #'buffer-modified-p (omacs-files-visitors target))
              (progn
                (when entry (omacs-files--conflict entry))
                (setq target nil))
            (omacs-files--retarget-buffer target)))
        (cond
         ;; `after-set-visited-file-name-hook' may also modify the buffer.
         ((buffer-modified-p)
          (when entry (omacs-files--conflict entry)))
         ((not buffer-file-name) nil)
         ((not (file-exists-p buffer-file-name)) (omacs-files--mark-deleted))
         ((file-regular-p buffer-file-name)
          (let* ((size (file-attribute-size (file-attributes (file-truename buffer-file-name))))
                 (windows (get-buffer-window-list buffer 'nomini 'visible))
                 (coding-system-for-read (if find-file-literally 'no-conversion coding-system-for-read)))
            (when (or entry target force omacs-files--deleted
                      (not (verify-visited-file-modtime buffer)))
              (omacs-files--reread-buffer size windows))
            (setq omacs-files--deleted nil)
            (when (and entry windows)
              (omacs-files--pulse-changes (omacs-files--refresh-edit refresh))
              (omacs-files--seen entry)))))))))

(defun omacs-files-refresh-visitors (file &optional renamed-to)
  "Refresh unmodified buffers visiting FILE without recording a ledger edit.
When RENAMED-TO is non-nil, retarget those visitors to that path."
  (let ((refresh (omacs-files--make-refresh :file (and renamed-to (expand-file-name renamed-to)))))
    (dolist (buffer (omacs-files-visitors file))
      (omacs-files--refresh-buffer buffer refresh t))))

(defun omacs-files--flush ()
  "Sync stale buffers and redraw dirty views once per flush."
  (let ((pending omacs-files--refreshes))
    (setq omacs-files--refresh-timer nil
          omacs-files--refreshes (make-hash-table :test #'eq))
    (maphash
     (lambda (buffer refresh)
       (condition-case err
           (omacs-files--refresh-buffer buffer refresh)
         (error (omacs-log "File refresh for %s: %s" buffer (error-message-string err)))))
     pending))
  (let ((views omacs-files--views))
    (setq omacs-files--views (make-hash-table :test #'eq))
    (maphash
     (lambda (session _)
       (when-let* ((buffer (omacs-session-get session :files-buffer))
                   ((buffer-live-p buffer))
                   ((get-buffer-window buffer 'visible)))
         (with-current-buffer buffer
           (omacs-files--redraw))))
     views)))

(defun omacs-files--after-save ()
  "Exclude local Emacs saves from reconciliation and update file lists."
  (when omacs-files--deleted
    (setq omacs-files--deleted nil)
    (force-mode-line-update))
  (when (and buffer-file-name (not (file-remote-p buffer-file-name)))
    (dolist (session (omacs-sessions))
      (omacs-files--record-save session buffer-file-name)
      (when-let* ((view (omacs-session-get session :files-buffer))
                  ((get-buffer-window view 'visible))
                  ((omacs-ledger-entry (omacs-ledger session) buffer-file-name)))
        (omacs-files--schedule-view session)))))

(defun omacs-files--ast-paths (details)
  "Return changed paths from AST edit DETAILS."
  (or (append (omacs-get details "files") nil)
      (mapcar (lambda (row) (omacs-get row "path"))
              (omacs-get details "fileReplacements"))))

(defun omacs-files--ast-result (session ledger call name details candidates live)
  "Record applied AST DETAILS for CALL in SESSION's LEDGER, or stage its preview.
Use NAME to distinguish `ast_edit' from `resolve' and `reject', including
wrapped tool dispatches.  CANDIDATES and LIVE are as in a normal edit."
  (let* ((agent (omacs-tool-call-agent call))
         (previews (omacs-ledger-ast-previews ledger))
         (resolution (and (member name '("resolve" "reject"))
                          (equal (omacs-get details "sourceToolName") "ast_edit")))
         (result (if resolution (omacs-get details "sourceResultDetails") details)))
    (when resolution
      (puthash agent (cdr (gethash agent previews)) previews))
    (cond
     ((and (or (equal name "ast_edit")
               (and resolution (equal (omacs-get details "action") "apply")))
           (eq (omacs-get result "applied") t))
      (dolist (path (delete-dups (omacs-files--ast-paths result)))
        (let ((row (make-hash-table :test #'equal)))
          (puthash "path" path row)
          (when-let* ((edit (omacs-files--record-result session ledger call row candidates)))
            (omacs-files--publish-edit session ledger edit live)))))
     ((and live (equal name "ast_edit") (eq (omacs-tool-call-status call) 'ok)
           (hash-table-p result) (not (gethash "applied" result :missing)))
      (when-let* ((paths (omacs-files--ast-paths result)))
        (puthash agent (cons paths (gethash agent previews)) previews))))))

(defun omacs-files--ast-dispatches (session ledger call details candidates live)
  "Record AST edits inside bash CALL's DETAILS in SESSION.
Use CANDIDATES if LIVE and store the resulting changes in LEDGER."
  (seq-doseq (dispatch (omacs-get details "toolCommands"))
    (when (equal (omacs-get dispatch "mode") "execute")
      (omacs-files--ast-result session ledger call (omacs-get dispatch "tool")
                               (omacs-get dispatch "inner") candidates live))))

(defun omacs-files--capture-call (session ledger call key)
  "Capture paths for SESSION's progressing CALL under KEY in LEDGER."
  (let ((name (omacs-tool-call-name call)))
    (cond
     ((member name '("edit" "write")) (omacs-files--capture session ledger call key))
     ((member name '("resolve" "bash"))
      (when-let* ((paths (car (gethash (omacs-tool-call-agent call)
                                      (omacs-ledger-ast-previews ledger)))))
        (omacs-files--capture session ledger call key paths))))))

(defun omacs-files--finish-call (session ledger call key)
  "Process a terminal CALL in SESSION's LEDGER once under KEY."
  (let ((status (omacs-tool-call-status call))
        (name (omacs-tool-call-name call))
        (details (omacs-get (omacs-tool-call-result call) "details"))
        (live (omacs-tool-call-ended call))
        (candidates (gethash key (omacs-ledger-pending ledger))))
    (unless (gethash key (omacs-ledger-completed ledger))
      ;; Unknown is provisional: a later resync can find the result on disk.
      (unless (eq status 'unknown)
        (puthash key t (omacs-ledger-completed ledger)))
      (unwind-protect
          (cond
           ((and live (eq status 'unknown))
            (when-let* ((paths (delete-dups
                                (delq nil
                                      (nconc (mapcar #'car candidates)
                                             (mapcar
                                              (apply-partially #'omacs-files--path
                                                               (omacs-session-cwd session))
                                              (omacs-files--call-paths call)))))))
              (omacs-files--scan-open session paths)))
           ((equal name "bash")
            (omacs-files--ast-dispatches session ledger call details candidates live)
            (when live (omacs-files--scan-open session)))
           ((equal name "eval")
            (when live (omacs-files--scan-open session)))
           ((member name '("ast_edit" "resolve" "reject"))
            (omacs-files--ast-result session ledger call name details candidates live))
           ((and (eq status 'ok) (member name '("edit" "write")))
            (let ((files (or (omacs-get details "perFileResults") (list details))))
              (unless (omacs-get details "touchesNoFiles")
                (seq-doseq (file files)
                  (when-let* ((edit (omacs-files--record-result session ledger call file candidates)))
                    (omacs-files--publish-edit session ledger edit live)))))))
        (omacs-files--release-candidates ledger key)))))

(defun omacs-files--publish-edit (session ledger edit live)
  "Announce EDIT in SESSION's LEDGER, syncing buffers only for LIVE results."
  (let ((entry (omacs-ledger-edit-entry edit)))
    (when live
      (cl-incf (omacs-ledger-unseen ledger))
      (cl-incf (omacs-ledger-entry-unseen entry))
      (omacs-files--sync-edit edit)
      (when (and (omacs-ledger-follow ledger)
                 (not (eq (omacs-ledger-edit-operation edit) 'delete)))
        (omacs-files-follow
         (omacs-session-transcript-buffer session)
         (omacs-ledger-edit-path edit) (omacs-ledger-edit-line edit)
         (lambda (window)
           (when (omacs-ledger-edit-diff edit)
             (with-current-buffer (window-buffer window)
               (omacs-files--pulse-changes edit window)))
           (unless (buffer-modified-p (window-buffer window))
             (omacs-files--seen entry))))))
    (omacs-session-notify session 'ledger entry)))

(defun omacs-files--historic-time (session message)
  "Recover SESSION's historic tool-result time from MESSAGE."
  (when (equal (omacs-message-role message) "toolResult")
    (let* ((data (omacs-message-data message))
           (id (omacs-get data "toolCallId"))
           (time (omacs-get data "timestamp")))
      (when (numberp time)
        (dolist (edit (gethash id (omacs-ledger-by-call (omacs-ledger session))))
          (unless (or (omacs-ledger-edit-agent edit) (omacs-ledger-edit-time edit))
            (setf (omacs-ledger-edit-time edit) (/ time 1000.0))))))))

(defun omacs-files--cancel-follow (session)
  "Cancel every pending peek for SESSION's current transcript."
  (when-let* ((buffer (omacs-session-transcript-buffer session))
              ((buffer-live-p buffer)))
    (with-current-buffer buffer
      (when omacs-files--follow-timer (cancel-timer omacs-files--follow-timer))
      (setq omacs-files--follow-timer nil
            omacs-files--follow-pending nil))))

(cl-defstruct (omacs-files--git-run (:constructor omacs-files--make-git-run))
  ledger root (saved (make-hash-table :test #'equal)) before after turn time)

(defun omacs-files--attribute-mark (attrs)
  "Return an identity, size and change-time fingerprint from file ATTRS."
  (list (file-attribute-size attrs)
        (file-attribute-modification-time attrs)
        (file-attribute-status-change-time attrs)
        (file-attribute-file-identifier attrs)))

(defun omacs-files--stat (path)
  "Return PATH's attribute fingerprint, or `:absent'."
  (if-let* ((attrs (file-attributes path)))
      (omacs-files--attribute-mark attrs)
    :absent))

(defun omacs-files--porcelain (root status bytes)
  "Decode bounded porcelain BYTES from ROOT, preserving STATUS."
  (let ((files (make-hash-table :test #'equal))
        (start 0)
        (count 0)
        end)
    (while (setq end (and bytes (string-search "\0" bytes start)))
      (if (= count omacs-files--git-status-limit)
          (setq status 'limited
                bytes nil)
        (let* ((name (decode-coding-string (substring bytes (+ 3 start) end)
                                           (or file-name-coding-system default-file-name-coding-system)))
               (path (expand-file-name (concat "./" name) root)))
          (puthash path (cons (substring bytes start (+ start 2)) (omacs-files--stat path)) files))
        (setq start (1+ end))
        (cl-incf count)))
    (cons status files)))

(defun omacs-files--git-snapshot (root callback)
  "Pass a bounded Git status and attributes snapshot in ROOT to CALLBACK."
  ;; Reconciliation compares paths independently: Git's rename heuristic
  ;; cannot carry creation provenance or prove a destination was absent.
  (omacs-files--git
   root '("-c" "core.fsmonitor=false" "status" "--porcelain=v1" "-z"
          "--no-renames" "--untracked-files=all" "--ignore-submodules=all")
   omacs-files--git-output-limit
   (lambda (status bytes)
     (funcall callback (omacs-files--porcelain root status bytes)))))

(defun omacs-files--begin-git-run (session)
  "Begin sampling the work tree as SESSION leaves idle."
  (when-let* ((root (omacs-files--git-root (omacs-session-cwd session))))
    (let ((run (omacs-files--make-git-run :ledger (omacs-ledger session) :root root)))
      (omacs-session-put session :files-git-run run)
      (omacs-files--git-snapshot
       root (lambda (snapshot)
              (setf (omacs-files--git-run-before run) snapshot)
              (omacs-files--reconcile session run))))))

(defun omacs-files--finish-git-run (session)
  "Take the final work tree snapshot when SESSION becomes idle."
  (when-let* ((run (omacs-session-get session :files-git-run)))
    (omacs-session-put session :files-git-run nil)
    (setf (omacs-files--git-run-turn run) (omacs-session-turn session)
          (omacs-files--git-run-time run) (float-time))
    (omacs-files--git-snapshot
     (omacs-files--git-run-root run)
     (lambda (snapshot)
       (setf (omacs-files--git-run-after run) snapshot)
       (omacs-files--reconcile session run)))))

(defun omacs-files--unreported-baseline (entry edit root)
  "Queue the Git bytes for EDIT of ENTRY in ROOT."
  (omacs-files--queue-baseline
   (omacs-ledger-entry-ledger entry) root (omacs-ledger-edit-path edit)
   (omacs-ledger-edit-baseline edit) t
   (lambda ()
     (when (eq edit (car (omacs-ledger-entry-edits entry)))
       (when-let* ((bytes (cdr (omacs-ledger-edit-baseline edit))))
         (when (omacs-files--binary-p bytes)
           (setf (omacs-ledger-entry-binary entry) t))
         (unless (omacs-ledger-entry-size entry)
           (setf (omacs-ledger-entry-size entry) (length bytes)))))
     (omacs-files--notify entry))))

(defun omacs-files--unreported (run path status stat)
  "Record a PATH with changed Git STATUS and STAT during RUN."
  (let* ((ledger (omacs-files--git-run-ledger run))
         (key (omacs-files--true-name path))
         (existing (gethash key (omacs-ledger-index ledger)))
         (latest (when existing (car (omacs-ledger-entry-edits existing))))
         (time (omacs-files--git-run-time run))
         (turn (omacs-files--git-run-turn run)))
    (unless (or (gethash key (omacs-files--git-run-saved run))
                (gethash key (omacs-ledger-named ledger))
                (and latest (omacs-ledger-edit-time latest)
                     (<= time (omacs-ledger-edit-time latest))))
      (let* ((entry (or existing (omacs-files--add-entry ledger key)))
             (baseline (list (if (or (equal status "??") (eq (aref status 0) ?A)) 'none 'git)))
             (edit (omacs-files--make-edit :entry entry :turn turn :time time
                                           :path path :operation 'unreported :baseline baseline))
             (size (car-safe stat))
             ;; Even at the path limit, do not read more than 32 MiB here.
             (bytes (and size (<= size (* 64 1024))
                         (omacs-files--read-snapshot path (* 64 1024))))
             (last (omacs-ledger-last-edit ledger)))
        (unless (omacs-ledger-baseline entry turn)
          (puthash turn baseline (omacs-ledger-entry-turn-baselines entry)))
        (unless existing
          (setf (omacs-ledger-entry-baseline entry) baseline))
        (setf (omacs-ledger-entry-path entry) path
              (omacs-ledger-entry-state entry) 'unreported
              (omacs-ledger-entry-reviewed-hash entry) nil
              (omacs-ledger-entry-agent-stat entry) stat
              (omacs-ledger-entry-agent-hash entry)
              (cond (bytes (secure-hash 'sha256 bytes)) ((eq stat :absent) :absent))
              (omacs-ledger-entry-size entry) size
              (omacs-ledger-entry-binary entry) (and bytes (omacs-files--binary-p bytes)))
        (when (>= time (or (and last (omacs-ledger-edit-time last)) 0))
          (setf (omacs-ledger-last-edit ledger) edit))
        (push edit (omacs-ledger-entry-edits entry))
        (cl-incf (omacs-ledger-unseen ledger))
        (cl-incf (omacs-ledger-entry-unseen entry))
        (when (eq (car baseline) 'git)
          (omacs-files--unreported-baseline entry edit (omacs-files--git-run-root run)))
        (omacs-files--notify entry)))))

(defun omacs-files--compare-snapshots (run before after)
  "Record changes in RUN that can be inferred from BEFORE and AFTER."
  (maphash
   (lambda (path now)
     (let ((then (gethash path (cdr before))))
       (when (and (or then (eq (car before) 'ok)) (not (equal now then)))
         (omacs-files--unreported run path (car now) (cdr now)))))
   (cdr after))
  (when (eq (car after) 'ok)
    (maphash
     (lambda (path then)
       (unless (gethash path (cdr after))
         (omacs-files--unreported run path (car then) (omacs-files--stat path))))
     (cdr before))))

(defun omacs-files--reconcile (session run)
  "Compare RUN's snapshots once both exist, reporting limits to SESSION."
  (when-let* ((before (omacs-files--git-run-before run))
              (after (omacs-files--git-run-after run)))
    (let* ((ledger (omacs-files--git-run-ledger run))
           (statuses (list (car before) (car after)))
           (note (cond
                  ((memq 'timeout statuses) "Git reconciliation timed out")
                  ((seq-some (lambda (s) (not (memq s '(ok limited)))) statuses)
                   "Git reconciliation unavailable")
                  ((memq 'limited statuses)
                   (format "Git reconciliation limited to %d paths or %d KiB"
                           omacs-files--git-status-limit (/ omacs-files--git-output-limit 1024))))))
      (unless (equal note (omacs-ledger-git-note ledger))
        (setf (omacs-ledger-git-note ledger) note)
        (when (eq ledger (omacs-ledger session))
          (when note (message "omacs: %s" note))
          (omacs-session-notify session 'ledger)))
      (when (seq-every-p (lambda (s) (memq s '(ok limited))) statuses)
        (omacs-files--compare-snapshots run before after)))))

(defun omacs-files--record-save (session file)
  "Exclude an Emacs save of FILE from SESSION's active Git run."
  (when-let* ((run (omacs-session-get session :files-git-run)))
    (puthash (omacs-files--true-name file) t (omacs-files--git-run-saved run))))

(defun omacs-files--session-change (session what data)
  "Observe SESSION's WHAT change with DATA."
  (pcase what
    ('activity
     (cond
      ((eq (omacs-session-activity session) 'idle) (omacs-files--finish-git-run session))
      ((and (eq data 'idle) (memq (omacs-session-activity session) '(working compacting waiting)))
       (omacs-files--begin-git-run session))))
    ('identity
     (let ((current (omacs-ledger session)))
       (unless (eq current (omacs-session-get session :files-active-ledger))
         (omacs-files--cancel-follow session)
         (omacs-session-put session :files-git-run nil)
         (omacs-session-put session :files-active-ledger current))
       (omacs-files--schedule-view session)))
    ('resync
     (omacs-session-put session :files-resync (eq data 'start))
     (when (eq data 'end) (omacs-files--schedule-view session)))
    ('message
     (when (omacs-session-get session :files-resync)
       (omacs-files--historic-time session data)))
    ('tool-call
     (let* ((ledger (omacs-ledger session))
            (key (omacs-files--call-key data))
            (status (omacs-tool-call-status data)))
       (cond
        ((not (memq status '(streaming running))) (omacs-files--finish-call session ledger data key))
        ((and (not (omacs-session-get session :files-resync))
              (not (gethash key (omacs-ledger-completed ledger))))
         (omacs-files--capture-call session ledger data key)))))
    ('shell-end (omacs-files--scan-open session))
    ('exit
     (omacs-session-put session :files-resync nil)
     (omacs-session-put session :files-git-run nil)
     (clrhash (omacs-ledger-ast-previews (omacs-ledger session)))
     (omacs-files--schedule-view session))
    ('ledger
     (omacs-files--schedule-view session)
     (force-mode-line-update t))))

(defun omacs-files--settled (session _frame)
  "Check visiting buffers when SESSION settles."
  (omacs-files--scan-open session))

(defun omacs-files--relative (session path)
  "Name PATH relative to SESSION's project, or absolutely outside it."
  (let* ((root (omacs-session-root session))
         (relative (file-relative-name path root)))
    (if (or (equal relative "..") (string-prefix-p "../" relative)) path relative)))

(defun omacs-files--plural (count noun)
  "Format COUNT and pluralize NOUN when necessary."
  (format "%d %s%s" count noun (if (= count 1) "" "s")))

(defun omacs-files--header (session)
  "Return SESSION's edited-file summary for the transcript header."
  (let* ((summary (omacs-ledger-summary session))
         (files (plist-get summary :files))
         (unseen (plist-get summary :unseen))
         (note (omacs-ledger-git-note (omacs-ledger session))))
    (when (or (> files 0) note)
      (string-join
       (delq nil (list (when (> files 0) (omacs-files--plural files "file"))
                       (when (> files 0) (format "%d unreviewed" (plist-get summary :unreviewed)))
                       (when (> unseen 0) (omacs-files--plural unseen "new edit"))
                       note))
       " · "))))

(defun omacs-files--current-mark (entry)
  "Return a bounded fingerprint of ENTRY's current disk content."
  (omacs-files--disk-fingerprint (omacs-ledger-entry-path entry)))

(cl-defun omacs-ledger-edited-since-p (entry &optional (current nil supplied))
  "Return non-nil when ENTRY changed since the agent's last edit or observation.
If supplied, CURRENT is the disk fingerprint."
  (if-let* ((left (omacs-ledger-entry-agent-hash entry)))
      (when-let* ((now (if supplied current (omacs-files--current-mark entry))))
        (not (equal left now)))
    (when-let* ((stat (omacs-ledger-entry-agent-stat entry)))
      (not (equal stat (if (consp current) current
                         (omacs-files--stat (omacs-files--true-name
                                             (omacs-ledger-entry-path entry)))))))))

(defun omacs-ledger-mark-reviewed (entry)
  "Record ENTRY's present disk fingerprint as reviewed."
  (let ((mark (omacs-files--current-mark entry)))
    (unless mark
      (user-error "Cannot read %s to mark it reviewed" (omacs-ledger-entry-path entry)))
    (setf (omacs-ledger-entry-reviewed-hash entry) mark)
    (omacs-files--seen entry)
    (omacs-files--notify entry)))

(defun omacs-files--delta (added removed)
  "Format the number of ADDED and REMOVED lines."
  (string-join (delq nil (list (when (> added 0) (propertize (format "+%d" added) 'face 'diff-added))
                              (when (> removed 0) (propertize (format "−%d" removed) 'face 'diff-removed))))
               " "))

(defun omacs-files--row (session entry)
  "Make a changed-files row for ENTRY in SESSION."
  (let* ((edit (car (omacs-ledger-entry-edits entry)))
         (path (omacs-ledger-entry-path entry))
         (previous (omacs-ledger-entry-previous-path entry))
         (left (omacs-ledger-entry-agent-hash entry))
         (unreported (eq (omacs-ledger-entry-state entry) 'unreported))
         (marked (omacs-ledger-entry-reviewed-hash entry))
         (current (and (or marked left) (omacs-files--current-mark entry))))
    (list
     (omacs-ledger-entry-key entry)
     (vector
      (pcase (omacs-ledger-entry-state entry)
        ('created "A") ('modified "M") ('deleted "D") ('renamed "R") (_ "?"))
      (propertize (omacs-files--relative session path) 'help-echo path
                  'omacs-file path 'omacs-line (omacs-ledger-edit-line edit))
      (if (omacs-ledger-entry-binary entry)
          (format "%s B" (or (omacs-ledger-entry-size entry) "?"))
        (omacs-files--delta (omacs-ledger-entry-added entry) (omacs-ledger-entry-removed entry)))
      (if unreported "" (omacs-files--plural (length (omacs-ledger-entry-edits entry)) "edit"))
      (format "turn %s" (or (omacs-ledger-edit-turn edit) "?"))
      (or (omacs-ledger-edit-agent edit) "")
      (string-join
       (delq nil
             (list
              (when (and marked (equal marked current)) (propertize "reviewed" 'face 'shadow))
              (when (omacs-ledger-edited-since-p entry current)
                "edited since")
              (when unreported "no tool result")
              (when (omacs-ledger-entry-conflict entry) (propertize "conflict" 'face 'warning))
              (when previous (concat "was " (omacs-files--relative session previous)))
              (when (omacs-ledger-entry-binary entry)
                (when-let* ((hash (cond
                                   ((stringp current) current)
                                   ((stringp left) left)
                                   ((eq left :absent)
                                    (when-let* ((bytes (omacs-files--deleted-bytes entry)))
                                      (secure-hash 'sha256 bytes))))))
                  (propertize (substring hash 0 12) 'help-echo hash)))))
       " · ")))))

(defun omacs-files--redraw ()
  "Draw the current files view from its session ledger."
  (let* ((session omacs-buffer-session)
         (ledger (omacs-ledger session))
         (summary (omacs-ledger-summary session))
         (delta (omacs-files--delta (plist-get summary :added) (plist-get summary :removed))))
    (setq header-line-format
          (list " " (replace-regexp-in-string "%" "%%" (omacs-session-label session) t t)
                " · " (omacs-files--plural (plist-get summary :files) "file")
                (unless (string-empty-p delta) (list " · " delta))
                (format " · %d unreviewed" (plist-get summary :unreviewed))
                (when-let* ((note (omacs-ledger-git-note ledger))) (list " · " note))
                (if (omacs-ledger-follow ledger) " · follow: on" " · follow: off"))
          tabulated-list-entries
          (mapcar (apply-partially #'omacs-files--row session) (omacs-ledger-entries ledger)))
    (tabulated-list-print t)))

(defun omacs-files--session ()
  "Return the current command's session, or signal an explanatory error."
  (or (omacs-session-for-buffer)
      (user-error "No omacs session for this buffer or project")))

(defun omacs-files-entry-at-point ()
  "Return the file entry under point in the changed-files list."
  (or (gethash (tabulated-list-get-id)
               (omacs-ledger-index (omacs-ledger (omacs-files--session))))
      (user-error "No changed file on this line")))

(defun omacs-files--deleted-bytes (entry)
  "Return the last known bytes of deleted ENTRY."
  (let* ((edits (omacs-ledger-entry-edits entry))
         (latest (car edits)))
    (or (cdr (omacs-ledger-edit-baseline latest))
        (cl-some #'omacs-ledger-edit-after (cdr edits))
        (cdr (omacs-ledger-baseline entry)))))

(defun omacs-files--deleted-buffer (entry)
  "Show the last known content of deleted ENTRY in a read-only buffer."
  (let* ((path (omacs-ledger-entry-path entry))
         (session (omacs-ledger-session (omacs-ledger-entry-ledger entry)))
         (name (format "*omacs deleted: %s/%s*" (omacs-session-label session)
                       (omacs-files--relative session path)))
         (buffer (get-buffer-create name))
         (bytes (omacs-files--deleted-bytes entry)))
    (with-current-buffer buffer
      (let ((inhibit-read-only t))
        (erase-buffer)
        (set-buffer-multibyte (not (omacs-ledger-entry-binary entry)))
        (insert (cond
                 ((not bytes) "No copy of the deleted file is available.\n")
                 ((omacs-ledger-entry-binary entry) bytes)
                 (t (decode-coding-string bytes 'undecided))))
        (special-mode)))
    buffer))

(defun omacs-files-visit-entry (entry line &optional peek here)
  "Visit ENTRY at LINE; PEEK leaves focus alone and HERE uses this window."
  (let* ((path (omacs-ledger-entry-path entry))
         (window
          (cond
           ((or (eq (omacs-ledger-entry-state entry) 'deleted)
                (and (eq (omacs-ledger-entry-state entry) 'unreported)
                     (not (file-exists-p path))))
            (let ((buffer (omacs-files--deleted-buffer entry)))
              (if here
                  (omacs-files--show-here buffer line)
                (omacs-files--present path buffer line peek))))
           (here (omacs-files-visit-here path line))
           (peek (omacs-files-peek path line))
           (t (omacs-files-visit path line)))))
    (when window (omacs-files--seen entry))
    window))

(defun omacs-files--row-visit (&optional here)
  "Visit the changed file at point, in this window with prefix argument HERE."
  (interactive "P")
  (let ((entry (omacs-files-entry-at-point)))
    (omacs-files-visit-entry entry (omacs-ledger-edit-line (car (omacs-ledger-entry-edits entry)))
                            nil here)))

(defun omacs-files--row-peek ()
  "Peek at the changed file at point without selecting its window."
  (interactive)
  (let ((entry (omacs-files-entry-at-point)))
    (omacs-files-visit-entry entry (omacs-ledger-edit-line (car (omacs-ledger-entry-edits entry))) t)))

(defun omacs-files--row-reviewed ()
  "Mark the changed file at point as reviewed."
  (interactive)
  (omacs-ledger-mark-reviewed (omacs-files-entry-at-point))
  (omacs-files--redraw))

(defun omacs-files--refresh-list ()
  "Refresh the changed-files list and acknowledge its unseen entries."
  (interactive)
  (dolist (entry (omacs-ledger-entries (omacs-ledger omacs-buffer-session)))
    (omacs-files--seen entry))
  (omacs-files--redraw))

(defvar-keymap omacs-files-mode-map
  :doc "Keymap for the changed-files list."
  "RET" #'omacs-files--row-visit
  "o" #'omacs-files--row-peek
  "=" #'omacs-review-file
  "D" #'omacs-review-session
  "E" #'omacs-review-ediff
  "M" #'omacs-files--row-reviewed
  "R" #'omacs-review-revert-file
  "g" #'omacs-files--refresh-list
  "q" #'quit-window)

(define-derived-mode omacs-files-mode tabulated-list-mode "Om Files"
  "List the files edited by one omacs session."
  (setq-local omacs-buffer-kind 'files)
  (setq tabulated-list-format
        [(" " 1 nil) ("File" 37 t) ("Change" 12 nil) ("Edits" 9 nil)
         ("Turn" 8 nil) ("Agent" 12 t) ("Status" 0 nil)]
        tabulated-list-padding 1
        tabulated-list-use-header-line nil)
  (tabulated-list-init-header))

(defun omacs-changed-files ()
  "Show the current session's changed files."
  (interactive)
  (let* ((session (omacs-files--session))
         (old (omacs-session-get session :files-buffer))
         (buffer (if (buffer-live-p old) old
                   (generate-new-buffer (omacs-session-buffer-name session 'files)))))
    (omacs-session-put session :files-buffer buffer)
    (with-current-buffer buffer
      (unless (derived-mode-p 'omacs-files-mode)
        (omacs-files-mode)
        (setq-local omacs-buffer-session session)
        (setq default-directory (omacs-session-cwd session)))
      (omacs-files--refresh-list)
      (unless (tabulated-list-get-id) (forward-line 1)))
    (omacs-display-auxiliary buffer)))

(defun omacs-visit-last-edit (&optional here)
  "Visit the current session's latest edit; with HERE use the selected window."
  (interactive "P")
  (let ((edit (omacs-ledger-last-edit (omacs-ledger (omacs-files--session)))))
    (unless edit (user-error "The omacs session has not edited a file"))
    (omacs-files-visit-entry (omacs-ledger-edit-entry edit) (omacs-ledger-edit-line edit) nil here)))

(defun omacs-follow-mode (&optional arg)
  "Toggle follow mode for the current omacs session.
With ARG, enable it if ARG is positive, otherwise disable it."
  (interactive "P")
  (let* ((session (omacs-files--session))
         (ledger (omacs-ledger session))
         (enable (if arg (> (prefix-numeric-value arg) 0) (not (omacs-ledger-follow ledger)))))
    (setf (omacs-ledger-follow ledger) enable)
    (unless enable (omacs-files--cancel-follow session))
    (omacs-session-notify session 'ledger)
    (message "omacs follow: %s" (if enable "on" "off"))
    enable))

(add-hook 'omacs-session-change-functions #'omacs-files--session-change)
(add-hook 'omacs-transcript-header-functions #'omacs-files--header)
(add-hook 'after-save-hook #'omacs-files--after-save)
(omacs-session-add-frame-handler "session_settled" #'omacs-files--settled)

(provide 'omacs-files)
;;; omacs-files.el ends here
