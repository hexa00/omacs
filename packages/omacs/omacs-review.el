;;; omacs-review.el --- Review and restore recorded file changes  -*- lexical-binding: t; -*-
;; Copyright (C) 2026  Antoine Tremblay
;; SPDX-License-Identifier: GPL-3.0-or-later

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.
;;
;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.
;;
;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; `omacs-review', `omacs-review-call', `omacs-review-turn', `omacs-review-file'
;; and `omacs-review-session' open read-only views in `omacs-review-mode'.
;; `omacs-review-ediff' and `omacs-review-revert-file' act on ledger entries.
;; `omacs-resolve-conflict' compares unsaved changes and the file on disk.

;;; Code:

(require 'cl-lib)
(require 'diff-mode)
(require 'omacs)
(require 'omacs-files)
(require 'omacs-session)
(require 'seq)
(require 'subr-x)

(declare-function omacs-dialog-request-state "omacs-dialog" (request))
(declare-function omacs-files-entry-at-point "omacs-files" ())
(declare-function omacs-files-refresh-visitors "omacs-files" (file &optional renamed-to))
(declare-function omacs-files-visit-entry "omacs-files" (entry line &optional peek here))
(declare-function ediff-buffers "ediff" (buffer-a buffer-b &optional startup-hooks job-name))
(defvar ediff-after-quit-hook-internal)
(defvar diff-apply-hunk-to-backup-file)

(cl-defstruct (omacs-review--side (:constructor omacs-review--make-side))
  entry old-path path baseline after disk turn unavailable unreported edited-since)

(defvar-local omacs-review--ledger nil)
(defvar-local omacs-review--process nil)
(defvar-local omacs-review--scratch nil)
(defvar-local omacs-review--output nil)
(defvar-local omacs-review--pending nil)
(defvar-local omacs-review--proposed nil)
(defvar-local omacs-review--overriding-map nil)

(defvar-keymap omacs-review-mode-map
  :doc "Command remaps used by `omacs-review-mode'."
  "<remap> <diff-goto-source>" #'omacs-review-visit
  "<remap> <diff-revert-and-kill-hunk>" #'omacs-review-revert-hunk
  "<remap> <diff-apply-hunk>" #'omacs-review--disabled
  "<remap> <diff-apply-buffer>" #'omacs-review--disabled
  "<remap> <diff-ediff-patch>" #'omacs-review--disabled
  "<remap> <diff-reverse-direction>" #'omacs-review--disabled
  "<remap> <diff-add-change-log-entries-other-window>" #'omacs-review--disabled
  "<remap> <vc-next-action>" #'omacs-review--disabled)

(define-minor-mode omacs-review-mode
  "Review recorded agent edits without applying changes behind the ledger."
  :keymap omacs-review-mode-map
  (if omacs-review-mode
      (unless omacs-review--overriding-map
        (let* ((base (or (alist-get 'diff-mode-read-only minor-mode-overriding-map-alist)
                         (alist-get 'diff-mode-read-only minor-mode-map-alist)))
               (map (make-sparse-keymap)))
          (keymap-set map "M" #'omacs-review-mark-reviewed)
          (unless (fboundp 'diff-revert-and-kill-hunk)
            (keymap-set map "u" #'omacs-review-revert-hunk))
          (setq omacs-review--overriding-map
                (cons 'diff-mode-read-only (make-composed-keymap map base)))
          (setq-local minor-mode-overriding-map-alist
                      (cons omacs-review--overriding-map minor-mode-overriding-map-alist))))
    (when omacs-review--overriding-map
      (setq-local minor-mode-overriding-map-alist
                  (delq omacs-review--overriding-map minor-mode-overriding-map-alist))
      (setq omacs-review--overriding-map nil))))

(defun omacs-review--disabled ()
  "Explain which review commands replace diff-mode's disk operations."
  (interactive)
  (user-error
   (if omacs-review--proposed
       "Disabled in omacs review: a proposed edit has not been applied"
     "Disabled in omacs review: this bypasses the ledger; use u or Ediff from Changed Files")))

(defun omacs-review--session ()
  (or (omacs-session-for-buffer)
      (user-error "No omacs session for this buffer or project")))

(defun omacs-review--path-label (path)
  (let ((label (file-relative-name path default-directory)))
    (if (string-match-p "[\t\n\r]" label)
        (let ((print-escape-newlines t) (print-escape-control-characters t))
          (prin1-to-string label))
      label)))

(defun omacs-review--cleanup ()
  (when omacs-review--process
    (let ((process omacs-review--process))
      (setq omacs-review--process nil)
      (set-process-sentinel process #'ignore)
      (delete-process process)))
  (when (buffer-live-p omacs-review--output)
    (kill-buffer omacs-review--output))
  (setq omacs-review--output nil)
  (when omacs-review--scratch
    (delete-directory omacs-review--scratch t)
    (setq omacs-review--scratch nil))
  (setq omacs-review--pending nil))

(defun omacs-review--prepare (session title)
  (let ((buffer (get-buffer-create (omacs-session-buffer-name session 'review))))
    (with-current-buffer buffer
      (omacs-review--cleanup)
      (let ((inhibit-read-only t))
        (widen)
        (erase-buffer))
      (diff-mode)
      (setq-local default-directory (omacs-session-root session)
                  omacs-buffer-session session
                  omacs-buffer-kind 'review
                  omacs-review--ledger (omacs-ledger session)
                  ;; Refinement runs external diff; don't run it in redisplay.
                  diff-refine 'navigation
                  add-log-current-defun-function nil
                  header-line-format (list " " title))
      (read-only-mode 1)
      (omacs-review-mode 1)
      (add-hook 'kill-buffer-hook #'omacs-review--cleanup nil t)
      (add-hook 'change-major-mode-hook #'omacs-review--cleanup nil t))
    buffer))

(defun omacs-review--show (buffer)
  (if-let* ((window (omacs-files-display-buffer buffer)))
      (select-window window)
    (message "No code window for the omacs review"))
  buffer)

(defun omacs-review--first-edit (entry &optional turn)
  (let (first)
    (dolist (edit (omacs-ledger-entry-edits entry))
      (when (or (not turn) (eql turn (omacs-ledger-edit-turn edit)))
        (setq first edit)))
    first))

(defun omacs-review--next-turn (entry turn)
  (let (next)
    (maphash (lambda (candidate _)
               (when (and (> candidate turn) (or (not next) (< candidate next)))
                 (setq next candidate)))
             (omacs-ledger-entry-turn-baselines entry))
    next))

(defun omacs-review--original-path (entry &optional turn)
  (if-let* ((first (omacs-review--first-edit entry turn)))
      (or (omacs-ledger-edit-previous-path first) (omacs-ledger-edit-path first))
    (or (omacs-ledger-entry-previous-path entry) (omacs-ledger-entry-path entry))))

(defun omacs-review--ledger-side (entry &optional turn)
  (let ((baseline (omacs-ledger-baseline entry turn)))
    (when baseline
      (let ((next (and turn (omacs-review--next-turn entry turn)))
            (edit (omacs-review--first-edit entry turn)))
        (omacs-review--make-side
         :entry entry :old-path (omacs-review--original-path entry turn)
         :path (if next (omacs-review--original-path entry next) (omacs-ledger-entry-path entry))
         :baseline baseline :after (and next (omacs-ledger-baseline entry next))
         :disk (not next) :turn turn
         :unreported (and edit (eq (omacs-ledger-edit-operation edit) 'unreported)))))))

(defun omacs-review--edit-side (edit call)
  (let* ((operation (omacs-ledger-edit-operation edit))
         (entry (omacs-ledger-edit-entry edit))
         (path (omacs-ledger-edit-path edit))
         (recorded (unless (eq operation 'delete) (omacs-ledger-edit-after edit)))
         ;; Without retained bytes use the file only when its fingerprint
         ;; still proves it is the recorded result of the latest edit.
         (disk (and (not recorded) (not (eq operation 'delete))
                    (eq edit (car (omacs-ledger-entry-edits entry)))
                    (or (omacs-ledger-entry-agent-hash entry)
                        (omacs-ledger-entry-agent-stat entry))))
         (submitted (and (not (or recorded disk)) (not (eq operation 'delete))
                         (equal (omacs-tool-call-name call) "write")
                         (omacs-get (omacs-tool-call-args call) "content")))
         (after (or recorded (and (stringp submitted)
                                  (encode-coding-string submitted 'utf-8-unix)))))
    (omacs-review--make-side
     :entry entry :old-path (or (omacs-ledger-edit-previous-path edit) path) :path path
     :baseline (omacs-ledger-edit-baseline edit) :after (cons (and submitted 'submitted) after)
     :disk disk :unavailable (and (not after) (not disk) (not (eq operation 'delete))))))

(defun omacs-review--write-bytes (bytes file)
  (let ((coding-system-for-write 'no-conversion)
        (file-name-handler-alist nil)
        (write-region-annotate-functions nil))
    (write-region bytes nil file nil 'silent)))

(defun omacs-review--path-exists-p (file)
  (or (file-exists-p file) (file-symlink-p file)))

(defun omacs-review--disk-hash (file)
  (or (omacs-files--disk-fingerprint file)
      (user-error "Cannot fingerprint file: %s" file)))

(defun omacs-review--binary-p (bytes)
  (when bytes
    (or (string-search "\0" bytes)
        (let* ((limit (min (length bytes) 4096))
               (prefix (decode-coding-string (substring bytes 0 limit) 'utf-8-unix)))
          ;; A truncated UTF-8 sequence is not evidence of a binary file.
          (cl-loop for index below (- (length prefix) (if (< limit (length bytes)) 3 0))
                   thereis (eq (char-charset (aref prefix index)) 'eight-bit))))))

(defun omacs-review--binary-info (file)
  (if (equal file null-device) "absent"
    (let ((mark (omacs-review--disk-hash file)))
      (if (stringp mark)
          (format "%s bytes, SHA-256 %s"
                  (file-attribute-size (file-attributes (file-truename file))) mark)
        (format "%s bytes (too large to hash)" (car-safe mark))))))

(defun omacs-review--labels (side old new)
  (list (if (equal old null-device) null-device
          (omacs-review--path-label (omacs-review--side-old-path side)))
        (if (equal new null-device) null-device
          (omacs-review--path-label (omacs-review--side-path side)))))

(defun omacs-review--insert-result (side fn)
  (let ((inhibit-read-only t))
    (save-excursion
      (goto-char (point-max))
      (let ((start (point)))
        (when (omacs-review--side-unreported side)
          (insert (propertize "No tool result: observed by Git reconciliation.\n" 'face 'shadow)))
        (when (eq (car (omacs-review--side-after side)) 'submitted)
          (insert (propertize "Submitted content: the bytes written were not recorded.\n"
                              'face 'shadow)))
        (when (omacs-review--side-edited-since side)
          (insert (propertize "Edited since the agent last left it: this diff includes subsequent changes.\n"
                              'face 'warning)))
        (when (memq 'git (list (car (omacs-review--side-baseline side))
                              (car (omacs-review--side-after side))))
          (insert (propertize
                   "Git baseline: this diff also contains your own uncommitted changes.\n"
                   'face 'warning)))
        (funcall fn)
        (unless (bolp) (insert "\n"))
        (add-text-properties start (point) (list 'omacs-review-side side))
        (set-buffer-modified-p nil)))))

(defun omacs-review--insert-binary (side old new)
  (omacs-review--insert-result
   side (lambda ()
          (pcase-let ((`(,before ,after) (omacs-review--labels side old new)))
            (insert (format "Binary: %s%s\n  Before: %s\n  After:  %s\n"
                            before (if (equal before after) "" (concat " → " after))
                            (omacs-review--binary-info old) (omacs-review--binary-info new)))))))

(defun omacs-review--insert-unavailable (side reason)
  (omacs-review--insert-result
   side (lambda () (insert (format "%s: %s\n"
                                   (omacs-review--path-label (omacs-review--side-path side))
                                   reason)))))

(defun omacs-review--diff-finished (process _event)
  (when (memq (process-status process) '(exit signal))
    (let ((buffer (process-get process 'review-buffer)))
      (when (buffer-live-p buffer)
        (with-current-buffer buffer
          (when (eq process omacs-review--process)
            (setq omacs-review--process nil)
            (pcase-let* ((`(,side ,old ,new ,before ,after) (process-get process 'review-side))
                         (output omacs-review--output))
              (condition-case err
                  (pcase (process-exit-status process)
                    (0 (cond
                        ((not (equal before after))
                         (omacs-review--insert-result
                          side (lambda () (insert (format "--- %s\n+++ %s\n" before after)))))
                        ((or (eq (car (omacs-review--side-after side)) 'submitted)
                             (omacs-review--side-unreported side) (omacs-review--side-edited-since side))
                         (omacs-review--insert-unavailable side "No differences"))))
                    (1 (if (with-current-buffer output
                             (goto-char (point-min))
                             (looking-at-p "Binary files "))
                           (omacs-review--insert-binary side old new)
                         (omacs-review--insert-result
                          side (lambda () (insert-buffer-substring output)))))
                    (_ (omacs-review--insert-unavailable
                        side (format "Diff failed (%s)"
                                     (with-current-buffer output (string-trim (buffer-string)))))))
                (error (omacs-review--insert-unavailable side (error-message-string err)))))
            (omacs-review--advance)))))))

(defun omacs-review--materialize (bytes name)
  (if (not bytes) null-device
    (unless omacs-review--scratch
      (setq omacs-review--scratch (make-temp-file "omacs-review-" t)))
    (let ((file (expand-file-name name omacs-review--scratch)))
      (omacs-review--write-bytes bytes file)
      file)))

(defun omacs-review--run-diff (side)
  (let* ((before (cdr (omacs-review--side-baseline side)))
         (after (cdr (omacs-review--side-after side)))
         (disk (omacs-review--side-disk side))
         (path (omacs-review--side-path side))
         (entry (omacs-review--side-entry side))
         (baseline-note (or (omacs-ledger-baseline-note (omacs-review--side-baseline side))
                            (omacs-ledger-baseline-note (omacs-review--side-after side)))))
    (when (eq disk t)
      (setf (omacs-review--side-edited-since side) (omacs-ledger-edited-since-p entry)))
    (cond
     ((omacs-review--side-unavailable side)
      (omacs-review--insert-unavailable side "The bytes after this edit were not recorded"))
     (baseline-note (omacs-review--insert-unavailable side baseline-note))
     ((and disk (not (eq disk t))
           (not (and (file-regular-p path) (equal disk (omacs-review--disk-hash path)))))
      (omacs-review--insert-unavailable side "The file no longer matches this edit's result"))
     ((and disk (omacs-review--path-exists-p path) (not (file-regular-p path)))
      (omacs-review--insert-unavailable side "Not a regular file"))
     (t
      (let ((old (omacs-review--materialize before "before"))
            (new (if disk (if (file-regular-p path) path null-device)
                   (omacs-review--materialize after "after"))))
        (if (and (equal old null-device) (equal new null-device))
            (when (omacs-review--side-unreported side)
              (omacs-review--insert-unavailable side "No differences"))
          (if (or (omacs-review--binary-p before) (omacs-review--binary-p after)
                  (and disk (not (equal new null-device)) (omacs-ledger-entry-binary entry)))
              (omacs-review--insert-binary side old new)
            (pcase-let ((`(,old-label ,new-label) (omacs-review--labels side old new)))
              (unless (buffer-live-p omacs-review--output)
                (setq omacs-review--output (generate-new-buffer " *omacs-review-diff*")))
              (with-current-buffer omacs-review--output (erase-buffer))
              (let ((process-environment (cons "LC_ALL=C" process-environment)))
                (setq omacs-review--process
                      (make-process
                       :name "omacs-review-diff" :buffer omacs-review--output
                       :command (list "diff" "-u" "-L" old-label "-L" new-label "--" old new)
                       :coding 'utf-8-unix :connection-type 'pipe :noquery t
                       :sentinel #'omacs-review--diff-finished)))
              (process-put omacs-review--process 'review-buffer (current-buffer))
              (process-put omacs-review--process 'review-side
                           (list side old new old-label new-label))))))))))

(defun omacs-review--wait-for-baseline (side)
  (let* ((buffer (current-buffer))
         (resume (lambda ()
                   (when (buffer-live-p buffer)
                     (with-current-buffer buffer
                       (when (eq side (car omacs-review--pending))
                         (omacs-review--advance)))))))
    (or (omacs-ledger-await-baseline (omacs-review--side-baseline side) resume)
        (omacs-ledger-await-baseline (omacs-review--side-after side) resume))))

(defun omacs-review--advance ()
  (while (and (not omacs-review--process) omacs-review--pending
              (not (omacs-review--wait-for-baseline (car omacs-review--pending))))
    (let ((side (pop omacs-review--pending)))
      (condition-case err
          (omacs-review--run-diff side)
        (error (omacs-review--insert-unavailable side (error-message-string err))))))
  (force-mode-line-update)
  (unless (or omacs-review--process omacs-review--pending)
    (omacs-review--cleanup)
    (when (= (point-min) (point-max))
      (let ((inhibit-read-only t))
        (insert "No differences.\n")
        (goto-char (point-min))
        (set-buffer-modified-p nil)))))

(defun omacs-review--open (session title sides)
  (let ((buffer (omacs-review--prepare session title)))
    (with-current-buffer buffer
      (setq omacs-review--pending sides)
      (setq header-line-format
            (append header-line-format
                    '((:eval (cond (omacs-review--process " · computing diffs…")
                                   (omacs-review--pending " · reading Git baseline…"))))))
      (omacs-review--advance))
    (omacs-review--show buffer)))

(defun omacs-review--proposed (session rows)
  (let ((buffer (omacs-review--prepare session "Proposed edit · read-only"))
        (multiple (> (length rows) 1)))
    (with-current-buffer buffer
      (setq omacs-review--proposed t)
      (let ((inhibit-read-only t))
        (seq-doseq (row rows)
          (let* ((name (omacs-get row "path"))
                 (path (omacs-files--path (omacs-session-cwd session) name))
                 (diff (omacs-get row "diff")))
            (when (and multiple path)
              (unless (bolp) (insert "\n"))
              (insert (propertize (omacs-review--path-label path) 'face 'diff-header) "\n"))
            (when (stringp diff)
              (let ((start (point))
                    (side (omacs-review--make-side :path path)))
                (insert diff)
                (add-text-properties start (point) (list 'omacs-review-side side))
                (save-excursion
                  (goto-char start)
                  (while (re-search-forward "^\\([ +-]\\)[ \t]*\\([0-9]+\\)|.*" nil t)
                    (let ((face (pcase (char-after (match-beginning 1))
                                  (?+ 'diff-added) (?- 'diff-removed) (_ 'diff-context))))
                      (add-text-properties
                       (match-beginning 0) (match-end 0)
                       (list 'face face 'omacs-review-line
                             (string-to-number (match-string 2)))))))))))
        (goto-char (point-min))
        (set-buffer-modified-p nil)))
    (omacs-review--show buffer)))

(defun omacs-review-call (session call)
  "Show the recorded edit of CALL in SESSION, or its proposal during approval."
  (if-let* ((request (omacs-tool-call-request call))
            ((eq (omacs-dialog-request-state request) 'open))
            (rows (omacs-get (omacs-tool-call-preview call) "files"))
            ((seq-some (lambda (row) (stringp (omacs-get row "diff"))) rows)))
      (omacs-review--proposed session rows)
    (let ((sides (cl-loop for edit in (omacs-ledger-edits-of-call (omacs-ledger session)
                                                                 (omacs-tool-call-id call))
                          when (equal (omacs-ledger-edit-agent edit) (omacs-tool-call-agent call))
                          collect (omacs-review--edit-side edit call))))
      (unless sides (user-error "No recorded edit for this tool call"))
      (omacs-review--open session "One edit" sides))))

(defun omacs-review-turn (session turn)
  "Show the diff of TURN in SESSION."
  (omacs-review--open session (format "Turn %s" turn)
                      (delq nil (mapcar (lambda (entry) (omacs-review--ledger-side entry turn))
                                        (omacs-ledger-entries (omacs-ledger session))))))

(defun omacs-review-file (session entry)
  "Show the session diff of ENTRY in SESSION."
  (interactive (list (omacs-review--session) (omacs-files-entry-at-point)))
  (omacs-review--open session "File changes in this session" (list (omacs-review--ledger-side entry))))

(defun omacs-review-session (session)
  "Show the cumulative diff of files in SESSION."
  (interactive (list (omacs-review--session)))
  (omacs-review--open session "Session changes"
                      (delq nil (mapcar #'omacs-review--ledger-side
                                        (omacs-ledger-entries (omacs-ledger session))))))

;;;###autoload
(defun omacs-review (&optional all)
  "Review the last turn of the current session, or the whole session with ALL."
  (interactive "P")
  (let ((session (omacs-review--session)))
    (if all (omacs-review-session session)
      (omacs-review-turn session (omacs-session-turn session)))))

(defun omacs-review--at-point ()
  (or (get-text-property (point) 'omacs-review-side)
      (and (eobp) (not (bobp)) (get-text-property (1- (point)) 'omacs-review-side))
      (user-error "No review file at point")))

(defun omacs-review--hunk (side)
  (save-excursion
    (let ((position (point)))
      (when (and (ignore-errors (diff-beginning-of-hunk t))
                 (eq side (get-text-property (point) 'omacs-review-side)))
        (let ((start (point)) (end (diff-end-of-hunk)))
          (when (< position end) (cons start end)))))))

(defun omacs-review--source-line (side)
  (or (get-text-property (point) 'omacs-review-line)
      (when-let* ((hunk (omacs-review--hunk side)))
        (save-excursion
          (let ((limit (line-beginning-position)))
            (goto-char (car hunk))
            (when (looking-at diff-hunk-header-re-unified)
              (let ((line (string-to-number (match-string 3))))
                (forward-line 1)
                (while (< (point) limit)
                  (when (memq (char-after) '(?\s ?+)) (cl-incf line))
                  (forward-line 1))
                (max line 1))))))
      1))

(defun omacs-review-visit (&optional here event)
  "Visit the source line at point, or at mouse EVENT, in a code window.
With HERE non-nil (interactively, with a prefix), use the selected window."
  (interactive (list current-prefix-arg (and (mouse-event-p last-input-event) last-input-event)))
  (when event (posn-set-point (event-end event)))
  (let* ((side (omacs-review--at-point))
         (entry (omacs-review--side-entry side))
         (path (omacs-review--side-path side))
         (line (omacs-review--source-line side)))
    (cond
     ((and path (file-regular-p path))
      (if here (omacs-files-visit-here path line) (omacs-files-visit path line)))
     ((and entry (or (memq (omacs-ledger-entry-state entry) '(deleted unreported))
                     (file-regular-p (omacs-ledger-entry-path entry))))
      (omacs-files-visit-entry entry line nil here))
     (t (user-error "There is no source file on disk for this change")))))

(defun omacs-review--current-ledger ()
  (unless (and omacs-buffer-session (eq omacs-review--ledger (omacs-ledger omacs-buffer-session)))
    (user-error "This review belongs to another conversation; open a new review")))

(defun omacs-review-mark-reviewed ()
  "Mark the file at point reviewed at its current disk contents."
  (interactive)
  (when omacs-review--proposed (user-error "Proposed edits are read-only"))
  (let ((entry (omacs-review--side-entry (omacs-review--at-point))))
    (omacs-review--current-ledger)
    (omacs-ledger-mark-reviewed entry)
    (message "Marked %s reviewed" (file-name-nondirectory (omacs-ledger-entry-path entry)))))

(defun omacs-review--visit-matches-p (file buffer)
  (file-equal-p file (buffer-local-value 'buffer-file-name buffer)))

(defun omacs-review--check-visitors (file &optional except)
  (when (seq-some (lambda (buffer) (and (not (eq buffer except)) (buffer-modified-p buffer)))
                  (omacs-files-visitors file))
    (user-error "Cannot revert %s: its visiting buffer has unsaved changes" file)))

(defun omacs-review--confirm (action path entry hash &optional git suffix)
  (yes-or-no-p
   (concat action " " (omacs-review--path-label path)
           suffix
           (when (omacs-ledger-edited-since-p entry hash)
             " (edited since the agent wrote it; includes subsequent changes)")
           (when git " (Git baseline; includes your own uncommitted changes)")
           "? ")))

(defun omacs-review--disk-side-p (side)
  (let ((entry (omacs-review--side-entry side))
        (turn (omacs-review--side-turn side))
        (path (omacs-review--side-path side)))
    (and (eq t (omacs-review--side-disk side))
         (equal path (omacs-ledger-entry-path entry))
         (equal (omacs-files--true-name path) (omacs-ledger-entry-key entry))
         (eq entry (gethash (omacs-ledger-entry-key entry)
                            (omacs-ledger-index (omacs-ledger-entry-ledger entry))))
         (not (and turn (omacs-review--next-turn entry turn)))
         (file-regular-p path))))

(defun omacs-review--check-hunk (visitor)
  (pcase-let ((`(,buffer ,offset (,beg . ,end) ,old ,_ ,switched)
               (diff-find-source-location nil t t)))
    ;; Native application can fall back to fuzzy text or ask to switch direction.
    (unless (and (eq buffer visitor) (eq offset 0) (not switched)
                 (with-current-buffer buffer
                   (equal (buffer-substring-no-properties beg end) (car old))))
      (user-error "The hunk no longer applies to the file on disk"))))

(defun omacs-review--apply-and-write (side visitor patch fingerprint)
  (let ((directory default-directory)
        (file (omacs-review--side-path side)))
    (with-temp-buffer
      (setq default-directory directory)
      (insert "--- omacs-hunk\n+++ omacs-hunk\n")
      (let ((start (point))
            (coding (buffer-local-value 'buffer-file-coding-system visitor)))
        (insert (if (eq (coding-system-eol-type coding) 1)
                    (string-replace "\r\n" "\n" patch)
                  patch))
        (goto-char start)
        ;; Native reverse apply uses different sides as line hints across
        ;; Emacs versions.  In this scratch patch both hints must be the
        ;; current file's line, not the old baseline's.
        (when (looking-at "@@ -\\([0-9]+\\)\\(?:,[0-9]+\\)? \\+\\([0-9]+\\)")
          (replace-match (match-string 2) t t nil 1))
        (goto-char start))
      ;; Pin the native reverse apply to one existing file, even for a hunk
      ;; originally labelled /dev/null or one coming from a rename.
      (let ((diff-remembered-defdir default-directory)
            (diff-remembered-files-alist
             (list (cons '("omacs-hunk" "omacs-hunk")
                         (buffer-local-value 'buffer-file-name visitor))))
            (diff-jump-to-old-file nil)
            (diff-apply-hunk-to-backup-file t)
            (diff-advance-after-apply-hunk nil)
            (display-buffer-overriding-action
             '((display-buffer-same-window) (inhibit-same-window . nil)))
            (scratch (current-buffer)))
        (with-current-buffer visitor
          (when (buffer-modified-p)
            (user-error "Cannot revert %s: its visiting buffer has unsaved changes" file))
          (save-restriction
            (widen)
            (with-current-buffer scratch (omacs-review--check-hunk visitor))
            (undo-boundary)
            (atomic-change-group
              (save-window-excursion
                (with-current-buffer scratch (diff-apply-hunk t)))
              (unless (and (omacs-review--disk-side-p side)
                           (equal fingerprint (omacs-review--disk-hash file)))
                (user-error "The file changed while applying the hunk; review it again"))
              (omacs-review--check-visitors file visitor)
              (let ((coding-system-for-write buffer-file-coding-system)
                    (write-region-annotate-functions nil))
                (condition-case err
                    (write-region (point-min) (point-max) file nil 'silent)
                  (file-error
                   (user-error "Could not write reverted hunk in %s: %s"
                               file (error-message-string err))))))
            (set-visited-file-modtime)
            (set-buffer-modified-p nil)
            (undo-boundary)))))))

(defun omacs-review-revert-hunk ()
  "Confirm and reverse the hunk at point on the current file on disk."
  (interactive)
  (when omacs-review--proposed (user-error "Proposed edits are read-only"))
  (let* ((side (omacs-review--at-point))
         (entry (omacs-review--side-entry side))
         (file (omacs-review--side-path side))
         (session omacs-buffer-session)
         (hunk (omacs-review--hunk side)))
    (omacs-review--current-ledger)
    (when (omacs-review--side-unreported side)
      (if (eq 'git (car (omacs-review--side-baseline side)))
          (omacs-review--git-revert-error)
        (user-error "No exact or snapshot baseline for %s" file)))
    (unless (omacs-review--disk-side-p side)
      (user-error "Revert hunk requires a review whose new side is the file on disk"))
    (when (eq 'none (car (omacs-review--side-baseline side)))
      (let ((turn (omacs-review--side-turn side)))
        (unless (and (omacs-ledger-entry-seen-absent entry)
                     (or (not turn)
                         (eql turn (omacs-ledger-edit-turn (omacs-review--first-edit entry)))))
          (user-error "Cannot revert this hunk without knowing what was in the file before the edit"))))
    (unless hunk (user-error "No hunk at point"))
    (omacs-review--check-visitors file)
    (let ((hash (omacs-review--disk-hash file))
          (patch (buffer-substring-no-properties (car hunk) (cdr hunk))))
      (when (omacs-review--confirm "Revert hunk in" file entry hash
                                   (eq 'git (car (omacs-review--side-baseline side))))
        (omacs-review--current-ledger)
        (unless (and (omacs-review--disk-side-p side) (equal hash (omacs-review--disk-hash file)))
          (user-error "The file changed while confirming; review it again"))
        (omacs-review--check-visitors file)
        (let ((visitor (or (seq-find (apply-partially #'omacs-review--visit-matches-p file)
                                     (omacs-files-visitors file))
                           (find-file-noselect file t))))
          (unless (and (omacs-review--disk-side-p side)
                       (equal hash (omacs-review--disk-hash file)))
            (user-error "The file changed during the visit; review it again"))
          (omacs-review--check-visitors file)
          (with-current-buffer visitor (barf-if-buffer-read-only))
          (unless (verify-visited-file-modtime visitor)
            (with-current-buffer visitor (revert-buffer t t t)))
          (omacs-review--check-visitors file)
          (omacs-review--apply-and-write side visitor patch hash))
        (omacs-session-notify session 'ledger entry)
        (message "Reverted hunk in %s" (file-name-nondirectory file))))))

(defun omacs-review--revert-operation (operation file old-file bytes)
  (pcase operation
    ('delete (when (omacs-review--path-exists-p file) (delete-file file)))
    ('move
     (rename-file file old-file)
     (condition-case err
         (omacs-review--write-bytes bytes old-file)
       ((error quit)
        (rename-file old-file file)
        (signal (car err) (cdr err)))))
    ('restore (omacs-review--write-bytes bytes (or old-file file)))))

(defun omacs-review--git-revert-error ()
  (user-error "This file has only a Git baseline; use Magit to choose changes to revert"))

(defun omacs-review--check-revert-paths (entry file old-file operation)
  (unless (equal (omacs-files--true-name file) (omacs-ledger-entry-key entry))
    (user-error "The file now points to a different path; review it again"))
  (when (and old-file (omacs-review--path-exists-p old-file))
    (user-error "Cannot restore the original path: %s already exists" old-file))
  (when (and (memq operation '(delete move)) (file-symlink-p file))
    (user-error "Will not delete or move a symbolic link: %s" file))
  (when (and (eq operation 'move) (not (file-regular-p file)))
    (user-error "Cannot move the file back: %s is not a regular file" file))
  (omacs-review--check-visitors file)
  (when old-file (omacs-review--check-visitors old-file)))

(defun omacs-review--revert-prompt (operation state old-file)
  (pcase operation
    ('delete '("Delete" . " (created in this session)"))
    ('move (cons "Move" (concat " back to " (omacs-review--path-label old-file))))
    (_ (if (eq state 'deleted)
           (cons "Restore" (when old-file (concat " to " (omacs-review--path-label old-file))))
         '("Revert file")))))

(defun omacs-review-revert-file (session entry)
  "Confirm restoring SESSION's baseline of ENTRY to disk."
  (interactive (list (omacs-review--session) (omacs-files-entry-at-point)))
  (pcase-let* ((`(,origin . ,bytes) (omacs-ledger-baseline entry))
               (state (omacs-ledger-entry-state entry))
               (file (omacs-ledger-entry-path entry))
               (seen-absent (omacs-ledger-entry-seen-absent entry))
               (old-file (and (not seen-absent) (omacs-ledger-entry-previous-path entry)
                              (omacs-review--original-path entry)))
               (old-file (unless (equal file old-file) old-file))
               (operation (cond (seen-absent 'delete)
                                ((and old-file (eq state 'renamed)) 'move)
                                (t 'restore)))
               (latest (car (omacs-ledger-entry-edits entry)))
               (ledger (omacs-ledger session)))
    (unless (eq entry (gethash (omacs-ledger-entry-key entry) (omacs-ledger-index ledger)))
      (user-error "This file entry is no longer current; open Changed Files again"))
    (when (omacs-ledger-entry-rename-collision entry)
      (user-error "No safe baseline for the rename destination; restore it manually"))
    (when (eq origin 'git)
      (omacs-review--git-revert-error))
    (when (and (eq state 'created) (not seen-absent))
      (user-error (concat "Omacs did not see this path before the agent wrote it, "
                          "so it cannot tell whether a file was replaced. You can delete it yourself.")))
    (unless (or seen-absent (and bytes (memq origin '(old-text snapshot))))
      (user-error "No exact or snapshot baseline for %s" file))
    (omacs-review--check-revert-paths entry file old-file operation)
    (pcase-let ((`(,action . ,suffix) (omacs-review--revert-prompt operation state old-file))
                (hash (omacs-review--disk-hash file)))
      (when (omacs-review--confirm action file entry hash nil suffix)
        (unless (and (eq ledger (omacs-ledger session))
                     (eq entry (gethash (omacs-ledger-entry-key entry) (omacs-ledger-index ledger)))
                     (eq latest (car (omacs-ledger-entry-edits entry)))
                     (equal hash (omacs-review--disk-hash file)))
          (user-error "The file changed while confirming; review it again"))
        (omacs-review--check-revert-paths entry file old-file operation)
        (condition-case err
            (omacs-review--revert-operation operation file old-file bytes)
          (file-error (user-error "Could not revert %s: %s" file (error-message-string err))))
        (omacs-files-refresh-visitors file (and (eq operation 'move) old-file))
        (when old-file (omacs-files-refresh-visitors old-file))
        (omacs-session-notify session 'ledger entry)
        (message "Reverted %s" (file-name-nondirectory file))))))

(defun omacs-review--ediff-buffer (file suffix &optional bytes)
  (let ((buffer (generate-new-buffer (format "%s (%s)" (file-name-nondirectory file) suffix)))
        ready)
    (unwind-protect
        (with-current-buffer buffer
          (if bytes (insert (decode-coding-string bytes 'undecided))
            (when (omacs-review--path-exists-p file)
              (unless (file-regular-p file) (user-error "Not a regular file: %s" file))
              (insert-file-contents file)))
          (set-buffer-modified-p nil)
          (setq buffer-read-only t
                ready t)
          buffer)
      (unless ready (kill-buffer buffer)))))

(defun omacs-review--ediff (left right snapshots)
  (let ((cleanup (lambda ()
                   (dolist (buffer snapshots)
                     (when (buffer-live-p buffer) (kill-buffer buffer)))))
        started)
    (unwind-protect
        (prog1 (ediff-buffers left right
                              (list (lambda ()
                                      (add-hook 'ediff-after-quit-hook-internal cleanup nil t))))
          (setq started t))
      (unless started (funcall cleanup)))))

(defun omacs-review-ediff (session entry)
  "Compare ENTRY's baseline and current file on disk in SESSION with Ediff."
  (interactive (list (omacs-review--session) (omacs-files-entry-at-point)))
  (let* ((baseline (omacs-ledger-baseline entry))
         (file (omacs-ledger-entry-path entry))
         (note (omacs-ledger-baseline-note baseline))
         (left (progn
                 (when note (user-error "%s" note))
                 (omacs-review--ediff-buffer (omacs-review--original-path entry)
                                             (if (eq 'git (car baseline)) "Git baseline" "baseline")
                                             (or (cdr baseline) ""))))
         right)
    (unwind-protect
        (progn
          (setq right (omacs-review--ediff-buffer file "on disk"))
          (when (eq 'git (car baseline))
            (message "Git baseline in %s: includes your own uncommitted changes"
                     (omacs-session-label session)))
          (omacs-review--ediff left right (list left right)))
      (unless right (kill-buffer left)))))

(defun omacs-review--conflict-visitor (entry)
  (cl-find-if #'buffer-modified-p
              (append (omacs-files-visitors (omacs-ledger-entry-path entry))
                      (when-let* ((prior (omacs-ledger-entry-previous-path entry)))
                        (omacs-files-visitors prior)))))

;;;###autoload
(defun omacs-resolve-conflict ()
  "Compare the unsaved visiting buffer with the file the agent wrote."
  (interactive)
  (let* ((session (omacs-review--session))
         (ledger (omacs-ledger session))
         (here (and buffer-file-name (omacs-ledger-entry ledger buffer-file-name)))
         (choices (cl-loop for entry in (omacs-ledger-entries ledger)
                           when (and (omacs-ledger-entry-conflict entry)
                                     (omacs-review--conflict-visitor entry))
                           collect (cons (file-relative-name (omacs-ledger-entry-path entry)
                                                             (omacs-session-root session)) entry)))
         (entry (cond
                 ((and here (rassq here choices)) here)
                 ((null choices) (user-error "No file conflicts with unsaved changes in this session"))
                 ((not (cdr choices)) (cdar choices))
                 (t (cdr (assoc (completing-read "Compare conflict in: " choices nil t) choices)))))
         (visitor (omacs-review--conflict-visitor entry))
         (file (omacs-ledger-entry-path entry)))
    (unless visitor (user-error "This conflict no longer has unsaved changes"))
    (unless (file-regular-p file) (user-error "The agent's file no longer exists on disk"))
    (let ((disk (omacs-review--ediff-buffer file "on disk")))
      (omacs-review--ediff visitor disk (list disk)))))

(provide 'omacs-review)
;;; omacs-review.el ends here
