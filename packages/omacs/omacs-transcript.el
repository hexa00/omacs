;;; omacs-transcript.el --- Buffered conversation drawing  -*- lexical-binding: t; -*-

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

;; The read-only `omacs-transcript-mode' draws `omacs-element' objects in
;; any transcript buffer, independently of the source of those objects.
;; `omacs-transcript-add', `omacs-transcript-append',
;; `omacs-transcript-refresh', `omacs-transcript-close',
;; `omacs-transcript-remove', `omacs-transcript-set-footer' and
;; `omacs-transcript-clear' enqueue edits; `omacs-transcript-flush' draws
;; them now instead of waiting for the timer.  `omacs-transcript-element'
;; and `omacs-transcript-element-at' look up drawn elements.
;; `omacs-transcript-button' makes text buttons for renderers, and
;; `omacs-transcript-align-row' formats a width-aware transcript row.
;; `omacs-transcript-insert-image' renders inline image blocks or inert chips.
;; `omacs-transcript-new-output-p' is available to a header line.
;; `omacs-transcript-buffer' manages the main conversation view;
;; `omacs-transcript-draw-messages' also draws recorded messages without
;; live frames.  `omacs-transcript-reset-view' and
;; `omacs-transcript-finish-redraw' bracket a history refresh;
;; `omacs-transcript-child-ended' finishes unmatched calls in a stopped child view.
;; Composer output goes through `omacs-transcript-note-command' and
;; `omacs-transcript-shell-begin' / `omacs-transcript-shell-end'.
;; `omacs-transcript-header-functions' extends the session header.
;; `omacs-refresh' and `omacs-transcript-open-last-link' operate on the
;; conversation.  `omacs-toggle-thinking' shows or hides the thinking
;; blocks of every transcript, from any buffer.
;;
;; `omacs-transcript-next-turn', `omacs-transcript-previous-turn',
;; `omacs-transcript-next-card' and `omacs-transcript-previous-card' move
;; by element kind.  The fold commands are `omacs-transcript-toggle-fold'
;; `omacs-transcript-toggle-all-folds'; `omacs-transcript-activate',
;; `omacs-transcript-review' and `omacs-copy' dispatch actions at point.

;;; Code:

(require 'omacs)
(require 'ansi-color)
(require 'button)
(require 'cl-lib)
(require 'image)
(require 'omacs-markdown)
(require 'omacs-session)
(require 'seq)
(require 'subr-x)

(declare-function image-size "image.c" (spec &optional pixels frame))
(declare-function omacs-peek "omacs-files" ())
(declare-function omacs-visit-here "omacs-files" ())
(declare-function omacs-files-visit "omacs-files" (file &optional line))
(declare-function omacs-hide-conversation "omacs" (session))
(declare-function omacs-restart-session "omacs-sessions" (&optional session))
(declare-function omacs-kill-session "omacs-sessions" (&optional session))
(declare-function omacs-review-turn "omacs-review" (session turn))
(declare-function omacs-tools-element "omacs-tools" (session call))
(declare-function omacs-tools-sync-element "omacs-tools" (element call))
(declare-function omacs-dialog-requests "omacs-dialog" (session))
(defvar +word-wrap-mode)

(defface omacs-transcript-user-bar
  '((t :inherit font-lock-keyword-face))
  "Face for the user message bar."
  :group 'omacs)

(defface omacs-transcript-muted
  '((t :inherit shadow))
  "Face for secondary transcript text."
  :group 'omacs)

(cl-defstruct omacs-element
  "One independently rendered transcript element.
ID is unique in a buffer.  KIND and TURN describe its role and turn.
DATA and PLIST are for the caller.  SUMMARY returns the single header
line of a foldable card.  BODY and PREVIEW receive the element, insert
at point and leave it after the inserted text.  FOLDED describes
whether the card hides its body.
DECORATE receives the bounds of newly completed streamed lines, including
their newlines, and may be retried one line at a time on error.
ACTIONS is a plist of commands receiving the element.
PREFIX is displayed before each line, without modifying the source text."
  id kind data turn summary body preview folded decorate actions prefix plist)

;; A live non-card has a start marker.  A card's overlay already tracks
;; its position, including after close.  Closed text can be found by ID
;; when explicitly addressed, but is never searched during a stream flush.
(cl-defstruct (omacs-transcript--node (:constructor omacs-transcript--make-node))
  element start (length 0) overlay (header 0) (preview 0)
  closed materialized padding (partial 0) chunks cut expanded failed decoration-failed)

(cl-defstruct (omacs-transcript--cut (:constructor omacs-transcript--make-cut))
  offset width chunks)

(cl-defstruct (omacs-transcript--footer (:constructor omacs-transcript--make-footer))
  key priority order (length 0))

(defconst omacs-transcript--refit-delay 0.2
  "Seconds a dragged window edge must rest before rows and images are refitted.")

(defvar-local omacs-transcript--nodes nil)
(defvar-local omacs-transcript--cards nil)
(defvar-local omacs-transcript--footers nil)
(defvar-local omacs-transcript--footer-length 0)
(defvar-local omacs-transcript--footer-order 0)
(defvar-local omacs-transcript--queue nil)
(defvar-local omacs-transcript--timer nil)
(defvar-local omacs-transcript--interval nil)
(defvar omacs-transcript--flushing nil
  "Buffers whose queued operations are being drawn.")
(defvar-local omacs-transcript--refit-timer nil)
(defvar-local omacs-transcript--row-width nil)
(defvar-local omacs-transcript--image-area nil)
(defvar omacs-transcript--output-end nil)
(defvar omacs-transcript--window-anchors nil)

(defvar-local omacs-transcript--unseen nil)
(defvar-local omacs-transcript--reading-position nil)

(defun omacs-transcript-new-output-p (&optional window)
  "Return non-nil when WINDOW, defaulting to the selected window, is behind."
  (and omacs-transcript--unseen
       (gethash (or window (selected-window)) omacs-transcript--unseen)))

(defun omacs-transcript--cancel-timer ()
  "Cancel the pending flush for the current buffer."
  (when omacs-transcript--timer
    (cancel-timer omacs-transcript--timer)
    (setq omacs-transcript--timer nil)))

(defun omacs-transcript--cancel-refit ()
  "Cancel the pending refit for the current buffer."
  (when omacs-transcript--refit-timer
    (cancel-timer omacs-transcript--refit-timer)
    (setq omacs-transcript--refit-timer nil)))

(defun omacs-transcript--schedule (&optional _window)
  "Schedule the pending flush at the current visibility's cadence."
  (when omacs-transcript--queue
    (let ((interval (if (get-buffer-window (current-buffer) 'visible)
                        omacs-stream-flush-interval
                      0.25)))
      (unless (and omacs-transcript--timer
                   (= interval omacs-transcript--interval))
        (omacs-transcript--cancel-timer)
        (setq omacs-transcript--interval interval
              omacs-transcript--timer
              (run-at-time interval nil #'omacs-transcript-flush
                           (current-buffer)))))))

(defun omacs-transcript--enqueue (buffer function &rest args)
  "Queue a call to FUNCTION with ARGS in BUFFER."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (push (cons function args) omacs-transcript--queue)
      (unless omacs-transcript--timer
        (omacs-transcript--schedule)))))

(defun omacs-transcript-add (buffer element &optional before-id)
  "Queue ELEMENT for BUFFER, before BEFORE-ID or at the end of its elements."
  (omacs-transcript--enqueue buffer #'omacs-transcript--add element before-id))

(defun omacs-transcript-append (buffer id string)
  "Queue STRING for the end of the open element ID in BUFFER."
  (unless (zerop (length string))
    (omacs-transcript--enqueue buffer #'omacs-transcript--append id string)))

(defun omacs-transcript-refresh (buffer id &optional part)
  "Queue a redraw of element ID in BUFFER.
PART is `summary', `body', or nil to redraw both.  Redrawing the body
uses the current renderer and supersedes previous streamed body text.
For a card, also apply a new value of its `omacs-element-folded' slot."
  (omacs-transcript--enqueue buffer #'omacs-transcript--refresh id part))

(defun omacs-transcript-close (buffer id)
  "Queue closing element ID in BUFFER and decorate any final partial line.
A closed element no longer takes body deltas.  It can still be folded
or removed."
  (omacs-transcript--enqueue buffer #'omacs-transcript--close id))

(defun omacs-transcript-remove (buffer id)
  "Queue removing element ID from BUFFER."
  (omacs-transcript--enqueue buffer #'omacs-transcript--remove id))

(defun omacs-transcript-set-footer (buffer key function &optional priority)
  "Queue updating footer section KEY in BUFFER using FUNCTION, or nil to remove.
FUNCTION inserts at point.  Lower PRIORITY draws first, with ties in
creation order.  Omitting PRIORITY preserves the old priority or uses zero."
  (omacs-transcript--enqueue buffer #'omacs-transcript--set-footer
                             key function priority))

(defun omacs-transcript-clear (buffer)
  "Queue clearing all drawn elements and footer sections in BUFFER."
  (omacs-transcript--enqueue buffer #'omacs-transcript--clear))

(defun omacs-transcript-finish-redraw (buffer)
  "Queue restoring reading positions after redrawing BUFFER's history."
  (omacs-transcript--enqueue buffer #'omacs-transcript--restore-reading-position))

(defun omacs-transcript--node (id)
  "Return the drawing state of ID."
  (gethash id omacs-transcript--nodes))

(defun omacs-transcript-element (buffer id)
  "Return the drawn element ID in BUFFER, or nil if absent."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when-let* ((node (and omacs-transcript--nodes (omacs-transcript--node id))))
        (omacs-transcript--node-element node)))))

(defun omacs-transcript-element-at (&optional position)
  "Return the element at POSITION in the current buffer, defaulting to point."
  (when-let* ((id (get-text-property (or position (point)) 'omacs-element)))
    (omacs-transcript-element (current-buffer) id)))

(defun omacs-transcript--elements-end ()
  "Return the boundary before the first footer."
  (- (point-max) omacs-transcript--footer-length))

(defconst omacs-transcript--fold-break "\n"
  "Line break a hidden card body shows for the newline it takes along.")

(defun omacs-transcript--fold-offset (overlay beg end)
  "Return 1 if OVERLAY hides text from BEG to END, else 0.
A hiding overlay starts that far before the body of its card; see
`omacs-transcript--place-overlay'."
  (if (and (overlay-get overlay 'invisible) (< beg end)) 1 0))

(defun omacs-transcript--start (node)
  "Return the current first position of NODE."
  (cond
   ((omacs-transcript--node-start node)
    (marker-position (omacs-transcript--node-start node)))
   ((omacs-transcript--node-overlay node)
    (let* ((overlay (omacs-transcript--node-overlay node))
           (beg (overlay-start overlay)))
      (- (+ beg (omacs-transcript--fold-offset overlay beg (overlay-end overlay)))
         (omacs-transcript--node-header node)
         (omacs-transcript--node-preview node))))
   (t
    (text-property-any (point-min) (omacs-transcript--elements-end)
                       'omacs-element
                       (omacs-element-id (omacs-transcript--node-element node))))))

(defun omacs-transcript--body-start (node start)
  "Return the body boundary of NODE beginning at START."
  (+ start (omacs-transcript--node-header node)
     (omacs-transcript--node-preview node)))

(defun omacs-transcript--tag (node beg end &optional prefix)
  "Tag BEG to END as part of NODE, optionally overriding its PREFIX."
  (when (< beg end)
    (let* ((element (omacs-transcript--node-element node))
           (id (omacs-element-id element))
           (prefix (or prefix (omacs-element-prefix element)
                       (and (omacs-element-summary element) "      "))))
      (if prefix
          (add-text-properties beg end (list 'omacs-element id
                                            'line-prefix prefix 'wrap-prefix prefix))
        (put-text-property beg end 'omacs-element id)))))

(defun omacs-transcript--place-overlay (node start)
  "Put the overlay of NODE, which begins at START, over its body.
A hidden body also takes the newline in front of it, and the overlay
shows a line break in its place.  The text after the card then starts
a screen line of its own.  With that newline left visible, the line
would start in the hidden body, where Emacs reads the line prefix, and
would be drawn with the indentation of the body."
  (when-let* ((overlay (omacs-transcript--node-overlay node)))
    (let* ((beg (omacs-transcript--body-start node start))
           (end (+ start (omacs-transcript--node-length node)))
           (offset (omacs-transcript--fold-offset overlay beg end)))
      (move-overlay overlay (- beg offset) end)
      (overlay-put overlay 'after-string
                   (and (= offset 1) omacs-transcript--fold-break)))))

(defun omacs-transcript--resize (node start delta)
  "Record a change of DELTA characters in NODE at START."
  (cl-incf (omacs-transcript--node-length node) delta)
  (when-let* ((anchor (omacs-transcript--node-start node)))
    (set-marker anchor start))
  (omacs-transcript--place-overlay node start))

(defun omacs-transcript--note-output (end)
  "Record END as the latest output boundary if it is farther down."
  (when (and omacs-transcript--output-end
             (> end (or (marker-position omacs-transcript--output-end) 0)))
    (set-marker omacs-transcript--output-end end)))

(defun omacs-transcript--advance-window-anchors (start end)
  "Keep window anchors at START on the text now beginning at END."
  (dolist (entry omacs-transcript--window-anchors)
    (dolist (anchor (cdr entry))
      (when (= start (marker-position anchor))
        (set-marker anchor end)))))

(defun omacs-transcript--newline (beg &optional force)
  "End text inserted since BEG with a newline if needed.
With FORCE non-nil, add a newline even when no text was inserted.
Return non-nil if a newline was inserted."
  (when (and (or force (< beg (point)))
             (or (= beg (point)) (/= (char-before) ?\n)))
    (insert "\n")
    t))

(defun omacs-transcript--render (function arg)
  "Call the renderer FUNCTION with ARG, discarding partial text on failure."
  (let ((start (point))
        (end (copy-marker (point) t))
        complete)
    (unwind-protect
        (prog1 (funcall function arg)
          (setq complete t))
      (unless complete
        (delete-region start end))
      (set-marker end nil))))

(defconst omacs-transcript--right-gutter 2
  "Columns left open for the right edge and a terminal continuation glyph.")

(defun omacs-transcript--window-width (window)
  "Return a conservative text width of WINDOW, in columns."
  (min (window-text-width window) (window-body-width window)))

(defun omacs-transcript--text-width ()
  "Return the narrowest shown text width, in columns."
  (if-let* ((windows (get-buffer-window-list (current-buffer) 'never t)))
      (apply #'min (mapcar #'omacs-transcript--window-width windows))
    67))

(defun omacs-transcript--fit-end (left reserved width)
  "Return the character where LEFT must be clipped to fit WIDTH minus RESERVED."
  (let ((available (max 1 (- width reserved))))
    (when (> (string-width left) available)
      (length (truncate-string-to-width left (1- available))))))

(defun omacs-transcript-align-row (left right &optional prefix-width)
  "Return LEFT and RIGHT on one display row.
Reserve PREFIX-WIDTH columns for a fold marker or line prefix outside LEFT.
Keep the complete LEFT in the buffer while fitting its display to the narrowest
window, and align RIGHT against the edge of each window independently."
  (let* ((left (if (string-match-p "[[:cntrl:]]" left)
                   (replace-regexp-in-string "[[:cntrl:]]+" " " left)
                 left))
         (tail (and (not (string-empty-p right)) (string-width right)))
         (gutter (+ omacs-transcript--right-gutter (or tail 0)))
         (reserved (+ (or prefix-width 0) gutter (if tail 1 0)))
         (width (or omacs-transcript--row-width (omacs-transcript--text-width)))
         (end (omacs-transcript--fit-end left reserved width))
         (left (propertize left 'omacs-transcript--fit reserved)))
    (when end
      (put-text-property end (length left) 'display "…" left))
    (concat left
            (when tail (propertize " " 'display `(space :align-to (- right ,gutter))))
            right)))

(defun omacs-transcript--refit-rows ()
  "Refit marked rows when the narrowest transcript window changes width."
  (let ((width (omacs-transcript--text-width)))
    (unless (eql omacs-transcript--row-width width)
      (setq omacs-transcript--row-width width)
      (with-silent-modifications
        (let ((pos (point-min)) next fit)
          (while (< pos (point-max))
            (setq fit (get-text-property pos 'omacs-transcript--fit)
                  next (next-single-property-change pos 'omacs-transcript--fit nil (point-max)))
            (when fit
              (remove-text-properties pos next '(display nil))
              (when-let* ((end (omacs-transcript--fit-end
                                (buffer-substring-no-properties pos next) fit width)))
                (put-text-property (+ pos end) next 'display "…")))
            (setq pos next)))))))

(defun omacs-transcript--insert-summary (node)
  "Draw the summary of NODE at point and return its length."
  (let* ((beg (point))
         (element (omacs-transcript--node-element node)))
    (insert (propertize (if (omacs-element-folded element) "▸" "▾")
                        'face 'omacs-transcript-muted)
            " ")
    (let ((title (funcall (omacs-element-summary element) element)))
      (insert (if (and (not (string-empty-p title))
                       (get-text-property 0 'omacs-transcript--fit title))
                  title
                (omacs-transcript-align-row title "" 4))))
    (omacs-transcript--newline beg t)
    (omacs-transcript--tag node beg (point) "  ")
    (- (point) beg)))

(defun omacs-transcript--insert-preview (node)
  "Draw the preview of NODE at point and return its length."
  (let* ((beg (point))
         (element (omacs-transcript--node-element node)))
    (when-let* ((renderer (omacs-element-preview element)))
      (funcall renderer element)
      (omacs-transcript--newline beg)
      (omacs-transcript--tag node beg (point)))
    (- (point) beg)))

(defun omacs-transcript--insert-body (node)
  "Draw the body of NODE at point and return its length."
  (let* ((beg (point))
         (element (omacs-transcript--node-element node)))
    (when-let* ((renderer (omacs-element-body element)))
      (funcall renderer element))
    (setf (omacs-transcript--node-padding node)
          (omacs-transcript--newline beg (not (omacs-transcript--node-overlay node)))
          (omacs-transcript--node-partial node) 0
          (omacs-transcript--node-materialized node) t)
    (omacs-transcript--tag node beg (point))
    (- (point) beg)))

(defun omacs-transcript--insert-element (node)
  "Draw the initial text and fold state of NODE at point."
  (let ((element (omacs-transcript--node-element node)))
    (if (omacs-element-summary element)
        (progn
          (setf (omacs-transcript--node-header node) (omacs-transcript--insert-summary node))
          (setf (omacs-transcript--node-overlay node) (make-overlay (point) (point)))
          (if (omacs-element-folded element)
              (progn
                (setf (omacs-transcript--node-preview node) (omacs-transcript--insert-preview node))
                (overlay-put (omacs-transcript--node-overlay node) 'invisible 'omacs-fold))
            (omacs-transcript--insert-body node)))
      (setf (omacs-transcript--node-start node) (copy-marker (point) t))
      (omacs-transcript--insert-body node))))

(defun omacs-transcript--draw-node (node start)
  "Draw NODE at START, returning nil after showing a failed drawing."
  (goto-char start)
  (condition-case err
      (progn
        (omacs-transcript--render #'omacs-transcript--insert-element node)
        (omacs-transcript--resize node start (- (point) start))
        (omacs-transcript--trim node start)
        t)
    (error
     (omacs-log "Transcript render (%S): %s"
                (omacs-element-id (omacs-transcript--node-element node))
                (error-message-string err))
     (omacs-transcript--show-render-error node start)
     nil)))

(defun omacs-transcript--add (element before-id)
  "Draw ELEMENT before BEFORE-ID, or at the end if BEFORE-ID is nil."
  (let* ((id (omacs-element-id element))
         (node (omacs-transcript--make-node :element element))
         (before (and before-id (omacs-transcript--node before-id)))
         (start (if before (omacs-transcript--start before)
                  (omacs-transcript--elements-end)))
         (inserting-before-text (< start (point-max))))
    (when (omacs-transcript--node id)
      (error "Duplicate transcript element %S" id))
    (puthash id node omacs-transcript--nodes)
    (when (omacs-element-summary element)
      (push node omacs-transcript--cards))
    (omacs-transcript--draw-node node start)
    (let ((end (+ start (omacs-transcript--node-length node))))
      (when inserting-before-text
        (omacs-transcript--advance-window-anchors start end))
      (omacs-transcript--note-output end))))

(defun omacs-transcript--decorate-lines (element beg end)
  "Decorate ELEMENT from BEG to END, isolating errors to single lines.
Return non-nil if any line could not be decorated."
  (when-let* ((decorate (omacs-element-decorate element))
              ((< beg end)))
    (let ((inhibit-modification-hooks t))
      (cl-flet ((draw (start stop)
                  (let ((buffer-undo-list t))
                    (atomic-change-group (funcall decorate start stop))))
                (report (err)
                  (omacs-log "Transcript decoration (%S): %s"
                             (omacs-element-id element) (error-message-string err))))
        (save-excursion
          (save-match-data
            (condition-case err
                (progn (draw beg end) nil)
              (error
               (goto-char beg)
               (if (not (search-forward "\n" (1- end) t))
                   (progn (report err) t)
                 (let (failed)
                   (while (< beg end)
                     (goto-char beg)
                     (let ((next (or (search-forward "\n" end t) end)))
                       (condition-case line-error
                           (draw beg next)
                         (error (setq failed t) (report line-error)))
                       (setq beg next)))
                   failed))))))))))

(defun omacs-transcript--decorate (node beg end)
  "Decorate the newly complete text of NODE from BEG to END."
  (when (omacs-transcript--decorate-lines (omacs-transcript--node-element node) beg end)
    (setf (omacs-transcript--node-decoration-failed node) t)))

(defun omacs-transcript--append-text (node start text)
  "Insert streamed TEXT in materialized NODE beginning at START."
  (let* ((old-end (+ start (omacs-transcript--node-length node)))
         (padding (omacs-transcript--node-padding node))
         (insert-at (if padding (1- old-end) old-end))
         (partial (omacs-transcript--node-partial node)))
    (goto-char insert-at)
    (let ((pending (if (and padding (zerop partial))
                       (max (line-beginning-position) (omacs-transcript--body-start node start))
                     (- insert-at partial))))
      (insert text)
      (let* ((raw-end (point))
             (complete (if (eq (char-before) ?\n)
                           raw-end
                         (save-excursion
                           (when (search-backward "\n" insert-at t)
                             (1+ (point))))))
             (needs-padding (not (eq complete raw-end))))
        (cond
         ((and padding (not needs-padding))
          (delete-region raw-end (1+ raw-end)))
         ((and (not padding) needs-padding)
          (insert "\n")))
        (let ((end (+ raw-end (if needs-padding 1 0))))
          (setf (omacs-transcript--node-padding node) needs-padding
                (omacs-transcript--node-partial node) (- raw-end (or complete pending)))
          (omacs-transcript--tag node insert-at end)
          (omacs-transcript--resize node start (- end old-end))
          (when complete
            (omacs-transcript--decorate node pending complete))
          (omacs-transcript--trim node start))))))

(defun omacs-transcript--append (id text)
  "Apply an ordered delta of TEXT to the open element ID."
  (when-let* ((node (omacs-transcript--node id)))
    (unless (omacs-transcript--node-closed node)
      (if (omacs-transcript--node-materialized node)
          (let ((start (omacs-transcript--start node)))
            (omacs-transcript--append-text node start text)
            (omacs-transcript--note-output (+ start (omacs-transcript--node-length node))))
        (push text (omacs-transcript--node-chunks node))))))

(defun omacs-transcript--finish-line (node start)
  "Decorate the unfinished line of NODE at START, if any."
  (when (> (omacs-transcript--node-partial node) 0)
    (let ((end (+ start (omacs-transcript--node-length node))))
      (omacs-transcript--decorate node
                                  (- end 1 (omacs-transcript--node-partial node)) end)
      (setf (omacs-transcript--node-partial node) 0))))

(defun omacs-transcript--close (id)
  "Complete ID and release its start marker, if any."
  (when-let* ((node (omacs-transcript--node id)))
    (unless (omacs-transcript--node-closed node)
      (omacs-transcript--finish-line node (omacs-transcript--start node))
      (when (and (not (omacs-transcript--node-failed node))
                 (plist-get (omacs-element-plist (omacs-transcript--node-element node)) :paragraph))
        (let* ((start (omacs-transcript--start node))
               (end (+ start (omacs-transcript--node-length node))))
          (when (and (> (- end start) 1)
                     (not (eq (char-before (1- end)) ?\n)))
            (goto-char end)
            (insert "\n")
            (omacs-transcript--tag node end (point) "")
            (omacs-transcript--resize node start 1))))
      (when-let* ((anchor (omacs-transcript--node-start node)))
        (set-marker anchor nil)
        (setf (omacs-transcript--node-start node) nil))
      (setf (omacs-transcript--node-closed node) t))))

(defun omacs-transcript--replace-summary (node start)
  "Redraw the summary of NODE beginning at START."
  (let ((old (omacs-transcript--node-header node)))
    (goto-char (+ start old))
    (let ((new (omacs-transcript--render #'omacs-transcript--insert-summary node)))
      (delete-region start (+ start old))
      (setf (omacs-transcript--node-header node) new)
      (omacs-transcript--resize node start (- new old)))))

(defun omacs-transcript--replace-preview (node start show)
  "Replace the preview of NODE at START if SHOW, or remove it."
  (let* ((beg (+ start (omacs-transcript--node-header node)))
         (old (omacs-transcript--node-preview node)))
    (when (or (> old 0)
              (and show (omacs-element-preview (omacs-transcript--node-element node))))
      (goto-char (+ beg old))
      (let ((new (if show (omacs-transcript--render #'omacs-transcript--insert-preview node) 0)))
        (delete-region beg (+ beg old))
        (setf (omacs-transcript--node-preview node) new)
        (omacs-transcript--resize node start (- new old))))))

(defun omacs-transcript--replace-body (node start)
  "Replace the current body of NODE at START with its renderer's text."
  (let* ((beg (omacs-transcript--body-start node start))
         (old (- (+ start (omacs-transcript--node-length node)) beg)))
    (goto-char (+ beg old))
    (let ((new (omacs-transcript--render #'omacs-transcript--insert-body node)))
      (delete-region beg (+ beg old))
      (setf (omacs-transcript--node-cut node) nil)
      (omacs-transcript--resize node start (- new old)))
    (omacs-transcript--trim node start)))

(defun omacs-transcript--forget-body (node start)
  "Remove a stale folded body of NODE at START without rendering it."
  (let ((beg (omacs-transcript--body-start node start))
        (end (+ start (omacs-transcript--node-length node))))
    (delete-region beg end)
    (setf (omacs-transcript--node-materialized node) nil
          (omacs-transcript--node-padding node) nil
          (omacs-transcript--node-partial node) 0
          (omacs-transcript--node-cut node) nil)
    (omacs-transcript--resize node start (- beg end))))

(defun omacs-transcript--refresh (id part &optional quiet)
  "Redraw PART of element ID and apply its desired fold state.
With QUIET non-nil, do not report the change as new output."
  (when-let* ((node (omacs-transcript--node id)))
    (cond
     ((omacs-transcript--node-failed node)
      ;; A clock tick updates elapsed time, not the tool's data.  Retry on
      ;; real updates or user actions only, rather than logging every second.
      (unless quiet
        (unless (eq part 'summary)
          (setf (omacs-transcript--node-chunks node) nil))
        (omacs-transcript--retry-node node)))
     ((not (omacs-transcript--node-closed node))
      (let* ((start (omacs-transcript--start node))
             (element (omacs-transcript--node-element node))
             (overlay (omacs-transcript--node-overlay node))
             (folded (omacs-element-folded element)))
        (when (and overlay (not (eq part 'body)))
          (omacs-transcript--replace-summary node start))
        (unless (eq part 'summary)
          (setf (omacs-transcript--node-chunks node) nil)
          (when (omacs-transcript--node-materialized node)
            (if (and folded overlay (overlay-get overlay 'invisible))
                (omacs-transcript--forget-body node start)
              (omacs-transcript--replace-body node start)))
          (when (and folded overlay (overlay-get overlay 'invisible))
            (omacs-transcript--replace-preview node start t)))
        (when overlay
          (omacs-transcript--set-fold node folded))
        (unless quiet
          (omacs-transcript--note-output (+ start (omacs-transcript--node-length node)))))))))

(defun omacs-transcript--draw-chunks (node start)
  "Draw any stored deltas of NODE at START."
  (when-let* ((chunks (omacs-transcript--node-chunks node)))
    (setf (omacs-transcript--node-chunks node) nil)
    (omacs-transcript--append-text node start (apply #'concat (nreverse chunks)))
    (when (omacs-transcript--node-closed node)
      (omacs-transcript--finish-line node start))))

(defun omacs-transcript--materialize (node start)
  "Draw the lazy body and any stored deltas of NODE at START."
  (omacs-transcript--replace-body node start)
  (omacs-transcript--draw-chunks node start))

(defun omacs-transcript--set-fold (node folded)
  "Make the card NODE FOLDED or open, materializing its body if needed."
  (let* ((element (omacs-transcript--node-element node))
         (overlay (omacs-transcript--node-overlay node))
         (changed (not (eq (not (overlay-get overlay 'invisible)) (not folded))))
         (start (omacs-transcript--start node)))
    (setf (omacs-element-folded element) folded)
    ;; The steady-state fold is only an overlay change.  Laziness and
    ;; previews are the only reasons to change the buffer text.
    (when (and changed
               (or (omacs-element-preview element)
                   (> (omacs-transcript--node-preview node) 0)
                   (not (omacs-transcript--node-materialized node))))
      (omacs-transcript--replace-preview node start folded)
      (unless (or folded (omacs-transcript--node-materialized node))
        (omacs-transcript--materialize node start)))
    (overlay-put overlay 'invisible (and folded 'omacs-fold))
    ;; What the overlay covers depends on whether it hides.
    (omacs-transcript--place-overlay node start)
    (when changed
      (subst-char-in-region start (1+ start) (char-after start) (if folded ?▸ ?▾) t))))

(defun omacs-transcript--fold-card (id folded)
  "Make the card ID FOLDED or open.
Draw a card whose drawing failed again, in that state."
  (when-let* ((node (omacs-transcript--node id))
              ((omacs-transcript--node-overlay node)))
    (if (omacs-transcript--node-failed node)
        (progn
          (setf (omacs-element-folded (omacs-transcript--node-element node)) folded)
          (omacs-transcript--retry-node node t))
      (omacs-transcript--set-fold node folded))))

(defun omacs-transcript--toggle (id)
  "Switch the card ID between folded and unfolded."
  (when-let* ((node (omacs-transcript--node id))
              (overlay (omacs-transcript--node-overlay node)))
    (omacs-transcript--fold-card
     id (and (not (omacs-transcript--node-failed node))
             (not (overlay-get overlay 'invisible))))))

(defun omacs-transcript--toggle-all ()
  "Open all cards when all are folded, or otherwise fold them all."
  (let ((folded (cl-some (lambda (node)
                          (not (overlay-get (omacs-transcript--node-overlay node)
                                            'invisible)))
                        omacs-transcript--cards)))
    (dolist (node omacs-transcript--cards)
      (when (eq folded (not (overlay-get (omacs-transcript--node-overlay node) 'invisible)))
        (omacs-transcript--apply-operation
         #'omacs-transcript--toggle (list (omacs-element-id (omacs-transcript--node-element node))))))))

(defconst omacs-transcript--tool-body-max-chars 32768
  "Maximum number of characters displayed in a body before expansion.")

(defun omacs-transcript--trim-region (scan end lines cut)
  "Return the middle to omit between SCAN and END, subject to LINES and CUT."
  (let* ((head (/ lines 2))
         (tail (- lines head))
         (chars omacs-transcript--tool-body-max-chars)
         (char-head (/ chars 2))
         (char-tail (- chars char-head))
         (long (> (- end scan) (if cut char-tail chars))))
    (save-restriction
      (narrow-to-region scan end)
      (goto-char scan)
      (forward-line (if cut tail lines))
      (when (or long (< (point) end))
        (goto-char scan)
        (unless cut (forward-line head))
        (let ((middle (if (or cut (not long)) (point) (min (point) (+ scan char-head)))))
          (goto-char end)
          (forward-line (- tail))
          (let ((suffix (if long (max (point) (- end char-tail)) (point))))
            (when (< middle suffix)
              (list middle suffix long))))))))

(defun omacs-transcript--trim (node start)
  "Limit materialized NODE at START to its visible head and tail.
After the first cut, inspect only the visible tail and new output."
  (when (and (omacs-transcript--node-overlay node)
             (not (omacs-transcript--node-expanded node)))
    (let* ((cut (omacs-transcript--node-cut node))
           (beg (omacs-transcript--body-start node start))
           (end (+ start (omacs-transcript--node-length node)))
           (limit (max 1 omacs-tool-body-max-lines))
           (region (save-excursion
                     (omacs-transcript--trim-region
                      (if cut (+ beg (omacs-transcript--cut-offset cut)
                                 (omacs-transcript--cut-width cut)) beg)
                      end limit cut))))
      (when region
        (pcase-let* ((`(,middle ,suffix ,long) region)
                     (chunk (delete-and-extract-region middle suffix))
                     (removed (length chunk)))
          (setf (omacs-transcript--node-partial node)
                (min (omacs-transcript--node-partial node)
                     (max 0 (- end suffix (if (omacs-transcript--node-padding node) 1 0)))))
          (unless cut
            (goto-char middle)
            (unless (bolp) (insert "\n"))
            (insert (omacs-transcript-button (if long "[Show omitted output]" "[Show remaining lines]")
                                             #'omacs-transcript--expand-button)
                    "\n")
            (let ((width (- (point) middle)))
              (setq cut (omacs-transcript--make-cut :offset (- middle beg) :width width))
              (setf (omacs-transcript--node-cut node) cut)
              (omacs-transcript--tag node middle (point))
              (cl-decf removed width)))
          (push chunk (omacs-transcript--cut-chunks cut))
          (omacs-transcript--resize node start (- removed)))))))

(defun omacs-transcript--expand-button (button)
  "Replace BUTTON with the omitted lines of its card."
  (let ((id (get-text-property (button-start button) 'omacs-element)))
    (omacs-transcript--enqueue (current-buffer) #'omacs-transcript--expand id)
    (omacs-transcript-flush)))

(defun omacs-transcript--expand (id)
  "Restore the omitted body text of card ID."
  (when-let* ((node (omacs-transcript--node id))
              (cut (omacs-transcript--node-cut node)))
    (let* ((start (omacs-transcript--start node))
           (beg (+ (omacs-transcript--body-start node start)
                   (omacs-transcript--cut-offset cut)))
           (width (omacs-transcript--cut-width cut)))
      (delete-region beg (+ beg width))
      (goto-char beg)
      (dolist (chunk (nreverse (omacs-transcript--cut-chunks cut)))
        (insert chunk))
      (setf (omacs-transcript--node-cut node) nil
            (omacs-transcript--node-expanded node) t)
      (omacs-transcript--resize node start (- (point) beg width)))))

(defun omacs-transcript--discard-node (node)
  "Detach the positional anchors of NODE."
  (when-let* ((anchor (omacs-transcript--node-start node)))
    (set-marker anchor nil))
  (when-let* ((overlay (omacs-transcript--node-overlay node)))
    (delete-overlay overlay)))

(defun omacs-transcript--erase-drawing (node start)
  "Remove NODE's rendered extent at START but keep its model and identity."
  (omacs-transcript--discard-node node)
  (delete-region start (+ start (omacs-transcript--node-length node)))
  (setf (omacs-transcript--node-start node) nil
        (omacs-transcript--node-overlay node) nil
        (omacs-transcript--node-length node) 0
        (omacs-transcript--node-header node) 0
        (omacs-transcript--node-preview node) 0
        (omacs-transcript--node-materialized node) nil
        (omacs-transcript--node-padding node) nil
        (omacs-transcript--node-partial node) 0
        (omacs-transcript--node-decoration-failed node) nil
        (omacs-transcript--node-cut node) nil))

(defun omacs-transcript--show-render-error (node start)
  "Replace NODE's drawing at START with one visible line."
  (let ((element (omacs-transcript--node-element node)))
    (omacs-transcript--erase-drawing node start)
    (goto-char start)
    (insert (propertize "[Could not draw this element]\n" 'face 'omacs-transcript-muted))
    (omacs-transcript--tag node start (point) "  ")
    (setf (omacs-transcript--node-failed node) t
          (omacs-transcript--node-length node) (- (point) start))
    (cond
     ((omacs-element-summary element)
      (let ((overlay (make-overlay (point) (point))))
        (overlay-put overlay 'invisible 'omacs-fold)
        (setf (omacs-transcript--node-overlay node) overlay
              (omacs-transcript--node-header node) (- (point) start))))
     ((not (omacs-transcript--node-closed node))
      (setf (omacs-transcript--node-start node) (copy-marker start t))))))

(defun omacs-transcript--retry-node (node &optional quiet)
  "Replace NODE's failure line with its current drawing, quietly if QUIET."
  (let* ((start (omacs-transcript--start node))
         (element (omacs-transcript--node-element node))
         (closed (omacs-transcript--node-closed node)))
    (omacs-transcript--erase-drawing node start)
    (when (omacs-transcript--draw-node node start)
      (when (omacs-transcript--node-materialized node)
        (omacs-transcript--draw-chunks node start))
      (setf (omacs-transcript--node-failed node) nil)
      (when closed
        (setf (omacs-transcript--node-closed node) nil)
        (omacs-transcript--close (omacs-element-id element))))
    (unless quiet
      (omacs-transcript--note-output (+ start (omacs-transcript--node-length node))))))

(defun omacs-transcript--remove (id)
  "Remove the drawn element ID and its positional anchors."
  (when-let* ((node (omacs-transcript--node id)))
    (let ((start (omacs-transcript--start node)))
      (when (omacs-transcript--node-overlay node)
        (setq omacs-transcript--cards (delq node omacs-transcript--cards)))
      (omacs-transcript--erase-drawing node start)
      (remhash id omacs-transcript--nodes))))

(defun omacs-transcript--clear (&optional preserve-position)
  "Discard drawn text, saving reader anchors if PRESERVE-POSITION is non-nil."
  (if preserve-position
      (unless omacs-transcript--reading-position
        (setq omacs-transcript--reading-position
              (omacs-transcript--save-reading-position)))
    (setq omacs-transcript--reading-position nil)
    (clrhash omacs-transcript--unseen))
  (maphash (lambda (_ node) (omacs-transcript--discard-node node)) omacs-transcript--nodes)
  (clrhash omacs-transcript--nodes)
  (erase-buffer)
  (when omacs-transcript--output-end
    (set-marker omacs-transcript--output-end nil))
  (setq omacs-transcript--cards nil
        omacs-transcript--footers nil
        omacs-transcript--footer-length 0
        omacs-transcript--footer-order 0))

(defun omacs-transcript--footer-position (section)
  "Return the start of footer SECTION."
  (let ((position (omacs-transcript--elements-end)))
    (catch 'found
      (dolist (footer omacs-transcript--footers)
        (when (eq footer section)
          (throw 'found position))
        (cl-incf position (omacs-transcript--footer-length footer)))
      position)))

(defun omacs-transcript--footer-before-p (left right)
  "Return non-nil if footer LEFT sorts before RIGHT."
  (let ((left-priority (omacs-transcript--footer-priority left))
        (right-priority (omacs-transcript--footer-priority right)))
    (if (= left-priority right-priority)
        (< (omacs-transcript--footer-order left) (omacs-transcript--footer-order right))
      (< left-priority right-priority))))

(defun omacs-transcript--set-footer (key function priority)
  "Draw footer KEY with FUNCTION at PRIORITY, or remove it."
  (let ((section (cl-find key omacs-transcript--footers
                          :key #'omacs-transcript--footer-key :test #'equal)))
    (when section
      (let ((beg (omacs-transcript--footer-position section))
            (length (omacs-transcript--footer-length section)))
        (delete-region beg (+ beg length))
        (cl-decf omacs-transcript--footer-length length)
        (setf (omacs-transcript--footer-length section) 0)))
    (if (not function)
        (setq omacs-transcript--footers (delq section omacs-transcript--footers))
      (unless section
        (setq section (omacs-transcript--make-footer
                       :key key :priority 0 :order (cl-incf omacs-transcript--footer-order)))
        (push section omacs-transcript--footers))
      (when priority
        (setf (omacs-transcript--footer-priority section) priority))
      (setq omacs-transcript--footers
            (sort omacs-transcript--footers #'omacs-transcript--footer-before-p))
      (let ((beg (omacs-transcript--footer-position section)))
        (goto-char beg)
        (omacs-transcript--render (lambda (_) (funcall function)) nil)
        (omacs-transcript--newline beg)
        (let ((length (- (point) beg)))
          (setf (omacs-transcript--footer-length section) length)
          (cl-incf omacs-transcript--footer-length length))))))

(defun omacs-transcript--apply-operation (function args)
  "Apply one queued FUNCTION with ARGS without losing neighboring elements."
  (condition-case err
      (save-match-data
        (apply function args))
    (error
     (let* ((arg (car args))
            (id (if (omacs-element-p arg) (omacs-element-id arg) arg))
            (node (and (stringp arg)
                       (not (eq function #'omacs-transcript--set-footer))
                       (omacs-transcript--node arg))))
       (omacs-log "Transcript render %s (%S): %s" function id (error-message-string err))
       (when node
         (omacs-transcript--show-render-error node (omacs-transcript--start node)))))))

(defun omacs-transcript--apply-queue (queue)
  "Apply QUEUE in order, merging consecutive appends to the same element."
  (while queue
    (let* ((operation (pop queue))
           (function (car operation))
           (args (cdr operation)))
      (if (and (eq function #'omacs-transcript--append)
               (eq (caar queue) function)
               (equal (car args) (cadar queue)))
          (let ((id (car args))
                (strings (list (cadr args))))
            (while (and (eq (caar queue) function) (equal id (cadar queue)))
              (push (nth 2 (pop queue)) strings))
            (omacs-transcript--apply-operation
             function (list id (apply #'concat (nreverse strings)))))
        (omacs-transcript--apply-operation function args)))))

(defun omacs-transcript--window-positions ()
  "Snapshot display positions; entries without markers follow the end."
  (mapcar (lambda (window)
            (if (= (window-point window) (point-max))
                (list window)
              (list window (copy-marker (window-start window))
                    (copy-marker (window-point window)))))
          (get-buffer-window-list (current-buffer) 'never t)))

(defun omacs-transcript--reading-anchor (marker)
  "Describe MARKER by element identity and its offset within that element."
  (let* ((pos (marker-position marker))
         (id (get-text-property pos 'omacs-element))
         (node (and id (omacs-transcript--node id))))
    (when node
      (list id (omacs-transcript--reading-key (omacs-transcript--node-element node))
            (- pos (omacs-transcript--start node))))))

(defun omacs-transcript--save-reading-position ()
  "Save logical locations for windows that do not follow output."
  (cl-loop for (window start position) in omacs-transcript--window-anchors
           when start
           collect (list window (omacs-transcript--reading-anchor start)
                         (omacs-transcript--reading-anchor position))))

(defun omacs-transcript--locate-reading-anchor (anchor keys)
  "Resolve ANCHOR in the new drawing, using stable history KEYS if needed."
  (when anchor
    (pcase-let* ((`(,id ,key ,offset) anchor)
                 (node (if key (gethash key keys) (omacs-transcript--node id))))
      (when node
        (+ (omacs-transcript--start node)
           (min offset (max 0 (1- (omacs-transcript--node-length node)))))))))

(defun omacs-transcript--restore-reading-position ()
  "Restore the saved locations after drawing the replacement history."
  (when omacs-transcript--output-end
    (set-marker omacs-transcript--output-end nil))
  (when omacs-transcript--reading-position
    (let ((keys (make-hash-table :test #'equal)))
      (maphash (lambda (_ node)
                 (when-let* ((key (omacs-transcript--reading-key
                                   (omacs-transcript--node-element node))))
                   (puthash key node keys)))
               omacs-transcript--nodes)
      (pcase-dolist (`(,window ,start ,position) omacs-transcript--reading-position)
        (when-let* ((entry (assq window omacs-transcript--window-anchors)))
          (let ((start (omacs-transcript--locate-reading-anchor start keys))
                (position (omacs-transcript--locate-reading-anchor position keys)))
            (dolist (marker (cdr entry)) (set-marker marker nil))
            (setcdr entry (and (or start position)
                               (list (copy-marker (or start position))
                                     (copy-marker (or position start))))))))
      (setq omacs-transcript--reading-position nil))))

(defun omacs-transcript--set-new-output (window new)
  "Set WINDOW's unseen output indicator to NEW, updating its header."
  (unless (eq new (omacs-transcript-new-output-p window))
    (if new
        (puthash window t omacs-transcript--unseen)
      (remhash window omacs-transcript--unseen))
    (force-mode-line-update)))

(defun omacs-transcript--restore-windows (positions)
  "Restore window POSITIONS without selecting any window."
  (dolist (entry positions)
    (pcase-let ((`(,window . ,markers) entry))
      (when (and (window-live-p window) (eq (window-buffer window) (current-buffer)))
        (if (not markers)
            (progn
              (set-window-point window (point-max))
              (unless omacs-transcript--reading-position
                (omacs-transcript--set-new-output window nil)))
          (let ((start (marker-position (car markers)))
                (position (marker-position (cadr markers))))
            (set-window-point window position)
            (unless (= start (window-start window))
              (set-window-start window start t))
            (when (and omacs-transcript--output-end
                       (> (or (marker-position omacs-transcript--output-end) 0) position))
              (omacs-transcript--set-new-output window t)))))
      (dolist (marker markers)
        (set-marker marker nil)))))

(defun omacs-transcript-flush (&optional buffer)
  "Draw all queued operations in BUFFER, defaulting to the current buffer.
Preserve each window's position unless its point was already at the end."
  (let ((buffer (or buffer (current-buffer))))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        ;; A timer that calls this is spent, even if its flush is skipped.
        (omacs-transcript--cancel-timer)
        (unless (memq buffer omacs-transcript--flushing)
          (when omacs-transcript--queue
            (let* ((queue (nreverse omacs-transcript--queue))
                   (windows (omacs-transcript--window-positions))
                   (omacs-transcript--window-anchors windows)
                   (omacs-transcript--output-end
                    (and (cl-some #'cdr windows) (make-marker)))
                   (omacs-transcript--flushing (cons buffer omacs-transcript--flushing)))
              (setq omacs-transcript--queue nil)
              (let ((inhibit-read-only t)
                    (inhibit-redisplay t))
                (unwind-protect
                    (save-excursion
                      (save-match-data
                        (omacs-transcript--apply-queue queue)))
                  (omacs-transcript--restore-windows windows)
                  (when omacs-transcript--output-end
                    (set-marker omacs-transcript--output-end nil))))
              (when windows
                (redisplay t)))
            ;; Redisplay runs the timers that are due.  This buffer's timer may
            ;; have been one of them, for operations queued while drawing.
            (omacs-transcript--schedule)))))))

(defun omacs-transcript--following ()
  "Clear the new output indicator after point reaches the end."
  (when (= (point) (point-max))
    (omacs-transcript--set-new-output (selected-window) nil)))

(defun omacs-transcript--mouse-button (event)
  "Activate the button clicked by EVENT."
  (interactive "e")
  (let* ((position (event-end event))
         (window (posn-window position))
         (point (posn-point position)))
    (when (and (window-live-p window) (integer-or-marker-p point))
      (with-current-buffer (window-buffer window)
        (when-let* ((button (button-at point)))
          (button-activate button t))))))

(defvar-keymap omacs-transcript--button-map
  :doc "Mouse bindings for transcript text buttons."
  "<mouse-1>" #'omacs-transcript--mouse-button
  "<mouse-2>" #'omacs-transcript--mouse-button)

(define-button-type 'omacs-transcript-button
  'keymap omacs-transcript--button-map
  'help-echo "mouse-1, RET: Activate this button")

(defun omacs-transcript-button (label action &rest properties)
  "Return LABEL as a text button that calls ACTION.
ACTION receives the button, unless PROPERTIES supply `button-data'.
PROPERTIES are ordinary text button properties."
  (apply #'make-text-button label nil :type 'omacs-transcript-button
         'action action properties))

(defun omacs-transcript--move (kinds count)
  "Move COUNT elements of KINDS, using text property boundaries."
  (let* ((forward (> count 0))
         (boundary (if forward (point-max) (point-min)))
         (change (if forward #'next-single-property-change #'previous-single-property-change))
         (position (point)))
    (when (and (not forward) (> position boundary))
      (let ((id (get-text-property position 'omacs-element)))
        (when (and id (eq id (get-text-property (1- position) 'omacs-element)))
          (setq position (funcall change position 'omacs-element nil boundary)))))
    (dotimes (_ (abs count))
      (let ((found nil))
        (while (and (not found) (/= position boundary))
          (setq position (funcall change position 'omacs-element nil boundary))
          (when-let* ((element (omacs-transcript-element-at position)))
            (setq found (memq (omacs-element-kind element) kinds))))
        (when found
          (goto-char position))))))

(defun omacs-transcript-next-turn (count)
  "Move forward COUNT user turns."
  (interactive "p")
  (omacs-transcript--move '(user) count))

(defun omacs-transcript-previous-turn (count)
  "Move backward COUNT user turns."
  (interactive "p")
  (omacs-transcript--move '(user) (- count)))

(defun omacs-transcript-next-card (count)
  "Move forward COUNT tool or request cards."
  (interactive "p")
  (omacs-transcript--move '(tool request) count))

(defun omacs-transcript-previous-card (count)
  "Move backward COUNT tool or request cards."
  (interactive "p")
  (omacs-transcript--move '(tool request) (- count)))

(defun omacs-transcript--open-body-at-point ()
  "Return the overlay of an unfolded card body at point, if any."
  (when-let* ((id (get-text-property (point) 'omacs-element))
              (node (omacs-transcript--node id))
              (overlay (omacs-transcript--node-overlay node)))
    (when (and (not (overlay-get overlay 'invisible))
               (<= (overlay-start overlay) (point))
               (< (point) (overlay-end overlay)))
      overlay)))

(defun omacs-transcript--next-button (position end)
  "Return the next button's start after POSITION and before END."
  (let ((next (next-single-char-property-change position 'button nil end)))
    (when (and (< next end) (not (get-char-property next 'button)))
      (setq next (next-single-char-property-change next 'button nil end)))
    (when (< next end)
      next)))

(defun omacs-transcript--previous-button (position beg)
  "Return the previous button's start before POSITION and after or at BEG."
  (when (> position beg)
    (let ((last (1- position)))
      (unless (get-char-property last 'button)
        (setq last (1- (previous-single-char-property-change position 'button nil beg))))
      (when-let* ((button (and (>= last beg) (button-at last))))
        (max beg (button-start button))))))

(defun omacs-transcript--move-button (overlay backward)
  "Move to the next button in OVERLAY, or the previous if BACKWARD."
  (let* ((beg (overlay-start overlay))
         (end (overlay-end overlay))
         (position
          (if backward
              (or (omacs-transcript--previous-button
                   (if-let* ((button (button-at (point))))
                       (button-start button)
                     (point))
                   beg)
                  (omacs-transcript--previous-button end beg))
            (or (omacs-transcript--next-button (point) end)
                (when (get-char-property beg 'button) beg)
                (omacs-transcript--next-button beg end)))))
    (when position
      (goto-char position))))

(defun omacs-transcript-toggle-fold ()
  "Toggle the card at point, or move to its next body button."
  (interactive)
  (if-let* ((overlay (omacs-transcript--open-body-at-point)))
      (omacs-transcript--move-button overlay nil)
    (when-let* ((element (omacs-transcript-element-at))
                (_ (omacs-element-summary element)))
      (omacs-transcript--enqueue (current-buffer) #'omacs-transcript--toggle
                                 (omacs-element-id element))
      (omacs-transcript-flush))))

(defun omacs-transcript-toggle-all-folds ()
  "Fold all cards, open them if all folded, or go to the previous body button."
  (interactive)
  (if-let* ((overlay (omacs-transcript--open-body-at-point)))
      (omacs-transcript--move-button overlay t)
    (omacs-transcript--enqueue (current-buffer) #'omacs-transcript--toggle-all)
    (omacs-transcript-flush)))

(defun omacs-transcript--action (key)
  "Invoke action KEY of the element at point."
  (let* ((element (omacs-transcript-element-at))
         (action (and element (plist-get (omacs-element-actions element) key))))
    (unless action
      (user-error "No %s action here" (substring (symbol-name key) 1)))
    (funcall action element)))

(defun omacs-transcript-activate (&optional visit-here)
  "Press the button at point, activate its element, or toggle its card.
With prefix argument VISIT-HERE, use the element's visit-here action."
  (interactive "P")
  (if visit-here
      (omacs-visit-here)
    (if-let* ((button (button-at (point))))
        (button-activate button)
      (let* ((element (omacs-transcript-element-at))
             (actions (and element (omacs-element-actions element)))
             (action (or (plist-get actions :activate) (plist-get actions :respond))))
        (cond
         (action (funcall action element))
         ((and element (omacs-element-summary element))
          (omacs-transcript--enqueue (current-buffer) #'omacs-transcript--toggle
                                     (omacs-element-id element))
          (omacs-transcript-flush))
         (t (user-error "Nothing to activate here")))))))

(defun omacs-transcript--push-button (visit-here)
  "Dispatch native buttons like transcript buttons, honoring VISIT-HERE."
  (interactive "P")
  (if (mouse-event-p last-input-event)
      (omacs-transcript--mouse-button last-input-event)
    (omacs-transcript-activate visit-here)))

(defun omacs-transcript-review ()
  "Review the edit or, in the main transcript, the turn at point."
  (interactive)
  (let* ((element (omacs-transcript-element-at))
         (action (and element (plist-get (omacs-element-actions element) :review))))
    (cond
     (action (funcall action element))
     ((and element (eq omacs-buffer-kind 'transcript)
           (omacs-element-turn element) omacs-buffer-session)
      (omacs-review-turn omacs-buffer-session (omacs-element-turn element)))
     (t (user-error "No review action here")))))

(defun omacs-copy ()
  "Copy the source of the transcript element at point."
  (interactive)
  (if-let* ((fence (omacs-markdown-code-block-at (point))))
      (kill-new (buffer-substring-no-properties (nth 0 fence) (nth 1 fence)))
    (if-let* ((file (get-text-property (point) 'omacs-file)))
        (kill-new file)
      (omacs-transcript--action :copy))))

(defvar-keymap omacs-transcript-mode-map
  :doc "Keys for an omacs transcript, including sub-agent transcripts."
  :parent special-mode-map
  "<remap> <forward-button>" #'omacs-transcript-toggle-fold
  "<remap> <backward-button>" #'omacs-transcript-toggle-all-folds
  "<remap> <push-button>" #'omacs-transcript--push-button
  "n" #'omacs-transcript-next-turn
  "p" #'omacs-transcript-previous-turn
  "M-n" #'omacs-transcript-next-card
  "M-p" #'omacs-transcript-previous-card
  "TAB" #'omacs-transcript-toggle-fold
  "<tab>" #'omacs-transcript-toggle-fold
  "<backtab>" #'omacs-transcript-toggle-all-folds
  "RET" #'omacs-transcript-activate
  "<return>" #'omacs-transcript-activate
  "o" #'omacs-peek
  "=" #'omacs-transcript-review
  "w" #'omacs-copy
  "i" 'omacs-goto-composer
  "C-c C-o" 'omacs-goto-composer
  "g" 'omacs-refresh
  "?" 'omacs-menu
  "q" #'omacs-transcript--hide
  "C-c C-k" 'omacs-interrupt
  "C-c C-r" 'omacs-respond)

;; The session owns finished wire messages.  The view retains only unfinished
;; block state, rendering indexes, and the prefix of history not yet drawn.
(cl-defstruct (omacs-transcript--block (:constructor omacs-transcript--make-block))
  source body-source markdown chunks (length 0) (newlines 0) trailing-newline)

(defvar omacs-transcript-header-functions nil
  "Abnormal hook of functions taking a session and returning a string or nil.
A segment with an `omacs-header-priority' text property on its first
character is shown before optional header fields in a narrow window.")

(defvar omacs-transcript--views nil)
(defvar-local omacs-transcript--clock nil)
(defvar-local omacs-transcript--running nil)
(defvar-local omacs-transcript--live nil)
(defvar-local omacs-transcript--finished nil)
(defvar-local omacs-transcript--tools nil)
(defvar-local omacs-transcript--unplaced-tools nil)
(defvar-local omacs-transcript--commands nil)
(defvar-local omacs-transcript--prompt-error nil)
(defvar-local omacs-transcript--earlier nil)
(defvar-local omacs-transcript--first-drawn nil)
(defvar-local omacs-transcript--history-session-id nil)
(defvar-local omacs-transcript--earliest-turn nil)
(defvar-local omacs-transcript--serial 0)
(defvar-local omacs-transcript--loading-history nil)
(defvar-local omacs-transcript--irc-seen nil)
(defvar omacs-transcript--drawing-archive nil)

(cl-defstruct (omacs-transcript--archive (:constructor omacs-transcript--make-archive))
  state messages calls first)

(define-derived-mode omacs-transcript-mode special-mode "omacs Transcript"
  "Major mode for an incrementally drawn omacs transcript."
  (buffer-disable-undo)
  ;; `word-wrap' alone does not override `truncate-lines' in Doom defaults.
  (unless (or (bound-and-true-p +word-wrap-mode) visual-line-mode)
    (visual-line-mode 1))
  (setq-local omacs-buffer-kind 'transcript
              omacs-transcript--nodes (make-hash-table :test #'equal)
              omacs-transcript--unseen (make-hash-table :weakness 'key)
              omacs-transcript--running (make-hash-table :test #'equal)
              omacs-transcript--live (make-hash-table :test #'equal)
              omacs-transcript--finished (make-hash-table :test #'equal)
              omacs-transcript--irc-seen (make-hash-table :test #'equal)
              omacs-transcript--unplaced-tools (make-hash-table :test #'equal)
              omacs-transcript--tools (make-hash-table :test #'equal))
  (add-to-invisibility-spec 'omacs-fold)
  (add-hook 'post-command-hook #'omacs-transcript--following nil t)
  (add-hook 'window-buffer-change-functions #'omacs-transcript--schedule nil t)
  (add-hook 'kill-buffer-hook #'omacs-transcript--cancel-timer nil t)
  (add-hook 'change-major-mode-hook #'omacs-transcript--cancel-timer nil t)
  (add-hook 'kill-buffer-hook #'omacs-transcript--cancel-refit nil t)
  (add-hook 'change-major-mode-hook #'omacs-transcript--cancel-refit nil t))

(defun omacs-transcript--id (kind)
  "Return a fresh buffer-local element ID for KIND."
  (format "%s:%d" kind (cl-incf omacs-transcript--serial)))

(defun omacs-transcript--visible-message-p (data)
  "Return non-nil when wire message DATA is not explicitly hidden."
  (and (hash-table-p data)
       (gethash "display" data (not (member (gethash "role" data) '("custom" "hookMessage"))))))

(defun omacs-transcript--one-line (text)
  "Flatten control characters in TEXT for a header or card title."
  (string-trim (replace-regexp-in-string "[[:cntrl:]]+" " " text)))

(defun omacs-transcript--visit-chip (button)
  "Visit BUTTON's file without opening it in the conversation."
  (omacs-files-visit (button-get button 'omacs-file)
                     (button-get button 'omacs-line)))

(defconst omacs-transcript--image-types
  '(("image/png" . png) ("image/jpeg" . jpeg) ("image/gif" . gif) ("image/webp" . webp)
    ("image/bmp" . bmp) ("image/tiff" . tiff) ("image/avif" . avif))
  "Raster formats that can be displayed from data without external references.")

(cl-defstruct (omacs-transcript--image (:constructor omacs-transcript--make-image))
  type data size)

(defun omacs-transcript--base64-size (data)
  "Return the decoded length of inline DATA without decoding it."
  (when (and (stringp data) (> (length data) 0)
             (not (string-match-p "[^A-Za-z0-9+/=]" data))
             (= (% (length data) 4) 0))
    (- (* (/ (length data) 4) 3)
       (cond ((string-suffix-p "==" data) 2) ((string-suffix-p "=" data) 1) (t 0)))))

(defun omacs-transcript--image-window-area ()
  "Return (FRAME WIDTH HEIGHT) fitting all graphical windows of this buffer."
  (let (frame width height)
    (dolist (window (get-buffer-window-list (current-buffer) 'never t))
      (let ((window-frame (window-frame window)))
        (when (and (display-graphic-p window-frame) (display-images-p window-frame))
          (let ((pixels (- (window-body-width window t) (* 8 (frame-char-width window-frame))))
                (rows (- (window-body-height window t) (frame-char-height window-frame))))
            (setq frame window-frame
                  width (max 1 (min (or width pixels) pixels))
                  height (max 1 (min (or height rows) rows)))))))
    (when frame (list frame width height))))

(defun omacs-transcript--image-display (source area)
  "Return a display spec fitting SOURCE within AREA.
Measure the natural pixel size only on the first display."
  (pcase-let ((`(,frame ,width ,height) area)
              (type (omacs-transcript--image-type source))
              (data (omacs-transcript--image-data source)))
    (when (and area data (image-type-available-p type))
      (condition-case nil
          (let* (bytes raster
                 (size (or (omacs-transcript--image-size source)
                           (setf (omacs-transcript--image-size source)
                                 (progn
                                   (setq bytes (base64-decode-string data)
                                         raster (create-image bytes type t :scale 1))
                                   (unwind-protect
                                       (image-size raster t frame)
                                     (when raster (image-flush raster t)))))))
                 (scale (min 1 (/ (float width) (car size)) (/ (float height) (cdr size)))))
            (cond
             ((= scale 1)
              (or raster (create-image (base64-decode-string data) type t :scale 1)))
             ((and (memq type '(png jpeg)) (image-type-available-p 'svg))
              (let ((w (max 1 (floor (* (car size) scale))))
                    (h (max 1 (floor (* (cdr size) scale)))))
                ;; `omacs-transcript--base64-size' checks that DATA is safe in XML attributes.
                (create-image
                 (format (concat "<svg xmlns=\"http://www.w3.org/2000/svg\""
                                 " xmlns:xlink=\"http://www.w3.org/1999/xlink\" width=\"%d\" height=\"%d\">"
                                 "<image width=\"%d\" height=\"%d\" preserveAspectRatio=\"none\""
                                 " xlink:href=\"data:%s;base64,%s\"/></svg>")
                         w h w h (car (rassq type omacs-transcript--image-types)) data)
                 'svg t :scale 1)))
             (t (create-image (or bytes (base64-decode-string data)) type t
                              :scale 1 :max-width width :max-height height))))
        (error (setf (omacs-transcript--image-data source) nil))))))

(defun omacs-transcript--refit-images ()
  "Fit inline images to the current graphical window bounds."
  (let ((area (omacs-transcript--image-window-area)))
    (unless (equal area omacs-transcript--image-area)
      (setq omacs-transcript--image-area area)
      (with-silent-modifications
        (let ((pos (point-min)) next)
          (while (< pos (point-max))
            (setq next (next-single-property-change pos 'omacs-transcript--image nil (point-max)))
            (when-let* ((source (get-text-property pos 'omacs-transcript--image)))
              (put-text-property pos next 'display (omacs-transcript--image-display source area)))
            (setq pos next)))))))

(defun omacs-transcript-insert-image (block)
  "Insert image BLOCK on its own line, sized to fit the transcript.
Show an inert chip if the image cannot be displayed.  Only inline base64
data is shown; never resolve URLs or blob references."
  (let* ((mime (omacs-get block "mimeType"))
         (data (omacs-get block "data"))
         (size (omacs-transcript--base64-size data))
         (type (cdr (assoc mime omacs-transcript--image-types)))
         (reported-size (or (omacs-get block "size") (omacs-get block "fileSize")))
         (bytes (or size (and (natnump reported-size) reported-size)))
         (label (format "[Image · %s · %s]"
                        (if (stringp mime) (omacs-transcript--one-line mime) "unknown type")
                        (cond ((eq bytes 1) "1 byte") (bytes (format "%d bytes" bytes))
                              (t "size unknown"))))
         (source (and type size (omacs-transcript--make-image :type type :data data))))
    (unless (bolp) (insert "\n"))
    (when source (omacs-transcript--refit-images))
    (insert (propertize label 'face 'font-lock-constant-face
                        'omacs-transcript--image source
                        'display (and source (omacs-transcript--image-display
                                              source omacs-transcript--image-area)))
            "\n")))

(defconst omacs-transcript--mention-pattern
  "\\(?:^\\|[[:space:]([{<\"'`]\\)\\(@\\(?:\"\\([^\"]+\\)\"\\|'\\([^']+\\)'\\|\\([^[:space:]@]+\\)\\)\\)")

(defun omacs-transcript--insert-user-text (text)
  "Insert TEXT with file mention chips, preserving the source text."
  (let ((beg (point)))
    (insert text)
    (save-excursion
      (let ((end (point)))
        (goto-char beg)
        (while (re-search-forward omacs-transcript--mention-pattern end t)
          (let* ((start (match-beginning 1))
                 (end-match (match-end 1))
                 (raw (match-string-no-properties 4))
                 (path (or (match-string-no-properties 2)
                           (match-string-no-properties 3)
                           (string-trim-right raw "[])}>.,;:!?\"'`]+")))
                 (finish (- end-match (if raw (- (length raw) (length path)) 0)))
                 (file (and (omacs-local-file-name-p path) (expand-file-name path))))
            (when (> finish (1+ start))
              (add-face-text-property start finish 'font-lock-constant-face)
              (when (and (omacs-local-file-name-p file) (file-exists-p file))
                (make-text-button start finish :type 'omacs-transcript-button
                                  'action #'omacs-transcript--visit-chip 'omacs-file file)))
            (goto-char end-match)))))))

(defun omacs-transcript--insert-content (content render-text)
  "Insert CONTENT and show images, using RENDER-TEXT for text."
  (if (stringp content)
      (funcall render-text content)
    (seq-doseq (item content)
      (pcase (omacs-get item "type")
        ("text" (funcall render-text (or (omacs-get item "text") "")))
        ("image" (omacs-transcript-insert-image item))))))

(defun omacs-transcript--copy-content (element)
  "Copy the source of ELEMENT without its heading or chips."
  (let ((content (omacs-get (omacs-element-data element) "content")))
    (kill-new (if (stringp content) content
                (mapconcat (lambda (item) (or (omacs-get item "text") "")) content "")))))

(defun omacs-transcript--user-body (element)
  "Draw the heading, source and chips of user ELEMENT."
  (let* ((data (omacs-element-data element))
         (timestamp (omacs-get data "timestamp")))
    (insert (omacs-transcript-align-row
             (propertize "You" 'face 'bold)
             (if (numberp timestamp)
                 (propertize (format-time-string "%H:%M" (/ timestamp 1000.0))
                             'face 'omacs-transcript-muted)
               "")
             2)
            "\n")
    (omacs-transcript--insert-content (omacs-get data "content")
                                     #'omacs-transcript--insert-user-text)))

(defun omacs-transcript--mention-body (element)
  "Draw the files attached by a `fileMention' ELEMENT, not their contents."
  (seq-doseq (entry (omacs-get (omacs-element-data element) "files"))
    (when-let* ((path (omacs-get entry "path")))
      (unless (bolp) (insert " "))
      (let ((label (format "[@%s]" path)))
        (insert (if-let* (((omacs-local-file-name-p path))
                          (file (expand-file-name path))
                          ((omacs-local-file-name-p file)))
                    (omacs-transcript-button label #'omacs-transcript--visit-chip 'omacs-file file)
                  label))))))

(defun omacs-transcript--elapsed (started)
  "Format the time since STARTED as minutes and seconds."
  (let ((seconds (max 0 (floor (- (float-time) started)))))
    (format "%d:%02d" (/ seconds 60) (% seconds 60))))

(defun omacs-transcript--shell-title (element)
  "Return the command and status of shell ELEMENT."
  (pcase-let* ((`(,command ,started ,data) (omacs-element-data element))
               (code (omacs-get data "exitCode")))
    (omacs-transcript-align-row
     (concat "!      " (omacs-transcript--one-line command))
     (cond (started (concat "running " (omacs-transcript--elapsed started)))
           ((not data) (propertize "error" 'face 'error))
           ((omacs-get data "cancelled") (propertize "aborted" 'face 'warning))
           ((numberp code)
            (propertize (format "exit %d" code) 'face (if (zerop code) 'success 'error)))
           (t "finished"))
     4)))

(defun omacs-transcript--ansi (text)
  "Return TEXT with ANSI colour sequences translated into faces."
  (let ((ansi-color-context nil))
    (ansi-color-apply text)))

(defun omacs-transcript--shell-output (element)
  "Return the terminal output of shell ELEMENT."
  (or (omacs-get (nth 2 (omacs-element-data element)) "output") ""))

(defun omacs-transcript--shell-body (element)
  "Draw the output of shell ELEMENT."
  (insert (omacs-transcript--ansi (omacs-transcript--shell-output element)))
  (seq-doseq (image (omacs-get (nth 2 (omacs-element-data element)) "images"))
    (omacs-transcript-insert-image image)))

(defun omacs-transcript--shell-element (id turn command started data)
  "Create shell element ID for TURN, COMMAND, STARTED time and response DATA."
  (make-omacs-element
   :id id :kind 'shell :turn turn :data (list command started data) :folded t
   :summary #'omacs-transcript--shell-title
   :body #'omacs-transcript--shell-body
   :actions (list :copy (lambda (element)
                          (kill-new (substring-no-properties
                                     (omacs-transcript--ansi (omacs-transcript--shell-output element))))))))

(defun omacs-transcript--card-title (text)
  "Format TEXT as an unbroken card heading."
  (omacs-transcript-align-row (omacs-transcript--one-line text) "" 4))

(defun omacs-transcript--irc-key (record)
  "Identify an IRC RECORD independently of its streamed message ID."
  (when-let* ((type (omacs-get record "customType"))
              ((string-prefix-p "irc:" type)))
    (cons type (or (omacs-get record "details" "id") record))))

(defun omacs-transcript--irc-title (element)
  "Return the title of IRC ELEMENT."
  (let* ((data (omacs-element-data element))
         (from (omacs-get data "details" "from"))
         (to (omacs-get data "details" "to")))
    (omacs-transcript--card-title
     (cond ((and from to) (format "IRC · %s → %s" from to))
           (from (format "IRC · %s → main" from))
           (t "IRC message")))))

(defun omacs-transcript--irc-content (element)
  "Return the raw peer text of IRC ELEMENT, without its model envelope."
  (let ((data (omacs-element-data element)))
    (or (omacs-get data "details" "message") (omacs-get data "details" "body")
        (omacs-get data "content"))))

(defun omacs-transcript--draw-irc (record id turn before)
  "Draw a visible IRC RECORD once as ID at TURN, before BEFORE."
  (let ((key (or (omacs-transcript--irc-key record) record)))
    (unless (gethash key omacs-transcript--irc-seen)
      (puthash key t omacs-transcript--irc-seen)
      (omacs-transcript-add
       (current-buffer)
       (make-omacs-element
        :id id :kind 'custom :turn turn :data record :folded t
        :summary #'omacs-transcript--irc-title
        :body (lambda (element)
                (omacs-transcript--insert-content (omacs-transcript--irc-content element)
                                                  #'omacs-markdown-insert))
        :actions (list :copy (lambda (element)
                               (if-let* ((text (omacs-transcript--irc-content element))
                                         ((stringp text)))
                                   (kill-new text)
                                 (omacs-transcript--copy-content element)))))
       before)
      (omacs-transcript-close (current-buffer) id)
      id)))

(defun omacs-transcript--irc-records (session)
  "Return the display-only IRC records of SESSION, most recent first."
  (let ((store (omacs-session-get session :transcript-irc)))
    (when (equal (car store) (omacs-session-id session))
      (cdr store))))

(defun omacs-transcript--irc-message (session frame)
  "Render a visible IRC FRAME received by SESSION."
  (when-let* ((record (omacs-get frame "message"))
              ((omacs-transcript--visible-message-p record)))
    (omacs-session-put session :transcript-irc
                       (cons (omacs-session-id session)
                             (cons record (omacs-transcript--irc-records session))))
    (when-let* ((buffer (omacs-transcript-buffer session)))
      (with-current-buffer buffer
        (unless omacs-transcript--loading-history
          (omacs-transcript--draw-irc record (omacs-transcript--id 'irc)
                                     (omacs-session-turn session) nil))))))

(defun omacs-transcript--summary-body (element)
  "Insert the controls and text of summary ELEMENT."
  (when-let* ((archive (plist-get (omacs-element-plist element) :archive)))
    (let ((state (omacs-transcript--archive-state archive)))
      (pcase state
        ('loading (insert "Loading full history…\n\n"))
        ('done (insert "Full history shown above.\n\n"))
        ('empty (insert "No earlier turns in the session history.\n\n"))
        (_
         (when (stringp state)
           (insert (propertize (omacs-transcript--one-line state) 'face 'warning) "\n"))
         (insert (omacs-transcript-button
                  (if (eq state 'ready) "[Load earlier archived turns]" "[Load full history]")
                  (lambda (_) (omacs-transcript--load-archive element)))
                 "\n\n")))))
  (omacs-markdown-insert (or (omacs-get (omacs-element-data element) "summary") "")))

(defun omacs-transcript--message-element (id role turn data)
  "Create element ID for the non-assistant message of ROLE, TURN and DATA."
  (when (omacs-transcript--visible-message-p data)
    (pcase role
      ("user"
       (make-omacs-element :id id :kind 'user :turn turn :data data
                           :prefix (propertize "▌ " 'face 'omacs-transcript-user-bar)
                           :plist (list :paragraph t)
                           :body #'omacs-transcript--user-body
                           :actions (list :copy #'omacs-transcript--copy-content)))
      ("fileMention"
       (make-omacs-element :id id :kind 'mention :turn turn :data data
                           :prefix (propertize "▌ " 'face 'omacs-transcript-user-bar)
                           :body #'omacs-transcript--mention-body))
      ((or "custom" "hookMessage")
       (make-omacs-element :id id :kind 'custom :turn turn :data data :folded t
                           :summary (lambda (element)
                                      (omacs-transcript--card-title
                                       (or (omacs-get (omacs-element-data element) "customType")
                                                   "Extension message")))
                           :body (lambda (element)
                                   (omacs-transcript--insert-content
                                    (omacs-get (omacs-element-data element) "content")
                                    #'omacs-markdown-insert))
                           :actions (list :copy #'omacs-transcript--copy-content)))
      ((or "compactionSummary" "branchSummary")
       (make-omacs-element :id id :kind 'summary :turn turn :data data :folded t
                           :summary (lambda (_)
                                      (omacs-transcript--card-title
                                       (if (equal role "compactionSummary")
                                                   "Compaction summary" "Branch summary")))
                           :plist (when (and (equal role "compactionSummary")
                                             (eq omacs-buffer-kind 'transcript)
                                             omacs-buffer-session
                                             (not omacs-transcript--drawing-archive))
                                    (list :archive (omacs-transcript--make-archive)))
                           :body #'omacs-transcript--summary-body
                           :actions (list :copy (lambda (element)
                                                   (kill-new (omacs-get (omacs-element-data element)
                                                                        "summary"))))))
      ("bashExecution"
       (omacs-transcript--shell-element id turn (or (omacs-get data "command") "") nil data)))))

(defun omacs-transcript--block-kind (data)
  "Return the visible kind of assistant block DATA."
  (pcase (omacs-get data "type")
    ("text" 'assistant)
    ("thinking" (if (omacs-get data "narration") 'assistant 'thinking))
    ("redactedThinking" 'thinking)
    ("image" 'image)
    ("toolCall" 'tool)))

(defun omacs-transcript--block-text (data)
  "Return the visible text of an assistant text or thinking block DATA."
  (or (omacs-get data "text") (omacs-get data "thinking")
      (and (equal (omacs-get data "type") "redactedThinking") "[Redacted thinking]")
      ""))

(defun omacs-transcript--block-lines (block)
  "Return the number of non-padding lines in BLOCK."
  (+ (omacs-transcript--block-newlines block)
     (if (or (zerop (omacs-transcript--block-length block))
             (omacs-transcript--block-trailing-newline block)) 0 1)))

(defun omacs-transcript--thinking-title (element)
  "Return the folded-line title of thinking ELEMENT."
  (let ((lines (omacs-transcript--block-lines (omacs-element-data element))))
    (propertize (format "Thinking · %d %s" lines (if (= 1 lines) "line" "lines"))
                'face 'omacs-transcript-muted)))

(defun omacs-transcript--copy-block (element)
  "Copy the raw source of assistant ELEMENT."
  (let ((block (omacs-element-data element)))
    (kill-new (or (omacs-transcript--block-source block)
                  (apply #'concat (reverse (omacs-transcript--block-chunks block)))))))

(defun omacs-transcript--draw-block-body (element)
  "Insert the authoritative body of transcript ELEMENT when present."
  (let* ((block (omacs-element-data element))
         (text (omacs-transcript--block-body-source block)))
    (when (eq (omacs-element-kind element) 'assistant)
      (setf (omacs-transcript--block-markdown block) (omacs-markdown-make-state)))
    (when text
      (let ((start (point)))
        (insert text)
        (omacs-transcript--decorate-lines element start (point))))))

(defun omacs-transcript--make-text-element (id turn kind)
  "Create the rendering element for a text or thinking block ID, TURN and KIND."
  (let ((block (omacs-transcript--make-block)))
    (make-omacs-element
     :id id :kind kind :turn turn :data block
     :body #'omacs-transcript--draw-block-body
     :summary (and (eq kind 'thinking) #'omacs-transcript--thinking-title)
     :folded (and (eq kind 'thinking) (not omacs-show-thinking))
     :prefix (and (eq kind 'assistant) "  ")
     :plist (and (eq kind 'assistant) (list :paragraph t))
     :decorate (when (eq kind 'assistant)
                 (lambda (beg end)
                   (omacs-markdown-decorate beg end (omacs-transcript--block-markdown block))))
     :actions (list :copy #'omacs-transcript--copy-block))))

(defun omacs-transcript--set-block-size (block text &optional append)
  "Count the lines and characters in TEXT for BLOCK, optionally APPENDing."
  (let ((length (length text)))
    (setf (omacs-transcript--block-length block)
          (+ length (if append (omacs-transcript--block-length block) 0))
          (omacs-transcript--block-newlines block)
          (+ (cl-count ?\n text) (if append (omacs-transcript--block-newlines block) 0))
          (omacs-transcript--block-trailing-newline block)
          (and (> length 0) (eq ?\n (aref text (1- length)))))))

(defun omacs-transcript--block-id (message-id index)
  "Return the transcript ID of content INDEX in MESSAGE-ID."
  (format "%s/%d" message-id index))

(defun omacs-transcript--reading-key (element)
  "Return ELEMENT's stable message identity, if any."
  (unless (eq (omacs-element-kind element) 'tool)
    (plist-get (omacs-element-plist element) :reading-key)))

(defun omacs-transcript--set-reading-key (element data &optional index)
  "Remember ELEMENT's identity in wire message DATA at block INDEX.
The history API may not return the message's streaming ID."
  (when (and element (not (eq (omacs-element-kind element) 'tool)))
    (when-let* ((timestamp (omacs-get data "timestamp")))
      (setf (omacs-element-plist element)
            (plist-put (omacs-element-plist element) :reading-key
                       (list (omacs-get data "role") timestamp index))))))

;; The wire model and view meet here.  A tool's result does not get a second
;; element; its call has already established the position.
(defun omacs-transcript--add-tool (call before)
  "Draw CALL once, before BEFORE when supplied; return its element."
  (let* ((id (omacs-tool-call-id call))
         (element (gethash id omacs-transcript--tools)))
    (unless element
      (setq element (omacs-tools-element omacs-buffer-session call))
      (puthash id element omacs-transcript--tools)
      (omacs-transcript-add (current-buffer) element before)
      (omacs-transcript--track-running (omacs-element-id element)
                                       (eq (omacs-tool-call-status call) 'running)))
    element))

(defun omacs-transcript--place-card (id before)
  "Move existing card ID before BEFORE, or to the end of the elements."
  (when-let* ((node (omacs-transcript--node id)))
    (unless (= (+ (omacs-transcript--start node) (omacs-transcript--node-length node))
               (if-let* ((next (and before (omacs-transcript--node before))))
                   (omacs-transcript--start next)
                 (omacs-transcript--elements-end)))
      (let ((element (omacs-transcript--node-element node)))
        (omacs-transcript--remove id)
        (omacs-transcript--add element before)))))

(defun omacs-transcript--draw-block (message-id turn index data before calls &optional pending-image)
  "Draw block DATA for MESSAGE-ID, TURN and INDEX before BEFORE.
Look up calls by ID in CALLS, or in the session model when CALLS is nil.
Leave an image open if PENDING-IMAGE is non-nil, awaiting `message_end'."
  (let ((id (omacs-transcript--block-id message-id index)))
    (pcase (omacs-transcript--block-kind data)
      ('tool
       (when-let* ((call-id (omacs-get data "id"))
                   (call (if calls (gethash call-id calls)
                           (and omacs-buffer-session
                                (omacs-session-tool-call omacs-buffer-session call-id)))))
         (when (gethash call-id omacs-transcript--unplaced-tools)
           (remhash call-id omacs-transcript--unplaced-tools)
           (omacs-transcript--enqueue (current-buffer) #'omacs-transcript--place-card call-id before))
         (omacs-transcript--add-tool call before)))
      ('image
       (let ((element (make-omacs-element :id id :kind 'image :turn turn :data data
                                         :body (lambda (e)
                                                 (omacs-transcript-insert-image (omacs-element-data e))))))
         (omacs-transcript-add (current-buffer) element before)
         (unless pending-image (omacs-transcript-close (current-buffer) id))
         element))
      ((and kind (or 'assistant 'thinking))
       (let ((text (omacs-transcript--block-text data)))
         (unless (string-empty-p text)
           (let* ((element (omacs-transcript--make-text-element id turn kind))
                  (block (omacs-element-data element)))
             (setf (omacs-transcript--block-source block) text
                   (omacs-transcript--block-body-source block) text)
             (omacs-transcript--set-block-size block text)
             (omacs-transcript-add (current-buffer) element before)
             (omacs-transcript-close (current-buffer) id)
             element)))))))

(defun omacs-transcript--lookup-tool (id calls)
  "Return the tool ID in CALLS, or in the live session when CALLS is nil."
  (if calls
      (gethash id calls)
    (and omacs-buffer-session (omacs-session-tool-call omacs-buffer-session id))))

(defun omacs-transcript--draw-message (message before calls)
  "Draw MESSAGE before BEFORE using the tool index CALLS.
Return the first element ID drawn for MESSAGE, if any."
  (let* ((wire-id (omacs-message-id message))
         (id (or wire-id (omacs-transcript--id 'message)))
         (data (omacs-message-data message))
         (role (omacs-message-role message))
         (turn (unless omacs-transcript--drawing-archive (omacs-message-turn message))))
    (when wire-id (puthash wire-id t omacs-transcript--finished))
    (when (omacs-transcript--visible-message-p data)
      (pcase role
        ("assistant"
         (let ((index 0)
               first)
           (seq-doseq (block (omacs-get data "content"))
             (let ((element (omacs-transcript--draw-block id turn index block before calls)))
               (omacs-transcript--set-reading-key element data index)
               (when (and element (not first))
                 (setq first (omacs-element-id element))))
             (cl-incf index))
           first))
        ("toolResult" (omacs-transcript--draw-tool-result data before calls))
        (_
         (if (omacs-transcript--irc-key data)
             (omacs-transcript--draw-irc data id turn before)
           (when-let* ((element (omacs-transcript--message-element id role turn data)))
             (omacs-transcript--set-reading-key element data)
             (omacs-transcript-add (current-buffer) element before)
             (unless (plist-get (omacs-element-plist element) :archive)
               (omacs-transcript-close (current-buffer) id))
             id)))))))

(defun omacs-transcript--draw-tool-result (data before calls)
  "Draw tool result DATA before BEFORE using CALLS, or update its earlier card."
  (when-let* ((id (omacs-get data "toolCallId"))
              (call (omacs-transcript--lookup-tool id calls)))
    (if-let* ((element (gethash id omacs-transcript--tools)))
        (let ((earlier (omacs-element-data element)))
          ;; Tool arguments and result can land in different history pages.
          (when (and (not (omacs-tool-call-result earlier)) (omacs-tool-call-result call))
            (setf (omacs-tool-call-result earlier) (omacs-tool-call-result call)
                  (omacs-tool-call-is-error earlier) (omacs-tool-call-is-error call)
                  (omacs-tool-call-status earlier) (omacs-tool-call-status call))
            (omacs-transcript--sync-tool element earlier)))
      (omacs-element-id (omacs-transcript--add-tool call before)))))

(defun omacs-transcript--tool-result-model (message block result agent running)
  "Create a tool model from MESSAGE, BLOCK and RESULT for AGENT.
When RUNNING is non-nil, calls without results may still be running."
  (let* ((data (and result (omacs-message-data result)))
         (is-error (omacs-get data "isError"))
         (call (make-omacs-tool-call
                :id (or (omacs-get block "id") (omacs-get data "toolCallId"))
                :name (or (omacs-get block "name") (omacs-get data "toolName"))
                :agent agent
                :message-id (omacs-message-id message)
                :turn (omacs-message-turn message)
                :args (omacs-get block "arguments")
                :intent (omacs-get block "arguments" "intent")
                :result data :is-error is-error)))
    (setf (omacs-tool-call-status call)
          (cond (result (omacs-session-tool-outcome call data is-error))
                (running 'running)
                (t 'unknown)))
    call))

(defun omacs-transcript--index-tools (messages tool-calls &optional agent running)
  "Index TOOL-CALLS and fill missing calls from MESSAGES for AGENT.
RUNNING is non-nil while the child's transcript is advancing."
  (let ((calls (make-hash-table :test #'equal))
        (results (make-hash-table :test #'equal)))
    (dolist (call tool-calls)
      (puthash (omacs-tool-call-id call) call calls))
    (dolist (message messages)
      (when (equal (omacs-message-role message) "toolResult")
        (when-let* ((id (omacs-get (omacs-message-data message) "toolCallId"))
                    ((not (gethash id calls))))
          (puthash id message results))))
    (dolist (message messages)
      (let ((data (omacs-message-data message)))
        (when (and (equal (omacs-message-role message) "assistant")
                   (omacs-transcript--visible-message-p data))
          (seq-doseq (block (omacs-get data "content"))
            (when-let* (((eq (omacs-transcript--block-kind block) 'tool))
                        (id (omacs-get block "id"))
                        ((not (gethash id calls))))
              (puthash id (omacs-transcript--tool-result-model
                           message block (gethash id results) agent running) calls))))))
    (maphash (lambda (id result)
               (unless (gethash id calls)
                 (puthash id (omacs-transcript--tool-result-model result nil result agent running) calls)))
             results)
    calls))

(defun omacs-transcript-draw-messages (buffer messages &optional tool-calls before-id agent running)
  "Draw finished MESSAGES in transcript BUFFER before BEFORE-ID or at its end.
MESSAGES are `omacs-message' objects in conversation order.  TOOL-CALLS
supplies authoritative tool models; otherwise tool blocks and results in
MESSAGES supply their cards.  AGENT identifies the child owning those cards;
with RUNNING non-nil, show its unresolved tool calls as running.
Return the ID of the first queued element."
  (with-current-buffer buffer
    (let ((calls (omacs-transcript--index-tools messages tool-calls agent running))
          first)
      (dolist (message messages)
        (let ((id (omacs-transcript--draw-message message before-id calls)))
          (unless first (setq first id))))
      first)))

(defun omacs-transcript-child-ended (buffer)
  "Mark unresolved running tools in the child BUFFER as outcome unknown."
  (with-current-buffer buffer
    (maphash
     (lambda (_ element)
       (let ((call (omacs-element-data element)))
         (when (eq (omacs-tool-call-status call) 'running)
           (setf (omacs-tool-call-status call) 'unknown)
           (omacs-transcript--sync-tool element call))))
     omacs-transcript--tools)))

(defun omacs-transcript--stream-before (stream index)
  "Return the ID of the first element of STREAM after block INDEX."
  (when-let* ((later (cl-find-if (lambda (entry) (> (car entry) index)) (cdr stream))))
    (omacs-element-id (cdr later))))

(defun omacs-transcript--store-stream-block (stream index element)
  "Record ELEMENT at INDEX in STREAM."
  (when element
    (setf (alist-get index (cdr stream)) element
          (cdr stream) (sort (cdr stream) (lambda (a b) (< (car a) (car b))))))
  element)

(defun omacs-transcript--start-text (id stream index kind)
  "Find or create text of KIND at INDEX in STREAM for ID."
  (or (alist-get index (cdr stream))
      (let ((element (omacs-transcript--make-text-element
                      (omacs-transcript--block-id id index) (car stream) kind)))
        (omacs-transcript-add (current-buffer) element
                              (omacs-transcript--stream-before stream index))
        (omacs-transcript--store-stream-block stream index element))))

(defun omacs-transcript--append-block (element delta)
  "Append one DELTA to assistant ELEMENT."
  (unless (string-empty-p delta)
    (let* ((block (omacs-element-data element))
           (id (omacs-element-id element)))
      (push delta (omacs-transcript--block-chunks block))
      (if (eq (omacs-element-kind element) 'thinking)
          (let ((lines (omacs-transcript--block-lines block)))
            (omacs-transcript--set-block-size block delta t)
            (unless (= lines (omacs-transcript--block-lines block))
              (omacs-transcript-refresh (current-buffer) id 'summary)))
        (cl-incf (omacs-transcript--block-length block) (length delta)))
      (omacs-transcript-append (current-buffer) id delta))))

(defun omacs-transcript--same-block-p (block text)
  "Return non-nil if TEXT equals BLOCK's assembled deltas, without copying."
  (let ((end (length text)))
    (and (= end (omacs-transcript--block-length block))
         (cl-every (lambda (part)
                     (let ((start (- end (length part))))
                       (prog1 (eq t (compare-strings part 0 nil text start end))
                         (setq end start))))
                   (omacs-transcript--block-chunks block)))))

(defun omacs-transcript--apply-source (id text replace close)
  "Set the queued text of ID to TEXT, optionally REPLACE and CLOSE it."
  (when-let* ((node (omacs-transcript--node id))
              (block (omacs-element-data (omacs-transcript--node-element node))))
    (when (or replace (omacs-transcript--node-failed node)
              (and close (or (omacs-transcript--node-decoration-failed node)
                             (not (omacs-transcript--node-materialized node)))))
      (setf (omacs-transcript--block-body-source block) text)
      (omacs-transcript--refresh id 'body))
    (when close (omacs-transcript--close id))))

(defun omacs-transcript--set-source (element text &optional close)
  "Apply complete TEXT to ELEMENT; with CLOSE, finish the stream."
  (let* ((block (omacs-element-data element))
         (id (omacs-element-id element))
         (replace (not (omacs-transcript--same-block-p block text))))
    (when close (setf (omacs-transcript--block-source block) text))
    (when (or replace close)
      (setf (omacs-transcript--block-chunks block) (unless close (list text)))
      (when replace
        (if (eq (omacs-element-kind element) 'thinking)
            (progn
              (omacs-transcript--set-block-size block text)
              (omacs-transcript-refresh (current-buffer) id 'summary))
          (setf (omacs-transcript--block-length block) (length text))))
      (omacs-transcript--enqueue (current-buffer) #'omacs-transcript--apply-source
                                 id text replace close))))

(defun omacs-transcript--forget-stream-block (element)
  "Remove a provisional ELEMENT absent from the authoritative message."
  (when (eq (omacs-element-kind element) 'tool)
    (let ((id (omacs-element-id element)))
      (maphash (lambda (key candidate)
                 (when (eq candidate element) (remhash key omacs-transcript--tools)))
               omacs-transcript--tools)
      (omacs-transcript--track-running id nil)))
  (omacs-transcript-remove (current-buffer) (omacs-element-id element)))

(defun omacs-transcript--finalize-element (id)
  "Retry a failed drawing of ID now that its authoritative message arrived."
  (when-let* ((node (omacs-transcript--node id))
              ((omacs-transcript--node-failed node)))
    (omacs-transcript--retry-node node))
  (omacs-transcript--close id))

(defun omacs-transcript--reconcile-block (id stream index data)
  "Reconcile STREAM's block at INDEX in ID against the final DATA."
  (let* ((kind (omacs-transcript--block-kind data))
         (old (alist-get index (cdr stream)))
         (before (or (and old (omacs-element-id old))
                     (omacs-transcript--stream-before stream index))))
    (cond
     ((and old (eq kind (omacs-element-kind old)) (memq kind '(assistant thinking))
           (not (string-empty-p (omacs-transcript--block-text data))))
      (omacs-transcript--set-source old (omacs-transcript--block-text data) t))
     ((and old (eq kind 'image) (eq kind (omacs-element-kind old)))
      (let ((element-id (omacs-element-id old)))
        (if (omacs-session-json-equal-p (omacs-element-data old) data)
            (omacs-transcript--enqueue (current-buffer) #'omacs-transcript--finalize-element element-id)
          (setf (omacs-element-data old) data)
          (omacs-transcript-refresh (current-buffer) element-id 'body)
          (omacs-transcript-close (current-buffer) element-id))))
     ((and old (eq old (gethash (omacs-get data "id") omacs-transcript--tools))))
     (t
      ;; Queue removal before reuse of an ID; use the next block as anchor.
      (when old
        (omacs-transcript--forget-stream-block old)
        (setq before (omacs-transcript--stream-before stream index)))
      (omacs-transcript--store-stream-block
       stream index (omacs-transcript--draw-block id (car stream) index data before nil))))))

(defun omacs-transcript--finish-stream (id stream data)
  "Finish STREAM in message ID, replacing any divergent blocks with DATA."
  (let ((content (and (omacs-transcript--visible-message-p data) (omacs-get data "content")))
        (index 0))
    (seq-doseq (block content)
      (omacs-transcript--reconcile-block id stream index block)
      (omacs-transcript--set-reading-key (alist-get index (cdr stream)) data index)
      (cl-incf index))
    (dolist (entry (cdr stream))
      (when (>= (car entry) index)
        (omacs-transcript--forget-stream-block (cdr entry))))))

(defun omacs-transcript--finished-message (message)
  "Render the session's authoritative finished MESSAGE."
  (let* ((id (omacs-message-id message))
         (live (and id (gethash id omacs-transcript--live)))
         (data (omacs-message-data message)))
    (cond
     ((consp live) (omacs-transcript--finish-stream id live data))
     ((omacs-element-p live)
      (if (omacs-transcript--visible-message-p data)
          (progn
            (omacs-transcript--set-reading-key live data)
            (if (omacs-session-json-equal-p (omacs-element-data live) data)
                (omacs-transcript--enqueue (current-buffer) #'omacs-transcript--finalize-element id)
              (setf (omacs-element-data live) data)
              (omacs-transcript-refresh (current-buffer) id 'body)
              (omacs-transcript-close (current-buffer) id)))
        (omacs-transcript-remove (current-buffer) id)))
     (t (omacs-transcript--draw-message message nil nil)))
    (when id
      (remhash id omacs-transcript--live)
      (puthash id t omacs-transcript--finished))))

(defun omacs-transcript--seed-stream (id stream content)
  "Draw the tool and image blocks of start snapshot CONTENT.
STREAM is the assistant stream of message ID.  omp takes the snapshot
late: a text or thinking block in it can already hold the block's first
deltas, which still follow.  Such a block is drawn from its own events,
or from the finished message if it never streams."
  (let ((index 0))
    (seq-doseq (block content)
      (unless (memq (omacs-transcript--block-kind block) '(assistant thinking))
        (omacs-transcript--store-stream-block
         stream index (omacs-transcript--draw-block
                       id (car stream) index block
                       (omacs-transcript--stream-before stream index) nil t)))
      (cl-incf index))))

(defun omacs-transcript--message-start (session frame)
  "Start drawing the message in FRAME from SESSION."
  (when-let* ((buffer (omacs-transcript-buffer session))
              (id (omacs-get frame "messageId"))
              (data (omacs-get frame "message"))
              ((omacs-transcript--visible-message-p data)))
    (with-current-buffer buffer
      (unless (or (gethash id omacs-transcript--finished)
                  (gethash id omacs-transcript--live))
        (let ((turn (omacs-session-turn session)))
          (pcase (omacs-get data "role")
            ("assistant"
             (let ((stream (list turn)))
               (puthash id stream omacs-transcript--live)
               (omacs-transcript--seed-stream id stream (omacs-get data "content"))))
            ("user"
             (let ((element (omacs-transcript--message-element id "user" turn data)))
               (puthash id element omacs-transcript--live)
               (omacs-transcript-add buffer element)))))))))

(defun omacs-transcript--update-block (id stream event)
  "Apply a delta EVENT to STREAM in message ID."
  (let* ((index (omacs-get event "contentIndex"))
         (type (omacs-get event "type"))
         (block (omacs-get event "block")))
    (if (equal type "start")
        (progn
          ;; A second start: the provider replays the message from its first
          ;; block, so the blocks of the first attempt are void.
          (dolist (entry (cdr stream))
            (omacs-transcript--forget-stream-block (cdr entry)))
          (setcdr stream nil)
          (omacs-transcript--seed-stream id stream (omacs-get event "message" "content")))
      (when (integerp index)
        (pcase type
          ((or "text_start" "text_delta" "text_end" "thinking_start" "thinking_delta" "thinking_end")
           (let* ((kind (or (omacs-transcript--block-kind block)
                            (if (string-prefix-p "thinking_" type) 'thinking 'assistant)))
                  (element (omacs-transcript--start-text id stream index kind)))
             (when (memq (omacs-element-kind element) '(assistant thinking))
               (when-let* ((delta (omacs-get event "delta")))
                 (omacs-transcript--append-block element delta))
               (when-let* ((content (omacs-get event "content"))
                           ((stringp content)))
                 (omacs-transcript--set-source element content)))))
          ((or "toolcall_start" "toolcall_end" "image_end")
           (unless (alist-get index (cdr stream))
             (omacs-transcript--store-stream-block
              stream index (omacs-transcript--draw-block
                            id (car stream) index (or block (omacs-get event "toolCall")
                                                      (omacs-get event "content"))
                            (omacs-transcript--stream-before stream index) nil t)))))))))

(defun omacs-transcript--message-update (session frame)
  "Draw streaming FRAME from SESSION, even if its start was not seen."
  (when-let* ((buffer (omacs-transcript-buffer session))
              (id (omacs-get frame "messageId"))
              (event (omacs-get frame "assistantMessageEvent")))
    (with-current-buffer buffer
      (unless (gethash id omacs-transcript--finished)
        (let ((stream (or (gethash id omacs-transcript--live)
                          (puthash id (list (omacs-session-turn session)) omacs-transcript--live))))
          (when (consp stream)
            (omacs-transcript--update-block id stream event)))))))

(defun omacs-transcript--summary-message-p (message)
  "Return non-nil if MESSAGE is a summary at the head of compacted history."
  (member (omacs-message-role message) '("compactionSummary" "branchSummary")))

(defun omacs-transcript--split-history (messages &optional earliest)
  "Split MESSAGES before the newest batch of turns, including EARLIEST if set."
  (let ((cut (max 1 (1+ (- (or (and messages (omacs-message-turn (car (last messages)))) 0)
                           (max 1 omacs-initial-turns)))))
        earlier)
    (when earliest (setq cut (min cut earliest)))
    (while (and messages (< (or (omacs-message-turn (car messages)) 0) cut)
                (> cut 1))
      (push (pop messages) earlier))
    (cons (nreverse earlier) messages)))

(defun omacs-transcript--entry-branch (data)
  "Walk the active branch of get_entries DATA in chronological order."
  (let ((index (make-hash-table :test #'equal))
        (id (omacs-get data "leafId"))
        branch)
    (seq-doseq (entry (omacs-get data "entries"))
      (puthash (omacs-get entry "id") entry index))
    (while id
      (let ((entry (or (gethash id index) (error "Incomplete session history"))))
        ;; Removing visited IDs also rejects cyclic paths.
        (remhash id index)
        (push entry branch)
        (setq id (omacs-get entry "parentId"))))
    branch))

(defun omacs-transcript--entry-message (entry)
  "Return ENTRY as a wire-shaped message, if it has transcript content."
  (pcase (omacs-get entry "type")
    ("message" (omacs-get entry "message"))
    ("custom_message"
     (let ((data (copy-hash-table entry)))
       (puthash "role" "custom" data)
       (remhash "timestamp" data)
       data))
    ((and type (or "compaction" "branch_summary"))
     (let ((data (copy-hash-table entry)))
       (puthash "role" (if (equal type "compaction") "compactionSummary" "branchSummary") data)
       data))))

(defun omacs-transcript--archived-prefix (response summary)
  "Project the discarded prefix of SUMMARY from get_entries RESPONSE."
  (let* ((branch (omacs-transcript--entry-branch response))
         (text (omacs-get summary "summary"))
         compaction messages (turn 0))
    (dolist (entry branch)
      (when (and (equal (omacs-get entry "type") "compaction")
                 (equal (omacs-get entry "summary") text))
        (setq compaction entry)))
    (unless compaction
      (error "Compaction not found on the active branch"))
    (let ((kept (omacs-get compaction "firstKeptEntryId"))
          (replay (omacs-get compaction "providerReplayThroughEntryId")))
      (while (and branch (not (eq (car branch) compaction))
                  (not (equal (omacs-get (car branch) "id") kept)))
        (let* ((entry (pop branch))
               (data (omacs-transcript--entry-message entry))
               (role (omacs-get data "role")))
          (when (omacs-transcript--visible-message-p data)
            (when (equal role "user") (cl-incf turn))
            (push (make-omacs-message :id (concat "archive:" (omacs-get entry "id"))
                                      :role role :turn turn :data data)
                  messages))
          (when (and (equal kept "") (equal (omacs-get entry "id") replay))
            (setq branch nil)))))
    (nreverse messages)))

(defun omacs-transcript--archive-batch (element)
  "Draw the next archived batch in front of the archive of ELEMENT."
  (let* ((archive (plist-get (omacs-element-plist element) :archive))
         (anchor (or (omacs-transcript--archive-first archive) (omacs-element-id element)))
         (split (omacs-transcript--split-history (omacs-transcript--archive-messages archive)))
         (calls (omacs-transcript--archive-calls archive))
         (omacs-transcript--drawing-archive t)
         (earlier (car split))
         first)
    (dolist (message (cdr split))
      (let ((id (omacs-transcript--draw-message message anchor calls)))
        (unless first (setq first id))))
    (setf (omacs-transcript--archive-messages archive) earlier
          (omacs-transcript--archive-first archive) (or first (omacs-transcript--archive-first archive))
          (omacs-transcript--archive-state archive) (if earlier 'ready 'done))
    (unless earlier (setf (omacs-transcript--archive-calls archive) nil))))

(defun omacs-transcript--archive-result (buffer element response &optional reason)
  "Apply get_entries RESPONSE or error REASON to ELEMENT in BUFFER."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when (and (not omacs-transcript--loading-history)
                 (not (assq #'omacs-transcript--clear omacs-transcript--queue))
                 (eq element (omacs-transcript-element buffer (omacs-element-id element))))
        (let ((archive (plist-get (omacs-element-plist element) :archive)))
          (setf (omacs-transcript--archive-state archive)
                (or reason
                    (condition-case err
                        (if-let* ((messages (omacs-transcript--archived-prefix response (omacs-element-data element))))
                            (progn
                              (setf (omacs-transcript--archive-messages archive) messages
                                    (omacs-transcript--archive-calls archive)
                                    (omacs-transcript--index-tools messages nil))
                              (omacs-transcript--archive-batch element)
                              (omacs-transcript--archive-state archive))
                          'empty)
                      (error (error-message-string err)))))
          (omacs-transcript-refresh buffer (omacs-element-id element) 'body))))))

(defun omacs-transcript--load-archive (element)
  "Fetch archived history for ELEMENT, or draw another batch already held."
  (let* ((buffer (current-buffer))
         (archive (plist-get (omacs-element-plist element) :archive))
         (state (omacs-transcript--archive-state archive))
         (id (omacs-element-id element)))
    (pcase state
      ('ready
       (omacs-transcript--archive-batch element)
       (omacs-transcript-refresh buffer id 'body))
      ((or 'loading 'done 'empty) nil)
      (_
       (setf (omacs-transcript--archive-state archive) 'loading)
       (omacs-transcript-refresh buffer id 'body)
       (condition-case err
           (omacs-session-request
            omacs-buffer-session "get_entries" nil
            :then (lambda (data _) (omacs-transcript--archive-result buffer element data))
            :else (lambda (reason _) (omacs-transcript--archive-result buffer element nil reason)))
         (error (omacs-transcript--archive-result buffer element nil (error-message-string err))))))
    (omacs-transcript-flush)))

(defun omacs-transcript--restore-irc (session messages)
  "Restore IRC observations in SESSION that are absent from its MESSAGES."
  (when-let* ((records (omacs-transcript--irc-records session)))
    (let ((persisted (make-hash-table :test #'equal)))
      (dolist (message messages)
        (when-let* ((key (omacs-transcript--irc-key (omacs-message-data message))))
          (puthash key t persisted)))
      (dolist (record (reverse records))
        (unless (gethash (omacs-transcript--irc-key record) persisted)
          (omacs-transcript--draw-irc record (omacs-transcript--id 'irc) nil nil))))))

(defun omacs-transcript--main-tools (session)
  "Return the tool calls of the main agent of SESSION."
  (cl-remove-if #'omacs-tool-call-agent (omacs-session-tool-calls session)))

(defun omacs-transcript--load-earlier (_button)
  "Prepend another batch of turns from the current transcript's history."
  (pcase-let* ((`(,earlier . ,batch) (omacs-transcript--split-history omacs-transcript--earlier))
               (first (omacs-transcript-draw-messages
                       (current-buffer) batch (omacs-transcript--main-tools omacs-buffer-session)
                       omacs-transcript--first-drawn)))
    (when first (setq omacs-transcript--first-drawn first))
    (setq omacs-transcript--earlier earlier
          omacs-transcript--earliest-turn (and (car batch) (omacs-message-turn (car batch))))
    (unless earlier (omacs-transcript-remove (current-buffer) "load-earlier"))
    (omacs-transcript-flush)))

(defun omacs-transcript--restore-tool (call)
  "Draw detached CALL, seeding its stream index if its message is unfinished."
  (let* ((id (omacs-tool-call-message-id call))
         (index (plist-get (omacs-tool-call-plist call) :content-index)))
    (if (and id (not (gethash id omacs-transcript--finished)))
        (if (integerp index)
            (let ((stream (or (gethash id omacs-transcript--live)
                              (puthash id (list (omacs-tool-call-turn call)) omacs-transcript--live))))
              (omacs-transcript--store-stream-block
               stream index (omacs-transcript--add-tool call (omacs-transcript--stream-before stream index))))
          (puthash (omacs-tool-call-id call) t omacs-transcript--unplaced-tools)
          (omacs-transcript--add-tool call nil))
      (omacs-transcript--add-tool call nil))))

(defun omacs-transcript--draw-history (session)
  "Draw the visible history of SESSION in its current transcript."
  (let* ((buffer (current-buffer))
         (messages (omacs-session-messages session))
         (tools (omacs-transcript--main-tools session))
         (session-id (omacs-session-id session))
         (earliest (and (equal session-id omacs-transcript--history-session-id)
                        omacs-transcript--earliest-turn))
         summary)
    (while (and messages (not (omacs-transcript--visible-message-p (omacs-message-data (car messages)))))
      (when-let* ((id (omacs-message-id (pop messages))))
        (puthash id t omacs-transcript--finished)))
    (when (and messages (omacs-transcript--summary-message-p (car messages)))
      (setq summary (list (pop messages))))
    (pcase-let ((`(,earlier . ,batch) (omacs-transcript--split-history messages earliest)))
      (setq omacs-transcript--earlier earlier
            omacs-transcript--history-session-id session-id
            omacs-transcript--earliest-turn (and (car batch) (omacs-message-turn (car batch))))
      (when summary (omacs-transcript-draw-messages buffer summary tools))
      (when earlier
        (omacs-transcript-add
         buffer (make-omacs-element :id "load-earlier" :kind 'history
                                    :body (lambda (_)
                                            (insert (omacs-transcript-button
                                                     "[Load earlier turns]" #'omacs-transcript--load-earlier)))))
        (omacs-transcript-close buffer "load-earlier")
        (dolist (message earlier)
          (when-let* ((id (omacs-message-id message)))
            (puthash id t omacs-transcript--finished))))
      (setq omacs-transcript--first-drawn (omacs-transcript-draw-messages buffer batch tools))
      (let ((first-turn (or (and earlier (omacs-message-turn (car batch))) 0)))
        (dolist (call tools)
          (when (and (>= (or (omacs-tool-call-turn call) 0) first-turn)
                     (not (gethash (omacs-tool-call-id call) omacs-transcript--tools)))
            (omacs-transcript--restore-tool call)))))
    (omacs-transcript--restore-irc session (omacs-session-messages session))))

(defun omacs-transcript--stop-clock ()
  "Cancel the current transcript's elapsed-time clock."
  (when omacs-transcript--clock
    (cancel-timer omacs-transcript--clock)
    (setq omacs-transcript--clock nil)))

(defun omacs-transcript--active-p (session)
  "Return non-nil if SESSION has an activity whose duration is shown."
  (memq (omacs-session-activity session) '(starting working waiting compacting retrying)))

(defun omacs-transcript--clock-needed-p ()
  "Return non-nil while this transcript is visible and showing elapsed time."
  (and omacs-buffer-session
       (get-buffer-window (current-buffer) 'visible)
       (or (omacs-transcript--active-p omacs-buffer-session)
           (> (hash-table-count omacs-transcript--running) 0))))

(defun omacs-transcript--tick (buffer)
  "Update the elapsed-time parts of BUFFER's freshly visible view."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (if (not (omacs-transcript--clock-needed-p))
          (omacs-transcript--stop-clock)
        (force-mode-line-update)
        (maphash (lambda (id _)
                   (omacs-transcript--enqueue buffer #'omacs-transcript--refresh id 'summary t))
                 omacs-transcript--running)))))

(defun omacs-transcript--sync-clock ()
  "Match this transcript's elapsed-time clock to its visibility and activity."
  (if (omacs-transcript--clock-needed-p)
      (unless omacs-transcript--clock
        (omacs-transcript--tick (current-buffer))
        (setq omacs-transcript--clock (run-at-time 1 1 #'omacs-transcript--tick (current-buffer))))
    (omacs-transcript--stop-clock)))

(defun omacs-transcript--refit ()
  "Refit the current transcript's rows and images."
  (omacs-transcript--refit-rows)
  (omacs-transcript--refit-images))

(defun omacs-transcript--refit-after-drag (buffer)
  "Run the pending refit in BUFFER if it is still live."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (setq omacs-transcript--refit-timer nil)
      (omacs-transcript--refit))))

(defun omacs-transcript--visibility (frame)
  "Refit rows and images in FRAME and update clocks for shown transcripts.
During a window-edge drag, refit only after the edge rests for
`omacs-transcript--refit-delay' seconds.  A refit visits every row and
image, and an image at a new size is decoded again."
  (dolist (buffer (delete-dups (mapcar #'window-buffer (window-list frame 'nomini))))
    (with-current-buffer buffer
      (when (derived-mode-p 'omacs-transcript-mode)
        (omacs-transcript--cancel-refit)
        (if (eq track-mouse 'dragging)
            (setq omacs-transcript--refit-timer
                  (run-with-timer omacs-transcript--refit-delay nil
                                  #'omacs-transcript--refit-after-drag buffer))
          (omacs-transcript--refit)))))
  (dolist (buffer omacs-transcript--views)
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (omacs-transcript--sync-clock)))))

(defun omacs-transcript--track-running (id running)
  "Register element ID with the shared elapsed clock if RUNNING."
  (unless (eq (gethash id omacs-transcript--running) running)
    (if running
        (puthash id t omacs-transcript--running)
      (remhash id omacs-transcript--running))
    (omacs-transcript--sync-clock)))

(defun omacs-transcript--todo-segment (session)
  "Return a done/total segment for SESSION's todo tasks, if any."
  (let ((done 0) (total 0))
    (seq-doseq (phase (omacs-session-todo-phases session))
      (seq-doseq (task (omacs-get phase "tasks"))
        (cl-incf total)
        (when (equal (omacs-get task "status") "completed")
          (cl-incf done))))
    (when (> total 0) (format "todo %d/%d" done total))))

(defun omacs-transcript--header-join (segments)
  "Join nonempty header SEGMENTS in reading order."
  (string-join (delq nil segments) " · "))

(defun omacs-transcript--usage-limit-label (session)
  "Return the current provider usage-limit stage of SESSION."
  (pcase (omacs-get (omacs-session-usage-limit session) "stage")
    ("low_priority" "Limit: low priority")
    ("wrap_up" "Limit: wrap-up")))

(defvar-local omacs-transcript--branch nil
  "Cached (TIME DIRECTORY . BRANCH) for the header.")

(defun omacs-transcript--read-branch (directory)
  "Return the Git branch of DIRECTORY, a short hash when detached, or nil."
  (when-let* (((not (file-remote-p directory)))
              (top (locate-dominating-file directory ".git"))
              (dot (expand-file-name ".git" top))
              (git (if (file-directory-p dot)
                       dot
                     (with-temp-buffer
                       (insert-file-contents dot)
                       (when (looking-at "gitdir: *\\(.+\\)$")
                         (expand-file-name (match-string 1) top)))))
              (head (expand-file-name "HEAD" git))
              ((file-readable-p head)))
    (with-temp-buffer
      (insert-file-contents head)
      (cond
       ((looking-at "ref: refs/heads/\\(.+\\)$") (match-string 1))
       ((looking-at "[0-9a-f]\\{7\\}") (match-string 0))))))

(defun omacs-transcript--branch (directory)
  "Return the Git branch of DIRECTORY, read at most every two seconds."
  (let ((cached omacs-transcript--branch))
    (if (and cached
             (equal (cadr cached) directory)
             (< (- (float-time) (car cached)) 2))
        (cddr cached)
      (let ((branch (ignore-errors (omacs-transcript--read-branch directory))))
        (setq omacs-transcript--branch (cons (float-time) (cons directory branch)))
        branch))))

(defun omacs-transcript--place (session)
  "Return SESSION's working directory and Git branch for the header."
  (when-let* ((directory (omacs-session-cwd session)))
    (let ((branch (omacs-transcript--branch directory)))
      (concat (directory-file-name (abbreviate-file-name directory))
              (and branch (format " (%s)" branch))))))

(defun omacs-transcript--header ()
  "Return the unescaped header of the current transcript."
  (when-let* ((session omacs-buffer-session))
    (let* ((window (if (eq (window-buffer) (current-buffer))
                       (selected-window)
                     (get-buffer-window (current-buffer) t)))
           (width (if window (max 1 (1- (omacs-transcript--window-width window))) most-positive-fixnum))
           (stats (omacs-session-stats session))
           (model (omacs-session-model session))
           (model (or (omacs-get model "id") (omacs-get model "name")))
           (thinking (omacs-session-thinking session))
           (model (and model
                       (concat (omacs-transcript--one-line model)
                               (and thinking
                                    (concat ":" (omacs-transcript--one-line thinking))))))
           (context (omacs-get stats "contextUsage" "percent"))
           (place (omacs-transcript--place session))
           (usage (list (and (numberp context) (format "ctx %.0f%%" context))))
           (activity (omacs-session-activity session))
           (since (omacs-session-activity-since session))
           (elapsed (when (and since (omacs-transcript--active-p session))
                      (concat " " (omacs-transcript--elapsed since))))
           (activity-label (concat "● " (if (eq activity 'waiting)
                                             "waiting for background work"
                                           (symbol-name activity))
                                   elapsed))
           (queue (+ (length (omacs-session-queue-steering session))
                     (length (omacs-session-queue-follow-up session))))
           (requests (length (omacs-dialog-requests session)))
           (limit (omacs-transcript--usage-limit-label session))
           (status (list (and (omacs-session-out-of-sync session) "out of sync · g to retry")
                         limit (and (> queue 0) (format "%d queued" queue))
                         (and (> requests 0) (format "⚠ %d %s" requests
                                                     (if (= requests 1) "request" "requests")))
                         (and (omacs-transcript-new-output-p window) "↓ new")))
           (name (omacs-session-name session))
           (identity (omacs-transcript--header-join
                      (mapcar #'omacs-transcript--one-line
                              (delq nil (list (omacs-session-label session)
                                              (and name
                                                   (truncate-string-to-width
                                                    (omacs-transcript--one-line name)
                                                    30 nil nil "…")))))))
           (core (omacs-transcript--header-join (append usage (list activity-label) status)))
           (available (- width (string-width core) 3))
           (stalled (omacs-session-stalled session))
           optional head extra priority)
      (when (and (eq activity 'waiting) (< available 12))
        (setq activity-label (concat "● waiting" elapsed)
              core (omacs-transcript--header-join (append usage (list activity-label) status))
              available (- width (string-width core) 3)))
      (when (and limit (< available 0))
        (setq usage nil
              core (omacs-transcript--header-join (cons activity-label status))
              available (- width (string-width core) 3)))
      (run-hook-wrapped
       'omacs-transcript-header-functions
       (lambda (function)
         (let ((text (funcall function session)))
           (when (and text (not (string-empty-p text)))
             (if (get-text-property 0 'omacs-header-priority text)
                 (push (omacs-transcript--one-line text) priority)
               (push text extra))))
         nil))
      (dolist (text (nreverse priority))
        (when (> available 3)
          (let* ((room (min 45 (max 22 (- available 15)) (- available 3)))
                 (segment (truncate-string-to-width text room nil nil "…")))
            (setq status (append status (list segment)))
            (cl-decf available (+ 3 (string-width segment))))))
      ;; Session identity gets first claim on the space left by live status.
      ;; Model:effort and the directory are admitted only if they won't displace it.
      (let ((reserve (min (string-width identity) 15)))
        (dolist (segment (list model place))
          (when (and segment (<= (+ reserve 3 (string-width segment)) available))
            (cl-decf available (+ 3 (string-width segment)))
            (push segment optional))))
      (setq identity (when (> available 0)
                       (truncate-string-to-width identity available nil nil "…"))
            head (omacs-transcript--header-join
                  (append (list identity (and (memq place optional) place)
                                (and (memq model optional) model))
                          usage (list activity-label) status)))
      (setq extra (omacs-transcript--header-join
                   (mapcar #'omacs-transcript--one-line
                           (delq nil (nconc (list (omacs-transcript--todo-segment session)
                                                 (and stalled (format "omp has not answered %s" stalled)))
                                           (nreverse extra))))))
      (let ((room (- width (string-width head) 3)))
        (concat " " head
                (when (and (> room 0) (not (string-empty-p extra)))
                  (concat " · " (truncate-string-to-width extra room nil nil "…"))))))))

(defun omacs-transcript--header-format ()
  "Return the header with percents quoted for Emacs's mode-line formatter."
  (when-let* ((header (omacs-transcript--header)))
    (replace-regexp-in-string "%" "%%" header t t)))

(defun omacs-transcript--error-text (text error)
  "Return TEXT with provider failure fields from ERROR."
  (if (not (hash-table-p error))
      text
    (let* ((provider (omacs-get error "provider"))
           (model (omacs-get error "model"))
           (http (omacs-get error "httpStatus"))
           (retryable (gethash "retryable" error 'missing))
           (fields (delq nil (list (and (or provider model)
                                        (string-join (delq nil (list provider model)) "/"))
                                   (and http (format "HTTP %s" http))
                                   (unless (eq retryable 'missing)
                                     (if retryable "retryable" "not retryable"))
                                   (omacs-get error "code")))))
      (if fields (format "%s [%s]" text (string-join fields " · ")) text))))

(defun omacs-transcript--retry-button (session restart)
  "Draw a start or RESTART button for stopped SESSION."
  (omacs-transcript-button
   (if restart "[Restart omp]" "[Start omp]")
   (lambda (_)
     (when (and (eq (omacs-session-activity session) 'stopped)
                (eq restart (not (null (omacs-session-file session)))))
       (omacs-restart-session session)))))

(defun omacs-transcript--add-notice (session data)
  "Draw notice DATA from SESSION, including stderr if omp exited."
  (when-let* ((text (plist-get data :text)))
    (let* ((source (plist-get data :source))
           (exit (eq source 'exit))
           (id (omacs-transcript--id 'notice))
           (text (if (equal source "prompt_result")
                     (prog1 (omacs-transcript--error-text text omacs-transcript--prompt-error)
                       (setq omacs-transcript--prompt-error nil))
                   text))
           (split (and exit (string-search "\n" text)))
           (headline (if split (substring text 0 split) text))
           (stderr (and split (string-trim (substring text (1+ split)))))
           (restart (not (null (omacs-session-file session)))))
      (omacs-transcript-add
       (current-buffer)
       (make-omacs-element
        :id id :kind 'notice :turn (omacs-session-turn session) :prefix "  "
        :body (lambda (_)
                (insert (omacs-transcript-align-row
                         (propertize (omacs-transcript--one-line headline) 'face 'omacs-transcript-muted)
                         (if exit (omacs-transcript--retry-button session restart) "")
                         2))
                (unless (string-empty-p (or stderr ""))
                  (dolist (line (split-string stderr "\n"))
                    (insert "\n"
                            (propertize (omacs-transcript--one-line line)
                                        'face 'omacs-transcript-muted)))))
        :actions (list :copy (lambda (_) (kill-new text)))))
      (omacs-transcript-close (current-buffer) id))))

(defun omacs-transcript--sync-tool (element call)
  "Update ELEMENT's render and clock from CALL."
  (let ((id (omacs-element-id element))
        (part (omacs-tools-sync-element element call)))
    (when part (omacs-transcript-refresh (current-buffer) id (unless (eq part 'all) part)))
    (omacs-transcript--track-running id (eq (omacs-tool-call-status call) 'running))))

(defun omacs-transcript--tool-change (call)
  "Refresh or add the main transcript card for CALL."
  (unless (omacs-tool-call-agent call)
    (if-let* ((element (gethash (omacs-tool-call-id call) omacs-transcript--tools)))
        (omacs-transcript--sync-tool element call)
      ;; Message-owned calls are inserted by their blocks at the right index.
      (unless (omacs-tool-call-message-id call)
        (omacs-transcript--add-tool call nil)))))

(defun omacs-transcript-reset-view (buffer &optional preserve-position)
  "Reset the drawing and model indexes of BUFFER before a full redraw.
With PRESERVE-POSITION non-nil, restore reader positions on redraw completion."
  (with-current-buffer buffer
    (omacs-transcript--enqueue buffer #'omacs-transcript--clear preserve-position)
    (dolist (table (list omacs-transcript--live omacs-transcript--finished
                         omacs-transcript--tools omacs-transcript--unplaced-tools
                         omacs-transcript--running omacs-transcript--irc-seen))
      (clrhash table))
    (setq omacs-transcript--earlier nil
          omacs-transcript--first-drawn nil
          omacs-transcript--commands nil
          omacs-transcript--prompt-error nil)))

(defun omacs-transcript--finish-open ()
  "Close partial messages without discarding their received text."
  (maphash
   (lambda (id live)
     (if (omacs-element-p live)
         (omacs-transcript-close (current-buffer) id)
       (dolist (entry (cdr live))
         (let ((element (cdr entry)))
           (pcase (omacs-element-kind element)
             ((or 'assistant 'thinking)
              (omacs-transcript--set-source
               element (apply #'concat (reverse (omacs-transcript--block-chunks
                                                 (omacs-element-data element))))
               t))
             ('image (omacs-transcript-close (current-buffer) (omacs-element-id element))))))))
   omacs-transcript--live)
  (clrhash omacs-transcript--live))

(defun omacs-transcript--change (session what data)
  "Handle the model notification WHAT with DATA from SESSION."
  (when (and (eq what 'notice) (eq (plist-get data :source) 'exit))
    (omacs-session-put session :transcript-exit-notice data))
  (when (and (eq what 'activity) (eq (omacs-session-activity session) 'starting))
    (omacs-session-put session :transcript-exit-notice nil))
  (when (eq what 'resync)
    (omacs-session-put session :transcript-sync-phase data))
  (when (eq what 'exit)
    (omacs-session-put session :transcript-sync-phase nil))
  (when-let* ((buffer (omacs-transcript-buffer session)))
    (with-current-buffer buffer
      (pcase what
        ('resync
         (pcase data
           ('start
            (setq omacs-transcript--loading-history t)
            (omacs-transcript-reset-view buffer t))
           ('history
            (setq omacs-transcript--loading-history nil
                  default-directory (omacs-session-cwd session))
            (omacs-transcript--draw-history session)
            (omacs-transcript-finish-redraw buffer))
           ('end
            (force-mode-line-update)
            (omacs-session-notify session 'transcript buffer))
           ('failed (force-mode-line-update))))
        ('message
         (unless omacs-transcript--loading-history
           (omacs-transcript--finished-message data)))
        ('tool-call
         (unless omacs-transcript--loading-history
           (omacs-transcript--tool-change data)))
        ('ticket (omacs-transcript--ticket-change data))
        ('notice
         (when (and omacs-transcript--loading-history (eq (plist-get data :source) 'exit))
           (setq omacs-transcript--loading-history nil)
           (omacs-transcript--draw-history session)
           (omacs-transcript-finish-redraw buffer)
           (omacs-session-notify session 'transcript buffer))
         (omacs-transcript--add-notice session data))
        ('exit (omacs-transcript--finish-open))
        ('identity
         (setq default-directory (omacs-session-cwd session))
         (force-mode-line-update))
        ('activity
         (omacs-transcript--sync-clock)
         (force-mode-line-update))
        ((or 'stalled 'model 'stats 'queue 'todos 'dialog 'ledger 'usage-limit)
         (force-mode-line-update))))))

(defun omacs-transcript--confirm-kill ()
  "Offer to stop omp when the user kills its transcript."
  (when (and (not noninteractive) (omacs-session-live-p omacs-buffer-session)
             (y-or-n-p (format "Stop omp for %s too? "
                               (omacs-session-label omacs-buffer-session))))
    (omacs-kill-session omacs-buffer-session))
  t)

(defun omacs-transcript--release-view ()
  "Detach the current transcript from its session and stop its clock."
  (omacs-transcript--stop-clock)
  (setq omacs-transcript--views (delq (current-buffer) omacs-transcript--views))
  (when (and omacs-buffer-session
             (eq (current-buffer) (omacs-session-transcript-buffer omacs-buffer-session)))
    (setf (omacs-session-transcript-buffer omacs-buffer-session) nil)))

(defun omacs-transcript-buffer (session &optional create)
  "Return SESSION's transcript buffer, creating it when CREATE is non-nil."
  (let ((buffer (omacs-session-transcript-buffer session)))
    (cond
     ((buffer-live-p buffer) buffer)
     (create
      (let ((recreate (omacs-session-get session :transcript-created))
            (phase (omacs-session-get session :transcript-sync-phase)))
        (setq buffer (generate-new-buffer (omacs-session-buffer-name session 'transcript)))
        (setf (omacs-session-transcript-buffer session) buffer)
        (omacs-session-put session :transcript-created t)
        (with-current-buffer buffer
          (omacs-transcript-mode)
          (setq-local omacs-buffer-session session
                      default-directory (omacs-session-cwd session)
                      header-line-format '(:eval (omacs-transcript--header-format))
                      omacs-transcript--loading-history (eq phase 'start))
          (push buffer omacs-transcript--views)
          (add-hook 'kill-buffer-query-functions #'omacs-transcript--confirm-kill nil t)
          (add-hook 'kill-buffer-hook #'omacs-transcript--release-view nil t)
          (add-hook 'change-major-mode-hook #'omacs-transcript--release-view nil t)
          (unless omacs-transcript--loading-history
            (omacs-transcript--draw-history session)
            (when-let* (((eq (omacs-session-activity session) 'stopped))
                        (notice (omacs-session-get session :transcript-exit-notice)))
              (omacs-transcript--add-notice session notice))))
        (omacs-session-notify session 'transcript buffer)
        (when (and recreate (memq phase '(nil end)) (omacs-session-live-p session)
                   (omacs-session-startup-ready session))
          (omacs-session-resync session 'transcript-recreated))
        buffer)))))

(defun omacs-transcript--require-session ()
  "Return the current session or signal an actionable error."
  (or (omacs-session-for-buffer) (user-error "No omacs session here")))

(defun omacs-refresh ()
  "Resynchronize the project's transcript from omp."
  (interactive)
  (let ((session (omacs-transcript--require-session)))
    (unless (omacs-session-live-p session) (user-error "Omp is stopped"))
    (omacs-session-resync session 'refresh)))

(defun omacs-transcript--hide ()
  "Hide the conversation without stopping it."
  (interactive)
  (omacs-hide-conversation (omacs-transcript--require-session)))

(defun omacs-transcript--fold-thinking (folded)
  "Make every thinking block drawn in the current buffer FOLDED or open."
  (dolist (node omacs-transcript--cards)
    (let ((element (omacs-transcript--node-element node)))
      (when (eq (omacs-element-kind element) 'thinking)
        (omacs-transcript--apply-operation
         #'omacs-transcript--fold-card (list (omacs-element-id element) folded))))))

(defun omacs-toggle-thinking ()
  "Show the thinking blocks, or hide them when they are shown.
The switch is `omacs-show-thinking'.  One call always flips it, whatever
single blocks were opened or folded by hand.  It covers every conversation
and every sub-agent transcript: the blocks already drawn, a block that is
still streaming, and the blocks that arrive later.  It works from any
buffer."
  (interactive)
  (setq omacs-show-thinking (not omacs-show-thinking))
  (dolist (buffer (buffer-list))
    (when (with-current-buffer buffer (derived-mode-p 'omacs-transcript-mode))
      ;; Queued after the blocks that are waiting to be drawn, so that none
      ;; of them keeps the state it was created in.
      (omacs-transcript--enqueue buffer #'omacs-transcript--fold-thinking
                                 (not omacs-show-thinking))
      (omacs-transcript-flush buffer)))
  (message "Thinking blocks %s" (if omacs-show-thinking "shown" "hidden")))

(defun omacs-transcript--command-body (element)
  "Draw the accumulated ANSI output of slash command ELEMENT."
  (let* ((text (apply #'concat (reverse (cdr (omacs-element-data element)))))
         (start (point)))
    (insert (omacs-transcript--ansi text))
    (omacs-markdown-decorate start (point) (omacs-markdown-make-state))
    (omacs-transcript--buttonize-paths start (point))))

(defun omacs-transcript--buttonize-paths (start end)
  "Add buttons for bare local paths in command output from START to END."
  (save-excursion
    (goto-char start)
    (while (re-search-forward "\\(?:^\\|[ \t[(<\"'`]\\)\\(\\(?:~/\\|/\\)[^] \t\r\n)>\"'`]+\\)" end t)
      (let* ((beg (match-beginning 1))
             (finish (match-end 1))
             (path (string-trim-right (match-string-no-properties 1) "[.,;:!?]+"))
             (file (unless (button-at beg)
                     (omacs-markdown-project-file path default-directory))))
        (when file
          (make-text-button beg (+ beg (length path)) :type 'omacs-transcript-button
                            'action #'omacs-transcript--visit-chip 'omacs-file file))
        (goto-char finish)))))

(defun omacs-transcript--command-element (text turn)
  "Create an unfolded slash-command card with TEXT and TURN."
  (make-omacs-element
   :id (omacs-transcript--id 'command) :kind 'command :turn turn :data (list text)
   :summary (lambda (element)
              (omacs-transcript--card-title (car (omacs-element-data element))))
   :body #'omacs-transcript--command-body
   :actions (list :copy
                  (lambda (element)
                    (kill-new (substring-no-properties
                               (omacs-transcript--ansi
                                (apply #'concat (reverse (cdr (omacs-element-data element)))))))))))

(defun omacs-transcript-note-command (session text)
  "Record the slash command TEXT sent by SESSION's composer."
  (with-current-buffer (omacs-transcript-buffer session t)
    (let ((element (omacs-transcript--command-element text (omacs-session-turn session))))
      (setq omacs-transcript--commands (nconc omacs-transcript--commands (list element)))
      (omacs-transcript-add (current-buffer) element))))

(defun omacs-transcript--ticket-change (ticket)
  "Release a command card when omp responds to TICKET."
  (when (eq (omacs-ticket-state ticket) 'errored)
    (setq omacs-transcript--prompt-error (omacs-ticket-error ticket)))
  (when (memq (omacs-ticket-state ticket) '(local failed aborted errored completed))
    (when-let* ((element (cl-find (omacs-ticket-text ticket) omacs-transcript--commands
                                  :key (lambda (entry) (car (omacs-element-data entry)))
                                  :test #'equal)))
      (setq omacs-transcript--commands (delq element omacs-transcript--commands))
      (omacs-transcript-close (current-buffer) (omacs-element-id element)))))

(defun omacs-transcript--command-output (session frame)
  "Place the output FRAME under SESSION's outstanding slash command."
  (when-let* ((buffer (omacs-transcript-buffer session))
              (text (omacs-get frame "text")))
    (with-current-buffer buffer
      (let ((element (or (car omacs-transcript--commands)
                         (let ((entry (omacs-transcript--command-element "Command output"
                                                                        (omacs-session-turn session))))
                           (omacs-transcript-add buffer entry)
                           entry))))
        (push text (cdr (omacs-element-data element)))
        (let ((id (omacs-element-id element)))
          (omacs-transcript-refresh buffer id 'body)
          (unless omacs-transcript--commands (omacs-transcript-close buffer id)))))))

(defun omacs-transcript-shell-begin (session key command)
  "Draw running shell COMMAND identified by KEY in SESSION."
  (with-current-buffer (omacs-transcript-buffer session t)
    (let* ((id (format "shell:%s" key))
           (element (omacs-transcript--shell-element id (omacs-session-turn session) command
                                                     (float-time) nil)))
      (omacs-transcript-add (current-buffer) element)
      (omacs-transcript--track-running id t))))

(defun omacs-transcript--shell-result (id data)
  "Draw shell response DATA for ID, including an absent failed response."
  (when-let* ((node (omacs-transcript--node id))
              (element (omacs-transcript--node-element node)))
    (setcdr (omacs-element-data element) (list nil data))
    (omacs-transcript--refresh id nil)
    (omacs-transcript--close id)))

(defun omacs-transcript-shell-end (session key data)
  "Complete SESSION's shell card KEY with bash response DATA, or nil on failure."
  (when-let* ((buffer (omacs-transcript-buffer session)))
    (with-current-buffer buffer
      (let ((id (format "shell:%s" key)))
        (omacs-transcript--track-running id nil)
        (omacs-transcript--enqueue buffer #'omacs-transcript--shell-result id data)))))

(defun omacs-transcript-open-last-link (session)
  "Activate the most recent web or file link in SESSION's transcript."
  (let ((buffer (or (omacs-transcript-buffer session) (user-error "No transcript to open links from"))))
    (with-current-buffer buffer
      (omacs-transcript-flush)
      (let ((button (previous-button (point-max))))
        (while (and button
                    (not (or (button-get button 'omacs-file)
                             (button-get button 'omacs-markdown--url))))
          (setq button (previous-button (button-start button))))
        (unless button (user-error "No link in the transcript"))
        (button-activate button)))))

(add-hook 'omacs-session-change-functions #'omacs-transcript--change)
(add-hook 'window-state-change-functions #'omacs-transcript--visibility)
(omacs-session-add-frame-handler "message_start" #'omacs-transcript--message-start)
(omacs-session-add-frame-handler "message_update" #'omacs-transcript--message-update)
(omacs-session-add-frame-handler "command_output" #'omacs-transcript--command-output)
(omacs-session-add-frame-handler "irc_message" #'omacs-transcript--irc-message)

(provide 'omacs-transcript)

;;; omacs-transcript.el ends here
