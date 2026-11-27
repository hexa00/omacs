;;; omacs-dialog.el --- Answer omp extension UI requests  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Antoine Tremblay
;; SPDX-License-Identifier: GPL-3.0-or-later

;; This file is free software: you can redistribute it and/or modify it
;; under the terms of the GNU General Public License as published by the
;; Free Software Foundation, either version 3 of the License, or (at your
;; option) any later version.
;;
;; This file is distributed in the hope that it will be useful, but WITHOUT
;; ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or
;; FITNESS FOR A PARTICULAR PURPOSE.  See the GNU General Public License
;; for more details.
;;
;; You should have received a copy of the GNU General Public License
;; along with this file.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; `omacs-dialog-requests' lists pending requests; `omacs-dialog-statuses'
;; lists the extension statuses.  `omacs-dialog-insert-request' draws a request
;; in a tool card, and `omacs-dialog-answer' answers it interactively.
;; `omacs-dialog-request-state' and `omacs-dialog-request-seconds-left' let
;; tool cards detect changes.  `omacs-respond', `omacs-approve', and `omacs-deny'
;; answer requests by command.  `omacs-edit-mode' edits a single editor reply.
;; `omacs-dialog-approval-description' names the pending approval in a menu.
;; The session's `dialog' change event announces arrival and resolution.
;; A question that is answered in a form (`form', `ask') opens that form
;; when it arrives; every other request waits on its card.

;;; Code:

(require 'omacs)
(require 'omacs-session)
(require 'omacs-transcript)
(require 'omacs-form)
(require 'browse-url)
(require 'cl-lib)
(require 'seq)
(require 'subr-x)

(declare-function omacs-transcript-buffer "omacs-transcript" (session &optional create))
(defvar omacs-transcript-header-functions)
(declare-function omacs-composer-set-text "omacs-composer" (session text))
(declare-function omacs-display-auxiliary "omacs" (buffer &optional no-select))
(declare-function omacs-close-auxiliary "omacs" (buffer))
(declare-function omacs-show-conversation "omacs" (session &optional layout))

(cl-defstruct (omacs-dialog-request (:constructor omacs-dialog--make-request))
  "An extension dialog; only its state and countdown are public to renderers."
  session frame title approval deadline timer (state 'open) reason call buffer)

(defvar-local omacs-dialog--edit-request nil)

(defun omacs-dialog--id (request)
  (omacs-get (omacs-dialog-request-frame request) "id"))

(defun omacs-dialog--element-id (request)
  (concat "request:" (omacs-dialog--id request)))

(defun omacs-dialog--pending (session)
  (omacs-session-get session :dialog-requests))

(defun omacs-dialog-requests (session)
  "Return the open requests of SESSION, oldest first."
  (reverse (omacs-dialog--pending session)))

(defun omacs-dialog-request-seconds-left (request)
  "Return REQUEST's whole seconds left, or nil if not counting down."
  (when-let* (((eq (omacs-dialog-request-state request) 'open))
              (deadline (omacs-dialog-request-deadline request)))
    (max 0 (ceiling (- deadline (float-time))))))

(defun omacs-dialog--method (request)
  (omacs-get (omacs-dialog-request-frame request) "method"))

(defun omacs-dialog--form-p (request)
  "Return non-nil if REQUEST is answered in a form buffer."
  (member (omacs-dialog--method request) '("form" "ask")))

(defun omacs-dialog--options (request)
  (omacs-get (omacs-dialog-request-frame request) "options"))

(defun omacs-dialog--first-line (text)
  (substring text 0 (string-match "\n" text)))

(defun omacs-dialog--title (frame)
  (pcase (gethash "method" frame)
    ("form" (omacs-form-first-question (gethash "html" frame)))
    ("ask" (or (omacs-get frame "questions" 0 "question") "Question dialog"))
    (_ (gethash "title" frame))))

(defun omacs-dialog--approval-tool (frame)
  (let ((case-fold-search nil))
    (when (and (equal (gethash "method" frame) "select")
               (string-match "\\`Allow tool: +\\([^\n]+\\)" (gethash "title" frame)))
      (string-trim (match-string 1 (gethash "title" frame))))))

(defun omacs-dialog--approval-details (title)
  ;; Bash puts the full command (including newlines) or its compound rows last.
  ;; Do not interpret lines from a command or a write's content as new details.
  (let ((case-fold-search nil)
        (position (1+ (or (string-search "\n" title) (length title))))
        details)
    (while (and (< position (length title))
                (string-match "\\(?:Path\\|File\\|Command\\|Reason\\|Origin\\):" title position)
                (= (match-beginning 0) position))
      (let* ((label (match-string 0 title))
             (start (match-end 0))
             (end (or (string-search "\n" title start) (length title))))
        (pcase label
          ("Command:"
           (push (if (and (< start end) (eq (aref title start) ?\s))
                     (cons 'command (substring title (1+ start)))
                   (cons 'compound (when (< end (length title))
                                     (omacs-dialog--compound-rows (substring title (1+ end))))))
                 details)
           (setq end (length title)))
          ((or "Path:" "File:")
           (when (and (< start end) (eq (aref title start) ?\s))
             (push (cons 'path (substring title (1+ start) end)) details))))
        (setq position (1+ end))))
    details))

(defun omacs-dialog--command-end (detail command start)
  "Return the end of DETAIL matched against COMMAND at START, or nil."
  (let* ((marker (string-match "…\\[\\([1-9][0-9]*\\)ch elided…\\]\\'" detail))
         (end (+ start (length detail))))
    (cond
     ((and (<= end (length command))
           (eq t (compare-strings detail nil nil command start end)))
      end)
     (marker
      (let ((units (string-to-number (match-string 1 detail))))
        (setq end (+ start marker))
        (when (and (<= end (length command))
                   (eq t (compare-strings detail 0 marker command start end)))
          ;; The elided length is counted in JavaScript's UTF-16 code units.
          (while (and (> units 0) (< end (length command)))
            (cl-decf units (if (> (aref command end) #xffff) 2 1))
            (cl-incf end))
          (and (zerop units) end)))))))

(defun omacs-dialog--compound-rows (detail)
  "Recover command segments from the full compound approval DETAIL."
  (let ((case-fold-search nil) rows)
    (catch 'done
      (dolist (line (split-string detail "\n"))
        (unless (string-match
                 "\\`  [✓?] \\(.+\\) (\\(?:allowed: .*\\|prompt: .*\\|critical pattern\\|requires approval\\))\\'"
                 line)
          (throw 'done nil))
        (push (match-string 1 line) rows))
      (when (cdr rows) (nreverse rows)))))

(defun omacs-dialog--compound-p (rows command)
  "Match the literal compound ROWS against COMMAND without parsing shell input."
  (when rows
    (let ((command (string-trim command))
          (start 0))
      (catch 'mismatch
        (while rows
          (let ((end (omacs-dialog--command-end (pop rows) command start)))
            (unless end (throw 'mismatch nil))
            (if rows
                (if (and (string-match "[ \t]*&&[ \t]*" command end)
                         (= (match-beginning 0) end))
                    (setq start (match-end 0))
                  (throw 'mismatch nil))
              (throw 'mismatch (= end (length command))))))))))

(defun omacs-dialog--edit-path-p (call path)
  (or (seq-some (lambda (file) (equal (omacs-get file "path") path))
                (omacs-get (omacs-tool-call-preview call) "files"))
      (when-let* ((patch (omacs-get (omacs-tool-call-args call) "input")))
        (string-match-p
         (concat "^\\[" (regexp-quote path) "\\(?:#[0-9A-Fa-f]+\\)?\\]$") patch))))

(defun omacs-dialog--match-detail (call detail)
  (pcase-let ((`(,label . ,value) detail)
              (args (omacs-tool-call-args call)))
    (pcase label
      ((or 'command 'compound)
       (when-let* ((command (omacs-get args "command")))
         (and (stringp command)
              (if (eq label 'compound)
                  (omacs-dialog--compound-p value command)
                (eql (omacs-dialog--command-end value command 0) (length command))))))
      ('path
       (or (equal value (omacs-get args "path"))
           (equal value (omacs-get args "file"))
           (and (equal (omacs-tool-call-name call) "edit")
                (omacs-dialog--edit-path-p call value)))))))

(defun omacs-dialog--eligible-call-p (call name &optional form)
  (and (not (omacs-tool-call-agent call))
       (not (omacs-tool-call-request call))
       (equal (omacs-tool-call-name call) name)
       (or (eq (omacs-tool-call-status call) 'running)
           (and form (eq (omacs-tool-call-status call) 'streaming)))))

(defun omacs-dialog--approval-call (session tool title)
  (let ((details (omacs-dialog--approval-details title))
        (claimed (omacs-session-get session :dialog-approval-calls))
        oldest)
    (catch 'match
      (dolist (call (omacs-session-tool-calls session))
        (when (and (omacs-dialog--eligible-call-p call tool)
                   (not (and claimed (gethash (omacs-tool-call-id call) claimed))))
          (unless oldest (setq oldest call))
          (when (cl-some (lambda (detail) (omacs-dialog--match-detail call detail)) details)
            (throw 'match call))))
      oldest)))

(defun omacs-dialog--form-call-p (call request)
  (and (equal (omacs-dialog--method request) "form")
       (omacs-dialog--eligible-call-p call "ask" t)
       (equal (omacs-get (omacs-tool-call-args call) "html")
              (omacs-get (omacs-dialog-request-frame request) "html"))))

(defun omacs-dialog--attach (request call)
  ;; The slot on the call only tracks the visible request.  Remember the join
  ;; by id even after answer or when resync replaces the call object.
  (when (omacs-dialog-request-approval request)
    (puthash (omacs-tool-call-id call) t
             (omacs-dialog--table (omacs-dialog-request-session request) :dialog-approval-calls)))
  (setf (omacs-dialog-request-call request) call
        (omacs-tool-call-request call) request)
  (omacs-session-notify (omacs-dialog-request-session request) 'tool-call call))

(defun omacs-dialog--summary (element)
  (omacs-dialog--first-line (omacs-dialog-request-title (omacs-element-data element))))

(defun omacs-dialog--body (element)
  (omacs-dialog--insert (omacs-element-data element) t))

(defun omacs-dialog--activate (element)
  (omacs-dialog-answer (omacs-element-data element)))

(defun omacs-dialog--draw (buffer request)
  (omacs-transcript-add
   buffer (make-omacs-element :id (omacs-dialog--element-id request)
                              :kind 'request :data request
                              :summary #'omacs-dialog--summary :body #'omacs-dialog--body
                              :actions '(:respond omacs-dialog--activate))))

(defun omacs-dialog--redraw (request)
  (let* ((session (omacs-dialog-request-session request))
         (call (omacs-dialog-request-call request)))
    (if call
        (omacs-session-notify session 'tool-call call)
      (omacs-transcript-refresh (omacs-session-transcript-buffer session)
                               (omacs-dialog--element-id request) 'body))))

(defun omacs-dialog--refresh-header ()
  (force-mode-line-update t))

(defun omacs-dialog--finish (request state &optional reason)
  (let ((session (omacs-dialog-request-session request))
        (call (omacs-dialog-request-call request)))
    (setf (omacs-dialog-request-state request) state
          (omacs-dialog-request-reason request) reason)
    (when-let* ((timer (omacs-dialog-request-timer request)))
      (cancel-timer timer)
      (setf (omacs-dialog-request-timer request) nil))
    (omacs-session-put session :dialog-requests (delq request (omacs-dialog--pending session)))
    (cond
     ((eq state 'expired)
      (when-let* ((buffer (omacs-dialog-request-buffer request)) ((buffer-live-p buffer)))
        (with-current-buffer buffer
          (if (derived-mode-p 'omacs-form-mode)
              (omacs-form-expire buffer reason)
            (setq header-line-format (list reason))
            (setq buffer-read-only t))))
      (omacs-dialog--redraw request))
     (call
      (setf (omacs-tool-call-request call) nil
            (omacs-dialog-request-call request) nil)
      (omacs-session-notify session 'tool-call call))
     (t (omacs-transcript-remove (omacs-session-transcript-buffer session)
                                 (omacs-dialog--element-id request))))
    (omacs-session-notify session 'dialog request)
    (when (omacs-dialog--form-p request)
      ;; Its form leaves the screen: the turn of a question that waited for it.
      (run-at-time 0 nil #'omacs-dialog--open-next-form))))

(defun omacs-dialog--expired-p (request)
  (when-let* ((deadline (omacs-dialog-request-deadline request)))
    (<= deadline (float-time))))

(defun omacs-dialog--tick (request)
  (when (eq (omacs-dialog-request-state request) 'open)
    (let ((remaining (- (omacs-dialog-request-deadline request) (float-time))))
      (if (<= remaining 0)
          (omacs-dialog--finish request 'expired "Timed out")
        (omacs-dialog--redraw request)
        (setf (omacs-dialog-request-timer request)
              (run-at-time (min 1 remaining) nil #'omacs-dialog--tick request))))))

(defun omacs-dialog--open-p (request)
  (when (eq (omacs-dialog-request-state request) 'open)
    (if (omacs-dialog--expired-p request)
        (progn (omacs-dialog--finish request 'expired "Timed out") nil)
      t)))

(defun omacs-dialog--send (request answer)
  ;; An interactive read can dispatch process output or timers before returning.
  (if (not (omacs-dialog--open-p request))
      (progn (message "This request is no longer open") nil)
    (let ((session (omacs-dialog-request-session request)))
      (when (condition-case err
                (progn
                  (omacs-session-send session
                                      (cl-list* :type "extension_ui_response" :id (omacs-dialog--id request) answer))
                  t)
              (error
               (if (omacs-session-live-p session)
                   (signal (car err) (cdr err))
                 (when (eq (omacs-dialog-request-state request) 'open)
                   (omacs-dialog--finish request 'expired "omp stopped"))
                 nil)))
        (when (eq (omacs-dialog-request-state request) 'open)
          (omacs-dialog--finish request (if (plist-get answer :cancelled) 'cancelled 'answered)))
        t))))

(defun omacs-dialog--cancel (request)
  (omacs-dialog--send request '(:cancelled t)))

(defun omacs-dialog--button (request label action &optional help)
  (if (eq (omacs-dialog-request-state request) 'open)
      (omacs-transcript-button label action 'help-echo
                               (or help "mouse-1, RET: Activate this button"))
    (propertize label 'face 'shadow)))

(defun omacs-dialog--action-button (request label)
  (omacs-dialog--button request label (lambda (_) (omacs-dialog-answer request))))

(defun omacs-dialog--answer-button (request label answer &optional help)
  (omacs-dialog--button request label (lambda (_) (omacs-dialog--send request answer)) help))

(defun omacs-dialog--option-marker (frame index)
  (let ((kind (gethash "selectionMarker" frame)))
    (when (and (member kind '("checkbox" "radio"))
               (< index (gethash "markableCount" frame most-positive-fixnum)))
      (let ((checked (seq-contains-p (gethash "checkedIndices" frame) index)))
        (if (equal kind "radio") (if checked "(•)" "( )") (if checked "[x]" "[ ]"))))))

(defun omacs-dialog--insert-options (request)
  (let* ((frame (omacs-dialog-request-frame request))
         (options (omacs-dialog--options request)))
    (if (or (omacs-dialog-request-approval request) (<= (length options) 6))
        (cl-loop for option across options for index from 0 do
                 (when (> index 0) (insert "   "))
                 (when-let* ((marker (omacs-dialog--option-marker frame index)))
                   (insert marker " "))
                 (insert (omacs-dialog--answer-button
                          request (format "[%s]" option) (list :value option)
                          (omacs-get frame "optionDetails" index "description"))))
      (insert (omacs-dialog--action-button request "[Choose…]")))))

(defun omacs-dialog--insert (request skip-first-line)
  (let* ((beg (point))
         (frame (omacs-dialog-request-frame request))
         (title (omacs-dialog-request-title request))
         (line-break (and skip-first-line (string-match "\n" title)))
         (seconds (omacs-dialog-request-seconds-left request)))
    (cond
     (line-break (insert (substring title (1+ line-break)) "\n"))
     ((not skip-first-line) (insert title "\n")))
    (pcase (omacs-dialog--method request)
      ("select" (omacs-dialog--insert-options request))
      ("confirm"
       (insert (gethash "message" frame) "\n"
               (omacs-dialog--answer-button request "[Yes]" '(:confirmed t)) "   "
               (omacs-dialog--answer-button request "[No]" '(:confirmed :false))))
      ("input"
       (insert (omacs-dialog--action-button request "[Answer…]") "   "
               (omacs-dialog--button request "[Cancel]" (lambda (_) (omacs-dialog--cancel request)))))
      ("editor" (insert (omacs-dialog--action-button request "[Edit…]")))
      ;; A form opens by itself; the card only says how to get back to it.
      ((or "form" "ask")
       (when (eq (omacs-dialog-request-state request) 'open)
         (insert (propertize "RET shows the form" 'face 'shadow)))))
    (let ((gap (if (bolp) "" "   ")))
      (cond
       ((omacs-dialog-request-reason request)
        (insert (propertize (concat gap "Expired: " (omacs-dialog-request-reason request))
                            'face 'shadow)))
       (seconds
        (insert (propertize (format "%s%ds left" gap seconds) 'face 'shadow)))))
    (insert "\n")
    (put-text-property beg (point) 'omacs-dialog-request request)))

(defun omacs-dialog-insert-request (request)
  "Insert the title, controls and remaining time or expiry for REQUEST."
  (omacs-dialog--insert request nil))

(defun omacs-dialog--table (session key)
  (or (omacs-session-get session key)
      (omacs-session-put session key (make-hash-table :test #'equal))))

(defun omacs-dialog--keys (table)
  (when table (sort (hash-table-keys table) #'string<)))

(defun omacs-dialog-statuses (session)
  "Return SESSION's extension status strings, sorted by key."
  (let ((table (omacs-session-get session :dialog-statuses)))
    (mapcar (lambda (key) (gethash key table)) (omacs-dialog--keys table))))

(defun omacs-dialog--header (session)
  (let ((statuses (omacs-dialog-statuses session)))
    (when statuses (string-join statuses " · "))))

(defun omacs-dialog--set-key (session key name value)
  (if value
      (puthash name value (omacs-dialog--table session key))
    (when-let* ((table (omacs-session-get session key)))
      (remhash name table))))

(defun omacs-dialog--widget-lines (table)
  (dolist (key (omacs-dialog--keys table))
    (seq-doseq (line (gethash key table))
      (insert line "\n"))))

(defun omacs-dialog--widgets (session buffer)
  (let ((table (omacs-session-get session :dialog-widgets)))
    (omacs-transcript-set-footer
     buffer 'dialog-widgets
     (and table (> (hash-table-count table) 0)
          (lambda () (omacs-dialog--widget-lines table))))))

(defun omacs-dialog--notice (session level text)
  (let ((notice (list :level level :text text :source 'dialog)))
    (if (buffer-live-p (omacs-session-transcript-buffer session))
        (omacs-session-notify session 'notice notice)
      (omacs-session-put session :dialog-notices
                         (cons notice (omacs-session-get session :dialog-notices))))))

(defun omacs-dialog--notify (session frame)
  (let ((text (gethash "message" frame)))
    (message "%s" text)
    (omacs-log "Extension: %s" text)
    (pcase (gethash "notifyType" frame)
      ("warning" (omacs-dialog--notice session 'warning text))
      ("error" (omacs-dialog--notice session 'error text)))))

(defun omacs-dialog--browse (url)
  (if (omacs-web-url-p url)
      (condition-case err
          (browse-url url)
        (error (message "Could not open extension URL (%s)" (car err))))
    (message "Refused a non-HTTP extension URL")))

(defun omacs-dialog--url-body (element)
  (pcase-let ((`(,url ,instructions) (omacs-element-data element)))
    (when instructions (insert instructions "\n"))
    (insert (omacs-transcript-button "[Open URL]" (lambda (_) (omacs-dialog--browse url))))))

(defun omacs-dialog--url-card (buffer frame)
  (omacs-transcript-add
   buffer (make-omacs-element :id (concat "extension-url:" (gethash "id" frame))
                              :kind 'notice :summary (lambda (_) "Open in browser")
                              :body #'omacs-dialog--url-body
                              :data (list (or (gethash "launchUrl" frame) (gethash "url" frame))
                                          (gethash "instructions" frame)))))

(defun omacs-dialog--open-url (session frame)
  (omacs-session-put session :dialog-urls (cons frame (omacs-session-get session :dialog-urls)))
  (omacs-dialog--url-card (omacs-session-transcript-buffer session) frame)
  ;; Browser configuration can run processes or prompt; never do so in a filter.
  (run-at-time 0 nil #'omacs-dialog--browse (or (gethash "launchUrl" frame) (gethash "url" frame))))

(defun omacs-dialog--attention (session request)
  (let ((buffer (omacs-session-transcript-buffer session)))
    (unless (and (buffer-live-p buffer)
                 (cl-some (lambda (window) (frame-focus-state (window-frame window)))
                          (get-buffer-window-list buffer nil 'visible)))
      (message "%s: %s (omacs-respond)" (omacs-session-label session)
               (omacs-dialog--first-line (omacs-dialog-request-title request))))))

(defun omacs-dialog--form-shown-p (request)
  "Return non-nil if the form of REQUEST is in a window."
  (let ((buffer (omacs-dialog-request-buffer request)))
    (and (buffer-live-p buffer) (get-buffer-window buffer t))))

(defun omacs-dialog--waiting-forms ()
  "Return the open requests of every session that are answered in a form.
Within a session the oldest comes first."
  (seq-filter (lambda (request)
                (and (omacs-dialog--form-p request)
                     (eq (omacs-dialog-request-state request) 'open)))
              (seq-mapcat #'omacs-dialog-requests (omacs-sessions))))

(defun omacs-dialog--open-form (request)
  "Show the form of REQUEST without waiting to be asked for it.
Give it the cursor when the user is in the conversation that asks.
Elsewhere show it and say how to reach it: output never takes the cursor
out of a code window.  Leave the request to its card while the user is in
another popup of omacs, whose window the form could take, and while the
form of another question is on screen: forms come one at a time."
  (when (omacs-dialog--open-p request)
    (let* ((session (omacs-dialog-request-session request))
           (selected (window-buffer (selected-window)))
           (kind (buffer-local-value 'omacs-buffer-kind selected))
           (conversation (memq kind '(transcript composer)))
           (here (and conversation
                      (eq (buffer-local-value 'omacs-buffer-session selected) session)))
           (free (and (or conversation (not (omacs-conversation-buffer-p selected)))
                      (not (cl-some (lambda (other)
                                      (and (not (eq other request))
                                           (omacs-dialog--form-shown-p other)))
                                    (omacs-dialog--waiting-forms))))))
      (when free
        (omacs-dialog--show-editor request 'form #'omacs-dialog--form-buffer (not here)))
      (unless (and free here)
        ;; The question is text from omp: only the key goes through substitution.
        (message "%s asks: %s (%s to answer)"
                 (omacs-session-label session)
                 (omacs-dialog--first-line (omacs-dialog-request-title request))
                 (substitute-command-keys "\\[omacs-respond]"))))))

(defun omacs-dialog--open-next-form ()
  "Show the form of the oldest question that has none on screen."
  (when-let* ((request (seq-find (lambda (request) (not (omacs-dialog--form-shown-p request)))
                                 (omacs-dialog--waiting-forms))))
    (omacs-dialog--open-form request)))

(defun omacs-dialog--new (session frame)
  (let* ((title (omacs-dialog--title frame))
         (tool (omacs-dialog--approval-tool frame))
         (timeout (gethash "timeout" frame))
         (request (omacs-dialog--make-request
                   :session session :frame frame :title title :approval tool
                   :deadline (and (numberp timeout) (> timeout 0)
                                  (+ (float-time) (/ timeout 1000.0)))))
         (call (if tool (omacs-dialog--approval-call session tool title)
                 (cl-find-if (lambda (call) (omacs-dialog--form-call-p call request))
                             (omacs-session-tool-calls session)))))
    (omacs-session-put session :dialog-requests (cons request (omacs-dialog--pending session)))
    (if call
        (omacs-dialog--attach request call)
      (omacs-dialog--draw (omacs-session-transcript-buffer session) request))
    (when (omacs-dialog-request-deadline request)
      (setf (omacs-dialog-request-timer request)
            (run-at-time (min 1 (/ timeout 1000.0)) nil #'omacs-dialog--tick request)))
    (if (omacs-dialog--form-p request)
        ;; From the event loop: a process filter must not change windows.
        (run-at-time 0 nil #'omacs-dialog--open-form request)
      (omacs-dialog--attention session request))
    (omacs-session-notify session 'dialog request)))

(defun omacs-dialog--frame (session frame)
  (pcase (gethash "method" frame)
    ((or "select" "confirm" "input" "editor" "form" "ask") (omacs-dialog--new session frame))
    ("cancel"
     (when-let* ((request (cl-find (gethash "targetId" frame) (omacs-dialog--pending session)
                                   :key #'omacs-dialog--id :test #'equal)))
       (omacs-dialog--finish request 'expired
                             (if (omacs-dialog--expired-p request) "Timed out" "Cancelled by omp"))))
    ("notify" (omacs-dialog--notify session frame))
    ("setStatus"
     (omacs-dialog--set-key session :dialog-statuses (gethash "statusKey" frame) (gethash "statusText" frame))
     (omacs-dialog--refresh-header))
    ("setWidget"
     (omacs-dialog--set-key session :dialog-widgets (gethash "widgetKey" frame) (gethash "widgetLines" frame))
     (omacs-dialog--widgets session (omacs-session-transcript-buffer session)))
    ("set_editor_text" (omacs-composer-set-text session (gethash "text" frame)))
    ("open_url" (omacs-dialog--open-url session frame))
    ;; An opt-in terminal title hint, not a blocking dialog.
    ("setTitle" nil)
    (method
     (omacs-session-send session (list :type "extension_ui_response" :id (gethash "id" frame) :cancelled t))
     (let ((text (format "Unknown extension UI method: %s" method)))
       (message "%s" text)
       (omacs-log "%s" text)
       (omacs-dialog--notice session 'warning text)))))

(defun omacs-dialog--redraw-transcript (session buffer)
  (when-let* ((notices (omacs-session-get session :dialog-notices)))
    (omacs-session-put session :dialog-notices nil)
    (dolist (notice (nreverse notices))
      (omacs-session-notify session 'notice notice)))
  (dolist (request (omacs-dialog-requests session))
    (when-let* ((old (omacs-dialog-request-call request))
                (id (omacs-tool-call-id old)))
      (let ((call (omacs-session-tool-call session id)))
        (unless (eq old call)
          (setf (omacs-dialog-request-call request) nil)
          (when (and call (or (omacs-dialog--eligible-call-p call (omacs-dialog-request-approval request))
                              (omacs-dialog--form-call-p call request)))
            (omacs-dialog--attach request call)))))
    (unless (omacs-dialog-request-call request)
      (omacs-dialog--draw buffer request)))
  (dolist (frame (reverse (omacs-session-get session :dialog-urls)))
    (omacs-dialog--url-card buffer frame))
  (omacs-dialog--widgets session buffer))

(defun omacs-dialog--join-form (session call)
  (when (omacs-dialog--eligible-call-p call "ask" t)
    (when-let* ((request (cl-find-if (lambda (request)
                                     (and (not (omacs-dialog-request-call request))
                                          (omacs-dialog--form-call-p call request)))
                                   (omacs-dialog-requests session))))
      (omacs-transcript-remove (omacs-session-transcript-buffer session) (omacs-dialog--element-id request))
      (omacs-dialog--attach request call))))

(defun omacs-dialog--change (session what data)
  (pcase what
    ('transcript (omacs-dialog--redraw-transcript session data))
    ('tool-call (omacs-dialog--join-form session data))
    ('dialog (omacs-dialog--refresh-header))
    ('exit
     (dolist (request (omacs-dialog-requests session))
       (omacs-dialog--finish request 'expired "omp stopped"))
     (omacs-session-put session :dialog-statuses nil)
     (omacs-session-put session :dialog-approval-calls nil)
     (omacs-session-put session :dialog-widgets nil)
     (omacs-dialog--widgets session (omacs-session-transcript-buffer session))
     (omacs-dialog--refresh-header))))

(defun omacs-dialog--completion-table (candidates category annotation group)
  (lambda (string predicate action)
    (if (eq action 'metadata)
        `(metadata (category . ,category) (annotation-function . ,annotation)
                   (group-function . ,group) (display-sort-function . identity)
                   (cycle-sort-function . identity))
      (complete-with-action action candidates string predicate))))

(defun omacs-dialog--option-annotation (request option)
  (when-let* ((index (seq-position (omacs-dialog--options request) option))
              (frame (omacs-dialog-request-frame request))
              (parts (delq nil (list (omacs-dialog--option-marker frame index)
                                     (omacs-get frame "optionDetails" index "description")))))
    (concat "  " (string-join parts " · "))))

(defun omacs-dialog--choose (request)
  (let* ((frame (omacs-dialog-request-frame request))
         (options (omacs-dialog--options request))
         (category (if (omacs-dialog-request-approval request) 'omacs-approval 'omacs-dialog-option))
         (table (omacs-dialog--completion-table
                 (append options nil) category (lambda (option) (omacs-dialog--option-annotation request option))
                 (lambda (option transform) (if transform option "Options"))))
         (choice (completing-read
                  (concat (omacs-dialog--first-line (omacs-dialog-request-title request)) ": ")
                  table nil t nil t (omacs-get options (gethash "initialIndex" frame -1)))))
    (unless (seq-contains-p options choice)
      (user-error "Choose an offered option"))
    choice))

(defun omacs-dialog--read-input (request)
  (let* ((frame (omacs-dialog-request-frame request))
         (title (omacs-dialog-request-title request))
         (placeholder (gethash "placeholder" frame))
         (prompt (concat title (and placeholder (format " (%s)" placeholder)) " ")))
    (if (gethash "secret" frame)
        (let ((secret (read-passwd prompt)))
          (unwind-protect (omacs-dialog--send request (list :value secret))
            (clear-string secret)))
      (omacs-dialog--send request (list :value (read-string prompt nil t))))))

(defun omacs-dialog--form-buffer (request)
  (let ((frame (omacs-dialog-request-frame request))
        (ask (equal (omacs-dialog--method request) "ask")))
    (funcall (if ask #'omacs-form-open-ask #'omacs-form-open)
             (gethash (if ask "questions" "html") frame)
             :name (omacs-session-buffer-name (omacs-dialog-request-session request)
                                              'form (omacs-dialog--id request))
             :on-submit (lambda (data) (omacs-dialog--send request (list (if ask :answers :data) data)))
             :on-cancel (lambda () (omacs-dialog--cancel request)))))

(defun omacs-dialog--edit-buffer (request)
  (let ((buffer (generate-new-buffer
                 (omacs-session-buffer-name (omacs-dialog-request-session request) 'edit (omacs-dialog--id request)))))
    (with-current-buffer buffer
      (omacs-edit-mode)
      (setq omacs-dialog--edit-request request
            header-line-format (list (replace-regexp-in-string
                                      "%" "%%" (omacs-dialog--first-line (omacs-dialog-request-title request)) t t)
                                     "   C-c C-c: Submit   C-c C-k: Cancel"))
      (insert (or (omacs-get (omacs-dialog-request-frame request) "prefill") ""))
      (set-buffer-modified-p nil))
    buffer))

(defun omacs-dialog--show-editor (request kind create &optional no-select)
  (let ((session (omacs-dialog-request-session request))
        (buffer (omacs-dialog-request-buffer request)))
    (unless (buffer-live-p buffer)
      (setq buffer (funcall create request))
      (setf (omacs-dialog-request-buffer request) buffer)
      (with-current-buffer buffer
        (setq-local omacs-buffer-session session)
        (setq-local omacs-buffer-kind kind)
        (setq default-directory (omacs-session-cwd session))))
    (omacs-display-auxiliary buffer no-select)))

(defun omacs-dialog--edit-submit ()
  "Submit the text of the current editor dialog."
  (interactive)
  (let ((text (save-restriction (widen) (buffer-substring-no-properties (point-min) (point-max)))))
    (when (omacs-dialog--send omacs-dialog--edit-request (list :value text))
      (omacs-close-auxiliary (current-buffer)))))

(defun omacs-dialog--edit-cancel ()
  "Cancel the current editor dialog."
  (interactive)
  (when (omacs-dialog--cancel omacs-dialog--edit-request)
    (omacs-close-auxiliary (current-buffer))))

(defvar-keymap omacs-edit-mode-map
  "C-c C-c" #'omacs-dialog--edit-submit
  "C-c C-k" #'omacs-dialog--edit-cancel)

(define-derived-mode omacs-edit-mode text-mode "omacs Edit"
  "Edit and submit a text reply to one extension request.")

(defun omacs-dialog-answer (request)
  "Answer REQUEST interactively, using the input appropriate to its method."
  (unless (omacs-dialog--open-p request)
    (user-error "This request is no longer open"))
  (pcase (omacs-dialog--method request)
    ("select" (omacs-dialog--send request (list :value (omacs-dialog--choose request))))
    ("confirm" (omacs-dialog--send
                request (list :confirmed (if (yes-or-no-p (omacs-get (omacs-dialog-request-frame request) "message"))
                                             t :false))))
    ("input" (omacs-dialog--read-input request))
    ("editor" (omacs-dialog--show-editor request 'edit #'omacs-dialog--edit-buffer))
    ((or "form" "ask") (omacs-dialog--show-editor request 'form #'omacs-dialog--form-buffer))))

(defun omacs-dialog--session ()
  (or (omacs-session-for-buffer) (user-error "No omacs session here")))

(defun omacs-dialog--pick-request (requests)
  (let* ((entries (mapcar (lambda (request)
                           (cons (format "%s [%s]" (omacs-dialog--first-line (omacs-dialog-request-title request))
                                         (omacs-dialog--id request)) request)) requests))
         (table (omacs-dialog--completion-table
                 entries 'omacs-request
                 (lambda (candidate)
                   (when-let* ((seconds (omacs-dialog-request-seconds-left (cdr (assoc candidate entries)))))
                     (format "  %ds left" seconds)))
                 (lambda (candidate transform)
                   (if transform candidate
                     (if (omacs-dialog-request-approval (cdr (assoc candidate entries))) "Approvals" "Dialogs"))))))
    (or (cdr (assoc (completing-read "Respond to request: " table nil t) entries))
        (user-error "Choose an open omacs request"))))

(defun omacs-dialog--jump (request)
  (let* ((session (omacs-dialog-request-session request))
         (buffer (omacs-transcript-buffer session t)))
    (unless (get-buffer-window buffer)
      (omacs-show-conversation session))
    (omacs-transcript-flush buffer)
    (when-let* ((window (get-buffer-window buffer)))
      (select-window window)
      (when-let* ((position (text-property-any (point-min) (point-max) 'omacs-dialog-request request)))
        (goto-char position)
        (when (invisible-p position)
          (omacs-transcript-toggle-fold)
          (when-let* ((revealed (text-property-any (point-min) (point-max) 'omacs-dialog-request request)))
            (goto-char revealed)))))))

;;;###autoload
(defun omacs-respond (&optional pick)
  "Answer the oldest open request, or choose from all open requests with PICK."
  (interactive "P")
  (let* ((requests (or (omacs-dialog-requests (omacs-dialog--session))
                       (user-error "No open omacs requests")))
         (request (if pick (omacs-dialog--pick-request requests) (car requests))))
    (omacs-dialog--jump request)
    (omacs-dialog-answer request)))

(defun omacs-dialog--approval ()
  (or (cl-find-if #'omacs-dialog-request-approval (omacs-dialog-requests (omacs-dialog--session)))
      (user-error "No tool is waiting for approval")))

(defun omacs-dialog--describe-approval (request)
  (let* ((lines (string-lines (omacs-dialog-request-title request)))
         (details (seq-drop-while (lambda (line)
                                    (or (string-prefix-p "Reason: " line)
                                        (string-prefix-p "Origin: " line)))
                                  (cdr lines)))
         (first (car details))
         (tool (omacs-dialog-request-approval request)))
    (when (and (equal first "Command:") (cadr details))
      (setq first (concat first " " (string-trim (cadr details)))))
    (if first (concat tool " — " first) tool)))

(defun omacs-dialog-approval-description (session)
  "Describe the oldest pending approval in SESSION, if any."
  (when-let* ((request (cl-find-if #'omacs-dialog-request-approval (omacs-dialog-requests session))))
    (omacs-dialog--describe-approval request)))

(defun omacs-dialog--confirm-approval (request label)
  (let ((use-short-answers nil))
    (yes-or-no-p (format "%s %s? " label (omacs-dialog--describe-approval request)))))

;;;###autoload
(defun omacs-approve (&optional choose confirm)
  "Approve the oldest tool approval once, or pick any label with CHOOSE.
Ask before answering when CONFIRM is non-nil."
  (interactive "P")
  (let* ((request (omacs-dialog--approval))
         (options (omacs-dialog--options request))
         (label (if choose (omacs-dialog--choose request)
                  (or (seq-find (lambda (option) (equal option "Approve Once")) options)
                      (seq-find (lambda (option) (equal option "Approve")) options)
                      (user-error "No one-time approval is available")))))
    (when (or (not confirm) (omacs-dialog--confirm-approval request label))
      (omacs-dialog--send request (list :value label)))))

;;;###autoload
(defun omacs-deny (&optional confirm)
  "Deny the oldest tool approval, asking first when CONFIRM is non-nil."
  (interactive)
  (let* ((request (omacs-dialog--approval))
         (label (or (seq-find (lambda (option) (equal option "Deny")) (omacs-dialog--options request))
                    (user-error "No Deny option is available"))))
    (when (or (not confirm) (omacs-dialog--confirm-approval request label))
      (omacs-dialog--send request (list :value label)))))

(defun omacs-dialog--enable-ask (session)
  (omacs-session-request session "set_ask_dialog" '(:enabled t)))

(add-hook 'omacs-session-startup-functions #'omacs-dialog--enable-ask)
(omacs-session-add-frame-handler "extension_ui_request" #'omacs-dialog--frame)
(add-hook 'omacs-session-change-functions #'omacs-dialog--change)
(add-hook 'omacs-transcript-header-functions #'omacs-dialog--header)

(provide 'omacs-dialog)
;;; omacs-dialog.el ends here
