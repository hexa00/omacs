;;; omacs-host.el --- Read-only Emacs bridge for oh-my-pi  -*- lexical-binding: t; -*-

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

;; Register project-scoped editor tools and a read-only URI scheme for buffers.
;; `omacs-host-enabled' controls registration.  `omacs-host-buffer-url'
;; generates a reference without granting access.  Only explicit user approval
;; via `omacs-host-grant-buffer' grants the conversation access.

;;; Code:

(require 'omacs)
(require 'omacs-session)
(require 'json)
(require 'rx)
(require 'url-util)

(declare-function omacs-code-window-p "omacs-files" (window))
(declare-function omacs-composer-diagnostics "omacs-composer" (&optional all))

(defcustom omacs-host-enabled t
  "Whether to enable the read-only editor bridge.
When nil, refuse callbacks and do not register tools or URI schemes on
startup.  Restart omp after enabling the bridge for a running session."
  :type 'boolean
  :group 'omacs)

(defconst omacs-host--empty-parameters
  '(:type "object" :properties nil :additionalProperties :false))

(defconst omacs-host--tools
  (vector
   '(:name "emacs_diagnostics"
     :description "Return current Flycheck or Flymake diagnostics from open Emacs buffers in this project. Pass a file path to limit the results, or omit it for all open project buffers."
     :parameters
     (:type "object" :additionalProperties :false
      :properties
      (:path (:type "string" :description "File path, absolute or relative to the session working directory."))))
   (list :name "emacs_buffers"
         :description "List open Emacs file buffers in this project, with their paths, unsaved-change flags, and one-based visible line ranges where shown."
         :parameters omacs-host--empty-parameters)
   (list :name "emacs_selection"
         :description "Read the active Emacs region, or the line at point if no region is active, in the most recently selected code window for this project."
         :parameters omacs-host--empty-parameters)))

(defconst omacs-host--buffer-prefix "emacs://buffer/")
(defconst omacs-host--buffer-pattern
  (rx (or buffer-start (any " \t\n\r(`'\"<[{,;"))
      (group "emacs://buffer/" (+ (any "a-zA-Z0-9_.~%-")))
      (or buffer-end (any " \t\n\r)`'\">]},;"))))

(defun omacs-host--grants (session &optional create)
  (or (omacs-session-get session :host-shared-buffers)
      (when create
        (omacs-session-put session :host-shared-buffers
                           (make-hash-table :test #'equal :weakness 'value)))))

(defun omacs-host-buffer-url (buffer)
  "Return the URL to put in a prompt for live BUFFER, or nil if disabled."
  (when (and omacs-host-enabled (buffer-live-p buffer))
    (concat omacs-host--buffer-prefix (url-hexify-string (buffer-name buffer)))))

(defun omacs-host-grant-buffer (session buffer)
  "Grant SESSION access to live BUFFER and return its URL, if enabled.
Call only following an explicit decision by the user to share BUFFER."
  (when-let* ((url (omacs-host-buffer-url buffer)))
    (puthash url buffer (omacs-host--grants session t))
    url))

(defun omacs-host-buffer-granted-p (session buffer)
  "Return non-nil if SESSION may read live BUFFER at its current URL."
  (when-let* ((url (omacs-host-buffer-url buffer))
              (grants (omacs-host--grants session)))
    (eq buffer (gethash url grants))))

(defun omacs-host--register (session)
  (when omacs-host-enabled
    ;; The standard registration defaults give these discoverable tools exec tier.
    (omacs-session-request session "set_host_tools" (list :tools omacs-host--tools))
    (omacs-session-request
     session "set_host_uri_schemes"
     '(:schemes [(:scheme "emacs" :description "Emacs buffers shared in prompts"
                 :writable :false)]))))

(defun omacs-host--project-path-p (session path)
  (let ((root (omacs-session-root session)))
    (and (omacs-local-file-name-p root) (omacs-local-file-name-p path)
         (file-in-directory-p path root))))

(defun omacs-host--visited-file (buffer)
  (buffer-local-value 'buffer-file-name (or (buffer-base-buffer buffer) buffer)))

(defun omacs-host--project-file (session buffer)
  (let ((path (omacs-host--visited-file buffer)))
    (when (omacs-host--project-path-p session path) path)))

(defun omacs-host--visible-lines (buffer)
  (when-let* ((window (or (get-buffer-window buffer (selected-frame))
                          (get-buffer-window buffer 'visible)))
              (end (window-end window t)))
    (let ((start (window-start window)))
      (list :startLine (line-number-at-pos start t)
            :endLine (line-number-at-pos (max start (1- end)) t)))))

(defun omacs-host--buffers (session)
  (let (rows)
    (dolist (buffer (buffer-list))
      (when-let* ((file (omacs-host--project-file session buffer)))
        (with-current-buffer buffer
          (push (list :path file :modified (if (buffer-modified-p) t :false)
                      :visibleLines (or (omacs-host--visible-lines buffer) :null))
                rows))))
    (vconcat (nreverse rows))))

(defun omacs-host--diagnostics (session args)
  (let* ((requested (omacs-get args "path"))
         (cwd (omacs-session-cwd session))
         (path (when requested
                 (unless (and (omacs-local-file-name-p requested)
                              (omacs-local-file-name-p cwd))
                   (user-error "Expected a local project file path"))
                 (expand-file-name requested cwd)))
         (target (when path
                   (unless (omacs-host--project-path-p session path)
                     (user-error "The requested file is not in this project"))
                   (file-truename path)))
         found rows)
    (dolist (buffer (buffer-list))
      (when-let* ((file (omacs-host--project-file session buffer)))
        (when (or (not target) (equal target (file-truename file)))
          (setq found t)
          (with-current-buffer buffer
            (dolist (entry (omacs-composer-diagnostics t))
              (push (list :path file :line (car entry) :message (cdr entry)) rows))))))
    (when (and target (not found))
      (user-error "The requested file is not open in Emacs"))
    (vconcat (nreverse rows))))

(defun omacs-host--project-code-buffer-p (session buffer)
  (with-current-buffer buffer
    (if-let* ((path (omacs-host--visited-file buffer)))
        (omacs-host--project-path-p session path)
      (if omacs-buffer-session
          (equal (omacs-session-root session) (omacs-session-root omacs-buffer-session))
        (and (derived-mode-p 'prog-mode 'text-mode)
             (omacs-host--project-path-p session default-directory))))))

(defun omacs-host--code-window (session)
  (let (recent)
    (dolist (frame (visible-frame-list) recent)
      (dolist (window (window-list frame 'nomini))
        (when (and (or (not recent) (> (window-use-time window) (window-use-time recent)))
                   (omacs-code-window-p window)
                   (omacs-host--project-code-buffer-p session (window-buffer window)))
          (setq recent window))))))

(defun omacs-host--selection (session)
  (let ((window (omacs-host--code-window session)))
    (unless window
      (user-error "No project code window is open in Emacs"))
    (with-selected-window window
      (let ((region (use-region-p)))
        (save-restriction
          (widen)
          (let ((start (if region (region-beginning) (line-beginning-position)))
                (end (if region (region-end) (line-end-position))))
            (list :path (or (omacs-host--visited-file (current-buffer)) :null)
                  :startLine (line-number-at-pos start t)
                  :endLine (line-number-at-pos (max start (1- end)) t)
                  :text (buffer-substring-no-properties start end))))))))

(defun omacs-host-prompt-buffers (text)
  "Return live buffers with canonical Emacs buffer URLs in TEXT, in order.
Return each buffer once; finding a URL does not grant access."
  (when omacs-host-enabled
    (save-match-data
      (let ((position 0)
            (case-fold-search nil)
            buffers)
        (while (string-match omacs-host--buffer-pattern text position)
          (let ((url (match-string 1 text)))
            ;; URL decoding uses match data too, so consume the match first.
            (setq position (match-end 1))
            (let* ((encoded (substring url (length omacs-host--buffer-prefix)))
                   (name (decode-coding-string (url-unhex-string encoded t) 'utf-8))
                   (buffer (get-buffer name)))
              (when (and buffer (equal url (omacs-host-buffer-url buffer)))
                (cl-pushnew buffer buffers)))))
        (nreverse buffers)))))

(defun omacs-host--read-uri (session frame)
  (unless (equal (omacs-get frame "operation") "read")
    (user-error "The Emacs URI scheme is read-only"))
  (let* ((url (omacs-get frame "url"))
         (grants (omacs-host--grants session))
         (buffer (and grants (gethash url grants))))
    ;; A killed or renamed buffer must not grant access to its replacement.
    (unless (and (buffer-live-p buffer) (equal url (omacs-host-buffer-url buffer)))
      (user-error "Emacs buffer not found or not shared in this conversation; share it with omacs-add-buffer"))
    (with-current-buffer buffer
      (save-restriction
        (widen)
        (buffer-substring-no-properties (point-min) (point-max))))))

(defun omacs-host--tool-text (session frame)
  (decode-coding-string
   (json-serialize
    (pcase (omacs-get frame "toolName")
      ("emacs_buffers" (omacs-host--buffers session))
      ("emacs_selection" (omacs-host--selection session))
      ("emacs_diagnostics" (omacs-host--diagnostics session (omacs-get frame "arguments")))
      (_ (user-error "Unknown Emacs host tool")))
    :null-object :null :false-object :false)
   'utf-8))

(defun omacs-host--result (type id text &optional failure)
  (if (equal type "host_tool_result")
      (list :type type :id id :isError (if failure t :false)
            :result (list :content (vector (list :type "text" :text text))))
    (if failure
        (list :type type :id id :isError t :error text)
      (list :type type :id id :content text :contentType "text/plain"))))

(defun omacs-host--complete (session frame type key pending)
  (when-let* ((timer (gethash key pending)))
    (let* ((id (cdr key))
           (result
            (condition-case err
                (progn
                  (unless omacs-host-enabled (user-error "The Emacs bridge is disabled"))
                  (when (equal type "host_tool_result")
                    (omacs-session-send
                     session (list :type "host_tool_update" :id id
                                   :partialResult
                                   '(:content [(:type "text" :text "Reading Emacs editor context…")]))))
                  (omacs-host--result type id
                                      (if (equal type "host_tool_result")
                                          (omacs-host--tool-text session frame)
                                        (omacs-host--read-uri session frame))))
              (user-error (omacs-host--result type id (error-message-string err) t))
              (error
               (omacs-log "Emacs bridge callback failed: %s" (car err))
               (omacs-host--result type id "Failed to read editor context" t)))))
      ;; A cancellation or process exit can intervene during editor work.
      (when (eq timer (gethash key pending))
        (remhash key pending)
        (when (omacs-session-live-p session)
          (condition-case nil
              (omacs-session-send session result)
            (omacs-rpc-frame-too-large
             (omacs-session-send session
                                 (omacs-host--result type id "Editor result exceeds the RPC frame limit" t)))
            (wrong-type-argument
             (omacs-session-send session
                                 (omacs-host--result type id "Editor result is not valid Unicode text" t)))
            (omacs-rpc-error nil)))))))

(defun omacs-host--enqueue (session frame type)
  ;; Request ids belong to separate namespaces.  Defer buffer access so that
  ;; the process filter can continue to handle other callbacks and cancels.
  (let* ((key (cons type (omacs-get frame "id")))
         (pending (or (omacs-session-get session :host-pending)
                      (omacs-session-put session :host-pending (make-hash-table :test #'equal)))))
    (unless (gethash key pending)
      (puthash key (run-at-time 0 nil #'omacs-host--complete session frame type key pending) pending))))

(defun omacs-host--cancel (session frame type)
  (when-let* ((pending (omacs-session-get session :host-pending))
              (key (cons type (omacs-get frame "targetId")))
              (timer (gethash key pending)))
    (cancel-timer timer)
    (remhash key pending)))

(defun omacs-host--tool-call (session frame)
  (omacs-host--enqueue session frame "host_tool_result"))

(defun omacs-host--tool-cancel (session frame)
  (omacs-host--cancel session frame "host_tool_result"))

(defun omacs-host--uri-request (session frame)
  (omacs-host--enqueue session frame "host_uri_result"))

(defun omacs-host--uri-cancel (session frame)
  (omacs-host--cancel session frame "host_uri_result"))

(defun omacs-host--session-change (session what _data)
  (pcase what
    ('conversation-changed
     (omacs-session-put session :host-shared-buffers nil))
    ('exit
     (when-let* ((pending (omacs-session-get session :host-pending)))
       (maphash (lambda (_key timer) (cancel-timer timer)) pending)
       (clrhash pending)))))

(add-hook 'omacs-session-startup-functions #'omacs-host--register)
(omacs-session-add-frame-handler "host_tool_call" #'omacs-host--tool-call)
(omacs-session-add-frame-handler "host_tool_cancel" #'omacs-host--tool-cancel)
(omacs-session-add-frame-handler "host_uri_request" #'omacs-host--uri-request)
(omacs-session-add-frame-handler "host_uri_cancel" #'omacs-host--uri-cancel)
(add-hook 'omacs-session-change-functions #'omacs-host--session-change)

(provide 'omacs-host)
;;; omacs-host.el ends here
