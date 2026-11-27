;;; omacs-rpc.el --- oh-my-pi JSONL pipe transport  -*- lexical-binding: t; -*-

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

;; `omacs-rpc-start' opens a connection; `omacs-rpc-send' writes a frame and
;; `omacs-rpc-request' correlates a command's first response by id.  Extra
;; responses go to the connection's frame callback.  `omacs-rpc-live-p',
;; `omacs-rpc-close' (stdin EOF), and `omacs-rpc-kill' manage its lifetime.

;;; Code:

(require 'omacs)
(require 'cl-lib)
(require 'json)
(require 'subr-x)

(define-error 'omacs-rpc-error "Omacs RPC error" 'omacs-error)
(define-error 'omacs-rpc-frame-too-large "RPC input exceeds the one MiB frame limit"
  'omacs-rpc-error)

(defconst omacs-rpc--input-limit (* 1024 1024))
(defconst omacs-rpc--logical-limit (* 64 1024 1024))
(defconst omacs-rpc--chunk-limit (* 256 1024))
(defconst omacs-rpc--delta-prefix (regexp-quote "{\"type\":\"subagent_event\""))
(defconst omacs-rpc--delta-pattern
  (concat "\"type\":\"message_update\",\"assistantMessageEvent\":{\"type\":\""
          "\\(?:text\\|thinking\\|toolcall\\)_delta\""))
(defconst omacs-rpc--invalid-utf8
  (format "[%c-%c%c-%c]" #xd800 #xdfff #x110000 #x3fffff))

(cl-defstruct (omacs-rpc--chunks (:constructor omacs-rpc--make-chunks))
  id count length (next 0) (received 0) parts)

(cl-defstruct (omacs-rpc--pending (:constructor omacs-rpc--make-pending))
  id command then else timeout serial timer stalled)

(cl-defstruct (omacs-rpc--connection (:constructor omacs-rpc--make-connection))
  process buffer stderr on-frame on-exit on-stalled on-error
  (input-limit omacs-rpc--input-limit) (logical-limit omacs-rpc--logical-limit)
  chunks broken receiving exit-event closed sending send-queue send-tail
  (scan-offset 0)
  (next-id 0) pending order stalled)

(defun omacs-rpc-live-p (connection)
  "Return non-nil while CONNECTION has a live process."
  (and connection
       (process-live-p (omacs-rpc--connection-process connection))))

(defun omacs-rpc--keep-live-buffer ()
  "Refuse to kill a live connection's receive buffer."
  (not (process-live-p (get-buffer-process (current-buffer)))))

(cl-defun omacs-rpc-start (&key name program args directory environment
                                on-frame on-exit on-stalled on-error)
  "Start PROGRAM with ARGS in DIRECTORY and return a connection.
Use NAME for the hidden buffers.  ENVIRONMENT overrides `process-environment'
when non-nil.  ON-FRAME receives one parsed frame.  ON-EXIT receives the exit
status description, including a stderr tail if available.  ON-STALLED receives
an unanswered command name on timeout, or nil when the header may clear.
ON-ERROR receives a fatal framing error before the process is killed."
  (let* ((default-directory (or directory default-directory))
         (process-environment (or environment process-environment))
         (buffer (generate-new-buffer (format " *omacs-rpc: %s*" name)))
         (stderr (generate-new-buffer (format " *omacs-stderr: %s*" name)))
         (connection (omacs-rpc--make-connection
                      :buffer buffer :stderr stderr :on-frame on-frame
                      :on-exit on-exit :on-stalled on-stalled :on-error on-error
                      :pending (make-hash-table :test #'equal))))
    (condition-case err
        (let ((process
               (make-process
                :name (format "omacs-%s" name) :buffer buffer :stderr stderr
                :command (cons program args) :connection-type 'pipe :noquery t
                :coding '(utf-8-unix . binary)
                :filter (lambda (_ chunk) (omacs-rpc--receive connection chunk))
                :sentinel (lambda (_ event) (omacs-rpc--sentinel connection event)))))
          (setf (omacs-rpc--connection-process connection) process)
          (with-current-buffer buffer
            (buffer-disable-undo)
            (add-hook 'kill-buffer-query-functions #'omacs-rpc--keep-live-buffer nil t))
          (when-let* ((pipe (get-buffer-process stderr)))
            (set-process-sentinel pipe #'ignore)
            (set-process-query-on-exit-flag pipe nil))
          (with-current-buffer stderr
            ;; Its pipe is independent, but closing it can break omp's writes.
            (buffer-disable-undo)
            (add-hook 'kill-buffer-query-functions
                      (lambda () (not (process-live-p process))) nil t))
          connection)
      (error
       (kill-buffer buffer)
       (kill-buffer stderr)
       (signal (car err) (cdr err))))))

(defun omacs-rpc--stderr-tail (connection)
  (when-let* ((buffer (omacs-rpc--connection-stderr connection))
              ((buffer-live-p buffer)))
    ;; The stderr pipe and stdout sentinel can be serviced in either order.
    (when-let* ((pipe (get-buffer-process buffer)))
      (let ((deadline (+ (float-time) 0.025)))
        (while (and (< (float-time) deadline) (accept-process-output pipe 0 nil 1)))))
    (with-current-buffer buffer
      (save-excursion
        (goto-char (point-max))
        (forward-line (if (bolp) -8 -7))
        (string-trim (buffer-substring-no-properties
                      (max (point) (- (point-max) 2048)) (point-max)))))))

(defun omacs-rpc--sentinel (connection event)
  (unless (omacs-rpc-live-p connection)
    (setf (omacs-rpc--connection-exit-event connection) (string-trim event))
    (unless (omacs-rpc--connection-receiving connection)
      (omacs-rpc--finish connection))))


(defun omacs-rpc--finish (connection)
  (when-let* ((event (omacs-rpc--connection-exit-event connection)))
    (setf (omacs-rpc--connection-exit-event connection) nil
          (omacs-rpc--connection-closed connection) t)
    (when (omacs-rpc--connection-chunks connection)
      (omacs-rpc--break connection "rpc chunk sequence interrupted by process exit"))
    (let ((pending (omacs-rpc--connection-order connection))
          (stderr (omacs-rpc--stderr-tail connection)))
      (clrhash (omacs-rpc--connection-pending connection))
      (setf (omacs-rpc--connection-order connection) nil
            (omacs-rpc--connection-send-queue connection) nil
            (omacs-rpc--connection-send-tail connection) nil)
      (dolist (request pending)
        (when-let* ((timer (omacs-rpc--pending-timer request)))
          (cancel-timer timer)))
      ;; Close the session first, so request failures cannot mistake process
      ;; death for a command rejection or dispatch more work to this process.
      (omacs-call-handler "process exit" (omacs-rpc--connection-on-exit connection)
                          (if (string-empty-p (or stderr "")) event
                            (concat event "\n" stderr)))
      (dolist (request pending)
        (omacs-call-handler (omacs-rpc--pending-command request)
                            (omacs-rpc--pending-else request) event nil)))
    (dolist (buffer (list (omacs-rpc--connection-buffer connection)
                          (omacs-rpc--connection-stderr connection)))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(defun omacs-rpc-close (connection)
  "Close CONNECTION's stdin and keep receiving until it exits."
  (when (and (omacs-rpc-live-p connection)
             (not (omacs-rpc--connection-closed connection)))
    (setf (omacs-rpc--connection-closed connection) t)
    (process-send-eof (omacs-rpc--connection-process connection))))

(defun omacs-rpc-kill (connection)
  "Kill CONNECTION's process without waiting for it to drain."
  (when (omacs-rpc-live-p connection)
    (delete-process (omacs-rpc--connection-process connection))))

(defun omacs-rpc--break (connection reason)
  (unless (omacs-rpc--connection-broken connection)
    (setf (omacs-rpc--connection-broken connection) t
          (omacs-rpc--connection-chunks connection) nil)
    (omacs-log "RPC protocol error: %s" reason)
    (omacs-call-handler "protocol error" (omacs-rpc--connection-on-error connection) reason)
    (omacs-rpc-kill connection)))

(defun omacs-rpc--parse-object ()
  (let ((frame (json-parse-buffer :object-type 'hash-table :array-type 'array
                                 :null-object nil :false-object nil)))
    (skip-chars-forward " \t\r\n")
    (unless (and (eobp) (hash-table-p frame))
      (signal 'omacs-rpc-error '("Expected one JSON object")))
    frame))

(defun omacs-rpc--drop-delta-p ()
  (let ((case-fold-search nil))
    (and (looking-at-p omacs-rpc--delta-prefix)
         (let ((start (point)))
           (save-excursion
             (and (re-search-forward omacs-rpc--delta-pattern
                                     (min (point-max) (+ start 200)) t)
                  (<= (- (position-bytes (point)) (position-bytes start)) 200)))))))

(defun omacs-rpc--decode-chunk (connection frame)
  (let* ((id (gethash "chunkId" frame))
         (index (gethash "index" frame))
         (count (gethash "count" frame))
         (length (gethash "byteLength" frame))
         (data (gethash "data" frame))
         (limit (omacs-rpc--connection-logical-limit connection)))
    (unless (and (stringp id) (<= 1 (length id) 128)
                 (integerp count) (<= 2 count (ceiling limit omacs-rpc--chunk-limit))
                 (natnump index) (< index count)
                 (integerp length) (<= (omacs-rpc--connection-input-limit connection)
                                       length limit)
                 (stringp data) (<= 1 (length data)
                                    (* 4 (ceiling omacs-rpc--chunk-limit 3))))
      (error "Invalid rpc chunk metadata"))
    (let* ((pending (or (omacs-rpc--connection-chunks connection)
                        (setf (omacs-rpc--connection-chunks connection)
                              (omacs-rpc--make-chunks :id id :count count :length length))))
           (bytes (base64-decode-string data)))
      (unless (and (<= 1 (length bytes) omacs-rpc--chunk-limit)
                   (equal data (base64-encode-string bytes t)))
        (error "Invalid rpc chunk payload"))
      (unless (and (equal id (omacs-rpc--chunks-id pending))
                   (= index (omacs-rpc--chunks-next pending))
                   (= count (omacs-rpc--chunks-count pending))
                   (= length (omacs-rpc--chunks-length pending)))
        (error "Interrupted or interleaved rpc chunk sequence"))
      (cl-incf (omacs-rpc--chunks-received pending) (length bytes))
      (when (> (omacs-rpc--chunks-received pending) length)
        (error "RPC chunk sequence exceeds its declared length"))
      (push bytes (omacs-rpc--chunks-parts pending))
      (when (= (cl-incf (omacs-rpc--chunks-next pending)) count)
        (unless (= (omacs-rpc--chunks-received pending) length)
          (error "RPC chunk sequence length mismatch"))
        (setf (omacs-rpc--connection-chunks connection) nil)
        (let ((text (decode-coding-string
                     (apply #'concat (nreverse (omacs-rpc--chunks-parts pending))) 'utf-8)))
          (when (string-match-p omacs-rpc--invalid-utf8 text)
            (error "Invalid UTF-8 in reassembled RPC frame"))
          (unless (with-temp-buffer
                    (insert (substring text 0 (min 200 (length text))))
                    (goto-char (point-min))
                    (omacs-rpc--drop-delta-p))
            (let ((result (json-parse-string text :object-type 'hash-table :array-type 'array
                                            :null-object nil :false-object nil)))
              (unless (and (hash-table-p result) (not (equal (gethash "type" result) "rpc_chunk")))
                (error "Expected a non-chunk object after reassembly"))
              result)))))))

(defun omacs-rpc--decode-line (connection end)
  (let (frame dropped)
    (let ((begin (point)))
      (condition-case nil
          (save-restriction
            (narrow-to-region begin end)
            (if (omacs-rpc--drop-delta-p)
                (setq dropped t)
              (setq frame (omacs-rpc--parse-object))))
        (error (omacs-log "Skipping malformed RPC line (%d bytes)"
                          (- (position-bytes end) (position-bytes begin))))))
    (cond
     ((equal (omacs-get frame "type") "rpc_chunk")
      (condition-case err
          (omacs-rpc--decode-chunk connection frame)
        (omacs-rpc-error (omacs-rpc--break connection "Malformed reassembled RPC frame"))
        (error (omacs-rpc--break connection
                                (if (eq (car err) 'error) (cadr err)
                                  "Malformed RPC chunk")))))
     ((omacs-rpc--connection-chunks connection)
      (omacs-rpc--break connection "RPC chunk sequence interrupted"))
     ((not dropped) frame))))

(defun omacs-rpc--receive (connection chunk)
  (with-current-buffer (omacs-rpc--connection-buffer connection)
    (let ((inhibit-read-only t))
      (goto-char (point-max))
      (insert chunk)
      ;; process-send-string may run this filter recursively under pressure.
      ;; The outer drain owns parsing and dispatch, the nested one only appends.
      (unless (omacs-rpc--connection-receiving connection)
        (setf (omacs-rpc--connection-receiving connection) t)
        (unwind-protect
            (let ((begin (point-min))
                  (scan (+ (point-min) (omacs-rpc--connection-scan-offset connection)))
                  end)
              (while (and (not (omacs-rpc--connection-broken connection))
                          (progn (goto-char scan) (setq end (search-forward "\n" nil t))))
                (if (> (- (position-bytes (1- end)) (position-bytes begin))
                       (omacs-rpc--connection-logical-limit connection))
                    (omacs-rpc--break connection "RPC line exceeds the logical frame limit")
                  (goto-char begin)
                  (let* ((pending (omacs-rpc--connection-chunks connection))
                         (bytes (if pending (omacs-rpc--chunks-length pending)
                                  (- (position-bytes end) (position-bytes begin))))
                         (frame (omacs-rpc--decode-line connection (1- end))))
                    (setq begin end
                          scan end)
                    (when frame (omacs-rpc--dispatch connection frame bytes)))))
              (when (> (- (position-bytes (point-max)) (position-bytes begin))
                       (omacs-rpc--connection-logical-limit connection))
                (omacs-rpc--break connection "RPC line exceeds the logical frame limit"))
              ;; After a failed search the remaining bytes contain no LF, and
              ;; need not be scanned again when the next fragment arrives.
              (setf (omacs-rpc--connection-scan-offset connection) (- (point-max) begin))
              (delete-region (point-min) begin))
          (setf (omacs-rpc--connection-receiving connection) nil)
          (omacs-rpc--finish connection))))))

(defun omacs-rpc--log-frame (direction type bytes frame)
  (let ((sensitive (or (member type '("extension_ui_response" "extension_ui_request"
                                       "host_tool_result" "host_uri_result" "login"))
                       (and (equal type "response")
                            (member (omacs-get frame "command") '("login" "parse"))))))
    (if (and omacs-debug (not sensitive) (<= bytes 4096))
        (omacs-log "RPC %s %s (%d bytes): %S" direction type bytes frame)
      (omacs-log "RPC %s %s (%d bytes)" direction type bytes))))

(defun omacs-rpc--process-ready (connection frame)
  (when-let* ((maximum (gethash "maxFrameBytes" frame))
              ((and (natnump maximum) (> maximum 0))))
    (setf (omacs-rpc--connection-input-limit connection)
          (min maximum omacs-rpc--input-limit)))
  (when-let* ((maximum (gethash "maxReassembledFrameBytes" frame))
              ((and (natnump maximum) (> maximum 0))))
    (setf (omacs-rpc--connection-logical-limit connection)
          (min maximum omacs-rpc--logical-limit))))

(defun omacs-rpc--dispatch (connection frame bytes)
  (let* ((type (gethash "type" frame))
         (request (and (equal type "response")
                       (gethash (gethash "id" frame)
                                (omacs-rpc--connection-pending connection)))))
    (omacs-rpc--log-frame "recv" type bytes frame)
    (when (equal type "ready")
      (omacs-rpc--process-ready connection frame))
    (if request
        (omacs-rpc--respond connection request frame)
      (omacs-call-handler type (omacs-rpc--connection-on-frame connection) frame))))

(defun omacs-rpc--encode (connection frame)
  (let ((line (concat (json-serialize frame :null-object :null :false-object :false)
                      "\n")))
    (when (> (string-bytes line) (omacs-rpc--connection-input-limit connection))
      (signal 'omacs-rpc-frame-too-large nil))
    line))

(defun omacs-rpc--send-line (connection line frame &optional before-write)
  (unless (and (omacs-rpc-live-p connection)
               (not (omacs-rpc--connection-closed connection)))
    (signal 'omacs-rpc-error '("Connection is closed")))
  (let ((node (list line)))
    (if-let* ((tail (omacs-rpc--connection-send-tail connection)))
        (setcdr tail node)
      (setf (omacs-rpc--connection-send-queue connection) node))
    (setf (omacs-rpc--connection-send-tail connection) node))
  (omacs-rpc--log-frame "send" (plist-get frame :type) (string-bytes line) frame)
  (if (omacs-rpc--connection-sending connection)
      (when before-write (funcall before-write))
    (setf (omacs-rpc--connection-sending connection) t)
    (unwind-protect
        (progn
          (when before-write (funcall before-write))
          (while (omacs-rpc--connection-send-queue connection)
            (let ((next (pop (omacs-rpc--connection-send-queue connection))))
              (unless (omacs-rpc--connection-send-queue connection)
                (setf (omacs-rpc--connection-send-tail connection) nil))
              (process-send-string (omacs-rpc--connection-process connection) next))))
      (setf (omacs-rpc--connection-sending connection) nil))))

(defun omacs-rpc-send (connection frame)
  "Send JSON plist FRAME as a single line over CONNECTION."
  (omacs-rpc--send-line connection (omacs-rpc--encode connection frame) frame))

(defun omacs-rpc--wait-limit (command params)
  (cond ((member command '("bash" "compact" "handoff" "export_html")) nil)
        ((and (member command '("prompt" "abort_and_prompt"))
              (stringp (plist-get params :message))
              (let ((case-fold-search nil))
                (string-match-p "\\`/\\(?:compact\\|handoff\\|export\\)\\(?:[[:space:]:]\\|\\'\\)"
                                (plist-get params :message))))
         nil)
        ((member command '("navigate_tree" "login")) 600)
        ((equal command "predict_word") 155)
        (t 30)))

(defun omacs-rpc--refresh-stalled (connection)
  (let ((old (omacs-rpc--connection-stalled connection))
        (new (cl-find-if #'omacs-rpc--pending-stalled
                         (omacs-rpc--connection-order connection))))
    (unless (eq old new)
      (setf (omacs-rpc--connection-stalled connection) new)
      (omacs-call-handler "request timeout" (omacs-rpc--connection-on-stalled connection)
                          (and new (omacs-rpc--pending-command new))))))

(defun omacs-rpc--stall (connection request)
  (setf (omacs-rpc--pending-stalled request) t)
  (omacs-rpc--refresh-stalled connection))

(defun omacs-rpc--arm-waits (connection)
  (let ((blocked nil))
    (dolist (request (omacs-rpc--connection-order connection))
      (let ((timeout (omacs-rpc--pending-timeout request)))
        (when (and timeout (not blocked) (not (omacs-rpc--pending-timer request)))
          (setf (omacs-rpc--pending-timer request)
                (run-at-time timeout nil #'omacs-rpc--stall connection request))))
      (when (omacs-rpc--pending-serial request)
        (setq blocked t)))))

(defun omacs-rpc--remove-pending (connection request)
  (remhash (omacs-rpc--pending-id request) (omacs-rpc--connection-pending connection))
  (setf (omacs-rpc--connection-order connection)
        (delq request (omacs-rpc--connection-order connection)))
  (when-let* ((timer (omacs-rpc--pending-timer request)))
    (cancel-timer timer))
  (omacs-rpc--arm-waits connection)
  (omacs-rpc--refresh-stalled connection))

(defun omacs-rpc--respond (connection request frame)
  (omacs-rpc--remove-pending connection request)
  (let ((command (omacs-rpc--pending-command request)))
    (if (gethash "success" frame)
        (omacs-call-handler command (omacs-rpc--pending-then request)
                            (gethash "data" frame) frame)
      (omacs-call-handler command (omacs-rpc--pending-else request)
                          (gethash "error" frame) frame))))

(defun omacs-rpc--command-frame (command params number)
  (append (list :id (format "omacs-%d" number) :type command) params))

(defun omacs-rpc-check-command-size (connection command params)
  "Signal if COMMAND with PARAMS would exceed CONNECTION's input limit."
  (omacs-rpc--encode connection
                     (omacs-rpc--command-frame
                      command params (1+ (omacs-rpc--connection-next-id connection)))))

(cl-defun omacs-rpc-request (connection command params &key then else before-send startup)
  "Send COMMAND with plist PARAMS over CONNECTION and return its request id.
THEN receives (DATA RESPONSE), ELSE receives (MESSAGE RESPONSE).
On process exit RESPONSE is nil; a later duplicate response goes to ON-FRAME.
Call BEFORE-SEND with the id after registration and before writing bytes.
Non-nil STARTUP exempts the command from the ordinary wait limit."
  (let* ((frame (omacs-rpc--command-frame
                 command params (cl-incf (omacs-rpc--connection-next-id connection))))
         (id (plist-get frame :id))
         (line (omacs-rpc--encode connection frame))
         (request (omacs-rpc--make-pending
                   :id id :command command :then then :else else
                   :timeout (unless startup (omacs-rpc--wait-limit command params))
                   ;; These commands dispatch behind the serial queue but
                   ;; don't hold it while their answer is pending.
                   :serial (not (member command '("bash" "prompt" "abort_and_prompt"
                                                  "steer_subagent" "predict_word"))))))
    (puthash id request (omacs-rpc--connection-pending connection))
    (setf (omacs-rpc--connection-order connection)
          (nconc (omacs-rpc--connection-order connection) (list request)))
    (omacs-rpc--arm-waits connection)
    (condition-case err
        (omacs-rpc--send-line connection line frame
                              (when before-send (lambda () (funcall before-send id))))
      (error
       (omacs-rpc--remove-pending connection request)
       (signal (car err) (cdr err))))
    id))

(provide 'omacs-rpc)
;;; omacs-rpc.el ends here
