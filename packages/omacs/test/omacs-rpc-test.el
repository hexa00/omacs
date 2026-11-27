;;; omacs-rpc-test.el --- JSONL and request transport tests  -*- lexical-binding: t; -*-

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

;; Exercise input fragmentation, strict chunk framing, raw sub-agent frame
;; filtering, UTF-8 and JSON value conventions, and concurrent request waits.

;;; Code:

(require 'omacs-test)

(cl-defmacro omacs-rpc-test--decoder ((connection frames &optional broken) &rest body)
  (declare (indent 1))
  `(with-temp-buffer
     (let* (,frames ,@(when broken (list broken))
            (,connection (omacs-rpc--make-connection
                          :buffer (current-buffer) :pending (make-hash-table :test #'equal)
                          :on-frame (lambda (frame) (push frame ,frames))
                          :on-error ,(when broken `(lambda (reason) (setq ,broken reason))))))
       ,@body)))

(ert-deftest omacs-rpc-test-fragments-and-values ()
  (omacs-rpc-test--decoder (connection frames)
    (omacs-rpc--receive connection "{\"type\":\"first\",\"va")
    (should-not frames)
    (dolist (ch (string-to-list "lues\":[true,false,null,{\"text\":\"a\\nb\"}]}\n"))
      (omacs-rpc--receive connection (char-to-string ch)))
    (should (equal (omacs-get (car frames) "values" 3 "text") "a\nb"))
    (should (eq (omacs-get (car frames) "values" 0) t))
    (should-not (omacs-get (car frames) "values" 1))
    (should-not (omacs-get (car frames) "values" 2))
    (should-not (omacs-get (car frames) "values" -1))
    (should (equal (omacs-rpc--encode connection '(:type "send" :flags [t :false :null]))
                   "{\"type\":\"send\",\"flags\":[true,false,null]}\n"))))

(ert-deftest omacs-rpc-test-bad-lines-and-handlers-are-isolated ()
  (omacs-rpc-test--decoder (connection frames)
    (setf (omacs-rpc--connection-on-frame connection)
          (lambda (frame)
            (when (gethash "fail" frame) (error "Fail this handler"))
            (push (gethash "type" frame) frames)))
    (omacs-rpc--receive connection
                        "garbage\n{\"type\":\"bad\"}{}\n[]\n{\"type\":\"rejected\",\"fail\":true}\n{\"type\":\"last\"}\n")
    (should (equal frames '("last")))))

(ert-deftest omacs-rpc-test-drop-real-child-delta-but-parse-reordered-frame ()
  (let ((line (with-temp-buffer
                (insert-file-contents (expand-file-name "raw/subagent-events.stdout"
                                                        omacs-test-fixture-directory))
                (goto-char (point-min))
                (re-search-forward "^{\"type\":\"subagent_event\".*\"type\":\"text_delta\"" nil t)
                (buffer-substring-no-properties (line-beginning-position) (line-end-position)))))
    (omacs-rpc-test--decoder (connection frames)
      (omacs-rpc--receive connection (concat line "\n"))
      (should-not frames)
      (let* ((frame (json-parse-string line))
             (reordered (json-serialize (list :payload (gethash "payload" frame)
                                               :type "subagent_event"))))
        (omacs-rpc--receive connection (concat reordered "\n"))
        (should (equal (omacs-get (car frames) "payload" "event" "assistantMessageEvent" "type")
                       "text_delta"))))))

(defun omacs-rpc-test--chunk (id index count length bytes)
  (concat (json-serialize (list :type "rpc_chunk" :chunkId id :index index :count count
                                :byteLength length :data (base64-encode-string bytes t)))
          "\n"))

(ert-deftest omacs-rpc-test-chunk-round-trip-splits-utf8-codepoint ()
  (omacs-rpc-test--decoder (connection frames broken)
    (let* ((prefix "{\"type\":\"message\",\"text\":\"")
           (limit omacs-rpc--chunk-limit)
           (text (concat (make-string (- limit (length prefix) 2) ?x) "🙂"
                         (make-string (* 4 limit) ?y)))
           (bytes (encode-coding-string (concat prefix text "\"}") 'utf-8))
           (count (ceiling (length bytes) limit)))
      (dotimes (i count)
        (omacs-rpc--receive connection
                            (omacs-rpc-test--chunk "rpc-1" i count (length bytes)
                                                   (substring bytes (* i limit)
                                                              (min (length bytes) (* (1+ i) limit)))))
        (should (eq (not frames) (< (1+ i) count))))
      (should-not broken)
      (should (equal text (gethash "text" (car frames)))))))

(ert-deftest omacs-rpc-test-drop-chunked-child-delta ()
  (omacs-rpc-test--decoder (connection frames broken)
    (let* ((limit omacs-rpc--chunk-limit)
           (prefix "{\"type\":\"subagent_event\",\"payload\":{\"event\":{\"type\":\"message_update\",\"assistantMessageEvent\":{\"type\":\"text_delta\",\"delta\":\"")
           (bytes (concat prefix (make-string (* 4 limit) ?x) "\"}}}}"))
           (count (ceiling (length bytes) limit)))
      (dotimes (i count)
        (omacs-rpc--receive
         connection (omacs-rpc-test--chunk "child" i count (length bytes)
                                          (substring bytes (* i limit)
                                                     (min (length bytes) (* (1+ i) limit))))))
      (should-not frames)
      (should-not broken)
      (omacs-rpc--receive connection "{\"type\":\"next\"}\n")
      (should (equal (omacs-get (car frames) "type") "next")))))

(ert-deftest omacs-rpc-test-refuses-oversized-intact-lines ()
  (dolist (complete '(nil t))
    (omacs-rpc-test--decoder (connection frames broken)
      (setf (omacs-rpc--connection-logical-limit connection) 64)
      (let ((body (make-string 40 ?é)))
        (if complete
            (omacs-rpc--receive connection (concat "{\"type\":\"wide\",\"text\":\"" body "\"}\n"))
          (omacs-rpc--receive connection "{\"type\":\"wide\",\"text\":\"")
          (should-not broken)
          (omacs-rpc--receive connection body)))
      (should (string-match-p "logical frame limit" broken))
      (should-not frames))))

(ert-deftest omacs-rpc-test-log-retains-latest-bounded-records ()
  (let ((existing (get-buffer "*omacs-log*"))
        (omacs--log-max-lines 3)
        (omacs--log-max-line-length 20))
    (unwind-protect
        (progn
          (when existing (with-current-buffer existing (rename-buffer " *omacs-log test saved*" t)))
          (dolist (text '("expired" "remaining" "line\r\nbreak" "01234567890123456789 oversized"))
            (omacs-log "%s" text))
          (with-current-buffer "*omacs-log*"
            (should (= (count-lines (point-min) (point-max)) 3))
            (should-not (string-match-p "expired\\|oversized" (buffer-string)))
            (should (string-match-p "remaining\\|line break" (buffer-string)))
            (should (string-match-p "01234567890123456789…" (buffer-string)))))
      (when-let* ((test-log (get-buffer "*omacs-log*"))) (kill-buffer test-log))
      (when existing (with-current-buffer existing (rename-buffer "*omacs-log*"))))))

(ert-deftest omacs-rpc-test-invalid-or-interrupted-chunks-never-dispatch ()
  (let* ((prefix (omacs-rpc-test--chunk "a" 0 2 10 "{\"type"))
         (cases (list (list (omacs-rpc-test--chunk "" 0 2 10 "a"))
                      (list (omacs-rpc-test--chunk "a" 1 2 10 "a"))
                      (list (omacs-rpc-test--chunk "a" 0 1 10 "a"))
                      (list (omacs-rpc-test--chunk "a" 0 257 10 "a"))
                      (list (omacs-rpc-test--chunk "a" 0 2 (1+ omacs-rpc--logical-limit) "a"))
                      (list prefix "{\"type\":\"interrupted\"}\n")
                      (list prefix (omacs-rpc-test--chunk "b" 1 2 10 "bcd}"))
                      (list prefix (omacs-rpc-test--chunk "a" 1 3 10 "bcd}"))
                      (list prefix (omacs-rpc-test--chunk "a" 1 2 11 "bcd}"))
                      (list prefix (omacs-rpc-test--chunk "a" 1 2 10 "bcd}}"))
                      (list prefix (omacs-rpc-test--chunk "a" 1 2 10 "bcd"))
                      (list prefix (omacs-rpc-test--chunk "a" 1 2 10 (unibyte-string 192 175 34 125))))))
    (dolist (lines cases)
      (omacs-rpc-test--decoder (connection frames broken)
        (setf (omacs-rpc--connection-input-limit connection) 2)
        (dolist (line lines) (omacs-rpc--receive connection line))
        (should broken)
        (should-not frames)))))

(ert-deftest omacs-rpc-test-utf8-pipe-and-encoded-input-limit ()
  (let* (frames
         (connection (omacs-rpc-start :name "test" :program "cat"
                                      :on-frame (lambda (frame) (push frame frames)))))
    (unwind-protect
        (progn
          (should-not (kill-buffer (omacs-rpc--connection-buffer connection)))
          (should-not (kill-buffer (omacs-rpc--connection-stderr connection)))
          (omacs-rpc-send connection '(:type "echo" :text "é漢🙂"))
          (should (omacs-test-wait-until (lambda () frames)))
          (should (equal (omacs-get (car frames) "text") "é漢🙂"))
          (should-error (omacs-rpc-send connection (list :type "too-large" :text (make-string 524288 ?é)))
                        :type 'omacs-rpc-frame-too-large)
          (omacs-rpc-close connection)
          (should (omacs-test-wait-until (lambda () (not (omacs-rpc-live-p connection)))))
          (should (= (length frames) 1)))
      (omacs-rpc-kill connection))))

(ert-deftest omacs-rpc-test-correlation-and-serial-stall ()
  (let* (events data late
         (connection (omacs-rpc-start :name "test" :program "cat"
                                      :on-stalled (lambda (command) (push command events))
                                      :on-frame (lambda (frame)
                                                  (when (equal (gethash "type" frame) "response")
                                                    (push frame late))))))
    (unwind-protect
        (cl-letf (((symbol-function 'omacs-rpc--wait-limit) (lambda (&rest _) 0.05)))
          (let* ((id-a (omacs-rpc-request connection "get_state" nil))
                 (id-b (omacs-rpc-request connection "navigate_tree" nil
                                           :then (lambda (value _) (setq data value)))))
            (should (omacs-test-wait-until (lambda () events)))
            (should (equal events '("get_state")))
            (omacs-rpc-send connection (list :type "response" :id id-a :success t))
            (should (omacs-test-wait-until (lambda () (equal (car events) "navigate_tree"))))
            (omacs-rpc-send connection (list :type "response" :id id-b :command "unmatched-name"
                                             :success t :data '(:message "accepted")))
            (omacs-rpc-send connection (list :type "response" :id id-b :command "unmatched-name"
                                             :success :false :error "second response"))
            (should (omacs-test-wait-until (lambda () late)))
            (should (equal (omacs-get data "message") "accepted"))
            (should (equal (omacs-get (car late) "error") "second response"))
            (should (equal events '(nil "navigate_tree" nil "get_state")))))
      (omacs-rpc-kill connection))))

(ert-deftest omacs-rpc-test-long-slash-prompts-do-not-stall ()
  (let* (stalls
         (limit (symbol-function 'omacs-rpc--wait-limit))
         (connection (omacs-rpc-start :name "slash-wait" :program "cat"
                                      :on-stalled (lambda (command) (push command stalls)))))
    (unwind-protect
        (cl-letf (((symbol-function 'omacs-rpc--wait-limit)
                   (lambda (&rest args) (when (apply limit args) 0.05))))
          (let ((ids (mapcar (lambda (text)
                               (omacs-rpc-request connection "prompt" (list :message text)))
                             '("/compact" "/handoff instructions" "/export:notes" "/compactly"))))
            (should (omacs-test-wait-until (lambda () stalls)))
            (dolist (id ids)
              (omacs-rpc-send connection (list :type "response" :id id :success t)))
            (should (omacs-test-wait-until (lambda () (and stalls (null (car stalls))))))
            (should (equal stalls '(nil "prompt")))))
      (omacs-rpc-kill connection))))

(ert-deftest omacs-rpc-test-exit-fails-pending-request-and-keeps-stderr-tail ()
  (skip-unless (file-executable-p "/bin/sh"))
  (let* (events
         (connection
          (omacs-rpc-start
           :name "stderr-test" :program "/bin/sh"
           :args '("-c" "IFS= read -r request
for n in 0 1 2 3 4 5 6 7 8 9; do printf 'stderr-%s\\n' \"$n\" >&2; done
printf 'last line without newline' >&2
exit 73")
           :on-exit (lambda (description) (push description events)))))
    (unwind-protect
        (progn
          (omacs-rpc-request connection "get_state" nil
                             :else (lambda (description response)
                                     (push (list description response) events)))
          (should (omacs-test-wait-until (lambda () (= (length events) 2))))
          (let ((failure (car events)) (exit (cadr events)))
            (should-not (cadr failure))
            (should (string-search "73" (car failure)))
            (should (string-prefix-p (concat (car failure) "\nstderr-3\n") exit))
            (should (string-suffix-p "stderr-9\nlast line without newline" exit))))
      (omacs-rpc-kill connection))))

(provide 'omacs-rpc-test)
;;; omacs-rpc-test.el ends here
