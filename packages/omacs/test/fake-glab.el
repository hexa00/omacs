;;; fake-glab.el --- Replay glab API calls in batch Emacs -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Antoine Tremblay
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; OMACS_FAKE_GLAB_SCRIPT is a JSON array with one entry per request, drawn
;; from test/fixtures/mr-gitlab-captures.json or built by the test.  An entry
;; names method, path, optional request JSON, and HTTP status/response/headers.
;; A pages array supplies multiple responses; raw-response overrides body JSON.
;; Entries can set stderr, exit, cut (bytes to remove), or hang.  Select HTTP
;; error exit behavior with OMACS_FAKE_GLAB_VERSION (1.36.0 or 1.135.0).
;; OMACS_FAKE_GLAB_LOG records requests before emitting output or hanging.

;;; Code:

(require 'cl-lib)
(require 'pcase)
(require 'subr-x)

(defun fake-glab--parse (json)
  (json-parse-string json :null-object nil :false-object :false))

(defun fake-glab--equal (left right)
  "Compare JSON LEFT and RIGHT independently of object key order."
  (cond
   ((hash-table-p left)
    (and (hash-table-p right)
         (= (hash-table-count left) (hash-table-count right))
         (cl-loop for key being the hash-keys of left using (hash-values value)
                  always (fake-glab--equal value (gethash key right :absent)))))
   ((vectorp left)
    (and (vectorp right) (= (length left) (length right))
         (cl-loop for a across left for b across right always (fake-glab--equal a b))))
   (t (equal left right))))

(defun fake-glab--write (bytes file)
  "Append BYTES unchanged to FILE, including when FILE is a pipe."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert bytes)
    (let ((coding-system-for-write 'no-conversion)
          (write-region-inhibit-fsync t))
      (write-region nil nil file t 'silent))))

(defun fake-glab--stderr (message)
  (fake-glab--write (encode-coding-string (concat message "\n") 'utf-8-unix) "/dev/stderr"))

(defun fake-glab--bad-arguments ()
  (fake-glab--stderr "usage: fake-glab api [-X METHOD] PATH --include [--paginate] [--input - -H HEADER]")
  (kill-emacs 2))

(defun fake-glab--args (argv)
  (unless (equal (pop argv) "api")
    (fake-glab--bad-arguments))
  (let ((method "GET") path include input headers)
    (while argv
      (pcase (pop argv)
        ("-X" (setq method (or (pop argv) (fake-glab--bad-arguments))))
        ("--include" (setq include t))
        ("--paginate" nil)
        ("--input"
         (unless (equal (pop argv) "-")
           (fake-glab--bad-arguments))
         (setq input t))
        ("-H" (push (or (pop argv) (fake-glab--bad-arguments)) headers))
        (arg (if (or path (string-prefix-p "-" arg))
                 (fake-glab--bad-arguments)
               (setq path arg)))))
    (unless (and include path)
      (fake-glab--bad-arguments))
    (list method path input headers)))

(defun fake-glab--env ()
  (let ((environment (make-hash-table :test #'equal)))
    (dolist (key '("GITLAB_HOST" "GLAB_NO_PROMPT" "GLAB_CHECK_UPDATE"
                   "GLAB_SEND_TELEMETRY" "GLAB_PAGER" "NO_COLOR"))
      (puthash key (getenv key) environment))
    environment))

(defun fake-glab--record (argv method path body text)
  (let* ((log (getenv "OMACS_FAKE_GLAB_LOG"))
         (index (if (file-exists-p log)
                    (with-temp-buffer
                      (insert-file-contents-literally log)
                      (count-lines (point-min) (point-max)))
                  0)))
    (fake-glab--write
     (concat (json-serialize `((argv . ,(vconcat argv)) (method . ,method) (path . ,path)
                              (body . ,body) (stdin . ,text)
                              (cwd . ,(directory-file-name (file-truename default-directory)))
                              (pid . ,(emacs-pid)) (env . ,(fake-glab--env)))
                            :null-object nil :false-object :false)
             "\n")
     log)
    index))

(defun fake-glab--response (reply)
  (let ((status (gethash "status" reply)) headers)
    (when-let* ((fields (gethash "headers" reply)))
      (maphash (lambda (name value) (push (format "%s: %s\r\n" name value) headers)) fields))
    (concat
     (encode-coding-string
      (concat (format "HTTP/1.1 %d %s\n" status
                      (pcase status
                        (200 "OK") (201 "Created") (204 "No Content")
                        (400 "Bad Request") (401 "Unauthorized") (403 "Forbidden")
                        (404 "Not Found") (409 "Conflict") (422 "Unprocessable Entity")
                        (429 "Too Many Requests") (500 "Internal Server Error") (_ "")))
              (apply #'concat (nreverse headers)) "\r\n")
      'utf-8-unix)
     (unless (= status 204)
       (let ((raw (gethash "raw-response" reply)))
         (if raw
             (encode-coding-string raw 'utf-8-unix)
           (json-serialize (gethash "response" reply) :null-object nil :false-object :false)))))))

(defun fake-glab--main (argv)
  (pcase-let* ((`(,method ,path ,input ,headers) (fake-glab--args argv))
               (text (with-temp-buffer
                       (set-buffer-multibyte nil)
                       (insert-file-contents-literally "/dev/stdin")
                       (decode-coding-string (buffer-string) 'utf-8-unix)))
               (body (unless (string-empty-p text) (fake-glab--parse text)))
               (entries (with-temp-buffer
                          (let ((coding-system-for-read 'utf-8-unix))
                            (insert-file-contents (getenv "OMACS_FAKE_GLAB_SCRIPT")))
                          (json-parse-buffer :null-object nil :false-object :false)))
               (index (fake-glab--record argv method path body text))
               (entry (and (< index (length entries)) (aref entries index))))
    (unless entry
      (fake-glab--stderr (format "unexpected extra request: %s %s" method path))
      (kill-emacs 1))
    (unless (and (equal method (gethash "method" entry))
                 (equal path (gethash "path" entry))
                 (fake-glab--equal body (gethash "request" entry))
                 (eq input (not (string-empty-p text)))
                 (equal headers (and input '("Content-Type: application/json"))))
      (fake-glab--stderr (format "request %d differs from fixture: %s %s" (1+ index) method path))
      (kill-emacs 1))
    (when-let* ((message (gethash "stderr" entry)))
      (fake-glab--stderr message))
    (let* ((pages (or (gethash "pages" entry) (and (gethash "status" entry) (list entry))))
           (output (mapconcat #'fake-glab--response pages
                              (if (eq t (gethash "adjacent" entry)) "" "\n")))
           (cut (or (gethash "cut" entry) 0)))
      (when (> (length output) cut)
        (fake-glab--write (substring output 0 (- (length output) cut)) "/dev/stdout"))
      (when (eq t (gethash "hang" entry))
        (while t (sleep-for 3600)))
      (or (gethash "exit" entry)
          (if (and (not (equal (getenv "OMACS_FAKE_GLAB_VERSION") "1.36.0"))
                   (cl-some (lambda (page) (not (<= 200 (gethash "status" page) 299))) pages))
              1
            0)))))

(kill-emacs (fake-glab--main (cdr command-line-args-left)))

;;; fake-glab.el ends here
