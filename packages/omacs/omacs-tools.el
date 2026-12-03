;;; omacs-tools.el --- Render transcript tool cards  -*- lexical-binding: t; -*-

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

;; `omacs-tools-element' makes a lazy transcript card from a tool call.
;; `omacs-tools-sync-element' updates it and tells the view what to redraw.
;; `omacs-tools-file' returns the primary file and line represented by a call.

;;; Code:

(require 'omacs)
(require 'omacs-session)
(require 'omacs-transcript)
(require 'omacs-files)
(require 'omacs-form)
(require 'omacs-markdown)
(require 'browse-url)
(require 'cl-lib)
(require 'diff-mode)
(require 'json)
(require 'seq)
(require 'subr-x)

(declare-function omacs-dialog-insert-request "omacs-dialog" (request))
(declare-function omacs-dialog-answer "omacs-dialog" (request))
(declare-function omacs-dialog-request-state "omacs-dialog" (request))
(declare-function omacs-dialog-request-title "omacs-dialog" (request))
(declare-function omacs-dialog-request-seconds-left "omacs-dialog" (request))
(declare-function omacs-review-call "omacs-review" (session call))
(declare-function omacs-agents-open "omacs-agents" (session agent-id))
(declare-function omacs-agents-children "omacs-agents" (session call-id))
(declare-function omacs-agents-seed-task "omacs-agents" (session call))
(declare-function omacs-agent-id "omacs-agents" (agent))
(declare-function omacs-agent-type "omacs-agents" (agent))
(declare-function omacs-agent-status "omacs-agents" (agent))
(declare-function omacs-agent-tool-count "omacs-agents" (agent))
(declare-function omacs-agent-tokens "omacs-agents" (agent))
(declare-function omacs-agent-cost "omacs-agents" (agent))
(declare-function omacs-agent-activity "omacs-agents" (agent))
(declare-function omacs-agent-description "omacs-agents" (agent))
(declare-function omacs-agent-report "omacs-agents" (agent))

(defface omacs-tools-name
  '((t :inherit font-lock-function-name-face))
  "Face for the tool name column."
  :group 'omacs)

(defface omacs-tools-detail
  '((t :inherit shadow))
  "Face for tool metrics and line numbers."
  :group 'omacs)

(cl-defstruct (omacs-tools--card (:constructor omacs-tools--make-card))
  session name caption status started request request-state request-seconds auto-open body-key
  edit-source edit-files children)

(defun omacs-tools--text (value)
  (and (stringp value) (not (string-empty-p value)) value))

(defun omacs-tools--short (value)
  ;; Bound both scanning and display of paths, commands and generic scalars.
  (when (stringp value)
    (let* ((end (min 120 (length value)))
           (line (replace-regexp-in-string "[[:space:]]+" " " (substring value 0 end))))
      (if (< end (length value)) (concat line "…") line))))

(defun omacs-tools--join (&rest parts)
  (string-join (delq nil parts) " · "))

(defun omacs-tools--argument (call key)
  (omacs-get (omacs-tool-call-args call) key))

(defun omacs-tools--result (call)
  (or (omacs-tool-call-result call) (omacs-tool-call-partial call)))

(defun omacs-tools--details (call)
  (omacs-get (omacs-tools--result call) "details"))

(defun omacs-tools--cwd (session)
  (or (and session (omacs-session-cwd session)) default-directory))

(defun omacs-tools--local-path (name cwd)
  (when (and (omacs-local-file-name-p name) (omacs-local-file-name-p cwd))
    (let ((file (expand-file-name name cwd)))
      (and (omacs-local-file-name-p file) file))))

(defun omacs-tools--display-path (name cwd)
  (when (omacs-tools--text name)
    (let ((directory (file-name-as-directory cwd)))
      (omacs-tools--short
       (if (and (file-name-absolute-p name) (string-prefix-p directory name))
           (substring name (length directory))
         name)))))

(defconst omacs-tools--read-line-chunk
  "\\(?:-\\([0-9]+\\)\\|L?\\([0-9]+\\)\\(?:\\(\\.\\.\\|[-+]\\)L?\\([0-9]*\\)\\)?\\)")

(defun omacs-tools--read-selector (name &optional total)
  ;; Recognize the path's line selectors without guessing a file from a URI.
  ;; Other selectors use the result's resolved path and displayed line.
  (when (and (stringp name) (not (string-match-p "://" name))
             (string-match "\\`\\(.*?\\):\\(?:raw:\\)?\\([^:]+\\)\\(?::raw\\)?\\'" name))
    (let* ((path (match-string 1 name))
           (range (match-string 2 name))
           (chunks (split-string range ","))
           first last)
      (catch 'invalid
        (dolist (chunk chunks)
          (unless (string-match (concat "\\`" omacs-tools--read-line-chunk "\\'") chunk)
            (throw 'invalid (when (member (downcase range) '("raw" "conflicts" "img")) (list path))))
          (let* ((tail (match-string 1 chunk))
                 (start (if tail (and total (max 1 (1+ (- total (string-to-number tail)))))
                          (string-to-number (match-string 2 chunk))))
                 (separator (match-string 3 chunk))
                 (number (omacs-tools--text (match-string 4 chunk)))
                 (end (cond (tail total)
                            ((equal separator "+") (and number (+ start (string-to-number number) -1)))
                            (separator (if number (string-to-number number) total))
                            (t start))))
            (when (and start (or (not first) (< start first)))
              (setq first start))
            (setq last end)))
        (list path first last range)))))

(defun omacs-tools--read-path (call details)
  (let ((source (omacs-get details "meta" "source"))
        (argument (omacs-tools--argument call "path")))
    (or (omacs-get details "resolvedPath")
        (omacs-get details "displayTarget")
        (and (equal (omacs-get source "type") "path") (omacs-get source "value"))
        (car (omacs-tools--read-selector argument))
        argument)))

(defun omacs-tools--edit-source (call previous)
  (if (omacs-tool-call-result call)
      (omacs-get (omacs-tool-call-result call) "details")
    (let* ((update (omacs-tool-call-preview call))
           (current (omacs-get update "generation"))
           (earlier (omacs-get previous "generation")))
      (if (and (numberp current) (numberp earlier) (< current earlier)) previous update))))

(defun omacs-tools--edit-rows (source)
  (or (omacs-get source "perFileResults") (omacs-get source "files")
      (and (omacs-get source "path") (vector source))))

(defun omacs-tools--edit-target (row)
  (or (omacs-get row "move") (omacs-get row "rename") (omacs-get row "path")))

(defun omacs-tools--edit-first-line (row)
  (or (omacs-get row "firstChangedLine") 1))

(defun omacs-tools--line-count (text)
  (let ((start 0) (count 0))
    (while (string-match "\n" text start)
      (setq start (match-end 0) count (1+ count)))
    (+ count (if (< start (length text)) 1 0))))

(defun omacs-tools--edit-counts (row)
  (let ((diff (omacs-get row "diff")) (added 0) (removed 0) (start 0))
    (cond
     ((omacs-tools--text diff)
      (while (string-match "^[+-][[:blank:]]*[0-9]+|" diff start)
        (if (eq (aref diff (match-beginning 0)) ?+)
            (cl-incf added)
          (cl-incf removed))
        (setq start (match-end 0))))
     ((and (equal (omacs-get row "op") "delete") (omacs-get row "oldText"))
      (setq removed (omacs-tools--line-count (omacs-get row "oldText")))))
    (cons added removed)))

(defun omacs-tools--path-label (file line cwd)
  (when-let* ((label (omacs-tools--display-path file cwd)))
    (if line (format "%s:%d" label line) label)))

(defun omacs-tools--edit-label (row cwd)
  (let ((target (omacs-tools--path-label (omacs-tools--edit-target row)
                                         (omacs-tools--edit-first-line row) cwd))
        (source (or (omacs-get row "sourcePath")
                    (and (omacs-get row "rename") (omacs-get row "path")))))
    (cond
     (source (format "%s → %s" (omacs-tools--display-path source cwd) target))
     ((equal (omacs-get row "op") "delete") (format "%s (deleted)" target))
     ((equal (omacs-get row "op") "create") (format "%s (created)" target))
     (t target))))

(defun omacs-tools--location (call cwd &optional edit-source)
  (let* ((details (omacs-tools--details call))
         (source (or edit-source (omacs-tools--edit-source call nil)))
         path line)
    (pcase (omacs-tool-call-name call)
      ("read" (setq path (omacs-tools--read-path call details)
                     line (or (cadr (omacs-tools--read-selector (omacs-tools--argument call "path")
                                                               (omacs-get details "totalLines")))
                              (omacs-get details "displayContent" "startLine"))))
      ("edit" (when-let* ((row (omacs-get (omacs-tools--edit-rows source) 0)))
                (setq path (omacs-tools--edit-target row) line (omacs-tools--edit-first-line row))))
      ("write" (setq path (or (omacs-get details "resolvedPath") (omacs-tools--argument call "path"))))
      ("lsp" (setq path (or (omacs-get details "request" "file") (omacs-tools--argument call "file"))
                    line (or (omacs-get details "request" "line") (omacs-tools--argument call "line"))))
      ((or "grep" "glob" "ast_grep" "find")
       (setq cwd (or (omacs-get details "cwd") cwd)
             path (or (omacs-get details "hits" 0 "rel")
                      (omacs-get details "lexicalFallback" 0 "rel")
                      (omacs-get details "fileMatches" 0 "path")
                      (omacs-get details "files" 0))
             line (or (omacs-get details "hits" 0 "ranges" 0 "start")
                      (omacs-get details "lexicalFallback" 0 "line")
                      (and path (omacs-tools--search-first-line details path))))
       (setq path (or (omacs-get details "displayTargets" path) path))))
    (when-let* ((file (omacs-tools--local-path path cwd)))
      (cons file (if (and (integerp line) (> line 0)) line 1)))))

(defun omacs-tools-file (call)
  "Return the primary absolute (FILE . LINE) for CALL, or nil.
Resolve relative targets against the current session directory when available."
  (save-match-data
    (omacs-tools--location call (omacs-tools--cwd omacs-buffer-session))))

(defun omacs-tools--count (value singular &optional plural)
  (when (numberp value)
    (format "%d %s" value (if (= value 1) singular (or plural (concat singular "s"))))))

(defun omacs-tools--read-caption (call details cwd)
  (let* ((argument (omacs-tools--argument call "path"))
         (total (omacs-get details "totalLines"))
         (selector (omacs-tools--read-selector argument total))
         (range (nth 3 selector))
         (numbers (omacs-get details "displayContent" "lineNumbers"))
         (first (or (cadr selector) (omacs-get details "displayContent" "startLine")))
         (last (or (nth 2 selector)
                   (and (vectorp numbers) (> (length numbers) 0)
                        (aref numbers (1- (length numbers)))))))
    (cons
     (omacs-tools--display-path (omacs-tools--read-path call details) cwd)
     (omacs-tools--join
      (cond
       ((and range (string-search "," range)) (format "lines %s" range))
       ((and range (string-prefix-p "-" range) (not (cadr selector)))
        (format "last %s lines" (substring range 1)))
       ((and first (or range (> first 1) (and last total (/= last total))))
        (cond ((and last (/= first last)) (format "lines %d–%d" first last))
              ((and range (or (string-suffix-p "-" range) (string-suffix-p ".." range)))
               (format "from line %d" first))
              (t (format "line %d" first)))))
      (omacs-tools--count (or total (and (vectorp numbers) (length numbers))) "line")))))

(defun omacs-tools--search-caption (call details)
  (let* ((name (omacs-tool-call-name call))
         (pattern (or (omacs-tools--argument call "pattern")
                      (omacs-tools--argument call "pat")
                      (omacs-tools--argument call "query")
                      (and (equal name "glob") (omacs-tools--argument call "path"))))
         (scope (or (omacs-get details "scopePath") (omacs-tools--argument call "path") "."))
         (find (and details (equal name "find")))
         (hits (and find (omacs-get details "hits")))
         (fallback (and find (omacs-get details "lexicalFallback"))))
    (cons (omacs-tools--join
           (omacs-tools--short pattern)
           (unless (equal pattern scope) (format "in %s" (or (omacs-tools--short scope) ".")))
           (and (equal name "ast_grep") (omacs-tools--short (omacs-tools--argument call "lang"))))
          (omacs-tools--join
           (omacs-tools--count (or (omacs-get details "matchCount")
                                   (and find (+ (length hits) (length fallback))))
                               "match" "matches")
           (omacs-tools--count (or (omacs-get details "fileCount")
                                   (and find
                                        (length (seq-uniq (mapcar (lambda (hit) (omacs-get hit "rel"))
                                                                 (vconcat hits fallback))))))
                               "file")))))

(defun omacs-tools--edit-caption (call card cwd)
  (let ((started (omacs-tool-call-started call))
        (ended (omacs-tool-call-ended call))
        labels (added 0) (removed 0))
    (seq-doseq (entry (omacs-tools--card-edit-files card))
      (push (omacs-tools--edit-label (car entry) cwd) labels)
      (cl-incf added (cadr entry))
      (cl-incf removed (cddr entry)))
    (cons (when labels (string-join (nreverse labels) " · "))
          (omacs-tools--join
           (when (cdr (omacs-tools--card-edit-files card))
             (omacs-tools--count (length (omacs-tools--card-edit-files card)) "file"))
           (when (or (> added 0) (> removed 0)) (format "+%d −%d" added removed))
           (when (and started ended (>= (- ended started) 0.05))
             (format "%.1f s" (- ended started)))))))

(defun omacs-tools--write-caption (call details cwd)
  (let ((content (omacs-tools--argument call "content")))
    (cons (omacs-tools--display-path (or (omacs-get details "resolvedPath")
                                        (omacs-tools--argument call "path")) cwd)
          (omacs-tools--count (and (stringp content) (string-bytes content)) "byte"))))

(defun omacs-tools--bash-caption (call details)
  (let ((exit (or (omacs-get details "exitCode") (omacs-get details "trace" "status")))
        (time (omacs-get details "wallTimeMs"))
        (job (omacs-get details "async" "jobId")))
    (cons (omacs-tools--short (omacs-tools--argument call "command"))
          (omacs-tools--join
           (when (numberp exit) (format "exit %d" exit))
           (when (numberp time) (format "%.2f s" (/ time 1000.0)))
           (when job (format "job %s" job))))))

(defun omacs-tools--eval-caption (call details)
  (let* ((cells (omacs-get details "cells"))
         (cell (omacs-get cells 0)))
    (cons (or (omacs-tools--short (or (omacs-get cell "title") (omacs-tools--argument call "title")))
              (and (omacs-tool-call-args call) (omacs-tools--count (max 1 (length cells)) "cell")))
          (omacs-tools--join
           (or (omacs-get details "language") (omacs-get cell "language")
               (omacs-tools--argument call "language"))
           (omacs-get cell "status")))))

(defun omacs-tools--todo-caption (call details)
  (let ((done 0) (total 0) (phases (omacs-get details "phases")))
    (seq-doseq (phase phases)
      (seq-doseq (task (omacs-get phase "tasks"))
        (cl-incf total)
        (when (equal (omacs-get task "status") "completed") (cl-incf done))))
    (cons (or (omacs-get details "op") (omacs-tools--argument call "op"))
          (when phases (format "%d/%d done" done total)))))

(defun omacs-tools--lsp-count (text)
  (when (stringp text)
    (let* ((prefix (substring text 0 (min 240 (length text))))
           (header (substring prefix 0 (string-search "\n" prefix))))
      (cond
       ((string-match "\\(?:\\`\\| \\)\\([0-9]+\\) \\(?:diagnostic\\|location\\|reference\\|result\\|symbol\\|code action\\|definition\\|type definition\\|implementation\\)" header)
        (string-to-number (match-string 1 header)))
       ((string-match-p "\\`No \\(?:references\\|symbols\\|locations\\|code actions\\|diagnostics\\|definitions\\|implementations\\)" header)
        0)
       ((string-prefix-p "Symbols" header)
        (max 0 (1- (omacs-tools--line-count text))))))))

(defun omacs-tools--lsp-caption (call details cwd)
  (let* ((request (or (omacs-get details "request") (omacs-tool-call-args call)))
         (text (omacs-get (omacs-tools--result call) "content" 0 "text"))
         (action (or (omacs-get details "action") (omacs-get request "action")))
         (count (or (omacs-get details "resultCount") (omacs-tools--lsp-count text))))
    (cons (omacs-tools--join action (omacs-tools--display-path (omacs-get request "file") cwd))
          (omacs-tools--count count "result"))))

(defun omacs-tools--web-caption (call details)
  (let* ((response (omacs-get details "response"))
         (sources (omacs-get response "sources")))
    (cons (omacs-tools--short (omacs-tools--argument call "query"))
          (omacs-tools--join (omacs-get response "provider")
                             (omacs-tools--count (and (vectorp sources) (length sources)) "source")))))

(defun omacs-tools--ask-caption (call details)
  (cons
   (omacs-tools--short
    (or (omacs-get details "answers" 0 "question")
        (when-let* ((html (omacs-tools--argument call "html")))
          (omacs-form-first-question html))))
   (cond ((omacs-get details "timedOut") "timed out")
         ((omacs-get details "answers") "answered"))))

(defun omacs-tools--scalars (args)
  (when (hash-table-p args)
    (let (parts)
      (catch 'enough
        (maphash (lambda (key value)
                   (when (and (not (equal key "intent"))
                              (or (stringp value) (numberp value) (eq value t)))
                     (push (format "%s=%s" key (if (stringp value) (omacs-tools--short value) value)) parts)
                     (when (= 3 (length parts)) (throw 'enough nil))))
                 args))
      (string-join (nreverse parts) "  "))))

(defun omacs-tools--caption (call card)
  (let ((details (omacs-tools--details call))
        (cwd (omacs-tools--cwd (omacs-tools--card-session card))))
    (pcase (omacs-tool-call-name call)
      ("read" (omacs-tools--read-caption call details cwd))
      ((or "grep" "glob" "find" "ast_grep") (omacs-tools--search-caption call details))
      ("edit" (omacs-tools--edit-caption call card cwd))
      ("write" (omacs-tools--write-caption call details cwd))
      ("bash" (omacs-tools--bash-caption call details))
      ("eval" (omacs-tools--eval-caption call details))
      ("task" (omacs-tools--task-caption card))
      ("todo" (omacs-tools--todo-caption call details))
      ("lsp" (omacs-tools--lsp-caption call details cwd))
      ("web_search" (omacs-tools--web-caption call details))
      ("ask" (omacs-tools--ask-caption call details))
      (_ (cons (omacs-tools--scalars (omacs-tool-call-args call)) nil)))))

(defun omacs-tools--state (call request-state)
  (let ((status (omacs-tool-call-status call)))
    (cond
     ;; `ask' may send its form before the execution-start frame.
     ((and (memq status '(streaming running)) (eq request-state 'open)) 'waiting)
     ((and (eq status 'error) (equal (omacs-tool-call-name call) "ask")
           (equal (omacs-get (omacs-tool-call-result call) "content" 0 "text")
                  "Ask tool was cancelled by the user")) 'aborted)
     (t status))))

(defun omacs-tools--failed-p (status)
  (memq status '(error denied)))

(defun omacs-tools--state-label (card)
  (pcase (omacs-tools--card-status card)
    ('waiting (propertize "waiting for you ⚠" 'face 'warning))
    ('running
     (let ((started (omacs-tools--card-started card)))
       (if started (format "running %.1f s" (max 0 (- (float-time) started))) "running")))
    ('ok (propertize "✓" 'face 'success))
    ('error (propertize "error" 'face 'error))
    ('denied (propertize "denied" 'face 'warning))
    ('aborted (propertize "aborted" 'face 'warning))
    ('unknown (propertize "outcome unknown" 'face 'warning))
    (_ (propertize "arguments streaming" 'face 'shadow))))

(defun omacs-tools--summary (element)
  (let* ((card (omacs-element-plist element))
         (caption (omacs-tools--card-caption card))
         (name (or (omacs-tools--card-name card) "tool"))
         (label (propertize (omacs-tools--one-line name) 'face 'omacs-tools-name))
         (metrics (omacs-tools--text (cdr caption)))
         (children (omacs-tools--card-children card))
         (state (unless (and (eq (omacs-tools--card-status card) 'ok)
                             (or (and (car children) (not (cdr children)) (nth 2 (car children)))
                                 (seq-some (lambda (row) (memq (nth 2 row) '(pending running))) children)))
                  (omacs-tools--state-label card))))
    (omacs-transcript-align-row
     (if-let* ((subject (omacs-tools--text (car caption))))
         (concat label (make-string (max 1 (- 8 (string-width label))) ?\s)
                 (omacs-tools--one-line subject))
       label)
     (concat (when metrics (concat (propertize (omacs-tools--one-line metrics)
                                               'face 'omacs-tools-detail)
                                     (when state
                                       (if (eq (omacs-tools--card-status card) 'ok) " " " · "))))
             state)
     4)))

(defun omacs-tools--one-line (text)
  (string-trim (replace-regexp-in-string "[[:cntrl:]]+" " " text)))

(defun omacs-tools--insert-line (text)
  (when (stringp text)
    (insert text)
    (unless (or (bolp) (string-empty-p text)) (insert "\n"))))

(defun omacs-tools--insert-heading (text)
  (when (stringp text)
    (omacs-tools--insert-line (propertize text 'face 'bold))))

(defun omacs-tools--insert-json (value)
  (when value
    (let ((start (point)))
      (insert (json-serialize value :null-object nil))
      (unless (stringp value)
        (save-excursion (json-pretty-print start (point))))
      (insert "\n"))))

(defun omacs-tools--file-button (label location)
  (if location
      (omacs-transcript-button label (lambda (_) (omacs-files-visit (car location) (cdr location)))
                               'omacs-file (car location) 'omacs-line (cdr location))
    label))

(defun omacs-tools--url-button (label url)
  (if (omacs-web-url-p url)
      (omacs-transcript-button label (lambda (_) (browse-url url)) 'help-echo url)
    label))

(defun omacs-tools--insert-content (result &optional images-only)
  (seq-doseq (block (omacs-get result "content"))
    (pcase (omacs-get block "type")
      ("text" (unless images-only (omacs-tools--insert-line (omacs-get block "text"))))
      ("image" (omacs-transcript-insert-image block))
      (_ (unless images-only (omacs-tools--insert-json block))))))

(defun omacs-tools--insert-read (call)
  (let* ((result (omacs-tools--result call))
         (display (omacs-get result "details" "displayContent" "text")))
    (if display
        (progn (omacs-tools--insert-line display) (omacs-tools--insert-content result t))
      (omacs-tools--insert-content result))))

(defun omacs-tools--diff (diff path limit)
  (let ((start 0) (count 0) end)
    (while (and (< start (length diff)) (or (not limit) (< count limit)))
      (setq end (string-search "\n" diff start))
      (let* ((line (substring diff start end))
             (mark (aref diff start))
             (face (pcase mark (?+ 'diff-added) (?- 'diff-removed))))
        (when (string-match "\\`[ +-][ \t]*\\([0-9]+\\)|" line)
          (let* ((number (match-string 1 line))
                 (gutter (format "%5s │ " (concat (unless (= mark ?\s) (string mark)) number)))
                 (content (substring line (match-end 0))))
            (setq line (concat (propertize gutter 'face (or face 'omacs-tools-detail)) content))
            (when path
              (add-text-properties 0 (length line)
                                   (list 'omacs-file path 'omacs-line (string-to-number number))
                                   line))))
        (when face (add-face-text-property 0 (length line) face nil line))
        (insert line "\n"))
      (setq start (if end (1+ end) (length diff)) count (1+ count)))
    count))

(defun omacs-tools--diagnostics (details)
  (or (omacs-get details "diagnostics") (omacs-get details "meta" "diagnostics")))

(defun omacs-tools--insert-diagnostics (diagnostics)
  (when (and diagnostics (not (equal diagnostics [])))
    (omacs-tools--insert-heading "Diagnostics")
    (cond
     ((stringp diagnostics) (omacs-tools--insert-line diagnostics))
     ((omacs-get diagnostics "messages")
      (omacs-tools--insert-line (omacs-get diagnostics "summary"))
      (seq-doseq (message (omacs-get diagnostics "messages"))
        (omacs-tools--insert-line message))
      (seq-doseq (server (omacs-get diagnostics "unreported"))
        (omacs-tools--insert-line (format "Not checked by %s" server))))
     (t (omacs-tools--insert-json diagnostics)))))

(defun omacs-tools--insert-edit (call card &optional limit)
  (let* ((source (omacs-tools--card-edit-source card))
         (rows (omacs-tools--edit-rows source))
         (cwd (omacs-tools--cwd (omacs-tools--card-session card))))
    (seq-doseq (row rows)
      (let ((diff (omacs-get row "diff"))
            (path (omacs-tools--local-path (omacs-tools--edit-target row) cwd)))
        (when (or (not limit) (and (> limit 0) (omacs-tools--text diff)))
          (when (or (> (length rows) 1) (not (omacs-tools--text diff)))
            (omacs-tools--insert-line
             (omacs-tools--file-button (omacs-tools--edit-label row cwd)
                                       (and path (cons path (omacs-tools--edit-first-line row))))))
          (when (omacs-tools--text diff)
            (let ((count (omacs-tools--diff diff path limit)))
              (when limit (cl-decf limit count))))
          (unless limit (omacs-tools--insert-diagnostics (omacs-tools--diagnostics row))))))
    (unless limit
      (omacs-tools--insert-content
       (omacs-tools--result call) (and rows (not (omacs-tools--failed-p (omacs-tools--card-status card)))))
      (unless (and (= (length rows) 1) (eq (aref rows 0) source))
        (omacs-tools--insert-diagnostics (omacs-tools--diagnostics source))))))

(defun omacs-tools--insert-write (call)
  (omacs-tools--insert-line (omacs-tools--argument call "content"))
  (omacs-tools--insert-content (omacs-tools--result call)
                              (and (not (omacs-tool-call-is-error call))
                                   (omacs-tools--argument call "content")))
  (omacs-tools--insert-diagnostics (omacs-tools--diagnostics (omacs-tools--details call))))

(defun omacs-tools--insert-command (command card &optional output)
  (let* ((tool (omacs-get command "tool"))
         (mode (omacs-get command "mode"))
         (exit (omacs-get command "exitCode"))
         (args (omacs-get command "args"))
         (inner (omacs-get command "inner"))
         (call (make-omacs-tool-call :name tool :args args
                                     :status (if (and (numberp exit) (/= exit 0)) 'error 'ok)))
         (result (make-hash-table :test #'equal)))
    ;; The outer shell renderer supplies content only when it can attribute
    ;; the entire output to this invocation.
    (puthash "details" inner result)
    (puthash "content" output result)
    (setf (omacs-tool-call-result call) result)
    (let* ((caption (omacs-tools--caption call card))
           (label (omacs-tools--join tool mode (when (numberp exit) (format "exit %d" exit))
                                     (omacs-tools--text (car caption)) (omacs-tools--text (cdr caption))))
           (location (when (member tool '("read" "grep" "glob" "find" "ast_grep" "write"))
                       (omacs-tools--location call (omacs-tools--cwd (omacs-tools--card-session card))))))
      (omacs-tools--insert-heading (omacs-tools--file-button label location)))
    (cond
     ((member tool '("read" "grep" "glob" "find" "ast_grep" "write" "eval" "todo" "lsp" "web_search" "ask"))
      (omacs-tools--render-tool call card))
     ((omacs-get inner "toolCommands") (omacs-tools--insert-content result))
     (t (omacs-tools--insert-generic call)))
    (seq-doseq (nested (omacs-get inner "toolCommands"))
      (omacs-tools--insert-command nested card))))

(defun omacs-tools--insert-bash (call card)
  (let ((command (omacs-tools--argument call "command"))
        (result (omacs-tools--result call)))
    (when (stringp command)
      (omacs-tools--insert-line (propertize command 'face 'font-lock-string-face)))
    (if-let* ((commands (omacs-get result "details" "toolCommands"))
              ((> (length commands) 0)))
        (let ((output (when (= (length commands) 1) (omacs-get result "content"))))
          (unless output (omacs-tools--insert-content result))
          (omacs-tools--insert-heading "Tool commands")
          (seq-doseq (nested commands)
            (omacs-tools--insert-command nested card output)))
      (omacs-tools--insert-content result))))

(defun omacs-tools--insert-eval (call)
  (let* ((result (omacs-tools--result call))
         (details (omacs-get result "details"))
         (cells (omacs-get details "cells")))
    (if (> (length cells) 0)
        (seq-doseq (cell cells)
          (omacs-tools--insert-heading
           (omacs-tools--join (or (omacs-get cell "title") "Cell")
                              (omacs-get cell "language") (omacs-get cell "status")))
          (omacs-tools--insert-line (omacs-get cell "code"))
          (omacs-tools--insert-line (omacs-get cell "output")))
      (omacs-tools--insert-line (omacs-tools--argument call "code")))
    (omacs-tools--insert-line (omacs-get details "notice"))
    (omacs-tools--insert-content result (and (> (length cells) 0) (not (omacs-tool-call-is-error call))))
    (unless (omacs-tool-call-result call)
      (seq-doseq (block (omacs-get details "images")) (omacs-transcript-insert-image block)))))

(defun omacs-tools--insert-todo (call)
  (let ((phases (omacs-get (omacs-tools--details call) "phases")))
    (when phases
      (if (= (length phases) 0)
          (omacs-tools--insert-line "No tasks")
        (seq-doseq (phase phases)
          (omacs-tools--insert-heading (omacs-get phase "name"))
          (seq-doseq (task (omacs-get phase "tasks"))
            (omacs-tools--insert-line
             (format "  [%s] %s" (pcase (omacs-get task "status")
                                    ("completed" "x") ("in_progress" ">") (_ " "))
                     (omacs-get task "content")))))))
    (omacs-tools--insert-content (omacs-tools--result call) phases)))

(defun omacs-tools--insert-web (call cwd)
  (if-let* ((response (omacs-get (omacs-tools--details call) "response")))
      (progn
        (when-let* ((answer (omacs-tools--text (omacs-get response "answer"))))
          (omacs-markdown-insert answer cwd)
          (unless (bolp) (insert "\n")))
        (seq-doseq (source (omacs-get response "sources"))
          (let* ((url (omacs-get source "url"))
                 (label (or (omacs-tools--text (omacs-get source "title")) url)))
            (when label (omacs-tools--insert-line (omacs-tools--url-button label url)))
            (omacs-tools--insert-line (omacs-get source "snippet"))))
        (omacs-tools--insert-content (omacs-tools--result call) t))
    (omacs-tools--insert-content (omacs-tools--result call))))

(defun omacs-tools--insert-ask (call)
  (let* ((details (omacs-tools--details call))
         (answers (omacs-get details "answers")))
    (if (> (length answers) 0)
        (seq-doseq (answer answers)
          (omacs-tools--insert-heading (or (omacs-get answer "question") (omacs-get answer "name")))
          (omacs-tools--insert-line (omacs-get answer "answer")))
      (unless (omacs-tool-call-request call)
        (when-let* ((html (omacs-tools--argument call "html")))
          (omacs-tools--insert-line (omacs-form-first-question html)))))
    (seq-doseq (note (omacs-get details "notes")) (omacs-tools--insert-line note))
    (omacs-tools--insert-content (omacs-tools--result call) (> (length answers) 0))))

(defun omacs-tools--insert-generic (call)
  (if-let* ((args (omacs-tool-call-args call)))
      (progn (omacs-tools--insert-heading "Arguments") (omacs-tools--insert-json args))
    (when-let* ((raw (omacs-tool-call-args-text call)))
      (omacs-tools--insert-line raw)))
  (when-let* ((result (omacs-tools--result call)))
    (omacs-tools--insert-heading "Result")
    (omacs-tools--insert-content result)
    (when-let* ((details (omacs-get result "details")))
      (when (or (not (hash-table-p details)) (> (hash-table-count details) 0))
        (omacs-tools--insert-json details)))
    (unless (or (omacs-get result "content") (omacs-get result "details"))
      (omacs-tools--insert-json result))))

(defconst omacs-tools--search-header "^\\(#+\\)[ \t]+\\(.+\\)$")
(defconst omacs-tools--search-row "^[ \t]*\\(\\*?\\)\\([0-9]+\\)[│:|]")

(defun omacs-tools--search-text (details result)
  (or (omacs-get details "displayContent") (omacs-get result "content" 0 "text")))

(defun omacs-tools--search-first-line (details path)
  (let ((text (omacs-get details "displayContent"))
        (offset 0)
        (in-file t)
        first)
    (when (stringp text)
      (catch 'match
        (while (string-match
                (concat omacs-tools--search-header "\\|" omacs-tools--search-row) text offset)
          (setq offset (match-end 0))
          (if (match-beginning 1)
              (let ((name (match-string 2 text)))
                (unless (string-suffix-p "/" name)
                  (when first (throw 'match first))
                  (setq in-file
                        (equal (file-name-nondirectory path)
                               (file-name-nondirectory
                                (replace-regexp-in-string "#[[:xdigit:]]+\\'" "" name))))))
            (when in-file
              (let ((line (string-to-number (match-string 4 text))))
                (unless first (setq first line))
                (unless (= (match-beginning 3) (match-end 3))
                  (throw 'match line))))))
        first))))

(defun omacs-tools--insert-grouped-matches (text details cwd)
  (let ((directories nil)
        (offset 0)
        (initial (or (omacs-get details "fileMatches" 0 "path") (omacs-get details "files" 0)))
        (targets (omacs-get details "displayTargets"))
        file)
    (setq file (omacs-tools--local-path (or (omacs-get targets initial) initial) cwd))
    (while (< offset (length text))
      (let* ((end (string-search "\n" text offset))
             (row (substring text offset end)))
        (cond
         ((string-match omacs-tools--search-header row)
          (let* ((depth (length (match-string 1 row)))
                 (name (replace-regexp-in-string "#[[:xdigit:]]+\\'" "" (match-string 2 row))))
            (while (and directories (>= (caar directories) depth))
              (pop directories))
            (let ((path (concat (cdar directories) name)))
              (if (string-suffix-p "/" name)
                  (progn (push (cons depth path) directories) (setq file nil))
                (setq file (omacs-tools--local-path (or (omacs-get targets path) path) cwd)))
              (insert (omacs-tools--file-button row (and file (cons file 1)))))))
         ((and file (string-match omacs-tools--search-row row))
          (insert (omacs-tools--file-button row (cons file (string-to-number (match-string 2 row))))))
         (t (insert row)))
        (insert "\n")
        (setq offset (if end (1+ end) (length text)))))))

(defun omacs-tools--insert-find (hits fallback cwd)
  (seq-doseq (hit hits)
    (let* ((label (omacs-get hit "rel"))
           (path (omacs-tools--local-path label cwd))
           (ranges (omacs-get hit "ranges")))
      (when label
        (omacs-tools--insert-heading (omacs-tools--file-button label (and path (cons path 1)))))
      (seq-doseq (range ranges)
        (let ((line (or (omacs-get range "start") 1)))
          (omacs-tools--insert-line
           (omacs-tools--file-button (format "  %d" line) (and path (cons path line))))
          (omacs-tools--insert-line (omacs-get range "snippet"))))))
  (let (previous)
    (seq-doseq (match fallback)
      (let* ((name (omacs-get match "rel"))
             (line (omacs-get match "line"))
             (path (omacs-tools--local-path name cwd)))
        (unless (equal previous name)
          (omacs-tools--insert-heading name)
          (setq previous name))
        (omacs-tools--insert-line
         (omacs-tools--file-button (format "  %s: %s" line (omacs-get match "snippet"))
                                   (and path line (cons path line))))))))

(defun omacs-tools--insert-search (call cwd)
  (let* ((result (omacs-tools--result call))
         (details (omacs-get result "details"))
         (directory (or (omacs-get details "cwd") cwd))
         (hits (omacs-get details "hits"))
         (fallback (omacs-get details "lexicalFallback"))
         (files (omacs-get details "files")))
    (cond
     ((or (> (length hits) 0) (> (length fallback) 0))
      (omacs-tools--insert-find hits fallback directory)
      (omacs-tools--insert-content result t))
     ((and (equal (omacs-tool-call-name call) "glob") (> (length files) 0))
      (seq-doseq (name files)
        (let ((path (omacs-tools--local-path name directory)))
          (omacs-tools--insert-line (omacs-tools--file-button name (and path (cons path 1))))))
      (omacs-tools--insert-content result t))
     ((and (not (member (omacs-tool-call-name call) '("find" "glob")))
           (omacs-tools--search-text details result))
      (omacs-tools--insert-grouped-matches (omacs-tools--search-text details result) details directory)
      (omacs-tools--insert-content result t))
     (t (omacs-tools--insert-content result)))
    (seq-doseq (name (omacs-get details "missingPaths"))
      (omacs-tools--insert-line (format "Missing path: %s" name)))
    (seq-doseq (text (omacs-get details "parseErrors"))
      (omacs-tools--insert-line text))
    (when (or (omacs-get details "limitReached") (omacs-get details "truncated"))
      (omacs-tools--insert-line "Results truncated"))))

(defun omacs-tools--task-rows (session call)
  ;; Snapshot display fields; the registry updates its records in place.
  (when (and session (fboundp 'omacs-agents-children))
    (omacs-agents-seed-task session call)
    (mapcar (lambda (agent)
              (list (omacs-agent-id agent) (omacs-agent-type agent) (omacs-agent-status agent)
                    (omacs-agent-tool-count agent) (omacs-agent-tokens agent)
                    (omacs-agent-cost agent)
                    (omacs-agent-activity agent) (omacs-agent-description agent)
                    (omacs-agent-report agent)))
            (omacs-agents-children session (omacs-tool-call-id call)))))

(defun omacs-tools--task-label (row)
  (pcase-let ((`(,id ,agent . ,_) row))
    (if agent (format "%s (%s)" id agent) id)))

(defun omacs-tools--task-metrics (row)
  (pcase-let ((`(,_ ,_ ,status ,tools ,tokens ,cost . ,_) row))
    (omacs-tools--join (omacs-tools--count tools "tool")
                       (omacs-tools--count tokens "tok" "tok")
                       (when (numberp cost) (format "$%.2f" cost))
                       (when status (symbol-name status)))))

(defun omacs-tools--task-caption (card)
  (let ((rows (omacs-tools--card-children card)))
    (if (cdr rows)
        (cons (string-join (mapcar #'omacs-tools--task-label rows) ", ")
              (omacs-tools--join
               (omacs-tools--count (length rows) "child" "children")
               (when-let* ((active (seq-count (lambda (row) (memq (nth 2 row) '(pending running))) rows))
                           ((> active 0)))
                 (format "%d active" active))))
      (when rows
        (cons (omacs-tools--task-label (car rows)) (omacs-tools--task-metrics (car rows)))))))

(defun omacs-tools--insert-task-patch (kind path cwd)
  (when-let* ((file (omacs-tools--local-path path cwd)))
    (omacs-tools--insert-line
     (omacs-tools--file-button
      (format "%s: %s" kind (omacs-tools--one-line (file-name-nondirectory file)))
      (cons file 1)))))

(defun omacs-tools--insert-task-patches (call cwd)
  (seq-doseq (result (omacs-get (omacs-tools--details call) "results"))
    ;; Older omp results omit hasRootChanges even when the patch has content.
    (when (and (hash-table-p result) (gethash "hasRootChanges" result t))
      (omacs-tools--insert-task-patch "Patch" (omacs-get result "patchPath") cwd))
    (seq-doseq (path (omacs-get result "nestedPatchPaths"))
      (omacs-tools--insert-task-patch "Nested patch" path cwd))))

(defun omacs-tools--insert-report (text cwd)
  "Insert a child's report TEXT as Markdown, resolving file links in CWD."
  (when (and (stringp text) (not (string-empty-p text)))
    (omacs-markdown-insert text cwd)
    (unless (bolp) (insert "\n"))))

(defun omacs-tools--insert-task (call card)
  (let* ((rows (omacs-tools--card-children card))
         (session (omacs-tools--card-session card))
         (cwd (omacs-tools--cwd session)))
    (dolist (row rows)
      (pcase-let* ((`(,id ,_ ,status ,_ ,_ ,_ ,activity ,description ,report) row)
                   (title (omacs-tools--one-line (omacs-tools--task-label row)))
                   (label (if (and id (fboundp 'omacs-agents-open))
                              (omacs-transcript-button title (lambda (_) (omacs-agents-open session id)))
                            (propertize title 'face 'bold)))
                   (latest (or (omacs-tools--text activity) description)))
        (omacs-tools--insert-line
         (propertize
          (omacs-transcript-align-row
           (omacs-tools--join label
                              (unless (and status (equal latest (symbol-name status)))
                                (omacs-tools--short latest)))
           (propertize (omacs-tools--task-metrics row) 'face 'omacs-tools-detail)
           6)
          'omacs-agent-id id))
        (if (stringp report)
            (omacs-tools--insert-report report cwd)
          (seq-doseq (block report)
            (pcase (omacs-get block "type")
              ("text" (omacs-tools--insert-report (omacs-get block "text") cwd))
              ("image" (omacs-transcript-insert-image block)))))))
    (omacs-tools--insert-content (omacs-tools--result call) rows)
    (omacs-tools--insert-task-patches call cwd)))

(defun omacs-tools--render-tool (call card)
  (let* ((session (omacs-tools--card-session card))
         (cwd (omacs-tools--cwd session)))
    (pcase (omacs-tool-call-name call)
      ("read" (omacs-tools--insert-read call))
      ((or "grep" "glob" "find" "ast_grep") (omacs-tools--insert-search call cwd))
      ("edit" (omacs-tools--insert-edit call card))
      ("write" (omacs-tools--insert-write call))
      ("bash" (omacs-tools--insert-bash call card))
      ("eval" (omacs-tools--insert-eval call))
      ("task" (omacs-tools--insert-task call card))
      ("todo" (omacs-tools--insert-todo call))
      ("lsp" (omacs-tools--insert-content (omacs-tools--result call)))
      ("web_search" (omacs-tools--insert-web call cwd))
      ("ask" (omacs-tools--insert-ask call))
      (_ (omacs-tools--insert-generic call)))))

(defun omacs-tools--approval-repeats-argument-p (call request)
  (when (and request (eq (omacs-dialog-request-state request) 'open))
    (let* ((field (pcase (omacs-tool-call-name call)
                    ("write" '("content" . "\nContent:\n"))
                    ("bash" '("command" . "\nCommand: "))))
           (argument (and field (omacs-tools--argument call (car field)))))
      (and (stringp argument)
           (string-suffix-p (concat (cdr field) argument) (omacs-dialog-request-title request))))))

(defun omacs-tools--body (element)
  (let* ((call (omacs-element-data element))
         (request (omacs-tool-call-request call)))
    (unless (omacs-tools--approval-repeats-argument-p call request)
      (omacs-tools--render-tool call (omacs-element-plist element)))
    (when request
      (omacs-dialog-insert-request request))))

(defun omacs-tools--preview (element)
  (when (> omacs-edit-preview-lines 0)
    (omacs-tools--insert-edit (omacs-element-data element) (omacs-element-plist element)
                              omacs-edit-preview-lines)))

(defun omacs-tools--target (element)
  (let ((card (omacs-element-plist element)))
    (omacs-tools--location (omacs-element-data element)
                           (omacs-tools--cwd (omacs-tools--card-session card))
                           (omacs-tools--card-edit-source card))))

(defun omacs-tools--target-at-point ()
  (when-let* ((element (omacs-transcript-element-at))
              ((omacs-tools--card-p (omacs-element-plist element))))
    (omacs-tools--target element)))

(defun omacs-tools--activate-file (element)
  (if (omacs-tools--target element)
      (omacs-visit)
    (omacs-transcript-toggle-fold)))

(defun omacs-tools--activate-task (element)
  (let* ((card (omacs-element-plist element))
         (rows (omacs-tools--card-children card))
         (id (or (get-text-property (point) 'omacs-agent-id)
                 (if (cdr rows)
                     (let ((ids (mapcar #'car rows)))
                       (completing-read
                        "Sub-agent: "
                        (lambda (string predicate action)
                          (if (eq action 'metadata)
                              '(metadata (category . omacs-agent))
                            (complete-with-action action ids string predicate)))
                        nil t nil nil (car ids)))
                   (caar rows)))))
    (if id
        (omacs-agents-open (omacs-tools--card-session card) id)
      (omacs-transcript-toggle-fold))))

(defun omacs-tools--activate-ask (element)
  (let* ((call (omacs-element-data element))
         (request (omacs-tool-call-request call)))
    (if (and request (eq (omacs-dialog-request-state request) 'open))
        (omacs-dialog-answer request)
      (omacs-transcript-toggle-fold))))

(defun omacs-tools--copy (element)
  (let* ((call (omacs-element-data element))
         (result (omacs-tools--result call))
         (output (seq-keep (lambda (block) (omacs-tools--text (omacs-get block "text")))
                           (omacs-get result "content"))))
    (if-let* ((text (or (and output (string-join output "\n"))
                       (car (omacs-tools--target element))
                       (when-let* ((details (omacs-get result "details")))
                         (json-serialize details :null-object nil)))))
        (kill-new text)
      (user-error "No output to copy"))))

(defun omacs-tools--review (element)
  (if (fboundp 'omacs-review-call)
      (omacs-review-call (omacs-tools--card-session (omacs-element-plist element))
                         (omacs-element-data element))
    (user-error "Tool review is not available")))

(defun omacs-tools--actions (name)
  (let ((file-tool (member name '("read" "edit" "write" "grep" "glob" "find" "ast_grep" "lsp"))))
    (list :activate (cond
                     ((equal name "task") #'omacs-tools--activate-task)
                     ((equal name "ask") #'omacs-tools--activate-ask)
                     ((and file-tool (not (equal name "lsp"))) #'omacs-tools--activate-file))
          :copy #'omacs-tools--copy
          :review (and (member name '("edit" "write")) #'omacs-tools--review))))

(defun omacs-tools--body-key (call card)
  (let ((name (omacs-tool-call-name call))
        (result (omacs-tools--result call)))
    (if (equal name "bash")
        ;; Trace-only updates do not change the body.  Use the cumulative
        ;; content snapshot, not the process trace or execution wrapper.
        (list (omacs-tools--argument call "command") (omacs-get result "content")
              (omacs-get result "details" "toolCommands"))
      (list (omacs-tool-call-args call) result (omacs-tools--card-edit-source card)))))

(defun omacs-tools--same-body-p (name old new folded)
  (and old
       (if (equal name "bash")
           (and (equal (car old) (car new))
                ;; A trace-only frame may carry a fresh wire copy of the
                ;; same output.  Compare only if it would trigger a redraw.
                (if folded
                    (and (eq (cadr old) (cadr new)) (eq (caddr old) (caddr new)))
                  (equal (cdr old) (cdr new))))
         (cl-every #'eq old new))))

(defun omacs-tools-sync-element (element call)
  "Update ELEMENT from CALL and return `summary', `body', `all', or nil.
Open the card when a request is attached or the call becomes a failure."
  (save-match-data
    (let* ((card (omacs-element-plist element))
           (name (omacs-tool-call-name call))
           (new-name (not (equal name (omacs-tools--card-name card))))
           (request (omacs-tool-call-request call))
           (request-state (and request (omacs-dialog-request-state request)))
           (request-seconds (and request (omacs-dialog-request-seconds-left request)))
           (status (omacs-tools--state call request-state))
           (new-wait (and (eq status 'waiting) (not (eq 'waiting (omacs-tools--card-status card)))))
           (failure (and (omacs-tools--failed-p status) (not (eq status (omacs-tools--card-status card)))))
           (summary (or new-name (not (eq status (omacs-tools--card-status card)))
                        (not (eql (omacs-tool-call-started call) (omacs-tools--card-started card)))))
           (body (or new-name new-wait failure (not (eq request (omacs-tools--card-request card)))
                     (not (eq request-state (omacs-tools--card-request-state card)))
                     (not (eql request-seconds (omacs-tools--card-request-seconds card))))))
      (setf (omacs-element-data element) call
            (omacs-element-turn element) (omacs-tool-call-turn call))
      (when new-name
        (setf (omacs-element-actions element) (omacs-tools--actions name)
              (omacs-element-preview element) (and (equal name "edit") #'omacs-tools--preview)))
      (cond
       (new-wait
        (setf (omacs-tools--card-auto-open card) (omacs-element-folded element)
              (omacs-element-folded element) nil))
       (failure
        (setf (omacs-tools--card-auto-open card) nil
              (omacs-element-folded element) nil))
       ((and (omacs-tools--card-auto-open card) (not (eq status 'waiting)))
        (setf (omacs-tools--card-auto-open card) nil
              (omacs-element-folded element) t)))
      (when (equal name "task")
        (let ((rows (omacs-tools--task-rows (omacs-tools--card-session card) call)))
          (unless (equal rows (omacs-tools--card-children card))
            (setf (omacs-tools--card-children card) rows)
            (setq body t))))
      (when (equal name "edit")
        (let ((source (omacs-tools--edit-source call (omacs-tools--card-edit-source card))))
          (unless (eq source (omacs-tools--card-edit-source card))
            (setf (omacs-tools--card-edit-source card) source
                  (omacs-tools--card-edit-files card)
                  (seq-map (lambda (row) (cons row (omacs-tools--edit-counts row)))
                           (omacs-tools--edit-rows source))))))
      (let ((caption (omacs-tools--caption call card))
            (key (omacs-tools--body-key call card)))
        (unless (equal caption (omacs-tools--card-caption card)) (setq summary t))
        (unless (omacs-tools--same-body-p name (omacs-tools--card-body-key card) key
                                        (omacs-element-folded element))
          (setq body t))
        (when (and (not (omacs-element-folded element)) (eq status 'streaming)
                   (not (omacs-tool-call-args call)))
          (setq body t))
        (setf (omacs-tools--card-name card) name
              (omacs-tools--card-caption card) caption
              (omacs-tools--card-status card) status
              (omacs-tools--card-started card) (omacs-tool-call-started call)
              (omacs-tools--card-request card) request
              (omacs-tools--card-request-state card) request-state
              (omacs-tools--card-request-seconds card) request-seconds
              (omacs-tools--card-body-key card) key))
      (cond ((and summary body) 'all) (summary 'summary) (body 'body)))))

(defun omacs-tools-element (session call)
  "Make a fresh transcript card for CALL in SESSION."
  (let ((element (make-omacs-element :id (omacs-tool-call-id call) :kind 'tool
                                     :folded t :summary #'omacs-tools--summary
                                     :body #'omacs-tools--body
                                     :plist (omacs-tools--make-card :session session))))
    (omacs-tools-sync-element element call)
    element))

(add-hook 'omacs-file-at-point-functions #'omacs-tools--target-at-point 90)

(provide 'omacs-tools)
;;; omacs-tools.el ends here
