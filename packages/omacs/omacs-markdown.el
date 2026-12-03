;;; omacs-markdown.el --- Decorate streamed Markdown lines  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Antoine Tremblay
;; SPDX-License-Identifier: GPL-3.0-or-later

;; This file is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.
;;
;; This file is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.
;;
;; You should have received a copy of the GNU General Public License
;; along with this file.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; The renderer owns text properties, not the underlying Markdown text.
;; `omacs-markdown-make-state' starts one contiguous stream in one buffer;
;; `omacs-markdown-decorate' advances it over successive runs of whole lines.
;; Start a fresh state if the stream is redrawn.  `omacs-markdown-insert'
;; renders a finished string.  `omacs-markdown-code-block-at' finds the source
;; range inside a fence, for copying.  Native code faces arrive on idle.
;; `omacs-markdown-project-file' resolves an existing local project reference.

;;; Code:

(require 'omacs)
(require 'browse-url)
(require 'button)
(require 'cl-lib)
(require 'font-lock)
(require 'rx)
(require 'subr-x)
(require 'treesit)

(declare-function omacs-files-visit "omacs-files" (file &optional line))
;; This is a special variable on Emacs 31, where it defaults to `ask'.
(defvar treesit-auto-install-grammar)
(defvar diff-refine)
(defvar diff-font-lock-syntax)
(defvar rng-nxml-auto-validate-flag)

(cl-defstruct (omacs-markdown--state (:constructor omacs-markdown--make-state))
  directory fence table)

(cl-defstruct (omacs-markdown--fence (:constructor omacs-markdown--make-fence))
  delimiter width language start (lines 0))

(cl-defstruct (omacs-markdown--row (:constructor omacs-markdown--make-row))
  start id cells separator)

(cl-defstruct (omacs-markdown--table (:constructor omacs-markdown--make-table))
  rows widths)

(defvar omacs-markdown--closed-fences nil
  "Fences awaiting fontification when the current decoration succeeds.")

(defconst omacs-markdown--inline-limit 2000)
(defconst omacs-markdown--fence-open
  (rx (repeat 0 3 " ") (group (or (>= 3 "`") (>= 3 "~")))
      (* blank) (group (* (not (any " \t\n\r"))))))
(defconst omacs-markdown--fence-close
  (rx (repeat 0 3 " ") (group (or (>= 3 "`") (>= 3 "~")))
      (* blank) eol))

;; Keep dispatch fixed: an info string must never select an arbitrary function.
;; The optional tree-sitter mode is useful only with its grammar already loaded
;; or installed.  The classic mode remains the fallback.
(defconst omacs-markdown--language-modes
  '((emacs-lisp-mode nil nil "elisp" "emacs-lisp" "el")
    (lisp-mode nil nil "lisp" "common-lisp" "cl")
    (scheme-mode nil nil "scheme" "racket")
    (python-mode python-ts-mode python "python" "py" "python3")
    (sh-mode bash-ts-mode bash "shell" "bash" "sh" "zsh" "shell-script")
    (c-mode c-ts-mode c "c")
    (c++-mode c++-ts-mode cpp "c++" "cpp" "cxx")
    (java-mode java-ts-mode java "java")
    (js-mode js-ts-mode javascript "javascript" "js" "jsx" "node")
    (typescript-mode typescript-ts-mode typescript "typescript" "ts")
    (nil tsx-ts-mode tsx "tsx")
    (js-json-mode json-ts-mode json "json")
    (yaml-mode yaml-ts-mode yaml "yaml" "yml")
    (conf-toml-mode toml-ts-mode toml "toml")
    (go-mode go-ts-mode go "go" "golang")
    (rust-mode rust-ts-mode rust "rust" "rs")
    (dockerfile-mode dockerfile-ts-mode dockerfile "dockerfile")
    (ruby-mode ruby-ts-mode ruby "ruby" "rb")
    (mhtml-mode html-ts-mode html "html")
    (nxml-mode nil nil "xml" "svg")
    (css-mode css-ts-mode css "css")
    (sql-mode sql-ts-mode sql "sql")
    (makefile-mode nil nil "make" "makefile")
    (diff-mode nil nil "diff" "patch")
    (conf-windows-mode nil nil "ini")))

(defconst omacs-markdown--heading (rx (repeat 0 3 " ") (repeat 1 6 "#") (or blank eol)))
(defconst omacs-markdown--bullet
  (rx (* blank) (or (any "-+*") (seq (repeat 1 9 digit) (any ".)"))) (+ blank)))
(defconst omacs-markdown--quote (rx (repeat 0 3 " ") ">"))
(defconst omacs-markdown--bold
  (rx (group (or "**" "__")) (not (any "*_ \t")) (*? nonl) (backref 1)))
(defconst omacs-markdown--emphasis
  (rx (group (any "*_")) (not (any "*_ \t")) (*? nonl) (backref 1)))
(defconst omacs-markdown--markdown-link
  (rx "[" (+ (or (not (any "[]\\\n")) (seq "\\" nonl))) "](" (* blank)
      (or (seq "<" (group (+ (not (any "<>\n")))) ">")
          (group (+ (or (not (any "[]()<> \t\n"))
                        (seq "(" (* (not (any "()\n"))) ")")))))
      (? (seq (+ blank) (or (seq "\"" (* (not (any "\"\n"))) "\"")
                            (seq "'" (* (not (any "'\n"))) "'"))))
      (* blank) ")"))
(defconst omacs-markdown--url-prefix
  (rx (or "https://" "http://")))
(defconst omacs-markdown--url
  (concat omacs-markdown--url-prefix (rx (+ (not (any " \t\n\r<>\"'`"))))))
(defconst omacs-markdown--line-number
  (rx (or (seq ":" (group-n 1 (in "1-9") (* digit)) (? "-" (+ digit)))
          (seq "#L" (group-n 1 (in "1-9") (* digit)) (? "-" (? "L") (+ digit))))))
(defconst omacs-markdown--target-line-reference
  (rx bos (group-n 2 (+ (not (any ":\n")))) (regexp omacs-markdown--line-number) eos))
(defconst omacs-markdown--bare-line-reference
  (rx (regexp omacs-markdown--line-number) symbol-end))
(defconst omacs-markdown--table-separator-cell (rx (* blank) (? ":") (+ "-") (? ":") (* blank)))

(defvar-keymap omacs-markdown--button-map
  :doc "Keymap for links in rendered Markdown."
  :parent button-map
  "<mouse-1>" #'push-button)

(define-button-type 'omacs-markdown--url-button
  'keymap omacs-markdown--button-map 'action #'omacs-markdown--browse 'follow-link t)
(define-button-type 'omacs-markdown--file-button
  'keymap omacs-markdown--button-map 'action #'omacs-markdown--visit 'follow-link t)

(defun omacs-markdown--browse (button)
  "Open BUTTON's web destination using `browse-url'."
  (browse-url (button-get button 'omacs-markdown--url)))

(defun omacs-markdown--visit (button)
  "Visit the project file referenced by BUTTON."
  (omacs-files-visit (button-get button 'omacs-file) (button-get button 'omacs-line)))

(defun omacs-markdown-make-state (&optional directory)
  "Return a fresh Markdown stream state resolving file links in DIRECTORY.
DIRECTORY defaults to the current buffer's `default-directory'."
  (omacs-markdown--make-state
   :directory (file-name-as-directory (expand-file-name (or directory default-directory)))))

(defun omacs-markdown--escaped-p (position)
  "Return non-nil when POSITION follows an odd number of backslashes."
  (save-excursion
    (goto-char position)
    (cl-oddp (skip-chars-backward "\\\\"))))

(defun omacs-markdown-project-file (path directory)
  "Resolve PATH to an existing file below DIRECTORY, or return nil."
  (when (and (omacs-local-file-name-p path) (omacs-local-file-name-p directory))
    (let* ((directory (file-name-as-directory (expand-file-name directory)))
           (file (expand-file-name path directory)))
      (when (and (omacs-local-file-name-p file)
                 (string-prefix-p directory file)
                 (file-in-directory-p file directory)
                 (file-exists-p file))
        file))))

(defun omacs-markdown--file-button (beg end file line)
  "Make BEG through END a button visiting FILE at LINE."
  (make-text-button beg end :type 'omacs-markdown--file-button
                    'omacs-file file 'omacs-line line
                    'help-echo (if line (format "%s:%d" file line) file))
  (add-face-text-property beg end 'link))

(defun omacs-markdown--url-button (beg end url)
  "Make BEG through END a button opening URL."
  (make-text-button beg end :type 'omacs-markdown--url-button
                    'omacs-markdown--url url 'help-echo url)
  (add-face-text-property beg end 'link))

(defun omacs-markdown--target-with-line (beg end target directory)
  "Link BEG through END when TARGET is a file reference below DIRECTORY."
  (when (string-match omacs-markdown--target-line-reference target)
    (let ((path (match-string 2 target))
          (line (string-to-number (match-string 1 target))))
      (when-let* ((file (omacs-markdown-project-file path directory)))
        (omacs-markdown--file-button beg end file line)
        t))))

(defun omacs-markdown--link-target (beg end target directory)
  "Link BEG through END when TARGET is a safe URL or a file in DIRECTORY."
  (cond
   ((omacs-web-url-p target)
    (omacs-markdown--url-button beg end target))
   ;; No arbitrary URI schemes, including `file:' and `javascript:'.
   ((omacs-markdown--target-with-line beg end target directory))
   ((not (string-match-p ":" target))
    (when-let* ((file (omacs-markdown-project-file target directory)))
      (omacs-markdown--file-button beg end file nil)))))

(defun omacs-markdown--code-spans (beg end directory)
  "Style code spans between BEG and END, resolving paths in DIRECTORY."
  (goto-char beg)
  (while (re-search-forward "`+" end t)
    (let ((start (match-beginning 0))
          (body (point))
          (width (- (match-end 0) (match-beginning 0)))
          close)
      (unless (omacs-markdown--escaped-p start)
        (while (and (not close) (re-search-forward "`+" end t))
          (when (= width (- (match-end 0) (match-beginning 0)))
            (setq close (match-beginning 0))))
        (if (not close)
            (goto-char body)
          (put-text-property start (point) 'omacs-markdown--inline-code t)
          (add-face-text-property start (point) 'font-lock-constant-face t)
          ;; Backticks disambiguate paths that contain spaces.
          (when (save-excursion
                  (goto-char body)
                  (search-forward " " close t))
            (omacs-markdown--target-with-line
             body close (string-trim (buffer-substring-no-properties body close)) directory)))))))

(defun omacs-markdown--markdown-links (beg end directory)
  "Decorate Markdown links between BEG and END in the context of DIRECTORY."
  (goto-char beg)
  (while (re-search-forward omacs-markdown--markdown-link end t)
    (let ((start (match-beginning 0))
          (finish (match-end 0))
          (href (if (match-beginning 1) 1 2)))
      (unless (or (omacs-markdown--escaped-p start)
                  (get-text-property start 'omacs-markdown--inline-code))
        ;; Protect the entire explicit link from the two bare-reference rules,
        ;; even when the target is not safe to open.
        (put-text-property start finish 'omacs-markdown--explicit-link t)
        (let* ((target (match-string-no-properties href))
               (target-start (match-beginning href))
               (target-end (match-end href)))
          ;; A label that looks like a URL must not point somewhere else.
          (if (and (omacs-web-url-p target)
                   (save-excursion
                     (goto-char (1+ start))
                     (looking-at-p "[[:blank:]`*_]*\\(?:[[:alpha:]][[:alnum:]+.-]*:\\S-\\|www\\.\\)")))
              (omacs-markdown--url-button target-start target-end target)
            (omacs-markdown--link-target start finish target directory)))))))

(defun omacs-markdown--url-end (beg end)
  "Trim surrounding prose punctuation from the URL between BEG and END.
Keep balanced parentheses and brackets."
  (let ((parens 0) (brackets 0))
    (save-excursion
      (goto-char beg)
      (while (re-search-forward "[][()]" end t)
        (pcase (char-before)
          (?\( (cl-incf parens))
          (?\) (cl-decf parens))
          (?\[ (cl-incf brackets))
          (?\] (cl-decf brackets))))
      (goto-char end)
      (while (cond
              ((memq (char-before) '(?. ?, ?! ?? ?\; ?: ?* ?_)))
              ((and (< parens 0) (eq (char-before) ?\))) (cl-incf parens))
              ((and (< brackets 0) (eq (char-before) ?\])) (cl-incf brackets)))
        (backward-char))
      (point))))

(defun omacs-markdown--bare-links (beg end directory)
  "Find bare URLs and file references between BEG and END in DIRECTORY."
  (let ((case-fold-search t))
    (goto-char beg)
    (while (re-search-forward omacs-markdown--url end t)
      (let* ((start (match-beginning 0))
             (previous (char-before start)))
        (unless (or (memq previous '(?: ?_))
                    (and previous (eq (char-syntax previous) ?w))
                    (get-text-property start 'omacs-markdown--explicit-link)
                    (get-text-property start 'button))
          (let ((finish (omacs-markdown--url-end start (point))))
            (when (save-excursion
                    (goto-char start)
                    (and (looking-at omacs-markdown--url-prefix) (< (match-end 0) finish)))
              (let ((target (buffer-substring-no-properties start finish)))
                (when (omacs-web-url-p target)
                  (omacs-markdown--url-button start finish target)))))))))
  (goto-char beg)
  (while (re-search-forward omacs-markdown--bare-line-reference end t)
    (let* ((colon (match-beginning 0))
           (finish (match-end 0))
           (start (save-excursion
                    (goto-char colon)
                    (skip-chars-backward "[:alnum:]_./~+@-" beg)
                    (point))))
      (unless (or (= start colon)
                  (get-text-property start 'omacs-markdown--explicit-link)
                  (get-text-property start 'button)
                  (memq (char-before start) '(?: ?\\)))
        (let ((line (string-to-number (match-string-no-properties 1)))
              (path (buffer-substring-no-properties start colon)))
          (when-let* ((file (omacs-markdown-project-file path directory)))
            (omacs-markdown--file-button start finish file line)))))))

(defun omacs-markdown--emphasize (beg end regexp face)
  "Search between BEG and END for REGEXP and apply FACE to eligible matches."
  (goto-char beg)
  (while (re-search-forward regexp end t)
    (let* ((start (match-beginning 0))
           (finish (match-end 0))
           (open-end (match-end 1))
           (close (- finish (- open-end start)))
           (delimiter (char-after start)))
      (if (or (omacs-markdown--escaped-p start)
              (omacs-markdown--escaped-p close)
              (memq (char-before close) '(?\s ?\t))
              (get-text-property start 'omacs-markdown--inline-code)
              (get-text-property close 'omacs-markdown--inline-code)
              (get-text-property start 'button)
              (get-text-property close 'button)
              (eq (char-before start) delimiter)
              (eq (char-after finish) delimiter)
              (and (= delimiter ?_)
                   (or (eq (char-syntax (or (char-before start) ?\s)) ?w)
                       (eq (char-syntax (or (char-after finish) ?\s)) ?w))))
          (goto-char open-end)
        (add-face-text-property start finish face)))))

(defun omacs-markdown--inline (beg end directory)
  "Decorate inline markup between BEG and END, resolving paths in DIRECTORY."
  (goto-char beg)
  (when (re-search-forward (rx (or (any "`[:*_") "#L")) end t)
    (omacs-markdown--code-spans beg end directory)
    (omacs-markdown--markdown-links beg end directory)
    (omacs-markdown--bare-links beg end directory)
    (omacs-markdown--emphasize beg end omacs-markdown--bold 'bold)
    (omacs-markdown--emphasize beg end omacs-markdown--emphasis 'italic)))

(defun omacs-markdown--table-pipes (beg end)
  "Return the separator positions between BEG and END in a table row."
  (let (pipes)
    (goto-char beg)
    (while (search-forward "|" end t)
      (let ((position (1- (point))))
        (unless (or (omacs-markdown--escaped-p position)
                    (get-text-property position 'omacs-markdown--inline-code))
          (push position pipes))))
    (nreverse pipes)))

(defun omacs-markdown--table-row (beg end)
  "Parse a possible table row between BEG and END."
  (when-let* ((pipes (omacs-markdown--table-pipes beg end)))
    (let* ((left (progn (goto-char beg) (skip-chars-forward " \t" end) (point)))
           (right (progn (goto-char end) (skip-chars-backward " \t" beg) (point)))
           (start (if (= (car pipes) left) (1+ (pop pipes)) beg))
           (measure-from beg)
           (separator t)
           cells)
      (dolist (stop pipes)
        (goto-char start)
        (setq separator (and separator (looking-at omacs-markdown--table-separator-cell)
                             (= (match-end 0) stop)))
        (push (cons (- stop beg) (string-width (buffer-substring-no-properties measure-from stop))) cells)
        (setq start (1+ stop) measure-from start))
      (when (< start right)
        (goto-char start)
        (setq separator (and separator (looking-at omacs-markdown--table-separator-cell)
                             (= (match-end 0) end)))
        (push (cons nil (string-width (buffer-substring-no-properties measure-from end))) cells))
      (when cells
        (let ((id (list t)))
          (put-text-property beg (1+ beg) 'omacs-markdown--table-row id)
          (omacs-markdown--make-row :start (copy-marker beg t) :id id
                                    :cells (vconcat (nreverse cells)) :separator separator))))))

(defun omacs-markdown--grow-table-widths (widths row)
  "Grow WIDTHS to fit ROW, returning non-nil if any column grew."
  (let ((cells (omacs-markdown--row-cells row)) changed)
    (dotimes (col (length widths))
      (let ((width (cdr (aref cells col))))
        (when (> width (aref widths col))
          (aset widths col width)
          (setq changed t))))
    changed))

(defun omacs-markdown--table-align (row widths &optional already-styled)
  "Set display padding in ROW based on WIDTHS.
When ALREADY-STYLED is non-nil, update padding without adding a face again."
  (let* ((marker (omacs-markdown--row-start row))
         (start (marker-position marker)))
    (when (and (eq (marker-buffer marker) (current-buffer))
               (<= (point-min) start) (< start (point-max))
               (eq (get-text-property start 'omacs-markdown--table-row)
                   (omacs-markdown--row-id row)))
      (save-excursion
        (goto-char start)
        (let ((end (line-end-position))
              (cells (omacs-markdown--row-cells row)))
          (unless already-styled
            (add-face-text-property start end 'fixed-pitch t))
          (dotimes (col (length widths))
            (let* ((cell (aref cells col))
                   (pos (and (car cell) (+ start (car cell))))
                   (padding (- (aref widths col) (cdr cell))))
              (when (and pos (< pos end) (eq (char-after pos) ?|))
                (if (> padding 0)
                    (put-text-property pos (1+ pos) 'display
                                       (concat (make-string padding ?\s) "|"))
                  (remove-text-properties pos (1+ pos) '(display nil)))))))))))

(defun omacs-markdown--table-line (beg end state)
  "Update the pipe table in STATE with the line between BEG and END."
  (let* ((row (omacs-markdown--table-row beg end))
         (table (omacs-markdown--state-table state))
         (widths (and table (omacs-markdown--table-widths table)))
         (previous (and table (car (omacs-markdown--table-rows table))))
         (columns (and row (length (omacs-markdown--row-cells row)))))
    (cond
     ((not row) (setf (omacs-markdown--state-table state) nil))
     ((and widths (= columns (length widths)))
      (when (omacs-markdown--grow-table-widths widths row)
        (dolist (earlier (omacs-markdown--table-rows table))
          (omacs-markdown--table-align earlier widths t)))
      (push row (omacs-markdown--table-rows table))
      (omacs-markdown--table-align row widths))
     ((and previous (not widths)
           (not (omacs-markdown--row-separator previous)) (omacs-markdown--row-separator row)
           (= columns (length (omacs-markdown--row-cells previous))))
      (setq widths (make-vector columns 0))
      (omacs-markdown--grow-table-widths widths previous)
      (omacs-markdown--grow-table-widths widths row)
      (setf (omacs-markdown--table-widths table) widths
            (omacs-markdown--table-rows table) (list row previous))
      (omacs-markdown--table-align previous widths)
      (omacs-markdown--table-align row widths))
     (t (setf (omacs-markdown--state-table state) (omacs-markdown--make-table :rows (list row)))))))

(defun omacs-markdown--fence-mark (beg end next fence kind)
  "Mark BEG through END, including the newline at NEXT, as part of FENCE.
KIND is `open' or `close' on a delimiter line and nil inside the block."
  (add-text-properties beg next (list 'omacs-markdown--code-block fence 'omacs-markdown--fence kind))
  (add-face-text-property beg end (if kind 'font-lock-comment-delimiter-face 'font-lock-string-face) t))

(defun omacs-markdown--modes (language)
  "Return the fixed mode dispatch entry for LANGUAGE."
  (when language
    (let ((key (downcase language)))
      (cl-find-if (lambda (entry) (member key (nthcdr 3 entry))) omacs-markdown--language-modes))))

(defun omacs-markdown--mode (modes)
  "Select an available major mode from the MODES entry."
  (pcase-let ((`(,classic ,native ,grammar . ,_) modes))
    (cond
     ((and native (fboundp native) (treesit-ready-p grammar t)) native)
     ((and classic (fboundp classic)) classic))))

(defun omacs-markdown--same-code-p (start end fence digest tick)
  "Return non-nil if START to END still identifies the queued FENCE text.
DIGEST checks the content if TICK no longer matches the buffer's tick."
  (and (<= (point-min) start) (< start end) (<= end (point-max))
       (not (text-property-not-all start end 'omacs-markdown--code-block fence))
       (or (= tick (buffer-chars-modified-tick))
           (equal digest (secure-hash 'sha1 (current-buffer) start end)))))

(defun omacs-markdown--copy-code-faces (source start)
  "Transfer face properties from SOURCE to the current buffer at START."
  (let* ((pos (with-current-buffer source (point-min)))
         (limit (with-current-buffer source (point-max)))
         (offset (- start pos)))
    (with-silent-modifications
      (while (< pos limit)
        (let ((next (next-single-property-change pos 'face source limit))
              (face (get-text-property pos 'face source)))
          (when face
            (add-face-text-property (+ offset pos) (+ offset next) face))
          (setq pos next))))))

(defun omacs-markdown--apply-code-faces (start end fence digest tick)
  "Apply scratch faces between START and END if FENCE still matches.
DIGEST and TICK identify its original body text."
  (let ((source (current-buffer)))
    (when-let* ((buffer (marker-buffer start)))
      (with-current-buffer buffer
        (save-restriction
          (widen)
          (when (omacs-markdown--same-code-p start end fence digest tick)
            (omacs-markdown--copy-code-faces source start)))))))

(defun omacs-markdown--fontify (start end fence modes digest tick)
  "Fontify the fenced block at markers START and END using MODES on idle.
FENCE, DIGEST and TICK identify the text queued for fontification."
  (unwind-protect
      (condition-case nil
          (when-let* ((buffer (marker-buffer start))
                      (text (with-current-buffer buffer
                              (save-restriction
                                (widen)
                                (when (omacs-markdown--same-code-p start end fence digest tick)
                                  (buffer-substring-no-properties start end))))))
            (with-temp-buffer
              (insert text)
              (let ((treesit-auto-install-grammar nil)
                    (change-major-mode-hook nil)
                    (default-directory temporary-file-directory)
                    (diff-refine nil)
                    (diff-font-lock-syntax nil)
                    (rng-nxml-auto-validate-flag nil)
                    (inhibit-message t)
                    (message-log-max nil)
                    (scratch-tick (buffer-chars-modified-tick)))
                (when-let* ((mode (omacs-markdown--mode modes)))
                  (delay-mode-hooks (funcall mode))
                  (widen)
                  (font-lock-ensure (point-min) (point-max))
                  (when (= scratch-tick (buffer-chars-modified-tick))
                    (omacs-markdown--apply-code-faces start end fence digest tick))))))
        ;; A major mode or its optional grammar may be unusable.
        (error nil))
    (set-marker start nil)
    (set-marker end nil)))

(defun omacs-markdown--close-fence (beg end next fence state)
  "Mark the delimiter from BEG to END and NEXT, closing FENCE in STATE."
  (omacs-markdown--fence-mark beg end next fence 'close)
  (setf (omacs-markdown--state-fence state) nil)
  (push (cons fence beg) omacs-markdown--closed-fences))

(defun omacs-markdown--fontify-closed-fence (fence beg)
  "Schedule fontification for FENCE whose closing delimiter starts at BEG."
  (let ((start (omacs-markdown--fence-start fence)))
    (setf (omacs-markdown--fence-start fence) nil)
    (if-let* (((< start beg))
              ((<= (omacs-markdown--fence-lines fence) omacs-fontify-code-max-lines))
              (modes (omacs-markdown--modes (omacs-markdown--fence-language fence))))
        (run-with-idle-timer 0 nil #'omacs-markdown--fontify
                             start (copy-marker beg) fence modes
                             (secure-hash 'sha1 (current-buffer) start beg)
                             (buffer-chars-modified-tick))
      (set-marker start nil))))

(defun omacs-markdown--open-fence-p (end)
  "Return non-nil with match data if the line at point opens a fence by END."
  (and (looking-at omacs-markdown--fence-open)
       (or (eq (char-after (match-beginning 1)) ?~)
           (save-excursion
             (save-match-data
               (goto-char (match-end 1))
               (not (search-forward "`" end t)))))))

(defun omacs-markdown--close-fence-p (fence)
  "Return non-nil if the line at point is a matching closer for FENCE."
  (and (looking-at omacs-markdown--fence-close)
       (= (char-after (match-beginning 1)) (omacs-markdown--fence-delimiter fence))
       (>= (- (match-end 1) (match-beginning 1)) (omacs-markdown--fence-width fence))))

(defun omacs-markdown--line (beg end next state)
  "Decorate BEG through END, advancing STATE to the next line at NEXT."
  (goto-char beg)
  (let ((fence (omacs-markdown--state-fence state)))
    (cond
     (fence
      (if (omacs-markdown--close-fence-p fence)
          (omacs-markdown--close-fence beg end next fence state)
        (cl-incf (omacs-markdown--fence-lines fence))
        (omacs-markdown--fence-mark beg end next fence nil)))
     ((omacs-markdown--open-fence-p end)
      (let* ((language (match-string-no-properties 2))
             (fence (omacs-markdown--make-fence
                     :delimiter (char-after (match-beginning 1))
                     :width (- (match-end 1) (match-beginning 1))
                     :language (unless (string-empty-p language) language)
                     :start (copy-marker next))))
        (setf (omacs-markdown--state-fence state) fence
              (omacs-markdown--state-table state) nil)
        (omacs-markdown--fence-mark beg end next fence 'open)))
     (t
      (cond
       ((looking-at omacs-markdown--heading)
        (add-face-text-property beg end 'font-lock-function-name-face t))
       ((looking-at omacs-markdown--bullet)
        (add-face-text-property beg (match-end 0) 'font-lock-keyword-face t))
       ((looking-at omacs-markdown--quote)
        (add-face-text-property beg end 'font-lock-comment-face t)))
      (if (> (- end beg) omacs-markdown--inline-limit)
          (setf (omacs-markdown--state-table state) nil)
        (omacs-markdown--inline beg end (omacs-markdown--state-directory state))
        (omacs-markdown--table-line beg end state))))))

(defun omacs-markdown-decorate (beg end state)
  "Decorate whole lines between BEG and END in place, advancing STATE.
Pass each line once, in order.  Include each terminating newline if present.
An unterminated final line is treated as complete; do not pass an incomplete
stream line until its newline arrives or the stream closes."
  (let* ((fence (omacs-markdown--state-fence state))
         (lines (and fence (omacs-markdown--fence-lines fence)))
         (table (omacs-markdown--state-table state))
         (rows (and table (omacs-markdown--table-rows table)))
         (widths (and table (copy-sequence (omacs-markdown--table-widths table))))
         (omacs-markdown--closed-fences nil)
         complete)
    (cl-flet ((decorate-lines ()
                (save-excursion
                  (save-match-data
                    (let ((case-fold-search nil))
                      (while (< beg end)
                        (goto-char beg)
                        (let* ((newline (search-forward "\n" end t))
                               (next (or newline end)))
                          (omacs-markdown--line beg (if newline (1- next) next) next state)
                          (setq beg next))))))))
      (unwind-protect
          (progn
            ;; The transcript records property edits for rollback; other
            ;; callers want only the usual silent decoration.
            (if inhibit-modification-hooks
                (decorate-lines)
              (with-silent-modifications (decorate-lines)))
            (setq complete t))
        (unless complete
          (setf (omacs-markdown--state-fence state) fence
                (omacs-markdown--state-table state) table)
          (when fence
            (setf (omacs-markdown--fence-lines fence) lines))
          (when table
            (setf (omacs-markdown--table-rows table) rows
                  (omacs-markdown--table-widths table) widths)))))
    (dolist (closed (nreverse omacs-markdown--closed-fences))
      (omacs-markdown--fontify-closed-fence (car closed) (cdr closed)))))

(defun omacs-markdown-insert (text &optional directory)
  "Insert and decorate finished Markdown TEXT at point.
Resolve file links in DIRECTORY, defaulting to `default-directory'."
  (let ((beg (point)))
    (insert (substring-no-properties text))
    (omacs-markdown-decorate beg (point) (omacs-markdown-make-state directory))))

(defun omacs-markdown-code-block-at (position)
  "Return (BEG END LANGUAGE) for the fenced code block at POSITION, or nil.
BEG and END bound the source, excluding the delimiters.  LANGUAGE is the
fence's info-string language, or nil if none was given.  The result includes
content decorated so far if the fence is still open."
  (when-let* ((fence (get-text-property position 'omacs-markdown--code-block)))
    (let* ((first (or (previous-single-property-change (1+ position) 'omacs-markdown--code-block)
                      (point-min)))
           (last (next-single-property-change position 'omacs-markdown--code-block nil (point-max)))
           (beg (next-single-property-change first 'omacs-markdown--fence nil last))
           (end (if (eq (get-text-property (1- last) 'omacs-markdown--fence) 'close)
                    (or (previous-single-property-change last 'omacs-markdown--fence nil beg) beg)
                  last)))
      (list beg end (omacs-markdown--fence-language fence)))))

(provide 'omacs-markdown)
;;; omacs-markdown.el ends here
