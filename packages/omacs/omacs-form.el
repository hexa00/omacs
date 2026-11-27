;;; omacs-form.el --- Native buffers for omp HTML forms  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Antoine Tremblay
;; SPDX-License-Identifier: GPL-3.0-or-later

;; This file is part of omacs.
;;
;; omacs is free software: you can redistribute it and/or modify it under
;; the terms of the GNU General Public License as published by the Free
;; Software Foundation, either version 3 of the License, or (at your option)
;; any later version.
;;
;; omacs is distributed in the hope that it will be useful, but WITHOUT ANY
;; WARRANTY; without even the implied warranty of MERCHANTABILITY or FITNESS
;; FOR A PARTICULAR PURPOSE.  See the GNU General Public License for more details.
;;
;; You should have received a copy of the GNU General Public License along
;; with omacs.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Parse omp forms as inert HTML and answer them in a `widget.el' buffer.
;; `omacs-form-parse' returns an opaque model; `omacs-form-first-question'
;; extracts a transcript caption.  `omacs-form-open' and `omacs-form-open-ask'
;; return undisplayed buffers with answer and cancel callbacks.
;; `omacs-form-expire' freezes a pending form without answering it.
;; `omacs-form-mode' supplies `omacs-form-submit' and `omacs-form-cancel',
;; each of which closes the buffer once its callback accepted.
;;
;; Wire semantics come from omp's html-form/parse.ts and data.ts.  We show
;; image descriptions only, and deliberately fall back for mixed same-name
;; controls.  Patterns outside the faithful Emacs subset are marked unchecked.

;;; Code:

(require 'omacs)
(require 'cl-lib)
(require 'dom)
(require 'rx)
(require 'puny)
(require 'subr-x)
(require 'ucs-normalize)
(require 'url-util)
(require 'wid-edit)

(declare-function libxml-parse-html-region "xml.c" (&optional start end base-url))

(cl-defstruct (omacs-form--option (:constructor omacs-form--option-create))
  value label checked disabled recommended description preview)

(cl-defstruct (omacs-form--field (:constructor omacs-form--field-create))
  name type label required options multi other value placeholder rows
  min max min-length max-length pattern regexp)

(cl-defstruct (omacs-form--model (:constructor omacs-form--model-create))
  blocks fields hidden)

(cl-defstruct (omacs-form--builder (:constructor omacs-form--builder-create))
  blocks fields hidden names labels inline (depth 0))

(defconst omacs-form--skip-tags
  '(button comment frame frameset head iframe link meta noembed noframes
    noscript script style template title))

(defconst omacs-form--block-tags
  '(address article aside blockquote dd details div dl dt figcaption figure
    footer header li main nav p section))

(defconst omacs-form--heading-tags '(h1 h2 h3 h4 h5 h6 summary))
(defconst omacs-form--control-tags '(input select textarea))
(defconst omacs-form--raw-tags
  '("script" "style" "textarea" "title" "iframe" "xmp" "noembed" "noframes"))
(defconst omacs-form--space "[\t\n\v\f\r \u00a0\u1680\u2000-\u200a\u2028\u2029\u202f\u205f\u3000\ufeff]")
(defconst omacs-form--trim-space (concat omacs-form--space "+"))

(defvar omacs-form--warned-no-libxml nil)

(defun omacs-form--libxml-p ()
  (or (and (fboundp 'libxml-available-p) (libxml-available-p))
      (unless omacs-form--warned-no-libxml
        (setq omacs-form--warned-no-libxml t)
        (message "omacs: Emacs has no libxml2; forms will open as source")
        nil)))

;; Check at module startup, and on use in case the load preceded availability.
(omacs-form--libxml-p)

(defun omacs-form--normalize-html ()
  "Make bare control attributes explicit in the current HTML buffer."
  ;; Scan whole tags so values and raw text are not mistaken for attributes.
  (let ((case-fold-search t))
    (goto-char (point-min))
    (while (search-forward "<" nil t)
      (cond
       ((looking-at "!--")
        (unless (re-search-forward "-->\\|--!>" nil t)
          (goto-char (point-max))))
       ((looking-at "[!?]")
        (unless (search-forward ">" nil t)
          (goto-char (point-max))))
       ((looking-at "\\([A-Za-z][^ \t\n\r\f/>]*\\)")
        (let ((tag (downcase (match-string 1))))
          (goto-char (match-end 0))
          (while (looking-at
                  "[ \t\n\r\f]*\\([^ \t\n\r\f/=>\"']+\\)\\(?:[ \t\n\r\f]*=[ \t\n\r\f]*\\(?:\"[^\"]*\"\\|'[^']*'\\|[^ \t\n\r\f>\"']*\\)\\)?")
            (goto-char (match-end 0))
            (when (and (= (point) (match-end 1))
                       (member (downcase (match-string 1))
                               '("checked" "disabled" "multiple" "required" "selected")))
              (insert "=\"\"")))
          (when (looking-at "[ \t\n\r\f]*/?>")
            (goto-char (match-end 0))
            (cond
             ((equal tag "plaintext") (goto-char (point-max)))
             ((member tag omacs-form--raw-tags)
              (omacs-form--skip-raw-text tag))))))))))

(defun omacs-form--skip-raw-text (tag)
  (let* ((start (point))
         (end (if (re-search-forward (concat "</" tag "[ \t\n\r\f/>]") nil t)
                  (match-beginning 0)
                (point-max))))
    (goto-char end)
    (when (equal tag "textarea")
      ;; Preserve literal markup as textarea value, letting libxml decode
      (save-restriction
        (narrow-to-region start end)
        (goto-char (point-min))
        (while (search-forward "<" nil t)
          (replace-match "&lt;" t t))))))

(defun omacs-form--source-password-type-p (value)
  (let ((decoded
         (replace-regexp-in-string
          "&#\\(?:x[[:xdigit:]]+\\|[0-9]+\\);?"
          (lambda (ref)
            (let* ((hex (memq (aref ref 2) '(?x ?X)))
                   (code (string-to-number (substring ref (if hex 3 2)) (if hex 16 10))))
              (if (< code 128) (string code) "?")))
          value t t)))
    (equal (downcase decoded) "password")))

(defun omacs-form--mask-source-passwords (html)
  "Mask password input values in the displayed source, without modifying HTML."
  (let ((attribute (concat "[ \t\n\r\f/]*\\([^ \t\n\r\f/<>=\"']+\\)"
                           "\\(?:[ \t\n\r\f]*=[ \t\n\r\f]*"
                           "\\(\"[^\"]*\\(?:\"\\|\\'\\)\\|'[^']*\\(?:'\\|\\'\\)\\|[^ \t\n\r\f>]*\\)\\)?"))
        (case-fold-search t)
        (scan 0)
        (kept 0)
        parts)
    (while (string-match "<\\(?:!--\\|\\([A-Za-z][^ \t\n\r\f/><]*\\)\\)" html scan)
      (let* ((tag (and (match-beginning 1) (downcase (match-string 1 html))))
             (input (equal tag "input"))
             (pos (match-end 0))
             password values)
        ;; Scan complete attributes; a quoted value can contain `>' or
        ;; another apparent attribute.  Treat an unfinished quote as EOF.
        (while (and tag
                    (string-match attribute html pos)
                    (= (match-beginning 0) pos))
          (setq pos (match-end 0))
          (when (and input (match-beginning 2))
            (pcase (downcase (match-string 1 html))
              ("value" (push (cons (match-beginning 2) (match-end 2)) values))
              ("type"
               (let ((type (match-string 2 html)))
                 (when (or (string-prefix-p "\"" type) (string-prefix-p "'" type))
                   (setq type (substring type 1 -1)))
                 (when (omacs-form--source-password-type-p type)
                   (setq password t)))))))
        (setq scan
              (cond
               ((not tag)
                (if (string-match "-->\\|--!>" html pos) (match-end 0) (length html)))
               ((equal tag "plaintext") (length html))
               ((member tag omacs-form--raw-tags)
                (if (string-match (concat "</" tag "[ \t\n\r\f/>]") html pos)
                    (match-end 0)
                  (length html)))
               (t pos)))
        (when password
          (dolist (range (nreverse values))
            (push (substring html kept (car range)) parts)
            (push "\"…\"" parts)
            (setq kept (cdr range))))))
    (if parts
        (apply #'concat (nreverse (cons (substring html kept) parts)))
      html)))

(defun omacs-form--inline-face (tag)
  (pcase tag
    ((or 'b 'strong) 'bold)
    ((or 'em 'i) 'italic)
    ((or 'code 'kbd 'samp 'tt) 'fixed-pitch)))

(defun omacs-form--trim (text)
  (string-trim text omacs-form--trim-space omacs-form--trim-space))

(defun omacs-form--one-line (text)
  (omacs-form--trim (replace-regexp-in-string omacs-form--trim-space " " text t t)))

(defun omacs-form--normalize-text (text)
  (omacs-form--trim
   (replace-regexp-in-string " ?\n ?" "\n"
                             (replace-regexp-in-string "[ \t\v\f\r]+" " " text t t) t t)))

(defun omacs-form--styled (text face)
  (if face (propertize text 'face face) text))

(defun omacs-form--nodes (node tags &optional stop)
  "Return descendants of NODE matching TAGS, excluding skipped subtrees.
Do not descend through a node of type STOP."
  (let (nodes)
    (cl-labels ((visit (child)
                  (when (and (consp child)
                             (not (memq (dom-tag child) omacs-form--skip-tags)))
                    (when (memq (dom-tag child) tags)
                      (push child nodes))
                    (unless (eq (dom-tag child) stop)
                      (mapc #'visit (dom-children child))))))
      (mapc #'visit (dom-children node)))
    (nreverse nodes)))

(defun omacs-form--label-text (node)
  (let (parts)
    (cl-labels
        ((visit (child face)
           (cond
            ((stringp child) (push (omacs-form--styled child face) parts))
            ((consp child)
             (let ((tag (dom-tag child)))
               (cond
                ((or (memq tag omacs-form--skip-tags)
                     (memq tag omacs-form--control-tags)
                     (eq tag 'svg)))
                ((eq tag 'br) (push "\n" parts))
                ((eq tag 'img)
                 (push (omacs-form--styled (or (dom-attr child 'alt) "") face) parts))
                (t
                 (when (or (memq tag omacs-form--block-tags)
                           (memq tag omacs-form--heading-tags))
                   (push " " parts))
                 (dolist (part (dom-children child))
                   (visit part (or (omacs-form--inline-face tag) face))))))))))
      (dolist (child (dom-children node))
        (visit child nil)))
    (omacs-form--normalize-text (apply #'concat (nreverse parts)))))

(defun omacs-form--xml-text (node)
  ;; Unlike `dom-texts', preserve adjacency and whitespace from the document.
  (let (parts)
    (cl-labels ((visit (child)
                  (cond
                   ((stringp child) (push child parts))
                   ((and (consp child) (not (memq (dom-tag child) omacs-form--skip-tags)))
                    (mapc #'visit (dom-children child))))))
      (mapc #'visit (dom-children node)))
    (apply #'concat (nreverse parts))))

(defun omacs-form--labels (root)
  (let ((ids (make-hash-table :test #'equal))
        (labels (make-hash-table :test #'equal)))
    (dolist (node (omacs-form--nodes root omacs-form--control-tags))
      (when-let* ((id (dom-attr node 'id)))
        (puthash id t ids)))
    (dolist (label (omacs-form--nodes root '(label)))
      (when-let* ((target (dom-attr label 'for))
                  ((gethash target ids))
                  ((not (gethash target labels))))
        (puthash target label labels)))
    labels))

(defun omacs-form--emit (builder kind &rest data)
  (push (cons kind data) (omacs-form--builder-blocks builder)))

(defun omacs-form--flush (builder &optional heading)
  (when (omacs-form--builder-inline builder)
    (let ((text (omacs-form--normalize-text
                 (apply #'concat (nreverse (omacs-form--builder-inline builder))))))
      (setf (omacs-form--builder-inline builder) nil)
      (unless (string-empty-p text)
        (omacs-form--emit builder (if heading 'heading 'text) text)))))

(defun omacs-form--add-field (builder field)
  (push field (omacs-form--builder-fields builder))
  (omacs-form--emit builder 'field field))

(defun omacs-form--select-options (node multi)
  (let ((options
         (mapcar (lambda (option)
                   (let ((text (omacs-form--one-line (omacs-form--xml-text option))))
                     (omacs-form--option-create
                      :label text :value (or (dom-attr option 'value) text)
                      :checked (assq 'selected (dom-attributes option))
                      :disabled (assq 'disabled (dom-attributes option)))))
                 (omacs-form--nodes node '(option)))))
    (unless (or multi (cl-some #'omacs-form--option-checked options))
      (when-let* ((first (cl-find-if-not #'omacs-form--option-disabled options)))
        (setf (omacs-form--option-checked first) t)))
    options))

(defun omacs-form--control-label (builder node wrapping)
  (or (and wrapping (not (string-empty-p wrapping)) wrapping)
      (when-let* ((external (gethash (dom-attr node 'id) (omacs-form--builder-labels builder))))
        (omacs-form--label-text external))
      (omacs-form--normalize-text (or (dom-attr node 'aria-label) (dom-attr node 'title) ""))))

(defun omacs-form--add-choice (builder node type name required label key previous)
  (let* ((value (dom-attr node 'value))
         (option (omacs-form--option-create
                  :value (or value "on")
                  :label (if (string-empty-p label) (or value name) label)
                  :checked (assq 'checked (dom-attributes node))
                  :disabled (assq 'disabled (dom-attributes node)))))
    (if previous
        (progn
          (push option (omacs-form--field-options previous))
          (when required
            (setf (omacs-form--field-required previous) t)))
      (let ((field (omacs-form--field-create :type type :name name :label ""
                                            :required required :multi (equal type "checkbox")
                                            :options (list option))))
        (puthash key (cons type field) (omacs-form--builder-names builder))
        (omacs-form--add-field builder field)))))

(defun omacs-form--attr-number (node attribute)
  (when-let* ((value (dom-attr node attribute)))
    (omacs-form--number value)))

(defun omacs-form--text-field (node type name required label)
  (let* ((multi (eq (dom-tag node) 'textarea))
         (pattern (and (not multi) (dom-attr node 'pattern))))
    (omacs-form--field-create
     :type type :name name :label (if (string-empty-p label)
                                     (replace-regexp-in-string "[_-]+" " " name)
                                   label)
     :required required :placeholder (or (dom-attr node 'placeholder) "")
     :value (if multi
                (replace-regexp-in-string "\\`\r?\n" "" (omacs-form--xml-text node))
              (or (dom-attr node 'value) ""))
     :rows (and multi (or (omacs-form--attr-number node 'rows) 4))
     :min (unless multi (omacs-form--attr-number node 'min))
     :max (unless multi (omacs-form--attr-number node 'max))
     :min-length (omacs-form--attr-number node 'minlength)
     :max-length (omacs-form--attr-number node 'maxlength)
     :pattern (and pattern (not (string-empty-p pattern)) pattern)
     :regexp (and pattern (omacs-form--pattern pattern)))))

(defun omacs-form--control (builder node &optional wrapping)
  (omacs-form--flush builder)
  (let* ((tag (dom-tag node))
         (type (if (eq tag 'input) (downcase (or (dom-attr node 'type) "text"))
                 (symbol-name tag)))
         (name (or (dom-attr node 'name) ""))
         (attrs (dom-attributes node))
         (multi (and (eq tag 'select) (assq 'multiple attrs)))
         (kind (if multi "select-multiple" type))
         ;; Unnamed controls are grouped, but do not share a wire key.
         (key (if (string-empty-p name) (list kind) name))
         (required (and (assq 'required attrs) t))
         (names (omacs-form--builder-names builder))
         (previous (gethash key names)))
    (unless (member type '("button" "file" "image" "reset" "submit"))
      (when (and previous (not (equal kind (car previous))))
        (throw 'omacs-form--mixed nil))
      (unless previous
        (puthash key (list kind) names))
      (let ((label (omacs-form--control-label builder node wrapping)))
        (cond
         ((eq tag 'select)
          (omacs-form--add-field
           builder (omacs-form--field-create :type type :multi multi :name name :label label
                                             :required required
                                             :options (omacs-form--select-options node multi))))
         ((equal type "hidden")
          (unless (string-empty-p name)
            (push (cons name (or (dom-attr node 'value) "")) (omacs-form--builder-hidden builder))))
         ((member type '("radio" "checkbox"))
          (omacs-form--add-choice builder node type name required label key (cdr previous)))
         (t (omacs-form--add-field builder (omacs-form--text-field node type name required label))))))))

(defun omacs-form--finish-field (field)
  (when (member (omacs-form--field-type field) '("radio" "checkbox"))
    (setf (omacs-form--field-options field) (nreverse (omacs-form--field-options field)))
    (let ((options (omacs-form--field-options field))
          (case-fold-search t))
      (setf (omacs-form--field-other field)
            (and (cdr options)
                 (not (cl-some (lambda (option)
                                 (string-match-p "\\`other\\(?:[^A-Za-z0-9_]\\|\\'\\)"
                                                 (omacs-form--trim (omacs-form--option-label option))))
                               options)))))))

(defun omacs-form--walk-label (builder node face)
  (unless (eq node (gethash (dom-attr node 'for) (omacs-form--builder-labels builder)))
    (if-let* ((controls (omacs-form--nodes node omacs-form--control-tags)))
        (let ((label (omacs-form--label-text node)))
          (dolist (control controls)
            (omacs-form--control builder control label)))
      (omacs-form--walk-children builder node face))))

(defun omacs-form--walk-fieldset (builder node)
  (omacs-form--flush builder)
  (let ((legend (assq 'legend (dom-children node)))
        (top (zerop (omacs-form--builder-depth builder))))
    (when (or top legend)
      (omacs-form--emit builder (if top 'section 'heading)
                        (if legend (omacs-form--label-text legend) "")))
    (cl-incf (omacs-form--builder-depth builder))
    (dolist (child (dom-children node))
      (unless (eq child legend)
        (omacs-form--walk builder child nil)))
    (omacs-form--flush builder)
    (cl-decf (omacs-form--builder-depth builder))
    (when top
      (omacs-form--emit builder 'section ""))))

(defun omacs-form--walk-list (builder node)
  (omacs-form--flush builder)
  (if (omacs-form--nodes node omacs-form--control-tags)
      (progn
        (omacs-form--walk-children builder node nil)
        (omacs-form--flush builder))
    (let ((items (mapcar #'omacs-form--label-text (omacs-form--nodes node '(li) 'li))))
      (when items
        (omacs-form--emit builder 'list (eq (dom-tag node) 'ol) items)))))

(defun omacs-form--cells (row)
  (cl-remove-if-not (lambda (node) (and (consp node) (memq (dom-tag node) '(td th))))
                    (dom-children row)))

(defun omacs-form--walk-matrix (builder rows)
  (let (header)
    (dolist (row rows)
      (let* ((cells (omacs-form--cells row))
             (controls (mapcar (lambda (cell) (omacs-form--nodes cell omacs-form--control-tags)) cells)))
        (if (and (cl-every (lambda (cell) (eq (dom-tag cell) 'th)) cells)
                 (not (cl-some #'identity controls)))
            (setq header (mapcar #'omacs-form--label-text cells))
          (let (captions)
            (cl-mapc (lambda (cell entries)
                       (unless entries
                         (let ((text (omacs-form--label-text cell)))
                           (unless (string-empty-p text) (push text captions)))))
                     cells controls)
            (when captions
              (omacs-form--emit builder 'text (string-join (nreverse captions) " · "))))
          (cl-loop for cell in cells for entries in controls for column from 0 do
                   (let ((labels (omacs-form--nodes cell '(label))))
                     (dolist (control entries)
                       (let* ((own (cl-find-if (lambda (label)
                                                (memq control (omacs-form--nodes label omacs-form--control-tags)))
                                              labels))
                              (text (omacs-form--label-text (or own cell))))
                         (omacs-form--control builder control
                                              (if (string-empty-p text) (nth column header) text)))))))))))

(defun omacs-form--walk-table (builder node)
  (omacs-form--flush builder)
  (let ((rows (omacs-form--nodes node '(tr) 'table)))
    (if (omacs-form--nodes node omacs-form--control-tags)
        (omacs-form--walk-matrix builder rows)
      (let ((head-rows (omacs-form--nodes (assq 'thead (dom-children node)) '(tr)))
            (in-header t))
        (when rows
          (omacs-form--emit
           builder 'table
           (mapcar (lambda (row)
                     (let* ((cells (omacs-form--cells row))
                            (labels (mapcar #'omacs-form--label-text cells)))
                       (setq in-header (and in-header
                                            (or (memq row head-rows)
                                                (cl-every (lambda (cell) (eq (dom-tag cell) 'th)) cells))))
                       (if in-header
                           (mapcar (lambda (label) (omacs-form--styled label 'bold)) labels)
                         labels)))
                   rows)))))))

(defun omacs-form--walk-children (builder node face)
  (dolist (child (dom-children node))
    (omacs-form--walk builder child face)))

(defun omacs-form--walk (builder node face)
  (cond
   ((stringp node) (push (omacs-form--styled node face) (omacs-form--builder-inline builder)))
   ((and (consp node) (not (memq (dom-tag node) omacs-form--skip-tags)))
    (let ((tag (dom-tag node)))
      (pcase tag
        ('br (push "\n" (omacs-form--builder-inline builder)))
        ('hr (omacs-form--flush builder))
        ((or 'input 'select 'textarea) (omacs-form--control builder node))
        ('label (omacs-form--walk-label builder node face))
        ('fieldset (omacs-form--walk-fieldset builder node))
        ((or 'ul 'ol) (omacs-form--walk-list builder node))
        ('table (omacs-form--walk-table builder node))
        ('pre
         (omacs-form--flush builder)
         (omacs-form--emit builder 'pre (string-trim-right
                                         (string-remove-prefix "\n" (omacs-form--xml-text node)))))
        ((or 'img 'svg)
         (omacs-form--flush builder)
         (let ((alt (omacs-form--trim
                     (or (if (eq tag 'img) (dom-attr node 'alt)
                           (or (dom-attr node 'aria-label)
                               (omacs-form--xml-text (assq 'title (dom-children node)))))
                         ""))))
           (unless (string-empty-p alt)
             (omacs-form--emit builder 'image alt))))
        ((guard (or (memq tag omacs-form--block-tags) (memq tag omacs-form--heading-tags)
                    (eq tag 'legend)))
         (omacs-form--flush builder)
         (omacs-form--walk-children builder node face)
         (omacs-form--flush builder (or (eq tag 'legend) (memq tag omacs-form--heading-tags))))
        (_ (omacs-form--walk-children builder node (or (omacs-form--inline-face tag) face))))))))

(defun omacs-form-parse (html)
  "Parse HTML into an opaque form model for the first form or HTML fragment.
Return nil if the form has no named controls, has incompatible shared
names or cannot be parsed.  No URLs in HTML are fetched."
  (when (omacs-form--libxml-p)
    (catch 'omacs-form--mixed
      (let* ((dom (with-temp-buffer
                    (insert html)
                    (omacs-form--normalize-html)
                    (condition-case nil
                        (libxml-parse-html-region (point-min) (point-max))
                      (error nil))))
             (root (or (car (omacs-form--nodes dom '(form))) dom))
             (builder (omacs-form--builder-create :names (make-hash-table :test #'equal)
                                                  :labels (omacs-form--labels root))))
        (omacs-form--walk-children builder root nil)
        (omacs-form--flush builder)
        (let ((fields (nreverse (omacs-form--builder-fields builder)))
              (hidden (nreverse (omacs-form--builder-hidden builder))))
          (when (or hidden (cl-some (lambda (field) (not (string-empty-p (omacs-form--field-name field)))) fields))
            (mapc #'omacs-form--finish-field fields)
            (omacs-form--model-create :fields fields :hidden hidden
                                      :blocks (nreverse (omacs-form--builder-blocks builder)))))))))

(defun omacs-form-first-question (html)
  "Return the first named field's question in HTML, or a generic card caption."
  (let ((form (omacs-form-parse html))
        (title "")
        (caption ""))
    (or (when form
          (cl-loop for (kind value) in (omacs-form--model-blocks form)
                   for field = (and (eq kind 'field) value)
                   if (and field (not (string-empty-p (omacs-form--field-name field))))
                   return (omacs-form--one-line
                           (cl-find-if-not
                            #'string-empty-p
                            (list (omacs-form--field-label field) caption title
                                  (if (length= (omacs-form--field-options field) 1)
                                      (omacs-form--option-label (car (omacs-form--field-options field)))
                                    "")
                                  (omacs-form--field-name field))))
                   else do (if (eq kind 'section)
                               (setq title value caption "")
                             (setq caption (if (memq kind '(text heading)) value "")))))
        "Form request")))

;;; Values and validation

(defconst omacs-form--digits '((?0 . ?9)))
(defconst omacs-form--word '((?0 . ?9) (?A . ?Z) (?a . ?z) ?_))
(defconst omacs-form--spaces
  '(9 10 11 12 13 32 #xa0 #x1680 (#x2000 . #x200a) #x2028 #x2029
    #x202f #x205f #x3000 #xfeff))

(defun omacs-form--pattern-class-regexp (chars negate)
  (let ((form (cons 'any chars)))
    (rx-to-string (if negate (list 'not form) form) t)))

(defun omacs-form--match-at (regexp string start)
  (and (string-match regexp string start) (= (match-beginning 0) start)))

(defun omacs-form--pattern-escape (pattern i in-class)
  "Read the escape starting at I in PATTERN, after the backslash.
Return (CHARACTERS NEGATE END); signal refusal for unsupported escapes."
  (let ((char (and (< i (length pattern)) (aref pattern i)))
        (end (1+ i))
        chars negate)
    (pcase char
      ((or ?d ?D ?w ?W ?s ?S)
       (setq negate (memq char '(?D ?W ?S)))
       (when (and in-class negate)
         (throw 'omacs-form--untranslatable nil))
       (setq chars (pcase (downcase char)
                     (?d omacs-form--digits) (?w omacs-form--word) (?s omacs-form--spaces))))
      ((or ?n ?r ?t ?f ?v)
       (setq chars (list (cdr (assq char '((?n . 10) (?r . 13) (?t . 9) (?f . 12) (?v . 11)))))))
      (?b
       (unless in-class
         (throw 'omacs-form--untranslatable nil))
       (setq chars '(8)))
      (?0
       (when (and (< end (length pattern)) (<= ?0 (aref pattern end) ?9))
         (throw 'omacs-form--untranslatable nil))
       (setq chars '(0)))
      ((or ?u ?x)
       (let* ((width (if (= char ?u) 4 2))
              (regexp "{\\([A-Fa-f0-9]+\\)}")
              (start end)
              code)
         (if (and (= char ?u) (omacs-form--match-at regexp pattern end))
             (setq code (string-to-number (match-string 1 pattern) 16)
                   end (match-end 0))
           (unless (omacs-form--match-at (format "[0-9A-Fa-f]\\{%d\\}" width) pattern start)
             (throw 'omacs-form--untranslatable nil))
           (setq code (string-to-number (match-string 0 pattern) 16)
                 end (match-end 0)))
         ;; JS can represent isolated UTF-16 surrogates; Emacs text cannot
         ;; reliably round-trip those through JSON.
         (when (or (> code #x10ffff) (<= #xd800 code #xdfff))
           (throw 'omacs-form--untranslatable nil))
         (setq chars (list code))))
      ((guard (and char
                   (or (memq char '(?^ ?$ ?\\ ?. ?* ?+ ?? ?\( ?\) ?\[ ?\] ?{ ?} ?| ?/))
                       (and in-class (memq char '(?! ?# ?% ?& ?, ?- ?: ?\; ?< ?= ?> ?@ ?` ?~))))))
       (setq chars (list char)))
      (_ (throw 'omacs-form--untranslatable nil)))
    (list chars negate end)))

(defun omacs-form--pattern-class-char (pattern i)
  (let ((char (aref pattern i)))
    (cond
     ((= char ?\\)
      (pcase-let ((`(,chars ,_ ,end) (omacs-form--pattern-escape pattern (1+ i) t)))
        (cons chars end)))
     ((or (memq char '(?\( ?\) ?\[ ?\] ?{ ?} ?/ ?- ?|))
          (and (< (1+ i) (length pattern))
               (= char (aref pattern (1+ i)))
               (memq char '(?& ?! ?# ?$ ?% ?* ?+ ?, ?. ?: ?\; ?< ?= ?> ?? ?@ ?^ ?` ?~))))
      (throw 'omacs-form--untranslatable nil))
     (t (cons (list char) (1+ i))))))

(defun omacs-form--pattern-class (pattern i)
  (let* ((len (length pattern))
         (negate (and (< i len) (= (aref pattern i) ?^)))
         chars)
    (when negate
      (cl-incf i))
    (while (and (< i len) (/= (aref pattern i) ?\]))
      (pcase-let ((`(,term . ,end) (omacs-form--pattern-class-char pattern i)))
        (setq i end)
        (if (and (< i len) (= (aref pattern i) ?-))
            (progn
              (unless (and (length= term 1) (integerp (car term)) (< (1+ i) len))
                (throw 'omacs-form--untranslatable nil))
              (pcase-let ((`(,last . ,next) (omacs-form--pattern-class-char pattern (1+ i))))
                (unless (and (length= last 1) (integerp (car last)) (<= (car term) (car last)))
                  (throw 'omacs-form--untranslatable nil))
                (push (cons (car term) (car last)) chars)
                (setq i next)))
          (setq chars (append term chars)))))
    (unless (and chars (< i len))
      (throw 'omacs-form--untranslatable nil))
    (cons (omacs-form--pattern-class-regexp chars negate) (1+ i))))

(defun omacs-form--pattern-repeat (pattern i)
  (unless (omacs-form--match-at "{\\([0-9]+\\)\\(,\\([0-9]*\\)\\)?}" pattern i)
    (throw 'omacs-form--untranslatable nil))
  (let* ((from (string-to-number (match-string 1 pattern)))
         (comma (match-string 2 pattern))
         (upper (match-string 3 pattern))
         (to (and upper (not (string-empty-p upper)) (string-to-number upper))))
    (unless (and (<= from 32767) (or (not to) (<= from to 32767)))
      (throw 'omacs-form--untranslatable nil))
    (list (concat "\\{" (number-to-string from)
                  (when comma ",") (when to (number-to-string to)) "\\}")
          (match-end 0)
          (if to (1+ (- to from)) (unless comma 1)))))

(defun omacs-form--literal-alternation-p (pieces start)
  "Return non-nil when PIECES back to START are distinct literal characters."
  (let (seen)
    (catch 'invalid
      (while (not (eq pieces start))
        (let ((piece (pop pieces)))
          (unless (and (length= piece 1) (not (member piece seen)))
            (throw 'invalid nil))
          (push piece seen))
        (unless (eq pieces start)
          (unless (equal (pop pieces) "\\|")
            (throw 'invalid nil))))
      t)))

(defun omacs-form--pattern (pattern)
  "Return a whole-value Emacs regexp for PATTERN, or nil if not faithful.
Only constructs with matching JavaScript v-mode and Emacs semantics are
translated.  Assertions other than anchors, set operations, backreferences
and Unicode property escapes need a JavaScript engine.  Untrusted compound
or branch combinations that can backtrack excessively are left unchecked."
  (catch 'omacs-form--untranslatable
    (let ((i 0) (len (length pattern)) (choices 1) unbounded groups repeatable pieces)
      (when (> len 512)
        (throw 'omacs-form--untranslatable nil))
      (while (< i len)
        (let ((char (aref pattern i)))
          (cl-incf i)
          (pcase char
            (?\\
             (pcase-let ((`(,chars ,negate ,end) (omacs-form--pattern-escape pattern i nil)))
               (setq i end repeatable t)
               (push (omacs-form--pattern-class-regexp chars negate) pieces)))
            (?\[
             (pcase-let ((`(,class . ,end) (omacs-form--pattern-class pattern i)))
               (push class pieces)
               (setq i end repeatable t)))
            (?\(
             (when (and (< i len) (= (aref pattern i) ??))
               (unless (and (< (1+ i) len) (= (aref pattern (1+ i)) ?:))
                 (throw 'omacs-form--untranslatable nil))
               (cl-incf i 2))
             (setq repeatable nil)
             (push "\\(?:" pieces)
             (push (cons pieces nil) groups))
            (?\)
             (unless groups
               (throw 'omacs-form--untranslatable nil))
             (pcase-let ((`(,start . ,complexity) (pop groups)))
               (setq repeatable (or (not complexity)
                                    (and (eq complexity 'alternation)
                                         (omacs-form--literal-alternation-p pieces start))))
               (when (and complexity groups)
                 (setcdr (car groups) 'compound)))
             (push "\\)" pieces))
            ((or ?* ?+ ?? ?{)
             (unless repeatable
               (throw 'omacs-form--untranslatable nil))
             (when groups
               (setcdr (car groups) 'compound))
             (let ((variants (when (= char ??) 2)))
               (if (= char ?{)
                   (pcase-let ((`(,interval ,end ,count) (omacs-form--pattern-repeat pattern (1- i))))
                     (push interval pieces)
                     (setq i end variants count))
                 (push (char-to-string char) pieces))
               (if variants
                   (cl-callf * choices variants)
                 (when unbounded
                   (throw 'omacs-form--untranslatable nil))
                 (setq unbounded t)))
             (when (and (< i len) (= (aref pattern i) ??))
               (push "?" pieces)
               (cl-incf i))
             (setq repeatable nil))
            ((or ?| ?^ ?$)
             (when (= char ?|)
               (cl-callf * choices 2)
               (when (and groups (not (cdar groups)))
                 (setcdr (car groups) 'alternation)))
             (push (pcase char (?| "\\|") (?^ "\\`") (?$ "\\'")) pieces)
             (setq repeatable nil))
            (?. (push (omacs-form--pattern-class-regexp '(10 13 #x2028 #x2029) t) pieces)
                (setq repeatable t))
            ((or ?\] ?}) (throw 'omacs-form--untranslatable nil))
            (_ (push (regexp-quote (char-to-string char)) pieces)
               (setq repeatable t))))
        ;; Even without nested repeats, overlapping runs or consecutive
        ;; ambiguous branches can multiply the number of states visited.
        (when (> choices 64)
          (throw 'omacs-form--untranslatable nil)))
      (unless groups
        (let ((regexp (concat "\\`\\(?:" (apply #'concat (nreverse pieces)) "\\)\\'")))
          (condition-case nil
              (progn (string-match-p regexp "") regexp)
            (invalid-regexp nil)))))))

(defun omacs-form--number (text)
  "Parse a nonempty, finite JavaScript number from TEXT or return nil."
  (let* ((text (omacs-form--trim text))
         (case-fold-search nil)
         (number
          (cond
           ((string-match-p "\\`[+-]?\\(?:[0-9]+\\(?:\\.[0-9]*\\)?\\|\\.[0-9]+\\)\\(?:[eE][+-]?[0-9]+\\)?\\'" text)
            (string-to-number text))
           ((string-match-p "\\`0[xX][0-9A-Fa-f]+\\'" text)
            (string-to-number (substring text 2) 16))
           ((string-match-p "\\`0[oO][0-7]+\\'" text)
            (string-to-number (substring text 2) 8))
           ((string-match-p "\\`0[bB][01]+\\'" text)
            (string-to-number (substring text 2) 2)))))
    (when number
      (when (and (integerp number) (> (abs number) (expt 2 53)))
        (setq number (float number)))
      (and (< (abs number) 1.0e+INF) number))))

(defun omacs-form--number-text (number)
  "Return the string representation of NUMBER used by JavaScript validation."
  (if (zerop number)
      "0"
    (let ((text (number-to-string number)))
      (if (not (string-match "\\`\\(-?\\)\\([0-9]+\\)\\(?:\\.\\([0-9]+\\)\\)?e\\([+-]?[0-9]+\\)\\'" text))
          (string-remove-suffix ".0" text)
        (let* ((sign (match-string 1 text))
               (whole (match-string 2 text))
               (fraction (string-trim-right (or (match-string 3 text) "") "0+"))
               (exponent (string-to-number (match-string 4 text)))
               (digits (concat whole fraction))
               (point (+ exponent (length whole))))
          (concat sign
                  (cond
                   ((or (< exponent -6) (>= exponent 21))
                    (format "%s%se%s%d" whole
                            (if (string-empty-p fraction) "" (concat "." fraction))
                            (if (< exponent 0) "" "+") exponent))
                   ((<= point 0) (concat "0." (make-string (- point) ?0) digits))
                   ((>= point (length digits)) (concat digits (make-string (- point (length digits)) ?0)))
                   (t (concat (substring digits 0 point) "." (substring digits point))))))))))

(defun omacs-form--ipv4-part (text)
  (let ((case-fold-search nil))
    (cond
     ((string-match-p "\\`0[xX][0-9a-fA-F]*\\'" text)
      (string-to-number (substring text 2) 16))
     ((string-match-p "\\`0[0-7]+\\'" text) (string-to-number text 8))
     ((string-match-p "\\`\\(?:0\\|[1-9][0-9]*\\)\\'" text) (string-to-number text)))))

(defun omacs-form--punycode-label-p (label)
  "Return non-nil when an ASCII IDNA LABEL decodes to usable characters."
  (condition-case nil
      (let* ((label (downcase label))
             (decoded (puny-decode-string label)))
        (and (not (equal decoded label))
             ;; An A-label must decode to one label.  UTS #46 disallows
             ;; compatibility characters such as U+2488 that fold to
             ;; punctuation containing a label separator.
             (not (string-search "." (ucs-normalize-NFKC-string decoded)))
             (not (cl-some (lambda (char)
                             (or (> char #x10ffff)
                                 (memq (get-char-code-property char 'general-category) '(Cc Cs Cn Co))
                                 (cl-find char ".#%/:<>?@[\\]^|")))
                           decoded))
             (equal (puny-encode-string decoded) label)))
    (error nil)))

(defun omacs-form--domain-p (host)
  (let* ((decoded (decode-coding-string (url-unhex-string host) 'utf-8))
         (parts (split-string (string-remove-suffix "." decoded) "\\."))
         (final (car (last parts))))
    (and (not (cl-some (lambda (char)
                         (or (<= char 32) (= char 127) (> char #x10ffff)
                             (cl-find char "#%/:<>?@[\\]^|")))
                       decoded))
         (cl-every (lambda (label)
                     (or (not (string-prefix-p "xn--" label t))
                         (omacs-form--punycode-label-p label)))
                   parts)
         (or (not (or (omacs-form--ipv4-part final) (string-match-p "\\`[0-9]+\\'" final)))
             (and (<= (length parts) 4)
                  (cl-every (lambda (part)
                              (let ((n (omacs-form--ipv4-part part)))
                                (and n (< n 256))))
                            (butlast parts))
                  (let ((n (omacs-form--ipv4-part final)))
                    (and n (< n (expt 256 (- 5 (length parts)))))))))))

(defun omacs-form--ipv6-p (host)
  (let ((halves (split-string host "::"))
        (groups 0))
    (and (<= (length halves) 2)
         (cl-every
          (lambda (part)
            (or (string-empty-p part)
                (let ((pieces (split-string part ":")))
                  (cl-loop for piece in pieces for tail on pieces
                           always
                           (cond
                            ((string-match-p "\\`[0-9a-fA-F]\\{1,4\\}\\'" piece)
                             (cl-incf groups))
                            ((and (not (cdr tail)) (eq part (car (last halves)))
                                  (string-match-p "\\`[0-9]\\{1,3\\}\\(?:\\.[0-9]\\{1,3\\}\\)\\{3\\}\\'" piece)
                                  (cl-every (lambda (octet)
                                              (and (or (length= octet 1)
                                                       (/= (aref octet 0) ?0))
                                                   (<= (string-to-number octet) 255)))
                                            (split-string piece "\\.")))
                             (cl-incf groups 2)))))))
          halves)
         (if (length= halves 2) (< groups 8) (= groups 8)))))

(defun omacs-form--authority-p (authority special file)
  (let* ((at (cl-position ?@ authority :from-end t))
         (address (if at (substring authority (1+ at)) authority))
         (ipv6 (string-prefix-p "[" address)))
    (and (not (and file at))
         (or (and file (string-match-p "\\`[A-Za-z][:|]\\'" address))
             (and (string-match (if ipv6
                                    "\\`\\[\\([^]]+\\)\\]\\(?::\\([0-9]*\\)\\)?\\'"
                                  "\\`\\([^:]*\\)\\(?::\\([0-9]*\\)\\)?\\'") address)
                  (let ((host (match-string 1 address))
                        (port (match-string 2 address)))
                    (and (or (not port)
                             (and (not file) (<= (string-to-number port) 65535)))
                         (cond
                          (ipv6 (omacs-form--ipv6-p host))
                          ((string-empty-p host) (and (or file (not special)) (not at) (not port)))
                          (special (omacs-form--domain-p host))
                          (t (not (cl-some (lambda (char)
                                             (cl-find char "\0\t\n\r #/:<>?@[\\]^|"))
                                           host)))))))))))

(defun omacs-form--url-p (text)
  ;; Check absolute URL syntax without opening the URL or doing DNS.  Special
  ;; schemes have an authority even without slashes; others may be opaque.
  (let ((url (replace-regexp-in-string "[\t\r\n]" ""
                                       (string-trim text "[\0-\x20]+" "[\0-\x20]+")))
        (case-fold-search nil))
    (when (string-match "\\`\\([A-Za-z][A-Za-z0-9+.-]*\\):\\(\\(?:.\\|\n\\)*\\)\\'" url)
      (let* ((scheme (downcase (match-string 1 url)))
             (rest (match-string 2 url))
             (file (equal scheme "file"))
             (special (member scheme '("http" "https" "ws" "wss" "ftp" "file"))))
        (when special
          (setq rest (replace-regexp-in-string "\\\\" "/" rest t t)))
        (cond
         ((and special (not file))
          (omacs-form--authority-p (car (split-string (string-trim-left rest "/+") "[/?#]")) t nil))
         ((string-prefix-p "//" rest)
          (omacs-form--authority-p (car (split-string (substring rest 2) "[/?#]")) special file))
         (t t))))))

(defun omacs-form--utf16-length (text)
  (cl-loop for char across text sum (if (> char #xffff) 2 1)))

(defun omacs-form--numeric-p (field)
  (member (omacs-form--field-type field) '("number" "range")))

(defun omacs-form--text-value (field text)
  (or (and (omacs-form--numeric-p field) (omacs-form--number text)) text))

(defun omacs-form--text-error (field value)
  (let* ((text (if (numberp value) (omacs-form--number-text value) value))
         (type (omacs-form--field-type field))
         (numeric (omacs-form--numeric-p field))
         (min (omacs-form--field-min field))
         (max (omacs-form--field-max field))
         (min-length (omacs-form--field-min-length field))
         (max-length (omacs-form--field-max-length field))
         (regexp (omacs-form--field-regexp field))
         (case-fold-search nil))
    (cond
     ((string-empty-p (omacs-form--trim text)) (and (omacs-form--field-required field) "Required"))
     ((and numeric (not (numberp value))) "Enter a number")
     ((and numeric min (< value min)) (format "Must be at least %s" (omacs-form--number-text min)))
     ((and numeric max (> value max)) (format "Must be at most %s" (omacs-form--number-text max)))
     ((and min-length (< (omacs-form--utf16-length text) min-length))
      (format "Needs at least %s characters" (omacs-form--number-text min-length)))
     ((and max-length (> (omacs-form--utf16-length text) max-length))
      (format "At most %s characters" (omacs-form--number-text max-length)))
     ((and (equal type "email")
           (not (string-match-p "\\`[^@]+@[^@]+\\'" text))) "Enter an email address")
     ((and (equal type "email") (string-match-p omacs-form--space text)) "Enter an email address")
     ((and (equal type "url") (not (omacs-form--url-p text))) "Enter a full URL")
     ((and regexp (not (string-match-p regexp text)))
      (format "Must match %s" (truncate-string-to-width (omacs-form--field-pattern field) 40 nil nil "…"))))))

;;; Form buffers

(cl-defstruct (omacs-form--control-view (:constructor omacs-form--control-view-create))
  field start focus entry picker options other-toggle other-entry)

(defvar-local omacs-form--model nil)
(defvar-local omacs-form--ask-p nil)
(defvar-local omacs-form--state nil)
(defvar-local omacs-form--on-submit nil)
(defvar-local omacs-form--on-cancel nil)
(defvar-local omacs-form--views nil)
(defvar-local omacs-form--widgets nil)
(defvar-local omacs-form--error nil)

(defvar-keymap omacs-form-mode-map
  :doc "Keymap for `omacs-form-mode'."
  :parent widget-keymap
  "C-c C-c" #'omacs-form-submit
  "C-c C-k" #'omacs-form-cancel)

(define-derived-mode omacs-form-mode fundamental-mode "omacs Form"
  "Answer an omp form or question dialog with native widgets."
  (setq-local omacs-buffer-kind 'form)
  (visual-line-mode 1))

(defun omacs-form--widget (type &rest args)
  (let ((widget (apply #'widget-create type args)))
    (push widget omacs-form--widgets)
    widget))

(defun omacs-form--button (label command)
  (omacs-form--widget 'push-button :tag label
                       :action (lambda (&rest _) (funcall command))))

(defun omacs-form--multiline-return (widget &optional _event)
  (when (eq omacs-form--state 'open)
    (when (<= (widget-field-start widget) (point) (widget-field-end widget))
      (newline))))

(defun omacs-form--password-p (field)
  (equal (omacs-form--field-type field) "password"))

(defun omacs-form--password-label (field)
  (if (string-empty-p (omacs-form--field-value field))
      "Set password: Not set"
    "Change password: Set"))

(defun omacs-form--set-password (field value)
  "Wipe FIELD's previous password before storing VALUE."
  (let ((previous (omacs-form--field-value field)))
    (unless (eq previous value)
      (unless (string-empty-p previous)
        (clear-string previous))
      (setf (omacs-form--field-value field) value))))

(defun omacs-form--read-password (widget &optional _event)
  "Read a password for WIDGET's field without storing it in the widget."
  (omacs-form--check-open)
  (let* ((buffer (current-buffer))
         (view (cl-find widget omacs-form--views :key #'omacs-form--control-view-focus))
         (field (omacs-form--control-view-field view))
         (secret (read-passwd "Password (empty clears it): ")))
    (if (and (buffer-live-p buffer)
             (with-current-buffer buffer (eq omacs-form--state 'open)))
        (with-current-buffer buffer
          (omacs-form--set-password field secret)
          (widget-value-set widget (omacs-form--password-label field)))
      (clear-string secret))))

(defun omacs-form--entry (value multiline placeholder &optional size notify)
  (let ((map (copy-keymap (if multiline widget-text-keymap widget-field-keymap))))
    (keymap-set map "C-c C-c" #'omacs-form-submit)
    (keymap-set map "C-c C-k" #'omacs-form-cancel)
    (when multiline
      (keymap-set map "RET" #'widget-field-activate))
    (apply #'omacs-form--widget (if multiline 'text 'editable-field)
           :format "%v" :keymap map :value value :size size
           :action (if multiline #'omacs-form--multiline-return #'widget-field-action)
           :help-echo (unless (string-empty-p placeholder) placeholder)
           (when notify (list :notify notify)))))

(defun omacs-form--toggle (view label checked &optional action)
  (let* ((multi (omacs-form--field-multi (omacs-form--control-view-field view)))
         (widget (omacs-form--widget 'toggle :tag label
                                      :button-prefix "" :button-suffix ""
                                      :format "%[%v  %t%]"
                                      :on (if multi "[X]" "(*)")
                                      :off (if multi "[ ]" "( )")
                                      :value (and checked t)
                                      :action (or action
                                                  (if multi #'widget-toggle-action
                                                    (lambda (active &optional _event)
                                                      (omacs-form--choose-radio view active)))))))
    (unless (omacs-form--control-view-focus view)
      (setf (omacs-form--control-view-focus view) widget))
    widget))

(defun omacs-form--choose-radio (view active)
  (when (eq omacs-form--state 'open)
    (dolist (widget (cons (omacs-form--control-view-other-toggle view)
                          (mapcar #'cdr (omacs-form--control-view-options view))))
      (when (and widget (not (eq widget active)) (widget-value widget))
        (widget-value-set widget nil)))
    (unless (widget-value active)
      (widget-value-set active t))))

(defun omacs-form--choose-other (view toggle event)
  (if (omacs-form--field-multi (omacs-form--control-view-field view))
      (widget-toggle-action toggle event)
    (omacs-form--choose-radio view toggle))
  (when (widget-value toggle)
    (goto-char (widget-field-start (omacs-form--control-view-other-entry view)))))

(defun omacs-form--render-other (view)
  (widget-insert "  ")
  (let ((toggle (omacs-form--toggle
                 view "Other:" nil (lambda (widget &optional event)
                                     (omacs-form--choose-other view widget event)))))
    (setf (omacs-form--control-view-other-toggle view) toggle)
    (widget-insert " [")
    (setf (omacs-form--control-view-other-entry view)
          (omacs-form--entry
           "" nil "Type a custom answer" 12
           (lambda (&rest _)
             ;; Typing in the field is itself a choice, just like using RET.
             (when (and (eq omacs-form--state 'open) (not (widget-value toggle)))
               (if (omacs-form--field-multi (omacs-form--control-view-field view))
                   (widget-value-set toggle t)
                 (omacs-form--choose-radio view toggle))))))
    (widget-insert "]\n")))

(defun omacs-form--option-label-for-display (option)
  (if (string-empty-p (omacs-form--option-label option))
      (if (string-empty-p (omacs-form--option-value option))
          "(empty value)"
        (omacs-form--option-value option))
    (omacs-form--option-label option)))

(defun omacs-form--disabled-option (option)
  (widget-insert
   (propertize (concat "       " (omacs-form--option-label-for-display option) " (disabled)\n")
               'face 'shadow)))

(defun omacs-form--initial-single (field)
  ;; The native dialog's last checked item wins, even when it is disabled.
  (let (selected)
    (dolist (option (omacs-form--field-options field))
      (when (omacs-form--option-checked option)
        (setq selected option)))
    selected))

(defun omacs-form--read-select (widget options)
  (when (eq omacs-form--state 'open)
    (let* ((choices (cl-loop for option in options for index from 1
                             unless (omacs-form--option-disabled option)
                             collect (cons (format "%d. %s" index (omacs-form--one-line
                                                                   (omacs-form--option-label-for-display option)))
                                           option)))
           (selected (completing-read "Choose option: " choices nil t nil nil
                                      (car (rassq (widget-get widget :selection) choices)))))
      (when (and (eq omacs-form--state 'open) (not (string-empty-p selected)))
        (let ((option (cdr (assoc selected choices))))
          (widget-put widget :selection option)
          (widget-value-set widget (omacs-form--one-line (omacs-form--option-label-for-display option))))))))

(defun omacs-form--render-select (view options selected)
  (if (cl-every #'omacs-form--option-disabled options)
      (widget-insert (propertize "No enabled options" 'face 'shadow))
    (let ((picker (omacs-form--widget
                   'push-button :value (if (and selected (not (omacs-form--option-disabled selected)))
                                           (omacs-form--one-line (omacs-form--option-label-for-display selected))
                                         "Choose…")
                   :selection selected
                   :action (lambda (widget &optional _event)
                             (omacs-form--read-select widget options)))))
      (setf (omacs-form--control-view-picker view) picker
            (omacs-form--control-view-focus view) picker)))
  (widget-insert "\n")
  (dolist (option options)
    (when (omacs-form--option-disabled option)
      (omacs-form--disabled-option option))))

(defun omacs-form--render-option (view option checked)
  (widget-insert "  ")
  (let* ((label (omacs-form--option-label-for-display option))
         (tag (if (omacs-form--option-recommended option)
                  (concat label " (recommended)")
                label))
         (toggle (omacs-form--toggle view tag checked)))
    (widget-insert "\n")
    (dolist (detail (list (omacs-form--option-description option)
                          (omacs-form--option-preview option)))
      (when (and detail (not (string-empty-p detail)))
        (widget-insert (propertize (concat "       " (string-replace "\n" "\n       " detail) "\n")
                                   'face 'shadow))))
    (push (cons option toggle) (omacs-form--control-view-options view))))

(defun omacs-form--render-options (view field)
  (let* ((options (omacs-form--field-options field))
         (multi (omacs-form--field-multi field))
         (selected (unless multi (omacs-form--initial-single field))))
    (if (and (equal (omacs-form--field-type field) "select") (not multi))
        (omacs-form--render-select view options selected)
      (dolist (option options)
        (if (omacs-form--option-disabled option)
            (omacs-form--disabled-option option)
          (omacs-form--render-option
           view option (if multi (omacs-form--option-checked option) (eq option selected)))))
      (setf (omacs-form--control-view-options view)
            (nreverse (omacs-form--control-view-options view)))
      (when (omacs-form--field-other field)
        (omacs-form--render-other view)))))

(defun omacs-form--render-field (field)
  (let* ((text (stringp (omacs-form--field-value field)))
         (label (omacs-form--field-label field))
         (name (omacs-form--field-name field))
         (view (omacs-form--control-view-create :field field :start (point-marker))))
    (when (and (string-empty-p label)
               (or (equal (omacs-form--field-type field) "select")
                   (cdr (omacs-form--field-options field))
                   (omacs-form--field-required field)))
      (setq label (capitalize (replace-regexp-in-string "[_-]+" " " name))))
    (unless (string-empty-p label)
      (widget-insert (omacs-form--styled label 'bold)))
    (when (omacs-form--field-required field)
      (widget-insert (propertize (if (bolp) "Required" " (required)") 'face 'shadow)))
    (unless (bolp)
      (widget-insert "\n"))
    (if text
        (let* ((placeholder (omacs-form--field-placeholder field))
               (multiline (omacs-form--field-rows field)))
          (unless (string-empty-p placeholder)
            (widget-insert (propertize (concat placeholder "\n") 'face 'shadow)))
          (when (and (omacs-form--field-pattern field) (not (omacs-form--field-regexp field)))
            (widget-insert (propertize "Pattern not checked locally\n" 'face 'shadow)))
          (if (omacs-form--password-p field)
              (setf (omacs-form--control-view-focus view)
                    (omacs-form--widget 'push-button :value (omacs-form--password-label field)
                                        :action #'omacs-form--read-password))
            (widget-insert (propertize "  > " 'face 'shadow))
            (let ((entry (omacs-form--entry (omacs-form--field-value field) multiline placeholder)))
              (setf (omacs-form--control-view-entry view) entry
                    (omacs-form--control-view-focus view) entry))))
      (omacs-form--render-options view field))
    (push view omacs-form--views)))

(defun omacs-form--render-block (block)
  (pcase block
    (`(field ,field) (omacs-form--render-field field))
    (`(section "") nil)
    (`(,(or 'heading 'section) ,text)
     (widget-insert (omacs-form--styled text 'bold) "\n"))
    (`(pre ,text)
     (widget-insert (omacs-form--styled text 'fixed-pitch) "\n"))
    (`(,(or 'text 'image) ,text) (widget-insert text "\n"))
    (`(list ,ordered ,items)
     (cl-loop for item in items for index from 1
              unless (string-empty-p item)
              do (widget-insert (if ordered (format "%d. " index) "- ") item "\n")))
    (`(table ,rows)
     (dolist (row rows)
       (widget-insert (string-join row " | ") "\n"))))
  (widget-insert "\n"))

(defun omacs-form--open (form name on-submit on-cancel &optional ask html)
  (let ((buffer (generate-new-buffer name)))
    (with-current-buffer buffer
      (omacs-form-mode)
      (setq omacs-form--model form
            omacs-form--ask-p ask
            omacs-form--on-submit on-submit
            omacs-form--on-cancel on-cancel
            omacs-form--state 'open)
      (if form
          (progn
            (widget-insert (propertize "TAB / backtab: Move   C-c C-c: Submit   C-c C-k: Cancel\n\n"
                                       'face 'shadow))
            (dolist (block (omacs-form--model-blocks form))
              (unless (equal block '(section ""))
                (omacs-form--render-block block)))
            (omacs-form--button "Submit" #'omacs-form-submit)
            (widget-insert "   "))
        (widget-insert "This form cannot be rendered. Its source is shown below.\n\n"
                       (omacs-form--mask-source-passwords html) "\n\n"))
      (omacs-form--button "Cancel" #'omacs-form-cancel)
      (widget-insert "\n")
      (setq omacs-form--views (nreverse omacs-form--views))
      (widget-setup)
      (add-hook 'kill-buffer-hook #'omacs-form--forget-passwords nil t)
      (goto-char (point-min))
      (when form
        (widget-forward 1))
      (set-buffer-modified-p nil))
    buffer))

(cl-defun omacs-form-open (html &key (name "*omacs form*") on-submit on-cancel)
  "Return a new buffer NAME showing HTML without displaying the buffer.
ON-SUBMIT receives a hash table of form data, ready for JSON
serialization.  It must consume password strings before returning;
they are wiped when the form closes.  ON-CANCEL is called on confirmed
cancellation.  A callback must return non-nil to close the form.
Unusable forms offer source and cancellation only."
  (omacs-form--open (omacs-form-parse html) name on-submit on-cancel nil html))

(defun omacs-form--ask-field (question)
  (let* ((header (gethash "header" question))
         (text (gethash "question" question))
         (multi (gethash "multi" question))
         (recommended (gethash "recommended" question)))
    (omacs-form--field-create
     :name (gethash "id" question)
     :type (if multi "checkbox" "radio")
     :label (if (and header (not (string-empty-p header)))
                (concat header ": " text)
              text)
     :multi multi :other t
     :options (cl-loop for option across (gethash "options" question) for index from 0
                       for label = (gethash "label" option)
                       collect (omacs-form--option-create
                                :value label :label label :recommended (eql index recommended)
                                :description (gethash "description" option)
                                :preview (gethash "preview" option))))))

(cl-defun omacs-form-open-ask (questions &key (name "*omacs questions*") on-submit on-cancel)
  "Return a new buffer NAME showing RPC QUESTIONS without displaying it.
ON-SUBMIT receives a vector of wire answers in question order.
ON-CANCEL is called without arguments on confirmed cancellation.
A callback must return non-nil to close the dialog."
  (let* ((fields (mapcar #'omacs-form--ask-field questions))
         (form (omacs-form--model-create :fields fields
                                         :blocks (mapcar (lambda (field) (list 'field field)) fields))))
    (omacs-form--open form name on-submit on-cancel t)))

(defun omacs-form--choice-array-p (field)
  (and (omacs-form--field-multi field) (cdr (omacs-form--field-options field))))

(defun omacs-form--option-availability (field value)
  (let (availability)
    (catch 'enabled
      (dolist (option (omacs-form--field-options field))
        (when (equal value (omacs-form--option-value option))
          (if (omacs-form--option-disabled option)
              (setq availability 'disabled)
            (throw 'enabled 'enabled))))
      availability)))

(defun omacs-form--selected-values (view)
  (cl-loop for (option . toggle) in (omacs-form--control-view-options view)
           when (widget-value toggle) collect (omacs-form--option-value option)))

(defun omacs-form--other-value (view)
  (when-let* ((toggle (omacs-form--control-view-other-toggle view))
              ((widget-value toggle))
              (text (omacs-form--trim (widget-value (omacs-form--control-view-other-entry view))))
              ((not (string-empty-p text))))
    text))

(defun omacs-form--read-answers ()
  (vconcat
   (cl-loop for view in omacs-form--views
            for id = (omacs-form--field-name (omacs-form--control-view-field view))
            for selected = (vconcat (delete-dups (omacs-form--selected-values view)))
            for custom = (omacs-form--other-value view)
            collect (append (list :id id :selectedOptions selected)
                            (when custom (list :customInput custom))))))

(defun omacs-form--choice-value (view)
  (let* ((field (omacs-form--control-view-field view))
         (picker (omacs-form--control-view-picker view))
         (selected (and picker (widget-get picker :selection)))
         (other (omacs-form--other-value view))
         (values (if picker
                     (and selected (not (omacs-form--option-disabled selected))
                          (list (omacs-form--option-value selected)))
                   (omacs-form--selected-values view))))
    (when other
      (setq values (append values (list other))))
    (if (omacs-form--choice-array-p field)
        (vconcat (delete-dups values))
      (car values))))

(defun omacs-form--choice-carried-p (field value)
  (or (null value)
      (and (eq (vectorp value) (and (omacs-form--choice-array-p field) t))
           (let ((entries (if (vectorp value) (append value nil) (list value)))
                 (other nil))
             (cl-every
              (lambda (entry)
                (pcase (omacs-form--option-availability field entry)
                  ('enabled t)
                  ('disabled nil)
                  (_ (when (and (omacs-form--field-other field) (not other))
                       (setq other t)))))
              entries)))))

(defun omacs-form--read-data ()
  "Return (DATA . PROBLEMS) from the current form's widgets.
Each problem is (VIEW . MESSAGE).  Field constraints take precedence
over errors with a shared name's answer shape."
  (let ((data (make-hash-table :test #'equal))
        (senders (make-hash-table :test #'equal))
        (carried (make-hash-table :test #'equal))
        problems)
    (dolist (pair (omacs-form--model-hidden omacs-form--model))
      (puthash (car pair) (cdr pair) data))
    (dolist (view omacs-form--views)
      (let* ((field (omacs-form--control-view-field view))
             (name (omacs-form--field-name field))
             (entry (omacs-form--control-view-entry view))
             (text (stringp (omacs-form--field-value field))))
        (unless (string-empty-p name)
          (when-let* ((value (if text
                                 (omacs-form--text-value field (if entry (widget-value entry)
                                                               (omacs-form--field-value field)))
                               (omacs-form--choice-value view))))
            (puthash name value data)
            (unless text
              (puthash name view senders))))))
    ;; Duplicate controls of one kind share the final value, not each
    ;; widget's own value.  The bridge treats choices that cannot carry it
    ;; as unanswered, and still applies their required constraint.
    (dolist (view omacs-form--views)
      (let* ((field (omacs-form--control-view-field view))
             (name (omacs-form--field-name field))
             (value (gethash name data)))
        (unless (string-empty-p name)
          (if (stringp (omacs-form--field-value field))
              (when-let* ((problem (omacs-form--text-error field value)))
                (push (cons view problem) problems))
            (let ((carries (omacs-form--choice-carried-p field value)))
              (when carries
                (puthash name t carried))
              (when (and (omacs-form--field-required field)
                         (or (not carries) (null value) (equal value [])))
                (push (cons view (if (omacs-form--choice-array-p field) "Select at least one" "Required"))
                      problems)))))))
    (dolist (view omacs-form--views)
      (let ((name (omacs-form--field-name (omacs-form--control-view-field view))))
        (when (and (eq view (gethash name senders)) (not (gethash name carried))
                   (not (assq view problems)))
          (push (cons view "Choose an enabled option or enter a different Other answer") problems))))
    (cons data (nreverse problems))))

(defun omacs-form--mark-error (view message)
  (let* ((other (omacs-form--control-view-other-toggle view))
         (widget (if (and other (widget-value other))
                     (omacs-form--control-view-other-entry view)
                   (omacs-form--control-view-focus view)))
         (position (or (when widget
                         (if (widget-get widget :field-overlay)
                             (widget-field-start widget)
                           (widget-get widget :from)))
                       (omacs-form--control-view-start view))))
    (goto-char position)
    (setq omacs-form--error (make-overlay (line-beginning-position) (line-end-position)))
    (overlay-put omacs-form--error 'after-string
                 (propertize (concat "  " message) 'face 'error))))

(defun omacs-form--forget-passwords (&optional update-controls)
  "Clear all passwords from the model, and refresh controls if UPDATE-CONTROLS."
  (dolist (view omacs-form--views)
    (let ((field (omacs-form--control-view-field view)))
      (when (omacs-form--password-p field)
        (omacs-form--set-password field "")
        (when update-controls
          (widget-value-set (omacs-form--control-view-focus view) (omacs-form--password-label field)))))))

(defun omacs-form--seal (state reason)
  (setq omacs-form--state state
        omacs-form--on-submit nil
        omacs-form--on-cancel nil)
  (when omacs-form--error
    (delete-overlay omacs-form--error))
  (let ((inhibit-read-only t)
        (inhibit-modification-hooks t))
    (save-restriction
      (widen)
      (omacs-form--forget-passwords t)
      (dolist (widget omacs-form--widgets)
        (widget-apply widget :deactivate))
      (save-excursion
        (goto-char (point-min))
        (insert (propertize (substring-no-properties reason) 'face 'bold) "\n\n"))))
  (setq buffer-read-only t)
  (set-buffer-modified-p nil))

(defun omacs-form--check-open ()
  (unless (eq omacs-form--state 'open)
    (user-error "This form is no longer pending")))

(defun omacs-form--close (state notice)
  "Seal the form as STATE with NOTICE, then close its buffer.
The seal comes first, so that a form whose buffer something keeps alive
cannot answer twice."
  (omacs-form--seal state notice)
  (omacs-close-auxiliary (current-buffer))
  (message "%s" notice))

(defun omacs-form-submit ()
  "Validate this form, submit its answer once, and close it."
  (interactive)
  (omacs-form--check-open)
  (unless omacs-form--model
    (user-error "This form cannot be rendered; you can cancel it"))
  (when omacs-form--error
    (delete-overlay omacs-form--error)
    (setq omacs-form--error nil))
  (pcase-let ((`(,data . ,problems) (if omacs-form--ask-p
                                      (list (omacs-form--read-answers))
                                    (omacs-form--read-data))))
    (if-let* ((problem (car problems)))
        (progn
          (omacs-form--mark-error (car problem) (cdr problem))
          (user-error "%s" (cdr problem)))
      (when (and omacs-form--on-submit (funcall omacs-form--on-submit data)
                 (eq omacs-form--state 'open))
        (omacs-form--close 'submitted (if omacs-form--ask-p "Answers submitted" "Form submitted"))))))

(defun omacs-form-cancel ()
  "Ask for confirmation, then cancel this form or question dialog and close it."
  (interactive)
  (omacs-form--check-open)
  (when (yes-or-no-p (if omacs-form--ask-p "Cancel this question dialog? "
                       "Cancel this form and abort the agent's run? "))
    (omacs-form--check-open)
    (when (and omacs-form--on-cancel (funcall omacs-form--on-cancel)
               (eq omacs-form--state 'open))
      (omacs-form--close 'cancelled (if omacs-form--ask-p "Question dialog cancelled" "Form cancelled")))))

(defun omacs-form-expire (buffer reason)
  "Make a pending form BUFFER read-only and show REASON at the top.
Neither a submit nor a cancel callback is called."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when (eq omacs-form--state 'open)
        (omacs-form--seal 'expired reason)))))

(provide 'omacs-form)
;;; omacs-form.el ends here
