;;; omacs-markdown-test.el --- Markdown renderer tests  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Antoine Tremblay
;; SPDX-License-Identifier: GPL-3.0-or-later

;; This file is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.
;; This file is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.
;; You should have received a copy of the GNU General Public License
;; along with this file.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Exercise line decoration on transcript text, including actual native mode
;; fontification through its scheduled idle timer.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'omacs-markdown)
(require 'timer)

(defvar python-mode-hook)

(defun omacs-markdown-test--find (text)
  (save-excursion
    (goto-char (point-min))
    (search-forward text)
    (match-beginning 0)))

(defun omacs-markdown-test--face (text face)
  (let ((value (get-text-property (omacs-markdown-test--find text) 'face)))
    (or (eq face value) (and (listp value) (memq face value)))))

(defun omacs-markdown-test--append (state text)
  (goto-char (point-max))
  (let ((beg (point)) (inhibit-read-only t))
    (insert text)
    (omacs-markdown-decorate beg (point) state)))

(defun omacs-markdown-test--idle ()
  ;; Batch Emacs doesn't wait for interactive idle.  Dispatch the actual
  ;; pending timers using the same entry point the event loop uses.
  (dolist (timer (copy-sequence timer-idle-list))
    (timer-event-handler timer)))

(ert-deftest omacs-markdown-test-line-and-inline-faces ()
  (with-temp-buffer
    (let ((text (concat "# Heading **strong**\n"
                        "- dash\n  + plus\n* star\n2. ordered\n"
                        "> Quoted *slant*\n"
                        "Use `literal **not bold**`, ``a ` b``, _em_, __stronger__, and no_mid_word.\n"
                        "\\*escaped* then *final*")))
      (omacs-markdown-insert text)
      (should (equal text (buffer-substring-no-properties (point-min) (point-max))))
      (dolist (part '(("# Heading" . font-lock-function-name-face)
                      ("**strong**" . bold)
                      ("- dash" . font-lock-keyword-face)
                      ("+ plus" . font-lock-keyword-face)
                      ("* star" . font-lock-keyword-face)
                      ("2. ordered" . font-lock-keyword-face)
                      ("> Quoted" . font-lock-comment-face)
                      ("*slant*" . italic)
                      ("`literal" . font-lock-constant-face)
                      ("**not bold**" . font-lock-constant-face)
                      ("``a ` b``" . font-lock-constant-face)
                      ("_em_" . italic)
                      ("__stronger__" . bold)
                      ("*final*" . italic)))
        (should (omacs-markdown-test--face (car part) (cdr part))))
      (should-not (omacs-markdown-test--face "**not bold**" 'bold))
      (should-not (omacs-markdown-test--face "_mid_word" 'italic))
      (should-not (omacs-markdown-test--face "*escaped*" 'italic)))))

(ert-deftest omacs-markdown-test-only-block-rules-on-long-lines ()
  (with-temp-buffer
    (let* ((markup "**small** *ink* `code` https://example.org")
           (exact (concat markup (make-string (- 2000 (length markup)) ?a)))
           (long (concat "# **large** *slant* `literal` https://example.net " (make-string 2000 ?b))))
      (omacs-markdown-insert (concat exact "\n" long))
      (should (omacs-markdown-test--face "**small**" 'bold))
      (should (omacs-markdown-test--face "# **large**" 'font-lock-function-name-face))
      (should-not (omacs-markdown-test--face "**large**" 'bold))
      (should-not (omacs-markdown-test--face "*slant*" 'italic))
      (should-not (omacs-markdown-test--face "`literal`" 'font-lock-constant-face))
      (should-not (button-at (omacs-markdown-test--find "https://example.net"))))))

(ert-deftest omacs-markdown-test-references-and-fixed-safe-link-actions ()
  (let* ((root (make-temp-file "omacs-md-" t))
         (project (expand-file-name "project" root))
         (outside (expand-file-name "outside.el" root))
         (file (expand-file-name "src/file.el" project))
         (spaced (expand-file-name "has spaces.el" project))
         (text (concat "`src/file.el:19` and `has spaces.el:3` plus [see](src/file.el:9)\n"
                       (format "[`review finding`](src/file.el#L7) [absolute](%s#L11)\n" file)
                       "src/file.el#L13\n[outside](../outside.el#L1) [symlink](escape.el#L5)\n"
                       "missing.el:2 ../outside.el:1 escape.el:5 src/file.el:0\n"
                       "(https://example.org/Paren_(ok)). [label](https://example.net/q#L19 \"title\")\n"
                       "<https://example.com> [unsafe](javascript:alert(1)) [local](src/file.el)")))
    (unwind-protect
        (progn
          (make-directory (file-name-directory file) t)
          (dolist (path (list file outside spaced))
            (write-region "" nil path))
          (make-symbolic-link outside (expand-file-name "escape.el" project))
          (with-temp-buffer
            (omacs-markdown-insert text project)
            (should (equal text (buffer-substring-no-properties (point-min) (point-max))))
            (let (visited)
              (cl-letf (((symbol-function 'omacs-files-visit)
                         (lambda (path &optional line) (setq visited (list path line)))))
                (dolist (example `(("src/file.el:19" ,file 19)
                                   ("has spaces.el:3" ,spaced 3)
                                   ("[see]" ,file 9)
                                   ("[`review finding`]" ,file 7)
                                   ("[absolute]" ,file 11)
                                   ("src/file.el#L13" ,file 13)
                                   ("[local]" ,file nil)))
                  (let* ((pos (omacs-markdown-test--find (car example)))
                         (button (button-at pos)))
                    (should button)
                    (should (equal (get-text-property pos 'omacs-file) (cadr example)))
                    (should (equal (get-text-property pos 'omacs-line) (caddr example)))
                    (button-activate button)
                    (should (equal visited (cdr example)))))))
            (dolist (nonlink '("missing.el:2" "../outside.el:1" "escape.el:5"
                                "[outside]" "[symlink]"
                                "src/file.el:0" "[unsafe]" "javascript:alert(1)"))
              (should-not (button-at (omacs-markdown-test--find nonlink))))
            (let* (opened
                   (browse-url-browser-function (lambda (url &rest _) (setq opened url))))
              (dolist (example '(("https://example.org" . "https://example.org/Paren_(ok)")
                                 ("[label]" . "https://example.net/q#L19")
                                 ("https://example.com" . "https://example.com")))
                (let ((button (button-at (omacs-markdown-test--find (car example)))))
                  (should button)
                  (button-activate button)
                  (should (equal opened (cdr example))))))))
      (delete-directory root t))))

(ert-deftest omacs-markdown-test-line-range-references ()
  (let* ((project (make-temp-file "omacs-md-" t))
         (file (expand-file-name "src/file.el" project)))
    (unwind-protect
        (progn
          (make-directory (file-name-directory file) t)
          (write-region "" nil file)
          (dolist (example '(("" "[a](src/file.el#L7-L9)" "" 7)
                             ("" "[b](src/file.el#L7-9)" "" 7)
                             ("" "[c](src/file.el:7-9)" "" 7)
                             ("" "[`d`](src/file.el#L7-L9)" "" 7)
                             ("see " "src/file.el:7-9" "." 7)
                             ("" "src/file.el#L7-L9" "" 7)
                             ("" "src/file.el#L7-9" "" 7)
                             ("`" "src/file.el:7-9" "`" 7)
                             ("`" "src/file.el#L7-L9" "`" 7)
                             ("`" "src/file.el#L7-9" "`" 7)
                             ("" "src/file.el:7-3" "" 7)
                             ("" "src/file.el:12" ":5: message" 12)
                             ("" "src/file.el:0-3" "" nil)
                             ("" "missing.el:7-9" "" nil)
                             ("" "[zero](src/file.el#L0-L3)" "" nil)))
            (pcase-let ((`(,prefix ,reference ,suffix ,line) example))
              (with-temp-buffer
                (let ((text (concat prefix reference suffix))
                      (start (+ (point-min) (length prefix)))
                      visited)
                  (omacs-markdown-insert text project)
                  (should (equal text (buffer-substring-no-properties (point-min) (point-max))))
                  (let ((button (button-at start)))
                    (if line
                        (progn
                          (should button)
                          (should (= (button-start button) start))
                          (should (= (button-end button) (+ start (length reference))))
                          (should (equal (button-get button 'omacs-line) line))
                          (cl-letf (((symbol-function 'omacs-files-visit)
                                     (lambda (path &optional line) (setq visited (list path line)))))
                            (button-activate button))
                          (should (equal visited (list file line))))
                      (should-not button)
                      (should-not (next-button start)))))))))
      (delete-directory project t))))

(ert-deftest omacs-markdown-test-fence-across-decorated-lines ()
  (with-temp-buffer
    (special-mode)
    (let ((state (omacs-markdown-make-state))
          (text "## before\n  ~~~~unusable-mode\n**inside**\n~~~\n````\n~~~~ stray text\n   ~~~~~\n**after**"))
      (dolist (line (split-string text "\n"))
        (omacs-markdown-test--append state (concat line (unless (equal line "**after**") "\n"))))
      (should (equal text (buffer-substring-no-properties (point-min) (point-max))))
      (should (omacs-markdown-test--face "~~~~unusable-mode" 'font-lock-comment-delimiter-face))
      (should (omacs-markdown-test--face "**inside**" 'font-lock-string-face))
      (should (omacs-markdown-test--face "~~~\n" 'font-lock-string-face))
      (should (omacs-markdown-test--face "````" 'font-lock-string-face))
      (should (omacs-markdown-test--face "~~~~ stray" 'font-lock-string-face))
      (should (omacs-markdown-test--face "~~~~~" 'font-lock-comment-delimiter-face))
      (should-not (omacs-markdown-test--face "**inside**" 'bold))
      (should (omacs-markdown-test--face "**after**" 'bold))
      (should-not (omacs-markdown-code-block-at (omacs-markdown-test--find "**after**")))
      (let* ((on-content (omacs-markdown-test--find "**inside**"))
             (on-closer (omacs-markdown-test--find "~~~~~"))
             (on-opener (omacs-markdown-test--find "~~~~unusable-mode"))
             (bounds (omacs-markdown-code-block-at on-content)))
        (should (equal bounds (omacs-markdown-code-block-at on-opener)))
        (should (equal bounds (omacs-markdown-code-block-at on-closer)))
        (pcase-let ((`(,beg ,end ,language) bounds))
          (should (= beg on-content))
          (should (equal language "unusable-mode"))
          (should (equal "**inside**\n~~~\n````\n~~~~ stray text\n"
                         (buffer-substring-no-properties beg end))))))))

(ert-deftest omacs-markdown-test-code-block-faces-arrive-at-idle ()
  (with-temp-buffer
    (special-mode)
    (let ((timer-idle-list nil)
          (state (omacs-markdown-make-state))
          (python-mode-hook (list (lambda () (ert-fail "Scratch ran python-mode-hook")))))
      (omacs-markdown-test--append state "```python info\n")
      (omacs-markdown-test--append state "def example():\n    return 17\n")
      (should (omacs-markdown-test--face "def example" 'font-lock-string-face))
      (should-not (omacs-markdown-test--face "def example" 'font-lock-keyword-face))
      (let ((block (omacs-markdown-code-block-at (point-min))))
        (should (= (nth 1 block) (point-max)))
        (should (equal (nth 2 block) "python")))
      (omacs-markdown-test--append state "```\nNew text outside the fence.\n")
      (should-not (omacs-markdown-test--face "def example" 'font-lock-keyword-face))
      (omacs-markdown-test--idle)
      (should (omacs-markdown-test--face "def example" 'font-lock-keyword-face))
      (should (omacs-markdown-test--face "example():" 'font-lock-function-name-face))
      (should-not (omacs-markdown-test--face "New text" 'font-lock-string-face)))))

(ert-deftest omacs-markdown-test-missing-grammar-leaves-code-plain ()
  (with-temp-buffer
    (let ((timer-idle-list nil)
          (treesit-auto-install-grammar 'ask)
          attempted-install)
      (cl-letf (((symbol-function 'treesit-language-available-p)
                 (lambda (_ &optional detail) (and detail '(nil not-found "missing"))))
                ((symbol-function 'treesit-install-language-grammar)
                 (lambda (&rest _) (setq attempted-install t)))
                ((symbol-function 'y-or-n-p)
                 (lambda (&rest _) (setq attempted-install t) nil)))
        (omacs-markdown-insert "```tsx\nconst element = <div/>;\n```\n")
        (omacs-markdown-test--idle))
      (should-not attempted-install)
      (should (omacs-markdown-test--face "const element" 'font-lock-string-face))
      (should-not (omacs-markdown-test--face "const element" 'font-lock-keyword-face)))))

(ert-deftest omacs-markdown-test-code-fontification-limit-and-dead-buffer ()
  (let ((timer-idle-list nil))
    (with-temp-buffer
      (omacs-markdown-insert "```elisp\n(defun dead ())\n```\n"))
    (with-temp-buffer
      (let ((omacs-fontify-code-max-lines 1))
        (omacs-markdown-insert "```elisp\n(defun too-long ())\n;; second line\n```\n"))
      (omacs-markdown-test--idle)
      (should (omacs-markdown-test--face "defun too-long" 'font-lock-string-face))
      (should-not (omacs-markdown-test--face "defun too-long" 'font-lock-keyword-face)))))

(ert-deftest omacs-markdown-test-fontification-skips-changed-source ()
  (with-temp-buffer
    (let ((timer-idle-list nil))
      (omacs-markdown-insert "```elisp\n(defun before ())\n```\n")
      (let ((pos (omacs-markdown-test--find "before")))
        ;; Even replacement that preserves properties can invalidate the work.
        (subst-char-in-region pos (1+ pos) ?b ?a))
      (omacs-markdown-test--idle)
      (should (omacs-markdown-test--face "defun aefore" 'font-lock-string-face))
      (should-not (omacs-markdown-test--face "defun aefore" 'font-lock-keyword-face)))))

(defun omacs-markdown-test--rendered-line (line)
  (save-excursion
    (goto-char (omacs-markdown-test--find line))
    (let ((end (line-end-position))
          parts)
      (while (< (point) end)
        (push (or (get-text-property (point) 'display) (char-to-string (char-after))) parts)
        (forward-char))
      (apply #'concat (nreverse parts)))))

(ert-deftest omacs-markdown-test-tables-align-retrospectively-without-changing-source ()
  (with-temp-buffer
    (let* ((state (omacs-markdown-make-state))
           (header "| Item | Count |")
           (separator "| :---- | ---: |")
           (row "| Cheese | 1 |")
           (wider "| `fish|chips` | 20 |")
           (pipe-prose "Some prose | more prose")
           (lines (list pipe-prose "" header separator row wider "" "Prose | is still prose")))
      (dolist (line lines)
        (omacs-markdown-test--append state (concat line "\n")))
      (should (equal (mapconcat (lambda (line) (concat line "\n")) lines "")
                     (buffer-substring-no-properties (point-min) (point-max))))
      (should (equal pipe-prose (omacs-markdown-test--rendered-line pipe-prose)))
      (should (equal (omacs-markdown-test--rendered-line header) "| Item         | Count |"))
      (should (equal (omacs-markdown-test--rendered-line separator) "| :----        | ---:  |"))
      (should (equal (omacs-markdown-test--rendered-line row) "| Cheese       | 1     |"))
      (should (equal (omacs-markdown-test--rendered-line wider) "| `fish|chips` | 20    |")))))

(ert-deftest omacs-markdown-test-explicit-links-expose-only-the-real-web-destination ()
  (with-temp-buffer
    (omacs-markdown-insert
     (concat "[https://display.example](https://target.example) "
             "[mail](mailto:user@example.org) ftp://example.org "
             "[ftp](ftp://download.example) mailto:other@example.org"))
    (dolist (nonlink '("https://display.example" "[mail]" "mailto:user@example.org"
                       "ftp://example.org" "[ftp]" "mailto:other@example.org"))
      (should-not (button-at (omacs-markdown-test--find nonlink))))
    (let (opened)
      (let ((browse-url-browser-function (lambda (url &rest _) (setq opened url))))
        (button-activate (button-at (omacs-markdown-test--find "https://target.example"))))
      (should (equal opened "https://target.example")))))

(ert-deftest omacs-markdown-test-large-table-row-does-not-pad-neighbors ()
  (with-temp-buffer
    (let* ((state (omacs-markdown-make-state))
           (header "| Item | Name |")
           (separator "| ---- | ---- |")
           (small "| x | y |")
           (big (concat "| " (make-string 5000 ?x) " | z |")))
      (dolist (line (list header separator small))
        (omacs-markdown-test--append state (concat line "\n")))
      (let ((formatted (omacs-markdown-test--rendered-line small)))
        (omacs-markdown-test--append state (concat big "\n"))
        (should (equal formatted (omacs-markdown-test--rendered-line small)))
        (should-not (omacs-markdown-test--face big 'fixed-pitch))))))

(ert-deftest omacs-markdown-test-fence-fontification-has-no-diff-or-validator-side-effects ()
  (require 'diff-mode)
  (require 'rng-nxml)
  (with-temp-buffer
    (let ((call (symbol-function 'call-process))
          (diff-refine 'font-lock)
          (diff-font-lock-syntax t)
          (rng-nxml-auto-validate-flag t)
          diffed validated)
      (cl-letf (((symbol-function 'call-process)
                 (lambda (program &rest args)
                   (if (equal (file-name-nondirectory program) "diff")
                       (progn (setq diffed t) 1)
                     (apply call program args))))
                ((symbol-function 'rng-validate-mode)
                 (lambda (enable &rest _) (when (equal enable 1) (setq validated t)))))
        (omacs-markdown-insert
         "```diff\n--- a/file\n+++ b/file\n@@ -1 +1 @@\n-old\n+new\n```\n")
        (omacs-markdown-test--idle)
        (omacs-markdown-insert "```xml\n<project name=\"native\"/>\n```\n")
        (omacs-markdown-test--idle))
      (should-not diffed)
      (should-not validated)
      (should (omacs-markdown-test--face "+new" 'diff-indicator-added)))))

(provide 'omacs-markdown-test)
;;; omacs-markdown-test.el ends here
