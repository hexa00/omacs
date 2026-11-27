;;; omacs-review-windows-test.el --- Review on a graphical frame  -*- lexical-binding: t; -*-
;; Copyright (C) 2026  Antoine Tremblay
;; SPDX-License-Identifier: GPL-3.0-or-later

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.
;;
;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.
;;
;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Exercise the read-only diff keymaps, code-window policy, and Ediff.

;;; Code:

(require 'ediff)
(require 'omacs-review-test)

(ert-deftest omacs-window-review-keys-and-remaps ()
  (omacs-review-test--with-mutations session
    (delete-other-windows)
    (omacs-test-write-bytes (expand-file-name "a.txt") "original A\n")
    (omacs-test-write-bytes (expand-file-name "b.txt") "original B\n")
    (omacs-files-test--prompt session)
    (let ((buffer (omacs-review-test--wait (omacs-review-session session)))
          (file (expand-file-name "renamed.txt"))
          (kill-ring nil))
      (should (eq (window-buffer) buffer))
      (should buffer-read-only)
      (dolist (binding '(("n" . diff-hunk-next) ("p" . diff-hunk-prev)
                         ("N" . diff-file-next) ("P" . diff-file-prev)
                         ("TAB" . diff-hunk-next) ("w" . diff-kill-ring-save) ("q" . quit-window)
                         ("RET" . omacs-review-visit) ("o" . omacs-review-visit)
                         ("C-c C-c" . omacs-review-visit) ("u" . omacs-review-revert-hunk)
                         ("M" . omacs-review-mark-reviewed)))
        (should (eq (key-binding (kbd (car binding))) (cdr binding))))
      (dolist (key (append '("C-c C-a" "A" "C-c C-e" "R" "C-c C-r" "v" "C-x v v" "C-x 4 A")
                           (when (fboundp 'diff-revert-and-kill-hunk) '("C-c RET a"))))
        (let* ((command (key-binding (kbd key)))
               (error (should-error (call-interactively command) :type 'user-error)))
          (should (string-match-p "Disabled in omacs review" (error-message-string error)))))
      (goto-char (point-min))
      (execute-kbd-macro (kbd "TAB"))
      (should (looking-at-p "@@"))
      (execute-kbd-macro (kbd "n"))
      (should (looking-at-p "@@"))
      (execute-kbd-macro (kbd "p"))
      (should (looking-at-p "@@"))
      (omacs-review-test--position "+bee-again")
      (execute-kbd-macro (kbd "w"))
      (should (string-match-p "bee-again" (current-kill 0)))
      (execute-kbd-macro (kbd "M"))
      (should (equal (omacs-ledger-entry-reviewed-hash (omacs-ledger-entry (omacs-ledger session) file))
                     (secure-hash 'sha256 "bee-again\n")))
      (let ((keys (if (fboundp 'diff-revert-and-kill-hunk) '("u" "@" "C-c M-u") '("u"))))
        (dolist (key keys)
          (should (eq (key-binding (kbd key)) 'omacs-review-revert-hunk))
          (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t)))
            (execute-kbd-macro (kbd key)))
          (should (equal (omacs-review-test--disk file) "original B\n"))
          (when (cdr (member key keys))
            (omacs-test-write-bytes file "bee-again\n"))))
      (execute-kbd-macro (kbd "q"))
      (should-not (get-buffer-window buffer)))))

(ert-deftest omacs-window-review-source-keys-leave-conversation-windows-alone ()
  (omacs-review-test--with-mutations session
    (delete-other-windows)
    (omacs-test-write-bytes (expand-file-name "a.txt") "original A\n")
    (omacs-test-write-bytes (expand-file-name "b.txt") "Context one\nContext two\nvalue = original\n")
    (omacs-files-test--prompt session)
    (let* ((file (expand-file-name "renamed.txt"))
           (code (selected-window))
           (pair (omacs-show-conversation session 'left))
           (transcript (window-buffer (car pair)))
           (composer (window-buffer (cdr pair)))
           buffer)
      (omacs-test-write-bytes file "Context one\nContext two\nvalue = bee-again\n")
      (select-window (cdr pair))
      (setq buffer (omacs-review-test--wait (omacs-review-session session)))
      (should (with-current-buffer buffer (string-match-p "Edited since" (buffer-string))))
      (should (eq (window-buffer code) buffer))
      (should (eq (selected-window) code))
      (goto-char (point-min))
      (dotimes (_ 2) (call-interactively (key-binding (kbd "n"))))
      (should (omacs-test-wait-until
               (lambda ()
                 (cl-some (lambda (overlay) (eq (overlay-get overlay 'face) 'diff-refine-added))
                          (overlays-in (point-min) (point-max))))))
      (dolist (key '("RET" "o" "C-c C-c"))
        (switch-to-buffer buffer)
        (omacs-review-test--position "+value = bee-again")
        (execute-kbd-macro (kbd key))
        (should (eq (selected-window) code))
        (omacs-window-test--at-file code file 3)
        (should (eq (window-buffer (car pair)) transcript))
        (should (eq (window-buffer (cdr pair)) composer)))
      (switch-to-buffer buffer)
      (omacs-review-test--position "-original A")
      (execute-kbd-macro (kbd "RET"))
      (let ((deleted (window-buffer code)))
        (unwind-protect
            (with-current-buffer deleted
              (should buffer-read-only)
              (should (string-match-p "TWO" (buffer-string))))
          (kill-buffer deleted)))
      (should (eq (window-buffer (car pair)) transcript))
      (should (eq (window-buffer (cdr pair)) composer)))))

(ert-deftest omacs-window-review-ediff-compares-baseline-conflict-and-disk ()
  (save-window-excursion
    (delete-other-windows)
    (omacs-files-test--with-replay
        (session omacs-review-test--edit-fixture omacs-review-test--approval-prefix)
      (let* ((file (expand-file-name "valid-rpc-ui.txt"))
             (ediff-window-setup-function #'ediff-setup-windows-plain)
             (ediff-grab-mouse nil)
             (ediff-keep-variants t)
             visitor)
        (omacs-test-write-bytes file "alpha\n")
        (setq visitor (find-file-noselect file))
        (with-current-buffer visitor
          (goto-char (point-max))
          (insert "unsaved\n"))
        (omacs-review-test--prompt-with-approval session)
        (let* ((entry (omacs-ledger-entry (omacs-ledger session) file))
               (control (omacs-review-ediff session entry)))
          (unwind-protect
              (with-current-buffer control
                (should (equal (with-current-buffer ediff-buffer-A (buffer-string)) "alpha\n"))
                (should (equal (with-current-buffer ediff-buffer-B (buffer-string)) "beta\n")))
            (with-current-buffer control
              (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t)))
                (ediff-quit nil)))))
        (let ((control (with-current-buffer visitor
                         (let ((omacs-buffer-session session)) (omacs-resolve-conflict))))
              snapshot)
          (unwind-protect
              (with-current-buffer control
                (setq snapshot ediff-buffer-B)
                (should (eq ediff-buffer-A visitor))
                (should (equal (with-current-buffer ediff-buffer-A (buffer-string)) "alpha\nunsaved\n"))
                (should (equal (with-current-buffer ediff-buffer-B (buffer-string)) "beta\n")))
            (with-current-buffer control
              (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t)))
                (ediff-quit nil))))
          (should-not (buffer-live-p snapshot))
          (should (buffer-modified-p visitor))
          (should (equal (omacs-review-test--disk file) "beta\n")))))))

(provide 'omacs-review-windows-test)
;;; omacs-review-windows-test.el ends here
