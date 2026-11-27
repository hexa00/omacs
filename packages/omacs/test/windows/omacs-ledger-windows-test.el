;;; omacs-ledger-windows-test.el --- Visiting buffers on a real frame  -*- lexical-binding: t; -*-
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

;; Use the recorded tool turns on a graphical frame, running test/windows/run.

;;; Code:

(require 'omacs-files-test)

(defconst omacs-window-ledger-test--approval "host-ui-edit-valid-rpc-ui.jsonl")
(defconst omacs-window-ledger-test--approval-prefix "/tmp/omacs-probe/host-ui/work/")

(defun omacs-window-ledger-test--approve ()
  "Approve the first recorded edit using the request's real id."
  (omacs-session-add-frame-handler
   "extension_ui_request"
   (lambda (session frame)
     (when (equal (omacs-get frame "method") "select")
       (omacs-session-send session (list :type "extension_ui_response"
                                         :id (omacs-get frame "id")
                                         :value (omacs-get frame "options" 0)))))))

(defun omacs-window-ledger-test--line (line &optional column)
  "Return the position of LINE and optional COLUMN in the current buffer."
  (save-excursion
    (goto-char (point-min))
    (forward-line (1- line))
    (move-to-column (or column 0))
    (point)))

(ert-deftest omacs-window-ledger-keeps-two-window-positions-and-undo ()
  (omacs-files-test--with-replay
      (session omacs-window-ledger-test--approval omacs-window-ledger-test--approval-prefix)
    (save-window-excursion
      (delete-other-windows)
      (let* ((file (expand-file-name "valid-rpc-ui.txt"))
             (tail (mapconcat (lambda (n) (format "untouched line %d\n" n))
                              (number-sequence 1 180)))
             (left (selected-window))
             (right (split-window-right))
             (omacs-session--frame-handlers (copy-hash-table omacs-session--frame-handlers))
             buffer)
        ;; Extend the unchanged part so both views can independently scroll.
        (omacs-session-add-frame-handler
         "tool_execution_start"
         (lambda (_ frame)
           (when (equal (omacs-get frame "toolName") "edit")
             (omacs-test-write-bytes file (concat "beta\n" tail))))
         1)
        (omacs-test-write-bytes file (concat "alpha\n" tail))
        (setq buffer (find-file-noselect file))
        (set-window-buffer left buffer)
        (set-window-buffer right buffer)
        (with-current-buffer buffer
          (goto-char (point-max))
          (insert "user's earlier saved edit\n")
          (delete-region (- (point) (length "user's earlier saved edit\n")) (point))
          (set-buffer-modified-p nil)
          (set-window-start left (omacs-window-ledger-test--line 20) t)
          (set-window-point left (omacs-window-ledger-test--line 22 3))
          (set-window-start right (omacs-window-ledger-test--line 85) t)
          (set-window-point right (omacs-window-ledger-test--line 88 5)))
        (redisplay t)
        (with-current-buffer buffer
          (should (= (window-start left) (omacs-window-ledger-test--line 20)))
          (should (= (window-start right) (omacs-window-ledger-test--line 85))))
        (let ((previous-undo (buffer-local-value 'buffer-undo-list buffer)))
          (should previous-undo)
          (omacs-window-ledger-test--approve)
          (omacs-files-test--prompt session)
          (should (omacs-test-wait-until
                   (lambda () (with-current-buffer buffer (string-prefix-p "beta\n" (buffer-string))))))
          (with-current-buffer buffer
            (should (= (window-start left) (omacs-window-ledger-test--line 20)))
            (should (= (window-point left) (omacs-window-ledger-test--line 22 3)))
            (should (= (window-start right) (omacs-window-ledger-test--line 85)))
            (should (= (window-point right) (omacs-window-ledger-test--line 88 5)))
            (should (memq (car previous-undo) buffer-undo-list))
            (should-not (buffer-modified-p))))))))

(ert-deftest omacs-window-ledger-keeps-modified-buffer-and-shows-conflict ()
  (omacs-files-test--with-replay
      (session omacs-window-ledger-test--approval omacs-window-ledger-test--approval-prefix)
    (save-window-excursion
      (delete-other-windows)
      (let ((file (expand-file-name "valid-rpc-ui.txt")))
        (omacs-test-write-bytes file "alpha\n")
        (let ((buffer (find-file-noselect file)))
          (switch-to-buffer buffer)
          (goto-char (point-max))
          (insert "unsaved user text\n")
          (omacs-window-ledger-test--approve)
          (omacs-files-test--prompt session)
          (should (buffer-modified-p buffer))
          (should (equal (with-current-buffer buffer (buffer-string)) "alpha\nunsaved user text\n"))
          (let ((entry (omacs-ledger-entry (omacs-ledger session) file)))
            (should (omacs-ledger-entry-conflict entry)))
          (let ((omacs-buffer-session session))
            (omacs-changed-files))
          (should (eq omacs-buffer-kind 'files))
          (should (search-forward "conflict" nil t)))))))

(ert-deftest omacs-window-ledger-deletion-rename-and-stale-shell-buffer ()
  (omacs-files-test--with-replay
      (session omacs-files-test--mutations omacs-files-test--mutation-prefix)
    (save-window-excursion
      (delete-other-windows)
      (let* ((deleted (expand-file-name "a.txt"))
             (source (expand-file-name "b.txt"))
             (renamed (expand-file-name "renamed.txt"))
             (other (expand-file-name "../outside.txt"))
             (left (selected-window))
             (right (split-window-right)))
        (omacs-test-write-bytes deleted omacs-files-test--many-lines)
        (omacs-test-write-bytes source "bee\n")
        (omacs-test-write-bytes other "before shell\n")
        (let ((a (find-file-noselect deleted))
              (b (find-file-noselect source))
              (outside (find-file-noselect other)))
          (unwind-protect
              (progn
                (set-window-buffer left a)
                (set-window-buffer right b)
                (omacs-session-add-frame-handler
                 "tool_execution_start"
                 (lambda (_ frame)
                   (when (equal (omacs-get frame "toolName") "bash")
                     (omacs-test-write-bytes other "from shell\n"))))
                (omacs-files-test--prompt session)
                (should (omacs-test-wait-until
                         (lambda () (and (equal (buffer-file-name b) renamed)
                                         (buffer-local-value 'omacs-files--deleted a)
                                         (equal (with-current-buffer outside (buffer-string)) "from shell\n")))))
                (should (equal (buffer-file-name a) deleted))
                (should-not (file-exists-p deleted))
                (should (equal (with-current-buffer b (buffer-string)) "bee-again\n"))
                (let ((omacs-buffer-session session))
                  (omacs-changed-files))
                (should (equal (tabulated-list-get-id) deleted))
                (call-interactively (key-binding (kbd "RET")))
                (should buffer-read-only)
                (should-not buffer-file-name)
                (should (string-match-p "TWO\nTHREE" (buffer-string))))
            (kill-buffer outside)
            (when-let* ((buffer (get-buffer (format "*omacs deleted: %s/a.txt*" (omacs-session-label session)))))
              (kill-buffer buffer))))))))

(ert-deftest omacs-window-ledger-follows-without-moving-focus ()
  (omacs-files-test--with-replay
      (session omacs-window-ledger-test--approval omacs-window-ledger-test--approval-prefix)
    (save-window-excursion
      (delete-other-windows)
      (let* ((file (expand-file-name "valid-rpc-ui.txt"))
             (code (selected-window))
             (work (generate-new-buffer " *omacs ledger focus test*"))
             (omacs-baseline-max-file-bytes 1)
             (omacs-layout 'right))
        (unwind-protect
            (progn
              (set-window-buffer code work)
              (with-current-buffer work
                (insert "keep point here\n")
                (goto-char 6))
              (let* ((pair (omacs-show-conversation session 'right))
                     (transcript (car pair))
                     (position (window-point code)))
                (select-window code)
                (with-current-buffer (window-buffer transcript)
                  (should (omacs-follow-mode 1)))
                (omacs-test-write-bytes file "alpha\n")
                (omacs-window-ledger-test--approve)
                (omacs-files-test--prompt session)
                (let ((shown (omacs-test-wait-until
                              (lambda () (when-let* ((buffer (get-file-buffer file)))
                                           (get-buffer-window buffer (selected-frame)))))))
                  (should (window-live-p shown))
                  (should-not (eq shown code))
                  (should (eq (selected-window) code))
                  (should (eq (window-buffer code) work))
                  (should (= (window-point code) position))
                  (should (= 1 (with-current-buffer (window-buffer shown)
                                 (line-number-at-pos (window-point shown)))))
                  (should (= 0 (plist-get (omacs-ledger-summary session) :unseen))))))
          (kill-buffer work))))))

(ert-deftest omacs-window-ledger-process-death-refreshes-unfinished-write ()
  (let ((process-environment (copy-sequence process-environment)))
    (setenv "OMACS_FAKE_EXIT" "tool_execution_update:23")
    (omacs-files-test--with-replay
        (session omacs-files-test--mutations omacs-files-test--mutation-prefix)
      (save-window-excursion
        (delete-other-windows)
        (let ((file (expand-file-name "a.txt")))
          (omacs-test-write-bytes file "before interrupted write\n")
          (let ((buffer (find-file-noselect file)))
            (switch-to-buffer buffer)
            (omacs-session-prompt session "Replay interrupted write.")
            (should (omacs-test-wait-until
                     (lambda () (and (eq (omacs-session-activity session) 'stopped)
                                     (equal (with-current-buffer buffer (buffer-string))
                                            omacs-files-test--many-lines)))))
            (should-not (omacs-ledger-entry (omacs-ledger session) file))))))))

(ert-deftest omacs-window-ledger-visits-shell-deletion-without-recreating-it ()
  (save-window-excursion
    (delete-other-windows)
    (omacs-files-test--with-replay (session omacs-files-test--mutations omacs-files-test--mutation-prefix)
      (omacs-files-test--prepare-shell session t)
      (omacs-files-test--prompt session)
      (omacs-files-test--await-shell-baselines session)
      (let ((omacs-buffer-session session))
        (omacs-changed-files))
      (goto-char (point-min))
      (should (re-search-forward "^ \\? .*delete\\.txt.*turn 1.*no tool result" nil t))
      (beginning-of-line)
      (let ((view (current-buffer))
            (err (should-error (call-interactively (key-binding (kbd "R"))) :type 'user-error)))
        (should (string-match-p "Magit" (error-message-string err)))
        (execute-kbd-macro (kbd "RET"))
        (should-not (eq (current-buffer) view))
        (unwind-protect
            (progn
              (should (omacs-code-window-p (selected-window)))
              (should buffer-read-only)
              (should (equal (buffer-string) "before deletion\n"))
              (should-not (file-exists-p (expand-file-name "delete.txt" (omacs-session-root session)))))
          (kill-buffer (current-buffer)))))))

(ert-deftest omacs-window-ledger-refreshes-a-read-only-visitor ()
  (dolist (threshold '(nil 1))
    (omacs-files-test--with-replay
        (session omacs-window-ledger-test--approval omacs-window-ledger-test--approval-prefix)
      (save-window-excursion
        (let ((file (expand-file-name "valid-rpc-ui.txt"))
              (large-file-warning-threshold nil))
          (omacs-test-write-bytes file "alpha\n")
          (let ((buffer (find-file-noselect file))
                (large-file-warning-threshold threshold))
            (switch-to-buffer buffer)
            (read-only-mode 1)
            (omacs-window-ledger-test--approve)
            (omacs-files-test--prompt session)
            (should (omacs-test-wait-until (lambda () (equal (buffer-string) "beta\n"))))
            (should (eq (window-buffer) buffer))
            (should buffer-read-only)
            (should-not (buffer-modified-p))))))))

(ert-deftest omacs-window-ledger-defers-visits-that-could-ask-about-local-variables ()
  (omacs-files-test--with-replay (session "selftest-run.jsonl")
    (save-window-excursion
      (delete-other-windows)
      (let* ((first (expand-file-name "unsafe-file.txt"))
             (footer (expand-file-name "unsafe-footer.txt"))
             (second (expand-file-name "unsafe-dir.txt"))
             (dir-locals (expand-file-name ".dir-locals.el"))
             (elisp (expand-file-name "safe.el"))
             (python (expand-file-name "safe.py"))
             (safe-dir (expand-file-name "safe/"))
             (safe-local (expand-file-name "tabs.txt" safe-dir))
             (pair (omacs-show-conversation session 'right))
             (transcript (window-buffer (car pair)))
             (focus (selected-window))
             (enable-local-variables t)
             (enable-local-eval 'maybe)
             prompts)
        (cl-letf (((symbol-function 'hack-local-variables-confirm)
                   (lambda (&rest _) (cl-incf prompts) nil)))
          (setq prompts 0)
          (make-directory safe-dir)
          (omacs-test-write-bytes elisp ";;; -*- lexical-binding: t; -*-\n")
          (omacs-test-write-bytes python "# -*- coding: utf-8 -*-\n")
          (omacs-test-write-bytes (expand-file-name ".dir-locals.el" safe-dir)
                                  "((text-mode . ((indent-tabs-mode . nil))))\n")
          (omacs-test-write-bytes safe-local "ordinary text\n")
          (dolist (file (list elisp python safe-local))
            (omacs-files-follow transcript file 1)
            (should (omacs-test-wait-until
                     (lambda ()
                       (when-let* ((buffer (get-file-buffer file)))
                         (get-buffer-window buffer)))))
            (should (eq (selected-window) focus)))
          (should (local-variable-p 'indent-tabs-mode (get-file-buffer safe-local)))
          (should-not (buffer-local-value 'indent-tabs-mode (get-file-buffer safe-local)))
          (should (zerop prompts))
          (dolist (file (list first footer second))
            (let ((count prompts))
              (cond
               ((equal file first)
                (omacs-test-write-bytes file "-*- eval: (error \"must not run\"); -*-\ntext\n"))
               ((equal file footer)
                (omacs-test-write-bytes file
                                        (concat "first\nsecond\n" (make-string 20000 ?x)
                                                "\nLocal " "Variables:\neval: (error \"must not run\")\nEnd:\n")))
               (t
                (omacs-test-write-bytes dir-locals "((nil . ((omacs-unsafe-test-variable . 1))))\n")
                (omacs-test-write-bytes file "ordinary text\n")))
              (omacs-files-follow transcript file 1)
              (should (omacs-test-wait-until
                       (lambda () (not (buffer-local-value 'omacs-files--follow-timer transcript)))))
              (should (= count prompts))
              (should-not (get-file-buffer file))
              (should (eq (selected-window) focus))
              (omacs-files-visit-here file)
              (should (> prompts count))
              (kill-buffer (get-file-buffer file)))))))))

(provide 'omacs-ledger-windows-test)
;;; omacs-ledger-windows-test.el ends here
