;;; omacs-mr-windows-test.el --- Graphical MR review layouts -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Antoine Tremblay
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(require 'omacs-windows-test)
(require 'omacs-mr-test)

(defun omacs-mr-windows-test--check (review session layout width)
  (let* ((document (omacs-mr--review-document review))
         (window (get-buffer-window document))
         (code (omacs-mr--code-window))
         (pair (omacs-conversation-windows session)))
    (should (= 4 (length (window-list nil 'nomini))))
    (should (and (window-live-p window) (window-live-p code)))
    (should (eq t (window-dedicated-p window)))
    (should-not (window-dedicated-p code))
    (should (equal (mapcar #'window-buffer (list (car pair) (cdr pair)))
                   (list (omacs-transcript-buffer session) (omacs-composer-buffer session))))
    (dolist (pane (list (car pair) (cdr pair)))
      (should (eq (window-parameter pane 'omacs--layout) layout)))
    (if (and (eq layout 'bottom) (= width 200))
        (progn
          (should (= (nth 2 (window-edges window)) (car (window-edges code))))
          (should (= (nth 1 (window-edges window)) (nth 1 (window-edges code)))))
      (should (= (nth 3 (window-edges window)) (nth 1 (window-edges code)))))))

(defun omacs-mr-windows-test--layout (layout width height)
  (set-frame-size nil width height)
  (omacs-mr-test--isolated
    (omacs-test-with-session (session "selftest-run.jsonl")
      (let* ((omacs-layout layout)
             (display-buffer-alist nil)
             (display-buffer-overriding-action nil)
             (window-sides-slots '(nil nil nil nil))
             (review (omacs-mr-test--document (omacs-mr-test--fixture)))
             (entry (omacs-mr-test--issue review 6))
             (source (generate-new-buffer " *MR existing code*"))
             (second (generate-new-buffer " *MR previous split*")))
        (unwind-protect
            (progn
              (switch-to-buffer source)
              (set-window-buffer (split-window-below) second)
              (omacs-mr--display review 'open (lambda () (omacs-mr--layout review session)))
              (omacs-mr-windows-test--check review session layout width)
              (let* ((document (omacs-mr--review-document review))
                     (review-window (get-buffer-window document))
                     (dimensions (mapcar #'window-edges (window-list nil 'nomini))))
                (select-window review-window)
                (omacs-mr-test--goto review entry)
                (omacs-mr--edit)
                (should (eq 'omacs-auxiliary (window-parameter (selected-window) 'window-side)))
                (should (= 5 (length (window-list nil 'nomini))))
                (omacs-mr--editor-abandon)
                (should (eq review-window (selected-window)))
                (should (equal dimensions (mapcar #'window-edges (window-list nil 'nomini))))
                (let ((path (expand-file-name "tracked.txt" (omacs-mr--review-repository review))))
                  (omacs-files-peek path 6)
                  (should (eq review-window (selected-window)))
                  (should (equal path (buffer-file-name (window-buffer (omacs-mr--code-window))))))
                (delete-window (omacs-mr--code-window))
                (omacs-mr--layout review session)
                (omacs-mr-windows-test--check review session layout width)
                (omacs-mr--leave)
                (should (= 2 (length (window-list nil 'nomini))))
                (should (eq source (window-buffer (selected-window))))
                (should (get-buffer-window second))
                (should (omacs-session-live-p session))
                (omacs-mr--display review 'open (lambda () (omacs-mr--layout review session)))
                (omacs-mr-windows-test--check review session layout width)))
          (omacs-mr--display review 'leave)
          (kill-buffer second)
          (kill-buffer source))))))

(dolist (layout '(left right bottom here))
  (dolist (size '((200 60) (120 40)))
    (eval `(ert-deftest ,(intern (format "omacs-mr-windows-test-%s-%dx%d" layout (car size) (cadr size))) ()
             (omacs-mr-windows-test--layout ',layout ,@size)) t)))

(provide 'omacs-mr-windows-test)
;;; omacs-mr-windows-test.el ends here
