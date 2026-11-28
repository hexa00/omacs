;;; omacs-sched-view-windows-test.el --- Scheduled view on an X frame  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Antoine Tremblay
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Follow a real file writer from two windows in the graphical daemon.

;;; Code:

(require 'omacs-windows-test)
(require 'omacs-sched-view-test)

(defun omacs-sched-view-windows-test--write (file text &optional replace)
  "Write TEXT to FILE in a separate Emacs, atomically if REPLACE is set."
  (make-process
   :name "omacs-sched-view-writer" :connection-type 'pipe :noquery t
   :sentinel #'ignore
   :command
   (list (expand-file-name invocation-name invocation-directory)
         "-Q" "--batch" "--init-directory" omacs-sched-directory "--eval"
         (prin1-to-string
          `(let ((coding-system-for-write 'utf-8-unix))
             ,(if replace
                  `(let ((temp (make-temp-file ,(expand-file-name ".view-final-" (file-name-directory file)))))
                     (unwind-protect
                         (progn (write-region ,text nil temp nil 'silent)
                                (rename-file temp ,file t))
                       (when (file-exists-p temp) (delete-file temp))))
                `(write-region ,text nil ,file t 'silent)))))))

(defun omacs-sched-view-windows-test--await (process text)
  "Require a successful PROCESS and require TEXT to appear within three seconds."
  (unwind-protect
      (let ((deadline (+ (float-time) 3.0)))
        (while (and (< (float-time) deadline)
                    (or (process-live-p process) (not (omacs-sched-view-test--contains text))))
          ;; File notifications are input events, not process output.
          (read-event nil nil 0.02))
        (should (eq (process-status process) 'exit))
        (should (zerop (process-exit-status process)))
        (should (omacs-sched-view-test--contains text)))
    (when (process-live-p process) (delete-process process))))

(defun omacs-sched-view-windows-test--at (text)
  "Return the position of TEXT without moving point."
  (save-excursion
    (omacs-sched-view-test--goto text)
    (point)))

(ert-deftest omacs-sched-view-test-two-windows-follow-notify-and-replacement ()
  (omacs-sched-view-test--with-store
    (save-window-excursion
      (delete-other-windows)
      (let* ((omacs-sched-view--poll-interval 10)
             (omacs-sched-view--watch-poll-interval 10)
             (before (mapconcat (lambda (line) (format "Reading line %03d\n" line))
                                (number-sequence 1 150) ""))
             (chunk "Streaming 😀 中文 é Ελληνικά\n")
             (file (omacs-sched-view-test--run 100 before))
             (final (concat before chunk "End of answer.\n"))
             (reader (selected-window))
             (follower (split-window-below)))
        (omacs-sched-view-task (omacs-sched-view-test--task))
        (set-window-buffer follower (current-buffer))
        (goto-char (omacs-sched-view-windows-test--at "Reading line 013"))
        (set-window-start reader (omacs-sched-view-windows-test--at "Reading line 011"))
        (set-window-point follower (+ (omacs-sched-view-windows-test--at "Reading line 150\n")
                                      (length "Reading line 150\n")))
        (redisplay t)
        (omacs-sched-view-windows-test--await
         (omacs-sched-view-windows-test--write file chunk) chunk)
        (redisplay t)
        (should (= (window-point follower) (+ (omacs-sched-view-windows-test--at chunk) (length chunk))))
        (should (= (window-point reader) (omacs-sched-view-windows-test--at "Reading line 013")))
        (should (= (window-start reader) (omacs-sched-view-windows-test--at "Reading line 011")))
        (select-window follower)
        (omacs-sched-view-windows-test--await
         (omacs-sched-view-windows-test--write file (omacs-sched-view-test--final-text file "ok" final) t)
         "End of answer.\n")
        (redisplay t)
        (should (omacs-sched-view-test--contains " · ok · 0:14"))
        (should (omacs-sched-view-test--contains chunk))
        (should (= (window-point follower)
                   (+ (omacs-sched-view-windows-test--at "End of answer.\n") (length "End of answer.\n"))))
        (should (= (window-point reader) (omacs-sched-view-windows-test--at "Reading line 013")))
        (should (= (window-start reader) (omacs-sched-view-windows-test--at "Reading line 011")))))))

(provide 'omacs-sched-view-windows-test)
;;; omacs-sched-view-windows-test.el ends here
