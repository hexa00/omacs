;;; tools/omacs/doctor.el -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Antoine Tremblay
;; SPDX-License-Identifier: GPL-3.0-or-later

(defun omacs-doctor--version (program)
  "Return PROGRAM's omp version, or nil if it cannot be read in five seconds."
  (with-temp-buffer
    (when-let* ((process
                 (condition-case nil
                     (make-process :name "omacs-doctor-version"
                                   :buffer (current-buffer)
                                   :command (list program "--version")
                                   :connection-type 'pipe
                                   :sentinel #'ignore
                                   :noquery t)
                   (file-error nil)))
                (deadline (+ (float-time) 5)))
      (unwind-protect
          (progn
            (while (and (process-live-p process) (< (float-time) deadline))
              (accept-process-output process 0.05))
            (when (and (eq (process-status process) 'exit)
                       (zerop (process-exit-status process)))
              (accept-process-output process 0)
              (goto-char (point-min))
              (when (re-search-forward "^omp/\\([0-9]+\\.[0-9]+\\.[0-9]+\\)" nil t)
                (match-string 1))))
        (when (process-live-p process)
          (delete-process process))))))

(assert! (version<= "30.1" emacs-version) "omacs requires Emacs 30.1 or newer")
(assert! (and (fboundp 'libxml-available-p) (libxml-available-p))
         "omacs needs Emacs built with libxml2 to render forms")

(if-let* ((program (executable-find "omp")))
    (let ((version (omacs-doctor--version program)))
      (cond ((not version)
             (error! "Could not read the version from `omp --version` on PATH"))
            ((version< version "19.1.0")
             (error! "omacs needs omp 19.1.0 or newer (found %s)" version))
            (t
             (success! "omacs: found omp %s" version))))
  (error! "omacs could not find omp on PATH (doctor does not read `omacs-omp-program`)"))

(dolist (program '("git" "diff"))
  (unless (executable-find program)
    (warn! "omacs could not find %s on PATH; review diffs and reconciliation are unavailable"
           program)))

(when (modulep! :ui popup +all)
  (print! (item "omacs exempts review and sub-agent transcripts from the catch-all popup rule.")))

(when (modulep! :editor evil)
  (warn! "omacs keys are specified without :editor evil"))

(unless (or (display-graphic-p) (getenv "DISPLAY") (getenv "WAYLAND_DISPLAY"))
  (print! (item "Inline omacs images require a graphical Emacs frame.")))

(when (locate-library "omacs-sched")
  (condition-case err
      (progn
        (require 'omacs-sched)
        (dolist (finding (omacs-sched-doctor))
          (pcase finding
            (`(ok . ,text) (success! "%s" text))
            (`(info . ,text) (print! (item "%s" text)))
            (`(warn . ,text) (warn! "%s" text))
            (`(error . ,text) (error! "%s" text)))))
    (error (warn! "Could not check the omacs scheduler: %s" (error-message-string err)))))

(when (locate-library "omacs-mr")
  (condition-case err
      (progn
        (require 'omacs-mr)
        (dolist (finding (omacs-mr-doctor))
          (pcase finding
            (`(ok . ,text) (success! "%s" text))
            (`(info . ,text) (print! (item "%s" text)))
            (`(warn . ,text) (warn! "%s" text))
            (`(error . ,text) (error! "%s" text)))))
    (error (warn! "Could not check GitLab review: %s" (error-message-string err)))))
