;;; doom-state.el --- Keep a test Emacs out of the machine's Doom state  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Antoine Tremblay
;; SPDX-License-Identifier: GPL-3.0-or-later

;; This file is free software: you can redistribute it and/or modify it
;; under the terms of the GNU General Public License as published by the
;; Free Software Foundation, either version 3 of the License, or (at your
;; option) any later version.
;;
;; This file is distributed in the hope that it will be useful, but
;; WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU
;; General Public License for more details.
;; You should have received a copy of the GNU General Public License
;; along with this file.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Load with `-l' in an Emacs that runs the machine's own Doom
;; configuration.  Doom saves what an Emacs did, for the next one: the
;; workspaces that `doom/quickload-session' restores, recent files,
;; minibuffer history, places in files, known projects, undo history.  A
;; test that left its own there would replace the user's.  The
;; environment variable OMACS_DOOM_STATE names the directory that takes
;; all of it instead.

;;; Code:

(defconst omacs-doom-state-directory
  (file-name-as-directory
   (expand-file-name (or (getenv "OMACS_DOOM_STATE")
                         (error "OMACS_DOOM_STATE names no directory"))))
  "Directory that takes what this Emacs would save in Doom's own.")

(defun omacs-doom-state--file (name)
  "Return the file NAME in `omacs-doom-state-directory'."
  (expand-file-name name omacs-doom-state-directory))

(defconst omacs-doom-state--files
  `((omacs omacs-history-file "omacs-history")
    (omacs omacs-last-session-file "omacs-last-session")
    (persp-mode persp-save-dir "workspaces/")
    (recentf recentf-save-file "recentf")
    (savehist savehist-file "savehist")
    (saveplace save-place-file "saveplace")
    (tramp-cache tramp-persistency-file-name "tramp")
    (transient transient-history-file "transient-history")
    (transient transient-levels-file "transient-levels")
    (transient transient-values-file "transient-values")
    (projectile projectile-cache-file "projectile-cache")
    (projectile projectile-known-projects-file "projectile-projects")
    (projectile projectile-frecency-file "projectile-frecency")
    (project project-list-file "projects")
    (bookmark bookmark-default-file "bookmarks")
    (undo-fu-session undo-fu-session-directory "undo-fu-session/"))
  "Rows (FEATURE VARIABLE NAME): VARIABLE of FEATURE names a state file.")

(make-directory omacs-doom-state-directory t)

(pcase-dolist (`(,feature ,variable ,name) omacs-doom-state--files)
  (let ((file (omacs-doom-state--file name)))
    ;; Before the library is loaded, so that it starts from this file, and
    ;; after Doom configured it, which may name the file again.
    (set variable file)
    (with-eval-after-load feature
      (set variable file))))

(setq auto-save-default nil
      auto-save-list-file-prefix (omacs-doom-state--file "autosave/")
      make-backup-files nil
      create-lockfiles nil)

(provide 'doom-state)
;;; doom-state.el ends here
