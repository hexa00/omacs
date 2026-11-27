;;; $DOOMDIR/config.el -*- lexical-binding: t; -*-

;; Shared settings. Machine-specific overrides belong in local.el.
(setq doom-theme 'doom-one
      display-line-numbers-type t
      org-directory "~/org/")

(when (file-exists-p (expand-file-name "local.el" doom-user-dir))
  (load! "local.el"))
