;;; tools/omacs/packages.el -*- lexical-binding: t; no-byte-compile: t; -*-

;; Copyright (C) 2026  Antoine Tremblay
;; SPDX-License-Identifier: GPL-3.0-or-later

;; Doom rebuilds this package when its :env build inputs change, including
;; when a linked file or autoload was added or removed.  No forced global
;; rebuild is needed.
(package! omacs
  :recipe (:local-repo "../../../packages/omacs"
           :build (:not compile))
  :env
  `(("OMACS_BUILD_SOURCE" .
     ,(let ((sources (expand-file-name "../../../packages/omacs" (dir!))))
        (secure-hash
         'sha256
         (mapconcat
          (lambda (file)
            (with-temp-buffer
              (insert-file-contents-literally (expand-file-name file sources))
              (concat file "\0" (secure-hash 'sha256 (current-buffer)))))
          (directory-files sources nil "\\.el\\'") "\n"))))))
