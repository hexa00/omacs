# Copyright (C) 2026  Antoine Tremblay
# SPDX-License-Identifier: GPL-3.0-or-later

EMACS ?= emacs
DOCKER ?= docker
SELECTOR ?=
export OMACS_TEST_SELECTOR := $(SELECTOR)

modules := $(sort $(wildcard omacs*.el))
tests := $(sort $(wildcard test/omacs-*-test.el))

.PHONY: test compile lint test-windows test-doom test-live test-live-sched test-live-mr matrix

# SELECTOR is an ERT test name regular expression; empty means all tests.
test:
	@set -eu; tmp=$$(mktemp -d); trap 'rm -rf "$$tmp"' EXIT; \
	  $(EMACS) -Q --batch --init-directory "$$tmp" \
	    -L . -L test $(addprefix -l ,$(tests)) \
	    --eval '(let ((pattern (getenv "OMACS_TEST_SELECTOR"))) (ert-run-tests-batch-and-exit (if (equal pattern "") t pattern)))'

compile:
	@set -eu; tmp=$$(mktemp -d); trap 'rm -rf "$$tmp"' EXIT; \
	  mkdir "$$tmp/init" "$$tmp/src"; cp $(modules) "$$tmp/src/"; \
	  $(EMACS) -Q --batch --init-directory "$$tmp/init" -L "$$tmp/src" \
	    --eval '(setq byte-compile-error-on-warn t)' \
	    -f batch-byte-compile "$$tmp/src/"*.el

# This private repository has no public URL; print but allow that diagnostic only.
lint:
	@set -eu; tmp=$$(mktemp -d); trap 'rm -rf "$$tmp"' EXIT; \
	  $(EMACS) -Q --batch --init-directory "$$tmp" -l checkdoc \
	    --eval '(let ((checkdoc-force-docstrings-flag nil)) (dolist (file (prog1 command-line-args-left (setq command-line-args-left nil))) (checkdoc-file file)))' $(modules); \
	  OMACS_LINT_CACHE="$${XDG_CACHE_HOME:-$$HOME/.cache}/omacs/package-lint" \
	    $(EMACS) -Q --batch --init-directory "$$tmp" -l package \
	    --eval '(setq package-user-dir (getenv "OMACS_LINT_CACHE"))' \
	    --eval '(add-to-list (quote package-archives) (cons "melpa" "https://melpa.org/packages/"))' \
	    --eval '(package-initialize)' \
	    --eval '(unless (require (quote package-lint) nil t) (condition-case err (progn (package-refresh-contents) (package-install (quote package-lint))) (error (message "Skipping package-lint: %s" (error-message-string err)))))' \
	    --eval '(when (require (quote package-lint) nil t) (with-temp-buffer (insert-file-contents "omacs.el" t) (emacs-lisp-mode) (let (failed) (pcase-dolist (`(,line ,col ,type ,text) (package-lint-buffer)) (message "omacs.el:%d:%d: %s: %s" line col type text) (unless (equal text "Package should have a Homepage or URL header.") (setq failed t))) (when failed (kill-emacs 1)))))'

test-windows:
	EMACS='$(EMACS)' test/windows/run

test-doom:
	EMACS='$(EMACS)' test/doom/run

test-live:
	EMACS='$(EMACS)' python3 test/live/run.py

test-live-sched:
	EMACS='$(EMACS)' python3 test/live/sched.py

test-live-mr:
	EMACS='$(EMACS)' python3 test/live/mr.py

matrix:
	@status=0; $(MAKE) -k test compile || status=1; \
	for version in 30.1 30.2; do \
	  $(DOCKER) run --rm --mount 'type=bind,source=$(abspath $(CURDIR)/../..),target=/repo,readonly' \
	    --workdir /repo/packages/omacs --entrypoint /bin/sh "silex/emacs:$$version-ci" \
	    -c 'make -k test compile' || status=1; \
	done; exit $$status
