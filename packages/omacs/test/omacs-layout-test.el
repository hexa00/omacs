;;; omacs-layout-test.el --- Cached global conversation status  -*- lexical-binding: t; -*-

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

;; Exercise the modeline's offline read of live replay state.

;;; Code:

(require 'ert)
(require 'omacs-test)

(ert-deftest omacs-layout-modeline-reports-a-hidden-waiting-session ()
  (omacs-test-with-session (session "host-ui-approvals-rpc-ui.jsonl")
    (should (omacs-test-wait-until (lambda () (omacs-test-ready-p session))))
    (should-not (omacs-modeline-string))
    (omacs-session-prompt session "Request approval")
    (should (omacs-test-wait-until (lambda () (omacs-dialog-requests session))))
    (should (equal (omacs-conversation-windows session) '(nil)))
    (let ((sent (length (omacs-test-received))))
      (dotimes (_ 3)
        (should (equal (omacs-modeline-string) " omacs 1 waiting")))
      (should (= sent (length (omacs-test-received)))))
    (omacs-session-stop session)
    (should (omacs-test-wait-until (lambda () (not (omacs-session-live-p session)))))
    (should-not (omacs-modeline-string))))

(ert-deftest omacs-layout-modeline-reports-a-hidden-working-session ()
  (omacs-test-with-session (session "prompt-lifecycle-continue.jsonl")
    (should (omacs-test-wait-until (lambda () (omacs-test-ready-p session))))
    (omacs-session-prompt session "Start recorded work")
    (should (omacs-test-wait-until (lambda () (eq (omacs-session-activity session) 'working))))
    (should (equal (omacs-conversation-windows session) '(nil)))
    (should (equal (omacs-modeline-string) " omacs 1 working"))))

(provide 'omacs-layout-test)
;;; omacs-layout-test.el ends here
