;;; omacs-sched-time-test.el --- Tests for scheduled task times  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Antoine Tremblay
;; SPDX-License-Identifier: GPL-3.0-or-later

;; This file is free software: you can redistribute it and/or modify it
;; under the terms of the GNU General Public License as published by the
;; Free Software Foundation, either version 3 of the License, or (at your
;; option) any later version.
;; This file is distributed in the hope that it will be useful, but
;; WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU
;; General Public License for more details.
;; You should have received a copy of the GNU General Public License
;; along with this file.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Exercise the four schedule forms and their behavior across clock changes.

;;; Code:

(require 'ert)
(require 'omacs-sched-time)

(defun omacs-sched-time-test--time (text)
  "Read TEXT as an ISO minute in UTC."
  (time-convert (date-to-time (concat text ":00Z")) 'integer))

(defun omacs-sched-time-test--format (slot)
  "Format integer SLOT as an ISO minute in UTC, preserving nil."
  (when slot
    (should (integerp slot))
    (format-time-string "%Y-%m-%dT%H:%M" slot t)))

(defun omacs-sched-time-test--slot (rule zone bound &optional latest)
  "Find the slot after BOUND for RULE in ZONE, or the latest if LATEST."
  (let ((schedule (omacs-sched-time-parse rule zone))
        (time (omacs-sched-time-test--time bound)))
    (omacs-sched-time-test--format
     (if latest (omacs-sched-time-latest schedule time)
       (omacs-sched-time-next schedule time)))))

(defun omacs-sched-time-test--error (rule zone field)
  "Check that invalid RULE or ZONE produces a reason naming FIELD."
  (let ((err (should-error (omacs-sched-time-parse rule zone)
                           :type 'omacs-sched-time-error)))
    (should (string-prefix-p (concat field ": ") (cadr err)))))

(ert-deftest omacs-sched-time-test-once-and-manual ()
  (dolist (once '("once 2026-04-01 10:00" "once [2026-04-01 Wed 10:00]"))
    (should (equal "2026-04-01T10:00"
                   (omacs-sched-time-test--slot once "UTC" "2026-04-01T09:59")))
    (should-not (omacs-sched-time-test--slot once "UTC" "2026-04-01T10:00"))
    (should (equal "2026-04-01T10:00"
                   (omacs-sched-time-test--slot once "UTC" "2026-04-01T10:00" t)))
    (should-not (omacs-sched-time-test--slot once "UTC" "2026-04-01T09:59" t)))
  (dolist (latest '(nil t))
    (should-not (omacs-sched-time-test--slot "manual" "UTC" "2026-04-01T10:00" latest))))

(ert-deftest omacs-sched-time-test-invalid-rules ()
  (dolist (case '(("cron 61 * * * *" "Cron minute")
                  ("cron 0 24 * * *" "Cron hour")
                  ("cron 0 9 31 2 *" "Cron day-of-month")
                  ("cron 0 9 0 * *" "Cron day-of-month")
                  ("cron 0 9 * 13 *" "Cron month")
                  ("cron 0 9 * APR *" "Cron month")
                  ("cron 0 9 * * 8" "Cron day-of-week")
                  ("cron 00 9 * * MON" "Cron day-of-week")
                  ("cron 0 9 * *" "Cron fields")
                  ("cron 0 0 9 * * *" "Cron fields")
                  ("cron 0 9 * * * command" "Cron fields")
                  ("cron @daily" "Cron fields")
                  ("@daily" "Schedule")
                  ("cron */0 9 * * *" "Cron minute")
                  ("cron 1, 9 * * *" "Cron minute")
                  ("cron 2/3 9 * * *" "Cron minute")
                  ("cron 1,*/2 9 * * *" "Cron minute")
                  ("cron 0 23-0 * * *" "Cron hour")
                  ("once 2027-02-29 10:00" "Once time")
                  ("once 2026-01-01 24:00" "Once time")
                  ("once 2026-01-01" "Once time")
                  ("once 2026-01-01T08:00Z" "Once time")
                  ("once [2026-01-01 Thu 08:00 +1d]" "Once time")
                  ("once <2026-01-01 Thu 08:00>" "Once time")
                  ("every 0h from 2026-01-01 00:00" "Interval count")
                  ("every 2min from 2026-01-01 00:00" "Interval unit")
                  ("every 2m from 2026-01-01 00:60" "Interval anchor")))
    (pcase-let ((`(,rule ,field) case))
      (omacs-sched-time-test--error rule "UTC" field))))

(ert-deftest omacs-sched-time-test-zone-validation ()
  (dolist (zone '("UTC" "America/New_York" "Europe/Berlin"))
    (should (omacs-sched-time-zone-p zone)))
  (should-not (omacs-sched-time-zone-p nil))
  (dolist (zone '("" "Mars/Olympus_Mons" "America/new_york" "UTC0" "posix/UTC"
                  "right/UTC" "localtime" "posixrules" "Europe/../UTC" "zone.tab" "/etc/localtime"))
    (should-not (omacs-sched-time-zone-p zone))
    (omacs-sched-time-test--error "manual" zone "Zone")))

(ert-deftest omacs-sched-time-test-cron-examples ()
  (dolist (case '(("cron */15 * * * *" "2026-04-01T09:45" "2026-04-01T10:00")
                  ("cron 0 9 * * *" "2026-04-01T09:00" "2026-04-02T09:00")
                  ("cron 0 9 * * 1-5" "2026-04-03T09:00" "2026-04-06T09:00")
                  ("cron 0 9 * * 0,7" "2026-04-04T09:00" "2026-04-05T09:00")
                  ("cron 0 9 * * 7" "2026-04-05T09:00" "2026-04-12T09:00")
                  ("cron 0 9 31 * *" "2026-01-31T09:00" "2026-03-31T09:00")
                  ("cron 0 9 29 2 *" "2096-02-29T09:00" "2104-02-29T09:00")
                  ("cron 0 9 13 * 1" "2026-04-13T09:00" "2026-04-20T09:00")
                  ("cron 0 9 13 * 1" "2026-05-11T09:00" "2026-05-13T09:00")
                  ("cron 0 9 31 2 1" "2026-02-01T09:00" "2026-02-02T09:00")
                  ("cron 0 9 */2 * 1" "2026-04-06T09:00" "2026-04-13T09:00")
                  ("cron 10-40/10 12 * * *" "2026-04-13T12:11" "2026-04-13T12:20")
                  ("cron 30,0,30 12 * * *" "2026-04-13T12:00" "2026-04-13T12:30")))
    (pcase-let ((`(,rule ,bound ,expected) case))
      (should (equal expected (omacs-sched-time-test--slot rule "UTC" bound)))))
  (should (equal "2026-04-05T09:00"
                 (omacs-sched-time-test--slot "cron 0 9 * * 6-7" "UTC" "2026-04-05T10:00" t))))

(ert-deftest omacs-sched-time-test-anchored-intervals ()
  (dolist (case '(("every 5h from 2026-01-01 22:33" "2026-01-02T08:33" "2026-01-02T13:33")
                  ("every 3d from 2026-01-30 14:00" "2026-01-30T14:00" "2026-02-02T14:00")
                  ("every 2w from 2026-01-30 14:00" "2026-01-30T14:00" "2026-02-13T14:00")
                  ("every 5mo from 2026-01-31 14:00" "2026-11-30T14:00" "2027-04-30T14:00")
                  ("every 1mo from 2026-01-31 14:00" "2026-01-31T14:00" "2026-02-28T14:00")
                  ("every 1mo from 2026-01-31 14:00" "2026-02-28T14:00" "2026-03-31T14:00")
                  ("every 1mo from 2028-01-31 14:00" "2028-01-31T14:00" "2028-02-29T14:00")))
    (pcase-let ((`(,rule ,bound ,expected) case))
      (should (equal expected (omacs-sched-time-test--slot rule "UTC" bound)))
      (should (equal bound (omacs-sched-time-test--slot rule "UTC" bound t))))))

(ert-deftest omacs-sched-time-test-lisp-timestamps ()
  (let ((anchor (omacs-sched-time-test--time "2026-01-01T00:00")))
    (dolist (rule '("once 2026-01-01 00:00" "every 1h from 2026-01-01 00:00"
                    "every 1d from 2026-01-01 00:00"))
      (let ((schedule (omacs-sched-time-parse rule "UTC")))
        (dolist (bound (list (- anchor 0.5) (time-subtract anchor '(1 . 2))
                             (time-convert (time-subtract anchor '(1 . 2)) 'list)))
          (should (equal anchor (omacs-sched-time-next schedule bound)))
          (should-not (omacs-sched-time-latest schedule bound)))
        (dolist (bound (list anchor (+ anchor 0.5) (time-convert anchor 2)
                             (time-convert anchor 'list)))
          (should (equal anchor (omacs-sched-time-latest schedule bound)))
          (should-not (equal anchor (omacs-sched-time-next schedule bound))))))))

(defconst omacs-sched-time-test--dst-cases
  '(("America/New_York" "30 2 * * *" "2026-03-08T06:59" "2026-03-09T06:30"
     "30 1 * * *" "2026-11-01T05:00" "2026-11-01T05:30" "2026-11-01T06:00" "2026-11-02T06:30"
     "2026-03-07 02:30" "2026-03-08T07:30" "2026-10-31 01:30" "2026-12-01T14:00")
    ("Europe/Berlin" "30 2 * * *" "2026-03-29T00:59" "2026-03-30T00:30"
     "30 2 * * *" "2026-10-25T00:00" "2026-10-25T00:30" "2026-10-25T01:00" "2026-10-26T01:30"
     "2026-03-28 02:30" "2026-03-29T01:30" "2026-10-24 02:30" "2026-12-01T08:00"))
  "DST scenarios, with search bounds and expected slots in UTC.")

(ert-deftest omacs-sched-time-test-nonexistent-anchors ()
  (dolist (case '(("America/New_York" "2026-03-08 02:30")
                  ("Europe/Berlin" "[2026-03-29 Sun 02:30]")))
    (pcase-let ((`(,zone ,wall) case))
      (omacs-sched-time-test--error (concat "once " wall) zone "Once time")
      (omacs-sched-time-test--error (concat "every 2d from " wall) zone "Interval anchor"))))

(ert-deftest omacs-sched-time-test-cron-dst-fold-and-gap ()
  (pcase-dolist (`(,zone ,spring ,spring-bound ,after-gap ,fall ,fall-bound ,first
                       ,second-bound ,next-day ,_ ,_ ,_ ,_) omacs-sched-time-test--dst-cases)
    (let ((spring (concat "cron " spring))
          (fall (concat "cron " fall)))
      (should (equal after-gap (omacs-sched-time-test--slot spring zone spring-bound)))
      (should (equal first (omacs-sched-time-test--slot fall zone fall-bound)))
      (should (equal next-day (omacs-sched-time-test--slot fall zone second-bound)))
      (should (equal first (omacs-sched-time-test--slot fall zone second-bound t))))))

(ert-deftest omacs-sched-time-test-latest-during-repeated-hour ()
  (should (equal "2026-11-01T05:59"
                 (omacs-sched-time-test--slot "cron * 1 * * *" "America/New_York" "2026-11-01T06:10" t)))
  (should (equal "2026-10-25T00:59"
                 (omacs-sched-time-test--slot "cron * 2 * * *" "Europe/Berlin" "2026-10-25T01:10" t))))

(ert-deftest omacs-sched-time-test-repeated-hour-pauses-cron-not-elapsed ()
  (let ((rule "cron */15 * * * *")
        (elapsed "every 15m from 2026-10-01 00:00")
        (zone "Europe/Berlin"))
    (should (equal "2026-10-25T00:45" (omacs-sched-time-test--slot rule zone "2026-10-25T00:30")))
    (should (equal "2026-10-25T02:00" (omacs-sched-time-test--slot rule zone "2026-10-25T00:45")))
    (should (equal "2026-10-25T02:00" (omacs-sched-time-test--slot rule zone "2026-10-25T01:40")))
    (should (equal "2026-10-25T00:45" (omacs-sched-time-test--slot rule zone "2026-10-25T01:40" t)))
    (should (equal "2026-10-25T01:00" (omacs-sched-time-test--slot elapsed zone "2026-10-25T00:45")))
    (should (equal "2026-10-25T01:45" (omacs-sched-time-test--slot elapsed zone "2026-10-25T01:40")))
    (should (equal "2026-10-25T01:30" (omacs-sched-time-test--slot elapsed zone "2026-10-25T01:40" t)))))

(ert-deftest omacs-sched-time-test-clock-moves-back-without-dst-change ()
  (should (equal "2014-10-25T21:30"
                 (omacs-sched-time-test--slot "once 2014-10-26 01:30" "Europe/Moscow" "2014-10-25T20:00")))
  (should (equal "2014-10-25T21:59"
                 (omacs-sched-time-test--slot "cron * 1 * * *" "Europe/Moscow" "2014-10-25T22:10" t))))

(ert-deftest omacs-sched-time-test-clock-moves-back-across-midnight ()
  (let ((zone "America/Goose_Bay")
        (bound "2009-11-01T03:30"))
    (dolist (rule '("cron 0 0 * * *" "every 1d from 2009-10-31 00:00"))
      (should (equal "2009-11-01T03:00" (omacs-sched-time-test--slot rule zone bound t)))
      (should (equal "2009-11-02T04:00" (omacs-sched-time-test--slot rule zone bound))))))

(ert-deftest omacs-sched-time-test-local-zone-default-and-inputs ()
  (let ((original (getenv "TZ"))
        (bound "2026-12-01T00:00"))
    (unwind-protect
        (pcase-dolist (`(,zone ,spring ,spring-bound ,after-gap ,fall ,fall-bound ,first
                               ,second-bound ,next-day ,_ ,_ ,_ ,expected) omacs-sched-time-test--dst-cases)
          (setenv "TZ" zone)
          (dolist (rule '("once 2026-12-01 09:00" "once [2026-12-01 Tue 09:00]"
                          "every 2w from [2026-12-01 Tue 09:00]"))
            (should (equal expected (omacs-sched-time-test--slot rule nil bound))))
          (should (equal "2026-12-01T09:00"
                         (omacs-sched-time-test--slot "once 2026-12-01 09:00" "UTC" bound)))
          (should (equal after-gap (omacs-sched-time-test--slot (concat "cron " spring) nil spring-bound)))
          (should (equal first (omacs-sched-time-test--slot (concat "cron " fall) nil fall-bound)))
          (should (equal next-day (omacs-sched-time-test--slot (concat "cron " fall) nil second-bound))))
      (setenv "TZ" original))))

(ert-deftest omacs-sched-time-test-minute-interval-does-not-reset-at-the-hour ()
  (let ((rule "every 17m from 2026-01-01 00:51"))
    (should (equal "2026-01-01T01:08" (omacs-sched-time-test--slot rule "UTC" "2026-01-01T00:51")))
    (should (equal "2026-01-01T01:25" (omacs-sched-time-test--slot rule "UTC" "2026-01-01T01:09")))
    (should (equal "2026-01-01T01:08" (omacs-sched-time-test--slot rule "UTC" "2026-01-01T01:09" t)))))

(ert-deftest omacs-sched-time-test-anchored-dst-fold-and-gap ()
  (pcase-dolist (`(,zone ,_ ,spring-bound ,after-gap ,_ ,fall-bound ,first ,second-bound
                       ,next-day ,spring-anchor ,elapsed ,fall-anchor ,_) omacs-sched-time-test--dst-cases)
    (let ((fall (concat "every 1d from " fall-anchor)))
      (should (equal after-gap (omacs-sched-time-test--slot (concat "every 1d from " spring-anchor)
                                                           zone spring-bound)))
      (should (equal elapsed (omacs-sched-time-test--slot (concat "every 24h from " spring-anchor)
                                                         zone spring-bound)))
      (should (equal first (omacs-sched-time-test--slot fall zone fall-bound)))
      (should (equal first (omacs-sched-time-test--slot fall zone second-bound t)))
      (should (equal next-day (omacs-sched-time-test--slot fall zone second-bound))))))

(ert-deftest omacs-sched-time-test-next-and-latest-invariants ()
  (dolist (rule '("every 3d from 2026-01-01 02:30" "every 3h from 2026-01-01 02:30"
                  "every 1mo from 2026-01-31 02:30" "cron 0,30 1-3 * * *"))
    (let ((schedule (omacs-sched-time-parse rule "Europe/Berlin")))
      (dolist (date '("2026-03-28T05:00" "2026-03-29T01:30" "2026-10-25T00:45" "2026-10-25T01:00"))
        (let* ((bound (omacs-sched-time-test--time date))
               (next (omacs-sched-time-next schedule bound))
               (latest (omacs-sched-time-latest schedule bound)))
          (should (> next bound))
          (should (<= latest bound))
          (should (= next (omacs-sched-time-next schedule latest)))
          (should (= next (omacs-sched-time-latest schedule next))))))))

(provide 'omacs-sched-time-test)
;;; omacs-sched-time-test.el ends here
