;;; omacs-sched-time.el --- Scheduled task times  -*- lexical-binding: t; -*-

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

;; Parse task schedules and find their slots without reading the clock.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'calendar)

(define-error 'omacs-sched-time-error "Invalid schedule")

(cl-defstruct omacs-sched-time-schedule
  "A parsed task schedule."
  kind zone anchor wall n unit cron)

(cl-defstruct omacs-sched-time-cron
  "The field values of a parsed cron schedule."
  minutes hours days months weekdays dom-star dow-star)

(defun omacs-sched-time--error (field format-string &rest args)
  "Signal an error naming FIELD and formatting FORMAT-STRING with ARGS."
  (signal 'omacs-sched-time-error
          (list (concat field ": " (apply #'format format-string args)))))

(defun omacs-sched-time-zone-p (zone)
  "Return non-nil if ZONE names UTC or an installed IANA time zone."
  (or (equal zone "UTC")
      (and (stringp zone)
           (string-match-p
            (rx string-start (+ (any "A-Za-z0-9_+-"))
                (* "/" (+ (any "A-Za-z0-9_+-"))) string-end)
            zone)
           (not (member zone '("localtime" "posixrules")))
           (not (string-prefix-p "posix/" zone))
           (not (string-prefix-p "right/" zone))
           (let ((file (expand-file-name zone "/usr/share/zoneinfo/")))
             (condition-case nil
                 (when (file-regular-p file)
                   (with-temp-buffer
                     (set-buffer-multibyte nil)
                     (insert-file-contents-literally file nil 0 4)
                     (equal (buffer-string) "TZif")))
               (file-error nil))))))

(defconst omacs-sched-time--date-pattern
  (rx (group-n 1 (= 4 digit)) "-" (group-n 2 (= 2 digit)) "-"
      (group-n 3 (= 2 digit)))
  "Match the year, month and day of a schedule time.")

(defconst omacs-sched-time--clock-pattern
  (rx (group-n 4 (= 2 digit)) ":" (group-n 5 (= 2 digit)))
  "Match the hour and minute of a schedule time.")

(defun omacs-sched-time--parse-wall (text field)
  "Parse TEXT as a wall time (SEC MIN HOUR DAY MONTH YEAR) for FIELD."
  (unless (or (string-match (concat "\\`" omacs-sched-time--date-pattern " "
                                   omacs-sched-time--clock-pattern "\\'") text)
              (string-match (concat "\\`\\[" omacs-sched-time--date-pattern
                                   "\\(?: [[:alpha:].]+\\)? "
                                   omacs-sched-time--clock-pattern "\\]\\'") text))
    (omacs-sched-time--error field "expected YYYY-MM-DD HH:MM or [YYYY-MM-DD Tue HH:MM]"))
  (let ((year (string-to-number (match-string 1 text)))
        (month (string-to-number (match-string 2 text)))
        (day (string-to-number (match-string 3 text)))
        (hour (string-to-number (match-string 4 text)))
        (minute (string-to-number (match-string 5 text))))
    (unless (and (> year 0) (<= 1 month 12)
                 (<= 1 day (calendar-last-day-of-month month year))
                 (<= 0 hour 23) (<= 0 minute 59))
      (omacs-sched-time--error field "invalid date or clock time %s" text))
    (list 0 minute hour day month year)))

(defun omacs-sched-time--wall-matches-p (wall time zone)
  "Return non-nil if TIME in ZONE round-trips to WALL."
  (cl-loop for expected in wall for actual in (decode-time time zone 'integer)
           always (= expected actual)))

(defun omacs-sched-time--instant (wall zone)
  "Return the first instant for WALL in ZONE, or nil for a gap."
  (let ((nominal (time-convert (encode-time (append wall '(nil nil t))) 'integer)))
    (if (equal zone "UTC")
        nominal
      ;; Offsets on either side of the nominal time cover changes where both
      ;; sides have the same DST flag. Try the larger offset (earlier time) first.
      (let* ((before (decoded-time-zone (decode-time (- nominal 86400) zone)))
             (after (decoded-time-zone (decode-time (+ nominal 86400) zone)))
             (first (- nominal (max before after)))
             (second (- nominal (min before after))))
        (cond ((omacs-sched-time--wall-matches-p wall first zone) first)
              ((and (/= first second)
                    (omacs-sched-time--wall-matches-p wall second zone))
               second))))))

(defun omacs-sched-time--parse-anchor (wall zone field)
  "Resolve WALL in ZONE, or signal an error naming FIELD for a gap."
  (or (omacs-sched-time--instant wall zone)
      (omacs-sched-time--error field "does not exist in %s" (or zone "the host local zone"))))

(defun omacs-sched-time--cron-field (text minimum maximum field)
  "Parse TEXT into sorted cron values from MINIMUM to MAXIMUM for FIELD."
  (let (values)
    (dolist (item (split-string text "," nil))
      (unless (string-match
               (rx string-start (or (group-n 1 "*")
                                    (seq (group-n 2 (+ digit))
                                         (optional "-" (group-n 3 (+ digit)))))
                   (optional "/" (group-n 4 (+ digit))) string-end)
               item)
        (omacs-sched-time--error field "invalid item %S" item))
      (let* ((star (match-string 1 item))
             (start (if star minimum (string-to-number (match-string 2 item))))
             (end (match-string 3 item))
             (step-text (match-string 4 item))
             (stop (cond (star maximum) (end (string-to-number end)) (t start)))
             (step (if step-text (string-to-number step-text) 1)))
        (unless (and (<= minimum start stop maximum)
                     (<= 1 step (1+ (- maximum minimum)))
                     (or (not step-text) star end)
                     (or (not star) (equal item text)))
          (omacs-sched-time--error field "invalid range, step, or wildcard in %s" item))
        (cl-loop for value from start to stop by step do (push value values))))
    (sort (delete-dups values) #'<)))

(defun omacs-sched-time--parse-cron (text)
  "Parse the five numeric cron fields in TEXT."
  (pcase (split-string text "[ \t]+" t)
    (`(,minute ,hour ,dom ,month ,dow)
     (let* ((minutes (omacs-sched-time--cron-field minute 0 59 "Cron minute"))
            (hours (omacs-sched-time--cron-field hour 0 23 "Cron hour"))
            (days (omacs-sched-time--cron-field dom 1 31 "Cron day-of-month"))
            (months (omacs-sched-time--cron-field month 1 12 "Cron month"))
            (weekdays (omacs-sched-time--cron-field dow 0 7 "Cron day-of-week"))
            (dom-star (string-prefix-p "*" dom))
            (dow-star (string-prefix-p "*" dow)))
       (when (and (or dom-star dow-star)
                  (not (cl-some (lambda (m)
                                  (<= (car days) (calendar-last-day-of-month m 2000)))
                                months)))
         (omacs-sched-time--error "Cron day-of-month" "never occurs in the selected months"))
       (when (memq 7 weekdays)
         (setq weekdays (delq 7 weekdays))
         (unless (eq (car weekdays) 0)
           (push 0 weekdays)))
       (make-omacs-sched-time-cron :minutes minutes :hours hours :days days :months months
                                  :weekdays weekdays :dom-star dom-star :dow-star dow-star)))
    (_ (omacs-sched-time--error "Cron fields" "expected five numeric fields"))))

(defun omacs-sched-time--parse-interval (text zone)
  "Parse interval expression TEXT in ZONE."
  (unless (string-match (rx string-start (group (+ digit)) (group (* alpha))
                           " from " (group (+ nonl)) string-end) text)
    (omacs-sched-time--error "Interval" "expected every N UNIT from TIME"))
  (let ((count (string-to-number (match-string 1 text)))
        (unit (intern-soft (match-string 2 text)))
        (anchor-text (match-string 3 text)))
    (unless (> count 0)
      (omacs-sched-time--error "Interval count" "expected a positive integer"))
    (unless (memq unit '(m h d w mo))
      (omacs-sched-time--error "Interval unit" "expected m, h, d, w or mo"))
    (let* ((wall (omacs-sched-time--parse-wall anchor-text "Interval anchor"))
           (anchor (omacs-sched-time--parse-anchor wall zone "Interval anchor")))
      (make-omacs-sched-time-schedule :kind 'interval :zone zone :anchor anchor
                                     :wall wall :n count :unit unit))))

(defun omacs-sched-time-parse (rule &optional zone)
  "Parse schedule RULE in ZONE, defaulting to the host local time zone.
Signal `omacs-sched-time-error' for an invalid rule or zone."
  (unless (or (null zone) (omacs-sched-time-zone-p zone))
    (omacs-sched-time--error "Zone" "expected UTC or an installed IANA zone, got %S" zone))
  (save-match-data
    (let ((case-fold-search nil))
      (cond
       ((equal rule "manual")
        (make-omacs-sched-time-schedule :kind 'manual :zone zone))
       ((or (equal rule "once") (string-prefix-p "once " rule))
        (let* ((text (substring rule (min (length rule) 5)))
               (wall (omacs-sched-time--parse-wall text "Once time"))
               (anchor (omacs-sched-time--parse-anchor wall zone "Once time")))
          (make-omacs-sched-time-schedule :kind 'once :zone zone :anchor anchor)))
       ((or (equal rule "cron") (string-prefix-p "cron " rule))
        (let ((cron (omacs-sched-time--parse-cron (substring rule (min (length rule) 5)))))
          (make-omacs-sched-time-schedule :kind 'cron :zone zone :cron cron)))
       ((string-prefix-p "every " rule)
        (omacs-sched-time--parse-interval (substring rule 6) zone))
       (t (omacs-sched-time--error "Schedule" "expected manual, once, cron or every"))))))

(defun omacs-sched-time--civil (day)
  "Convert absolute Gregorian DAY to (DAY MONTH YEAR)."
  (pcase-let ((`(,month ,date ,year) (calendar-gregorian-from-absolute day)))
    (list date month year)))

(defun omacs-sched-time--day (wall)
  "Return the absolute Gregorian day of WALL."
  (calendar-absolute-from-gregorian
   (list (nth 4 wall) (nth 3 wall) (nth 5 wall))))

(defun omacs-sched-time--month (wall)
  "Return the absolute month number of WALL."
  (+ (* 12 (nth 5 wall)) (1- (nth 4 wall))))

(defconst omacs-sched-time--first-day (calendar-absolute-from-gregorian '(1 1 1))
  "The first calendar day expressible by a schedule timestamp.")

(defconst omacs-sched-time--last-day (calendar-absolute-from-gregorian '(12 31 9999))
  "The last calendar day expressible by a schedule timestamp.")

(defconst omacs-sched-time--last-month (+ (* 12 9999) 11)
  "The last calendar month expressible by a schedule timestamp.")

(defconst omacs-sched-time--last-second
  (time-convert (encode-time '(59 59 23 31 12 9999 nil nil t)) 'integer)
  "The last UTC second expressible by a schedule timestamp.")

(defun omacs-sched-time--bound-wall (bound zone reverse)
  "Decode BOUND in ZONE for a search, backwards if REVERSE is non-nil."
  (let ((wall (decode-time bound zone 'integer)))
    (if (or (not reverse) (equal zone "UTC"))
        wall
      ;; In a fold's second pass, later wall times may already have occurred
      ;; in its first pass. Extend the search using the first pass's offset.
      (let ((first (omacs-sched-time--instant (cl-subseq wall 0 6) zone)))
        (if (and first (< first bound))
            (decode-time bound (+ (decoded-time-zone wall) (- bound first)) 'integer)
          wall)))))

(defun omacs-sched-time--in-range-p (slot bound reverse)
  "Return non-nil if SLOT is after BOUND, or at or before it if REVERSE."
  (and slot (if reverse (<= slot bound) (> slot bound))))

(defun omacs-sched-time--cron-day-p (cron day month year)
  "Return non-nil if CRON matches DAY, MONTH and YEAR."
  (and (memq month (omacs-sched-time-cron-months cron))
       (let ((dom (memq day (omacs-sched-time-cron-days cron)))
             (dow (memq (calendar-day-of-week (list month day year))
                        (omacs-sched-time-cron-weekdays cron))))
         (if (or (omacs-sched-time-cron-dom-star cron)
                 (omacs-sched-time-cron-dow-star cron))
             (and dom dow)
           (or dom dow)))))

(defun omacs-sched-time--cron-search (cron bound zone reverse)
  "Find the next CRON slot after BOUND in ZONE, or the latest if REVERSE."
  (let* ((wall (omacs-sched-time--bound-wall bound zone reverse))
         (day (omacs-sched-time--day wall))
         (clock (+ (* 60 (decoded-time-hour wall)) (decoded-time-minute wall)))
         (hours (omacs-sched-time-cron-hours cron))
         (minutes (omacs-sched-time-cron-minutes cron))
         (direction (if reverse -1 1)))
    (when reverse
      (setq hours (reverse hours)
            minutes (reverse minutes)))
    ;; The calendar fields recur over a full Gregorian cycle.
    (catch 'slot
      (cl-loop repeat 146098
               for date = (if reverse (min day omacs-sched-time--last-day)
                            (max day omacs-sched-time--first-day)) then (+ date direction)
               while (<= omacs-sched-time--first-day date omacs-sched-time--last-day)
               do (pcase-let ((`(,d ,m ,y) (omacs-sched-time--civil date)))
                    (when (omacs-sched-time--cron-day-p cron d m y)
                      (dolist (hour hours)
                        (dolist (minute minutes)
                          (let ((clock-minute (+ (* 60 hour) minute)))
                            (when (or (/= date day)
                                      (if reverse (<= clock-minute clock) (> clock-minute clock)))
                              (let ((slot (omacs-sched-time--instant (list 0 minute hour d m y) zone)))
                                (when (omacs-sched-time--in-range-p slot bound reverse)
                                  (throw 'slot slot)))))))))))))

(defun omacs-sched-time--month-civil (index anchor-day)
  "Convert month INDEX to (DAY MONTH YEAR), clamping ANCHOR-DAY."
  (let ((year (/ index 12))
        (month (1+ (% index 12))))
    (list (min anchor-day (calendar-last-day-of-month month year)) month year)))

(defun omacs-sched-time--calendar-search (schedule bound reverse)
  "Find the next calendar slot of SCHEDULE after BOUND, or the latest if REVERSE."
  (let* ((zone (omacs-sched-time-schedule-zone schedule))
         (anchor-wall (omacs-sched-time-schedule-wall schedule))
         (wall (omacs-sched-time--bound-wall bound zone reverse))
         (unit (omacs-sched-time-schedule-unit schedule))
         (months (eq unit 'mo))
         (stride (* (omacs-sched-time-schedule-n schedule) (if (eq unit 'w) 7 1)))
         (start (if months (omacs-sched-time--month anchor-wall)
                  (omacs-sched-time--day anchor-wall)))
         (position (if months (omacs-sched-time--month wall) (omacs-sched-time--day wall)))
         (end (if months omacs-sched-time--last-month omacs-sched-time--last-day))
         (guess (+ start (* stride (floor (- (min position end) start) stride))))
         (clock (cl-subseq anchor-wall 0 3)))
    ;; Only a wall time skipped by a clock change can require a third candidate.
    (cl-loop repeat 3662
             for index = (if reverse guess (max start guess))
             then (+ index (if reverse (- stride) stride))
             while (<= start index end)
             for civil = (if months (omacs-sched-time--month-civil index (nth 3 anchor-wall))
                           (omacs-sched-time--civil index))
             for slot = (omacs-sched-time--instant (append clock civil) zone)
             when (omacs-sched-time--in-range-p slot bound reverse) return slot)))

(defun omacs-sched-time--elapsed-search (schedule bound reverse)
  "Find the next elapsed slot of SCHEDULE after BOUND, or the latest if REVERSE."
  (let* ((anchor (omacs-sched-time-schedule-anchor schedule))
         (step (* (omacs-sched-time-schedule-n schedule)
                  (if (eq (omacs-sched-time-schedule-unit schedule) 'h) 3600 60)))
         (index (floor (- (min bound omacs-sched-time--last-second) anchor) step))
         (slot (+ anchor (* step (if reverse index (max 0 (1+ index)))))))
    (when (<= anchor slot omacs-sched-time--last-second)
      slot)))

(defun omacs-sched-time--search (schedule time reverse)
  "Find the next slot of SCHEDULE after TIME, or the latest if REVERSE."
  (unless time
    (omacs-sched-time--error "Time" "expected a concrete timestamp"))
  ;; All slots are integer seconds; flooring TIME preserves both comparisons.
  (let ((bound (time-convert time 'integer)))
    (pcase (omacs-sched-time-schedule-kind schedule)
      ('once (let ((slot (omacs-sched-time-schedule-anchor schedule)))
               (when (omacs-sched-time--in-range-p slot bound reverse)
                 slot)))
      ('cron (omacs-sched-time--cron-search (omacs-sched-time-schedule-cron schedule)
                                          bound (omacs-sched-time-schedule-zone schedule) reverse))
      ('interval (if (memq (omacs-sched-time-schedule-unit schedule) '(m h))
                     (omacs-sched-time--elapsed-search schedule bound reverse)
                   (omacs-sched-time--calendar-search schedule bound reverse))))))

(defun omacs-sched-time-next (schedule time)
  "Return the integer slot of SCHEDULE strictly after TIME, or nil.
TIME is a concrete Lisp timestamp."
  (omacs-sched-time--search schedule time nil))

(defun omacs-sched-time-latest (schedule time)
  "Return the integer slot of SCHEDULE at or before TIME, or nil.
TIME is a concrete Lisp timestamp."
  (omacs-sched-time--search schedule time t))

(provide 'omacs-sched-time)
;;; omacs-sched-time.el ends here
