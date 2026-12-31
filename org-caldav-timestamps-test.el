;;; org-caldav-timestamps-test.el --- Tests of the timestamps of events  -*- lexical-binding: t; -*-
;; Copyright, authorship, license: see org-caldav.el.

;; Run them from the org-caldav directory:
;;   emacs -Q --batch -L . -l org-caldav-timestamps-test.el --eval '(ert-run-tests-batch-and-exit "^org-caldav-timestamps-")'

(require 'ert)
(require 'cl-lib)
(require 'org-caldav)

;; As rules, because Windows does not know the names of time zones.
(defconst org-caldav-timestamps-test-zones
  '((los-angeles . "PST8PDT,M3.2.0,M11.1.0")
    (london . "GMT0BST,M3.5.0/1,M10.5.0")
    (utc . "UTC0"))
  "Values for the variable TZ of the environment.")

(defmacro org-caldav-timestamps-test-in (zone &rest body)
  "Run BODY with the local time zone ZONE.
ZONE is from `org-caldav-timestamps-test-zones'."
  (declare (indent 1) (debug t))
  (let ((before (make-symbol "before")))
    `(let ((,before (getenv "TZ")))
       (unwind-protect
           (progn
             (setenv "TZ" (alist-get ,zone org-caldav-timestamps-test-zones))
             ,@body)
         (setenv "TZ" ,before)))))

(defun org-caldav-timestamps-test-skip-without-london ()
  "Skip the test where London gets the clock changes of the United States.
Windows does this, as it uses only the start of a rule."
  (org-caldav-timestamps-test-in 'london
    (unless (eql 0 (car (current-time-zone (encode-time 0 0 12 20 3 2027 t))))
      (ert-skip "No clock changes of London"))))

(defconst org-caldav-timestamps-test-vtimezones
  (mapconcat
   (pcase-lambda (`(,id ,standard ,daylight ,start ,end))
     (concat "BEGIN:VTIMEZONE\nTZID:" id "\n"
             "BEGIN:DAYLIGHT\nTZOFFSETFROM:" standard "\nTZOFFSETTO:" daylight "\n" start
             "END:DAYLIGHT\n"
             "BEGIN:STANDARD\nTZOFFSETFROM:" daylight "\nTZOFFSETTO:" standard "\n" end
             "END:STANDARD\nEND:VTIMEZONE\n"))
   '(("America/Los_Angeles" "-0800" "-0700"
      "DTSTART:19700308T020000\nRRULE:FREQ=YEARLY;BYMONTH=3;BYDAY=2SU\n"
      "DTSTART:19701101T020000\nRRULE:FREQ=YEARLY;BYMONTH=11;BYDAY=1SU\n")
     ("Europe/London" "+0000" "+0100"
      "DTSTART:19700329T010000\nRRULE:FREQ=YEARLY;BYMONTH=3;BYDAY=-1SU\n"
      "DTSTART:19701025T020000\nRRULE:FREQ=YEARLY;BYMONTH=10;BYDAY=-1SU\n"))
   "")
  "The time zones that the events of these tests name.")

(defun org-caldav-timestamps-test-ics (uid lines &rest instances)
  "Return the event UID as iCalendar text, with the time zones.
LINES are its properties, separated by spaces.  Each of INSTANCES has
the properties of a moved instance."
  (concat "BEGIN:VCALENDAR\nVERSION:2.0\n" org-caldav-timestamps-test-vtimezones
          (mapconcat (lambda (lines)
                       (concat "BEGIN:VEVENT\nUID:" uid "\nDTSTAMP:20260101T000000Z\nSUMMARY:Meeting\n"
                               (string-replace " " "\n" lines) "\nEND:VEVENT\n"))
                     (cons lines instances) "")
          "END:VCALENDAR\n"))

(defun org-caldav-timestamps-test-import (&rest event)
  "Import EVENT, and return its timestamps in Org without the angle brackets.
EVENT is as for `org-caldav-timestamps-test-ics', without the UID."
  (let* ((directory (file-name-as-directory (make-temp-file "org-caldav-test" t)))
         (org-caldav-inbox (expand-file-name "inbox.org" directory))
         (org-caldav-debug-level 0)
         (org-id-locations-file (expand-file-name "ids" directory))
         (org-id-locations (make-hash-table :test #'equal))
         (org-caldav-sync-result nil)
         (ics (generate-new-buffer " *org-caldav-test*")))
    (with-current-buffer ics
      (insert (apply #'org-caldav-timestamps-test-ics "a@x" event)))
    (write-region "" nil org-caldav-inbox nil 'silent)
    (with-current-buffer (find-file-noselect org-caldav-inbox)
      (unwind-protect
          (progn
            (cl-letf (((symbol-function 'org-caldav-get-event) (lambda (&rest _) ics))
                      ((symbol-function 'message) #'ignore))
              (org-caldav--update-event-in-org (list "a@x" nil "1" 0 'new-in-cal) 1 1))
            (let (timestamps)
              (goto-char (point-min))
              (while (re-search-forward "^\\(?:<\\(.*\\)>\\|\\[.*\\]\\|[A-Z]+: [[<].*\\)$" nil t)
                (push (or (match-string-no-properties 1) (match-string-no-properties 0))
                      timestamps))
              (nreverse timestamps)))
        (set-buffer-modified-p nil)
        (kill-buffer)
        (kill-buffer ics)
        (delete-directory directory t)))))

(defun org-caldav-timestamps-test-year (offset)
  "Return the current year plus OFFSET."
  (+ offset (decoded-time-year (decode-time))))

;;; A change of the clocks

(ert-deftest org-caldav-timestamps-clock-change ()
  "The instances after a clock change start at the hour of the event."
  (org-caldav-timestamps-test-in 'los-angeles
    (should (equal (org-caldav-timestamps-test-import
                    "DTSTART;TZID=America/Los_Angeles:20270304T080000 DTEND;TZID=America/Los_Angeles:20270304T083000 RRULE:FREQ=WEEKLY;UNTIL=20270326T065959Z")
                   '("2027-03-04 Thu 08:00-08:30" "2027-03-11 Thu 08:00-08:30"
                     "2027-03-18 Thu 08:00-08:30" "2027-03-25 Thu 08:00-08:30")))
    (should (equal (org-caldav-timestamps-test-import
                    "DTSTART;TZID=America/Los_Angeles:20271029T080000 DTEND;TZID=America/Los_Angeles:20271029T083000 RRULE:FREQ=WEEKLY;COUNT=3")
                   '("2027-10-29 Fri 08:00-08:30" "2027-11-05 Fri 08:00-08:30"
                     "2027-11-12 Fri 08:00-08:30")))
    (should (equal (org-caldav-timestamps-test-import
                    "DTSTART;TZID=America/Los_Angeles:20270108T080000 DTEND;TZID=America/Los_Angeles:20270108T083000 RRULE:FREQ=MONTHLY;BYDAY=2FR;COUNT=4")
                   '("2027-01-08 Fri 08:00-08:30" "2027-02-12 Fri 08:00-08:30"
                     "2027-03-12 Fri 08:00-08:30" "2027-04-09 Fri 08:00-08:30")))))

(ert-deftest org-caldav-timestamps-clock-change-repeater ()
  "The repeater after a canceled instance starts at the hour of the event."
  (org-caldav-timestamps-test-in 'los-angeles
    (should (equal (org-caldav-timestamps-test-import
                    "DTSTART;TZID=America/Los_Angeles:20271020T090000 DTEND;TZID=America/Los_Angeles:20271020T093000 RRULE:FREQ=WEEKLY EXDATE;TZID=America/Los_Angeles:20271110T090000")
                   '("2027-10-20 Wed 09:00-09:30" "2027-10-27 Wed 09:00-09:30"
                     "2027-11-03 Wed 09:00-09:30" "2027-11-17 Wed 09:00-09:30 +1w")))))

(ert-deftest org-caldav-timestamps-other-zone ()
  "Local hours move while the organizer's clocks are out of step."
  (org-caldav-timestamps-test-in 'los-angeles
    (should (equal (org-caldav-timestamps-test-import
                    "DTSTART;TZID=Europe/London:20270304T160000 DTEND;TZID=Europe/London:20270304T163000 RRULE:FREQ=WEEKLY;UNTIL=20270402T000000Z")
                   '("2027-03-04 Thu 08:00-08:30" "2027-03-11 Thu 08:00-08:30"
                     "2027-03-18 Thu 09:00-09:30" "2027-03-25 Thu 09:00-09:30"
                     "2027-04-01 Thu 08:00-08:30"))))
  (org-caldav-timestamps-test-skip-without-london)
  (org-caldav-timestamps-test-in 'london
    (should (equal (org-caldav-timestamps-test-import
                    "DTSTART;TZID=America/Los_Angeles:20271021T080000 DTEND;TZID=America/Los_Angeles:20271021T083000 RRULE:FREQ=WEEKLY;COUNT=4")
                   '("2027-10-21 Thu 16:00-16:30" "2027-10-28 Thu 16:00-16:30"
                     "2027-11-04 Thu 15:00-15:30" "2027-11-11 Thu 16:00-16:30")))))

(defun org-caldav-timestamps-test-hours (timestamps)
  "Return the instances that TIMESTAMPS give until the end of next year.
Each is a date with an hour.  Repeaters must be for each week."
  (let ((end (format "%d-" (org-caldav-timestamps-test-year 2)))
        instances)
    (dolist (timestamp timestamps)
      (let ((instance (concat (substring timestamp 0 11) (substring timestamp 15 20)))
            (repeats (string-suffix-p " +1w" timestamp)))
        (should (or repeats (not (string-search "+" timestamp))))
        (while (and instance (string< instance end))
          (push instance instances)
          (setq instance
                (when repeats
                  (pcase-let ((`(,_ ,minute ,hour ,day ,month ,year . ,_)
                               (parse-time-string instance)))
                    (format-time-string
                     "%F %H:%M" (encode-time 0 minute hour (+ 7 day) month year))))))))
    (sort instances #'string<)))

(ert-deftest org-caldav-timestamps-other-zone-repeater ()
  "Until the end of next year, a series without an end has the right hours."
  (org-caldav-timestamps-test-skip-without-london)
  (org-caldav-timestamps-test-in 'los-angeles
    (let* ((year (org-caldav-timestamps-test-year 0))
           ;; While only the clocks in Los Angeles have changed.
           (start (encode-time 0 0 16 20 3 year (alist-get 'london org-caldav-timestamps-test-zones)))
           (timestamps
            (org-caldav-timestamps-test-import
             (format "DTSTART;TZID=Europe/London:%d0320T160000 DTEND;TZID=Europe/London:%d0320T170000 RRULE:FREQ=WEEKLY"
                     year year)))
           expected)
      (dotimes (week 100)
        (let ((time (encode-time 0 0 16 (+ 20 (* 7 week)) 3 year
                                 (alist-get 'london org-caldav-timestamps-test-zones))))
          (when (< (string-to-number (format-time-string "%Y" time)) (+ 2 year))
            (push (format-time-string "%F %H:%M" time) expected))))
      (should (equal "09:00" (format-time-string "%H:%M" start)))
      (should (string-match-p " 09:00-10:00\\'" (car timestamps)))
      (should (string-match-p " 08:00-09:00 \\+1w\\'" (car (last timestamps))))
      (should (equal (org-caldav-timestamps-test-hours timestamps) (nreverse expected)))
      ;; Where the clocks change with those of the event, a repeater is enough.
      (org-caldav-timestamps-test-in 'london
        (should (equal (org-caldav-timestamps-test-import
                        "DTSTART;TZID=Europe/London:20270320T160000 DTEND;TZID=Europe/London:20270320T170000 RRULE:FREQ=WEEKLY")
                       '("2027-03-20 Sat 16:00-17:00 +1w")))))))

(ert-deftest org-caldav-timestamps-own-entry ()
  "The repeater of an entry that comes from Org stays."
  (org-caldav-timestamps-test-in 'los-angeles
    (let ((event '((start-d . "20 3 2027") (start-t . "09:00")
                   (end-d . "20 3 2027") (end-t . "10:00")
                   (clock 0 0 16 20 3 2027 nil -1 nil) (zone . t)
                   (rrule-props (FREQ "WEEKLY")))))
      (should (equal (org-caldav--event-timestamps event nil nil t)
                     '("<2027-03-20 Sat 09:00-10:00 +1w>")))
      (should (< 1 (length (org-caldav--event-timestamps event)))))))

;;; Days

(ert-deftest org-caldav-timestamps-midnight ()
  "An instance has two dates in Org when it ends on the next day here."
  (let ((event "DTSTART;TZID=Europe/London:20270304T073000 DTEND;TZID=Europe/London:20270304T083000 RRULE:FREQ=WEEKLY;COUNT=4"))
    (org-caldav-timestamps-test-in 'los-angeles
      (should (equal (org-caldav-timestamps-test-import event)
                     '("2027-03-03 Wed 23:30>--<2027-03-04 Thu 00:30"
                       "2027-03-10 Wed 23:30>--<2027-03-11 Thu 00:30"
                       "2027-03-18 Thu 00:30-01:30"
                       "2027-03-25 Thu 00:30-01:30"))))
    (org-caldav-timestamps-test-skip-without-london)
    (org-caldav-timestamps-test-in 'london
      (should (equal (org-caldav-timestamps-test-import event)
                     '("2027-03-04 Thu 07:30-08:30" "2027-03-11 Thu 07:30-08:30"
                       "2027-03-18 Thu 07:30-08:30" "2027-03-25 Thu 07:30-08:30"))))))

(ert-deftest org-caldav-timestamps-changes-near-midnight ()
  "Moved and canceled instances count on their day in the zone of the event."
  (org-caldav-timestamps-test-in 'los-angeles
    ;; March 3, 10, 17 and 24 here.
    (let ((event "DTSTART;TZID=Europe/London:20270304T013000 DTEND;TZID=Europe/London:20270304T023000 RRULE:FREQ=WEEKLY;COUNT=4"))
      (dolist (canceled '("EXDATE;TZID=Europe/London:20270311T013000" "EXDATE:20270311T013000Z"
                          "EXDATE;TZID=America/Los_Angeles:20270310T173000"
                          "EXDATE;VALUE=DATE:20270311"))
        (should (equal (org-caldav-timestamps-test-import (concat event " " canceled))
                       '("2027-03-03 Wed 17:30-18:30" "2027-03-17 Wed 18:30-19:30"
                         "2027-03-24 Wed 18:30-19:30"))))
      (dolist (moved '("RECURRENCE-ID;TZID=Europe/London:20270318T013000" "RECURRENCE-ID:20270318T013000Z"))
        (should (equal (org-caldav-timestamps-test-import
                        event (concat moved " DTSTART:20270319T160000Z DTEND:20270319T170000Z"))
                       '("2027-03-03 Wed 17:30-18:30" "2027-03-10 Wed 17:30-18:30"
                         "2027-03-19 Fri 09:00-10:00" "2027-03-24 Wed 18:30-19:30")))))
    ;; The last change is not after the instance that it cancels.
    (should (equal (org-caldav-timestamps-test-import
                    "DTSTART;TZID=America/Los_Angeles:20270601T080000 DTEND;TZID=America/Los_Angeles:20270601T090000 RRULE:FREQ=WEEKLY EXDATE:20270608T150000Z")
                   '("2027-06-01 Tue 08:00-09:00" "2027-06-15 Tue 08:00-09:00 +1w"))))
  (org-caldav-timestamps-test-in 'london
    (should (equal (org-caldav-timestamps-test-import
                    "DTSTART;TZID=America/Los_Angeles:20270601T080000 DTEND;TZID=America/Los_Angeles:20270601T090000 RRULE:FREQ=WEEKLY;COUNT=3 EXDATE;TZID=America/Los_Angeles:20270615T080000")
                   '("2027-06-01 Tue 16:00-17:00" "2027-06-08 Tue 16:00-17:00")))))

(ert-deftest org-caldav-timestamps-canceled-instances ()
  "Each canceled instance goes, on lines of their own or on the same one."
  (org-caldav-timestamps-test-in 'los-angeles
    (dolist (canceled '("EXDATE;TZID=America/Los_Angeles:20270308T080000 EXDATE;TZID=America/Los_Angeles:20270315T080000"
                        "EXDATE;TZID=America/Los_Angeles:20270308T080000,20270315T080000"))
      (should (equal (org-caldav-timestamps-test-import
                      (concat "DTSTART;TZID=America/Los_Angeles:20270301T080000 DURATION:PT30M RRULE:FREQ=WEEKLY;COUNT=4 "
                              canceled))
                     '("2027-03-01 Mon 08:00-08:30" "2027-03-22 Mon 08:00-08:30"))))))

(ert-deftest org-caldav-timestamps-until ()
  "The time at which a series ends is one of the event's time zone."
  (org-caldav-timestamps-test-in 'los-angeles
    (dolist (until '("20270311T013000Z" "20270311T013000" "20270311"))
      (should (equal (org-caldav-timestamps-test-import
                      (concat "DTSTART;TZID=Europe/London:20270304T013000 DTEND;TZID=Europe/London:20270304T023000 RRULE:FREQ=WEEKLY;UNTIL=" until))
                     '("2027-03-03 Wed 17:30-18:30" "2027-03-10 Wed 17:30-18:30"))))
    (dolist (until '("20270311T012959Z" "20270311T012959" "20270310"))
      (should (equal (org-caldav-timestamps-test-import
                      (concat "DTSTART;TZID=Europe/London:20270304T013000 DTEND;TZID=Europe/London:20270304T023000 RRULE:FREQ=WEEKLY;UNTIL=" until))
                     '("2027-03-03 Wed 17:30-18:30"))))
    ;; Google ends a series with the day of the organizer.
    (should (equal (org-caldav-timestamps-test-import
                    "DTSTART;TZID=America/Los_Angeles:20270305T200000 DTEND;TZID=America/Los_Angeles:20270305T210000 RRULE:FREQ=WEEKLY;UNTIL=20270320T065959Z")
                   '("2027-03-05 Fri 20:00-21:00" "2027-03-12 Fri 20:00-21:00"
                     "2027-03-19 Fri 20:00-21:00")))))

(ert-deftest org-caldav-timestamps-all-day ()
  "Days are the same in each time zone, and each instance has all of them."
  (dolist (zone '(los-angeles london utc))
    (org-caldav-timestamps-test-in zone
      (should (equal (org-caldav-timestamps-test-import
                      "DTSTART;VALUE=DATE:20270312 DTEND;VALUE=DATE:20270313 RRULE:FREQ=DAILY;UNTIL=20270315 EXDATE;VALUE=DATE:20270313")
                     '("2027-03-12 Fri" "2027-03-14 Sun" "2027-03-15 Mon")))
      (should (equal (org-caldav-timestamps-test-import
                      "DTSTART;VALUE=DATE:20270308 DTEND;VALUE=DATE:20270313 RRULE:FREQ=WEEKLY;COUNT=2")
                     '("2027-03-08 Mon>--<2027-03-12 Fri" "2027-03-15 Mon>--<2027-03-19 Fri")))
      (should (equal (org-caldav-timestamps-test-import
                      "DTSTART;VALUE=DATE:20270312 DTEND;VALUE=DATE:20270313 RRULE:FREQ=YEARLY")
                     '("2027-03-12 Fri +1y"))))))

(ert-deftest org-caldav-timestamps-months ()
  "A monthly series stays on its day, and leaves out a month without it."
  (org-caldav-timestamps-test-in 'los-angeles
    (cl-flet ((dates (start rule)
                (mapcar (lambda (timestamp) (substring timestamp 0 14))
                        (org-caldav-timestamps-test-import
                         (format "DTSTART;TZID=America/Los_Angeles:%sT080000 DTEND;TZID=America/Los_Angeles:%sT083000 RRULE:%s"
                                 start start rule)))))
      (should (equal (dates "20270131" "FREQ=MONTHLY;COUNT=3")
                     '("2027-01-31 Sun" "2027-03-31 Wed" "2027-05-31 Mon")))
      (should (equal (dates "20270129" "FREQ=MONTHLY;BYDAY=-1FR;COUNT=3")
                     '("2027-01-29 Fri" "2027-02-26 Fri" "2027-03-26 Fri")))
      (should (equal (dates "20270129" "FREQ=MONTHLY;BYDAY=5FR;COUNT=3")
                     '("2027-01-29 Fri" "2027-04-30 Fri" "2027-07-30 Fri")))
      (should (equal (dates "20270131" "FREQ=MONTHLY;BYMONTHDAY=-1;COUNT=3")
                     '("2027-01-31 Sun" "2027-02-28 Sun" "2027-03-31 Wed")))
      (should (equal (dates "20271125" "FREQ=YEARLY;BYMONTH=11;BYDAY=4TH;COUNT=2")
                     '("2027-11-25 Thu" "2028-11-23 Thu"))))
    ;; A repeater of months would be on another day of the week.
    (let* ((year (org-caldav-timestamps-test-year 1))
           (timestamps (org-caldav-timestamps-test-import
                        (format "DTSTART;TZID=America/Los_Angeles:%d01%02dT080000 DURATION:PT1H RRULE:FREQ=MONTHLY;BYDAY=3FR"
                                year (calendar-extract-day (calendar-nth-named-day 3 5 1 year))))))
      (should (= 13 (length timestamps)))
      (dolist (timestamp timestamps)
        (should (string-match-p "-\\(1[5-9]\\|2[01]\\) Fri 08:00-09:00\\'" timestamp))))))

(ert-deftest org-caldav-timestamps-hour-that-does-not-exist ()
  "An hour that a clock change leaves out is the one after it."
  (org-caldav-timestamps-test-in 'los-angeles
    (should (equal (org-caldav-timestamps-test-import
                    "DTSTART;TZID=America/Los_Angeles:20270313T023000 DTEND;TZID=America/Los_Angeles:20270313T030000 RRULE:FREQ=DAILY;COUNT=3")
                   '("2027-03-13 Sat 02:30-03:00" "2027-03-14 Sun 03:30-04:00"
                     "2027-03-15 Mon 02:30-03:00")))))

(ert-deftest org-caldav-timestamps-bad-rules ()
  "A rule that makes no sense gives at least the first instance, and ends."
  (org-caldav-timestamps-test-in 'los-angeles
    (dolist (rule '("FREQ=DAILY;INTERVAL=0;UNTIL=20270302T160000Z" "FREQ=DAILY;COUNT=x"
                    "FREQ=MONTHLY;INTERVAL=12;BYMONTHDAY=-31;COUNT=9;BYMONTH=2"
                    "FREQ=WEEKLY;UNTIL=20270101T000000Z"))
      (should (string-prefix-p "2027-03-01 Mon 08:00-08:30"
                               (car (org-caldav-timestamps-test-import
                                     (concat "DTSTART;TZID=America/Los_Angeles:20270301T080000 DURATION:PT30M RRULE:" rule))))))
    (should (>= org-caldav--max-instances
                (length (org-caldav-timestamps-test-import
                         "DTSTART;TZID=America/Los_Angeles:20270301T080000 DURATION:PT30M RRULE:FREQ=DAILY;COUNT=999999999"))))))

;;; Rules with several days

(defun org-caldav-timestamps-test-rule (start rule &rest changes)
  "Import an event at START, in Los Angeles, that repeats by RULE.
CHANGES are more properties.  Return its timestamps without the hours
of the first one."
  (let* ((timestamps
          (org-caldav-timestamps-test-import
           (format "DTSTART;TZID=America/Los_Angeles:%s DURATION:PT30M RRULE:%s%s"
                   start rule (mapconcat (lambda (change) (concat " " change)) changes ""))))
         (hours (substring (car timestamps) 14 26)))
    (mapcar (lambda (timestamp) (string-replace hours "" timestamp)) timestamps)))

(ert-deftest org-caldav-timestamps-weekdays ()
  "Each weekday of a rule has its instances, and its own repeater."
  (org-caldav-timestamps-test-in 'los-angeles
    (should (equal (org-caldav-timestamps-test-import
                    "DTSTART;TZID=America/Los_Angeles:20270106T100000 DURATION:PT30M RRULE:FREQ=WEEKLY;WKST=SU;BYDAY=FR,WE")
                   '("2027-01-06 Wed 10:00-10:30 +1w" "2027-01-08 Fri 10:00-10:30 +1w")))
    (should (equal (org-caldav-timestamps-test-rule
                    "20270106T100000" "FREQ=WEEKLY;WKST=SU;UNTIL=20270123T075959Z;BYDAY=FR,WE")
                   '("2027-01-06 Wed" "2027-01-08 Fri" "2027-01-13 Wed" "2027-01-15 Fri"
                     "2027-01-20 Wed" "2027-01-22 Fri")))
    ;; A number has no meaning in a week.
    (should (equal (org-caldav-timestamps-test-rule
                    "20270106T100000" "FREQ=WEEKLY;COUNT=2;BYDAY=1WE")
                   '("2027-01-06 Wed" "2027-01-13 Wed")))
    ;; COUNT is for all weekdays together.
    (should (equal (org-caldav-timestamps-test-rule
                    "20270106T100000" "FREQ=WEEKLY;COUNT=3;BYDAY=FR,WE")
                   '("2027-01-06 Wed" "2027-01-08 Fri" "2027-01-13 Wed")))
    ;; A change concerns only its own weekday.
    (should (equal (org-caldav-timestamps-test-import
                    "DTSTART;TZID=America/Los_Angeles:20270104T090000 DURATION:PT30M RRULE:FREQ=WEEKLY;BYDAY=FR,MO,TH,TU,WE EXDATE;TZID=America/Los_Angeles:20270112T090000"
                    "RECURRENCE-ID;TZID=America/Los_Angeles:20270113T090000 DTSTART;TZID=America/Los_Angeles:20270114T150000 DURATION:PT1H")
                   '("2027-01-04 Mon 09:00-09:30 +1w" "2027-01-05 Tue 09:00-09:30"
                     "2027-01-06 Wed 09:00-09:30" "2027-01-07 Thu 09:00-09:30 +1w"
                     "2027-01-08 Fri 09:00-09:30 +1w" "2027-01-14 Thu 15:00-16:00"
                     "2027-01-19 Tue 09:00-09:30 +1w" "2027-01-20 Wed 09:00-09:30 +1w")))))

(ert-deftest org-caldav-timestamps-weeks ()
  "The first day of the week says which weeks a rule leaves out."
  (org-caldav-timestamps-test-in 'los-angeles
    ;; An example of RFC 5545.
    (pcase-dolist (`(,first . ,dates)
                   '(("" "1997-08-05 Tue" "1997-08-10 Sun" "1997-08-19 Tue" "1997-08-24 Sun")
                     (";WKST=MO" "1997-08-05 Tue" "1997-08-10 Sun" "1997-08-19 Tue" "1997-08-24 Sun")
                     (";WKST=SU" "1997-08-05 Tue" "1997-08-17 Sun" "1997-08-19 Tue" "1997-08-31 Sun")))
      (should (equal (org-caldav-timestamps-test-rule
                      "19970805T090000" (concat "FREQ=WEEKLY;INTERVAL=2;COUNT=4;BYDAY=TU,SU" first))
                     dates)))
    (should (equal (org-caldav-timestamps-test-rule
                    "20270105T090000" "FREQ=WEEKLY;INTERVAL=2;BYDAY=TU,SU;WKST=SU")
                   '("2027-01-05 Tue +2w" "2027-01-17 Sun +2w")))))

(ert-deftest org-caldav-timestamps-weekdays-near-midnight ()
  "The weekdays are those of the time zone of the event."
  (org-caldav-timestamps-test-in 'los-angeles
    (should (equal (org-caldav-timestamps-test-import
                    "DTSTART;TZID=Europe/London:20270106T013000 DURATION:PT1H RRULE:FREQ=WEEKLY;BYDAY=FR,WE;COUNT=4")
                   '("2027-01-05 Tue 17:30-18:30" "2027-01-07 Thu 17:30-18:30"
                     "2027-01-12 Tue 17:30-18:30" "2027-01-14 Thu 17:30-18:30")))))

(ert-deftest org-caldav-timestamps-weekdays-other-zone ()
  "Until the end of next year, each weekday has the right hours."
  (org-caldav-timestamps-test-skip-without-london)
  (org-caldav-timestamps-test-in 'los-angeles
    (let* ((year (org-caldav-timestamps-test-year 0))
           (london (alist-get 'london org-caldav-timestamps-test-zones))
           (wednesday (calendar-extract-day (calendar-nth-named-day 1 3 6 year)))
           (timestamps
            (org-caldav-timestamps-test-import
             (format "DTSTART;TZID=Europe/London:%d060%dT160000 DURATION:PT1H RRULE:FREQ=WEEKLY;BYDAY=WE,FR"
                     year wednesday)))
           expected)
      (dotimes (week 100)
        (dolist (more '(0 2))
          (let ((time (encode-time 0 0 16 (+ wednesday (* 7 week) more) 6 year london)))
            (when (< (string-to-number (format-time-string "%Y" time)) (+ 2 year))
              (push (format-time-string "%F %H:%M" time) expected)))))
      (should (= 2 (cl-count-if (lambda (timestamp) (string-suffix-p " +1w" timestamp))
                                timestamps)))
      (should (equal (org-caldav-timestamps-test-hours timestamps) (nreverse expected))))))

(ert-deftest org-caldav-timestamps-start-outside-of-rule ()
  "The start is the first instance, also on a day that the rule leaves out."
  (org-caldav-timestamps-test-in 'los-angeles
    (should (equal (org-caldav-timestamps-test-rule
                    "20270104T090000" "FREQ=WEEKLY;COUNT=4;BYDAY=WE,FR")
                   '("2027-01-04 Mon" "2027-01-06 Wed" "2027-01-08 Fri" "2027-01-13 Wed")))
    (should (equal (org-caldav-timestamps-test-rule
                    "20270104T090000" "FREQ=WEEKLY;BYDAY=WE,FR")
                   '("2027-01-04 Mon" "2027-01-06 Wed +1w" "2027-01-08 Fri +1w")))
    ;; Far in the future too.
    (let ((year (org-caldav-timestamps-test-year 5)))
      (should (equal (mapcar (lambda (timestamp) (substring timestamp 11))
                             (org-caldav-timestamps-test-rule
                              (format "%d%02d%02dT090000" year 1
                                      (calendar-extract-day (calendar-nth-named-day 1 1 1 year)))
                              "FREQ=WEEKLY;BYDAY=WE"))
                     '("Mon" "Wed +1w"))))))

(ert-deftest org-caldav-timestamps-days-without-repeater ()
  "The instances of a rule that no repeater can express are listed."
  (org-caldav-timestamps-test-in 'los-angeles
    (let ((year (org-caldav-timestamps-test-year 1)))
      (dolist (rule '("FREQ=WEEKLY;BYMONTH=12;BYDAY=MO,TU,WE,TH,FR,SA,SU" "FREQ=DAILY;BYMONTHDAY=1,31"
                      "FREQ=YEARLY;BYYEARDAY=335,-1" "FREQ=YEARLY;BYWEEKNO=49,50"
                      "FREQ=MONTHLY;BYMONTHDAY=1,-4"
                      "FREQ=MONTHLY;BYDAY=MO,TU,WE,TH,FR;BYSETPOS=1"))
        (let ((timestamps (org-caldav-timestamps-test-rule (format "%d1201T090000" year) rule)))
          (should (cdr timestamps))
          (should-not (string-search "+" (string-join timestamps)))))
      ;; The last day of February is the 28th.
      (let ((timestamps (org-caldav-timestamps-test-rule
                         "20270228T090000" "FREQ=MONTHLY;BYMONTHDAY=-1")))
        (should (equal (seq-take timestamps 3)
                       '("2027-02-28 Sun" "2027-03-31 Wed" "2027-04-30 Fri")))))
    (should (equal (org-caldav--series-dates 740000 '((FREQ "WEEKLY") (BYDAY "MO" "TU" "WE" "TH" "FR" "SA" "SU"))
                                             740009)
                   (number-sequence 740000 740009)))))

(ert-deftest org-caldav-timestamps-days ()
  "A daily rule for some weekdays is one for each week."
  (org-caldav-timestamps-test-in 'los-angeles
    (should (equal (org-caldav-timestamps-test-rule
                    "20270107T090000" "FREQ=DAILY;BYDAY=MO,TU,WE,TH,FR;COUNT=4")
                   '("2027-01-07 Thu" "2027-01-08 Fri" "2027-01-11 Mon" "2027-01-12 Tue")))
    (should (equal (org-caldav-timestamps-test-rule
                    "20270107T090000" "FREQ=DAILY;INTERVAL=2;BYDAY=TH,FR,SA")
                   '("2027-01-07 Thu +2w" "2027-01-09 Sat +2w" "2027-01-15 Fri +2w")))
    (should (equal (org-caldav-timestamps-test-rule
                    "20270107T090000" "FREQ=DAILY;BYMONTH=1;BYMONTHDAY=7,-1;COUNT=3")
                   '("2027-01-07 Thu" "2027-01-31 Sun" "2028-01-07 Fri")))
    (should (equal (org-caldav-timestamps-test-rule "20270107T090000" "FREQ=DAILY;INTERVAL=3")
                   '("2027-01-07 Thu +3d")))))

(ert-deftest org-caldav-timestamps-several-days-of-a-month ()
  "A monthly rule can have several days."
  (org-caldav-timestamps-test-in 'los-angeles
    (pcase-dolist (`(,rule . ,dates)
                   '(("FREQ=MONTHLY;BYDAY=2TU,-1FR;COUNT=4"
                      "2027-01-12 Tue" "2027-01-29 Fri" "2027-02-09 Tue" "2027-02-26 Fri")
                     ("FREQ=MONTHLY;BYMONTHDAY=12,31,-2;COUNT=5"
                      "2027-01-12 Tue" "2027-01-30 Sat" "2027-01-31 Sun" "2027-02-12 Fri" "2027-02-27 Sat")
                     ;; The last working day.
                     ("FREQ=MONTHLY;BYDAY=MO,TU,WE,TH,FR;BYSETPOS=-1;COUNT=3"
                      "2027-01-12 Tue" "2027-01-29 Fri" "2027-02-26 Fri")
                     ("FREQ=MONTHLY;BYDAY=FR;BYMONTHDAY=13;COUNT=3"
                      "2027-01-12 Tue" "2027-08-13 Fri" "2028-10-13 Fri")
                     ("FREQ=MONTHLY;BYMONTHDAY=12,20" "2027-01-12 Tue +1m" "2027-01-20 Wed +1m")
                     ("FREQ=MONTHLY;BYMONTH=1,7" "2027-01-12 Tue +1y" "2027-07-12 Mon +1y")))
      (should (equal (org-caldav-timestamps-test-rule "20270112T090000" rule) dates)))
    ;; Org moves the last day of January to March.
    (let ((timestamps (org-caldav-timestamps-test-rule
                       (format "%d0115T090000" (org-caldav-timestamps-test-year 1))
                       "FREQ=MONTHLY;BYMONTHDAY=15,31")))
      (should (string-suffix-p " +1m" (car timestamps)))
      ;; With one after the end of next year.
      (should (= 9 (length timestamps)))
      (dolist (timestamp (cdr timestamps))
        (should (string-match-p "-31 [A-Z][a-z][a-z]\\'" timestamp))))))

(ert-deftest org-caldav-timestamps-several-days-of-a-year ()
  "A yearly rule can have several days."
  (org-caldav-timestamps-test-in 'los-angeles
    (pcase-dolist (`(,rule . ,dates)
                   '(("FREQ=YEARLY;BYMONTH=1,7;COUNT=3" "2027-01-12 Tue" "2027-07-12 Mon" "2028-01-12 Wed")
                     ("FREQ=YEARLY;BYMONTH=1,7" "2027-01-12 Tue +1y" "2027-07-12 Mon +1y")
                     ("FREQ=YEARLY;BYMONTH=1,12;BYMONTHDAY=12,31"
                      "2027-01-12 Tue +1y" "2027-01-31 Sun +1y" "2027-12-12 Sun +1y" "2027-12-31 Fri +1y")
                     ("FREQ=YEARLY;INTERVAL=2;BYMONTH=1,11;BYDAY=2TU,4TH;COUNT=5"
                      "2027-01-12 Tue" "2027-01-28 Thu" "2027-11-09 Tue" "2027-11-25 Thu" "2029-01-09 Tue")
                     ("FREQ=YEARLY;BYDAY=2TU,-1FR;COUNT=3" "2027-01-12 Tue" "2027-12-31 Fri" "2028-01-11 Tue")
                     ("FREQ=YEARLY;BYYEARDAY=12,-1;COUNT=3" "2027-01-12 Tue" "2027-12-31 Fri" "2028-01-12 Wed")
                     ;; The first days of a year can be in the last week of another.
                     ("FREQ=YEARLY;BYWEEKNO=2,53;BYDAY=TU,FR;COUNT=4"
                      "2027-01-12 Tue" "2027-01-15 Fri" "2028-01-11 Tue" "2028-01-14 Fri")))
      (should (equal (org-caldav-timestamps-test-rule "20270112T090000" rule) dates)))
    ;; 2026 has 53 weeks.
    (should (equal (org-caldav-timestamps-test-rule "20260106T090000" "FREQ=YEARLY;BYWEEKNO=-1;COUNT=3")
                   '("2026-01-06 Tue" "2026-12-29 Tue" "2027-12-28 Tue")))
    ;; Org would move it to March 1.
    (dolist (timestamp (org-caldav-timestamps-test-rule "20240229T090000" "FREQ=YEARLY"))
      (should (string-match-p "-02-29 [A-Z][a-z][a-z]\\'" timestamp)))))

(ert-deftest org-caldav-timestamps-minutes ()
  "A rule that is not about days gives the first instance, not one each month."
  (org-caldav-timestamps-test-in 'los-angeles
    (dolist (frequency '("MINUTELY" "SECONDLY"))
      (should (equal (org-caldav-timestamps-test-rule
                      "20270112T090000" (concat "FREQ=" frequency ";INTERVAL=30"))
                     '("2027-01-12 Tue"))))))

(ert-deftest org-caldav-timestamps-own-weekdays ()
  "An entry that comes from Org has repeaters as well."
  (org-caldav-timestamps-test-in 'los-angeles
    (cl-flet ((own (date day &rest rule)
                (org-caldav--event-timestamps
                 `((start-d . ,date) (start-t . "09:00") (end-d . ,date) (end-t . "10:00")
                   (clock 0 0 17 ,day 1 2027 nil -1 nil) (zone . t) (rrule-props ,@rule))
                 nil nil t)))
      (should (equal (own "4 1 2027" 4 '(FREQ "WEEKLY") '(BYDAY "MO" "WE"))
                     '("<2027-01-04 Mon 09:00-10:00 +1w>" "<2027-01-06 Wed 09:00-10:00 +1w>")))
      (should-not (string-search "+" (string-join (own "15 1 2027" 15 '(FREQ "MONTHLY") '(BYDAY "3FR")))))
      ;; This is what the user wrote.
      (should (equal (own "31 1 2027" 31 '(FREQ "MONTHLY"))
                     '("<2027-01-31 Sun 09:00-10:00 +1m>"))))))

;;; Canceled and moved instances

(ert-deftest org-caldav-timestamps-all-canceled ()
  "An event without an instance has its first date as an inactive timestamp."
  (org-caldav-timestamps-test-in 'los-angeles
    (dolist (event
             '(;; The calendar does not show such a meeting.
               ("DTSTART;TZID=America/Los_Angeles:20270105T170000 DURATION:PT30M RRULE:FREQ=WEEKLY;UNTIL=20270109T075959Z;BYDAY=FR,MO,TH,TU,WE EXDATE;TZID=America/Los_Angeles:20270105T170000 EXDATE;TZID=America/Los_Angeles:20270106T170000 EXDATE;TZID=America/Los_Angeles:20270107T170000 EXDATE;TZID=America/Los_Angeles:20270108T170000")
               ("DTSTART;TZID=America/Los_Angeles:20270105T170000 DURATION:PT30M RRULE:FREQ=WEEKLY;COUNT=2 EXDATE;TZID=America/Los_Angeles:20270105T170000,20270112T170000")
               ("DTSTART;TZID=America/Los_Angeles:20270105T170000 DURATION:PT30M RRULE:FREQ=WEEKLY;COUNT=1 EXDATE:20270106T010000Z")
               ("DTSTART;TZID=America/Los_Angeles:20270105T170000 DURATION:PT30M EXDATE;TZID=America/Los_Angeles:20270105T170000")
               ;; A rule that ends before the event starts.
               ("DTSTART;TZID=America/Los_Angeles:20270105T170000 DURATION:PT30M RRULE:FREQ=DAILY;UNTIL=20270101T000000Z EXDATE;TZID=America/Los_Angeles:20270105T170000")
               ;; Without an end, but there is no February 30.
               ("DTSTART;TZID=America/Los_Angeles:20270105T170000 DURATION:PT30M RRULE:FREQ=YEARLY;BYMONTH=2;BYMONTHDAY=30 EXDATE;TZID=America/Los_Angeles:20270105T170000")))
      (should (equal (apply #'org-caldav-timestamps-test-import event)
                     '("[2027-01-05 Tue 17:00-17:30]"))))
    (should (equal (org-caldav-timestamps-test-import
                    "DTSTART;VALUE=DATE:20270105 DTEND;VALUE=DATE:20270106 RRULE:FREQ=DAILY;COUNT=2 EXDATE;VALUE=DATE:20270105,20270106")
                   '("[2027-01-05 Tue]")))
    (should (equal (org-caldav-timestamps-test-import
                    "DTSTART;VALUE=DATE:20270105 DTEND;VALUE=DATE:20270108 RRULE:FREQ=WEEKLY;UNTIL=20270112 EXDATE;VALUE=DATE:20270105 EXDATE;VALUE=DATE:20270112")
                   '("[2027-01-05 Tue]--[2027-01-07 Thu]")))))

(ert-deftest org-caldav-timestamps-canceled-until-now ()
  "The repeater of a series starts at the first instance that is left."
  (org-caldav-timestamps-test-in 'los-angeles
    (should (equal (org-caldav-timestamps-test-import
                    "DTSTART;TZID=America/Los_Angeles:20270105T170000 DURATION:PT30M RRULE:FREQ=WEEKLY EXDATE;TZID=America/Los_Angeles:20270105T170000,20270112T170000,20270119T170000")
                   '("2027-01-26 Tue 17:00-17:30 +1w")))
    (should (equal (org-caldav-timestamps-test-import
                    "DTSTART;TZID=America/Los_Angeles:20270105T170000 DURATION:PT30M RRULE:FREQ=WEEKLY;BYDAY=TU,TH EXDATE;TZID=America/Los_Angeles:20270105T170000,20270107T170000,20270112T170000")
                   '("2027-01-14 Thu 17:00-17:30 +1w" "2027-01-19 Tue 17:00-17:30 +1w")))
    (should (equal (org-caldav-timestamps-test-import
                    "DTSTART;VALUE=DATE:20270105 DTEND;VALUE=DATE:20270106 RRULE:FREQ=DAILY EXDATE;VALUE=DATE:20270105,20270106")
                   '("2027-01-07 Thu +1d")))))

(ert-deftest org-caldav-timestamps-own-canceled ()
  "The entry of an event without an instance has no repeater, also if it is from Org."
  (org-caldav-timestamps-test-in 'los-angeles
    (cl-flet ((own (exdates &rest rule)
                (org-caldav--event-timestamps
                 `((start-d . "5 1 2027") (start-t . "09:00") (end-d . "5 1 2027") (end-t . "10:00")
                   (clock 0 0 17 5 1 2027 nil -1 nil) (zone . t) (rrule-props ,@rule))
                 nil exdates t)))
      (should (equal (own '("20270105" "20270112") '(FREQ "WEEKLY") '(COUNT "2"))
                     '("[2027-01-05 Tue 09:00-10:00]")))
      (should (equal (own '("20270105"))
                     '("[2027-01-05 Tue 09:00-10:00]")))
      (should (equal (own '("20270105" "20270112") '(FREQ "WEEKLY"))
                     '("<2027-01-19 Tue 09:00-10:00 +1w>"))))
    (should (equal (org-caldav--event-timestamps
                    '((start-d . "5 1 2027") (end-d . "5 1 2027") (canceled . t)
                      (rrule-props (FREQ "WEEKLY")))
                    nil nil t)
                   '("[2027-01-05 Tue]")))))

(ert-deftest org-caldav-timestamps-status-of-instances ()
  "A server can also cancel an instance with a status."
  (org-caldav-timestamps-test-in 'los-angeles
    (let ((canceled (lambda (day &optional status)
                      (format "RECURRENCE-ID;TZID=America/Los_Angeles:%sT090000 DTSTART;TZID=America/Los_Angeles:%sT090000 DURATION:PT30M STATUS:%s"
                              day day (or status "CANCELLED"))))
          (series "DTSTART;TZID=America/Los_Angeles:20270105T090000 DURATION:PT30M RRULE:FREQ=WEEKLY"))
      (should (equal (org-caldav-timestamps-test-import
                      (concat series ";COUNT=3") (funcall canceled "20270112"))
                     '("2027-01-05 Tue 09:00-09:30" "2027-01-19 Tue 09:00-09:30")))
      (should (equal (org-caldav-timestamps-test-import series (funcall canceled "20270112" "cancelled"))
                     '("2027-01-05 Tue 09:00-09:30" "2027-01-19 Tue 09:00-09:30 +1w")))
      (should (equal (org-caldav-timestamps-test-import
                      (concat series ";COUNT=2") (funcall canceled "20270112" "TENTATIVE")
                      (funcall canceled "20270105" "CONFIRMED"))
                     '("2027-01-05 Tue 09:00-09:30" "2027-01-12 Tue 09:00-09:30")))
      ;; All of them, in both ways.
      (should (equal (org-caldav-timestamps-test-import
                      (concat series ";COUNT=3 EXDATE:20270112T170000Z")
                      (funcall canceled "20270105") (funcall canceled "20270119"))
                     '("[2027-01-05 Tue 09:00-09:30]")))
      ;; One that the rule does not have.
      (should (equal (org-caldav-timestamps-test-import
                      (concat series ";COUNT=1") (funcall canceled "20270107"))
                     '("2027-01-05 Tue 09:00-09:30"))))))

(ert-deftest org-caldav-timestamps-status-of-event ()
  "All instances of a canceled event are canceled, except for changed ones."
  (org-caldav-timestamps-test-in 'los-angeles
    (dolist (rule '("" " RRULE:FREQ=WEEKLY" " RRULE:FREQ=WEEKLY;COUNT=3" " RRULE:FREQ=HOURLY;INTERVAL=4"))
      (let ((event (concat "DTSTART;TZID=America/Los_Angeles:20270105T090000 DURATION:PT30M" rule)))
        (should (equal (org-caldav-timestamps-test-import (concat event " STATUS:CANCELLED"))
                       '("[2027-01-05 Tue 09:00-09:30]")))
        (should-not (string-search
                     "[" (string-join (org-caldav-timestamps-test-import (concat event " STATUS:CONFIRMED")))))))
    ;; This one has a status of its own.
    (should (equal (org-caldav-timestamps-test-import
                    "DTSTART;TZID=America/Los_Angeles:20270105T090000 DURATION:PT30M RRULE:FREQ=WEEKLY;COUNT=3 STATUS:CANCELLED"
                    "RECURRENCE-ID;TZID=America/Los_Angeles:20270112T090000 DTSTART;TZID=America/Los_Angeles:20270113T100000 DURATION:PT30M STATUS:CONFIRMED")
                   '("2027-01-13 Wed 10:00-10:30")))))

(ert-deftest org-caldav-timestamps-moved-from-elsewhere ()
  "A moved instance has its new date, also if the rule does not have the old one."
  (org-caldav-timestamps-test-in 'los-angeles
    (let ((moved (lambda (from to)
                   (format "RECURRENCE-ID;TZID=America/Los_Angeles:%sT090000 DTSTART;TZID=America/Los_Angeles:%sT150000 DURATION:PT1H"
                           from to)))
          (series "DTSTART;TZID=America/Los_Angeles:20270105T090000 DURATION:PT30M RRULE:FREQ=WEEKLY"))
      ;; Before the end of the series, after it, and before its start.
      (should (equal (org-caldav-timestamps-test-import
                      (concat series ";COUNT=2") (funcall moved "20270107" "20270108")
                      (funcall moved "20270209" "20270210") (funcall moved "20261229" "20261230"))
                     '("2026-12-30 Wed 15:00-16:00" "2027-01-05 Tue 09:00-09:30"
                       "2027-01-08 Fri 15:00-16:00" "2027-01-12 Tue 09:00-09:30"
                       "2027-02-10 Wed 15:00-16:00")))
      (should (equal (org-caldav-timestamps-test-import
                      (concat series ";UNTIL=20270113T075959Z") (funcall moved "20270119" "20270120"))
                     '("2027-01-05 Tue 09:00-09:30" "2027-01-12 Tue 09:00-09:30"
                       "2027-01-20 Wed 15:00-16:00")))
      ;; It does not stop a repeater.
      (should (equal (org-caldav-timestamps-test-import series (funcall moved "20270121" "20270122"))
                     '("2027-01-05 Tue 09:00-09:30 +1w" "2027-01-22 Fri 15:00-16:00")))
      ;; All others are canceled.
      (should (equal (org-caldav-timestamps-test-import
                      (concat series ";COUNT=1 EXDATE;TZID=America/Los_Angeles:20270105T090000")
                      (funcall moved "20270107" "20270108"))
                     '("2027-01-08 Fri 15:00-16:00")))
      ;; Without a rule, and with one that gives only the first instance.
      (should (equal (org-caldav-timestamps-test-import
                      "DTSTART;TZID=America/Los_Angeles:20270105T090000 DURATION:PT30M"
                      (funcall moved "20270105" "20270106") (funcall moved "20270107" "20270108"))
                     '("2027-01-06 Wed 15:00-16:00" "2027-01-08 Fri 15:00-16:00")))
      (should (equal (org-caldav-timestamps-test-import
                      "DTSTART;TZID=America/Los_Angeles:20270105T090000 DURATION:PT30M RRULE:FREQ=HOURLY;INTERVAL=2"
                      (funcall moved "20270105" "20270106"))
                     '("2027-01-05 Tue 09:00-09:30 +2h" "2027-01-06 Wed 15:00-16:00"))))
    (should (equal (org-caldav-timestamps-test-import
                    "DTSTART;VALUE=DATE:20270105 DTEND;VALUE=DATE:20270106 RRULE:FREQ=WEEKLY;COUNT=1"
                    "RECURRENCE-ID;VALUE=DATE:20270107 DTSTART;VALUE=DATE:20270108 DTEND;VALUE=DATE:20270110")
                   '("2027-01-05 Tue" "2027-01-08 Fri>--<2027-01-09 Sat")))
    ;; An entry that comes from Org keeps its repeater.
    (should (equal (org-caldav--event-timestamps
                    '((start-d . "31 1 2027") (end-d . "31 1 2027") (rrule-props (FREQ "MONTHLY")))
                    '(((start-d . "4 2 2027") (end-d . "4 2 2027") (recurrence-id . "20270203")))
                    nil t)
                   '("<2027-01-31 Sun +1m>" "<2027-02-04 Thu>")))))

(ert-deftest org-caldav-timestamps-instances-without-series ()
  "Someone invited to single instances of a series does not get the series."
  (org-caldav-timestamps-test-in 'los-angeles
    (cl-flet ((instance (from to &optional extra)
                (format "RECURRENCE-ID;TZID=America/Los_Angeles:%sT090000 DTSTART;TZID=America/Los_Angeles:%sT090000 DURATION:PT30M%s"
                        from to (or extra ""))))
      (should (equal (org-caldav-timestamps-test-import (instance "20270105" "20270106"))
                     '("2027-01-06 Wed 09:00-09:30")))
      (should (equal (org-caldav-timestamps-test-import
                      (instance "20270112" "20270113") (instance "20270105" "20270105"))
                     '("2027-01-05 Tue 09:00-09:30" "2027-01-13 Wed 09:00-09:30")))
      (should (equal (org-caldav-timestamps-test-import
                      (instance "20270105" "20270105" " STATUS:CANCELLED") (instance "20270112" "20270113"))
                     '("2027-01-13 Wed 09:00-09:30")))
      (should (equal (org-caldav-timestamps-test-import
                      (instance "20270105" "20270105" " STATUS:CANCELLED")
                      (instance "20270112" "20270113" " STATUS:CANCELLED"))
                     '("[2027-01-05 Tue 09:00-09:30]"))))))

(ert-deftest org-caldav-timestamps-scheduled-canceled ()
  "The first timestamp that is left has the keyword that the title asks for."
  (org-caldav-timestamps-test-in 'los-angeles
    (let ((event '((start-d . "5 1 2027") (end-d . "5 1 2027") (e-type . "S")
                   (rrule-props (FREQ "WEEKLY") (COUNT "3")))))
      (should (equal (org-caldav--event-timestamps event nil '("20270105"))
                     '("SCHEDULED: <2027-01-12 Tue>" "<2027-01-19 Tue>")))
      (should (equal (org-caldav--event-timestamps event nil '("20270105" "20270112" "20270119"))
                     '("SCHEDULED: [2027-01-05 Tue]"))))))

;;; Several repeaters in one entry

(ert-deftest org-caldav-timestamps-agenda ()
  "The agenda shows the instances of each repeater, once each day."
  (require 'org-agenda)
  (let ((file (make-temp-file "org-caldav-test" nil ".org"
                              "* Standup\n<2027-01-06 Wed 10:00-10:30>\n<2027-01-08 Fri 10:00-10:30 +1w>\n<2027-01-20 Wed 10:00-10:30 +1w>\n"))
        (org-agenda-files nil)
        shown)
    (unwind-protect
        (dotimes (day 30)
          (let ((date (calendar-gregorian-from-absolute
                       (+ day (calendar-absolute-from-gregorian '(1 1 2027))))))
            (dolist (_ (org-agenda-get-day-entries file date :timestamp))
              (push (calendar-extract-day date) shown))))
      (org-release-buffers org-agenda-new-buffers)
      (setq org-agenda-new-buffers nil)
      (when-let* ((buffer (find-buffer-visiting file)))
        (kill-buffer buffer))
      (delete-file file))
    (should (equal (nreverse shown) '(6 8 15 20 22 27 29)))))

(ert-deftest org-caldav-timestamps-insert ()
  "An entry without timestamps gets them, and the next entry stays where it is."
  (let ((org-adapt-indentation nil))
    (pcase-dolist (`(,before ,after)
                   '(("* A\n" "* A\n\n<1>\n<2>\n") ("* A" "* A\n\n<1>\n<2>")
                     ("* A\n:PROPERTIES:\n:ID: a\n:END:\n" "* A\n:PROPERTIES:\n:ID: a\n:END:\n\n<1>\n<2>\n")
                     ("* A\n\nText\n" "* A\n\n<1>\n<2>\nText\n") ("* A\n\n\n" "* A\n\n\n<1>\n<2>\n")))
      (dolist (next (if (string-suffix-p "\n" before) '("" "* B\n") '("")))
        (with-temp-buffer
          (org-mode)
          (insert before next)
          (let* ((dates (lambda (text)
                          (string-replace "<2>" "<2027-01-12 Tue 09:00>"
                                          (string-replace "<1>" "<2027-01-05 Tue 09:00>" text))))
                 (marker (copy-marker (1+ (length before)))))
            (org-caldav--replace-timestamps
             (copy-marker 1) '("<2027-01-05 Tue 09:00>" "<2027-01-12 Tue 09:00>") nil "[2027-01-05 Tue 09:00]")
            (should (equal (buffer-string) (funcall dates (concat after next))))
            (unless (equal next "")
              (should (equal next (buffer-substring marker (point-max)))))))))))

(ert-deftest org-caldav-timestamps-replace-repeaters ()
  "All repeaters of an entry are replaced when its event changes."
  (let ((org-inhibit-startup t))
    (with-temp-buffer
      (org-mode)
      (insert "* Standup\n:PROPERTIES:\n:ID: a\n:END:\n\n<2027-01-06 Wed 10:00-10:30 +1w>\n<2027-01-08 Fri 10:00-10:30 +1w>\nText\n<2027-01-09 Sat>\n")
      (org-caldav--replace-timestamps
       (copy-marker (point-min))
       '("<2027-01-05 Tue 10:00-10:30 +1w>" "<2027-01-07 Thu 10:00-10:30 +1w>" "<2027-01-08 Fri 11:00 +1w>"))
      (should (equal (buffer-string)
                     "* Standup\n:PROPERTIES:\n:ID: a\n:END:\n\n<2027-01-05 Tue 10:00-10:30 +1w>\n<2027-01-07 Thu 10:00-10:30 +1w>\n<2027-01-08 Fri 11:00 +1w>\nText\n<2027-01-09 Sat>\n")))))

(provide 'org-caldav-timestamps-test)
;;; org-caldav-timestamps-test.el ends here
