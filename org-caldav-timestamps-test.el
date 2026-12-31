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
  "Import EVENT, and return its timestamps in Org without the brackets.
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
              (while (re-search-forward "^<\\(.*\\)>$" nil t)
                (push (match-string-no-properties 1) timestamps))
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
Each is a date with an hour.  The last of TIMESTAMPS repeats each week."
  (should (string-suffix-p " +1w" (car (last timestamps))))
  (let ((end (format "%d-" (org-caldav-timestamps-test-year 2)))
        (instances (mapcar (lambda (timestamp) (concat (substring timestamp 0 11)
                                                       (substring timestamp 15 20)))
                           timestamps)))
    (while (string< (car (last instances)) end)
      (pcase-let ((`(,_ ,minute ,hour ,day ,month ,year . ,_)
                   (parse-time-string (car (last instances)))))
        (setq instances
              (append instances
                      (list (format-time-string
                             "%F %H:%M" (encode-time 0 minute hour (+ 7 day) month year)))))))
    (butlast instances)))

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
                        (let ((day (org-caldav--month-date
                                    (calendar-absolute-from-gregorian (list 1 1 year)) 0
                                    '((FREQ "MONTHLY") (BYDAY "3FR")))))
                          (format "DTSTART;TZID=America/Los_Angeles:%d01%02dT080000 DURATION:PT1H RRULE:FREQ=MONTHLY;BYDAY=3FR"
                                  year (calendar-extract-day
                                        (calendar-gregorian-from-absolute day)))))))
      (should (= 13 (length timestamps)))
      (dolist (timestamp timestamps)
        (should (string-match-p "-\\(1[5-9]\\|2[01]\\) Fri 08:00-09:00" timestamp)))
      (should (string-suffix-p " +1m" (car (last timestamps)))))))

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

(provide 'org-caldav-timestamps-test)
;;; org-caldav-timestamps-test.el ends here
