;;; org-caldav-zone-test.el --- Tests of syncs in another time zone  -*- lexical-binding: t; -*-
;; Copyright, authorship, license: see org-caldav.el.

;; These use the CalDAV server of org-caldav-background-test.el, and need
;; curl.  Run them from the org-caldav directory:
;;   emacs -Q --batch -L . -l org-caldav-zone-test.el --eval '(ert-run-tests-batch-and-exit "^org-caldav-zone-")'

(require 'org-caldav-deletions-test)
(require 'org-caldav-timestamps-test)

(defun org-caldav-zone-test-put (uid lines)
  "Store the event UID with the properties LINES, separated by spaces."
  (org-caldav-test-put
   uid (string-replace "\n" "\r\n" (org-caldav-timestamps-test-ics uid lines))))

;; On these days, London has the same time with the clock changes of the
;; United States, see `org-caldav-timestamps-test-skip-without-london'.
(defconst org-caldav-zone-test-events
  '(("day@x" "DTSTART;VALUE=DATE:20270105 DTEND;VALUE=DATE:20270106"
     (los-angeles "2027-01-05 Tue")
     (london "2027-01-05 Tue")
     (utc "2027-01-05 Tue"))
    ("series@x" "DTSTART;TZID=America/Los_Angeles:20270304T080000 DURATION:PT30M RRULE:FREQ=WEEKLY;INTERVAL=4;COUNT=2"
     (los-angeles "2027-03-04 Thu 08:00-08:30" "2027-04-01 Thu 08:00-08:30")
     (london "2027-03-04 Thu 16:00-16:30" "2027-04-01 Thu 16:00-16:30")
     (utc "2027-03-04 Thu 16:00-16:30" "2027-04-01 Thu 15:00-15:30"))
    ("summer@x" "DTSTART:20270701T170000Z DTEND:20270701T180000Z"
     (los-angeles "2027-07-01 Thu 10:00-11:00")
     (london "2027-07-01 Thu 18:00-19:00")
     (utc "2027-07-01 Thu 17:00-18:00"))
    ("winter@x" "DTSTART:20270112T180000Z DTEND:20270112T183000Z"
     (los-angeles "2027-01-12 Tue 10:00-10:30")
     (london "2027-01-12 Tue 18:00-18:30")
     (utc "2027-01-12 Tue 18:00-18:30")))
  "Events, as (UID PROPERTIES (ZONE TIMESTAMP...)...).")

(defun org-caldav-zone-test-put-events ()
  "Store the events of `org-caldav-zone-test-events' in the calendar."
  (pcase-dolist (`(,uid ,lines . ,_) org-caldav-zone-test-events)
    (org-caldav-zone-test-put uid lines)))

(defun org-caldav-zone-test-lines (event zone)
  "Return the timestamps of EVENT in the time zone ZONE, as in Org."
  (mapconcat (lambda (timestamp) (format "<%s>\n" timestamp))
             (alist-get zone (cddr event)) ""))

(defun org-caldav-zone-test-moved (text from to &rest uids)
  "Return TEXT with the timestamps of the zone TO in place of those of FROM.
UIDS are the events to do this for, which are all of them by default."
  (dolist (event org-caldav-zone-test-events text)
    (when (or (null uids) (member (car event) uids))
      (let ((old (org-caldav-zone-test-lines event from)))
        (should (= 1 (org-caldav-test-count text (concat "^" (regexp-quote old)))))
        (setq text (string-replace old (org-caldav-zone-test-lines event to) text))))))

(defun org-caldav-zone-test-zone ()
  "Return the time zone that the sync state on disk has."
  (org-caldav--call-with-saved-state (lambda () org-caldav-previous-zone)))

(defconst org-caldav-zone-test-own
  "* Own\n:PROPERTIES:\n:ID: own\n:END:\n<2027-07-02 Fri 12:00-13:00>\n"
  "An entry that comes from Org.")

(defun org-caldav-zone-test-edit (inbox)
  "Change the entry of the summer event in the buffer INBOX as a user does."
  (with-current-buffer inbox
    (goto-char (org-find-entry-with-id "summer@x"))
    (should (looking-at "\\* Meeting$"))
    (replace-match "* DONE Meeting")
    (search-forward ":END:\n")
    (insert ":LOGBOOK:\n- Note taken on [2027-01-01 Fri 09:00] \\\\\n  A note\n:END:\n")
    (re-search-forward "^<.*>\n")
    (insert "Called at\n<2027-07-01 Thu 09:00>\n  - an item\n\n"
            "** Notes\n:PROPERTIES:\n:ID: notes\n:END:\n<2027-01-03 Sun 09:00>\n")
    (save-buffer)))

(defmacro org-caldav-zone-test-after-sync (place &rest body)
  "Run BODY after a sync in London of `org-caldav-zone-test-events'.
Syncs take place in PLACE.  In BODY, `london' is the text of the inbox
after the first one, and the function `sync-in' syncs in the time zone it
is given, and returns the methods of the requests."
  (declare (indent 1) (debug t))
  `(org-caldav-test-with-calendar org-caldav-zone-test-own
     (org-caldav-deletions-test-in ,place
       ;; No event may count as deleted.
       (setq org-caldav-max-deletions 0)
       (org-caldav-zone-test-put-events)
       (cl-flet ((sync-in (zone)
                   (org-caldav-timestamps-test-in zone
                     (pcase-let ((`(,warnings . ,requests) (sync #'org-caldav-sync)))
                       (should-not warnings)
                       requests))))
         (sync-in 'london)
         (let ((london (org-caldav-test-text inbox)))
           (ignore london)
           ,@body)))))

(defun org-caldav-zone-test-both (function)
  "Call FUNCTION with `background', and with `foreground'."
  (funcall function 'background)
  (funcall function 'foreground))

;;; Another time zone

(ert-deftest org-caldav-zone-record ()
  "Time zones with the same hours today can still differ."
  (let ((zone (lambda (name)
                (org-caldav-timestamps-test-in name (org-caldav--zone))))
        (decode-time (symbol-function 'decode-time)))
    (should (equal (funcall zone 'london) (funcall zone 'london)))
    ;; In winter, one of these pairs has the same hours.
    (should-not (equal (funcall zone 'london) (funcall zone 'utc)))
    (should-not (equal (funcall zone 'los-angeles) (funcall zone 'utc)))
    (should (equal (read (prin1-to-string (funcall zone 'london))) (funcall zone 'london)))
    ;; The horizon of the repeaters moves with the year.
    (let ((before (funcall zone 'utc)))
      (cl-letf (((symbol-function 'decode-time)
                 (lambda (&rest args)
                   (let ((time (apply decode-time args)))
                     (setf (decoded-time-year time) (1+ (decoded-time-year time)))
                     time))))
        (should-not (equal before (funcall zone 'utc)))))))

(ert-deftest org-caldav-zone-travel ()
  "A sync in another time zone changes the timestamps, and nothing else."
  (org-caldav-zone-test-both
   (lambda (place)
     (org-caldav-zone-test-after-sync place
       (should (equal london (org-caldav-zone-test-moved london 'london 'london)))
       (org-caldav-zone-test-edit inbox)
       (setq london (org-caldav-test-text inbox))
       (let ((events (copy-hash-table org-caldav-test-events)))
         (dolist (zone '(los-angeles utc london))
           (let ((requests (sync-in zone)))
             ;; One request for all events, and none that changes the calendar.
             (should (= 1 (cl-count "REPORT" requests :test #'equal)))
             (should-not (cl-set-difference requests '("REPORT" "PROPFIND") :test #'equal)))
           (should (equal (org-caldav-test-text inbox)
                          (org-caldav-zone-test-moved london 'london zone)))
           (should (equal (org-caldav-zone-test-zone)
                          (list (org-caldav-timestamps-test-in zone (org-caldav--zone)))))
           (should (= 5 (length (funcall state))))
           ;; The next sync has nothing to do.
           (should-not (member "REPORT" (sync-in zone)))
           (should-not org-caldav-sync-result))
         (dolist (uid (hash-table-keys org-caldav-test-events))
           (should (equal (gethash uid events) (gethash uid org-caldav-test-events)))))))))

(ert-deftest org-caldav-zone-old-state ()
  "A state from before this feature leads to one correction, at home too."
  (org-caldav-zone-test-both
   (lambda (place)
     (org-caldav-zone-test-after-sync place
       (let ((file (org-caldav-sync-state-filename org-caldav-calendar-id)))
         (with-temp-buffer
           (insert-file-contents file)
           (re-search-forward "^(setq org-caldav-previous-zone .*\n")
           (replace-match "")
           (write-region nil nil file nil 'silent)))
       (setq org-caldav-background--snapshots nil)
       (with-current-buffer inbox
         ;; What a clock change led to.
         (goto-char (point-min))
         (search-forward "<2027-04-01 Thu 16:00-16:30>")
         (replace-match "<2027-04-01 Thu 17:00-16:30>")
         (save-buffer))
       (sync-in 'london)
       (should (equal (org-caldav-sync-summary) "org-caldav sync: 1 with new timestamps."))
       (should (equal london (org-caldav-test-text inbox)))
       (should-not (member "REPORT" (sync-in 'london)))))))

(ert-deftest org-caldav-zone-weekdays ()
  "An entry from before rules with several weekdays gets all of them."
  (org-caldav-zone-test-both
   (lambda (place)
     (org-caldav-zone-test-after-sync place
       (org-caldav-zone-test-put
        "week@x" "DTSTART:20270601T150000Z DURATION:PT30M RRULE:FREQ=WEEKLY;WKST=SU;BYDAY=TH,TU")
       (sync-in 'utc)
       (setq london (org-caldav-test-text inbox))
       (with-current-buffer inbox
         (goto-char (point-min))
         (search-forward "<2027-06-03 Thu 15:00-15:30 +1w>\n")
         (replace-match "")
         (save-buffer))
       (let ((file (org-caldav-sync-state-filename org-caldav-calendar-id)))
         (with-temp-buffer
           (insert-file-contents file)
           (re-search-forward "^(setq org-caldav-previous-zone '((\\([0-9]+\\)")
           (replace-match "1" t t nil 1)
           (write-region nil nil file nil 'silent)))
       (setq org-caldav-background--snapshots nil)
       (should-not (member "PUT" (sync-in 'utc)))
       (should (equal (org-caldav-sync-summary) "org-caldav sync: 1 with new timestamps."))
       (should (equal london (org-caldav-test-text inbox)))))))

(ert-deftest org-caldav-zone-new-version ()
  "Other rules for timestamps also lead to a correction."
  (org-caldav-zone-test-after-sync 'background
    (let ((org-caldav--timestamps-version (1+ org-caldav--timestamps-version)))
      ;; The second Emacs does not know about this.
      (should (member "REPORT" (sync-in 'london)))
      (should (string-match-p "Computing in this Emacs" (org-caldav-test-debug-text)))
      (should-not (member "REPORT" (sync-in 'london))))
    (should (equal london (org-caldav-test-text inbox)))))

(ert-deftest org-caldav-zone-own-entry ()
  "An entry that comes from Org is exported only once the user changes it."
  (org-caldav-zone-test-both
   (lambda (place)
     (org-caldav-zone-test-after-sync place
       (let ((event (gethash "own" org-caldav-test-events)))
         (should-not (member "PUT" (sync-in 'los-angeles)))
         (should (eq event (gethash "own" org-caldav-test-events)))
         (should (string-prefix-p org-caldav-zone-test-own (org-caldav-test-text inbox)))
         (with-current-buffer inbox
           (goto-char (point-min))
           (search-forward "* Own")
           (insert " entry")
           (save-buffer))
         (should (member "PUT" (sync-in 'los-angeles)))
         (should (string-match-p "Own entry" (org-caldav-test-event "own"))))))))

(ert-deftest org-caldav-zone-with-changes ()
  "Events that change at the same time are imported and exported as usual."
  (org-caldav-zone-test-both
   (lambda (place)
     (org-caldav-zone-test-after-sync place
       (org-caldav-zone-test-put "new@x" "DTSTART:20270702T170000Z DTEND:20270702T180000Z")
       (org-caldav-zone-test-put "summer@x" "DTSTART:20270701T180000Z DTEND:20270701T190000Z")
       (with-current-buffer inbox
         (goto-char (point-min))
         (insert (string-replace "own" "own-2" org-caldav-zone-test-own))
         (save-buffer))
       (sync-in 'los-angeles)
       (should (org-caldav-test-event "own-2"))
       (should (equal (org-caldav-sync-summary)
                      "org-caldav sync: 2 imported, 2 with new timestamps, 1 exported."))
       (let ((text (org-caldav-test-text inbox)))
         (should (string-search "\n<2027-07-02 Fri 10:00-11:00>\n" text))
         (should (string-search "\n<2027-07-01 Thu 11:00-12:00>\n" text))
         (should-not (string-search "<2027-07-01 Thu 18:00" text))
         (org-caldav-zone-test-moved
          text 'los-angeles 'london "day@x" "series@x" "winter@x"))
       (should (equal (org-caldav-zone-test-zone)
                      (list (org-caldav-timestamps-test-in 'los-angeles (org-caldav--zone)))))))))

(ert-deftest org-caldav-zone-other-file ()
  "An imported entry is also corrected in another file, which is saved."
  (org-caldav-zone-test-both
   (lambda (place)
     (org-caldav-zone-test-after-sync place
       (let* ((file (expand-file-name "other.org" (file-name-directory org-caldav-inbox)))
              (entry (with-current-buffer inbox
                       (goto-char (org-find-entry-with-id "winter@x"))
                       (delete-and-extract-region (point) (org-entry-end-position))))
              (other (progn (with-current-buffer inbox (save-buffer))
                            (write-region entry nil file nil 'silent)
                            (find-file-noselect file))))
         (setq org-caldav-files (list file))
         (unwind-protect
             (progn
               (should-not (member "PUT" (sync-in 'los-angeles)))
               (should (equal (org-caldav-test-text other)
                              (org-caldav-zone-test-moved entry 'london 'los-angeles "winter@x")))
               (org-caldav-zone-test-moved (org-caldav-test-text inbox) 'los-angeles 'london
                                           "day@x" "series@x" "summer@x"))
           (with-current-buffer other (set-buffer-modified-p nil))
           (kill-buffer other)))))))

(ert-deftest org-caldav-zone-modes ()
  "Only a sync that changes timestamps in Org corrects them."
  (org-caldav-zone-test-both
   (lambda (place)
     (org-caldav-zone-test-after-sync place
       (let ((org-caldav-sync-direction 'org->cal)
             (zone (org-caldav-zone-test-zone)))
         (should-not (member "REPORT" (sync-in 'los-angeles)))
         (should (equal zone (org-caldav-zone-test-zone))))
       (let ((org-caldav-sync-changes-to-org 'title-only))
         (should-not (member "REPORT" (sync-in 'los-angeles)))
         ;; The entries can have the hours of both time zones now.
         (should-not (org-caldav-zone-test-zone)))
       (should (equal london (org-caldav-test-text inbox)))
       (dolist (mode '(timestamp-only title-and-timestamp))
         (let ((org-caldav-sync-changes-to-org mode)
               (org-caldav-sync-direction 'cal->org))
           (dolist (zone '(los-angeles london))
             (sync-in zone)
             (should (equal (org-caldav-zone-test-moved london 'london zone)
                            (org-caldav-test-text inbox))))))))))

;;; Events without an instance

(defconst org-caldav-zone-test-canceled
  "DTSTART;TZID=America/Los_Angeles:20270112T100000 DURATION:PT30M RRULE:FREQ=WEEKLY;COUNT=2 EXDATE;TZID=America/Los_Angeles:20270112T100000,20270119T100000"
  "Properties of a series whose instances are all canceled.")

(ert-deftest org-caldav-zone-canceled ()
  "The inactive timestamp of a canceled event also has the hours of this place."
  (org-caldav-zone-test-both
   (lambda (place)
     (org-caldav-zone-test-after-sync place
       (org-caldav-zone-test-put "none@x" org-caldav-zone-test-canceled)
       (sync-in 'london)
       (let ((hours "\n[2027-01-12 Tue 18:00-18:30]\n"))
         (should (string-search hours (org-caldav-test-text inbox)))
         (pcase-dolist (`(,zone . ,timestamp) '((los-angeles . "\n[2027-01-12 Tue 10:00-10:30]\n")
                                                (london . "\n[2027-01-12 Tue 18:00-18:30]\n")))
           (let ((text (string-replace hours timestamp (org-caldav-test-text inbox))))
             (sync-in zone)
             (should (string-search "4 with new timestamps" (org-caldav-sync-summary)))
             (should (string-search timestamp (org-caldav-test-text inbox)))
             (should (= (length text) (length (org-caldav-test-text inbox))))
             (setq hours timestamp)
             (should-not (member "REPORT" (sync-in zone)))
             (should-not org-caldav-sync-result))))
       ;; The user brings it into the agenda, until the next correction.
       (org-caldav-deletions-test-edit inbox "none@x" "^\\[.*\\]$" "<2027-01-12 Tue 18:00-18:30>")
       (sync-in 'london)
       (should (string-search "\n<2027-01-12 Tue 18:00-18:30>\n" (org-caldav-test-text inbox)))
       (sync-in 'los-angeles)
       (should (string-search "\n[2027-01-12 Tue 10:00-10:30]\n" (org-caldav-test-text inbox)))))))

(ert-deftest org-caldav-zone-canceled-before ()
  "Entries from before canceled events were known are corrected once."
  (org-caldav-zone-test-both
   (lambda (place)
     (org-caldav-zone-test-after-sync place
       (org-caldav-zone-test-put "none@x" org-caldav-zone-test-canceled)
       (sync-in 'utc)
       (let ((text (org-caldav-test-text inbox))
             (uids '("none@x" "winter@x")))
         ;; What the former version wrote, and a meeting that the user hid.
         (org-caldav-deletions-test-edit inbox "none@x" "^\\[.*\\]$" "<2027-01-12 Tue 18:00-18:30>")
         (org-caldav-deletions-test-edit inbox "winter@x" "^<.*>$" "[2027-01-12 Tue 18:00-18:30]")
         (let ((hidden (string-replace "\n<2027-01-12 Tue 18:00-18:30>\n" "\n[2027-01-12 Tue 18:00-18:30]\n" text)))
           (org-caldav--call-with-saved-state
            (lambda ()
              (setcar (car org-caldav-previous-zone) 2)
              (dolist (uid uids)
                (let ((event (assoc uid org-caldav-event-list)))
                  (setcdr event (append (list (org-caldav-generate-md5-for-org-entry uid))
                                        (seq-subseq event 2 6)))))
              (org-caldav-save-sync-state)))
           (setq org-caldav-background--snapshots nil)
           (sync-in 'utc)
           (should (equal (org-caldav-sync-summary) "org-caldav sync: 1 with new timestamps."))
           (should (equal hidden (org-caldav-test-text inbox)))
           (should (equal '("[2027-01-12 Tue 18:00-18:30]" nil)
                          (mapcar (lambda (uid) (org-caldav-event-inactive (assoc uid (funcall state))))
                                  uids)))
           (should-not (member "REPORT" (sync-in 'utc)))
           (should-not org-caldav-sync-result)
           ;; Another Emacs corrected the file first.
           (org-caldav--call-with-saved-state
            (lambda ()
              (setcar (car org-caldav-previous-zone) 2)
              (org-caldav-event-set-inactive (assoc "none@x" org-caldav-event-list) nil)
              (org-caldav-save-sync-state)))
           (setq org-caldav-background--snapshots nil)
           (sync-in 'utc)
           (should-not org-caldav-sync-result)
           (sync-in 'los-angeles)
           (should (string-search "\n[2027-01-12 Tue 10:00-10:30]\n" (org-caldav-test-text inbox)))
           (sync-in 'utc)
           (should (equal hidden (org-caldav-test-text inbox)))))
       ;; An instance is back.
       (org-caldav-zone-test-put "none@x" (string-replace ",20270119T100000" "" org-caldav-zone-test-canceled))
       (sync-in 'utc)
       (should (string-search "\n\n<2027-01-19 Tue 18:00-18:30>\n" (org-caldav-test-text inbox)))))))

;;; Events without an answer

(ert-deftest org-caldav-zone-without-multiget ()
  "A server that cannot answer for several events is asked for each one."
  (org-caldav-zone-test-both
   (lambda (place)
     (org-caldav-zone-test-after-sync place
       (setq org-caldav-test-hook (lambda (method _) (and (equal method "REPORT") 501)))
       (should (= 4 (cl-count "GET" (sync-in 'los-angeles) :test #'equal)))
       (should (equal (org-caldav-zone-test-moved london 'london 'los-angeles)
                      (org-caldav-test-text inbox)))
       ;; This one does not find the events by their paths.
       (setq org-caldav-test-hook nil)
       (cl-letf* ((answer (symbol-function 'org-caldav-test-answer))
                  ((symbol-function 'org-caldav-test-answer)
                   (lambda (method uid headers body)
                     (funcall answer method uid headers
                              (string-replace "%40x.ics" "%40y.ics" body)))))
         (should (= 4 (cl-count "GET" (sync-in 'utc) :test #'equal))))
       ;; In the background, they all came before Org changed.
       (should (= 2 (org-caldav-test-count (org-caldav-test-debug-text) "=== Checking the timestamps")))
       (should (equal (org-caldav-zone-test-moved london 'london 'utc)
                      (org-caldav-test-text inbox)))))))

(ert-deftest org-caldav-zone-several-requests ()
  "A calendar with many events takes several requests."
  (org-caldav-zone-test-both
   (lambda (place)
     (org-caldav-zone-test-after-sync place
       (let ((org-caldav--multiget-size 3))
         (should (= 2 (cl-count "REPORT" (sync-in 'los-angeles) :test #'equal))))
       (should (equal (org-caldav-zone-test-moved london 'london 'los-angeles)
                      (org-caldav-test-text inbox)))))))

(ert-deftest org-caldav-zone-pending ()
  "The next sync asks again for an event that the server could not give."
  (org-caldav-zone-test-both
   (lambda (place)
     (org-caldav-zone-test-after-sync place
       ;; This event is also missing in the answer for several ones.
       (org-caldav-test-put "winter@x" "BEGIN:VCALENDAR\r\nEND:VCALENDAR\r\n")
       (setcar (gethash "winter@x" org-caldav-test-events)
               (format "\"%s\"" (nth 2 (assoc "winter@x" (funcall state)))))
       (sync-in 'los-angeles)
       (let ((text (org-caldav-test-text inbox)))
         (should (equal text (org-caldav-zone-test-moved london 'london 'los-angeles
                                                         "day@x" "series@x" "summer@x")))
         (should (equal '("winter@x") (cdr (org-caldav-zone-test-zone))))
         (should (string-match-p "2 with new timestamps, 1 error" (org-caldav-sync-summary)))
         (let ((etag (car (gethash "winter@x" org-caldav-test-events)))
               asked)
           (org-caldav-zone-test-put-events)
           (dolist (event (funcall state))
             (when (gethash (car event) org-caldav-test-events)
               (setcar (gethash (car event) org-caldav-test-events)
                       (format "\"%s\"" (nth 2 event)))))
           (should (equal etag (car (gethash "winter@x" org-caldav-test-events))))
           (cl-letf* ((request (symbol-function 'org-caldav--timestamps-request))
                      ((symbol-function 'org-caldav--timestamps-request)
                       (lambda (uids) (setq asked uids) (funcall request uids))))
             (sync-in 'los-angeles))
           (should (equal asked '("winter@x"))))
         (should (equal (org-caldav-test-text inbox)
                        (org-caldav-zone-test-moved text 'london 'los-angeles "winter@x")))
         (should-not (cdr (org-caldav-zone-test-zone))))))))

(ert-deftest org-caldav-zone-busy-server ()
  "A server with too much to do does not get a request for each event."
  (org-caldav-zone-test-both
   (lambda (place)
     (org-caldav-zone-test-after-sync place
       (let ((org-caldav-retry-attempts 1))
         (setq org-caldav-test-hook (lambda (method _) (and (equal method "REPORT") 503)))
         (should-not (member "GET" (sync-in 'los-angeles))))
       (should (equal london (org-caldav-test-text inbox)))
       (should (= 4 (length (cdr (org-caldav-zone-test-zone)))))
       (setq org-caldav-test-hook nil)
       (sync-in 'los-angeles)
       (should (equal (org-caldav-zone-test-moved london 'london 'los-angeles)
                      (org-caldav-test-text inbox)))))))

(ert-deftest org-caldav-zone-event-gone ()
  "An entry that stays after its event left the calendar keeps its hours."
  (org-caldav-zone-test-both
   (lambda (place)
     (org-caldav-zone-test-after-sync place
       (org-caldav-deletions-test-remove "winter@x")
       (setq org-caldav-delete-org-entries 'never)
       (dolist (zone '(los-angeles utc))
         (should-not (member "GET" (sync-in zone)))
         (should-not (cdr (org-caldav-zone-test-zone)))
         (should (equal (org-caldav-zone-test-moved london 'london zone
                                                    "day@x" "series@x" "summer@x")
                        (org-caldav-test-text inbox))))
       ;; One sync deletes it, and corrects the others.
       (setq org-caldav-delete-org-entries 'always
             org-caldav-max-deletions 1)
       (sync-in 'los-angeles)
       (should (equal (org-caldav-sync-summary)
                      "org-caldav sync: 2 with new timestamps, 1 deleted."))
       (should (equal (with-temp-buffer
                        (org-mode)
                        (insert (org-caldav-zone-test-moved london 'london 'los-angeles))
                        (goto-char (org-find-property "ID" "winter@x"))
                        (delete-region (org-entry-beginning-position) (org-entry-end-position))
                        (buffer-string))
                      (org-caldav-test-text inbox)))))))

;;; Interruptions

(ert-deftest org-caldav-zone-no-answer ()
  "A sync that the server leaves without an answer changes nothing."
  (org-caldav-zone-test-both
   (lambda (place)
     (org-caldav-zone-test-after-sync place
       (let ((zone (org-caldav-zone-test-zone))
             (org-caldav-request-timeout 1))
         (setq org-caldav-test-hook (lambda (method _) (and (equal method "REPORT") 'silent)))
         (sync-in 'los-angeles)
         (should (equal zone (org-caldav-zone-test-zone)))
         (should (equal london (org-caldav-test-text inbox))))
       (setq org-caldav-test-hook nil)
       (sync-in 'los-angeles)
       (should (equal (org-caldav-zone-test-moved london 'london 'los-angeles)
                      (org-caldav-test-text inbox)))
       (should-not (cdr (org-caldav-zone-test-zone)))))))

(ert-deftest org-caldav-zone-interrupted ()
  "After an interruption halfway, the next sync corrects the rest."
  (dolist (resume '(always never))
    (org-caldav-zone-test-after-sync 'foreground
      (let ((zone (org-caldav-zone-test-zone))
            (org-caldav-resume-aborted resume)
            (corrected 0))
        (org-caldav-timestamps-test-in 'los-angeles
          (cl-letf* ((correct (symbol-function 'org-caldav--correct-timestamps))
                     ((symbol-function 'org-caldav--correct-timestamps)
                      (lambda (&rest args)
                        (when (= 3 (cl-incf corrected))
                          (signal 'quit nil))
                        (apply correct args))))
            (condition-case nil
                (org-caldav-sync)
              (quit nil))))
        (should (= corrected 3))
        (should (equal zone (org-caldav-zone-test-zone)))
        (sync-in 'los-angeles)
        (should (equal (org-caldav-zone-test-moved london 'london 'los-angeles)
                       (org-caldav-test-text inbox)))
        (should-not (cdr (org-caldav-zone-test-zone)))))))

(ert-deftest org-caldav-zone-user-types ()
  "If the user types while Org changes, everything is undone and done later."
  (org-caldav-zone-test-after-sync 'background
    (let ((zone (org-caldav-zone-test-zone))
          (corrected 0))
      (org-caldav-timestamps-test-in 'los-angeles
        (cl-letf* ((correct (symbol-function 'org-caldav--correct-timestamps))
                   ((symbol-function 'org-caldav--correct-timestamps)
                    (lambda (&rest args)
                      (prog1 (apply correct args)
                        (when (= 3 (cl-incf corrected))
                          ;; What Emacs does when input arrives.
                          (setq quit-flag throw-on-input)
                          (eval '(ignore nil) t))))))
          (org-caldav-background-sync t)
          (org-caldav-test-wait
           (lambda () (string-match-p "Interrupted" (org-caldav-test-debug-text)))))
        (should (= corrected 3))
        (should (equal london (with-current-buffer inbox
                                (buffer-substring-no-properties (point-min) (point-max)))))
        (should (equal zone (org-caldav-zone-test-zone)))
        ;; Emacs is never idle in a batch session.
        (let ((run org-caldav-background--run))
          (org-caldav-background--do run (lambda () (org-caldav-background--apply run))))
        (org-caldav-test-wait))
      (should (equal (org-caldav-zone-test-moved london 'london 'los-angeles)
                     (org-caldav-test-text inbox)))
      (should-not (cdr (org-caldav-zone-test-zone))))))

(ert-deftest org-caldav-zone-changes-meanwhile ()
  "A sync that gets to another time zone starts over."
  (org-caldav-zone-test-after-sync 'background
    (org-caldav-timestamps-test-in 'utc
      (setq org-caldav-test-hook
            (lambda (method _)
              (when (equal method "REPORT")
                (setq org-caldav-test-hook nil)
                (setenv "TZ" (alist-get 'los-angeles org-caldav-timestamps-test-zones))
                nil)))
      (sync #'org-caldav-sync)
      (should (string-match-p "Starting over: .* time zone changed" (org-caldav-test-debug-text)))
      (should (equal (org-caldav-zone-test-zone) (list (org-caldav--zone)))))
    (should (equal (org-caldav-zone-test-moved london 'london 'los-angeles)
                   (org-caldav-test-text inbox)))))

;;; One entry

(defun org-caldav-zone-test-replace (text &rest timestamps)
  "Return the entry TEXT after it got TIMESTAMPS, or nil if it is the same."
  (with-temp-buffer
    (let ((org-inhibit-startup t))
      (org-mode))
    (insert text)
    (goto-char (point-min))
    (when (org-caldav--replace-timestamps (point-marker) timestamps)
      (buffer-string))))

(ert-deftest org-caldav-zone-replace ()
  "Only the timestamps before the text of an entry are replaced."
  (let ((new "<2027-07-01 Thu 10:00-11:00>")
        (old "<2027-07-01 Thu 18:00-19:00>"))
    (pcase-dolist (`(,before ,after)
                   '(("* A\n" "\n") ("* A\n" "") ("* A\n:PROPERTIES:\n:ID: a\n:END:\n\n" "\nText\n")
                     ("* A\n  " "\n  <text>\n* B\n") ("* A\nCLOSED: [2027-07-01 Thu 09:00]\n" "\n** B\n")))
      (should (equal (org-caldav-zone-test-replace (concat before old after) new)
                     (concat before new after)))
      (should-not (org-caldav-zone-test-replace (concat before new after) new)))
    ;; More and fewer of them, and ones that span two days.
    (should (equal (org-caldav-zone-test-replace (concat "* A\n  " old "\nText") new new)
                   (concat "* A\n  " new "\n  " new "\nText")))
    (should (equal (org-caldav-zone-test-replace
                    (concat "* A\n<2027-07-01 Thu 18:00>--<2027-07-02 Fri 01:00>\n" old "\nText") new)
                   (concat "* A\n" new "\nText")))
    ;; The user moved the timestamp elsewhere.
    (dolist (text (list "* A\n" "* A" (concat "* A\nText\n" old "\n") (concat "* A\n* B\n" old "\n")
                        (concat "* A\nOn " old "\n") (concat "* A\n" old " text\n")))
      (should-not (org-caldav-zone-test-replace text new)))
    ;; An event with a title such as "S: A".
    (let ((planning (concat "SCHEDULED: " new)))
      (pcase-dolist (`(,before ,after)
                     '(("* A\n" "\n:PROPERTIES:\n:ID: a\n:END:\n<2027-07-02 Fri 09:00>\n")
                       ("* A\nCLOSED: [2027-07-01 Thu 09:00] " "\nText\n") ("* A\n" "")))
        (should (equal (org-caldav-zone-test-replace
                        (concat before "SCHEDULED: " old after) planning)
                       (concat before planning after)))
        (should-not (org-caldav-zone-test-replace (concat before planning after) planning)))
      (should (equal (org-caldav-zone-test-replace
                      (concat "* A\nSCHEDULED: " old "\n:PROPERTIES:\n:ID: a\n:END:\n" old "\nText\n")
                      planning new new)
                     (concat "* A\n" planning "\n:PROPERTIES:\n:ID: a\n:END:\n" new "\n" new "\nText\n")))
      (should-not (org-caldav-zone-test-replace (concat "* A\n" old "\n") planning)))))

(ert-deftest org-caldav-zone-user-change ()
  "A change that the user made in an imported entry still counts as one."
  (org-caldav-zone-test-after-sync 'background
    (let ((same (lambda (uid)
                  (equal (org-caldav-event-md5 (assoc uid (funcall state)))
                         (org-caldav-generate-md5-for-org-entry uid)))))
      (org-caldav-zone-test-edit inbox)
      (sync-in 'los-angeles)
      (should (funcall same "winter@x"))
      (should-not (funcall same "summer@x")))))

(ert-deftest org-caldav-zone-refused ()
  "An entry that cannot change does not stop the others."
  (org-caldav-zone-test-both
   (lambda (place)
     (org-caldav-zone-test-after-sync place
       (cl-letf* ((correct (symbol-function 'org-caldav--correct-timestamps))
                  ((symbol-function 'org-caldav--correct-timestamps)
                   (lambda (event timestamps)
                     (prog1 (funcall correct event timestamps)
                       (when (equal (car event) "summer@x")
                         (error "Refused"))))))
         (sync-in 'los-angeles))
       (should (equal (org-caldav-zone-test-moved london 'london 'los-angeles
                                                  "day@x" "series@x" "winter@x")
                      (org-caldav-test-text inbox)))
       (should (equal '("summer@x") (cdr (org-caldav-zone-test-zone))))
       (sync-in 'los-angeles)
       (should (equal (org-caldav-zone-test-moved london 'london 'los-angeles)
                      (org-caldav-test-text inbox)))))))

;;; Answers about several events

(ert-deftest org-caldav-zone-multistatus ()
  "Both XML parsers read what the answer says about each event."
  (let ((response (concat "HTTP/1.1 207 Multi-Status\r\nContent-Type: text/xml\r\n\r\n"
                          "<?xml version='1.0'?><d:multistatus xmlns:d='DAV:' xmlns:c='urn:ietf:params:xml:ns:caldav'>"
                          "<d:response><d:href>/cal/a%40x.ics</d:href>"
                          "<d:propstat><d:prop><d:getetag>\"1\"</d:getetag><c:calendar-data>BEGIN:VCALENDAR&#13;\nSUMMARY:R&amp;D \303\251&#13;\n</c:calendar-data></d:prop><d:status>HTTP/1.1 200 OK</d:status></d:propstat></d:response>"
                          "<d:response><d:href>/cal/b%40x.ics</d:href><d:status>HTTP/1.1 404 Not Found</d:status></d:response>"
                          "</d:multistatus>"))
        (libxml (and (fboundp 'libxml-available-p) (libxml-available-p))))
    (dolist (parser (if libxml '(t nil) '(nil)))
      (cl-letf (((symbol-function 'libxml-available-p) (lambda () parser)))
        (pcase-let ((`(,first ,second) (org-caldav--parse-multistatus response)))
          (should (equal (mapcar (lambda (key) (alist-get key first)) '(href getetag))
                         '("/cal/a%40x.ics" "\"1\"")))
          (should (string-match-p "SUMMARY:R&D \u00e9" (alist-get 'calendar-data first)))
          (should (equal second '((href . "/cal/b%40x.ics") (getetag . "") (calendar-data . "")))))
        ;; The second one needs a request of its own.
        (should (equal '("a@x") (mapcar #'car (org-caldav--response-timestamps nil response))))))))

(ert-deftest org-caldav-zone-request ()
  "A request for several events has their paths as servers write them."
  (let ((org-caldav-url "https://example.com/dav")
        (org-caldav-calendar-id "me@example.com/events"))
    (pcase-let ((`(,url ,method ,data . ,_) (org-caldav--timestamps-request '("a@x" "b/c&d"))))
      (should (equal url "https://example.com/dav/me@example.com/events/"))
      (should (equal method "REPORT"))
      (should (string-search "<D:href>/dav/me%40example.com/events/a%40x.ics</D:href>" data))
      (should (string-search "<D:href>/dav/me%40example.com/events/b%2Fc%26d.ics</D:href>" data)))))

(provide 'org-caldav-zone-test)
;;; org-caldav-zone-test.el ends here
