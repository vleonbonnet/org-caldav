;;; org-caldav-deletions-test.el --- Tests of what a sync deletes  -*- lexical-binding: t; -*-
;; Copyright, authorship, license: see org-caldav.el.

;; These use the CalDAV server of org-caldav-background-test.el, and need
;; curl.  Run them from the org-caldav directory:
;;   emacs -Q --batch -L . -l org-caldav-deletions-test.el --eval '(ert-run-tests-batch-and-exit "^org-caldav-deletions-")'

(require 'org-caldav-background-test)
;; Loading it later would undo what the tests do with `display-warning'.
(require 'warnings)

(defun org-caldav-deletions-test-meetings (count &optional text)
  "Return COUNT entries with an event each, with TEXT at their end.
Their IDs are m1, m2 and so on."
  (mapconcat (lambda (i)
               (format "* Meeting %d\n:PROPERTIES:\n:ID: m%d\n:END:\n<2030-01-01 Tue 10:00-11:00>\n%s"
                       i i (or text "")))
             (number-sequence 1 count) ""))

(defun org-caldav-deletions-test-put (uid summary)
  "Store an event with UID and SUMMARY, to which others invited the user."
  (org-caldav-test-put
   uid (org-caldav-test-ics
        uid summary "ATTENDEE;PARTSTAT=NEEDS-ACTION:mailto:me@example.com\r\n")))

(defun org-caldav-deletions-test-remove (&rest uids)
  "Delete the events UIDS from the calendar."
  (dolist (uid uids)
    (remhash uid org-caldav-test-events))
  (cl-incf org-caldav-test-ctag))

(defun org-caldav-deletions-test-headings (inbox)
  "Return the titles of the entries in the buffer INBOX."
  (with-current-buffer inbox
    (org-map-entries (lambda () (org-get-heading t t t t)))))

(defmacro org-caldav-deletions-test-warnings (&rest body)
  "Run BODY, and return the warnings it showed."
  (declare (indent 0) (debug t))
  `(let (warnings)
     (cl-letf (((symbol-function 'display-warning)
                (lambda (_type message &rest _) (push message warnings))))
       ,@body)
     (nreverse warnings)))

;;; The limit

(defun org-caldav-deletions-test-uids (prefix count)
  "Return the UIDs PREFIX1 to PREFIXCOUNT."
  (mapcar (lambda (i) (format "%s%d" prefix i)) (number-sequence 1 count)))

(defun org-caldav-deletions-test-delete-entries (inbox count)
  "Delete the first COUNT entries of the buffer INBOX."
  (with-current-buffer inbox
    (dotimes (_ count)
      (goto-char (point-min))
      (delete-region (org-entry-beginning-position) (org-entry-end-position)))))

(defun org-caldav-deletions-test-calendar ()
  "Return the UIDs in the calendar."
  (sort (hash-table-keys org-caldav-test-events) #'string<))

(defun org-caldav-deletions-test-situation (inbox)
  "Return all that a refused sync must leave as it is, with the buffer INBOX."
  (list (with-temp-buffer
          (insert-file-contents (org-caldav-sync-state-filename org-caldav-calendar-id))
          (buffer-string))
        (with-current-buffer inbox (buffer-substring-no-properties (point-min) (point-max)))
        (mapcar (lambda (uid) (cons uid (gethash uid org-caldav-test-events)))
                (org-caldav-deletions-test-calendar))))

(defmacro org-caldav-deletions-test-in (place &rest body)
  "Run BODY with syncs in PLACE, which is `foreground' or `background'.
In BODY, the function `sync' runs the command it is given, and returns
\(WARNINGS . REQUESTS)."
  (declare (indent 1) (debug t))
  `(let ((org-caldav-background (eq ,place 'background))
         (org-caldav--connection-verified t)
         (org-caldav-show-sync-results nil)
         (org-caldav-resume-aborted 'always)
         (org-caldav-max-deletions 3)
         (org-caldav--kept-entries nil))
     (cl-flet ((sync (command)
                 (setq org-caldav-test-requests nil)
                 (let ((warnings
                        (org-caldav-deletions-test-warnings
                          ;; Otherwise the sync waits until Emacs is idle.
                          (if org-caldav-background
                              (progn (call-interactively command)
                                     (org-caldav-test-wait))
                            (ignore-errors (call-interactively command))))))
                   (cons warnings (mapcar #'car org-caldav-test-requests)))))
       ,@body)))

(defun org-caldav-deletions-test-calendar-side (place)
  "Check in PLACE the limit for events deleted in Org."
  (org-caldav-test-with-calendar (org-caldav-deletions-test-meetings 8)
    (org-caldav-deletions-test-in place
      (org-caldav-deletions-test-put "a@x" "First")
      (sync #'org-caldav-sync)
      ;; As many as the limit.
      (org-caldav-deletions-test-delete-entries inbox 3)
      (should-not (car (sync #'org-caldav-sync)))
      (should (equal (org-caldav-deletions-test-calendar) '("a@x" "m4" "m5" "m6" "m7" "m8")))
      ;; One more, while there is also something to import and to export.
      (org-caldav-deletions-test-delete-entries inbox 4)
      (with-current-buffer inbox
        (goto-char (point-min))
        (insert (string-replace "m1" "new" (org-caldav-deletions-test-meetings 1)))
        (save-buffer))
      (org-caldav-deletions-test-put "a@x" "Moved")
      (let ((before (org-caldav-deletions-test-situation inbox)))
        (dotimes (_ 2)
          (pcase-let ((`(,warnings . ,requests) (sync #'org-caldav-sync)))
            (should (= 1 (length warnings)))
            (should (string-match-p
                     "\\`Too many deletions from the calendar: 4, and the limit is 3\\.\nThey are: Meeting 4, Meeting 5, Meeting 6, Meeting 7\\.\n"
                     (car warnings)))
            (should-not (cl-intersection requests '("PUT" "DELETE") :test #'equal))
            (should (equal before (org-caldav-deletions-test-situation inbox)))
            (should-not org-caldav-event-list))))
      ;; Once allowed, everything goes through.
      (should-not (car (sync #'org-caldav-sync-allow-deletions)))
      (should (equal (org-caldav-deletions-test-calendar) '("a@x" "m8" "new")))
      (should (equal (sort (mapcar #'car (funcall state)) #'string<) '("a@x" "m8" "new")))
      (should (member "Moved" (org-caldav-deletions-test-headings inbox)))
      (should-not org-caldav--allow-deletions))))

(ert-deftest org-caldav-deletions-calendar-background ()
  "A background sync refuses to delete too many events from the calendar."
  (org-caldav-deletions-test-calendar-side 'background))

(ert-deftest org-caldav-deletions-calendar-foreground ()
  "A foreground sync refuses to delete too many events from the calendar."
  (org-caldav-deletions-test-calendar-side 'foreground))

(defun org-caldav-deletions-test-org-side (place)
  "Check in PLACE the limit when most events are deleted in the calendar."
  (org-caldav-test-with-calendar
      (concat (org-caldav-deletions-test-meetings 8)
              "* With notes\n:PROPERTIES:\n:ID: n1\n:END:\n<2030-01-01 Tue 10:00>\n** Notes\n")
    (org-caldav-deletions-test-in place
      (sync #'org-caldav-sync)
      ;; As many as the limit.  An entry that stays does not count.
      (org-caldav-deletions-test-remove "m1" "m2" "m3" "n1")
      (should (= 1 (length (car (sync #'org-caldav-sync)))))
      (should (equal (org-caldav-deletions-test-headings inbox)
                     '("Meeting 4" "Meeting 5" "Meeting 6" "Meeting 7" "Meeting 8"
                       "With notes" "Notes")))
      ;; One more, while there is also something to import and to export.
      (org-caldav-deletions-test-remove "m4" "m5" "m6" "m7")
      (org-caldav-deletions-test-put "a@x" "First")
      (with-current-buffer inbox
        (goto-char (point-min))
        (search-forward "Meeting 8")
        (insert " moved")
        (save-buffer))
      (let ((before (org-caldav-deletions-test-situation inbox)))
        (dotimes (_ 2)
          (pcase-let ((`(,warnings . ,requests) (sync #'org-caldav-sync)))
            (should (= 1 (length warnings)))
            (should (string-match-p
                     "\\`Too many deletions from Org: 4, and the limit is 3\\.\nThey are: Meeting 4, Meeting 5, Meeting 6, Meeting 7\\.\n.*stopped before"
                     (car warnings)))
            (should-not (cl-intersection requests '("PUT" "DELETE") :test #'equal))
            (should (equal before (org-caldav-deletions-test-situation inbox)))
            (should-not org-caldav-event-list))))
      ;; Once allowed, everything goes through.
      (should-not (car (sync #'org-caldav-sync-allow-deletions)))
      (should (equal (sort (org-caldav-deletions-test-headings inbox) #'string<)
                     '("First" "Meeting 8 moved" "Notes" "With notes")))
      (should (string-match-p "SUMMARY:Meeting 8 moved" (org-caldav-test-event "m8")))
      (should-not (assoc "m4" (funcall state))))))

(ert-deftest org-caldav-deletions-org-background ()
  "A background sync refuses to delete too many entries from Org."
  (org-caldav-deletions-test-org-side 'background))

(ert-deftest org-caldav-deletions-org-foreground ()
  "A foreground sync refuses to delete too many entries from Org."
  (org-caldav-deletions-test-org-side 'foreground))

(ert-deftest org-caldav-deletions-back-again ()
  "Once the events are back, a sync works again without being allowed to delete."
  (dolist (place '(foreground background))
    (org-caldav-test-with-calendar (org-caldav-deletions-test-meetings 4)
      (org-caldav-deletions-test-in place
        (sync #'org-caldav-sync)
        (let ((text (org-caldav-test-text inbox))
              (events (copy-hash-table org-caldav-test-events)))
          ;; In Org, then on the server.
          (org-caldav-deletions-test-delete-entries inbox 4)
          (should (car (sync #'org-caldav-sync)))
          (with-current-buffer inbox
            (erase-buffer)
            (insert text)
            (save-buffer))
          (should-not (car (sync #'org-caldav-sync)))
          (clrhash org-caldav-test-events)
          (cl-incf org-caldav-test-ctag)
          (should (car (sync #'org-caldav-sync)))
          (setq org-caldav-test-events events)
          (cl-incf org-caldav-test-ctag)
          (should-not (car (sync #'org-caldav-sync)))
          (should-not org-caldav-sync-result)
          (should (equal text (org-caldav-test-text inbox)))
          (should (= 4 (hash-table-count org-caldav-test-events))))))))

(ert-deftest org-caldav-deletions-both-sides ()
  "One refusal names the deletions on both sides, as one command allows both."
  (org-caldav-test-with-calendar (org-caldav-deletions-test-meetings 8)
    (org-caldav-deletions-test-in 'background
      (sync #'org-caldav-sync)
      (org-caldav-deletions-test-delete-entries inbox 4)
      (org-caldav-deletions-test-remove "m5" "m6" "m7" "m8")
      (let ((warnings (car (sync #'org-caldav-sync))))
        (should (= 2 (length warnings)))
        (should (string-match-p "from the calendar: 4.*\nThey are: Meeting 1" (nth 0 warnings)))
        (should (string-match-p "from Org: 4.*\nThey are: Meeting 5" (nth 1 warnings))))
      (should (= 4 (length (org-caldav-deletions-test-headings inbox)))))))

(ert-deftest org-caldav-deletions-no-limit ()
  "By default, a sync deletes as much as it finds, on both sides."
  (should-not (default-value 'org-caldav-max-deletions))
  (org-caldav-test-with-calendar (org-caldav-deletions-test-meetings 9)
    (org-caldav-deletions-test-in 'background
      (setq org-caldav-max-deletions nil)
      (sync #'org-caldav-sync)
      (org-caldav-deletions-test-delete-entries inbox 4)
      (org-caldav-deletions-test-remove "m5" "m6" "m7" "m8")
      (should-not (car (sync #'org-caldav-sync)))
      (should (equal (org-caldav-deletions-test-calendar) '("m9")))
      (should (equal (org-caldav-deletions-test-headings inbox) '("Meeting 9"))))))

(ert-deftest org-caldav-deletions-only-those-to-come ()
  "What the options or the direction keep from being deleted is not refused."
  (org-caldav-test-with-calendar (org-caldav-deletions-test-meetings 8)
    (org-caldav-deletions-test-in 'background
      (sync #'org-caldav-sync)
      (org-caldav-deletions-test-delete-entries inbox 4)
      (org-caldav-deletions-test-remove "m5" "m6" "m7" "m8")
      (let ((org-caldav-delete-calendar-entries 'never)
            (org-caldav-delete-org-entries 'never))
        (should-not (car (sync #'org-caldav-sync))))
      (let ((org-caldav-sync-direction 'cal->org))
        (should-not (car (sync #'org-caldav-sync))))
      (let ((org-caldav-sync-direction 'org->cal))
        (let ((warnings (car (sync #'org-caldav-sync))))
          (should (= 1 (length warnings)))
          (should (string-match-p "from the calendar" (car warnings)))))
      (should (= 4 (hash-table-count org-caldav-test-events)))
      (should (= 4 (length (org-caldav-deletions-test-headings inbox)))))))

(defun org-caldav-deletions-test-missing (place)
  "Check in PLACE the limit for events that the server lists but does not have."
  (org-caldav-test-with-calendar "* Calendar\n"
    (org-caldav-deletions-test-in place
      (let ((change (lambda (summary)
                      (dolist (uid (org-caldav-deletions-test-uids "e" 4))
                        (org-caldav-deletions-test-put uid (concat summary uid)))))
            (missing (lambda (method uid)
                       (when (and (equal method "GET") (string-prefix-p "e" uid)) 404))))
        (funcall change "First ")
        (sync #'org-caldav-sync)
        (funcall change "Second ")
        (org-caldav-deletions-test-put "other" "Other")
        (setq org-caldav-test-hook missing)
        (let ((warnings (car (sync #'org-caldav-sync))))
          (should (= 1 (length warnings)))
          (should (string-match-p "from Org: 4, .*\nThey are: First e" (car warnings))))
        ;; The rest of the sync is done.
        (should (equal (sort (org-caldav-deletions-test-headings inbox) #'string<)
                       '("Calendar" "First e1" "First e2" "First e3" "First e4" "Other")))
        (should (member '("cal" "e1" deleted-in-cal error:cal->org) org-caldav-sync-result))
        (setq org-caldav-test-hook nil)
        (should-not (car (sync #'org-caldav-sync)))
        (should (equal (sort (org-caldav-deletions-test-headings inbox) #'string<)
                       '("Calendar" "Other" "Second e1" "Second e2" "Second e3" "Second e4")))
        (funcall change "Third ")
        (setq org-caldav-test-hook missing)
        (should-not (car (sync #'org-caldav-sync-allow-deletions)))
        (should (equal (org-caldav-deletions-test-headings inbox) '("Calendar" "Other")))))))

(ert-deftest org-caldav-deletions-missing-background ()
  "A background sync keeps the entries when the server lacks too many events."
  (org-caldav-deletions-test-missing 'background))

(ert-deftest org-caldav-deletions-missing-foreground ()
  "A foreground sync keeps the entries when the server lacks too many events."
  (org-caldav-deletions-test-missing 'foreground))

(ert-deftest org-caldav-deletions-new-missing-events ()
  "Events without an entry in Org, which the server lacks, delete nothing."
  (org-caldav-test-with-calendar "* Calendar\n"
    (org-caldav-deletions-test-in 'background
      (dolist (uid (org-caldav-deletions-test-uids "e" 5))
        (org-caldav-deletions-test-put uid uid))
      (setq org-caldav-test-hook (lambda (method _uid) (when (equal method "GET") 404)))
      (should-not (car (sync #'org-caldav-sync))))))

(ert-deftest org-caldav-deletions-names ()
  "A refusal names five events, and asks the server for no others."
  (org-caldav-test-with-calendar (org-caldav-deletions-test-meetings 8)
    (org-caldav-deletions-test-in 'background
      (sync #'org-caldav-sync)
      (org-caldav-deletions-test-delete-entries inbox 8)
      (pcase-let ((`((,warning) . ,requests) (sync #'org-caldav-sync)))
        (should (string-match-p ": 8, .*\nThey are: Meeting 1, .*Meeting 5, \\.\\.\\." warning))
        (should-not (string-match-p "Meeting 6" warning))
        (should (= 5 (cl-count "GET" requests :test #'equal)))))))

(ert-deftest org-caldav-deletions-allow-during-sync ()
  "Allowing the deletions replaces a sync in progress, which would refuse them."
  (org-caldav-test-with-calendar (org-caldav-deletions-test-meetings 4)
    (org-caldav-deletions-test-in 'background
      (sync #'org-caldav-sync)
      (org-caldav-deletions-test-delete-entries inbox 4)
      (should-not (car (sync (lambda ()
                               (interactive)
                               (org-caldav-sync)
                               (org-caldav-sync-allow-deletions)))))
      (should-not (org-caldav-deletions-test-calendar)))))

(ert-deftest org-caldav-deletions-per-calendar ()
  "A calendar can have its own limit, which can be lifted as well."
  (org-caldav-test-with-calendar (org-caldav-deletions-test-meetings 2)
    (org-caldav-deletions-test-in 'background
      (setq org-caldav-calendars '((:calendar-id "cal" :caldav-max-deletions 1)))
      (sync #'org-caldav-sync)
      (org-caldav-deletions-test-delete-entries inbox 2)
      (should (car (sync #'org-caldav-sync)))
      (should-not (car (sync #'org-caldav-sync-allow-deletions)))
      (should-not (org-caldav-deletions-test-calendar)))))

;;; Entries with children

(ert-deftest org-caldav-deletions-children ()
  "An entry with children stays when its event is deleted, and is named once."
  (org-caldav-test-with-calendar
      (concat (org-caldav-deletions-test-meetings 1 "** Notes\nText\n")
              (substring (org-caldav-deletions-test-meetings 2)
                         (length (org-caldav-deletions-test-meetings 1))))
    (let ((org-caldav--kept-entries nil))
      (org-caldav-test-sync)
      (org-caldav-deletions-test-remove "m1" "m2")
      (let ((warnings (org-caldav-deletions-test-warnings (org-caldav-test-sync))))
        (should (= 1 (length warnings)))
        (should (string-match-p "^  - Meeting 1$" (car warnings)))
        (should-not (string-match-p "Meeting 2" (car warnings))))
      (should (equal (org-caldav-deletions-test-headings inbox) '("Meeting 1" "Notes")))
      (should (equal (mapcar #'org-caldav-event-status (funcall state)) '(gone)))
      (cl-incf org-caldav-test-ctag)
      (should-not (org-caldav-deletions-test-warnings (org-caldav-test-sync)))
      (should (equal (org-caldav-deletions-test-headings inbox) '("Meeting 1" "Notes"))))))

(ert-deftest org-caldav-deletions-children-missing-event ()
  "An entry with children outlives an event that the server lists but does not have."
  (org-caldav-test-with-calendar "* Calendar\n"
    (let ((org-caldav--kept-entries nil))
      (org-caldav-deletions-test-put "a@x" "First")
      (org-caldav-test-sync)
      (with-current-buffer inbox
        (goto-char (point-max))
        (insert "** Notes\nText\n"))
      (org-caldav-deletions-test-put "a@x" "Moved")
      (setq org-caldav-test-hook (lambda (method _uid) (when (equal method "GET") 404)))
      (should (= 1 (length (org-caldav-deletions-test-warnings (org-caldav-test-sync)))))
      (should (member '("cal" "a@x" deleted-in-cal error:cal->org) org-caldav-sync-result))
      (should (equal (org-caldav-deletions-test-headings inbox) '("Calendar" "First" "Notes")))
      ;; The change is not lost.
      (setq org-caldav-test-hook nil)
      (org-caldav-test-sync)
      (should (equal (org-caldav-deletions-test-headings inbox) '("Calendar" "Moved" "Notes"))))))

;;; Imported events

(defmacro org-caldav-deletions-test-both (text &rest body)
  "Run BODY twice with an inbox with TEXT, for syncs in both places."
  (declare (indent 1) (debug t))
  `(dolist (place '(background foreground))
     (org-caldav-test-with-calendar ,text
       (org-caldav-deletions-test-in place
         ,@body))))

(defun org-caldav-deletions-test-put-all (prefix count)
  "Store COUNT invitations with the UIDs PREFIX1 and so on."
  (dolist (uid (org-caldav-deletions-test-uids prefix count))
    (org-caldav-deletions-test-put uid (concat "Event " uid))))

(defun org-caldav-deletions-test-status (events uid)
  "Return the status of UID in the list EVENTS, or `none'."
  (if-let* ((event (assoc uid events)))
      (org-caldav-event-status event)
    'none))

(defun org-caldav-deletions-test-inactive (text &rest titles)
  "Return TEXT with an inactive timestamp in the entries called TITLES."
  (dolist (title titles text)
    (should (string-match
             (format "^\\*+ %s\n:PROPERTIES:\n\\(?::.*\n\\)+?:END:\n\n?\\(<\\(.*\\)>\\)$"
                     (regexp-quote title))
             text))
    (setq text (replace-match (concat "[" (match-string 2 text) "]") t t text 1))))

(ert-deftest org-caldav-deletions-imported ()
  "The entry of an imported event goes when its event does."
  (org-caldav-deletions-test-both (org-caldav-deletions-test-meetings 1)
    (org-caldav-deletions-test-put-all "a" 3)
    (sync #'org-caldav-sync)
    (org-caldav-deletions-test-remove "a1" "a2")
    (pcase-let ((`(,warnings . ,requests) (sync #'org-caldav-sync)))
      (should-not warnings)
      ;; The server confirms each one, and nothing changes there.
      (should (= 2 (cl-count "GET" requests :test #'equal)))
      (should-not (cl-intersection requests '("PUT" "DELETE") :test #'equal)))
    (should (equal (org-caldav-sync-summary) "org-caldav sync: 2 deleted."))
    (should (equal (org-caldav-deletions-test-headings inbox) '("Meeting 1" "Event a3")))
    (should (equal (sort (mapcar #'car (funcall state)) #'string<) '("a3" "m1")))
    ;; The export never had these entries, so it is still good.
    (should (member (cdr (sync #'org-caldav-sync)) '(("PROPFIND") ("PROPFIND" "PROPFIND"))))
    (when (eq place 'background)
      (should (= 1 (length org-caldav-test-requests))))
    (should-not org-caldav-sync-result)))

(ert-deftest org-caldav-deletions-imported-limit ()
  "Too many entries to delete stay, and the rest of the sync is done."
  (org-caldav-deletions-test-both (org-caldav-deletions-test-meetings 1)
    (org-caldav-deletions-test-put-all "a" 9)
    (sync #'org-caldav-sync)
    (org-caldav-deletions-test-remove "a1" "a2" "a3" "a4")
    (org-caldav-deletions-test-put "a5" "Moved")
    (org-caldav-deletions-test-put "b1" "New")
    (with-current-buffer inbox
      (goto-char (point-min))
      (insert (string-replace "m1" "m2" (org-caldav-deletions-test-meetings 1)))
      (save-buffer))
    (let (text)
      (dolist (expected '("org-caldav sync: 2 imported, 1 exported, 4 not deleted."
                          "org-caldav sync: 4 not deleted."))
        (pcase-let ((`(,warnings . ,requests) (sync #'org-caldav-sync)))
          (should (equal (mapcar (lambda (warning)
                                   (replace-regexp-in-string
                                    "Event a[1-4], .*Event a[1-4]"
                                    (lambda (names)
                                      (save-match-data
                                        (string-join (sort (split-string names ", ") #'string<)
                                                     ", ")))
                                    warning))
                                 warnings)
                         '("Too many deletions from Org: 4, and the limit is 3.
They are: Event a1, Event a2, Event a3, Event a4.
Their events are gone from the calendar.  The sync kept the entries, and did the rest.
To delete them, use `M-x org-caldav-sync-allow-deletions'.
To keep them out of the agenda instead, set `org-caldav-delete-org-entries' to `deactivate'.")))
          (should (equal (org-caldav-sync-summary) expected))
          ;; No request for what the sync does not touch.
          (should (= (if text 0 2)
                     (cl-count-if (lambda (request)
                                    (and (equal (car request) "GET")
                                         (string-match-p "\\`[ab]" (cdr request))))
                                  org-caldav-test-requests)))
          (should-not (member "DELETE" requests))
          (setq text (org-caldav-test-text inbox))
          (should (= 12 (org-caldav-test-count text "^<.*>$")))))
      (should (equal (sort (org-caldav-deletions-test-headings inbox) #'string<)
                     '("Event a1" "Event a2" "Event a3" "Event a4" "Event a6" "Event a7"
                       "Event a8" "Event a9" "Meeting 1" "Meeting 1" "Moved" "New")))
      (should (org-caldav-test-event "m2"))
      (should-not (car (sync #'org-caldav-sync-allow-deletions)))
      (should (equal (org-caldav-sync-summary) "org-caldav sync: 4 deleted."))
      (should-not (string-match-p "Event a[1-4]" (org-caldav-test-text inbox)))
      (should (= 8 (length (funcall state)))))))

(ert-deftest org-caldav-deletions-imported-only-from-calendar ()
  "A sync only from the calendar finds the imported events that are gone."
  (org-caldav-deletions-test-both ""
    (let ((org-caldav-sync-direction 'cal->org))
      (org-caldav-deletions-test-put-all "a" 3)
      (sync #'org-caldav-sync)
      (org-caldav-deletions-test-remove "a1")
      (sync #'org-caldav-sync)
      (should (equal (sort (org-caldav-deletions-test-headings inbox) #'string<)
                     '("Event a2" "Event a3"))))))

(ert-deftest org-caldav-deletions-not-listed ()
  "An event that the server has, but does not list, is not gone."
  (org-caldav-deletions-test-both (org-caldav-deletions-test-meetings 4)
    (org-caldav-deletions-test-put-all "a" 3)
    (sync #'org-caldav-sync)
    (let ((text (org-caldav-test-text inbox)))
      (setq org-caldav-test-unlisted '("a1" "m1" "a2"))
      ;; Not a clear answer either.
      (setq org-caldav-test-hook (lambda (method uid)
                                   (when (and (equal method "GET") (equal uid "a2")) 403)))
      (cl-incf org-caldav-test-ctag)
      (dolist (org-caldav-delete-org-entries '(always deactivate))
        (dotimes (_ 2)
          (should-not (car (sync #'org-caldav-sync)))
          (should (equal (sort (mapcar #'cdr org-caldav-sync-result)
                               (lambda (a b) (string< (car a) (car b))))
                         '(("a1" not-listed error:cal->org) ("a2" not-listed error:cal->org)
                           ("m1" not-listed error:cal->org))))
          (should (equal text (org-caldav-test-text inbox)))))
      ;; Once they are listed again, there is nothing to do.
      (setq org-caldav-test-unlisted nil)
      (cl-incf org-caldav-test-ctag)
      (sync #'org-caldav-sync)
      (should-not org-caldav-sync-result)
      (should (equal text (org-caldav-test-text inbox)))
      ;; An event that is gone for good.
      (org-caldav-deletions-test-remove "a2")
      (setq org-caldav-test-hook (lambda (method _uid) (when (equal method "GET") 410)))
      (sync #'org-caldav-sync)
      (should-not (string-search "Event a2" (org-caldav-test-text inbox))))))

(ert-deftest org-caldav-deletions-list-fails ()
  "Without a list of events, nothing counts as deleted."
  (org-caldav-deletions-test-both (org-caldav-deletions-test-meetings 1)
    (org-caldav-deletions-test-put-all "a" 1)
    (sync #'org-caldav-sync)
    (org-caldav-deletions-test-put "a2" "New")
    (setq org-caldav-test-hook (lambda (method _uid) (when (equal method "PROPFIND") 403)))
    (let ((before (org-caldav-deletions-test-situation inbox)))
      (sync #'org-caldav-sync)
      (should (equal before (org-caldav-deletions-test-situation inbox))))))

(ert-deftest org-caldav-deletions-days-in-past ()
  "An old event that is not exported anymore is still in the calendar."
  (org-caldav-deletions-test-both (org-caldav-deletions-test-meetings 1)
    (let ((org-caldav-days-in-past 30))
      (dolist (uid '("a1" "a2"))
        (org-caldav-test-put
         uid (string-replace "2030" "2020"
                             (org-caldav-test-ics
                              uid uid "ATTENDEE;PARTSTAT=ACCEPTED:mailto:me@example.com\r\n"))))
      (sync #'org-caldav-sync)
      (cl-incf org-caldav-test-ctag)
      (sync #'org-caldav-sync)
      (should-not org-caldav-sync-result)
      (should (= 3 (length (org-caldav-deletions-test-headings inbox))))
      (org-caldav-deletions-test-remove "a1")
      (sync #'org-caldav-sync)
      (should (equal (org-caldav-deletions-test-headings inbox) '("Meeting 1" "a2"))))))

(ert-deftest org-caldav-deletions-refiled ()
  "An entry in a file that is not synced stays, with inactive timestamps."
  (org-caldav-deletions-test-both ""
    (org-caldav-deletions-test-put-all "a" 4)
    (sync #'org-caldav-sync)
    (let* ((file (expand-file-name "work.org" org-caldav-save-directory))
           (org-caldav-max-deletions 0)
           (text (org-caldav-test-text inbox))
           (buffer (progn (write-region text nil file nil 'silent)
                          (find-file-noselect file))))
      (unwind-protect
          (progn
            (with-current-buffer buffer
              (goto-char (point-min))
              (re-search-forward "^\\* Event a4")
              (delete-region (org-entry-beginning-position) (org-entry-end-position))
              (save-buffer)
              (setq text (org-caldav-test-text buffer)))
            (with-current-buffer inbox
              (goto-char (org-find-property "ID" "a4"))
              (let ((entry (buffer-substring (org-entry-beginning-position)
                                             (org-entry-end-position))))
                (erase-buffer)
                (insert entry))
              (save-buffer))
            (dolist (uid '("a1" "a2" "a3"))
              (org-id-add-location uid file))
            (org-caldav-deletions-test-remove "a1")
            (should-not (car (sync #'org-caldav-sync)))
            (should (equal (org-caldav-sync-summary) "org-caldav sync: 1 made inactive."))
            (should (equal (org-caldav-test-text buffer)
                           (org-caldav-deletions-test-inactive text "Event a1")))
            (should (eq 'gone (org-caldav-deletions-test-status (funcall state) "a1")))
            (org-caldav-deletions-test-put-all "a" 1)
            (sync #'org-caldav-sync)
            (with-current-buffer buffer
              (save-buffer))
            (should (equal (org-caldav-test-text buffer) text))
            (should (equal (org-caldav-deletions-test-headings inbox) '("Event a4"))))
        (with-current-buffer buffer
          (set-buffer-modified-p nil))
        (kill-buffer buffer)))))

(ert-deftest org-caldav-deletions-reply ()
  "A reply that waits to be sent changes nothing about an event that is gone."
  (org-caldav-deletions-test-both ""
    (org-caldav-deletions-test-put-all "a" 3)
    (sync #'org-caldav-sync)
    (with-current-buffer inbox
      (org-map-entries (lambda () (org-entry-put nil "REPLY" "Accepted")))
      (save-buffer))
    (org-caldav-deletions-test-remove "a1")
    (setq org-caldav-test-unlisted '("a2"))
    (should-not (car (sync #'org-caldav-sync)))
    (should (equal (sort (org-caldav-deletions-test-headings inbox) #'string<)
                   '("Event a2" "Event a3")))
    (should-not (org-caldav-test-event "a1"))
    ;; The server has this one, so it gets the answer.
    (should (string-match-p "PARTSTAT=ACCEPTED" (org-caldav-test-event "a2")))
    (should (string-match-p "PARTSTAT=ACCEPTED" (org-caldav-test-event "a3")))))

(ert-deftest org-caldav-deletions-ask ()
  "An imported entry that the user keeps leaves the agenda, without another question."
  (org-caldav-deletions-test-both (org-caldav-deletions-test-meetings 4)
    (org-caldav-deletions-test-put-all "a" 3)
    (sync #'org-caldav-sync)
    (let ((org-caldav-delete-org-entries 'ask)
          (text (org-caldav-test-text inbox))
          questions)
      (org-caldav-deletions-test-remove "a1" "a2" "m1")
      (cl-letf (((symbol-function 'y-or-n-p)
                 (lambda (prompt)
                   (push prompt questions)
                   (string-search "a2" prompt))))
        (sync #'org-caldav-sync)
        (should (equal (sort questions #'string<)
                       '("Delete 'Event a1' locally? " "Delete 'Event a2' locally? "
                         "Delete 'Meeting 1' locally? ")))
        (setq text (org-caldav-deletions-test-inactive text "Event a1"))
        (should (string-match "^\\* Event a2\n\\(?:[^*].*\n\\|\n\\)*" text))
        (setq text (replace-match "" t t text))
        (should (equal text (org-caldav-test-text inbox)))
        ;; An entry that comes from Org is still open.
        (setq questions nil)
        (cl-incf org-caldav-test-ctag)
        (sync #'org-caldav-sync)
        (should (equal questions '("Delete 'Meeting 1' locally? ")))
        (should (equal text (org-caldav-test-text inbox)))))))

(ert-deftest org-caldav-deletions-never ()
  "An option keeps all entries as they are."
  (org-caldav-deletions-test-both ""
    (org-caldav-deletions-test-put-all "a" 3)
    (sync #'org-caldav-sync)
    (let ((org-caldav-delete-org-entries 'never)
          (org-caldav-max-deletions 0)
          (text (org-caldav-test-text inbox)))
      (org-caldav-deletions-test-remove "a1")
      (dotimes (n 2)
        (let ((result (sync #'org-caldav-sync)))
          (should-not (car result))
          (should-not (member "GET" result))
          ;; The second sync in the background only asks for the tag.
          (when (and (= n 1) (eq place 'background))
            (should (equal (cdr result) '("PROPFIND")))))
        (should (equal text (org-caldav-test-text inbox)))))))

(ert-deftest org-caldav-deletions-deactivate ()
  "Another option only makes the timestamps inactive, for any number of entries."
  (org-caldav-deletions-test-both (org-caldav-deletions-test-meetings 2)
    (org-caldav-deletions-test-put-all "a" 6)
    (sync #'org-caldav-sync)
    (let ((org-caldav-delete-org-entries 'deactivate)
          (org-caldav-max-deletions 0)
          (text (org-caldav-test-text inbox)))
      (org-caldav-deletions-test-remove "a1" "a2" "a3" "a4" "a5" "m1")
      (should-not (car (sync #'org-caldav-sync)))
      ;; All events are asked for at once.
      (should (<= (cl-count "PROPFIND" org-caldav-test-requests :key #'car :test #'equal) 4))
      (should (equal (org-caldav-sync-summary) "org-caldav sync: 6 made inactive."))
      (setq text (org-caldav-deletions-test-inactive
                  text "Event a1" "Event a2" "Event a3" "Event a4" "Event a5" "Meeting 1"))
      (should (equal text (org-caldav-test-text inbox)))
      ;; Once is enough.
      (let ((requests (cdr (sync #'org-caldav-sync))))
        (should-not (cl-set-difference requests '("PROPFIND") :test #'equal))
        (when (eq place 'background)
          (should (= 1 (length requests)))))
      (cl-incf org-caldav-test-ctag)
      (should-not (cl-set-difference (cdr (sync #'org-caldav-sync)) '("PROPFIND") :test #'equal))
      (should-not org-caldav-sync-result)
      (should (equal text (org-caldav-test-text inbox)))
      (should (equal (org-caldav-deletions-test-calendar) '("a6" "m2")))
      ;; The user can still decide to delete them.
      (let ((org-caldav-delete-org-entries 'always))
        (should (string-match-p "\\`Too many deletions from Org: 6, "
                                (caar (sync #'org-caldav-sync))))
        (should (equal text (org-caldav-test-text inbox)))
        (should-not (car (sync #'org-caldav-sync-allow-deletions))))
      (should (equal (org-caldav-deletions-test-headings inbox) '("Meeting 2" "Event a6")))
      (should (= 2 (length (funcall state)))))))

;;; Entries that stay

(defun org-caldav-deletions-test-add-notes (inbox)
  "Add text and a child to the entry of the event a1 in the buffer INBOX."
  (with-current-buffer inbox
    (goto-char (org-find-property "ID" "a1"))
    (re-search-forward "^<.*>\n")
    (insert "<2030-01-08 Tue 10:00 +1w>--<2030-01-08 Tue 11:00 +1w>\n"
            "Called at\n<2030-01-02 Wed 09:00>\n"
            "** Notes\n:PROPERTIES:\n:ID: notes\n:END:\n<2030-01-03 Thu 09:00>\n")
    (save-buffer)))

(ert-deftest org-caldav-deletions-inactive ()
  "An entry with children leaves the agenda, until its event is back."
  (dolist (changes '(title-and-timestamp title-only))
    (org-caldav-deletions-test-both ""
      (setq org-caldav-sync-changes-to-org changes)
      (org-caldav-deletions-test-put-all "a" 4)
      (sync #'org-caldav-sync)
      (org-caldav-deletions-test-add-notes inbox)
      (let* ((org-caldav-max-deletions 0)
             (event (gethash "a1" org-caldav-test-events))
             (text (org-caldav-test-text inbox))
             (inactive (string-replace
                        "<2030-01-08 Tue 10:00 +1w>--<2030-01-08 Tue 11:00 +1w>"
                        "[2030-01-08 Tue 10:00 +1w]--[2030-01-08 Tue 11:00 +1w]"
                        (org-caldav-deletions-test-inactive text "Event a1"))))
        (org-caldav-deletions-test-remove "a1")
        (let ((warnings (car (sync #'org-caldav-sync))))
          (should (= 1 (length warnings)))
          (should (string-match-p "children:\n  - Event a1\n" (car warnings))))
        (should (equal inactive (org-caldav-test-text inbox)))
        ;; Not again, also in another session.
        (setq org-caldav--kept-entries nil)
        (cl-incf org-caldav-test-ctag)
        (pcase-let ((`(,warnings . ,requests) (sync #'org-caldav-sync)))
          (should-not warnings)
          (should-not (member "GET" requests)))
        (should-not org-caldav-sync-result)
        (should (equal inactive (org-caldav-test-text inbox)))
        ;; A server that lists the event, but does not have it.
        (org-caldav-test-put "a1" (cdr event))
        (setq org-caldav-test-hook (lambda (method _uid) (when (equal method "GET") 404)))
        (should-not (car (sync #'org-caldav-sync)))
        (should (equal inactive (org-caldav-test-text inbox)))
        ;; The same event, and not a new one.
        (setq org-caldav-test-hook nil)
        (puthash "a1" event org-caldav-test-events)
        (cl-incf org-caldav-test-ctag)
        (sync #'org-caldav-sync)
        (should (equal (org-caldav-sync-summary) "org-caldav sync: 1 imported."))
        (should (equal (if (eq changes 'title-only)
                           text
                         (replace-regexp-in-string "^<2030-01-08.*\n" "" text))
                       (org-caldav-test-text inbox)))
        (should (= 4 (length (funcall state))))
        (sync #'org-caldav-sync)
        (should-not org-caldav-sync-result)))))

(ert-deftest org-caldav-deletions-inactive-still-exported ()
  "An entry with a second timestamp does not bring its event back."
  (org-caldav-deletions-test-both
      (concat (org-caldav-deletions-test-meetings 1 "Text\n<2030-01-05 Sat 10:00>\n** Notes\n")
              (string-replace "m1" "m2" (org-caldav-deletions-test-meetings 1)))
    (org-caldav-deletions-test-put-all "a" 2)
    (sync #'org-caldav-sync)
    (org-caldav-deletions-test-remove "m1")
    (should (= 1 (length (car (sync #'org-caldav-sync)))))
    (let ((text (org-caldav-test-text inbox)))
      (should (string-match-p "^\\[2030-01-01 Tue 10:00-11:00\\]\nText\n<2030-01-05 Sat 10:00>$" text))
      (setq org-caldav--kept-entries nil)
      (cl-incf org-caldav-test-ctag)
      (pcase-let ((`(,warnings . ,requests) (sync #'org-caldav-sync)))
        (should-not warnings)
        (should-not (cl-set-difference requests '("PROPFIND") :test #'equal)))
      (should (equal text (org-caldav-test-text inbox))))
    ;; A change in Org does, as for any entry that comes from there.
    (with-current-buffer inbox
      (goto-char (point-min))
      (insert "* New\n")
      (search-forward "Meeting 1")
      (insert " again")
      (save-buffer))
    (sync #'org-caldav-sync)
    (should (org-caldav-test-event "m1"))))

(ert-deftest org-caldav-deletions-back-fails ()
  "An event that is back, but that Org cannot take, is imported once it can."
  (org-caldav-deletions-test-both ""
    (org-caldav-deletions-test-put-all "a" 4)
    (sync #'org-caldav-sync)
    (org-caldav-deletions-test-add-notes inbox)
    (org-caldav-deletions-test-remove "a1")
    (sync #'org-caldav-sync)
    (let ((text (org-caldav-test-text inbox)))
      (org-caldav-test-put "a1" "BEGIN:VCALENDAR\r\nVERSION:2.0\r\nEND:VCALENDAR\r\n")
      (sync #'org-caldav-sync)
      (should (equal (org-caldav-sync-summary) "org-caldav sync: 1 errors."))
      (should (equal text (org-caldav-test-text inbox)))
      (setq org-caldav-sync-changes-to-org 'title-only)
      (org-caldav-deletions-test-put-all "a" 1)
      (sync #'org-caldav-sync)
      (should-not (string-match-p "^\\[" (org-caldav-test-text inbox))))))

(ert-deftest org-caldav-deletions-user-deletes ()
  "The user can delete an entry that stayed, and its event can come back."
  (org-caldav-deletions-test-both ""
    (org-caldav-deletions-test-put-all "a" 4)
    (sync #'org-caldav-sync)
    (org-caldav-deletions-test-add-notes inbox)
    (let ((delete (lambda ()
                    (with-current-buffer inbox
                      (goto-char (org-find-property "ID" "a1"))
                      (org-back-to-heading)
                      (delete-region (point) (save-excursion (org-end-of-subtree t t)))
                      (save-buffer)))))
      (org-caldav-deletions-test-remove "a1")
      (sync #'org-caldav-sync)
      (funcall delete)
      (sync #'org-caldav-sync)
      (should (= 3 (length (funcall state))))
      ;; Between two syncs, the event is back and its entry is not.
      (org-caldav-deletions-test-put-all "a" 1)
      (sync #'org-caldav-sync)
      (org-caldav-deletions-test-add-notes inbox)
      (org-caldav-deletions-test-remove "a1")
      (sync #'org-caldav-sync)
      (funcall delete)
      (org-caldav-deletions-test-put-all "a" 1)
      (should-not (car (sync #'org-caldav-sync)))
      (should (equal (org-caldav-sync-summary) "org-caldav sync: 1 imported."))
      (should (= 1 (cl-count "Event a1" (org-caldav-deletions-test-headings inbox)
                             :test #'equal))))))

(defun org-caldav-deletions-test-split (child sync)
  "Import a series with the function SYNC, and split it if CHILD is non-nil.
CHILD is the UID of the new series.  There are other events as well."
  (org-caldav-deletions-test-put-all "b" 3)
  (org-caldav-deletions-test-put "a1@x" "Series")
  (funcall sync #'org-caldav-sync)
  (when child
    (org-caldav-deletions-test-put child "Series later")
    (funcall sync #'org-caldav-sync)))

(ert-deftest org-caldav-deletions-series ()
  "The entry of a series stays for the series that was split off from it."
  (let ((child "a1_R20300105T100000@x"))
    (cl-flet ((series (inbox)
                (with-current-buffer inbox
                  (delq nil (org-map-entries
                             (lambda ()
                               (when (string-search "Series" (org-get-heading t t t t))
                                 (list (org-outline-level) (org-get-heading t t t t)
                                       (progn (org-end-of-meta-data t)
                                              (char-after))))))))))
      (org-caldav-deletions-test-both ""
        ;; The child goes alone.
        (org-caldav-deletions-test-split child #'sync)
        (should (equal (series inbox) '((1 "Series" ?<) (2 "Series later" ?<))))
        (org-caldav-deletions-test-remove child)
        (should-not (car (sync #'org-caldav-sync)))
        (should (equal (series inbox) '((1 "Series" ?<)))))
      (org-caldav-deletions-test-both ""
        ;; First the old series, then the new one.
        (org-caldav-deletions-test-split child #'sync)
        (org-caldav-deletions-test-remove "a1@x")
        (should (string-match-p "children" (caar (sync #'org-caldav-sync))))
        (should (equal (series inbox) '((1 "Series" ?\[) (2 "Series later" ?<))))
        (org-caldav-deletions-test-put child "Series moved")
        (sync #'org-caldav-sync)
        (should (equal (series inbox) '((1 "Series" ?\[) (2 "Series moved" ?<))))
        (org-caldav-deletions-test-remove child)
        (should-not (car (sync #'org-caldav-sync)))
        (should-not (series inbox))
        (should (= 3 (length (funcall state)))))
      (org-caldav-deletions-test-both ""
        ;; Both at once, which count as two.
        (org-caldav-deletions-test-split child #'sync)
        (org-caldav-deletions-test-remove "a1@x" child)
        (setq org-caldav-max-deletions 1)
        (should (string-match-p "\\`Too many deletions from Org: 2, "
                                (caar (sync #'org-caldav-sync))))
        (setq org-caldav-max-deletions 2)
        (should-not (car (sync #'org-caldav-sync)))
        (should-not (series inbox)))
      (org-caldav-deletions-test-both ""
        ;; The new series arrives while the old one goes.
        (org-caldav-deletions-test-split nil #'sync)
        (org-caldav-deletions-test-remove "a1@x")
        (org-caldav-deletions-test-put child "Series later")
        (sync #'org-caldav-sync)
        (should (equal (series inbox) '((1 "Series" ?\[) (2 "Series later" ?<))))))))

(ert-deftest org-caldav-deletions-ask-children ()
  "An entry stays if the user wants to keep one of its children."
  (let ((child "a1_R20300105T100000@x"))
    (org-caldav-deletions-test-both ""
      (org-caldav-deletions-test-split child #'sync)
      (org-caldav-deletions-test-remove "a1@x" child)
      (let ((org-caldav-delete-org-entries 'ask)
            questions)
        (cl-letf (((symbol-function 'y-or-n-p)
                   (lambda (prompt)
                     (push prompt questions)
                     (not (string-search "later" prompt)))))
          (sync #'org-caldav-sync)
          (should (equal questions '("Delete 'Series later' locally? ")))
          (should (cl-subsetp '("Series" "Series later") (org-caldav-deletions-test-headings inbox)
                              :test #'equal))
          (should (= 2 (org-caldav-test-count (org-caldav-test-text inbox) "^\\[.*\\]$"))))))))

;;; Entries from Org

(ert-deftest org-caldav-deletions-export-inactive ()
  "An entry with an inactive timestamp has an event if Org exports it."
  (require 'ox-icalendar)
  (dolist (with '(active t inactive))
    (let ((org-icalendar-with-timestamps with)
          (org-icalendar-use-scheduled '(event-if-not-todo)))
      (org-caldav-deletions-test-both
          (concat "* One\n:PROPERTIES:\n:ID: one\n:END:\n[2030-01-01 Tue 10:00-11:00]\n"
                  "* Two\nSCHEDULED: [2030-01-02 Wed 10:00-11:00]\n:PROPERTIES:\n:ID: two\n:END:\n"
                  "* Three\n:PROPERTIES:\n:ID: three\n:END:\n<2030-01-03 Thu 10:00-11:00>\n")
        (sync #'org-caldav-sync)
        (should (equal (mapcar (lambda (uid) (and (org-caldav-test-event uid) t)) '("one" "two" "three"))
                       (list (not (eq with 'active)) t (not (eq with 'inactive)))))))))

(defmacro org-caldav-deletions-test-dates (&rest body)
  "Run BODY twice, for syncs in both places, that change dates in Org.
There are three events with entries from Org, and the time zone is UTC."
  (declare (indent 0) (debug t))
  `(let ((zone (getenv "TZ"))
         (org-caldav-sync-changes-to-org 'title-and-timestamp))
     (unwind-protect
         (progn
           (setenv "TZ" "UTC0")
           (org-caldav-deletions-test-both (org-caldav-deletions-test-meetings 3)
             (setq org-caldav-sync-changes-to-org 'title-and-timestamp)
             (sync #'org-caldav-sync)
             ,@body))
       (setenv "TZ" zone))))

(defun org-caldav-deletions-test-entries (inbox)
  "Return the text of each entry with an ID like x1 in the buffer INBOX.
Leave out the blank line that the import inserts after the drawer."
  (org-caldav-test-text inbox)
  (with-current-buffer inbox
    (delq nil (org-map-entries
               (lambda ()
                 (when (string-prefix-p "x" (org-entry-get nil "ID"))
                   (string-replace
                    ":END:\n\n" ":END:\n"
                    (buffer-substring-no-properties
                     (org-entry-beginning-position) (org-entry-end-position)))))))))

(defun org-caldav-deletions-test-insert (inbox entries)
  "Add ENTRIES, whose timestamp is @, to the buffer INBOX, with IDs like x1.
Return a function from a timestamp to the text of the entries with it."
  (let* ((number 0)
         (entries (mapcar (lambda (entry)
                            (replace-regexp-in-string
                             "\\`.*\n" (format "\\&:PROPERTIES:\n:ID: x%d\n:END:\n" (cl-incf number))
                             entry))
                          entries))
         (with (lambda (timestamp)
                 (mapcar (lambda (entry) (string-replace "@" timestamp entry)) entries))))
    (with-current-buffer inbox
      (goto-char (point-max))
      (apply #'insert (funcall with "<2030-01-01 Tue 10:00-11:00>"))
      (save-buffer))
    with))

(ert-deftest org-caldav-deletions-own-places ()
  "A timestamp that the user wrote elsewhere changes there."
  (org-caldav-deletions-test-dates
    (let* ((uids '("x1" "x2" "x3" "x4" "x5" "x6"))
           (with (org-caldav-deletions-test-insert
                  inbox '("* Meeting @\nText\n" "* @ Meeting\n" "* Meeting\nCall at @ or later\n"
                          ;; On a line of its own, but not the first one.
                          "* Meeting\n[2029-12-31 Mon]\n@\nText\n" "* Meeting\nText\n\n  @\n  More\n"
                          "* Meeting\n#+begin_src text\n<2029-12-31 Mon>\n#+end_src\n@\n"))))
      (setq org-caldav-max-deletions 0)
      (sync #'org-caldav-sync)
      (cl-flet ((put (from to)
                  (dolist (uid uids)
                    (org-caldav-test-put uid (string-replace from to (org-caldav-test-event uid))))
                  (should-not (car (sync #'org-caldav-sync)))
                  (should (equal (org-caldav-sync-summary) "org-caldav sync: 6 imported."))
                  (let ((entries (org-caldav-deletions-test-entries inbox)))
                    (cl-incf org-caldav-test-ctag)
                    (pcase-let ((`(,warnings . ,requests) (sync #'org-caldav-sync)))
                      (should-not warnings)
                      (should-not (member "PUT" requests)))
                    (should (equal entries (org-caldav-deletions-test-entries inbox)))
                    entries)))
        (should (equal (put "20300101" "20300102") (funcall with "<2030-01-02 Wed 10:00-11:00>")))
        (should (equal (put "SUMMARY:" "EXDATE:20300102T100000\r\nSUMMARY:")
                       (funcall with "[2030-01-02 Wed 10:00-11:00]")))
        (should (equal (put "EXDATE:20300102T100000" "COMMENT:Back")
                       (funcall with "<2030-01-02 Wed 10:00-11:00>")))
        (let* ((first "<2030-01-02 Wed 10:00-11:00>")
               (second "<2030-01-09 Wed 10:00-11:00>")
               (entries (put "COMMENT:Back" "RRULE:FREQ=WEEKLY;COUNT=2")))
          ;; Two of them do not fit into a heading or a sentence.
          (should (equal (seq-take entries 3)
                         (mapcar (lambda (entry)
                                   (string-replace
                                    ":END:\n" (concat ":END:\n" first "\n" second "\n") entry))
                                 (seq-take (funcall with "[2030-01-02 Wed 10:00-11:00]") 3))))
          (should (equal (seq-drop entries 3)
                         (seq-drop (cl-mapcar
                                    (lambda (entry indent)
                                      (string-replace first (concat first "\n" indent second) entry))
                                    (funcall with first) '("" "" "" "" "  " ""))
                                   3)))
          (dolist (entry (put "COUNT=2" "COUNT=1"))
            (should (= 1 (org-caldav-test-count entry first)))
            (should-not (string-search second entry))))))))

(ert-deftest org-caldav-deletions-new-title ()
  "A timestamp in a heading is no part of the title, which Org exports with it."
  (org-caldav-deletions-test-dates
    (org-caldav-deletions-test-insert
     inbox '("* Meeting @\n" "* @ Meeting\n" "* TODO-free @ Bob :work:\n" "* @\n" "* @ [2029-12-31 Mon]Meeting\n"))
    (setq org-caldav-sync-changes-to-org 'title-only)
    (sync #'org-caldav-sync)
    (cl-flet ((headings ()
                ;; Org aligns the tags.
                (mapcar (lambda (entry) (string-join (split-string (car (split-string entry "\n"))) " "))
                        (org-caldav-deletions-test-entries inbox))))
      (let ((before (headings)))
        (dolist (uid '("x1" "x2" "x3" "x4" "x5"))
          (org-caldav-test-put
           uid (string-replace "SEQUENCE:" "LOCATION:Here\r\nSEQUENCE:" (org-caldav-test-event uid))))
        (sync #'org-caldav-sync)
        (should (equal (org-caldav-sync-summary) "org-caldav sync: 5 imported."))
        (should (equal before (headings))))
      (dolist (uid '("x1" "x2" "x3" "x4" "x5"))
        (org-caldav-test-put
         uid (replace-regexp-in-string "^SUMMARY:.*" "SUMMARY:Lunch\r" (org-caldav-test-event uid))))
      (sync #'org-caldav-sync)
      (let ((date "<2030-01-01 Tue 10:00-11:00>"))
        (should (equal (headings)
                       (list (format "* Lunch %s" date) (format "* %s Lunch" date)
                             (format "* Lunch %s :work:" date) (format "* %s Lunch" date)
                             (format "* %s [2029-12-31 Mon] Lunch" date))))))))

(ert-deftest org-caldav-deletions-title ()
  "The title of an event can ask for a keyword before its first timestamp."
  (org-caldav-deletions-test-dates
    (cl-flet ((put (day count)
                (org-caldav-test-put
                 "a1" (string-replace
                       "20300101" (format "203001%02d" day)
                       (org-caldav-test-ics "a1" "S: Event a1" (format "RRULE:FREQ=WEEKLY;COUNT=%d\r\n" count))))
                (sync #'org-caldav-sync)
                (let ((text (org-caldav-test-text inbox)))
                  (string-match "^\\* S: Event a1\n" text)
                  (with-temp-buffer
                    (insert (substring text (match-end 0)))
                    (goto-char (point-min))
                    (flush-lines "^:\\|^$")
                    (buffer-string)))))
      (should (equal (put 1 1) "SCHEDULED: <2030-01-01 Tue 10:00-11:00>\n"))
      (should (equal (put 8 2) "SCHEDULED: <2030-01-08 Tue 10:00-11:00>\n<2030-01-15 Tue 10:00-11:00>\n"))
      (should (equal (put 2 1) "SCHEDULED: <2030-01-02 Wed 10:00-11:00>\n")))))

;;; Events without an instance

(defun org-caldav-deletions-test-put-series (uid &rest canceled)
  "Store the invitation UID to three weekly meetings.
CANCELED are the days in January of those that are canceled."
  (org-caldav-test-put
   uid (org-caldav-test-ics
        uid (concat "Event " uid)
        (concat "ATTENDEE;PARTSTAT=NEEDS-ACTION:mailto:me@example.com\r\n"
                "RRULE:FREQ=WEEKLY;COUNT=3\r\n"
                (mapconcat (lambda (day) (format "EXDATE:203001%02dT100000Z\r\n" day))
                           canceled "")))))

(defun org-caldav-deletions-test-cancel (uid &optional line)
  "Cancel the event UID in the calendar with the property LINE.
Without LINE, it is not canceled anymore."
  (org-caldav-test-put
   uid (string-replace
        "SUMMARY:" (concat line (when line "\r\n") "SUMMARY:")
        (replace-regexp-in-string "^EXDATE:.*\n" "" (org-caldav-test-event uid)))))

(defun org-caldav-deletions-test-edit (inbox uid regexp text)
  "Put TEXT in place of REGEXP in the entry of UID in the buffer INBOX."
  (with-current-buffer inbox
    (goto-char (org-find-property "ID" uid))
    (org-back-to-heading)
    (should (re-search-forward regexp (org-entry-end-position) t))
    (replace-match text t t)
    (save-buffer)))

(ert-deftest org-caldav-deletions-canceled ()
  "A series without an instance leaves the agenda, until one is back."
  (org-caldav-deletions-test-dates
    (org-caldav-deletions-test-put-series "a1")
    (sync #'org-caldav-sync)
    ;; A note that begins like the timestamp of a canceled event.
    (org-caldav-deletions-test-edit
     inbox "a1" "<2030-01-15 Tue 10:00-11:00>\n"
     "<2030-01-15 Tue 10:00-11:00>\n[2030-01-01 Tue 10:05]\nWe talked.\n** Child\n:PROPERTIES:\n:ID: child\n:END:\n<2030-01-02 Wed>\n")
    (let ((text (org-caldav-test-text inbox))
          (all "\n<2030-01-01 Tue 10:00-11:00>\n<2030-01-08 Tue 10:00-11:00>\n<2030-01-15 Tue 10:00-11:00>\n[2030-01-01 Tue 10:05]\n"))
      (should (string-search all text))
      (pcase-dolist (`(,canceled ,timestamps)
                     '(((1 8 15) "[2030-01-01 Tue 10:00-11:00]")
                       ((1 8) "<2030-01-15 Tue 10:00-11:00>")
                       ((15 8 1) "[2030-01-01 Tue 10:00-11:00]")
                       (nil nil)))
        (apply #'org-caldav-deletions-test-put-series "a1" canceled)
        (should-not (car (sync #'org-caldav-sync)))
        (should (equal (org-caldav-sync-summary) "org-caldav sync: 1 imported."))
        (let ((new (if timestamps
                       (string-replace
                        all (concat "\n" timestamps "\n[2030-01-01 Tue 10:05]\n") text)
                     text)))
          (should (equal new (org-caldav-test-text inbox)))
          (should (equal (org-caldav-event-md5 (assoc "a1" (funcall state)))
                         (org-caldav-generate-md5-for-org-entry "a1")))
          ;; Nothing is left to do.
          (cl-incf org-caldav-test-ctag)
          (should-not (cl-set-difference (cdr (sync #'org-caldav-sync)) '("PROPFIND") :test #'equal))
          (should-not org-caldav-sync-result)
          (should (equal new (org-caldav-test-text inbox))))))))

(ert-deftest org-caldav-deletions-canceled-new ()
  "A canceled event has an entry outside the agenda with each value of the option."
  (dolist (changes '(title-and-timestamp title-only timestamp-only all))
    (org-caldav-deletions-test-dates
      (setq org-caldav-sync-changes-to-org changes)
      (cl-flet ((inactive ()
                  (cl-incf org-caldav-test-ctag)
                  (should-not (seq-intersection (cdr (sync #'org-caldav-sync)) '("GET" "PUT" "DELETE")))
                  (should (org-caldav-test-event "m1"))
                  (org-caldav-test-count (org-caldav-test-text inbox) "^\\[2030-01-01 Tue 10:00-11:00\\]$")))
        (org-caldav-deletions-test-put-series "a1" 1 8 15)
        ;; With this value, an entry that has a timestamp keeps it.
        (unless (eq changes 'title-only)
          (org-caldav-deletions-test-cancel "m1" "EXDATE:20300101T100000"))
        (sync #'org-caldav-sync)
        (should (= (inactive) (if (eq changes 'title-only) 1 2)))
        ;; Something else changes.
        (org-caldav-deletions-test-put-series "a1" 15 8 1)
        (sync #'org-caldav-sync)
        (should (= (inactive) (if (eq changes 'title-only) 1 2)))
        (org-caldav-deletions-test-put-series "a1" 8 15)
        (org-caldav-deletions-test-cancel "m1")
        (sync #'org-caldav-sync)
        (should (= (inactive) 0))
        (let ((text (org-caldav-test-text inbox)))
          (should (= 4 (org-caldav-test-count text "^<2030-01-01 Tue 10:00-11:00>$")))
          (should (string-match-p "\n\\* Event a1\n\\(?::.*\n\\)+\n<2030" text))
          (should-not (string-search "[2030" text)))))))

(ert-deftest org-caldav-deletions-canceled-own ()
  "The event of an entry that comes from Org stays in the calendar when canceled."
  (org-caldav-deletions-test-dates
    (let* ((active (org-caldav-test-text inbox))
           (inactive (string-replace
                      ":ID: m1\n:END:\n<2030-01-01 Tue 10:00-11:00>\n"
                      ":ID: m1\n:END:\n\n[2030-01-01 Tue 10:00-11:00]\n" active)))
      (org-caldav-deletions-test-cancel "m1" "EXDATE:20300101T100000")
      (sync #'org-caldav-sync)
      (should (equal inactive (org-caldav-test-text inbox)))
      (let ((event (org-caldav-test-event "m1")))
        ;; Changes in Org, first of another entry.
        (org-caldav-deletions-test-edit inbox "m2" "Meeting 2" "Meeting two")
        (sync #'org-caldav-sync)
        (should (equal (org-caldav-sync-summary) "org-caldav sync: 1 exported."))
        (should (equal event (org-caldav-test-event "m1")))
        (org-caldav-deletions-test-edit inbox "m1" "11:00\\]\n" "11:00]\nA note\n")
        (dotimes (_ 2)
          (cl-incf org-caldav-test-ctag)
          (should-not (cl-set-difference (cdr (sync #'org-caldav-sync)) '("PROPFIND") :test #'equal))
          (should-not org-caldav-sync-result))
        (should (equal event (org-caldav-test-event "m1"))))
      ;; The event is back, and stays.
      (org-caldav-deletions-test-cancel "m1")
      (dotimes (_ 3)
        (sync #'org-caldav-sync)
        (should (string-search "\n\n<2030-01-01 Tue 10:00-11:00>\nA note\n" (org-caldav-test-text inbox)))
        (should (org-caldav-test-event "m1"))
        (cl-incf org-caldav-test-ctag))
      (should-not org-caldav-sync-result)
      ;; The user brings it back.
      (org-caldav-deletions-test-cancel "m1" "EXDATE:20300101T100000")
      (sync #'org-caldav-sync)
      (org-caldav-deletions-test-edit
       inbox "m1" "^\\[2030-01-01 Tue 10:00-11:00\\]" "<2030-01-01 Tue 10:00-11:00>")
      (sync #'org-caldav-sync)
      (should-not (string-search "EXDATE" (org-caldav-test-event "m1")))
      ;; Or gives it a new date, and keeps the old one.
      (org-caldav-deletions-test-cancel "m1" "EXDATE:20300101T100000")
      (sync #'org-caldav-sync)
      (org-caldav-deletions-test-edit
       inbox "m1" "11:00\\]\n" "11:00]\n<2030-02-05 Tue 10:00-11:00>\n")
      (sync #'org-caldav-sync)
      (should (string-search "DTSTART:20300205" (org-caldav-test-event "m1")))
      (should-not (string-search "EXDATE" (org-caldav-test-event "m1")))
      (org-caldav-deletions-test-edit
       inbox "m1" "\\[2030-01-01 Tue 10:00-11:00\\]\n<2030-02-05" "<2030-01-01")
      (sync #'org-caldav-sync)
      (should (string-search "DTSTART:20300101" (org-caldav-test-event "m1")))
      ;; Now an inactive timestamp has its usual meaning.
      (org-caldav-deletions-test-edit
       inbox "m1" "^<2030-01-01 Tue 10:00-11:00>" "[2030-01-01 Tue 10:00-11:00]")
      (sync #'org-caldav-sync)
      (should-not (org-caldav-test-event "m1"))
      ;; An entry that the user deletes takes its event along.
      (org-caldav-deletions-test-cancel "m2" "EXDATE:20300101T100000")
      (sync #'org-caldav-sync)
      (should (org-caldav-test-event "m2"))
      (with-current-buffer inbox
        (goto-char (org-find-property "ID" "m2"))
        (delete-region (org-entry-beginning-position) (org-entry-end-position))
        (save-buffer))
      (sync #'org-caldav-sync)
      (should-not (org-caldav-test-event "m2")))))

(ert-deftest org-caldav-deletions-canceled-and-gone ()
  "A canceled event can also leave the calendar, and come back."
  (dolist (back '(nil t))
    (org-caldav-deletions-test-dates
      (org-caldav-deletions-test-put-series "a1")
      (sync #'org-caldav-sync)
      (org-caldav-deletions-test-put-series "a1" 1 8 15)
      (org-caldav-deletions-test-cancel "m1" "EXDATE:20300101T100000")
      (sync #'org-caldav-sync)
      (let ((text (org-caldav-test-text inbox))
            (org-caldav-delete-org-entries 'deactivate)
            (m1 (org-caldav-test-event "m1")))
        (should (= 2 (org-caldav-test-count text "^\\[")))
        (org-caldav-deletions-test-remove "a1" "m1")
        (dotimes (_ 2)
          (sync #'org-caldav-sync)
          (should-not org-caldav-sync-result)
          (should (equal text (org-caldav-test-text inbox)))
          (should (equal '(gone gone)
                         (mapcar (lambda (uid) (org-caldav-deletions-test-status (funcall state) uid))
                                 '("a1" "m1"))))
          (cl-incf org-caldav-test-ctag))
        (apply #'org-caldav-deletions-test-put-series "a1" (unless back '(1 8 15)))
        (org-caldav-test-put "m1" m1)
        (when back
          (org-caldav-deletions-test-cancel "m1"))
        (sync #'org-caldav-sync)
        (if (not back)
            (should (equal text (org-caldav-test-text inbox)))
          (should-not (string-search "[2030" (org-caldav-test-text inbox)))
          (should (= 6 (org-caldav-test-count (org-caldav-test-text inbox) "^<2030"))))
        (cl-incf org-caldav-test-ctag)
        (should-not (member "DELETE" (cdr (sync #'org-caldav-sync))))
        ;; And with the usual option.
        (org-caldav-deletions-test-remove "a1" "m1")
        (let ((org-caldav-delete-org-entries 'always))
          (sync #'org-caldav-sync)
          (should (equal (org-caldav-deletions-test-headings inbox) '("Meeting 2" "Meeting 3"))))))))

(ert-deftest org-caldav-deletions-canceled-not-listed ()
  "A canceled event that the server left out of its list is not gone."
  (org-caldav-deletions-test-dates
    (org-caldav-deletions-test-put-series "a1" 1 8 15)
    (org-caldav-deletions-test-cancel "m1" "EXDATE:20300101T100000")
    (sync #'org-caldav-sync)
    (let ((text (org-caldav-test-text inbox)))
      (setq org-caldav-test-unlisted '("a1" "m1"))
      (cl-incf org-caldav-test-ctag)
      (dotimes (_ 2)
        (sync #'org-caldav-sync)
        (should (equal '(not-listed not-listed) (mapcar #'caddr org-caldav-sync-result)))
        (should (equal text (org-caldav-test-text inbox))))
      (setq org-caldav-test-unlisted nil)
      (cl-incf org-caldav-test-ctag)
      (should-not (member "DELETE" (cdr (sync #'org-caldav-sync))))
      (should-not org-caldav-sync-result)
      (should (org-caldav-test-event "m1")))))

(ert-deftest org-caldav-deletions-canceled-fails ()
  "If Org cannot take a canceled event, the next sync tries again."
  (dolist (changes '(title-and-timestamp title-only))
    (org-caldav-deletions-test-dates
      (org-caldav-deletions-test-cancel "m1" "EXDATE:20300101T100000")
      (sync #'org-caldav-sync)
      (setq org-caldav-sync-changes-to-org changes)
      (let ((text (org-caldav-test-text inbox))
            (before (assoc "m1" (funcall state))))
        (should (org-caldav-event-inactive before))
        ;; After the change of the timestamp.
        (cl-letf* ((step (if (eq changes 'title-only)
                             'org-caldav-change-heading
                           'org-caldav--ensure-blank-line-before-timestamp))
                   (function (symbol-function step))
                   ((symbol-function step)
                    (lambda (&rest arguments)
                      (apply function arguments)
                      (error "Refused"))))
          (org-caldav-deletions-test-cancel "m1")
          (dotimes (_ 2)
            (sync #'org-caldav-sync)
            (should (equal (org-caldav-sync-summary) "org-caldav sync: 1 errors."))
            (should (equal text (org-caldav-test-text inbox)))
            (should (org-caldav-test-event "m1"))
            (let ((after (assoc "m1" (funcall state))))
              (should (equal (org-caldav-event-inactive before) (org-caldav-event-inactive after)))
              (should (equal (org-caldav-event-md5 before) (org-caldav-event-md5 after))))
            (cl-incf org-caldav-test-ctag)))
        (sync #'org-caldav-sync)
        (should (equal (org-caldav-sync-summary) "org-caldav sync: 1 imported."))
        (should-not (string-search "[2030" (org-caldav-test-text inbox)))))))

(ert-deftest org-caldav-deletions-canceled-lost-state ()
  "Without a saved state, or with that of another Emacs, an entry stays the only one."
  (dolist (lose '(all older))
    (org-caldav-deletions-test-dates
      (org-caldav-deletions-test-put-series "a1" 1 8 15)
      (org-caldav-deletions-test-cancel "m1" "EXDATE:20300101T100000")
      (sync #'org-caldav-sync)
      (let ((text (org-caldav-test-text inbox)))
        (cl-flet ((lose-state ()
                    (setq org-caldav-background--snapshots nil)
                    (if (eq lose 'all)
                        (delete-file (org-caldav-sync-state-filename org-caldav-calendar-id))
                      ;; It synced before the events were canceled.
                      (org-caldav--call-with-saved-state
                       (lambda ()
                         (setq org-caldav-event-list
                               (mapcar (lambda (event)
                                         (if (org-caldav-event-inactive event)
                                             (list (car event) (org-caldav-event-md5 event) "old" 0 'synced nil)
                                           event))
                                       org-caldav-event-list))
                         (org-caldav-save-sync-state))))))
          (setq org-caldav-verify-org-deletions t)
          (unwind-protect
              (progn
                (lose-state)
                (should-not (member "DELETE" (cdr (sync #'org-caldav-sync))))
                (should (equal text (org-caldav-test-text inbox)))
                (lose-state)
                (org-caldav-deletions-test-put-series "a1" 1)
                (org-caldav-deletions-test-cancel "m1")
                (sync #'org-caldav-sync)
                (let ((text (org-caldav-test-text inbox)))
                  (should-not (string-search "[2030" text))
                  (should (= 5 (org-caldav-test-count text "^<2030")))
                  (should (= 4 (length (org-caldav-deletions-test-headings inbox))))))
            (setq org-caldav-verify-org-deletions nil)))))))

(ert-deftest org-caldav-deletions-canceled-title ()
  "The title of an event can ask for a keyword before its first timestamp."
  (dolist (changes '(title-and-timestamp title-only))
    (org-caldav-deletions-test-dates
      (setq org-caldav-sync-changes-to-org changes)
      (cl-flet ((put (&rest canceled)
                  (apply #'org-caldav-deletions-test-put-series "a1" canceled)
                  (org-caldav-test-put "a1" (string-replace "SUMMARY:" "SUMMARY:S: " (org-caldav-test-event "a1")))
                  (sync #'org-caldav-sync)
                  (let ((text (org-caldav-test-text inbox)))
                    (string-match "^\\* S: Event a1\n" text)
                    (with-temp-buffer
                      (insert (substring text (match-end 0)))
                      (goto-char (point-min))
                      (flush-lines "^:\\|^$")
                      (buffer-string)))))
        (should (equal (put 1 8 15) "SCHEDULED: [2030-01-01 Tue 10:00-11:00]\n"))
        (if (eq changes 'title-only)
            (should (equal (put) "SCHEDULED: <2030-01-01 Tue 10:00-11:00>\n"))
          (should (equal (put 1) "SCHEDULED: <2030-01-08 Tue 10:00-11:00>\n<2030-01-15 Tue 10:00-11:00>\n"))
          (should (equal (put) "SCHEDULED: <2030-01-01 Tue 10:00-11:00>\n<2030-01-08 Tue 10:00-11:00>\n<2030-01-15 Tue 10:00-11:00>\n"))
          (should (equal (put 8 15) "SCHEDULED: <2030-01-01 Tue 10:00-11:00>\n"))
          (put)
          (should (equal (put 1 8 15) "SCHEDULED: [2030-01-01 Tue 10:00-11:00]\n")))))))

(ert-deftest org-caldav-deletions-canceled-still-exported ()
  "Org can export inactive timestamps too, which does not bring an event back."
  (require 'ox-icalendar)
  (let ((org-icalendar-with-timestamps t))
    (org-caldav-deletions-test-dates
      (org-caldav-deletions-test-cancel "m1" "EXDATE:20300101T100000")
      (sync #'org-caldav-sync)
      (let ((event (org-caldav-test-event "m1")))
        (org-caldav-deletions-test-edit inbox "m1" "11:00\\]\n" "11:00]\nA note\n")
        (dotimes (_ 2)
          (sync #'org-caldav-sync)
          (should-not org-caldav-sync-result)
          (should (equal event (org-caldav-test-event "m1")))
          (cl-incf org-caldav-test-ctag))
        (org-caldav-deletions-test-cancel "m1")
        (sync #'org-caldav-sync)
        (should (string-search "\n<2030-01-01 Tue 10:00-11:00>\nA note" (org-caldav-test-text inbox))))
      ;; Nor does it if the event is gone.
      (let ((org-caldav-delete-org-entries 'deactivate))
        (org-caldav-deletions-test-remove "m1")
        (sync #'org-caldav-sync)
        (org-caldav-deletions-test-edit inbox "m1" "A note" "Another note")
        (dotimes (_ 2)
          (should-not (member "GET" (cdr (sync #'org-caldav-sync))))
          (should-not org-caldav-sync-result)
          (should-not (org-caldav-test-event "m1"))
          (should (eq 'gone (org-caldav-deletions-test-status (funcall state) "m1")))
          (cl-incf org-caldav-test-ctag))
        (org-caldav-deletions-test-edit
         inbox "m1" "^\\[2030-01-01 Tue 10:00-11:00\\]" "<2030-01-01 Tue 10:00-11:00>")
        (sync #'org-caldav-sync)
        (should (org-caldav-test-event "m1"))))))

(ert-deftest org-caldav-deletions-gone-own ()
  "Only the timestamps that a sync made inactive become active again."
  (org-caldav-deletions-test-dates
    (let* ((org-caldav-delete-org-entries 'deactivate)
           (uids '("x1" "x2" "x3"))
           (with (org-caldav-deletions-test-insert
                  inbox '("* Meeting\n[2029-12-31 Mon]\n@\n[2029-12-30 Sun]\nText\n"
                          "* Meeting\n@\n[2029-12-30 Sun]\nText\n"
                          "* Meeting @\n[2029-12-30 Sun]\nText\n"))))
      (sync #'org-caldav-sync)
      (let ((events (mapcar #'org-caldav-test-event uids)))
        (apply #'org-caldav-deletions-test-remove uids)
        (sync #'org-caldav-sync)
        (should (equal (org-caldav-sync-summary) "org-caldav sync: 3 made inactive."))
        (should (equal (org-caldav-deletions-test-entries inbox)
                       (funcall with "[2030-01-01 Tue 10:00-11:00]")))
        ;; The next export does not have the entries.
        (org-caldav-deletions-test-edit inbox "m2" "Meeting 2" "Meeting two")
        (sync #'org-caldav-sync)
        (cl-mapc #'org-caldav-test-put uids events))
      (dotimes (_ 2)
        (should-not (member "DELETE" (cdr (sync #'org-caldav-sync))))
        (should (equal (org-caldav-deletions-test-entries inbox)
                       (funcall with "<2030-01-01 Tue 10:00-11:00>")))
        (cl-incf org-caldav-test-ctag))
      (should (cl-every #'org-caldav-test-event uids)))))

(ert-deftest org-caldav-deletions-gone-before ()
  "An older version made timestamps inactive without a note in the state."
  (dolist (changes '(title-and-timestamp title-only))
    (org-caldav-deletions-test-dates
      (setq org-caldav-sync-changes-to-org changes)
      (let ((org-caldav-delete-org-entries 'deactivate)
            (with (org-caldav-deletions-test-insert
                   inbox '("* Meeting\n[2029-12-31 Mon]\nMet at @\n" "* Meeting\n@\nText\n"))))
        (org-caldav-deletions-test-put-series "a1")
        (sync #'org-caldav-sync)
        (let ((text (org-caldav-test-text inbox))
              (events (mapcar (lambda (uid) (cons uid (org-caldav-test-event uid))) '("a1" "x1" "x2"))))
          (org-caldav-deletions-test-remove "a1" "x1" "x2")
          (sync #'org-caldav-sync)
          (should (= 5 (org-caldav-test-count (org-caldav-test-text inbox) "\\[2030")))
          (org-caldav--call-with-saved-state
           (lambda ()
             (dolist (event org-caldav-event-list)
               (setcdr event (seq-take (cdr event) 5)))
             (org-caldav-save-sync-state)))
          (setq org-caldav-background--snapshots nil)
          (pcase-dolist (`(,uid . ,event) events)
            (org-caldav-test-put uid event))
          (sync #'org-caldav-sync)
          (should-not (string-search "<2029" (org-caldav-test-text inbox)))
          ;; The import knows where its own timestamps are.
          (should (string-search (substring text (string-search "* Event a1" text))
                                 (org-caldav-test-text inbox)))
          (unless (eq changes 'title-only)
            (should (equal (org-caldav-deletions-test-entries inbox)
                           (list (string-replace
                                  ":END:\n" ":END:\n<2030-01-01 Tue 10:00-11:00>\n"
                                  (car (funcall with "[2030-01-01 Tue 10:00-11:00]")))
                                 (cadr (funcall with "<2030-01-01 Tue 10:00-11:00>"))))))
          (cl-incf org-caldav-test-ctag)
          (should-not (member "PUT" (cdr (sync #'org-caldav-sync)))))))))

;;; Several calendars

(defun org-caldav-deletions-test-move (place calendars notes)
  "Check in PLACE an event that moves from the first calendar to the second.
CALENDARS is the order of their syncs.  With NOTES, its entry has a child."
  (org-caldav-test-with-calendar ""
    (org-caldav-deletions-test-in place
      (setq org-caldav-calendars (mapcar (lambda (id) (list :calendar-id id)) calendars))
      (org-caldav-deletions-test-put-all "a" 4)
      (puthash "o1" (cons "\"o1\"" (org-caldav-test-ics "o1" "Own")) org-caldav-test-other-events)
      (sync #'org-caldav-sync)
      (when notes
        (org-caldav-deletions-test-add-notes inbox))
      (let ((entries (length (org-caldav-deletions-test-headings inbox))))
        (puthash "a1" (gethash "a1" org-caldav-test-events) org-caldav-test-other-events)
        (org-caldav-deletions-test-remove "a1")
        (dotimes (_ 3)
          (should-not (member "DELETE" (cdr (sync #'org-caldav-sync))))
          (should (= entries (length (org-caldav-deletions-test-headings inbox))))
          (with-current-buffer inbox
            (goto-char (org-find-property "ID" "a1"))
            (org-end-of-meta-data t)
            (should (looking-at-p "<"))))
        (should (gethash "a1" org-caldav-test-other-events))
        (let ((org-caldav-calendar-id "other"))
          (should (eq 'synced (org-caldav-deletions-test-status (funcall state) "a1"))))))))

(ert-deftest org-caldav-deletions-other-calendar ()
  "An event that moves to another calendar keeps one entry, and is not deleted."
  (dolist (calendars '(("cal" "other") ("other" "cal")))
    (org-caldav-deletions-test-move 'background calendars t)
    (dolist (notes '(nil t))
      (org-caldav-deletions-test-move 'foreground calendars notes))))

(ert-deftest org-caldav-deletions-both-calendars ()
  "An entry that comes from Org goes when one of its two calendars loses it."
  (org-caldav-test-with-calendar (org-caldav-deletions-test-meetings 4)
    (org-caldav-deletions-test-in 'foreground
      (setq org-caldav-calendars '((:calendar-id "cal") (:calendar-id "other")))
      (sync #'org-caldav-sync)
      (should (gethash "m1" org-caldav-test-other-events))
      (org-caldav-deletions-test-remove "m1")
      (dotimes (_ 2)
        (sync #'org-caldav-sync)
        (should-not (org-caldav-test-event "m1"))
        (should-not (gethash "m1" org-caldav-test-other-events))
        (should-not (member "Meeting 1" (org-caldav-deletions-test-headings inbox)))))))

(ert-deftest org-caldav-deletions-other-calendars ()
  "Another calendar only has the events that are not gone from it."
  (org-caldav-test-with-calendar ""
    (setq org-caldav-calendars '((:calendar-id "cal") (:calendar-id "other")))
    (let ((org-caldav-calendar-id "other")
          (org-caldav-event-list '(("a" nil nil nil synced) ("b" nil nil nil gone))))
      (org-caldav-save-sync-state))
    (should (equal (org-caldav--other-calendars)
                   (list (list (list (file-truename org-caldav-inbox)) "a"))))))

(ert-deftest org-caldav-deletions-other-settings ()
  "What a calendar leaves out comes from the global settings, not from another one."
  (let ((org-caldav-files '("global.org"))
        (org-caldav-calendar-id "global"))
    (org-caldav--call-with-calendar
     '(:files ("one.org") :calendar-id "one")
     (lambda ()
       (should (equal org-caldav-files '("one.org")))
       (org-caldav--call-with-calendar
        '(:calendar-id "two")
        (lambda ()
          (should (equal org-caldav-files '("global.org")))
          (should (equal org-caldav-calendar-id "two"))))
       (should (equal org-caldav-calendar-id "one"))))))

(ert-deftest org-caldav-deletions-lost-state ()
  "Without a saved state, imported events are not imported twice."
  (org-caldav-deletions-test-both ""
    (org-caldav-deletions-test-put-all "a" 3)
    (sync #'org-caldav-sync)
    (let ((text (org-caldav-test-text inbox)))
      (delete-file (org-caldav-sync-state-filename org-caldav-calendar-id))
      (sync #'org-caldav-sync)
      (should (equal (sort (org-caldav-deletions-test-headings inbox) #'string<)
                     '("Event a1" "Event a2" "Event a3")))
      (should (= (length text) (length (org-caldav-test-text inbox)))))))

;;; Entries that are still in Org

(ert-deftest org-caldav-deletions-verify ()
  "An event stays in the calendar as long as its ID is in Org, if asked for."
  (dolist (org-caldav-verify-org-deletions '(nil t))
    (org-caldav-test-with-calendar (org-caldav-deletions-test-meetings 4)
      (org-caldav-deletions-test-put "a@x" "First")
      (org-caldav-test-sync)
      (with-current-buffer inbox
        ;; Not exported, for lack of a timestamp.
        (goto-char (point-min))
        (search-forward "<2030-01-01 Tue 10:00-11:00>")
        (replace-match "Later")
        ;; Not found, for lack of a drawer right below the heading.
        (search-forward "* Meeting 2\n")
        (insert "A note\n")
        (search-forward "* First\n")
        (insert "A note\n")
        ;; Only as text.
        (search-backward "* Meeting 3\n")
        (delete-region (point) (org-entry-end-position))
        (insert "* Meeting 3 was m3\n")
        ;; Narrowing hides nothing.
        (narrow-to-region (point) (line-end-position)))
      (org-caldav-test-sync)
      (should (equal (seq-filter #'org-caldav-test-event '("a@x" "m1" "m2" "m3" "m4"))
                     (if org-caldav-verify-org-deletions
                         '("a@x" "m1" "m2" "m4")
                       '("m4")))))))

(ert-deftest org-caldav-deletions-not-exported ()
  "An entry that is not exported anymore stays when its event is deleted."
  (org-caldav-deletions-test-both (org-caldav-deletions-test-meetings 4)
    (let ((org-caldav-verify-org-deletions t))
      (sync #'org-caldav-sync)
      (with-current-buffer inbox
        (goto-char (point-min))
        (search-forward "<2030-01-01 Tue 10:00-11:00>")
        (replace-match "Later")
        (save-buffer))
      (org-caldav-deletions-test-remove "m1")
      (sync #'org-caldav-sync)
      (should-not org-caldav-sync-result)
      (should (= 4 (length (org-caldav-deletions-test-headings inbox)))))))

(ert-deftest org-caldav-deletions-audit ()
  "The audit corrects the saved state, and leaves the next sync alone."
  (org-caldav-test-with-calendar (org-caldav-deletions-test-meetings 3)
    (org-caldav-deletions-test-in 'background
      (sync #'org-caldav-sync)
      (org-caldav-deletions-test-delete-entries inbox 1)
      (let ((org-caldav-event-list (funcall state))
            (org-caldav-files '("/former.org")))
        (org-caldav-event-set-status (org-caldav-search-event "m1") 'deleted-in-org)
        (org-caldav-event-set-status (org-caldav-search-event "m2") 'deleted-in-org)
        (org-caldav-save-sync-state))
      (setq org-caldav-calendars '((:calendar-id "cal") (:calendar-id "never synced")))
      (should (equal (org-caldav-audit-saved-state)
                     "org-caldav audit: 1 event(s) still in Org, now marked as synced, and 1 deleted in Org."))
      (should (equal (mapcar (lambda (event) (cons (car event) (org-caldav-event-status event)))
                             (funcall state))
                     '(("m1" . deleted-in-org) ("m2" . synced) ("m3" . synced))))
      (let ((org-caldav-previous-files nil)
            (org-caldav-event-list nil))
        (org-caldav-load-sync-state)
        (should (equal org-caldav-previous-files '("/former.org"))))
      (should (equal (directory-files org-caldav-save-directory nil "\\`org-caldav-.*\\.el\\'")
                     (list (file-name-nondirectory (org-caldav-sync-state-filename "cal")))))
      ;; Nothing for the next sync to resume.
      (should-not org-caldav-event-list)
      (should-not org-caldav-previous-files))))

;;; Changes to an event without an entry

(ert-deftest org-caldav-deletions-changed-and-gone ()
  "A change to an event whose entry is gone is no error, and brings nothing back."
  (org-caldav-test-with-calendar ""
    (let ((org-caldav-sync-direction 'cal->org))
      (org-caldav-deletions-test-put "a@x" "First")
      (org-caldav-deletions-test-put "b@x" "Second")
      (org-caldav-test-sync)
      (with-current-buffer inbox
        (goto-char (point-min))
        (re-search-forward "^\\* First")
        (delete-region (org-entry-beginning-position) (org-entry-end-position)))
      (org-caldav-deletions-test-put "a@x" "First moved")
      (org-caldav-deletions-test-put "b@x" "Second moved")
      (dotimes (_ 2)
        (org-caldav-test-sync)
        (should-not (seq-find (lambda (result) (eq (nth 3 result) 'error:cal->org))
                              org-caldav-sync-result))
        (should (equal (org-caldav-deletions-test-headings inbox) '("Second moved")))
        (should (org-caldav-test-event "a@x"))))))

(ert-deftest org-caldav-deletions-changed-and-not-found ()
  "A change to an entry that Org does not find is imported once it does."
  (org-caldav-test-with-calendar ""
    (let ((org-caldav-verify-org-deletions t))
      (org-caldav-deletions-test-put "a@x" "First")
      (org-caldav-test-sync)
      (let ((text (org-caldav-test-text inbox)))
        (with-current-buffer inbox
          (goto-char (point-min))
          (search-forward "* First\n")
          (insert "A note\n"))
        (org-caldav-deletions-test-put "a@x" "Moved")
        (org-caldav-test-sync)
        (should (member '("cal" "a@x" changed-in-cal error:cal->org) org-caldav-sync-result))
        (should (org-caldav-test-event "a@x"))
        (with-current-buffer inbox
          (erase-buffer)
          (insert text)))
      (org-caldav-test-sync)
      (should (string-match-p "^\\* Moved" (org-caldav-test-text inbox))))))

(provide 'org-caldav-deletions-test)
;;; org-caldav-deletions-test.el ends here
