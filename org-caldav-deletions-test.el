;;; org-caldav-deletions-test.el --- Tests of what a sync deletes  -*- lexical-binding: t; -*-
;; Copyright, authorship, license: see org-caldav.el.

;; These use the CalDAV server of org-caldav-background-test.el, and need
;; curl.  Run them from the org-caldav directory:
;;   emacs -Q --batch -L . -l org-caldav-deletions-test.el --eval '(ert-run-tests-batch-and-exit "^org-caldav-deletions-")'

(require 'org-caldav-background-test)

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
                     "delete 4 events from the calendar: Meeting 4, Meeting 5, Meeting 6, Meeting 7\\."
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
  "Check in PLACE the limit for events deleted in the calendar."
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
                     "delete 4 events from Org: Meeting 4, Meeting 5, Meeting 6, Meeting 7\\."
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
        (should (string-match-p "from the calendar: Meeting 1" (nth 0 warnings)))
        (should (string-match-p "from Org: Meeting 5" (nth 1 warnings))))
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
          (should (string-match-p "delete 4 events from Org: First e" (car warnings))))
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
        (should (string-match-p "delete 8 events.*Meeting 1, .*Meeting 5, \\.\\.\\." warning))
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
      (should (equal (mapcar #'org-caldav-event-status (funcall state)) '(ignored)))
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
