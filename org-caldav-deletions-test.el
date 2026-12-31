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

(provide 'org-caldav-deletions-test)
;;; org-caldav-deletions-test.el ends here
