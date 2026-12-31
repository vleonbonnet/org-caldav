;;; org-caldav-background-test.el --- Tests of the background sync  -*- lexical-binding: t; -*-
;; Copyright, authorship, license: see org-caldav.el.

;; These bring their own CalDAV server, and need curl.  Run them from the
;; org-caldav directory:
;;   emacs -Q --batch -L . -l org-caldav-background-test.el -f ert-run-tests-batch-and-exit

(require 'ert)
(require 'cl-lib)
(require 'org-caldav-background)

;;; A calendar server

(defvar org-caldav-test-events nil
  "Hash table from UID to (ETAG . ICS).")
(defvar org-caldav-test-ctag 1
  "Number that grows with every change of the calendar.")
(defvar org-caldav-test-requests nil
  "The requests that arrived, as (METHOD . UID), the last one first.")
(defvar org-caldav-test-other-events nil
  "Like `org-caldav-test-events', for a second calendar with the ID other.")
(defvar org-caldav-test-unlisted nil
  "UIDs that the server leaves out of the list of events.")
(defvar org-caldav-test-hook nil
  "Function called with METHOD and UID before a request is answered.
It returns nil, a status to answer with, or `silent' not to answer.")

(defun org-caldav-test-put (uid ics)
  "Store ICS as the event UID in the calendar."
  (cl-incf org-caldav-test-ctag)
  (puthash uid (cons (format "\"%d\"" org-caldav-test-ctag) ics)
           org-caldav-test-events))

(defun org-caldav-test-ics (uid summary &optional extra)
  "Return an event with UID, SUMMARY and the lines EXTRA as iCalendar text."
  (concat "BEGIN:VCALENDAR\r\nVERSION:2.0\r\nBEGIN:VEVENT\r\n"
          "UID:" uid "\r\nDTSTART:20300101T100000Z\r\nDTEND:20300101T110000Z\r\n"
          extra "SEQUENCE:0\r\nSUMMARY:" summary "\r\n"
          "END:VEVENT\r\nEND:VCALENDAR\r\n"))

(defun org-caldav-test-answer (method uid headers body)
  "Return the response to METHOD for UID, given HEADERS and BODY."
  (let ((event (gethash uid org-caldav-test-events))
        (respond (lambda (status &optional text)
                   (let ((text (encode-coding-string (or text "") 'utf-8)))
                     (format "HTTP/1.1 %d X\r\nContent-Type: text/xml\r\nContent-Length: %d\r\nConnection: close\r\n\r\n%s"
                             status (length text) text)))))
    (pcase method
      ((and "PROPFIND" (guard (string-match-p "^Depth: 0" headers)))
       (funcall respond 207
                (format "<?xml version='1.0'?><D:multistatus xmlns:D='DAV:' xmlns:C='http://calendarserver.org/ns/'><D:response><D:href>/cal/</D:href><D:propstat><D:prop><C:getctag>%d</C:getctag></D:prop></D:propstat></D:response></D:multistatus>"
                        org-caldav-test-ctag)))
      ("PROPFIND"
       (let (responses)
         (maphash (lambda (uid event)
                    (unless (member uid org-caldav-test-unlisted)
                      (push (format "<D:response><D:href>/cal/%s.ics</D:href><D:propstat><D:status>HTTP/1.1 200 OK</D:status><D:prop><D:getetag>%s</D:getetag></D:prop></D:propstat></D:response>"
                                    (url-hexify-string uid) (car event))
                            responses)))
                  org-caldav-test-events)
         (funcall respond 207
                  (concat "<?xml version='1.0'?><D:multistatus xmlns:D='DAV:'><D:response><D:href>/cal/</D:href><D:propstat><D:status>HTTP/1.1 200 OK</D:status><D:prop><D:getetag>\"0\"</D:getetag></D:prop></D:propstat></D:response>"
                          (apply #'concat responses) "</D:multistatus>"))))
      ("REPORT"
       (let (responses)
         (with-temp-buffer
           (insert body)
           (goto-char (point-min))
           (while (re-search-forward "<D:href>\\([^<]*/\\([^<]*\\)\\.ics\\)</D:href>" nil t)
             (let* ((href (match-string 1))
                    (uid (url-unhex-string (match-string 2)))
                    (event (gethash uid org-caldav-test-events)))
               (push (concat "<D:response><D:href>" href "</D:href>"
                             (if event
                                 (format "<D:propstat><D:prop><D:getetag>%s</D:getetag><C:calendar-data>%s</C:calendar-data></D:prop><D:status>HTTP/1.1 200 OK</D:status></D:propstat>"
                                         (car event) (xml-escape-string (cdr event)))
                               "<D:status>HTTP/1.1 404 Not Found</D:status>")
                             "</D:response>")
                     responses))))
         (funcall respond 207
                  (concat "<?xml version='1.0'?><D:multistatus xmlns:D='DAV:' xmlns:C='urn:ietf:params:xml:ns:caldav'>"
                          (apply #'concat responses) "</D:multistatus>"))))
      ("GET" (if event (funcall respond 200 (cdr event)) (funcall respond 404)))
      ("PUT" (org-caldav-test-put uid (decode-coding-string body 'utf-8))
       (funcall respond 201))
      ("DELETE"
       (cl-incf org-caldav-test-ctag)
       (remhash uid org-caldav-test-events)
       (funcall respond (if event 204 404)))
      (_ (funcall respond 405)))))

(defun org-caldav-test-filter (process text)
  "Answer the request that arrives on PROCESS as TEXT."
  (let ((request (concat (process-get process 'request) text)))
    (process-put process 'request request)
    (when-let* ((end (string-search "\r\n\r\n" request))
                (headers (replace-regexp-in-string "\r" "" (substring request 0 end)))
                (body (substring request (+ end 4)))
                ((or (not (string-match "^Content-Length: \\([0-9]+\\)" headers))
                     (>= (length body) (string-to-number (match-string 1 headers)))))
                ((string-match "\\`\\([A-Z]+\\) [^ ]*/\\(cal\\|other\\)/\\([^ ]*?\\)\\(?:\\.ics\\)? " headers))
                (method (match-string 1 headers)))
      (let ((uid (url-unhex-string (match-string 3 headers)))
            (org-caldav-test-events (if (equal (match-string 2 headers) "other")
                                        org-caldav-test-other-events
                                      org-caldav-test-events)))
        (push (cons method uid) org-caldav-test-requests)
        (let ((special (and org-caldav-test-hook
                            (funcall org-caldav-test-hook method uid))))
          (unless (eq special 'silent)
            (process-send-string
             process
             (if special
                 (format "HTTP/1.1 %d X\r\nContent-Length: 0\r\nConnection: close\r\n\r\n" special)
               (org-caldav-test-answer method uid headers body)))
            (process-send-eof process)))))))

(defmacro org-caldav-test-with-calendar (text &rest body)
  "Run BODY with an empty calendar and an inbox with TEXT.
In BODY, `inbox' is the buffer of the inbox, and `state' returns the
sync state on disk."
  (declare (indent 1) (debug t))
  `(let* ((org-caldav-test-events (make-hash-table :test #'equal))
          (org-caldav-test-other-events (make-hash-table :test #'equal))
          (org-caldav-test-unlisted nil)
          (org-caldav-test-ctag 1)
          (org-caldav-test-requests nil)
          (org-caldav-test-hook nil)
          (directory (file-name-as-directory (make-temp-file "org-caldav-test" t)))
          (server (make-network-process
                   :name "org-caldav-test" :server t :host "127.0.0.1" :service t
                   :family 'ipv4 :noquery t :coding 'binary
                   :filter #'org-caldav-test-filter))
          (org-caldav-url (format "http://127.0.0.1:%d" (process-contact server :service)))
          (org-caldav-calendar-id "cal")
          (org-caldav-inbox (expand-file-name "inbox.org" directory))
          (org-caldav-files nil)
          (org-caldav-calendars nil)
          (org-caldav-save-directory directory)
          (org-caldav-backup-file nil)
          (org-caldav-background t)
          (org-caldav-delete-org-entries 'always)
          (org-caldav-delete-calendar-entries 'always)
          (org-caldav-sync-changes-to-org 'all)
          (org-caldav-my-email "me@example.com")
          (org-caldav-request-timeout 2)
          (org-caldav-debug-level 1)
          (org-caldav-debug-buffer (generate-new-buffer-name "*org-caldav-test-debug*"))
          (org-caldav-background--snapshots nil)
          (org-caldav-event-list nil)
          (org-caldav-sync-result nil)
          (org-id-locations-file (expand-file-name "ids" directory))
          (org-id-locations nil)
          (org-id-files nil)
          (org-agenda-files nil)
          (create-lockfiles nil)
          (make-backup-files nil)
          (inbox (progn (write-region ,text nil org-caldav-inbox nil 'silent)
                        (find-file-noselect org-caldav-inbox)))
          (state (lambda () (org-caldav-background--saved-events))))
     (ignore state)
     (unwind-protect
         (progn ,@body)
       (org-caldav-background-cancel)
       (delete-process server)
       (with-current-buffer inbox (set-buffer-modified-p nil))
       (kill-buffer inbox)
       (when (get-buffer org-caldav-debug-buffer)
         (kill-buffer org-caldav-debug-buffer))
       (delete-directory directory t))))

(defun org-caldav-test-wait (&optional until)
  "Wait until the sync ended, or until the function UNTIL returns non-nil."
  (with-timeout (30 (ert-fail (list "The sync did not end"
                                    (org-caldav-test-debug-text))))
    (while (and org-caldav-background--run
                (not (and until (funcall until))))
      (accept-process-output nil 0.01))))

(defun org-caldav-test-debug-text ()
  "Return what the sync logged."
  (if (get-buffer org-caldav-debug-buffer)
      (with-current-buffer org-caldav-debug-buffer (buffer-string))
    ""))

(defun org-caldav-test-sync ()
  "Sync, and return the requests that this took, the first one first."
  (setq org-caldav-test-requests nil)
  (org-caldav-background-sync t)
  (org-caldav-test-wait)
  (reverse org-caldav-test-requests))

(defun org-caldav-test-text (buffer)
  "Return the text of BUFFER, after checking that it is saved."
  (with-current-buffer buffer
    (should-not (buffer-modified-p))
    (should (equal (buffer-string)
                   (with-temp-buffer
                     (insert-file-contents (buffer-file-name buffer))
                     (buffer-string))))
    (buffer-substring-no-properties (point-min) (point-max))))

(defun org-caldav-test-event (uid)
  "Return the iCalendar text of UID in the calendar, or nil."
  (cdr (gethash uid org-caldav-test-events)))

(defun org-caldav-test-count (text regexp)
  "Return the number of matches of REGEXP in TEXT."
  (with-temp-buffer
    (insert text)
    (how-many regexp (point-min) (point-max))))

(defconst org-caldav-test-meeting
  "* Meeting\n:PROPERTIES:\n:ID: one\n:END:\n<2030-01-01 Tue 10:00-11:00>\n")

(defconst org-caldav-test-nothing-changed '(("PROPFIND" . ""))
  "The requests of a sync that finds no change.")

;;; Tests

(ert-deftest org-caldav-background-import ()
  "Events of the calendar reach Org, and the next sync asks only for the tag."
  (org-caldav-test-with-calendar "#+TITLE: Inbox\n"
    (org-caldav-test-put "a@x" (org-caldav-test-ics "a@x" "Café"))
    (org-caldav-test-put "b@x" (org-caldav-test-ics "b@x" "Second"))
    (org-caldav-test-sync)
    (let ((text (org-caldav-test-text inbox)))
      (should (string-match-p "^\\*+ Café" text))
      (should (string-match-p "^\\*+ Second" text))
      (should (string-match-p ":ID: +a@x" text))
      (should (equal (sort (mapcar #'car (funcall state)) #'string<) '("a@x" "b@x")))
      (should (equal (org-caldav-test-sync) org-caldav-test-nothing-changed))
      (should (equal text (org-caldav-test-text inbox))))))

(ert-deftest org-caldav-background-export ()
  "Entries of Org reach the calendar, with the etag of the server in the state."
  (org-caldav-test-with-calendar org-caldav-test-meeting
    (org-caldav-test-sync)
    (should (string-match-p "SUMMARY:Meeting" (org-caldav-test-event "one")))
    (should (equal (org-caldav-event-etag (car (funcall state)))
                   (string-trim (car (gethash "one" org-caldav-test-events)) "\"" "\"")))
    (should (equal (car org-caldav-sync-result) '("cal" "one" new-in-org org->cal)))
    (should (equal (org-caldav-test-sync) org-caldav-test-nothing-changed))
    (should (equal org-caldav-test-meeting (org-caldav-test-text inbox)))))

(ert-deftest org-caldav-background-new-id ()
  "Headings without an ID get the one that the calendar has."
  (org-caldav-test-with-calendar
      "* Notes\nText\n* Zoé\n<2030-01-01 Tue 10:00-11:00>\n* Last\nText\n"
    (org-caldav-test-sync)
    (let ((ids (with-current-buffer inbox
                 (org-map-entries (lambda () (org-entry-get nil "ID"))))))
      (should (= 3 (length (delq nil (delete-dups ids)))))
      (should (= 1 (hash-table-count org-caldav-test-events)))
      (should (string-match-p "SUMMARY:Zoé" (org-caldav-test-event (nth 1 ids)))))
    (should (equal (org-caldav-test-sync) org-caldav-test-nothing-changed))))

(ert-deftest org-caldav-background-changes ()
  "Changes and deletions on each side reach the other one."
  (org-caldav-test-with-calendar
      (concat org-caldav-test-meeting "* Other\n:PROPERTIES:\n:ID: two\n:END:\n<2030-01-02 Wed 10:00>\n")
    (org-caldav-test-put "a@x" (org-caldav-test-ics "a@x" "First"))
    (org-caldav-test-sync)
    ;; In both at once.
    (org-caldav-test-put "a@x" (org-caldav-test-ics "a@x" "Renamed"))
    (with-current-buffer inbox
      (goto-char (point-min))
      (search-forward "* Meeting")
      (insert " moved"))
    (org-caldav-test-sync)
    (should (string-match-p "^\\*+ Renamed" (org-caldav-test-text inbox)))
    (should-not (string-match-p "First" (org-caldav-test-text inbox)))
    (should (string-match-p "SUMMARY:Meeting moved" (org-caldav-test-event "one")))
    (should (string-match-p "SEQUENCE:1" (org-caldav-test-event "one")))
    (should (equal (org-caldav-test-sync) org-caldav-test-nothing-changed))
    ;; Deleted in Org.
    (with-current-buffer inbox
      (goto-char (point-min))
      (search-forward "* Other")
      (delete-region (line-beginning-position) (org-entry-end-position)))
    (org-caldav-test-sync)
    (should-not (org-caldav-test-event "two"))
    (should-not (assoc "two" (funcall state)))
    (should (equal (org-caldav-test-sync) org-caldav-test-nothing-changed))
    ;; Deleted in the calendar.
    (remhash "one" org-caldav-test-events)
    (cl-incf org-caldav-test-ctag)
    (org-caldav-test-sync)
    (should-not (string-match-p "Meeting moved" (org-caldav-test-text inbox)))
    (should-not (assoc "one" (funcall state)))))

(ert-deftest org-caldav-background-after-deletion ()
  "The syncs after one that deleted an entry from Org still work."
  (org-caldav-test-with-calendar
      (concat org-caldav-test-meeting "* Other\n:PROPERTIES:\n:ID: two\n:END:\n<2030-01-02 Wed 10:00>\n")
    (org-caldav-test-sync)
    (remhash "one" org-caldav-test-events)
    (cl-incf org-caldav-test-ctag)
    (org-caldav-test-sync)
    (should-not (string-match-p "Meeting" (org-caldav-test-text inbox)))
    (org-caldav-test-put "a@x" (org-caldav-test-ics "a@x" "First"))
    (org-caldav-test-sync)
    (should (string-match-p "First" (org-caldav-test-text inbox)))
    (should (equal (org-caldav-test-sync) org-caldav-test-nothing-changed))))

(ert-deftest org-caldav-background-org-changes-meanwhile ()
  "An edit during the sync is neither lost nor left out."
  (org-caldav-test-with-calendar org-caldav-test-meeting
    (org-caldav-test-put "a@x" (org-caldav-test-ics "a@x" "First"))
    (let ((edits 0))
      (setq org-caldav-test-hook
            (lambda (method _uid)
              (when (and (equal method "GET") (= edits 0))
                (cl-incf edits)
                (with-current-buffer inbox
                  (goto-char (point-min))
                  (search-forward "* Meeting")
                  (insert " edited")))
              nil))
      (org-caldav-test-sync)
      (should (= edits 1)))
    (should (string-match-p "Starting over: the Org files or the time zone changed" (org-caldav-test-debug-text)))
    (should (string-match-p "^\\* Meeting edited" (org-caldav-test-text inbox)))
    (should (= 1 (org-caldav-test-count (org-caldav-test-text inbox) "First")))
    (should (string-match-p "SUMMARY:Meeting edited" (org-caldav-test-event "one")))))

(ert-deftest org-caldav-background-edit-while-sending ()
  "An edit while the event is on its way to the server is sent by the next sync."
  (org-caldav-test-with-calendar org-caldav-test-meeting
    (setq org-caldav-test-hook
          (lambda (method _uid)
            (when (equal method "PUT")
              (setq org-caldav-test-hook nil)
              (with-current-buffer inbox
                (goto-char (point-min))
                (search-forward "* Meeting")
                (insert " late")))
            nil))
    (org-caldav-test-sync)
    (should-not (string-match-p "late" (org-caldav-test-event "one")))
    (org-caldav-test-sync)
    (should (string-match-p "SUMMARY:Meeting late" (org-caldav-test-event "one")))
    (should (string-match-p "^\\* Meeting late" (org-caldav-test-text inbox)))))

(ert-deftest org-caldav-background-calendar-changes-meanwhile ()
  "A change in the calendar while the sync reads it is read as well."
  (org-caldav-test-with-calendar ""
    (org-caldav-test-put "a@x" (org-caldav-test-ics "a@x" "First"))
    (setq org-caldav-test-hook
          (lambda (method _uid)
            (when (equal method "GET")
              (setq org-caldav-test-hook nil)
              (org-caldav-test-put "a@x" (org-caldav-test-ics "a@x" "Newer"))
              (org-caldav-test-put "b@x" (org-caldav-test-ics "b@x" "Second")))
            nil))
    (org-caldav-test-sync)
    (should (string-match-p "Newer" (org-caldav-test-text inbox)))
    (should (string-match-p "Second" (org-caldav-test-text inbox)))
    (should (equal (org-caldav-test-sync) org-caldav-test-nothing-changed))))

(ert-deftest org-caldav-background-others-change-while-sending ()
  "A change by someone else while this sync sends is not taken for known."
  (org-caldav-test-with-calendar org-caldav-test-meeting
    (setq org-caldav-test-hook
          (lambda (method _uid)
            (when (equal method "PUT")
              (setq org-caldav-test-hook nil)
              (org-caldav-test-put "a@x" (org-caldav-test-ics "a@x" "Theirs")))
            nil))
    (org-caldav-test-sync)
    (should-not (string-match-p "Theirs" (org-caldav-test-text inbox)))
    (org-caldav-test-sync)
    (should (string-match-p "Theirs" (org-caldav-test-text inbox)))
    (should (equal (org-caldav-test-sync) org-caldav-test-nothing-changed))))

(ert-deftest org-caldav-background-silent-server ()
  "Without an answer, the sync ends, and Emacs was free all along."
  (org-caldav-test-with-calendar org-caldav-test-meeting
    (setq org-caldav-test-hook (lambda (&rest _) 'silent))
    (let* ((longest 0)
           (last (float-time))
           (timer (run-at-time 0 0.01
                               (lambda ()
                                 (setq longest (max longest (- (float-time) last))
                                       last (float-time))))))
      (unwind-protect
          (org-caldav-test-sync)
        (cancel-timer timer))
      (should (< longest 1)))
    (should (string-match-p "Sync ended: No answer" (org-caldav-test-debug-text)))
    (should-not (funcall state))
    (should (equal org-caldav-test-meeting (org-caldav-test-text inbox)))
    (setq org-caldav-test-hook nil)
    (org-caldav-test-sync)
    (should (org-caldav-test-event "one"))))

(ert-deftest org-caldav-background-silent-while-sending ()
  "A change without a confirmation is sent again, and imports are kept."
  (org-caldav-test-with-calendar org-caldav-test-meeting
    (org-caldav-test-put "a@x" (org-caldav-test-ics "a@x" "First"))
    (setq org-caldav-test-hook
          (lambda (method _uid) (when (equal method "PUT") 'silent)))
    (org-caldav-test-sync)
    (should (equal (mapcar #'car (funcall state)) '("a@x")))
    (should (member '("cal" "one" error error:org->cal) org-caldav-sync-result))
    (setq org-caldav-test-hook nil)
    (should (member '("PUT" . "one") (org-caldav-test-sync)))
    (should (assoc "one" (funcall state)))
    (should (= 1 (org-caldav-test-count (org-caldav-test-text inbox) "First")))
    ;; The same for a change and for a deletion.
    (with-current-buffer inbox
      (goto-char (point-min))
      (search-forward "* Meeting")
      (insert " moved"))
    (setq org-caldav-test-hook
          (lambda (method _uid) (when (equal method "PUT") 'silent)))
    (org-caldav-test-sync)
    (setq org-caldav-test-hook nil)
    (org-caldav-test-sync)
    (should (string-match-p "SUMMARY:Meeting moved" (org-caldav-test-event "one")))
    (with-current-buffer inbox
      (goto-char (point-min))
      (search-forward "* Meeting")
      (delete-region (line-beginning-position) (org-entry-end-position)))
    (setq org-caldav-test-hook
          (lambda (method _uid) (when (equal method "DELETE") 'silent)))
    (org-caldav-test-sync)
    (should (assoc "one" (funcall state)))
    (setq org-caldav-test-hook nil)
    (org-caldav-test-sync)
    (should-not (org-caldav-test-event "one"))
    (should-not (assoc "one" (funcall state)))))

(ert-deftest org-caldav-background-refused ()
  "An event that the server refuses is reported, and the others are sent."
  (org-caldav-test-with-calendar
      (concat org-caldav-test-meeting "* Other\n:PROPERTIES:\n:ID: two\n:END:\n<2030-01-02 Wed 10:00>\n")
    (setq org-caldav-test-hook
          (lambda (method uid) (when (and (equal method "PUT") (equal uid "one")) 403)))
    (org-caldav-test-sync)
    (should (org-caldav-test-event "two"))
    (should (equal (mapcar #'car (funcall state)) '("two")))
    (should (member '("cal" "one" error error:org->cal) org-caldav-sync-result))
    (setq org-caldav-test-hook nil)
    (org-caldav-test-sync)
    (should (org-caldav-test-event "one"))
    (should (equal (org-caldav-test-sync) org-caldav-test-nothing-changed))))

(ert-deftest org-caldav-background-temporary-error ()
  "A temporary error of the server is tried again."
  (org-caldav-test-with-calendar org-caldav-test-meeting
    (setq org-caldav-test-hook
          (lambda (&rest _) (setq org-caldav-test-hook nil) 503))
    (org-caldav-test-sync)
    (should (org-caldav-test-event "one"))))

(ert-deftest org-caldav-background-interrupted ()
  "If the user types while Org changes, everything is undone and done later."
  (org-caldav-test-with-calendar org-caldav-test-meeting
    (org-caldav-test-put "a@x" (org-caldav-test-ics "a@x" "First"))
    (org-caldav-test-put "b@x" (org-caldav-test-ics "b@x" "Second"))
    (let ((inserted 0)
          (insert (symbol-function 'org-caldav-insert-org-event-or-todo)))
      (cl-letf (((symbol-function 'org-caldav-insert-org-event-or-todo)
                 (lambda (&rest args)
                   (apply insert args)
                   (when (= (cl-incf inserted) 2)
                     ;; What Emacs does when input arrives.
                     (setq quit-flag throw-on-input)
                     (eval '(ignore nil) t)))))
        (org-caldav-background-sync t)
        (org-caldav-test-wait
         (lambda () (string-match-p "Interrupted" (org-caldav-test-debug-text)))))
      (should (= inserted 2)))
    (should (equal org-caldav-test-meeting
                   (with-current-buffer inbox
                     (buffer-substring-no-properties (point-min) (point-max)))))
    (should-not (funcall state))
    (should-not (org-caldav-test-event "one"))
    ;; Emacs is never idle in a batch session.
    (let ((run org-caldav-background--run))
      (org-caldav-background--do run (lambda () (org-caldav-background--apply run))))
    (org-caldav-test-wait)
    (should-not (string-match-p "Starting over" (org-caldav-test-debug-text)))
    (should (= 1 (org-caldav-test-count (org-caldav-test-text inbox) "First")))
    (should (= 1 (org-caldav-test-count (org-caldav-test-text inbox) "Second")))
    (should (org-caldav-test-event "one"))))

(ert-deftest org-caldav-background-error-undone ()
  "An error halfway leaves Org as it was, with the user's unsaved text."
  (org-caldav-test-with-calendar org-caldav-test-meeting
    (org-caldav-test-put "a@x" (org-caldav-test-ics "a@x" "First"))
    (with-current-buffer inbox
      (goto-char (point-max))
      (insert "* Unsaved\n:PROPERTIES:\n:ID: three\n:END:\n"))
    (let ((before (with-current-buffer inbox
                    (buffer-substring-no-properties (point-min) (point-max)))))
      ;; As a check in the user's configuration can do.
      (advice-add 'org-caldav-update-events-in-org :after
                  (lambda () (error "Refused")) '((name . test)))
      (unwind-protect
          (org-caldav-test-sync)
        (advice-remove 'org-caldav-update-events-in-org 'test))
      (should (string-match-p "Sync ended: Refused" (org-caldav-test-debug-text)))
      (should (equal before (with-current-buffer inbox
                              (buffer-substring-no-properties (point-min) (point-max)))))
      (should-not (funcall state)))
    (org-caldav-test-sync)
    (should (= 1 (org-caldav-test-count (org-caldav-test-text inbox) "First")))
    (should (= 1 (org-caldav-test-count (org-caldav-test-text inbox) "Unsaved")))))

(ert-deftest org-caldav-background-bad-event ()
  "An event that Org cannot take is reported, and the others are synced."
  (org-caldav-test-with-calendar org-caldav-test-meeting
    (org-caldav-test-put "a@x" (org-caldav-test-ics "a@x" "First"))
    (org-caldav-test-put "b@x" (org-caldav-test-ics "b@x" "Second"))
    (let ((insert (symbol-function 'org-caldav-insert-org-event-or-todo))
          (bad "First"))
      (cl-letf (((symbol-function 'org-caldav-insert-org-event-or-todo)
                 (lambda (event)
                   (funcall insert event)
                   (when (equal (alist-get 'summary event) bad)
                     (error "Bad event")))))
        (org-caldav-test-sync)
        (should (member '("cal" "a@x" new-in-cal error:cal->org) org-caldav-sync-result))
        (should (equal (org-caldav-sync-summary)
                       "org-caldav sync: 1 imported, 1 exported, 1 errors."))
        (should (= 0 (org-caldav-test-count (org-caldav-test-text inbox) "First")))
        (should (= 1 (org-caldav-test-count (org-caldav-test-text inbox) "Second")))
        ;; The same for a change.
        (setq bad "Changed")
        (org-caldav-test-sync)
        (should (= 1 (org-caldav-test-count (org-caldav-test-text inbox) "First")))
        (org-caldav-test-put "a@x" (org-caldav-test-ics "a@x" "Changed"))
        (org-caldav-test-put "b@x" (org-caldav-test-ics "b@x" "Other"))
        (org-caldav-test-sync)
        (should (= 1 (org-caldav-test-count (org-caldav-test-text inbox) "First")))
        (should (= 1 (org-caldav-test-count (org-caldav-test-text inbox) "Other")))
        (setq bad nil)
        (org-caldav-test-sync)
        (should (= 1 (org-caldav-test-count (org-caldav-test-text inbox) "Changed")))
        (should (= 0 (org-caldav-test-count (org-caldav-test-text inbox) "First")))
        (should (equal (org-caldav-test-sync) org-caldav-test-nothing-changed))))))

(ert-deftest org-caldav-background-skipped-first ()
  "A task or a missing event before the others does not end the sync."
  (org-caldav-test-with-calendar ""
    (org-caldav-test-put "a@x" (string-replace "VEVENT" "VTODO" (org-caldav-test-ics "a@x" "Task")))
    (org-caldav-test-put "b@x" (org-caldav-test-ics "b@x" "Gone"))
    (org-caldav-test-put "c@x" (org-caldav-test-ics "c@x" "Meeting"))
    (setq org-caldav-test-hook
          (lambda (method uid) (when (and (equal method "GET") (equal uid "b@x")) 404)))
    (org-caldav-test-sync)
    (should (string-match-p "Meeting" (org-caldav-test-text inbox)))
    (should-not (string-match-p "Task\\|Gone" (org-caldav-test-text inbox)))
    (should (eq 'ignored (org-caldav-event-status (assoc "a@x" (funcall state)))))
    (should-not (assoc "b@x" (funcall state)))))

(ert-deftest org-caldav-background-reply ()
  "A reply that changed in Org reaches the attendee of the event."
  (org-caldav-test-with-calendar ""
    (let ((attendee "ATTENDEE;PARTSTAT=NEEDS-ACTION:mailto:me@example.com\r\n"))
      (org-caldav-test-put "a@x" (org-caldav-test-ics "a@x" "First" attendee)))
    (org-caldav-test-sync)
    (with-current-buffer inbox
      (goto-char (point-min))
      (re-search-forward "^\\*+ First")
      (should (org-entry-get nil "REPLY"))
      (org-entry-put nil "REPLY" "Accepted"))
    (org-caldav-test-sync)
    (should (string-match-p "PARTSTAT=ACCEPTED" (org-caldav-test-event "a@x")))
    (should (member '("cal" "a@x" reply-pushed org->cal) org-caldav-sync-result))
    (should (equal "Accepted" (org-caldav-event-reply (car (funcall state)))))
    (should (equal (org-caldav-test-sync) org-caldav-test-nothing-changed))))

(ert-deftest org-caldav-background-file-changed-on-disk ()
  "The sync reads a file that changed on disk, but never over unsaved text."
  (org-caldav-test-with-calendar org-caldav-test-meeting
    (let ((change (lambda (text)
                    (write-region text nil org-caldav-inbox nil 'silent)
                    (set-file-times org-caldav-inbox (time-add nil 5)))))
      (funcall change (string-replace "Meeting" "From disk" org-caldav-test-meeting))
      (org-caldav-test-sync)
      (should (string-match-p "SUMMARY:From disk" (org-caldav-test-event "one")))
      (with-current-buffer inbox (goto-char (point-max)) (insert "Unsaved\n"))
      (funcall change org-caldav-test-meeting)
      (should-not (org-caldav-test-sync))
      (should (string-match-p "changed both on disk and in Emacs" (org-caldav-test-debug-text)))
      (should (string-match-p "Unsaved" (with-current-buffer inbox (buffer-string)))))))

(ert-deftest org-caldav-background-password ()
  "The password reaches the server, and no process has it in its arguments."
  (org-caldav-test-with-calendar org-caldav-test-meeting
    (let* ((server (string-remove-prefix "http://" org-caldav-url))
           (secret (base64-encode-string "me:a\"b\\c"))
           (url-http-real-basic-auth-storage
            `((,server ("/" . ,secret))))
           (seen nil)
           (commands nil)
           (make-process (symbol-function 'make-process))
           (filter (symbol-function 'org-caldav-test-filter)))
      (cl-letf (((symbol-function 'org-caldav-test-filter)
                 (lambda (process text)
                   (when (string-match-p (regexp-quote (concat "Authorization: Basic " secret)) text)
                     (setq seen t))
                   (funcall filter process text)))
                ((symbol-function 'make-process)
                 (lambda (&rest args)
                   (push (plist-get args :command) commands)
                   (apply make-process args))))
        (org-caldav-test-sync))
      (should seen)
      (should commands)
      (should-not (string-match-p (regexp-quote secret) (format "%S" commands))))))

(ert-deftest org-caldav-background-export-like-foreground ()
  "The second Emacs exports the same text as this one."
  (org-caldav-test-with-calendar
      (concat "#+TODO: OPEN | SHUT\n* OPEN Task :work:\n:PROPERTIES:\n:ID: one\n:END:\n"
              "<2030-01-01 Tue 10:00-11:00>\nSee [[special:x][the page]] and [[file:a.org][a file]].\n"
              "** Child\n:PROPERTIES:\n:ID: two\n:END:\nNo date\n"
              "* Skipped :private:\n:PROPERTIES:\n:ID: three\n:END:\n<2030-01-02 Wed>\n")
    (let ((org-link-parameters (cons '("special" :follow ignore) org-link-parameters))
          (org-caldav-exclude-tags '("private"))
          (user-full-name "Zoé")
          (clean (lambda (text) (replace-regexp-in-string "^DTSTAMP:.*\n" "" text)))
          (exported nil))
      (org-link-make-regexps)
      (unwind-protect
          (let ((done (symbol-function 'org-caldav-background--export-done)))
            (cl-letf (((symbol-function 'org-caldav-background--export-done)
                       (lambda (run &rest args)
                         (apply done run args)
                         (setq exported
                               (plist-get (org-caldav-background--exported run) :ics)))))
              (org-caldav-test-sync))
            (should-not (string-match-p "Exporting in this Emacs" (org-caldav-test-debug-text)))
            (should (string-match-p "the page" exported))
            (should (equal (funcall clean exported)
                           (funcall clean
                                    (with-current-buffer (org-caldav--export)
                                      (buffer-string))))))
        (org-link-make-regexps)))))

(ert-deftest org-caldav-background-export-foreign ()
  "A function that the second Emacs cannot have brings the export back here."
  (org-caldav-test-with-calendar org-caldav-test-meeting
    (let* ((called 0)
           (org-export-before-parsing-functions
            (list (lambda (_backend) (cl-incf called)))))
      (org-caldav-test-sync)
      (should (= called 1))
      (should (org-caldav-test-event "one"))
      (should (string-match-p "Exporting in this Emacs" (org-caldav-test-debug-text))))))

(ert-deftest org-caldav-background-export-links ()
  "The second Emacs asks for the links that only this Emacs can export."
  (org-caldav-test-with-calendar
      (concat "* Meeting\n:PROPERTIES:\n:ID: one\n:END:\n<2030-01-01 Tue 10:00-11:00>\n"
              "[[mine:a b][Café \\ \"x\"]], [[mine:none]], [[old:y]] and [[plain:z][the rest]].\n")
    (let* ((asked nil)
           (org-link-parameters
            `(("mine" :export ,(lambda (path description backend _info)
                                 (push path asked)
                                 (and description
                                      (format "<%s|%s|%s>" path description backend))))
              ("old" :export ,(lambda (path _description _backend)
                                (concat "old-" path)))
              ("plain" :export ,(lambda (&rest _) nil))
              ,@org-link-parameters)))
      (org-link-make-regexps)
      (unwind-protect
          (progn
            (org-caldav-test-sync)
            (should-not (string-match-p "Exporting in this Emacs" (org-caldav-test-debug-text)))
            (should (equal (reverse asked) '("a b" "none")))
            (let ((event (replace-regexp-in-string
                          "\r?\n " "" (org-caldav-test-event "one"))))
              (should (string-match-p "<a b|Café" event))
              (should (string-match-p "old-y" event))
              (should (string-match-p "the rest" event))))
        (org-link-make-regexps)))))

(ert-deftest org-caldav-background-export-link-error ()
  "A link that cannot be exported brings the export back here."
  (org-caldav-test-with-calendar
      (concat "* Meeting\n:PROPERTIES:\n:ID: one\n:END:\n"
              "<2030-01-01 Tue 10:00-11:00>\n[[mine:x]]\n")
    (let ((org-link-parameters
           `(("mine" :export ,(lambda (_path _description _backend info)
                                (if info "from here" (error "No information"))))
             ,@org-link-parameters)))
      (org-link-make-regexps)
      (unwind-protect
          (progn
            (org-caldav-test-sync)
            (should (string-match-p "Exporting in this Emacs.*No information"
                                    (org-caldav-test-debug-text)))
            (should (string-match-p "from here" (org-caldav-test-event "one"))))
        (org-link-make-regexps)))))

(ert-deftest org-caldav-background-export-prompt ()
  "A prompt in the second Emacs ends its export at once."
  (org-caldav-test-with-calendar org-caldav-test-meeting
    (let* ((library (expand-file-name "caldav-test-prompt.el" org-caldav-save-directory))
           (load-path (cons (file-name-directory library) load-path)))
      (write-region
       (concat ";;; -*- lexical-binding: t; -*-\n(defun caldav-test-prompt (&rest _) (when noninteractive (unless (get 'caldav-test-prompt 'here) (y-or-n-p \"Sure? \"))))\n"
               "(provide 'caldav-test-prompt)\n")
       nil library nil 'silent)
      (load library nil t)
      (put 'caldav-test-prompt 'here t)
      (let ((org-export-before-parsing-functions '(caldav-test-prompt))
            (start (float-time)))
        (org-caldav-test-sync)
        (should (< (- (float-time) start) 20))
        (should (string-match-p "Exporting in this Emacs" (org-caldav-test-debug-text)))
        (should (org-caldav-test-event "one"))))))

(ert-deftest org-caldav-background-description-function ()
  "The user's function changes each description, and its error stops one event."
  (org-caldav-test-with-calendar ""
    (let ((put (lambda (uid description)
                 (org-caldav-test-put
                  uid (org-caldav-test-ics
                       uid uid (format "DESCRIPTION:%s\r\n" description)))))
          (org-caldav-description-function
           (lambda (description)
             (when (string-search "bad" description)
               (error "Bad description"))
             (string-remove-suffix "Join here" description))))
      (funcall put "a@x" "Agenda. Join here")
      (funcall put "b@x" "Join here")
      (funcall put "c@x" "bad")
      (funcall put "d@x" "* Starred")
      (org-caldav-test-sync)
      (let ((text (org-caldav-test-text inbox)))
        (should (string-match-p "^Agenda\\. ?$" text))
        (should-not (string-match-p "Join here" text))
        ;; What the function returns is escaped as well.
        (should (string-match-p "^\u200b\\* Starred$" text))
        (should (string-match-p "^\\* b@x" text))
        (should-not (string-match-p "^\\* c@x" text)))
      (should (member '("cal" "c@x" new-in-cal error:cal->org) org-caldav-sync-result))
      ;; For a change too.
      (funcall put "a@x" "Notes. Join here")
      (org-caldav-test-sync)
      (should (string-match-p "^Notes\\. ?$" (org-caldav-test-text inbox)))
      (should-not (string-match-p "Agenda\\|Join here" (org-caldav-test-text inbox)))
      ;; Without a function, the text is that of the calendar.
      (setq org-caldav-description-function nil)
      (funcall put "a@x" "Plain. Join here")
      (org-caldav-test-sync)
      (should (string-match-p "^Plain\\. Join here$" (org-caldav-test-text inbox))))))

(ert-deftest org-caldav-background-bindings ()
  "Settings given for one sync are in effect in all of its steps."
  (org-caldav-test-with-calendar org-caldav-test-meeting
    (org-caldav-background-sync t '((org-caldav-sync-direction cal->org)))
    (org-caldav-test-wait)
    (should-not (org-caldav-test-event "one"))
    (org-caldav-test-sync)
    (should (org-caldav-test-event "one"))))

(provide 'org-caldav-background-test)
;;; org-caldav-background-test.el ends here
