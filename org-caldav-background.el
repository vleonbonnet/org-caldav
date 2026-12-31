;;; org-caldav-background.el --- Sync without blocking Emacs  -*- lexical-binding: t; -*-
;; Copyright, authorship, license: see org-caldav.el.

;;; Commentary:

;; In the foreground, a sync asks the server, exports the Org files and
;; changes them in one go, and Emacs waits until all of it is done.
;; `org-caldav-background-sync' runs the same sync in four steps:
;;
;; 1. curl reads the tag of the calendar (CTag), which changes with any
;;    of its events.  If neither the tag nor the Org files changed since
;;    the last complete sync, the sync is done.
;; 2. curl gets the list of events, and the events that changed, while a
;;    second Emacs exports a copy of the Org files.  After a change of the
;;    time zone, curl gets the other events too, and a second Emacs
;;    computes their timestamps.
;; 3. Emacs runs `org-caldav--sync-events' on this data, which changes
;;    the Org files.  This is the only step that stops Emacs.  If the
;;    user types meanwhile, it undoes its changes and tries again once
;;    Emacs is idle.
;; 4. curl sends the changes made in Org to the server.
;;
;; The sync state on disk always describes what both sides are known to
;; have.  Until the server confirms a change made in Org, the state keeps
;; the event as it was, so the next sync sends the change again.

;;; Code:

(require 'org-caldav)
(require 'org-agenda)

(defcustom org-caldav-curl-program "curl"
  "Program that sends the requests of a background sync."
  :group 'org-caldav
  :type 'string)

(defcustom org-caldav-background-idle-delay 2
  "Seconds without input before a background sync changes the Org files."
  :group 'org-caldav
  :type 'number)

(defconst org-caldav-background--max-requests 4
  "Number of events to get from the server at the same time.")

(defconst org-caldav-background--max-restarts 5
  "Number of times a sync starts over because something changed meanwhile.")

(defconst org-caldav-background--max-age 300
  "Seconds after which a sync asks the server again before it applies changes.")

(defconst org-caldav-background--emacs-timeout 120
  "Seconds after which a second Emacs is ended.")

(define-error 'org-caldav-background-prompt
              "An entry needs a decision, use M-x org-caldav-sync")

(define-error 'org-caldav-background-foreign
              "The export needs a function that the second Emacs does not have")

(cl-defstruct (org-caldav-background--run
               (:constructor org-caldav-background--make-run)
               (:conc-name org-caldav-background--)
               (:copier nil))
  "A background sync."
  (calendars nil :documentation "Calendars left to sync, the current one first.")
  (bindings nil :documentation "List of (VARIABLE VALUE) in effect during the sync.")
  (interactive nil :documentation "Non-nil if the user waits for the result.")
  (start nil :documentation "Time at which the sync started.")
  (results nil :documentation "Value for `org-caldav-sync-result'.")
  (processes nil :documentation "Processes that did not end yet.")
  (timers nil :documentation "Timers that may still call back.")
  (directories nil :documentation "Directories of the second Emacsen that did not end yet.")
  ;; Below, about the current calendar.
  (restarts 0 :documentation "Number of times this calendar was started over.")
  (authenticated nil :documentation "Non-nil once the user was asked to log in.")
  (key nil :documentation "What the export depends on, see `org-caldav-background--current-key'.")
  (exported nil :documentation "The plist from the export, or nil before it ends.")
  (ctag nil :documentation "Tag of the calendar, or nil if it has none.")
  (etags nil :documentation "Alist from UID to etag, for each event of the calendar.")
  (responses nil :documentation "Hash table from URL to response, for the events.")
  (timestamps nil :documentation "Value of `org-caldav--get-timestamps'.")
  (ready nil :documentation "Time at which all the server's data was there, or nil.")
  (events nil :documentation "Event list, supposing that all writes succeed.")
  (zone nil :documentation "Value of `org-caldav-previous-zone' for the sync state.")
  (writes nil :documentation "List of (METHOD URL DATA HEADERS UID) left to send.")
  (unconfirmed nil :documentation "UIDs with a write that the server did not confirm.")
  (confirmed nil :documentation "UIDs whose writes the server confirmed.")
  (outdated nil :documentation "Non-nil if others changed the calendar meanwhile."))

;; Not in Emacs 27.
(defvar inhibit-interaction)

(defvar org-caldav-background--run nil
  "The background sync in progress, or nil.")

(defvar org-caldav-background--snapshots nil
  "Alist from events URL to what the last sync of the calendar left.
Each value is a plist with these keys:
  :ctag, :etags  The calendar's tag, and the list of its events.
  :key, :ics     What the export depended on, and its result, or nil if
                 the next sync has to export again.
  :state         Modification time of the sync state on disk.
  :complete      Non-nil if nothing was left to do.")

;;; Commands

;;;###autoload
(defun org-caldav-background-sync (&optional interactive bindings)
  "Sync Org with calendar while Emacs stays usable.
INTERACTIVE is non-nil if the user waits for the result.  BINDINGS is
a list of (VARIABLE VALUE), as in `let', in effect during the sync.  If
there are any, a sync in progress ends, and this one replaces it."
  (interactive "p")
  (when (org-caldav-use-oauth2)
    (user-error "A calendar with OAuth2 can only be synced in the foreground"))
  (when (and org-caldav-background--run
             (or bindings
                 ;; Nothing is left that could go on with it.
                 (and (null (org-caldav-background--processes org-caldav-background--run))
                      (null (org-caldav-background--timers org-caldav-background--run)))))
    (org-caldav-background--end org-caldav-background--run))
  (cond
   ((null org-caldav-background--run)
    (let ((run (org-caldav-background--make-run
                :calendars (or (copy-sequence org-caldav-calendars) (list nil))
                :bindings bindings
                :interactive interactive
                :start (float-time))))
      (setq org-caldav-background--run run)
      (org-caldav-background--do
       run
       (lambda ()
         (org-caldav-debug-print 1 "========== Started sync in the background.")
         (org-caldav-background--begin run)))))
   (interactive
    (setf (org-caldav-background--interactive org-caldav-background--run) t)
    (message "org-caldav sync: already running."))))

(defun org-caldav-background-cancel ()
  "End the background sync in progress.
Changes that were not applied yet are found again by the next sync."
  (interactive)
  (when org-caldav-background--run
    (org-caldav-background--end org-caldav-background--run)
    (message "org-caldav sync: canceled.")))

;;; Running the steps

(defun org-caldav-background--do (run function)
  "Call FUNCTION with the settings of RUN in effect.
Do nothing if RUN has ended.  An error in FUNCTION ends RUN."
  (when (eq run org-caldav-background--run)
    (let ((org-caldav--sync-start-time (org-caldav-background--start run))
          (bindings (org-caldav-background--bindings run))
          (start (float-time)))
      (condition-case err
          (cl-progv (mapcar #'car bindings) (mapcar #'cadr bindings)
            (org-caldav--call-with-calendar
             (car (org-caldav-background--calendars run))
             function))
        (quit
         (org-caldav-background--end run)
         (signal 'quit nil))
        (error (org-caldav-background--fail run err)))
      (let ((elapsed (- (float-time) start)))
        (when (> elapsed 0.02)
          (org-caldav-debug-print
           1 (format "Emacs was busy for %.3f s." elapsed)))))))

(defun org-caldav-background--later (run seconds idle function)
  "Call FUNCTION for RUN in SECONDS.
If IDLE is non-nil, wait until Emacs is idle for that long."
  (let (timer)
    (setq timer (funcall (if idle #'run-with-idle-timer #'run-at-time)
                         seconds nil
                         (lambda ()
                           (setf (org-caldav-background--timers run)
                                 (delq timer (org-caldav-background--timers run)))
                           (org-caldav-background--do run function))))
    (push timer (org-caldav-background--timers run))
    timer))

(defun org-caldav-background--end (run)
  "End RUN, with everything it started."
  (when (eq run org-caldav-background--run)
    (setq org-caldav-background--run nil))
  (mapc #'cancel-timer (org-caldav-background--timers run))
  (dolist (process (org-caldav-background--processes run))
    (set-process-sentinel process #'ignore)
    (delete-process process)
    (when (buffer-live-p (process-buffer process))
      (kill-buffer (process-buffer process))))
  (setf (org-caldav-background--timers run) nil
        (org-caldav-background--processes run) nil)
  (mapc (lambda (directory) (org-caldav-background--delete-directory run directory))
        (org-caldav-background--directories run))
  (setq org-caldav-sync-result (org-caldav-background--results run)))

(defun org-caldav-background--fail (run err)
  "End RUN because of the error ERR."
  (org-caldav-debug-print 1 (format "Sync ended: %s" (error-message-string err)))
  (dolist (uid (org-caldav-background--unconfirmed run))
    (org-caldav-background--set-result run uid 'error 'error:org->cal))
  (org-caldav-background--end run)
  ;; Without a network, a sync on a timer would complain all day.
  (when (or (org-caldav-background--interactive run)
            (not (eq (car err) 'org-caldav-no-answer)))
    (message "org-caldav sync ended: %s" (error-message-string err))))

(defun org-caldav-background--finish (run)
  "End RUN, after the last calendar."
  (org-caldav-background--end run)
  (org-caldav-debug-print 1 "Sync done.")
  (when (or (org-caldav-background--interactive run)
            org-caldav-sync-result)
    (when org-caldav-show-sync-results
      (org-caldav-display-sync-results))
    (message "%s" (org-caldav-sync-summary))))

;;; Requests

(defun org-caldav-background--config-string (string)
  "Return STRING quoted for a configuration file of curl."
  (concat "\""
          (replace-regexp-in-string
           "[\\\"\n\r\t]"
           (lambda (char)
             (cdr (assoc char '(("\\" . "\\\\") ("\"" . "\\\"") ("\n" . "\\n")
                                ("\r" . "\\r") ("\t" . "\\t")))))
           string t t)
          "\""))

(defun org-caldav-background--authorization (method url)
  "Return the Authorization header that url.el would send to URL, or nil.
METHOD is that of the request."
  ;; This registers the ways to log in that url.el knows.
  (url-do-setup)
  (let ((url-request-method method)
        (url-basic-auth-storage 'url-http-real-basic-auth-storage))
    (url-get-authentication (url-generic-parse-url url) nil 'any nil)))

(defun org-caldav-background--curl-config (method url data headers)
  "Return the configuration that makes curl send a request.
See `org-caldav-background--request' for METHOD, URL, DATA and HEADERS."
  (let ((authorization (org-caldav-background--authorization method url)))
    (mapconcat
     (lambda (option)
       (if (consp option)
           (format "%s = %s\n" (car option)
                   (org-caldav-background--config-string (cdr option)))
         (concat option "\n")))
     `("include" "silent" "show-error" "suppress-connect-headers"
       "globoff" "location"
       ("max-redirs" . "5")
       ("max-time" . ,(number-to-string org-caldav-request-timeout))
       ("request" . ,method)
       ("url" . ,(url-encode-url url))
       ("header" . "Expect:")
       ,@(mapcar (lambda (header)
                   (cons "header" (format "%s: %s" (car header) (cdr header))))
                 headers)
       ;; This reaches curl on its standard input, as the arguments of a
       ;; process are public.
       ,@(when authorization
           `(("header" . ,(concat "Authorization: " authorization))))
       ,@(when data
           `(("data-raw" . ,data))))
     "")))

(defun org-caldav-background--parse-response (output)
  "Return (STATUS . RESPONSE) from the OUTPUT of curl.
RESPONSE has the headers and body of the last response, without those
of redirects."
  (while (string-match (rx bos "HTTP/" (+ (not (in "\r\n")))
                           (* (opt "\r") "\n" (+ (not (in "\r\n"))))
                           (opt "\r") "\n" (opt "\r") "\n"
                           (group "HTTP/" (+ (in "0-9.")) " " (+ digit)))
                       output)
    (setq output (substring output (match-beginning 1))))
  (unless (string-match "\\`HTTP/[0-9.]+ \\([0-9]+\\)" output)
    (error "No valid HTTP response from the CalDAV server"))
  (cons (string-to-number (match-string 1 output)) output))

(defun org-caldav-background--request (run request callback &optional try)
  "Send REQUEST for RUN, and call CALLBACK with (STATUS . RESPONSE).
REQUEST is a list (METHOD URL DATA HEADERS).  If the server does not
answer, end RUN.  If it answers with a temporary error, send REQUEST
again, up to `org-caldav-retry-attempts' times.  TRY counts them."
  (pcase-let* ((`(,method ,url ,data ,headers) request)
               (try (or try 1))
               (default-directory (file-name-as-directory temporary-file-directory))
               (buffer (generate-new-buffer " *org-caldav-curl*"))
               (config (org-caldav-background--curl-config method url data headers)))
    (org-caldav-debug-print 3 (format "Request: %s %s\n%s" method url (or data "")))
    (with-current-buffer buffer
      (set-buffer-multibyte nil))
    (org-caldav-background--process
     run (list org-caldav-curl-program "--disable" "--config" "-") buffer config
     (lambda (status output)
       (unless (zerop status)
         (signal 'org-caldav-no-answer
                 (list url (string-trim output))))
       (let ((response (org-caldav-background--parse-response output)))
         (org-caldav-debug-print 3 (format "Response: %s" (cdr response)))
         (cond
          ((and (org-caldav--temporary-status-p (car response))
                (< try org-caldav-retry-attempts))
           (org-caldav-debug-print
            1 (format "(Try %d) %s %s: status %d" try method url (car response)))
           (org-caldav-background--later
            run (* 2 try) nil
            (lambda ()
              (org-caldav-background--request run request callback (1+ try)))))
          ((and (= (car response) 401)
                (not (org-caldav-background--authenticated run)))
           ;; Let url.el find or ask for the password, and start over.
           (setf (org-caldav-background--authenticated run) t)
           (org-caldav-check-connection)
           (org-caldav-background--restart run "logged in"))
          (t
           (funcall callback response))))))))

(defun org-caldav-background--process (run command buffer input callback)
  "Start COMMAND for RUN, with its output in BUFFER.
Send INPUT to its standard input.  If INPUT is a function, it is the
process filter, and the standard input stays open.  When COMMAND ends,
kill BUFFER and call CALLBACK with the exit status and the output."
  (let ((process
         (make-process
          :name "org-caldav" :buffer buffer :command command
          :connection-type 'pipe :coding '(binary . utf-8-unix) :noquery t
          :filter (and (functionp input) input)
          :sentinel
          (lambda (process _event)
            (unless (process-live-p process)
              (setf (org-caldav-background--processes run)
                    (delq process (org-caldav-background--processes run)))
              (let ((output (with-current-buffer buffer
                              (buffer-string)))
                    (status (process-exit-status process)))
                (kill-buffer buffer)
                (org-caldav-background--do
                 run (lambda () (funcall callback status output)))))))))
    (push process (org-caldav-background--processes run))
    (unless (functionp input)
      ;; The program may have ended already.
      (ignore-errors
        (process-send-string process input)
        (process-send-eof process)))))

(defun org-caldav-background--check-status (status url &rest accepted)
  "Signal an error if STATUS, the answer for URL, is not a success.
ACCEPTED lists other values of STATUS that are fine."
  (unless (or (<= 200 status 299) (memq status accepted))
    (error "The CalDAV server answered with status %d for %s" status url)))

(defun org-caldav-background--propfind (url depth body)
  "Return a request for the properties in BODY, of URL and DEPTH levels below."
  (list "PROPFIND" url
        (concat "<?xml version=\"1.0\" encoding=\"utf-8\" ?>\n"
                "<D:propfind xmlns:D=\"DAV:\""
                " xmlns:CS=\"http://calendarserver.org/ns/\">"
                "<D:prop>" body "</D:prop></D:propfind>\n")
        `(("Depth" . ,(number-to-string depth))
          ("Content-type" . "text/xml"))))

;;; Reading the calendar

(defun org-caldav-background--get-ctag (run callback)
  "Get the calendar's CTag for RUN, and call CALLBACK with it.
A server that has none gives nil."
  (let ((url (org-caldav-events-url)))
    (org-caldav-background--request
     run (org-caldav-background--propfind url 0 "<CS:getctag/>")
     (lambda (response)
       ;; A new calendar can be missing until it has an event.
       (org-caldav-background--check-status (car response) url 404)
       (funcall callback
                (when (string-match
                       (concat "<\\(?:[[:alnum:]_.-]+:\\)?getctag"
                               "\\(?:[[:space:]][^>]*\\)?>\\([^<]+\\)<")
                       (cdr response))
                  (string-trim (match-string 1 (cdr response)))))))))

(defun org-caldav-background--get-etags (run callback)
  "Get the list of events for RUN, and call CALLBACK with it.
The list is as in `org-caldav-background--etags'."
  (let ((url (org-caldav-events-url)))
    (org-caldav-background--request
     run (org-caldav-background--propfind url 1 "<D:getetag/>")
     (lambda (response)
       (org-caldav-background--check-status (car response) url 404)
       (funcall callback
                (unless (= (car response) 404)
                  (org-caldav-background--parse-etags (cdr response))))))))

(defun org-caldav-background--parse-etags (response)
  "Return an alist from UID to etag, from a RESPONSE with their list."
  (org-caldav-get-icsfiles-etags-from-properties
   (delq nil
         (mapcar (lambda (resource)
                   (let-alist resource
                     (unless (string-empty-p .getetag)
                       (list .href 'DAV:getetag .getetag))))
                 (org-caldav--parse-multistatus response)))))

(defun org-caldav-background--request-all (run requests each callback)
  "Send REQUESTS for RUN, `org-caldav-background--max-requests' at a time.
Call EACH with a request and its response, as (STATUS . RESPONSE).  Call
CALLBACK once all of them were answered."
  (let ((left (length requests))
        next)
    (setq next
          (lambda ()
            (when-let* ((request (pop requests)))
              (org-caldav-debug-print
               1 (format "Getting %s (%s)" (nth 1 request) (car request)))
              (org-caldav-background--request
               run request
               (lambda (response)
                 (funcall each request response)
                 (setq left (1- left))
                 (if (zerop left)
                     (funcall callback)
                   (funcall next)))))))
    (if (zerop left)
        (funcall callback)
      (dotimes (_ org-caldav-background--max-requests)
        (funcall next)))))

(defun org-caldav-background--get-events (run urls callback)
  "Get the responses for URLS that RUN does not have, then call CALLBACK."
  (let ((responses (org-caldav-background--responses run)))
    (org-caldav-background--request-all
     run
     (mapcar (lambda (url) (list "GET" url nil nil))
             (seq-remove (lambda (url) (gethash url responses))
                         (delete-dups urls)))
     (lambda (request response)
       (let ((url (nth 1 request)))
         ;; The sync decides about an event that the server did not list.
         (when (assoc (org-caldav-background--url-uid url)
                      (org-caldav-background--etags run))
           (org-caldav-background--check-status (car response) url 404 410))
         (puthash url (cdr response) responses)))
     callback)))

(defun org-caldav-background--saved-events ()
  "Return the event list of the sync state on disk."
  (org-caldav--call-with-saved-state (lambda () org-caldav-event-list)))

(defun org-caldav-background--wanted-events (etags)
  "Return what a sync needs of the events in ETAGS, as (URLS . UIDS).
URLS are those of the events that changed since the last sync.  UIDS are
the other events whose timestamps in Org the sync has to check."
  (when (org-caldav-sync-do-cal->org)
    (org-caldav--call-with-saved-state
     (lambda ()
       (let ((known (make-hash-table :test #'equal))
             (org-caldav--entries nil)
             urls same)
         (dolist (event org-caldav-event-list)
           (puthash (car event) event known))
         (dolist (cur etags)
           (let ((event (gethash (car cur) known)))
             (cond
              ((null event)
               (push (org-caldav--event-url (car cur)) urls))
              ((eq (org-caldav-event-status event) 'ignored))
              ((equal (org-caldav-event-etag event) (cdr cur))
               (push event same))
              (t (push (org-caldav--event-url (car cur)) urls)))))
         (cons urls (org-caldav--outdated-uids same)))))))

(defun org-caldav-background--get-timestamps (run uids callback)
  "Get for RUN the timestamps of the events UIDS, then call CALLBACK."
  (let* ((timestamps (make-hash-table :test #'equal))
         (get (lambda (asked callback)
                (let (responses)
                  (org-caldav-background--request-all
                   run
                   (mapcar (lambda (asked)
                             (pcase-let ((`(,url ,method . ,rest)
                                          (org-caldav--timestamps-request asked)))
                               `(,method ,url ,@rest ,asked)))
                           asked)
                   (lambda (request response)
                     (push (cons (nth 4 request) (cdr response)) responses))
                   (lambda ()
                     (org-caldav-background--compute-timestamps
                      run responses callback)))))))
    (setf (org-caldav-background--timestamps run) timestamps)
    (funcall get (seq-partition uids org-caldav--multiget-size)
             (lambda ()
               ;; Not every server can answer for several events.
               (funcall get (org-caldav--missing-timestamps uids timestamps) callback)))))

(defun org-caldav-background--read-calendar (run ctag etags)
  "Get for RUN the events that changed in the calendar.
CTAG is the calendar's tag, read before anything else.  ETAGS is the
list of its events if CTAG shows that it is still valid."
  (setf (org-caldav-background--ctag run) ctag
        (org-caldav-background--responses run) (make-hash-table :test #'equal))
  (let ((get-events
         (lambda (etags)
           (setf (org-caldav-background--etags run) etags)
           (pcase-let ((`(,urls . ,uids) (org-caldav-background--wanted-events etags)))
             (org-caldav-background--get-events
              run urls
              (lambda ()
                (org-caldav-background--get-timestamps
                 run uids
                 (lambda () (org-caldav-background--check-calendar run)))))))))
    (if etags
        (funcall get-events etags)
      (org-caldav-background--get-etags run get-events))))

(defun org-caldav-background--check-calendar (run)
  "Check that the calendar did not change while RUN read it."
  (if (null (org-caldav-background--ctag run))
      (org-caldav-background--calendar-ready run)
    (org-caldav-background--get-ctag
     run
     (lambda (ctag)
       (if (equal ctag (org-caldav-background--ctag run))
           (org-caldav-background--calendar-ready run)
         (org-caldav-background--count-restart run "the calendar changed")
         (org-caldav-background--read-calendar run ctag nil))))))

(defun org-caldav-background--calendar-ready (run)
  "Note that RUN has all it needs from the server."
  (setf (org-caldav-background--ready run) (float-time))
  (org-caldav-background--maybe-apply run))

;;; Exporting the Org files

(defconst org-caldav-background--skipped-options
  '(org-modules org-babel-load-languages org-link-parameters
                org-agenda-files org-persist-directory)
  "Options that the second Emacs does not get.")

(defun org-caldav-background--options ()
  "Return an alist with the options of Org and org-caldav that were changed.
An option whose value cannot be read back is left out."
  (let ((groups (list 'org 'org-caldav))
        (seen (make-hash-table :test #'eq))
        (print-length nil)
        (print-level nil)
        options)
    (with-temp-buffer
      (while groups
        (dolist (member (get (pop groups) 'custom-group))
          (let ((symbol (car member)))
            (unless (gethash member seen)
              (puthash member t seen)
              (cond
               ((eq (cadr member) 'custom-group)
                (push symbol groups))
               ((and (eq (cadr member) 'custom-variable)
                     (boundp symbol)
                     (not (memq symbol org-caldav-background--skipped-options))
                     ;; Hooks are mostly about display and editing.
                     (not (string-match-p "-\\(?:hooks?\\|functions\\)\\'"
                                          (symbol-name symbol))))
                (let ((value (symbol-value symbol)))
                  (unless (or (equal value
                                     (ignore-errors
                                       (eval (car (get symbol 'standard-value)) t)))
                              (string-match-p "#<" (prin1-to-string value)))
                    (push (cons symbol value) options))))))))))
    options))

(defun org-caldav-background--library (function)
  "Return the file that a second Emacs can load to get FUNCTION, or nil."
  (when-let* (((symbolp function))
              (file (symbol-file function 'defun))
              ;; The init file is not a library.
              ((assq 'provide (cdr (assoc file load-history)))))
    file))

(defun org-caldav-background--links ()
  "Return an alist from type of link to its export function.
The function is t if it is not from Org, so only this Emacs has it."
  (let ((org (file-name-directory (symbol-file 'org-version 'defun))))
    (mapcar (lambda (link)
              (let* ((function (plist-get (cdr link) :export))
                     (library (org-caldav-background--library function)))
                (cons (car link)
                      (if (or (null function)
                              (and library
                                   (equal (file-name-directory library) org)))
                          function
                        t))))
            org-link-parameters)))

(defun org-caldav-background--write-job (directory variables)
  "Write to DIRECTORY what a second Emacs loads first.
VARIABLES is an alist from variables to their values there."
  (with-temp-file (expand-file-name "job.el" directory)
    (let ((print-length nil)
          (print-level nil)
          (print-circle t))
      (setq buffer-file-coding-system 'utf-8-emacs-unix)
      (insert ";;; -*- lexical-binding: t; coding: utf-8-emacs-unix -*-\n")
      (pcase-dolist (`(,symbol . ,value) variables)
        (prin1 `(set-default ',symbol ',value) (current-buffer))
        (insert "\n")))))

(defun org-caldav-background--write-export-job (directory)
  "Write to DIRECTORY what a second Emacs needs for the export.
Signal an error if it cannot do the export."
  (let* ((hooks `((org-export-before-processing-functions
                   . ,org-export-before-processing-functions)
                  (org-export-before-parsing-functions
                   . ,org-export-before-parsing-functions)))
         (links (org-caldav-background--links))
         (libraries
          (delete-dups
           (append
            (mapcar (lambda (function)
                      (or (org-caldav-background--library function)
                          (signal 'org-caldav-background-foreign (list function))))
                    (remq t (apply #'append (mapcar #'cdr hooks))))
            (delq nil (mapcar (lambda (link)
                                (org-caldav-background--library (cdr link)))
                              links)))))
         (number 0)
         files)
    (dolist (file (org-caldav-get-org-files-for-sync))
      (let ((copy (expand-file-name (format "%d.org" (cl-incf number)) directory))
            (coding-system-for-write 'utf-8-emacs-unix))
        (with-current-buffer (org-caldav--org-buffer file)
          (org-with-wide-buffer
           (write-region nil nil copy nil 'silent)))
        (push (list (expand-file-name file) copy) files)))
    (org-caldav-background--write-job
     directory
     ;; Set before Org loads, as in an init file.
     `(,@(org-caldav-background--options)
       ,@hooks
       ;; A library may need others, from any directory.
       (load-path
        . ,(delete-dups
            (append (org-caldav-background--load-path)
                    (mapcar #'file-name-directory libraries)
                    (remq nil load-path))))
       (user-full-name . ,user-full-name)
       (org-caldav-background--job
        . (:files ,(nreverse files) :links ,links :libraries ,libraries))))))

(defun org-caldav-background--load-path ()
  "Return the directories of Org and org-caldav."
  (mapcar (lambda (function) (file-name-directory (symbol-file function 'defun)))
          '(org-version org-caldav--export)))

(defun org-caldav-background--make-directory (run)
  "Return a new directory for a second Emacs of RUN."
  (let ((directory (file-name-as-directory (make-temp-file "org-caldav-" t))))
    (push directory (org-caldav-background--directories run))
    directory))

(defun org-caldav-background--start-emacs (run directory function filter callback)
  "Start a second Emacs for RUN that loads job.el in DIRECTORY and calls FUNCTION.
FUNCTION gets the name of a file for its result as the argument of the
command line.  FILTER is the process filter, or nil.  Then delete DIRECTORY,
and call CALLBACK with the result, or nil, and with the output."
  (let* ((default-directory directory)
         (process-environment (cons "EMACSLOADPATH" process-environment))
         (file (expand-file-name "result.el" directory))
         timer)
    (org-caldav-background--process
     run
     `(,(expand-file-name invocation-name invocation-directory)
       "-Q" "--batch"
       "-l" ,(expand-file-name "job.el" directory)
       "-l" "org-caldav-background"
       "-f" ,(symbol-name function) ,file)
     (generate-new-buffer " *org-caldav-emacs*")
     (or filter "")
     (lambda (status output)
       (cancel-timer timer)
       (setf (org-caldav-background--timers run)
             (delq timer (org-caldav-background--timers run)))
       (let ((result
              (when (and (eq status 0) (file-exists-p file))
                (with-temp-buffer
                  (let ((coding-system-for-read 'utf-8-emacs-unix))
                    (insert-file-contents file))
                  (read (current-buffer))))))
         (org-caldav-background--delete-directory run directory)
         (funcall callback result (string-trim output)))))
    (setq timer
          (org-caldav-background--later
           run org-caldav-background--emacs-timeout nil
           (lambda ()
             (error "The second Emacs did not end after %d seconds"
                    org-caldav-background--emacs-timeout))))))

(defun org-caldav-background--start-export (run)
  "Export the Org files of RUN in a second Emacs."
  (org-caldav-debug-print 1 "Exporting the Org files in a second Emacs.")
  (setf (org-caldav-background--exported run) nil)
  (let ((directory (org-caldav-background--make-directory run)))
    (condition-case err
        (progn
          (org-caldav-background--write-export-job directory)
          (org-caldav-background--start-emacs
           run directory 'org-caldav-background-export-batch
           (org-caldav-background--answer-filter run)
           (lambda (result output)
             (org-caldav-background--export-done run result output))))
      (org-caldav-background-foreign
       (org-caldav-background--delete-directory run directory)
       (org-caldav-background--export-here run (error-message-string err))))))

(defun org-caldav-background--compute-timestamps (run responses callback)
  "Add to the timestamps of RUN those of the events in RESPONSES.
RESPONSES is a list of arguments for `org-caldav--response-timestamps', as
\(ASKED . RESPONSE).  Then call CALLBACK.

A second Emacs does this, as it takes several milliseconds for an event."
  (if (null responses)
      (funcall callback)
    (let* ((zone (org-caldav--zone))
           (directory (org-caldav-background--make-directory run))
           (number 0)
           (files (mapcar
                   (pcase-lambda (`(,asked . ,response))
                     (let ((file (expand-file-name (format "%d.txt" (cl-incf number))
                                                   directory))
                           (coding-system-for-write 'binary))
                       (write-region response nil file nil 'silent)
                       (cons asked file)))
                   responses)))
      (org-caldav-background--write-job
       directory
       `(,@(org-caldav-background--options)
         (load-path . ,(delete-dups (append (org-caldav-background--load-path)
                                            (remq nil load-path))))
         ;; For the names of the days.
         (system-time-locale . ,system-time-locale)
         (org-caldav-background--job . (:responses ,files))))
      (org-caldav-background--start-emacs
       run directory 'org-caldav-background-timestamps-batch nil
       (lambda (result output)
         (pcase-dolist (`(,uid . ,value)
                        (if (equal zone (plist-get result :zone))
                            (plist-get result :timestamps)
                          (org-caldav-debug-print
                           1 (format "Computing in this Emacs, the second one cannot: %s"
                                     (or (plist-get result :message) output)))
                          (org-caldav-background--timestamps-of responses)))
           (puthash uid value (org-caldav-background--timestamps run)))
         (funcall callback))))))

(defun org-caldav-background--timestamps-of (responses)
  "Return an alist from UID to timestamps, for the events in RESPONSES.
RESPONSES is as for `org-caldav-background--compute-timestamps'."
  (mapcan (pcase-lambda (`(,asked . ,response))
            (org-caldav--response-timestamps asked response))
          responses))

(defconst org-caldav-background--question "org-caldav-question: "
  "Start of a line with a question of the second Emacs.")

(defun org-caldav-background--encode (object)
  "Return OBJECT as a line of ASCII text."
  (let ((print-length nil)
        (print-level nil))
    (base64-encode-string
     (encode-coding-string (prin1-to-string object) 'utf-8-emacs-unix) t)))

(defun org-caldav-background--decode (line)
  "Return the object that `org-caldav-background--encode' turned into LINE."
  (read (decode-coding-string (base64-decode-string line) 'utf-8-emacs-unix)))

(defun org-caldav-background--answer-filter (run)
  "Return a process filter that answers the questions of the export of RUN."
  (lambda (process output)
    (let (questions)
      (when (buffer-live-p (process-buffer process))
        (with-current-buffer (process-buffer process)
          (goto-char (point-max))
          (insert output)
          (goto-char (point-min))
          (while (re-search-forward
                  (concat "^" org-caldav-background--question "\\(.*\\)\n") nil t)
            (push (match-string 1) questions)
            (replace-match ""))))
      (dolist (question (nreverse questions))
        (org-caldav-background--do
         run
         (lambda ()
           (let ((answer (apply #'org-caldav-background--export-link
                                (org-caldav-background--decode question))))
             ;; The second Emacs may have ended meanwhile.
             (ignore-errors
               (process-send-string
                process
                (concat (org-caldav-background--encode answer) "\n"))))))))))

(defun org-caldav-background--export-link (type path description backend)
  "Export the link of TYPE to PATH for the second Emacs.
DESCRIPTION is the exported description, and BACKEND that of the
export.  Return (t . TEXT), or (nil . MESSAGE) after an error.  TEXT is
nil if Org has to export the link itself."
  (let ((function (plist-get (cdr (assoc type org-link-parameters)) :export)))
    (condition-case err
        (with-temp-buffer
          (let ((text (condition-case nil
                          (funcall function path description backend nil)
                        (wrong-number-of-arguments
                         (funcall function path description backend)))))
            (cons t (and text (substring-no-properties text)))))
      (error (cons nil (error-message-string err))))))

(defun org-caldav-background--export-done (run result output)
  "Go on with RUN after its export gave RESULT, or nil.
OUTPUT is what the second Emacs printed."
  (cond
   ((plist-get result :ics)
    (setf (org-caldav-background--exported run) result)
    (org-caldav-background--maybe-apply run))
   ((not (eq (plist-get result :error) 'org-caldav-background-prompt))
    (org-caldav-background--export-here
     run (or (plist-get result :message) output)))
   ((org-caldav-background--interactive run)
    (org-caldav-prepare-scheduled-deadline-timestamps
     (org-caldav-get-org-files-for-sync))
    (org-caldav-background--restart run "a timestamp was corrected"))
   (t
    (signal 'org-caldav-background-prompt nil))))

(defun org-caldav-background--export-here (run reason)
  "Export the Org files of RUN in this Emacs, because of REASON."
  (org-caldav-debug-print
   1 (format "Exporting in this Emacs, the second one cannot: %s" reason))
  (org-caldav--call-in-context
   (lambda ()
     (let ((org-caldav--entries nil))
       ;; Org has to know the IDs.
       (org-caldav--entries))
     (setf (org-caldav-background--exported run)
           (with-current-buffer (org-caldav--export)
             (prog1 (list :ics (buffer-string))
               (kill-buffer))))))
  ;; This may have added IDs.
  (setf (org-caldav-background--key run) (org-caldav-background--current-key))
  (org-caldav-background--maybe-apply run))

(defun org-caldav-background--delete-directory (run directory)
  "Delete DIRECTORY, which a second Emacs of RUN used."
  (setf (org-caldav-background--directories run)
        (remove directory (org-caldav-background--directories run)))
  (delete-directory directory t))

;;; The second Emacs

(defvar org-caldav-background--job nil
  "In the second Emacs, a plist that says what to do.")

(defun org-caldav-background--ask (type path description backend)
  "In the second Emacs, have the main one export the link of TYPE to PATH.
DESCRIPTION and BACKEND are as for the export function of a link."
  (princ (concat org-caldav-background--question
                 (org-caldav-background--encode
                  (list type path
                        (and description (substring-no-properties description))
                        backend))
                 "\n")
         #'external-debugging-output)
  (pcase-let ((`(,done . ,text)
               (org-caldav-background--decode
                (let ((inhibit-interaction nil))
                  (read-from-minibuffer "")))))
    (unless done
      (error "Link %s:%s: %s" type path text))
    text))

(defun org-caldav-background--heading-ids ()
  "Return a list with (POSITION . ID) for each heading of the buffer."
  (let ((case-fold-search t)
        headings)
    (org-with-wide-buffer
     (goto-char (point-min))
     (while (re-search-forward org-outline-regexp-bol nil t)
       (let ((beg (match-beginning 0)))
         (push (cons beg (org-caldav--drawer-value "ID" (org-caldav--skip-heading)))
               headings))))
    (nreverse headings)))

(defun org-caldav-background--new-ids (before after)
  "Return the headings of BEFORE without an ID, with their ID from AFTER.
Both are values of `org-caldav-background--heading-ids'."
  (delq nil
        (cl-mapcar (lambda (old new)
                     (when (and (null (cdr old)) (cdr new))
                       (cons (car old) (cdr new))))
                   before after)))

(defun org-caldav-background-export-batch ()
  "In the second Emacs, export the Org files and write the result."
  (org-caldav-background--write-result #'org-caldav-background--export-job))

(defun org-caldav-background-timestamps-batch ()
  "In the second Emacs, compute timestamps and write the result."
  (org-caldav-background--write-result
   (lambda (_directory)
     (list :zone (org-caldav--zone)
           :timestamps
           (org-caldav-background--timestamps-of
            (mapcar (pcase-lambda (`(,asked . ,file))
                      (cons asked (with-temp-buffer
                                    (set-buffer-multibyte nil)
                                    (insert-file-contents-literally file)
                                    (buffer-string))))
                    (plist-get org-caldav-background--job :responses)))))))

(defun org-caldav-background--write-result (function)
  "In the second Emacs, call FUNCTION and write what it returns.
This goes to the file named on the command line.  FUNCTION is called with
the directory of the file, which nothing else uses."
  (let* ((file (pop command-line-args-left))
         (result
          (condition-case err
              (funcall function (file-name-directory file))
            (error (list :error (car err) :message (error-message-string err)))))
         (coding-system-for-write 'utf-8-emacs-unix)
         (print-length nil)
         (print-level nil))
    (write-region (prin1-to-string result) nil file nil 'silent)))

(defun org-caldav-background--export-job (directory)
  "Export the files of `org-caldav-background--job'.
Write nothing outside of DIRECTORY."
  (org-id-locations-load)
  (setq org-id-locations-file (expand-file-name "ids" directory)
        org-persist-directory (expand-file-name "persist" directory)
        org-element-cache-persistent nil
        org-inhibit-startup t
        org-caldav-save-buffers nil
        org-caldav-background nil
        create-lockfiles nil
        auto-save-default nil
        enable-local-variables :safe
        ;; The standard input is for answers, and nobody sees a prompt.
        inhibit-interaction t)
  (dolist (library (plist-get org-caldav-background--job :libraries))
    (load library nil t))
  (pcase-dolist (`(,type . ,export) (plist-get org-caldav-background--job :links))
    (org-link-set-parameters
     type :export
     (if (or (null export) (and (not (eq export t)) (fboundp export)))
         export
       (lambda (path description backend _info)
         (org-caldav-background--ask type path description backend)))))
  (let* ((buffers
          (mapcar
           (pcase-lambda (`(,name ,copy))
             (with-current-buffer (create-file-buffer name)
               (let ((coding-system-for-read 'utf-8-emacs-unix))
                 (insert-file-contents copy))
               ;; Links in the file are relative to its real place.
               (setq buffer-file-name name
                     buffer-file-truename (abbreviate-file-name (file-truename name))
                     default-directory (file-name-directory name))
               (org-mode)
               (hack-local-variables)
               (add-hook 'write-contents-functions
                         (lambda () (error "This Emacs must not write %s" name))
                         nil t)
               (set-buffer-modified-p nil)
               (current-buffer)))
           (plist-get org-caldav-background--job :files)))
         (headings (mapcar (lambda (buffer)
                             (with-current-buffer buffer
                               (org-caldav-background--heading-ids)))
                           buffers))
         (ics (cl-letf (((symbol-function 'read-char-choice)
                         (lambda (&rest _)
                           (signal 'org-caldav-background-prompt nil))))
                (org-caldav--call-in-context
                 (lambda ()
                   (with-current-buffer (org-caldav--export)
                     (buffer-string)))))))
    (prog1
        (list :ics (substring-no-properties ics)
              :ids (cl-mapcar
                    (lambda (buffer before)
                      (with-current-buffer buffer
                        (cons buffer-file-name
                              (org-caldav-background--new-ids
                               before (org-caldav-background--heading-ids)))))
                    buffers headings))
      (dolist (buffer buffers)
        (with-current-buffer buffer
          (set-buffer-modified-p nil))))))

;;; Starting

(defun org-caldav-background--current-key ()
  "Return what the export of the current calendar depends on."
  (list (org-caldav-events-url) org-caldav-sync-direction
        org-caldav-select-tags org-caldav-exclude-tags
        org-caldav-skip-conditions org-caldav-sync-todo
        org-caldav-todo-deadline-schedule-warning-days
        (org-caldav--zone) org-caldav-delete-org-entries
        ;; Entries leave the export as they age.
        (and org-caldav-days-in-past (format-time-string "%F"))
        (mapcar (lambda (file)
                  (let ((buffer (org-caldav--org-buffer file)))
                    (cons buffer (buffer-chars-modified-tick buffer))))
                (org-caldav--org-files))))

(defun org-caldav-background--state-time ()
  "Return the modification time of the sync state on disk, or nil."
  (file-attribute-modification-time
   (file-attributes (org-caldav-sync-state-filename org-caldav-calendar-id))))

(defun org-caldav-background--prepare-buffers ()
  "Check that the Org files can be changed, and read again what changed on disk."
  (dolist (file (org-caldav--org-files))
    (with-current-buffer (org-caldav--org-buffer file)
      (let ((user (file-locked-p buffer-file-name)))
        (when (stringp user)
          (error "%s is being edited by %s" (buffer-name) user)))
      (unless (verify-visited-file-modtime)
        (when (buffer-modified-p)
          (error "%s changed both on disk and in Emacs" (buffer-name)))
        (revert-buffer t t t)))))

(defun org-caldav-background--begin (run)
  "Start RUN for its current calendar."
  (when (org-caldav-sync-do-org->cal)
    (if (org-caldav-background--interactive run)
        (org-caldav--check-org-files)
      (dolist (file (org-caldav-get-org-files-for-sync))
        (unless (file-exists-p file)
          (error "File %s does not exist" file)))))
  (org-caldav-background--prepare-buffers)
  (let* ((key (org-caldav-background--current-key))
         (snapshot (cdr (assoc (org-caldav-events-url)
                               org-caldav-background--snapshots)))
         (same (and (plist-get snapshot :ics)
                    (equal key (plist-get snapshot :key)))))
    (setf (org-caldav-background--key run) key
          (org-caldav-background--ready run) nil
          (org-caldav-background--exported run)
          (cond (same (list :ics (plist-get snapshot :ics)))
                ((not (org-caldav-sync-do-org->cal)) (list :ics ""))))
    (org-caldav-background--get-ctag
     run
     (lambda (ctag)
       (let ((unchanged (and ctag (equal ctag (plist-get snapshot :ctag)))))
         (if (and unchanged same
                  (plist-get snapshot :complete)
                  (equal (plist-get snapshot :state)
                         (org-caldav-background--state-time)))
             (progn
               (org-caldav-debug-print
                1 (format "Nothing changed (CTag %s)." ctag))
               (org-caldav-background--next-calendar run))
           (org-caldav-background--read-calendar
            run ctag (and unchanged (plist-get snapshot :etags)))))))
    (unless (org-caldav-background--exported run)
      (org-caldav-background--start-export run))))

(defun org-caldav-background--count-restart (run reason)
  "Note that RUN has to read something again because of REASON."
  (org-caldav-debug-print 1 (format "Starting over: %s." reason))
  (when (> (cl-incf (org-caldav-background--restarts run))
           org-caldav-background--max-restarts)
    (error "Too many changes during the sync, try again later")))

(defun org-caldav-background--restart (run reason)
  "Start over with the current calendar of RUN because of REASON."
  (org-caldav-background--count-restart run reason)
  ;; Callbacks of the previous attempt must not come back.
  (let ((results (org-caldav-background--results run)))
    (org-caldav-background--end run)
    (setf (org-caldav-background--results run) results))
  (setq org-caldav-background--run run)
  (org-caldav-background--begin run))

(defun org-caldav-background--next-calendar (run)
  "Go on with the next calendar of RUN, or finish."
  (if (null (cdr (org-caldav-background--calendars run)))
      (org-caldav-background--finish run)
    (pop (org-caldav-background--calendars run))
    (setf (org-caldav-background--restarts run) 0
          (org-caldav-background--authenticated run) nil)
    (org-caldav-background--do
     run (lambda () (org-caldav-background--begin run)))))

;;; Applying the changes

(defun org-caldav-background--maybe-apply (run)
  "Apply the changes of RUN once both sides are ready."
  (when (and (org-caldav-background--ready run)
             (org-caldav-background--exported run))
    (org-caldav-background--schedule
     run (org-caldav-background--interactive run))))

(defun org-caldav-background--schedule (run now)
  "Apply the changes of RUN once Emacs is idle, or at once if NOW."
  (let ((idle (current-idle-time)))
    (if (or now
            (and idle (>= (float-time idle) org-caldav-background-idle-delay)))
        (org-caldav-background--later
         run 0 nil (lambda () (org-caldav-background--apply run)))
      (org-caldav-background--later
       run org-caldav-background-idle-delay t
       (lambda () (org-caldav-background--apply run))))))

(defun org-caldav-background--apply (run)
  "Apply the changes of RUN to the Org files, and collect those to send."
  (org-caldav-background--prepare-buffers)
  (cond
   ((not (equal (org-caldav-background--key run) (org-caldav-background--current-key)))
    (org-caldav-background--restart run "the Org files or the time zone changed"))
   ((> (- (float-time) (org-caldav-background--ready run))
       org-caldav-background--max-age)
    ;; Waiting for the user is no reason to give up.
    (setf (org-caldav-background--restarts run) 0)
    (org-caldav-background--restart run "the calendar's data is old"))
   (t
    (pcase (org-caldav-background--attempt run)
      ('done
       (org-caldav-background--send run))
      (`(missing . ,urls)
       (org-caldav-background--get-events
        run urls (lambda () (org-caldav-background--check-calendar run))))
      (_
       (org-caldav-debug-print 1 "Interrupted by the user, waiting.")
       (org-caldav-background--schedule run nil))))))

(defun org-caldav-background--may-ask-p ()
  "Return non-nil if applying the changes can ask the user something."
  (or (eq org-caldav-delete-org-entries 'ask)
      (eq org-caldav-delete-calendar-entries 'ask)
      (org-caldav--call-with-saved-state #'org-caldav--missing-files)))

(defun org-caldav-background--attempt (run)
  "Sync the events of RUN with the data it has.
Return `done', or a list (missing URL...) if it needs more events, or
something else if the user typed.  Unless it returns `done', the Org
files and the sync state are as before."
  (let* ((buffers (mapcar #'org-caldav--org-buffer (org-caldav--org-files)))
         (save-buffers org-caldav-save-buffers)
         (may-ask (org-caldav-background--may-ask-p))
         (org-caldav-save-buffers nil)
         (org-caldav-event-list nil)
         (org-caldav-previous-files nil)
         (org-caldav-previous-zone nil)
         (org-caldav-sync-result nil)
         (org-caldav-empty-calendar (null (org-caldav-background--etags run)))
         (org-caldav--entries nil)
         (org-caldav--gone-events nil)
         (org-caldav--changed-buffers nil)
         (org-caldav-ics-buffer nil)
         (response-buffers nil)
         (org-caldav--prepared
          (list :ics (plist-get (org-caldav-background--exported run) :ics)
                :etags (org-caldav-background--etags run)
                :timestamps (org-caldav-background--timestamps run)
                :request (lambda (url &optional method data headers)
                           (let ((buffer (org-caldav-background--answer
                                          run url method data headers)))
                             (push buffer response-buffers)
                             buffer))))
         (sync (lambda ()
                 (catch 'org-caldav-background--missing
                   (org-caldav-background--preserving-positions
                    buffers
                    (lambda ()
                      (org-caldav--call-in-context
                       (lambda ()
                         (org-caldav-background--insert-ids run)
                         (org-caldav--sync-events nil)))))
                   'done))))
    (setf (org-caldav-background--writes run) nil)
    (unwind-protect
        (catch 'org-caldav-background--undo
          (org-caldav--atomically
           (lambda ()
             (let ((outcome (if may-ask
                                (funcall sync)
                              (while-no-input (funcall sync)))))
               (unless (eq outcome 'done)
                 (throw 'org-caldav-background--undo outcome)))
             (let ((inhibit-quit t))
               ;; The files come first.  A state that knows an event which
               ;; is not in Org would delete it from the calendar.
               (when save-buffers
                 (dolist (buffer (append buffers org-caldav--changed-buffers))
                   (with-current-buffer buffer
                     (when (buffer-modified-p)
                       (let ((inhibit-message t))
                         (save-buffer))))))
               (org-caldav-background--save-attempt run)
               'done))))
      (mapc #'kill-buffer (seq-filter #'buffer-live-p response-buffers))
      (when (buffer-live-p org-caldav-ics-buffer)
        (kill-buffer org-caldav-ics-buffer))
      ;; Undoing the changes also counts as a change of the buffer.
      (setf (org-caldav-background--key run) (org-caldav-background--current-key)))))

(defun org-caldav-background--preserving-positions (buffers function)
  "Call FUNCTION, and restore point and the narrowing of BUFFERS."
  (if (null buffers)
      (funcall function)
    (with-current-buffer (car buffers)
      (save-restriction
        (save-excursion
          (widen)
          (org-caldav-background--preserving-positions (cdr buffers) function))))))

(defun org-caldav-background--insert-ids (run)
  "Give headings in the Org files the IDs that the export of RUN gave them."
  (pcase-dolist (`(,file . ,ids)
                 (plist-get (org-caldav-background--exported run) :ids))
    (when ids
      (with-current-buffer (org-caldav--org-buffer file)
        ;; From the end, so that the other positions stay valid.
        (pcase-dolist (`(,position . ,id)
                       (sort (copy-sequence ids) (lambda (a b) (> (car a) (car b)))))
          (goto-char position)
          (org-entry-put nil "ID" id))))))

(defun org-caldav-background--answer (run url method data headers)
  "Answer a request of `org-caldav--sync-events' with what RUN has.
Return a buffer with the response.  A request that changes the
calendar is kept for later, and answered as if it had succeeded.  The
arguments URL, METHOD, DATA and HEADERS are those of
`org-caldav-url-retrieve-synchronously'."
  (let ((response
         (pcase method
           ((or "PUT" "DELETE")
            (push (list method url data headers (org-caldav-background--url-uid url))
                  (org-caldav-background--writes run))
            "HTTP/1.1 200 OK\r\n\r\n")
           ((or 'nil "GET")
            (or (gethash url (org-caldav-background--responses run))
                (throw 'org-caldav-background--missing
                       (cons 'missing
                             (cons url (org-caldav-background--wanted-urls run))))))
           (_ (error "Unexpected %s request during a background sync" method)))))
    (with-current-buffer (generate-new-buffer " *org-caldav-response*")
      (set-buffer-multibyte nil)
      (insert response)
      (goto-char (point-min))
      (current-buffer))))

(defun org-caldav-background--url-uid (url)
  "Return the UID of the event at URL."
  (let ((name (substring url (length (org-caldav-events-url))
                         (- (length org-caldav-uuid-extension)))))
    ;; Only some callers encode the UID.
    (if (org-caldav-search-event name)
        name
      (decode-coding-string (url-unhex-string name) 'utf-8))))

(defun org-caldav-background--wanted-urls (run)
  "Return the URLs of the events that the sync of RUN may still ask for."
  (let ((responses (org-caldav-background--responses run))
        urls)
    (dolist (event org-caldav-event-list)
      (when (and (memq (org-caldav-event-status event)
                       '(new-in-org changed-in-org deleted-in-org
                                    new-in-cal changed-in-cal back-in-cal))
                 (assoc (car event) (org-caldav-background--etags run)))
        (push (org-caldav--event-url (car event)) urls)))
    (dolist (event org-caldav--gone-events)
      (push (org-caldav--event-url (car event)) urls))
    (seq-remove (lambda (url) (gethash url responses)) urls)))

(defun org-caldav-background--save-attempt (run)
  "Save the sync state after the changes of RUN were made in Org."
  (setf (org-caldav-background--events run) org-caldav-event-list
        (org-caldav-background--zone run) org-caldav-previous-zone
        (org-caldav-background--writes run)
        (nreverse (org-caldav-background--writes run))
        (org-caldav-background--unconfirmed run)
        (delete-dups (mapcar (lambda (write) (nth 4 write))
                             (org-caldav-background--writes run)))
        (org-caldav-background--confirmed run) nil
        (org-caldav-background--outdated run) nil
        (org-caldav-background--results run)
        (append org-caldav-sync-result (org-caldav-background--results run)))
  ;; The export still has the entries that this sync deleted from Org, and
  ;; may lack those that it made active.  It never had those that were
  ;; imported.
  (when (cl-some (lambda (result)
                   (when-let* (((memq (nth 3 result) '(removed-from-org cal->org)))
                               (entry (gethash (nth 1 result) (org-caldav--entries))))
                     (not (nth 1 entry))))
                 org-caldav-sync-result)
    (setf (org-caldav-background--exported run) nil))
  (org-caldav-background--save-state run))

(defun org-caldav-background--save-state (run)
  "Save the sync state of RUN.
Events with a change that the server did not confirm stay as they
were, so that the next sync finds the change again."
  (let* ((unconfirmed (org-caldav-background--unconfirmed run))
         (saved (when unconfirmed
                  (seq-filter (lambda (event) (member (car event) unconfirmed))
                              (org-caldav-background--saved-events))))
         (org-caldav-event-list
          (append (seq-remove (lambda (event) (member (car event) unconfirmed))
                              (org-caldav-background--events run))
                  saved))
         (org-caldav-previous-zone (org-caldav-background--zone run)))
    (org-caldav-save-sync-state)))

;;; Sending the changes

(defun org-caldav-background--send (run)
  "Send the next change of RUN to the server."
  (if-let* ((write (pop (org-caldav-background--writes run))))
      (pcase-let ((`(,method ,url ,_ ,_ ,uid) write))
        (org-caldav-debug-print 1 (format "Sending %s %s" method url))
        (org-caldav-background--request
         run (seq-take write 4)
         (lambda (response)
           (if (or (<= 200 (car response) 299)
                   (and (equal method "DELETE") (memq (car response) '(404 410))))
               (unless (seq-find (lambda (other) (equal (nth 4 other) uid))
                                 (org-caldav-background--writes run))
                 (push uid (org-caldav-background--confirmed run))
                 (setf (org-caldav-background--unconfirmed run)
                       (delete uid (org-caldav-background--unconfirmed run))))
             (org-caldav-background--write-failed run uid method (car response)))
           (org-caldav-background--send run))))
    (if (org-caldav-background--confirmed run)
        (org-caldav-background--get-ctag
         run
         (lambda (ctag)
           (org-caldav-background--get-etags
            run
            (lambda (etags)
              (org-caldav-background--confirm run ctag etags)))))
      (org-caldav-background--calendar-done run))))

(defun org-caldav-background--write-failed (run uid method status)
  "Note that the server refused the change of RUN to UID.
METHOD is that of the request, and STATUS the answer."
  (org-caldav-debug-print
   1 (format "Event UID %s: %s failed with status %d" uid method status))
  ;; Its other changes would not make sense without this one.
  (setf (org-caldav-background--writes run)
        (seq-remove (lambda (write) (equal (nth 4 write) uid))
                    (org-caldav-background--writes run)))
  (org-caldav-background--set-result run uid 'error 'error:org->cal))

(defun org-caldav-background--result (run uid)
  "Return what the results of RUN say about UID in the current calendar."
  (seq-find (lambda (result)
              (and (equal (car result) org-caldav-calendar-id)
                   (equal (nth 1 result) uid)))
            (org-caldav-background--results run)))

(defun org-caldav-background--set-result (run uid status action)
  "Note in the results of RUN that the sync did ACTION to UID.
STATUS and ACTION are as in `org-caldav-sync-result'."
  (setf (org-caldav-background--results run)
        (cons (list org-caldav-calendar-id uid status action)
              (delq (org-caldav-background--result run uid)
                    (org-caldav-background--results run)))))

(defun org-caldav-background--confirm (run ctag etags)
  "Save what the server confirmed for RUN.
CTAG and ETAGS describe the calendar after the changes."
  ;; The new tag also covers what others changed while this sync ran.
  (let ((others (lambda (events)
                  (sort (seq-remove
                         (lambda (event)
                           (member (car event)
                                   (org-caldav-background--confirmed run)))
                         events)
                        (lambda (a b) (string< (car a) (car b)))))))
    (setf (org-caldav-background--outdated run)
          (not (equal (funcall others (org-caldav-background--etags run))
                      (funcall others etags)))))
  (setf (org-caldav-background--ctag run) ctag
        (org-caldav-background--etags run) etags)
  (dolist (uid (org-caldav-background--confirmed run))
    ;; A deleted event is not in the list anymore.
    (when-let* ((event (assoc uid (org-caldav-background--events run))))
      (let ((etag (cdr (assoc uid etags)))
            (status (org-caldav-event-status event)))
        (when etag
          (org-caldav-event-set-etag event etag))
        (unless (org-caldav-background--result run uid)
          (org-caldav-background--set-result run uid status 'org->cal))
        (org-caldav-event-set-status event 'synced))))
  (org-caldav-background--save-state run)
  (org-caldav-background--calendar-done run))

(defun org-caldav-background--calendar-done (run)
  "Remember what RUN left of its current calendar, and go on."
  (let ((url (org-caldav-events-url))
        (complete
         (and (null (org-caldav-background--unconfirmed run))
              (not (org-caldav-background--outdated run))
              (cl-notany (lambda (result)
                           (and (equal (car result) org-caldav-calendar-id)
                                (or (eq (nth 3 result) 'kept-in-org)
                                    (string-prefix-p "error" (symbol-name (nth 3 result))))))
                         (org-caldav-background--results run))
              (cl-every (lambda (event)
                          (memq (org-caldav-event-status event)
                                (if (eq org-caldav-delete-org-entries 'never)
                                    '(nil synced ignored gone deleted-in-cal)
                                  '(nil synced ignored gone))))
                        (org-caldav-background--events run)))))
    (setf (alist-get url org-caldav-background--snapshots nil nil #'equal)
          (list :ctag (org-caldav-background--ctag run)
                :etags (org-caldav-background--etags run)
                :key (org-caldav-background--key run)
                :ics (plist-get (org-caldav-background--exported run) :ics)
                :state (org-caldav-background--state-time)
                :complete complete)))
  (org-caldav-background--next-calendar run))

(provide 'org-caldav-background)
;;; org-caldav-background.el ends here
