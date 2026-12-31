;;; org-caldav.el --- Sync org files with external calendar through CalDAV   -*- lexical-binding: t; -*-

;; Copyright (C) 2012-2017 Free Software Foundation, Inc.
;; Copyright (C) 2018-2024 David Engster

;; Author: David Engster <deng@randomsample.de>
;; Contributor: Jack Kamm <jackkamm@tatersworld.org>
;; Keywords: calendar, caldav
;; URL: https://github.com/dengste/org-caldav/
;; Package-Requires: ((emacs "26.3") (org "9.1"))
;;
;; Version: 3.1
;;
;; This file is not part of GNU Emacs.
;;
;; org-caldav.el is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; org-caldav.el is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with GNU Emacs.  If not, see <http://www.gnu.org/licenses/>.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;;; Commentary:

;; See README.

;;; Code:

(require 'url-dav)
(require 'url-http) ;; b/c of Emacs bug
(require 'ox-icalendar)
(require 'org-id)
(require 'icalendar)
(require 'org-caldav-ical)
(defvar org-link-search-inhibit-query)
(require 'url-util)
(require 'cl-lib)
(require 'button)
(require 'seq)
(require 'dom)
(require 'xml)

(declare-function oauth2-url-retrieve-synchronously "ext:oauth2" (&rest args))
(declare-function oauth2-auth-and-store "ext:oauth2" (&rest args))
(declare-function org-caldav-background-sync "org-caldav-background" (&optional interactive bindings))
(defvar org-agenda-skip-function-global)
(defvar org-inlinetask-min-level)

(defgroup org-caldav nil
  "Sync org files with external calendar through CalDAV."
  :prefix "org-caldav-"
  :group 'calendar)

(defcustom org-caldav-url "https://my.calendarserver.invalid/caldav"
  "Base URL for CalDAV access.
By default, `org-caldav-calendar-id' will be appended to this to
get an URL for calendar events.  If this default is not correct,
use `%s' to where the calendar id must be placed.

Set this to symbol \\='google to use Google Calendar, using OAuth2
authentication.  In that case, also make sure that
`browse-url-browser-function' is set to a Javascript-capable
browser (like `browse-url-firefox').  Note that you need to have
the OAuth2 library installed, and you will also have to set
`org-caldav-oauth2-client-id' and
`org-caldav-oauth2-client-secret' (see README).

In general, if this variable is a symbol, do OAuth2
authentication with access URIs set in
`org-caldav-oauth2-providers'."
  :type 'string)

(defcustom org-caldav-calendar-id "mycalendar"
  "ID of your calendar."
  :type 'string)

(defcustom org-caldav-uuid-extension ".ics"
  "The file extension to add to uuids in webdav requests.
This is usually .ics, but on some servers (davmail), it is .EML"
  :type 'string)

(defcustom org-caldav-files '("~/org/appointments.org")
  "List of files which should end up in calendar.
The file in `org-caldav-inbox' is implicitly included, so you
don't have to add it here."
  :type '(repeat string))

(defcustom org-caldav-select-tags nil
  "List of tags to filter the synced tasks.
If any such tag is found in a buffer, all items that do not carry
one of these tags will not be exported."
  :type '(repeat string))

(defcustom org-caldav-exclude-tags nil
  "List of tags to exclude from the synced tasks.
All items that carry one of these tags will not be exported."
  :type '(repeat string))

(defcustom org-caldav-inbox "~/org/appointments.org"
  "Where to put new entries obtained from calendar.

This can be simply be a filename to an Org file where all new
entries will be put.  It can also be a list, in which case you
can choose between the following options (which are a subset of
the allowed targets in `org-capture-templates'):

 - (file \"path/to/file\"), or
 - (id \"id of existing org entry\"), or
 - (file+headline \"path/to/file\" \"node headline\"), or
 - (file+olp \"path/to/file\" \"Level 1 headline\" \"Level 2\" ...), or
 - (file+olp+datetree \"path/to/file\" \"Level 1 heading\" ...)

For datetree, use `org-caldav-datetree-treetype' to control the
tree-type; see its Help for more info about the datetree behavior."
  :type 'file)

(defcustom org-caldav-datetree-treetype 'month
  "Tree-type when `org-caldav-inbox' is a datetree.

This can be one of `month', `week', or `day'.

Entries are filed into the datetree according to their start
date. TODO's without a scheduled date instead use the current
date at sync time.

Currently, this only controls where new entries are filed;
existing entries whose dates change won't be refiled
automatically.

Since existing entries aren't refiled automatically yet, the
datetree is more useful for light organization of the org-file,
rather than as a precise reflection of your calendar. Therefore
the default value is at the coarsest level of month-tree."
  :type '(choice
          (const :tag "Month-tree" month)
          (const :tag "Week-Day-tree" week)
          (const :tag "Month-Day-tree" day)))

(defcustom org-caldav-sync-direction 'twoway
  "Which kind of sync should be done between Org and calendar.

Default is `twoway', meaning that changes in Org are synced to the
calendar and changes in the calendar are synced back to
Org. Other options are:

  `org->cal': Only sync Org to calendar
  `cal->org': Only sync calendar to Org"
  :type '(choice
          (const :tag "Two-way sync" twoway)
          (const :tag "Only sync org to calendar" org->cal)
          (const :tag "Only sync calendar to Org" cal->org)))


(defcustom org-caldav-calendars nil
  "A list of plists which define different calendars.
Use this variable to sync with several different remote
calendars.  By setting this, `org-caldav-sync' will run several
times, and you can set the global variables like
`org-caldav-calendar-id' for each run through plist keys.

The available keys are: :url, :calendar-id, :files, :select-tags,
:inbox, :skip-conditions, :sync-inbox, and :sync-direction. They
override the corresponding global org-caldav-* variables. You can
also use any other key, which will then override any org-*
variable.

Example:
\\='((:calendar-id \"work@whatever\" :files (\"~/org/work.org\")
   :inbox \"~/org/fromwork.org\")
  (:calendar-id \"stuff@mystuff\"
   :files (\"~/org/sports.org\" \"~/org/play.org\")
   :inbox \"~/org/fromstuff.org\"))"
  :type '(repeat (plist)))

(defcustom org-caldav-save-directory user-emacs-directory
  "Directory where org-caldav saves its sync state."
  :type 'directory)

(defcustom org-caldav-sync-changes-to-org 'title-and-timestamp
  "What kind of changes should be synced from Calendar to Org.
Can be one of the following symbols:
  title-and-timestamp: Sync title line (including tags) and timestamp
  (default).
  title-only: Sync only the title line (including tags).
  timestamp-only: Sync only the timestamp.
  all: Sync everything.

When choosing `all', you should be aware of the fact that the
iCalendar format is pretty limited in what it can store, so you
might loose information in your Org items (take a look at
`org-icalendar-include-body')."
  :type '(choice
          (const :tag "Sync title and timestamp" title-and-timestamp)
          (const :tag "Sync only the title" title-only)
          (const :tag "Sync only the timestamp" timestamp-only)
          (const :tag "Sync everything" all)))

(defcustom org-caldav-days-in-past nil
  "Number of days before today to skip in the exported calendar.
This makes it very easy to keep the remote calendar clean.

nil means include all entries (default)
any number set will cut the dates older than N days in the past."
  :type 'integer)

(defcustom org-caldav-delete-org-entries 'ask
  "Whether entries deleted in calendar may be deleted in Org.
Can be one of the following symbols:

ask = Ask for before deletion (default)
never = Never delete Org entries
always = Always delete
deactivate = Never delete, but make the timestamps inactive

Except with `never', these entries stay too, with inactive timestamps: an
entry with children, one in a file that is not synced, and an imported
one that you keep when asked.  Once the event is back, the timestamps are
active again."
  :type '(choice
          (const :tag "Ask before deletion" ask)
          (const :tag "Never delete Org entries" never)
          (const :tag "Always delete" always)
          (const :tag "Only make the timestamps inactive" deactivate)))

(defcustom org-caldav-delete-calendar-entries 'ask
  "Whether entries deleted in Org may be deleted in calendar.
Can be one of the following symbols:

always = Always delete without asking (default)
ask = Ask for before deletion
never = Never delete calendar entries"
  :type '(choice
          (const :tag "Ask before deletion" ask)
          (const :tag "Never delete calendar entries" never)
          (const :tag "Always delete without asking" always)))

(defcustom org-caldav-max-deletions nil
  "Number of events that a sync may delete on each side, or nil for no limit.
An incomplete answer of the server, or an Org file that is not what it
should be, makes events look deleted that are not.

With a limit, a sync that would delete more events from the calendar
shows a warning and ends with an error before it changes either side.
One that would delete more entries from Org shows a warning, keeps these
entries and does the rest.  If most events are gone from the calendar, it
ends as well.  All this happens again until the events are back, or until
\\[org-caldav-sync-allow-deletions] allows the sync to delete them.

The limit applies to each calendar of `org-caldav-calendars', and also
to deletions that you would be asked about."
  :type '(choice (const :tag "No limit" nil) natnum))

(defcustom org-caldav-verify-org-deletions nil
  "Whether an event stays in the calendar while Org files have its ID.
Normally, an event is deleted from the calendar once Org does not
export its entry anymore.  This also happens if the entry lost its
timestamp, or if Org does not find the property drawer because it is
not right below the heading.

If non-nil, the sync first searches the text of the synced files for
the ID, and deletes the event only if it is in none of them."
  :type 'boolean)

(defcustom org-caldav-skip-conditions nil
  "Conditions for skipping entries during icalendar export.
This must be a list of conditions, which are described in the
doc-string of `org-agenda-skip-if'.  Any entry that matches will
not be exported.  Note that the normal `org-agenda-skip-function'
has no effect on the icalendar exporter."
  :type '(repeat sexp))

(defcustom org-caldav-backup-file
  (expand-file-name "org-caldav-backup.org" user-emacs-directory)
  "Name of the file where org-caldav should backup entries.
Set this to nil if you don't want any backups.

Note that the ID property of the backup entry is renamed to
OLDID, to prevent org-id-find from returning the backup entry in
future syncs."
  :type 'file)

(defcustom org-caldav-show-sync-results 'with-headings
  "Whether to show what was done after syncing.
If this is the symbol `with-headings', the results will also
include headings from Org entries."
  :type '(choice
          (const :tag "Show what was done after syncing including headings" with-headings)
          (const :tag "Don't show what was done after syncing" nil)))

(defcustom org-caldav-retry-attempts 5
  "Number of times trying to retrieve/put events."
  :type 'integer)

(defcustom org-caldav-request-timeout 15
  "Seconds to wait for the answer to a request, or nil to wait forever.
A request left without an answer signals `org-caldav-no-answer', and
ends the sync it belongs to.  This does not apply with OAuth2."
  :type '(choice (number :tag "Seconds") (const :tag "Wait forever" nil)))

(defcustom org-caldav-background nil
  "Whether \\[org-caldav-sync] leaves Emacs usable while it runs.
If non-nil, curl sends the requests and a second Emacs exports the Org
files, so Emacs only stops to apply the changes.  Calendars that use
OAuth2 are still synced in the foreground.  See
`org-caldav-background-sync'."
  :type 'boolean)

(defcustom org-caldav-calendar-preamble
  "BEGIN:VCALENDAR\nPRODID:-//emacs//org-caldav//EN\nVERSION:2.0\nCALSCALE:GREGORIAN\n"
  "Preamble used for iCalendar events.
You usually should not have to touch this, but it might be
necessary to add timezone information here in case your CalDAV
server does not do that for you, or if you want to use a
different timezone in your Org files."
  :type 'string)

(defcustom org-caldav-sync-todo nil
  "Whether to sync TODO's with the CalDav server. If you enable
this, you should also set `org-icalendar-include-todo' to
`all'.

This feature is relatively new and less well tested; it is
recommended to have backups before enabling it."
  :type 'boolean)

(defcustom org-caldav-todo-priority '((0 nil) (1 "A") (5 "B") (9 "C"))
  "Mapping between iCalendar and Org TODO priority levels.

The iCalendar priority is an integer 1-9, with lower number
having higher priority, and 0 equal to unspecified priority. The
default Org priorities are A-C, but this can be changed with
`org-priority-highest' and `org-priority-lowest'. If you change
the default Org priority, you should also update this
variable (`org-caldav-todo-priority').

The default mapping is: 0 is no priority, 1-4 is #A, 5-8 is #B,
and 9 is #C.

TODO: Store the priority in a property and sync it."
  :type '(repeat sexp))

(defcustom org-caldav-todo-percent-states '((0 "TODO") (100 "DONE"))
  "Mapping between `org-todo-keywords' & iCal VTODO's percent-complete.

iCalendar's percent-complete is a positive integer between 0 and
100. The default value for `org-caldav-todo-percent-states' maps
these to `org-todo-keywords' as follows: 0-99 is TODO, and 100 is
DONE.

The following example would instead map 0 to TODO, 1 to NEXT,
2-99 to PROG, and 100 to DONE:

  (setq org-caldav-todo-percent-states
        \\='((0 \"TODO\") (1 \"NEXT\") (2 \"PROG\") (100 \"DONE\")))

Note: You should check that the keywords in
`org-caldav-todo-percent-states' are also valid keywords in
`org-todo-keywords'."
  :type '(repeat sexp))

(defcustom org-caldav-todo-deadline-schedule-warning-days nil
  "Whether to auto-create SCHEDULED timestamp from DEADLINE.

When set to `t', on sync any TODO item with a DEADLINE timestamp
will have a SCHEDULED timestamp added if it doesn't already have
one.

This uses the warning string like DEADLINE: <2017-07-05 Wed -3d>
to a SCHEDULED <2017-07-02 Sun>.  If the warning days (here -3d)
is not given it is taken from `org-deadline-warning-days'.

This might be useful for OpenTasks users, to prevent the app from
showing tasks which have a deadline years in the future."
  :type 'boolean)

(defcustom org-caldav-debug-level 1
  "Level of debug output in `org-caldav-debug-buffer'.
0 or nil: no debug output.  1: Normal debugging.  2: Excessive
debugging (this will also output event content into the buffer).
3: Very excessive debugging, will also output all URL requests
and responses."
  :type 'integer)

(defcustom org-caldav-debug-buffer "*org-caldav-debug*"
  "Name of the debug buffer."
  :type 'string)

(defcustom org-caldav-resume-aborted 'ask
  "Whether aborted sync attempts should be resumed.
Can be one of the following symbols:

ask = Ask for before resuming (default)
never = Never resume
always = Always resume"
  :type '(choice
          (const :tag "Ask before resuming" ask)
          (const :tag "Never resume" never)
          (const :tag "Always resume" always)))

(defcustom org-caldav-oauth2-providers
  '((google "https://accounts.google.com/o/oauth2/v2/auth"
	    "https://www.googleapis.com/oauth2/v4/token"
	    "https://www.googleapis.com/auth/calendar"
	    "https://apidata.googleusercontent.com/caldav/v2/%s/events"))
  "List of providers that need OAuth2.  Each must be of the form

    IDENTIFIER AUTH-URL TOKEN-URL RESOURCE-URL CALENDAR-URL

where IDENTIFIER is a symbol that can be set in `org-caldav-url'
and `%s' in the CALENDAR-URL denotes where
`org-caldav-calendar-id' must be placed to generate a valid
events URL for a calendar."
  :type '(repeat sexp))

(defcustom org-caldav-oauth2-client-id nil
  "Client ID for OAuth2 authentication."
  :type 'string)

(defcustom org-caldav-oauth2-client-secret nil
  "Client secret for OAuth2 authentication."
  :type 'string)

(defcustom org-caldav-location-newline-replacement ", "
  "String to replace newlines in the LOCATION field with."
  :type 'string)

(defcustom org-caldav-save-buffers t
  "Whether to save Org buffers modified by sync.

Note this might be needed for some versions of Org (9.5+?), which
have trouble finding IDs in unsaved buffers, causing syncs and
the unit tests to fail otherwise."
  :type 'boolean)

(defcustom org-caldav-description-heading-escape 'zero-width-space
  "How to escape leading asterisks in imported descriptions.
`zero-width-space' uses U+200B, removed on export.
`space' uses visible indentation but may change bullets on export."
  :type '(choice (const :tag "Zero width space (U+200B)" zero-width-space)
                 (const :tag "Space" space)))

(defcustom org-caldav-description-function nil
  "Function that changes the description of an imported event, or nil.
It is called with the description from the calendar, and returns the
text to insert in Org, which can be empty.  Use it for example to
remove what a meeting service adds to each invitation."
  :type '(choice (const :tag "Leave as it is" nil) function))

(defcustom org-caldav-description-blank-line-before t
  "Whether DESCRIPTION inserted into org should be preceded by blank line."
  :type 'boolean)

(defcustom org-caldav-description-blank-line-after t
  "Whether DESCRIPTION inserted into org should be followed by blank line."
  :type 'boolean)

(defcustom org-caldav-my-email nil
  "Email address of the current user for attendee matching.
When set, org-caldav uses this to determine PARTICIPATION_TYPE
and REPLY status from event attendee lists.
When nil, org-caldav attempts to extract the email from
`org-caldav-calendar-id'."
  :type '(choice (const :tag "Auto-detect from calendar ID" nil)
                 (string :tag "Email address")))

;; Internal variables
(defvar org-caldav-oauth2-available
  (condition-case nil (require 'oauth2) (error))
  "Whether oauth2 library is available.")

(defvar org-caldav-previous-calendar nil
  "The plist from org-caldav-calendars, which holds the last
synced calendar. Used to properly resume an interupted attempt.")

(defvar org-caldav-event-list nil
  "The event list database.
This is an alist with elements
  (uid md5 etag sequence status reply inactive).
It will be saved to disk between sessions.  The next sync finds each
status anew, except for these two:
  ignored  The event is not synced.
  gone     The event is not in the calendar anymore, but its entry stays.
INACTIVE is the text of the timestamps that a sync made inactive in the
entry, because the event is gone or has no instance left.")

(defvar org-caldav-sync-result nil
  "Result from last synchronization.
Contains an alist with entries
  (calendar-id uid status action)

with status = {new,changed,deleted}-in-{org,cal}, back-in-cal, not-listed
or new-timestamps
and  action = {org->cal, cal->org, error:org->cal, error:cal->org,
removed-from-org, removed-from-cal, kept-in-org, deactivated}.")

(define-error 'org-caldav-no-answer "No answer from the CalDAV server")

(defvar org-caldav--unanswered nil
  "During a sync, a list whose car is non-nil once a request got no answer.
Nil outside of a sync.")

(defvar org-caldav--prepared nil
  "What a sync uses instead of asking the server and exporting, or nil.
This is a plist with these keys:
  :request  Function that answers a request, called with the
            arguments of `org-caldav-url-retrieve-synchronously'.
  :etags    What `org-caldav-get-event-etag-list' returns.
  :ics      The Org files as iCalendar text.
  :timestamps  What `org-caldav--get-timestamps' returns.")

(defvar org-caldav--entries nil
  "During a sync, the value of `org-caldav--read-entries'.")

(defvar org-caldav--allow-deletions nil
  "Non-nil during a sync without the limit of `org-caldav-max-deletions'.")

(defvar org-caldav--gone-events nil
  "The events that the sync is about to ask for, as the calendar lost them.")

(defvar org-caldav--changed-buffers nil
  "Buffers of files that are not synced, but that the sync changed.
The sync saves them, unless they had other changes before.")

(defvar org-caldav--global-settings nil
  "What the current calendar of `org-caldav-calendars' has its own value for.
This is an alist from variables to their global values.")

(defvar org-caldav--kept-entries nil
  "UIDs of the events whose entry was kept because it has children.
There was a warning about each of them in this session.")

(defvar org-caldav--sync-start-time nil
  "Time at which the current sync started, or nil outside of a sync.")

(defvar org-caldav-empty-calendar nil
  "Flag if we have an empty calendar in the beginning.")

(defvar org-caldav--connection-verified nil
  "Non-nil after the first successful connection check in this session.")


(defvar org-caldav-ics-buffer nil
  "Buffer holding the ICS data.")

(defvar org-caldav-oauth2-tokens nil
  "Tokens for OAuth2 authentication.")

(defvar org-caldav-previous-files nil
  "Files that were synced during previous run.")

(defvar org-caldav-previous-zone nil
  "What the previous run computed the timestamps of imported events for.
This is a cons cell (ZONE . UIDS).  ZONE is a value of `org-caldav--zone',
and UIDS are the events whose timestamps are still to correct.")

(defmacro org-caldav--suppress-obsolete-warning (var body)
  "Macro for compatibility.
To be removed when emacs dependency reaches >=27.1."
  (declare (indent defun))
  (if (fboundp 'with-suppressed-warnings)
      `(with-suppressed-warnings ((obsolete ,var))
         ,body)
    `(with-no-warnings ,body)))

(defsubst org-caldav-add-event (uid md5 etag sequence status &optional reply)
  "Add event with UID, MD5, ETAG, SEQUENCE, STATUS and optionally REPLY."
  (setq org-caldav-event-list
	(append org-caldav-event-list
		(list (list uid md5 etag sequence status reply)))))

(defsubst org-caldav-search-event (uid)
  "Return entry with UID from even list."
  (assoc uid org-caldav-event-list))

(defsubst org-caldav-event-md5 (event)
  "Get MD5 from EVENT."
  (nth 1 event))

(defsubst org-caldav-event-etag (event)
  "Get etag from EVENT."
  (nth 2 event))

(defsubst org-caldav-event-sequence (event)
  "Get sequence number from EVENT."
  (nth 3 event))

(defsubst org-caldav-event-status (event)
  "Get status from EVENT."
  (nth 4 event))

(defsubst org-caldav-event-set-status (event status)
  "Set status from EVENT to STATUS."
  (setcar (nthcdr 4 event) status))

(defsubst org-caldav-event-set-etag (event etag)
  "Set etag from EVENT to ETAG."
  (setcar (nthcdr 2 event) etag))

(defsubst org-caldav-event-set-md5 (event md5sum)
  "Set md5 from EVENT to MD5SUM."
  (setcar (cdr event) md5sum))

(defsubst org-caldav-event-set-sequence (event seqnum)
  "Set sequence number from EVENT to SEQNUM."
  (setcar (nthcdr 3 event) seqnum))

(defsubst org-caldav-event-reply (event)
  "Get reply from EVENT."
  (nth 5 event))

(defsubst org-caldav-event-set-reply (event reply)
  "Set reply from EVENT to REPLY."
  (if (nthcdr 5 event)
      (setcar (nthcdr 5 event) reply)
    ;; Backward compat: extend old 5-element tuples.
    (nconc event (list reply))))

(defsubst org-caldav-event-inactive (event)
  "Get the timestamps of EVENT that a sync made inactive in Org."
  (nth 6 event))

(defun org-caldav-event-set-inactive (event text)
  "Set the timestamps of EVENT that a sync made inactive in Org to TEXT."
  (when (or text (org-caldav-event-inactive event))
    (while (< (length event) 7)
      (nconc event (list nil)))
    (setcar (nthcdr 6 event) text)))

(defsubst org-caldav-use-oauth2 ()
  (symbolp org-caldav-url))

(defun org-caldav-filter-events (status)
  "Return list of events with STATUS."
  (delq nil
	(mapcar
	 (lambda (event)
	   (when (eq (org-caldav-event-status event) status)
	     event))
	 org-caldav-event-list)))

;; Since not being able to access an URL via DAV is the most reported
;; error, let's be very verbose about checking for DAV availability.
(defun org-caldav-check-dav (url)
  "Check if URL accepts DAV requests.
Report an error with further details if that is not the case."
  (let* ((buffer (org-caldav-url-retrieve-synchronously url "OPTIONS")))
    (when (not buffer)
      (error "Retrieving URL %s failed." url))
    (with-current-buffer buffer
      (when (zerop (buffer-size))
	(error "Not data received for URL %s (maybe TLS problem)." url))
      (goto-char (point-min))
      (when (not (re-search-forward "^HTTP[^ ]* \\([0-9]+ .*\\)$"
				    (line-end-position) t))
	(switch-to-buffer buffer)
	(error "No valid HTTP response from URL %s." url))
      (let ((response (match-string 1)))
	(when (not (string-match "2[0-9][0-9].*" response))
	  (switch-to-buffer buffer)
	  (error "Error while checking for OPTIONS at URL %s: %s" url response)))
      (mail-narrow-to-head)
      (let ((davheader (mail-fetch-field "dav")))
	(when (not davheader)
	  (switch-to-buffer buffer)
	  (error "The URL %s does not accept DAV requests" url)))))
  t)

(defun org-caldav-check-oauth2 (provider)
  "Check if we have to do OAuth2 authentication.
If that is the case, also check that everything is installed and
configured correctly, and throw an user error otherwise."
  (when (null (assoc provider org-caldav-oauth2-providers))
    (user-error (concat "No OAuth2 provider found for %s in "
			"`org-caldav-oauth2-providers'")
		(symbol-name provider)))
  (when (not org-caldav-oauth2-available)
    (user-error (concat "Oauth2 library is missing "
			"(install from GNU ELPA)")))
  (when (or (null org-caldav-oauth2-client-id)
	    (null org-caldav-oauth2-client-secret))
    (user-error (concat "You need to set oauth2 client ID and secret "
			"for OAuth2 authentication"))))

(defun org-caldav-retrieve-oauth2-token (provider calendar-id)
  "Do OAuth2 authentication for PROVIDER with CALENDAR-ID."
  (let ((cached-token
	 (assoc
	  (concat (symbol-name provider) "__" calendar-id)
	  org-caldav-oauth2-tokens)))
    (if cached-token
	(cdr cached-token)
      (let* ((ids (assoc provider org-caldav-oauth2-providers))
	     (token (oauth2-auth-and-store (nth 1 ids) (nth 2 ids) (nth 3 ids)
					   org-caldav-oauth2-client-id
					   org-caldav-oauth2-client-secret)))
	(when (null token)
	  (user-error "OAuth2 authentication failed"))
	(setq org-caldav-oauth2-tokens
	      (append org-caldav-oauth2-tokens
		      (list (cons (concat (symbol-name provider) "__" calendar-id)
				  token))))
	token))))

(defun org-caldav-url-retrieve-synchronously (url &optional
					      request-method
					      request-data
					      extra-headers)
  "Retrieve URL with REQUEST-METHOD, REQUEST-DATA and EXTRA-HEADERS.
This will switch to OAuth2 if necessary."
  (org-caldav-debug-print
   3 (format "====Sending request:
=====URL: %s
=====METHOD: %s
=====EXTRA-HEADERS: %s
=====DATA:
%s"
             url request-method extra-headers request-data))
  (let ((resultbuf (org-caldav--url-retrieve-synchronously-intern
                    url request-method request-data extra-headers)))
    (org-caldav-debug-print
     3 (concat "====Begin response:\n"
               (if resultbuf (with-current-buffer resultbuf (buffer-string)) "")
               "\n"
               "====End response"))
    resultbuf))

(defun org-caldav--url-retrieve-synchronously-intern
    (url &optional request-method request-data extra-headers)
  "Internal helper function for `org-caldav-url-retrieve-synchronously'."
  (cond
   (org-caldav--prepared
    (funcall (plist-get org-caldav--prepared :request)
	     url request-method request-data extra-headers))
   ((org-caldav-use-oauth2)
    (oauth2-url-retrieve-synchronously
     (org-caldav-retrieve-oauth2-token org-caldav-url org-caldav-calendar-id)
     url request-method request-data
     extra-headers))
   (t
    ;; Callers retry or skip a failed request, each time waiting again.
    (when (car org-caldav--unanswered)
      (signal 'org-caldav-no-answer (list url)))
    (let ((url-request-method request-method)
	  (url-request-data request-data)
	  (url-request-extra-headers extra-headers)
	  (url-show-status nil))
      (or (url-retrieve-synchronously url nil nil org-caldav-request-timeout)
	  (progn
	    (org-caldav--drop-request url)
	    (when org-caldav--unanswered
	      (setcar org-caldav--unanswered t))
	    (signal 'org-caldav-no-answer (list url))))))))

(defun org-caldav--drop-request (url)
  "Close the connections still waiting for URL, and kill their buffers."
  (dolist (buffer (buffer-list))
    (when (and (string-prefix-p " *http " (buffer-name buffer))
	       (when-let* ((object (buffer-local-value 'url-current-object buffer)))
		 (equal (url-recreate-url object) url)))
      (when-let* ((process (get-buffer-process buffer)))
	(set-process-sentinel process #'ignore)
	(delete-process process))
      (let (kill-buffer-query-functions)
	(kill-buffer buffer)))))

(defun org-caldav-namespace-bug-workaround (buffer)
  "Workaraound for Emacs bug #23440 on Emacs version <26.
This is needed for the Radicale CalDAV server which uses DAV as
default namespace."
  (when (< emacs-major-version 26)
    (with-current-buffer buffer
      (save-excursion
	(goto-char (point-min))
	(when (re-search-forward "<[^>]* \\(xmlns=\"DAV:\"\\)" nil t)
	  (replace-match "xmlns:DAV=\"DAV:\"" nil nil nil 1)
	  (goto-char (match-beginning 0))
	  (while (re-search-forward "</?" nil t)
	    (insert "DAV:")))))))

(defun org-caldav-url-dav-get-properties (url property)
  "Retrieve PROPERTY from URL.
Output is the same as `url-dav-get-properties'.  This switches to
OAuth2 if necessary."
  (let ((request-data (concat "<?xml version=\"1.0\" encoding=\"utf-8\" ?>\n"
			      "<DAV:propfind xmlns:DAV='DAV:'>\n<DAV:prop>"
			      "<DAV:" property "/></DAV:prop></DAV:propfind>\n"))
	(extra '(("Depth" . "1") ("Content-type" . "text/xml"))))
    (let ((resultbuf (org-caldav-url-retrieve-synchronously
                      url "PROPFIND" request-data extra))
          (retr 1))
      (while (and (= 0 (buffer-size resultbuf)) (< retr org-caldav-retry-attempts))
        (org-caldav-debug-print 1 (format "org-caldav-url-dav-get-properties: could not get data from url: %s\n trying again..." url))
        (setq resultbuf (org-caldav-url-retrieve-synchronously
                         url "PROPFIND" request-data extra))
        (setq retr (1+ retr)))
      ;; Check if we got a valid result for PROPFIND
      (with-current-buffer resultbuf
	(goto-char (point-min))
	(when (not (re-search-forward "^HTTP[^ ]* \\([0-9]+ .*\\)$"
				      (line-end-position) t))
	  (switch-to-buffer resultbuf)
	  (error "No valid HTTP response from URL %s." url))
	(let ((response (match-string 1)))
	  (when (not (string-match "2[0-9][0-9].*" response))
	    (switch-to-buffer resultbuf)
	    (error "Error while doing PROPFIND for '%s' at URL %s: %s" property url response))))
      (org-caldav-namespace-bug-workaround resultbuf)
      (let ((processed (url-dav-process-response resultbuf url)))
        (org-caldav-debug-print 3 (format "\
====Begin properties (%s)
%s
====End properties (%s)"
                                          property processed property))
        processed))))

(defun org-caldav-check-connection ()
  "Check connection by doing a PROPFIND on CalDAV URL.
Also sets `org-caldav-empty-calendar' if calendar is empty."
  (org-caldav-debug-print 1 (format "Check connection for %s."
				    (org-caldav-events-url)))
  (org-caldav-check-dav (org-caldav-events-url))
  (let* ((output (org-caldav-url-dav-get-properties
		  (org-caldav-events-url) "resourcetype"))
	 (status (plist-get (cdar output) 'DAV:status)))
    ;; We accept any 2xx status. Since some CalDAV servers return 404
    ;; for a newly created and not yet used calendar, we accept it as
    ;; well.
    (unless (or (= (/ status 100) 2)
		(= status 404))
      (org-caldav-debug-print 1 "Got error status from PROPFIND: " output)
      (error "Could not query CalDAV URL %s." (org-caldav-events-url)))
    (if (= status 404)
	(progn
	  (org-caldav-debug-print 1 "Got 404 status - assuming calendar is new and empty.")
	  (setq org-caldav-empty-calendar t))
      (when (= (length output) 1)
	;; This is an empty calendar; fetching etags might return 404.
	(org-caldav-debug-print 1 "This is an empty calendar. Setting flag.")
	(setq org-caldav-empty-calendar t)))
    t))

;; This defun is partly taken out of url-dav.el, written by Bill Perry.
(defun org-caldav-get-icsfiles-etags-from-properties (properties)
  "Return all ics files and etags from PROPERTIES."
  (let (prop files)
    (while (setq prop (pop properties))
      (let ((uid (org-caldav--href-uid (car prop)))
	    (etag (plist-get (cdr prop) 'DAV:getetag)))
      (when (string-match "\"\\(.*\\)\"" etag)
	(setq etag (match-string 1 etag)))
      (when (and uid etag)
	(push (cons uid etag) files))))
    files))

(defun org-caldav--href-uid (href)
  "Return the UID of the event at HREF, or nil if it is not an event."
  (when (string-match (concat ".*/\\(.+\\)\\" org-caldav-uuid-extension "/?$") href)
    (url-unhex-string (match-string 1 href))))

(defun org-caldav--parse-multistatus (response)
  "Return what RESPONSE says about each resource, as a list of alists.
RESPONSE is an answer of the server with its headers.  The keys are
`href', `getetag' and `calendar-data', and the values are strings, which
are empty for what is missing."
  (with-temp-buffer
    (insert (decode-coding-string response 'utf-8))
    (goto-char (point-min))
    (re-search-forward "\r?\n\r?\n")
    (let* ((libxml (and (fboundp 'libxml-available-p) (libxml-available-p)))
	   ;; libxml leaves the namespace out of the names.
	   (tag (lambda (name &optional namespace)
		  (if libxml name (intern (format "%s%s" (or namespace "DAV:") name)))))
	   (tree (if libxml
		     (libxml-parse-xml-region (point) (point-max))
		   (car (xml-parse-region (point) (point-max) nil nil 'symbol-qnames)))))
      (unless (eq (dom-tag tree) (funcall tag 'multistatus))
	(error "The CalDAV server did not answer with a list of events"))
      (mapcar
       (lambda (resource)
	 (mapcar
	  (pcase-lambda (`(,name . ,namespace))
	    (let ((node (car (dom-by-tag resource (funcall tag name namespace)))))
	      (cons name (string-trim
			  (apply #'concat (seq-filter #'stringp (dom-children node)))))))
	  '((href) (getetag) (calendar-data . "urn:ietf:params:xml:ns:caldav"))))
       (dom-by-tag tree (funcall tag 'response))))))

(defun org-caldav-get-event-etag-list ()
  "Return list of events with associated etag from remote calendar.
Return list with elements (uid . etag)."
  (cond
   (org-caldav--prepared
    (copy-tree (plist-get org-caldav--prepared :etags)))
   (org-caldav-empty-calendar nil)
   (t
    (let ((output (org-caldav-url-dav-get-properties
		   (org-caldav-events-url) "getetag")))
      (cond
       ((> (length output) 1)
	;; Everything looks OK - we got a list of "things".
	;; Get all ics files and etags you can find in there.
	(org-caldav-get-icsfiles-etags-from-properties output))
       ((or (null output)
	    (zerop (length output)))
	;; This is definitely an error.
	(error "Error while getting eventlist from %s." (org-caldav-events-url)))
       ((and (= (length output) 1)
	     (stringp (car-safe (car output))))
	(let ((status (plist-get (cdar output) 'DAV:status)))
	  ;; Otherwise the calendar is empty.
	  (unless (eq status 200)
	    (if status
		(error "Error while getting eventlist from %s. Got status code: %d."
		       (org-caldav-events-url) status)
	      (error "Error while getting eventlist from %s."
		     (org-caldav-events-url)))))))))))

(defun org-caldav-get-event (uid &optional with-headers)
  "Get event with UID from calendar.
Function returns a buffer containing the event, or nil if there's
no such event.
If WITH-HEADERS is non-nil, do not delete headers.
If retrieve fails, do `org-caldav-retry-attempts' retries."
  (org-caldav-debug-print 1 (format "Getting event UID %s." uid))
  (let ((counter 0)
	eventbuffer errormessage)
    (while (and (not eventbuffer)
		(< counter org-caldav-retry-attempts))
      (with-current-buffer
	  (org-caldav-url-retrieve-synchronously
	   (org-caldav--event-url uid))
	(goto-char (point-min))
	(cond
	 ((looking-at "HTTP.*2[0-9][0-9]")
	  (setq eventbuffer (current-buffer)))
	 ((looking-at "HTTP[^ ]* 4\\(?:04\\|10\\)")
	  ;; Event does not exist on server — return nil.
	  (org-caldav-debug-print
	   1 (format "Event UID %s not found on server." uid))
	  (setq counter org-caldav-retry-attempts))
	 (t
	  ;; Other HTTP error — retry.
	  (setq errormessage (buffer-substring (point-min) (line-end-position)))
	  (setq counter (1+ counter))
	  (org-caldav-debug-print
	   1 (format "(Try %d) Error when trying to retrieve UID %s: %s"
		     counter uid errormessage))))))
    (unless (or eventbuffer (null errormessage))
      ;; Give up on non-404 errors.
      (error "Failed to retrieve UID %s after %d tries with error %s"
	     uid org-caldav-retry-attempts errormessage))
    (when eventbuffer
      (with-current-buffer eventbuffer
        (unless (search-forward "BEGIN:VCALENDAR" nil t)
	  (error "Failed to find calendar entry for UID %s (see buffer %s)"
	         uid (buffer-name eventbuffer)))
        (beginning-of-line)
        (unless with-headers
	  (delete-region (point-min) (point)))
	(org-caldav--unfold)
        (org-caldav-debug-print 2 (format "Content of event UID %s: " uid)
			        (buffer-string))))
    eventbuffer))

(defun org-caldav--unfold ()
  "Prepare the iCalendar text after point for the parser."
  (save-excursion
    (while (re-search-forward "\^M" nil t)
      (replace-match "")))
  ;; Join lines because of bug in icalendar parsing.
  (save-excursion
    (while (re-search-forward "^ " nil t)
      (delete-char -2))))

(defun org-caldav-convert-buffer-to-crlf ()
  "Converts local buffer to the dos format using crlf at the end
  of the line.  Some ical validators fail otherwise."
  (save-excursion
    (goto-char (point-min))
    (while (not (eobp))
      (goto-char (- (line-end-position) 1))
      (unless (string= (thing-at-point 'char) "\^M")
        (forward-char)
        (insert "\^M"))
      (forward-line))))

(defun org-caldav-put-event (buffer)
  "Add event in BUFFER to calendar.
The filename will be derived from the UID."
  (let ((event (with-current-buffer buffer (buffer-string))))
    (with-temp-buffer
      (insert org-caldav-calendar-preamble event "END:VCALENDAR\n")
      (goto-char (point-min))
      (let* ((uid (org-caldav-get-uid)))
	(org-caldav-debug-print 1 (format "Putting event UID %s." uid))
	(org-caldav-debug-print 2 (format "Content of event UID %s: " uid)
				(buffer-string))
	(setq org-caldav-empty-calendar nil)
	(org-caldav-save-resource
	 (concat (org-caldav-events-url) uid org-caldav-uuid-extension)
	 (encode-coding-string (buffer-string) 'utf-8))))))

(defun org-caldav-push-reply (uid new-reply)
  "Push REPLY change for event UID to CalDAV server.
NEW-REPLY is a human-readable string like \"Accepted\".
Returns non-nil on success."
  (catch 'exit
    (let ((new-partstat (org-caldav--reply-to-partstat new-reply))
	  (my-email (org-caldav--my-email)))
      (unless new-partstat
	(org-caldav-debug-print
	 1 (format "UID %s: Cannot push reply '%s' (no valid PARTSTAT)."
		   uid new-reply))
	(throw 'exit nil))
      (unless my-email
	(org-caldav-debug-print
	 1 (format "UID %s: Cannot push reply (no email configured)." uid))
	(throw 'exit nil))
      (org-caldav-debug-print
       1 (format "UID %s: Fetching event from server (email=%s)."
		 uid my-email))
      (let ((event-buf (org-caldav-get-event uid)))
	(unless event-buf
	  (org-caldav-debug-print
	   1 (format "UID %s: Cannot push reply (event not on server)." uid))
	  (throw 'exit nil))
	(unwind-protect
	    (with-current-buffer event-buf
	      (org-caldav-debug-print
	       2 (format "UID %s: Fetched event content:" uid)
	       (buffer-string))
	      ;; Find and update the user's ATTENDEE PARTSTAT.
	      (goto-char (point-min))
	      (let ((found nil)
		    (email-re (concat "mailto:" (regexp-quote my-email))))
		(org-caldav-debug-print
		 1 (format "UID %s: Searching for ATTENDEE with %s"
			   uid email-re))
		(while (re-search-forward "^ATTENDEE" nil t)
		  (let ((line-start (line-beginning-position))
			(line-end (line-end-position)))
		    (org-caldav-debug-print
		     2 (format "UID %s: Found ATTENDEE line: %s"
			       uid (buffer-substring line-start line-end)))
		    (when (save-excursion
			    (goto-char line-start)
			    (re-search-forward email-re line-end t))
		      (org-caldav-debug-print
		       1 (format "UID %s: Matched user's ATTENDEE line." uid))
		      (goto-char line-start)
		      (if (re-search-forward
			   "PARTSTAT=[^;:\r\n]*" line-end t)
			  (progn
			    (org-caldav-debug-print
			     1 (format "UID %s: Replacing %s with PARTSTAT=%s"
				       uid (match-string 0) new-partstat))
			    (replace-match (concat "PARTSTAT=" new-partstat)))
			;; No PARTSTAT yet; insert before the colon.
			(goto-char line-start)
			(when (re-search-forward ":mailto:" line-end t)
			  (goto-char (match-beginning 0))
			  (org-caldav-debug-print
			   1 (format "UID %s: Inserting PARTSTAT=%s (none existed)"
				     uid new-partstat))
			  (insert ";PARTSTAT=" new-partstat)))
		      (setq found t))))
		(unless found
		  (org-caldav-debug-print
		   1 (format "UID %s: No ATTENDEE line for %s." uid my-email))
		  (throw 'exit nil)))
	      ;; Increment SEQUENCE number.
	      (goto-char (point-min))
	      (if (re-search-forward
		   "^SEQUENCE:\\s-*\\([0-9]+\\)" nil t)
		  (let ((old-seq (match-string 1))
			(new-seq (number-to-string
				  (1+ (string-to-number (match-string 1))))))
		    (org-caldav-debug-print
		     1 (format "UID %s: SEQUENCE %s -> %s" uid old-seq new-seq))
		    (replace-match new-seq nil nil nil 1))
		(goto-char (point-min))
		(when (re-search-forward "^SUMMARY:" nil t)
		  (forward-line)
		  (org-caldav-debug-print
		   1 (format "UID %s: Inserting SEQUENCE:1 (none existed)" uid))
		  (insert "SEQUENCE:1\n")))
	      ;; PUT the modified event directly (buffer has full VCALENDAR).
	      (org-caldav-debug-print
	       1 (format "UID %s: PUTting modified event to %s%s%s"
			 uid (org-caldav-events-url)
			 (url-hexify-string uid) org-caldav-uuid-extension))
	      (org-caldav-debug-print
	       2 (format "UID %s: Modified event content:" uid)
	       (buffer-string))
	      (org-caldav-save-resource
	       (concat (org-caldav-events-url)
		       (url-hexify-string uid) org-caldav-uuid-extension)
	       (encode-coding-string (buffer-string) 'utf-8)))
	  (kill-buffer event-buf))))))

(defun org-caldav-get-server-reply (uid)
  "Fetch event UID from server and return its PARTSTAT as a reply string.
Returns a human-readable reply string, or nil if not found."
  (let ((event-buf (org-caldav-get-event uid))
	(my-email (org-caldav--my-email)))
    (when (and event-buf my-email)
      (unwind-protect
	  (with-current-buffer event-buf
	    (goto-char (point-min))
	    (let ((email-re (concat "mailto:" (regexp-quote my-email))))
	      (catch 'found
		(while (re-search-forward "^ATTENDEE" nil t)
		  (let ((line-start (line-beginning-position))
			(line-end (line-end-position)))
		    (when (save-excursion
			    (goto-char line-start)
			    (re-search-forward email-re line-end t))
		      (goto-char line-start)
		      (if (re-search-forward
			   "PARTSTAT=\\([^;:\r\n]*\\)" line-end t)
			  (throw 'found
				 (org-caldav--partstat-to-reply
				  (match-string 1)))
			(throw 'found "Not replied yet"))))))))
	(kill-buffer event-buf)))))

(defun org-caldav-url-dav-delete-file (url)
  "Delete URL.
Will switch to OAuth2 if necessary."
  (org-caldav-url-retrieve-synchronously url "DELETE"))

(defun org-caldav-delete-event (uid)
  "Delete event UID from calendar.
Returns t on success and nil if an error occurs.  The error will
be caught and a message displayed instead, except when the server
does not answer."
  (org-caldav-debug-print 1 (format "Deleting event UID %s." uid))
  (condition-case err
      (progn
	(org-caldav-url-dav-delete-file
	 (concat (org-caldav-events-url) uid org-caldav-uuid-extension))
	t)
    ;; Taken for deleted, the event would come back as a new one.
    (org-caldav-no-answer (signal (car err) (cdr err)))
    (error
     (progn
       (message "Could not delete URI %s." uid)
       (org-caldav-debug-print 1 "Got error while removing UID:" err)
       nil))))

(defun org-caldav-delete-everything (prefix)
  "Delete all events from Calendar and removes state file.
Again: This deletes all events in your calendar.  So only do this
if you're really sure.  This has to be called with a prefix, just
so you don't do it by accident."
  (interactive "P")
  (if (not prefix)
      (message "This function has to be called with a prefix.")
    (unless (or org-caldav-empty-calendar
		(not (y-or-n-p "This will delete EVERYTHING in your calendar. \
Are you really sure? ")))
      (let ((events (org-caldav-get-event-etag-list))
	    (counter 0)
	    (url-show-status nil))
	(dolist (cur events)
	  (setq counter (1+ counter))
	  (message "Deleting event %d of %d" counter (length events))
	  (org-caldav-delete-event (car cur)))
	(setq org-caldav-empty-calendar t))
      (when (file-exists-p
	     (org-caldav-sync-state-filename org-caldav-calendar-id))
	(delete-file (org-caldav-sync-state-filename org-caldav-calendar-id)))
      (setq org-caldav-event-list nil)
      (setq org-caldav-sync-result nil)
      (message "Done"))))

(defun org-caldav--event-url (uid)
  "Return the URL of the event UID."
  (concat (org-caldav-events-url) (url-hexify-string uid) org-caldav-uuid-extension))

(defun org-caldav-events-url ()
  "Return URL for events."
  (let* ((url
	  (if (org-caldav-use-oauth2)
	      (nth 4 (assoc org-caldav-url org-caldav-oauth2-providers))
	    org-caldav-url))
	 (eventsurl
	  (if (string-match ".*%s.*" url)
	      (format url org-caldav-calendar-id)
	    (concat url "/" org-caldav-calendar-id "/"))))
    (if (string-match ".*/$" eventsurl)
	eventsurl
      (concat eventsurl "/"))))

(defun org-caldav-update-eventdb-from-org (buf)
  "With combined ics file in BUF, update the event database."
  (org-caldav-debug-print 1 "=== Updating EventDB from Org")
  (with-current-buffer buf
    (goto-char (point-min))
    (while (org-caldav-narrow-next-event)
      (let* ((uid (org-caldav-rewrite-uid-in-event))
	     (md5 (unless (string-match "^orgsexp-" uid)
		    (org-caldav-generate-md5-for-org-entry uid)))
	     (event (org-caldav-search-event uid)))
	(cond
	 ((null event)
	  ;; Event does not yet exist in DB, so add it.
	  (org-caldav-debug-print 1
	   (format "Org UID %s: New" uid))
	  (org-caldav-add-event uid md5 nil nil 'new-in-org))
	 ((org-caldav--inactive-entry-p event)
	  (org-caldav-debug-print 1
	   (format "Org UID %s: Not in Cal anymore, or canceled" uid))
	  (unless (eq (org-caldav-event-status event) 'gone)
	    (org-caldav-event-set-status event 'in-org)))
	 ((not (string= md5 (org-caldav-event-md5 event)))
	  ;; Event exists but has changed MD5, so mark it as changed.
	  (org-caldav-debug-print 1
	   (format "Org UID %s: Changed" uid))
	  (org-caldav-event-set-md5 event md5)
	  (org-caldav-event-set-inactive event nil)
	  (org-caldav-event-set-status event 'changed-in-org))
	 ((eq (org-caldav-event-status event) 'new-in-org)
          ;; FIXME This only detects duplicate events that are new. It
          ;; would also be nice to detect duplicate events that
          ;; changed (#267). But this is complicated to detect b/c
          ;; status 'changed-in-org could be from the previous sync
	  (org-caldav-debug-print 1
	   (format "Org UID %s: Error. Double entry." uid))
	  (push (list org-caldav-calendar-id
		      uid 'new-in-org 'error:double-entry)
		org-caldav-sync-result))
	 ((eq (org-caldav-event-status event) 'gone)
	  (org-caldav-debug-print 1
	   (format "Org UID %s: Not in Cal anymore" uid)))
	 (t
	  (org-caldav-debug-print 1
	   (format "Org UID %s: Synced" uid))
	  (org-caldav-event-set-status event 'in-org)))))
    ;; Mark events deleted in Org (but not imported events skipped
    ;; from the ICS export — those still exist in the org file).
    (dolist (cur (org-caldav-filter-events nil))
      (cond
       ((org-caldav--imported-p (car cur))
	(org-caldav-debug-print
	 1 (format "Cal UID %s: Imported, keeping" (car cur)))
	(org-caldav-event-set-status cur 'synced))
       ((org-caldav--inactive-entry-p cur)
	(org-caldav-debug-print
	 1 (format "Cal UID %s: Canceled in Cal, not exported" (car cur)))
	(org-caldav-event-set-status cur 'in-org))
       ((and org-caldav-verify-org-deletions
	     (org-caldav--id-in-files-p (car cur)))
	(org-caldav-debug-print
	 1 (format "Cal UID %s: Not exported, but its ID is in Org, keeping"
		   (car cur)))
	(org-caldav-event-set-status cur 'synced))
       (t
	(org-caldav-debug-print
	 1 (format "Cal UID %s: Deleted in Org" (car cur)))
	(org-caldav-event-set-status cur 'deleted-in-org))))))

(defun org-caldav--imported-p (uid)
  "Return non-nil if the entry of the event UID was imported."
  (if-let* ((entry (gethash uid (org-caldav--entries))))
      (nth 1 entry)
    ;; An event refiled to a file that is not synced.
    (when-let* ((marker (org-id-find uid t)))
      (prog1 (org-entry-get marker "ICAL_EVENT")
	(set-marker marker nil)))))

(defun org-caldav--inactive-entry-p (event)
  "Return non-nil if a sync made the entry of EVENT inactive, and it still is.
The event is gone, or it is in the calendar without an instance.  Org then
usually does not export the entry, and has nothing new for the calendar.
But if the user gave the entry another active timestamp, it does."
  (when-let* (((org-caldav-event-inactive event))
	      ((gethash (car event) (org-caldav--entries)))
	      (marker (org-caldav--find-entry (car event))))
    (prog1 (org-with-point-at marker
	     (and (org-caldav--inactive-timestamps event)
		  (not (org-caldav--timestamps-place nil t))))
      (set-marker marker nil))))

(defun org-caldav-update-eventdb-from-cal ()
  "Update event database from calendar."
  (org-caldav-debug-print 1 "=== Updating EventDB from Cal")
  (let ((events (org-caldav-get-event-etag-list))
	(listed (make-hash-table :test #'equal))
	dbentry)
    (dolist (cur events)
      (puthash (car cur) t listed)
      ;; Search entry in database.
      (setq dbentry (org-caldav-search-event (car cur)))
      (cond
       ((not dbentry)
	;; Event is not yet in database, so add it.
	(org-caldav-debug-print 1
	 (format "Cal UID %s: New" (car cur)))
	(org-caldav-add-event (car cur) nil (cdr cur) nil
			      ;; It can come from another calendar.
			      (if (gethash (car cur) (org-caldav--entries))
				  'back-in-cal
				'new-in-cal)))
       ((eq (org-caldav-event-status dbentry) 'ignored)
	(org-caldav-debug-print 1 (format "Cal UID %s: Ignored." (car cur))))
       ((eq (org-caldav-event-status dbentry) 'gone)
	(org-caldav-debug-print 1 (format "Cal UID %s: Back again" (car cur)))
	(org-caldav-event-set-etag dbentry (cdr cur))
	(org-caldav-event-set-status
	 dbentry
	 (if (org-caldav--entry-gone-p (car cur)) 'new-in-cal 'back-in-cal)))
       ((or (eq (org-caldav-event-status dbentry) 'changed-in-org)
	    (eq (org-caldav-event-status dbentry) 'deleted-in-org))
	(let* ((marker (org-id-find (car cur) t))
	       (title (when marker (org-entry-get marker "ITEM"))))
	  (org-caldav-debug-print 1
	   (format "Cal UID %s (%s): Ignoring cal change (Org status: %s)."
		   (car cur) (or title "?")
		   (org-caldav-event-status dbentry)))))
       ((null (org-caldav-event-etag dbentry))
	(let* ((marker (org-id-find (car cur) t))
	       (title (when marker (org-entry-get marker "ITEM"))))
	  (org-caldav-debug-print 1
	   (format "Cal UID %s (%s): No stored etag, will re-push from Org."
		   (car cur) (or title "?"))))
	(org-caldav-event-set-status dbentry 'changed-in-org))
       ((not (string= (cdr cur) (org-caldav-event-etag dbentry)))
	;; Event's etag changed.
	(org-caldav-event-set-etag dbentry (cdr cur))
	(if (org-caldav--entry-gone-p (car cur))
	    (progn
	      (org-caldav-debug-print 1
	       (format "Cal UID %s: Changed, but deleted in Org" (car cur)))
	      (org-caldav-event-set-status dbentry 'deleted-in-org))
	  (org-caldav-debug-print 1
	   (format "Cal UID %s: Changed" (car cur)))
	  (org-caldav-event-set-status dbentry 'changed-in-cal)))
       ((null (org-caldav-event-status dbentry))
	;; Event was deleted in Org
	(org-caldav-debug-print 1
	 (format "Cal UID %s: Deleted in Org" (car cur)))
	(org-caldav-event-set-status dbentry 'deleted-in-org))
       ((eq (org-caldav-event-status dbentry) 'in-org)
	(org-caldav-debug-print 1
	 (format "Cal UID %s: Synced" (car cur)))
	(org-caldav-event-set-status dbentry 'synced))
       ((eq (org-caldav-event-status dbentry) 'changed-in-org)
	;; Do nothing
	)
       ((eq (org-caldav-event-status dbentry) 'synced)
	;; Imported event already marked synced — update etag.
	(org-caldav-event-set-etag dbentry (cdr cur)))
       (t
	(error "Unknown status; this is probably a bug."))))
    ;; Mark events deleted in cal.
    (dolist (cur org-caldav-event-list)
      (when (and (not (gethash (car cur) listed))
		 (pcase (org-caldav-event-status cur)
		   ('in-org t)
		   ;; Others are not in Org, or were left out of the export.
		   ((or 'synced 'nil) (org-caldav--imported-p (car cur)))))
	(org-caldav-debug-print 1
	 (format "Cal UID %s: Deleted in Cal" (car cur)))
	(org-caldav-event-set-status cur 'deleted-in-cal)))))

(defun org-caldav--entry-md5 ()
  "Return the MD5 of the Org entry at point, without its children."
  (md5 (buffer-substring-no-properties
	(org-entry-beginning-position)
	(org-entry-end-position))))

(defun org-caldav-generate-md5-for-org-entry (uid)
  "Find Org entry with UID and calculate its MD5."
  (let ((marker (org-id-find uid t)))
    (when (null marker)
      (error "Could not find UID %s." uid))
    (with-current-buffer (marker-buffer marker)
      (goto-char (marker-position marker))
      (org-caldav--entry-md5))))

(defun org-caldav-var-for-key (key)
  "Return associated global org-caldav variable for key KEY."
  (cl-case key
    (:url 'org-caldav-url)
    (:calendar-id 'org-caldav-calendar-id)
    (:files 'org-caldav-files)
    (:select-tags 'org-caldav-select-tags)
    (:exclude-tags 'org-caldav-exclude-tags)
    (:inbox 'org-caldav-inbox)
    (:skip-conditions 'org-caldav-skip-conditions)
    (:sync-direction 'org-caldav-sync-direction)
    (t (intern
	(concat "org-"
		(substring (symbol-name key) 1))))))

(defsubst org-caldav-sync-do-cal->org ()
  "True if we have to sync from calendar to org."
  (member org-caldav-sync-direction '(twoway cal->org)))

(defsubst org-caldav-sync-do-org->cal ()
  "True if we have to sync from org to calendar."
  (member org-caldav-sync-direction '(twoway org->cal)))

(defun org-caldav-get-org-files-for-sync ()
  "Return list of all org files for syncing.
This adds the inbox if necessary."
  (let ((inbox (org-caldav-inbox-file org-caldav-inbox)))
    (append org-caldav-files
	    (when (and inbox
		       (org-caldav-sync-do-org->cal)
		       (not (member inbox org-caldav-files)))
	      (list inbox)))))

(defun org-caldav-sync-calendar (&optional calendar resume)
  "Sync one calendar, optionally provided through plist CALENDAR.
The format of CALENDAR is described in `org-caldav-calendars'.
If CALENDAR is not provided, the default values will be used.
If RESUME is non-nil, try to resume."
  (setq org-caldav-empty-calendar nil)
  (setq org-caldav-previous-calendar calendar)
  (let ((org-caldav--unanswered (list nil)))
    (org-caldav--call-with-calendar
     calendar
     (lambda ()
       (when (org-caldav-sync-do-org->cal)
	 (org-caldav--check-org-files))
       ;; Check if we need to do OAuth2
       (when (org-caldav-use-oauth2)
	 ;; We need to do oauth2. Check if it is available.
	 (org-caldav-check-oauth2 org-caldav-url)
	 ;; Retrieve token
	 (org-caldav-retrieve-oauth2-token org-caldav-url org-caldav-calendar-id))
       (unless org-caldav--connection-verified
	 (let ((numretry 0)
	       success)
	   (while (null success)
	     (condition-case err
		 (progn
		   (org-caldav-check-connection)
		   (setq success t)
		   (setq org-caldav--connection-verified t))
	       (error
		(if (= numretry (1- org-caldav-retry-attempts))
		    (org-caldav-check-connection)
		  (org-caldav-debug-print
		   1 "Got error while checking connection (will try again):" err)
		  (cl-incf numretry)))))))
       (org-caldav--sync-events resume)
       (org-caldav-save-sync-state)
       (setq org-caldav-event-list nil)
       (when (and (org-caldav-sync-do-org->cal)
		  (buffer-live-p org-caldav-ics-buffer))
	 (let ((icsfile (buffer-file-name org-caldav-ics-buffer)))
	   (with-current-buffer org-caldav-ics-buffer
	     (set-buffer-modified-p nil)
	     (kill-buffer))
	   (when icsfile (delete-file icsfile))))))))

(defun org-caldav--call-with-calendar (calendar function)
  "Call FUNCTION with the settings of CALENDAR in effect.
CALENDAR is a plist as described in `org-caldav-calendars', or nil."
  ;; What CALENDAR leaves out is global, also while another one is in effect.
  (cl-progv (mapcar #'car org-caldav--global-settings)
      (mapcar #'cdr org-caldav--global-settings)
    (let (variables values)
      (while calendar
	(push (org-caldav-var-for-key (pop calendar)) variables)
	(push (pop calendar) values))
      (let ((org-caldav--global-settings
	     (mapcar (lambda (variable)
		       (cons variable (and (boundp variable) (symbol-value variable))))
		     variables)))
	(cl-progv variables values
	  (funcall function))))))

(defun org-caldav--check-org-files ()
  "Offer to create the Org files to sync that do not exist."
  (dolist (filename (org-caldav-get-org-files-for-sync))
    (when (not (file-exists-p filename))
      (if (yes-or-no-p (format "File %s does not exist, create it?" filename))
	  (write-region "" nil filename)
	(user-error "File %s does not exist" filename)))))

(defun org-caldav--missing-files ()
  "Return the files of the previous sync that are not synced anymore."
  (cl-set-difference org-caldav-previous-files org-caldav-files
		     :test #'string=))

(defun org-caldav--sync-events (resume)
  "Find what changed since the last sync, and apply it on both sides.
If RESUME is non-nil, only apply what the aborted sync found.  The
caller saves the sync state."
  (setq org-caldav--entries nil
	org-caldav--gone-events nil
	org-caldav--changed-buffers nil)
  (unless resume
    (setq org-caldav-event-list nil
	  org-caldav-previous-files nil
	  org-caldav-previous-zone nil)
    (org-caldav-load-sync-state)
    ;; Check if org files were removed.
    (let ((missing (org-caldav--missing-files)))
      (when (and missing
		 (not (yes-or-no-p
		       (format "WARNING: Previously synced file(s) are missing: %s. \
Are you sure you want to sync? "
			       (mapconcat #'identity missing ",")))))
	(user-error "Sync aborted")))
    ;; Remove status in event list
    (dolist (cur org-caldav-event-list)
      (unless (memq (org-caldav-event-status cur) '(ignored gone))
	(org-caldav-event-set-status cur nil)))
    ;; Push local REPLY changes before the Org->Cal pipeline
    ;; runs, so the MD5 update prevents a spurious full export.
    (org-caldav-push-reply-changes)
    ;; Update events for the org->cal direction
    (when (org-caldav-sync-do-org->cal)
      ;; Export Org to icalendar format
      (setq org-caldav-ics-buffer (org-caldav-generate-ics))
      (org-caldav-update-eventdb-from-org org-caldav-ics-buffer))
    ;; Update events for the cal->org direction
    (when (org-caldav-sync-do-cal->org)
      (org-caldav-update-eventdb-from-cal)))
  ;; When resuming, the ICS buffer from the aborted sync may have
  ;; been killed.  Regenerate it so the org->cal phase below can
  ;; push pending events and the cleanup at the end can delete the
  ;; temporary file.
  (when (and resume
	     (org-caldav-sync-do-org->cal)
	     (not (buffer-live-p org-caldav-ics-buffer)))
    (setq org-caldav-ics-buffer (org-caldav-generate-ics)))
  (org-caldav--check-deletions resume)
  (when (org-caldav-sync-do-org->cal)
    (org-caldav-update-events-in-cal
     (and (buffer-live-p org-caldav-ics-buffer) org-caldav-ics-buffer)))
  (when (org-caldav-sync-do-cal->org)
    (org-caldav--update-timestamps)
    (org-caldav-update-events-in-org)))

(defun org-caldav--org-files ()
  "Return the Org files a sync reads or changes."
  (delete-dups
   (delq nil (append org-caldav-files
		     (list (org-caldav-inbox-file org-caldav-inbox))))))

(defun org-caldav--org-buffer (file)
  "Return the buffer that visits the Org FILE, after visiting it if needed."
  (or (org-find-base-buffer-visiting file)
      (find-file-noselect file)))

(defun org-caldav--id-in-files-p (uid)
  "Return non-nil if the text of a synced Org file has the ID UID.
This also finds an ID that Org does not, for example in a property
drawer that is not right below its heading."
  (let ((case-fold-search t)
	(regexp (format "^[ \t]*:ID:[ \t]+%s[ \t]*$" (regexp-quote uid))))
    (cl-some (lambda (file)
	       (when (file-exists-p file)
		 (with-current-buffer (org-caldav--org-buffer file)
		   (org-with-wide-buffer
		    (goto-char (point-min))
		    (re-search-forward regexp nil t)))))
	     (org-caldav--org-files))))

(defun org-caldav--entry-gone-p (uid)
  "Return non-nil if the event UID has no entry in Org anymore.
An entry that is there but that Org does not find is not gone."
  (not (or (string-prefix-p "orgsexp-" uid) ; Never has an ID in Org.
	   (org-id-find uid)
	   (org-caldav--id-in-files-p uid))))

(defun org-caldav--entries ()
  "Return the value of `org-caldav--read-entries' for the current sync."
  (or org-caldav--entries
      (setq org-caldav--entries (org-caldav--read-entries))))

(defun org-caldav--read-entries ()
  "Read the entries with an ID in the synced Org files.
Return a hash table from ID to (MARKER IMPORTED REPLY).  MARKER is
nil in an entry that is not imported and has no REPLY property.

Also tell Org in which file each ID is.  Org would otherwise read all
of its files again to find an ID it does not know."
  (let ((entries (make-hash-table :test #'equal))
	(case-fold-search t))
    (unless (hash-table-p org-id-locations)
      (org-id-locations-load))
    (dolist (file (org-caldav--org-files))
      (when (file-exists-p file)
	(let ((location (abbreviate-file-name file)))
	  (with-current-buffer (org-caldav--org-buffer file)
	    (org-with-wide-buffer
	     (goto-char (point-min))
	     (while (re-search-forward org-outline-regexp-bol nil t)
	       (let* ((beg (match-beginning 0))
		      (drawer (org-caldav--skip-heading))
		      (id (org-caldav--drawer-value "ID" drawer)))
		 (when id
		   (let ((imported (org-caldav--drawer-value "ICAL_EVENT" drawer))
			 (reply (org-caldav--drawer-value "REPLY" drawer)))
		     (puthash id
			      (list (when (or imported reply) (copy-marker beg))
				    imported reply)
			      entries))
		   (unless (equal (gethash id org-id-locations) location)
		     (puthash id location org-id-locations))))))))))
    entries))

(defun org-caldav--skip-heading ()
  "Move from a heading to the text below it.
Skip the planning line and the property drawer.  Return the position
of the drawer, or nil if there is none."
  (forward-line)
  (when (looking-at-p org-planning-line-re)
    (forward-line))
  (when (looking-at org-property-drawer-re)
    (prog1 (point)
      (goto-char (match-end 0))
      (forward-line))))

(defun org-caldav--drawer-value (property drawer)
  "Return the value of PROPERTY in the drawer between DRAWER and point.
Return nil if DRAWER is nil or does not have the property."
  (when drawer
    (let ((end (point)))
      (save-excursion
	(goto-char drawer)
	(when (re-search-forward
	       (format "^[ \t]*:%s:[ \t]+\\(.*?\\)[ \t]*$" property) end t)
	  (let ((value (match-string-no-properties 1)))
	    (unless (member value '("" "nil"))
	      value)))))))

(defun org-caldav--call-in-context (function)
  "Call FUNCTION, which reads and changes the synced Org files.
Its messages go to the debug buffer."
  ;; `org-map-entries' obeys the global skip function, which would
  ;; hide entries from the sync.
  (let ((org-agenda-skip-function-global nil))
    (cl-letf (((symbol-function 'message)
	       (lambda (fmt &rest args)
		 (when (and fmt (not inhibit-message))
		   (org-caldav-debug-print 1 (apply #'format-message fmt args)))))
	      ;; `org-caldav--read-entries' already told Org about the
	      ;; IDs in the synced files.  For an ID in none of them, Org
	      ;; would read every agenda file.
	      ((symbol-function 'org-id-update-id-locations) #'ignore))
      (funcall function))))

;;;###autoload
(defun org-caldav-sync ()
  "Sync Org with calendar.
See `org-caldav-background' for a sync that leaves Emacs usable."
  (interactive)
  (org-caldav--sync (called-interactively-p 'any)))

;;;###autoload
(defun org-caldav-sync-allow-deletions ()
  "Sync Org with calendar once without the limit on deletions.
See `org-caldav-max-deletions'."
  (interactive)
  (org-caldav--sync t '((org-caldav--allow-deletions t))))

(defun org-caldav--sync (interactive &optional bindings)
  "Sync in the background or in the foreground.
INTERACTIVE and BINDINGS are as for `org-caldav-background-sync'."
  ;; A sync aborted in the foreground can only be resumed there.
  (if (and org-caldav-background
	   (not org-caldav-event-list)
	   (not (org-caldav-use-oauth2)))
      (org-caldav-background-sync interactive bindings)
    (cl-progv (mapcar #'car bindings) (mapcar #'cadr bindings)
      (org-caldav--sync-in-foreground))))

(defun org-caldav--sync-in-foreground ()
  "Sync Org with calendar, and wait until it is done."
  (let ((org-caldav--sync-start-time (float-time)))
    (org-caldav-debug-print 1 "========== Started sync.")
    (org-caldav--call-in-context
     (lambda ()
       (if (and org-caldav-event-list
		(not (eq org-caldav-resume-aborted 'never))
		(or (eq org-caldav-resume-aborted 'always)
		    (and (eq org-caldav-resume-aborted 'ask)
			 (y-or-n-p "Last sync seems to have been aborted. \
Should I try to resume? "))))
	   (org-caldav-sync-calendar org-caldav-previous-calendar t)
	 (setq org-caldav-sync-result nil)
	 (if (null org-caldav-calendars)
	     (org-caldav-sync-calendar)
	   (dolist (calendar org-caldav-calendars)
	     (org-caldav-debug-print 1 "Syncing first calendar entry:" calendar)
	     (org-caldav-sync-calendar calendar)))))))
  (when org-caldav-show-sync-results
    (org-caldav-display-sync-results))
  ;; Clean up dead url.el connection buffers.
  (dolist (buf (buffer-list))
    (when (and (string-match "\\` \\*http " (buffer-name buf))
	       (not (get-buffer-process buf)))
      (kill-buffer buf)))
  (message "%s" (org-caldav-sync-summary)))

(defun org-caldav-sync-summary ()
  "Return a one-line summary of the last sync."
  (if (null org-caldav-sync-result)
      "org-caldav sync: no changes."
    (let ((cal->org 0) (org->cal 0) (reply 0) (timestamps 0)
	  (deleted 0) (deactivated 0) (kept 0) (errors 0))
      (dolist (entry org-caldav-sync-result)
	(let ((action (nth 3 entry)))
	  (cond
	   ((eq action 'cal->org)
	    (if (eq (nth 2 entry) 'new-timestamps)
		(cl-incf timestamps)
	      (cl-incf cal->org)))
	   ((eq action 'org->cal)
	    (if (eq (nth 2 entry) 'reply-pushed)
		(cl-incf reply)
	      (cl-incf org->cal)))
	   ((memq action '(removed-from-org removed-from-cal))
	    (cl-incf deleted))
	   ((eq action 'deactivated)
	    (cl-incf deactivated))
	   ((eq action 'kept-in-org)
	    (cl-incf kept))
	   ((string-prefix-p "error" (symbol-name action))
	    (cl-incf errors))
	   (t nil))))
      (let ((parts nil))
	(when (> cal->org 0)
	  (push (format "%d imported" cal->org) parts))
	(when (> timestamps 0)
	  (push (format "%d with new timestamps" timestamps) parts))
	(when (> org->cal 0)
	  (push (format "%d exported" org->cal) parts))
	(when (> reply 0)
	  (push (format "%d replied" reply) parts))
	(when (> deleted 0)
	  (push (format "%d deleted" deleted) parts))
	(when (> deactivated 0)
	  (push (format "%d made inactive" deactivated) parts))
	(when (> kept 0)
	  (push (format "%d not deleted" kept) parts))
	(when (> errors 0)
	  (push (format "%d errors" errors) parts))
	(concat "org-caldav sync: "
		(if parts
		    (mapconcat #'identity (nreverse parts) ", ")
		  "no changes")
		".")))))

(defun org-caldav-update-events-in-cal (icsbuf)
  "Update events in calendar.
ICSBUF is the buffer containing the exported iCalendar file."
  (org-caldav-debug-print 1 "=== Updating events in calendar")
  (when icsbuf
   (with-current-buffer icsbuf
    (widen)
    (goto-char (point-min))
    (let ((events (append (org-caldav-filter-events 'new-in-org)
			  (org-caldav-filter-events 'changed-in-org)))
	  (counter 0)
	  (url-show-status nil)
	  event-etag uid)
      ;; Put the events via CalDAV.
      (dolist (cur events)
        (setq counter (1+ counter))
        (cond
         ((let ((marker (org-id-find (car cur) t)))
            (when marker
              (prog1 (org-entry-get marker "ICAL_EVENT")
                (when (markerp marker) (set-marker marker nil)))))
          ;; Event was imported from calendar — don't re-export.
          (org-caldav-debug-print 1
           (format "Event UID %s: Imported event, skipping Org --> Cal" (car cur)))
          (org-caldav-event-set-status cur 'synced))
         ((eq (org-caldav-event-etag cur) 'put)
          (org-caldav-debug-print 1
           (format "Event UID %s: Was already put previously." (car cur))))
         (t
          (org-caldav-debug-print 1
           (format "Event UID %s: Org --> Cal" (car cur)))
          (unless event-etag
            (setq event-etag (org-caldav-get-event-etag-list)))
          (widen)
          (goto-char (point-min))
          (while (and (setq uid (org-caldav-get-uid))
                      (not (string-match (car cur) uid))))
          (unless (string-match (car cur) uid)
            (error "Could not find UID %s" (car cur)))
          (org-caldav-narrow-event-under-point)
          (org-caldav-convert-buffer-to-crlf)
          (org-caldav-cleanup-ics-description)
          (org-caldav-maybe-fix-timezone)
          (org-caldav-set-sequence-number cur event-etag)
          (org-caldav-fix-todo-priority)
          (org-caldav-fix-todo-status-percent-state)
          (org-caldav-fix-categories)
          (org-caldav-fix-todo-dtstart)
          (org-caldav-fix-todo-remove-until)
          (message "Putting event %d of %d Org --> Cal: %s"
                   counter (length events)
                   (org-caldav-get-heading-from-uid (car cur)))
          (if (org-caldav-put-event icsbuf)
              (org-caldav-event-set-etag cur 'put)
            (org-caldav-debug-print 1
             (format "Event UID %s: Error while doing Org --> Cal" (car cur)))
            (org-caldav-event-set-status cur 'error)
            (push (list org-caldav-calendar-id (car cur)
                        'error 'error:org->cal)
                  org-caldav-sync-result)))))
      ;; Get Etags
      (when (cl-some (lambda (e) (eq (org-caldav-event-etag e) 'put)) events)
	(setq event-etag (org-caldav-get-event-etag-list)))
      (dolist (cur events)
	(let ((etag (assoc (car cur) event-etag)))
	  (when (and (not (memq (org-caldav-event-status cur) '(error synced)))
		     etag)
	    (org-caldav-event-set-etag cur (cdr etag))
	    (push (list org-caldav-calendar-id (car cur)
			(org-caldav-event-status cur) 'org->cal)
		  org-caldav-sync-result)))))))
    ;; Remove events that were deleted in org
    (unless (eq org-caldav-delete-calendar-entries 'never)
      (let ((events (org-caldav-filter-events 'deleted-in-org))
	    (url-show-status nil)
	    (counter 0))
	(dolist (cur events)
	  (setq counter (1+ counter))
	  (when (or (eq org-caldav-delete-calendar-entries 'always)
		    (y-or-n-p (format "Delete event '%s' from external calendar?"
				       (org-caldav-get-calendar-summary-from-uid
					(car cur)))))
	    (let ((summary (org-caldav-get-calendar-summary-from-uid (car cur))))
	      (message "Deleting event %d of %d from calendar: %s"
		       counter (length events)
		       (if (string-empty-p summary)
			   (org-caldav-get-heading-from-uid (car cur))
			 summary)))
	    (org-caldav-delete-event (car cur))
	    (push (list org-caldav-calendar-id (car cur)
			'deleted-in-org 'removed-from-cal)
		  org-caldav-sync-result)
	    (setq org-caldav-event-list
		  (delete cur org-caldav-event-list))))))
    ;; Remove events that could not be put
    (dolist (cur (org-caldav-filter-events 'error))
      (setq org-caldav-event-list
	    (delete cur org-caldav-event-list))))

(defun org-caldav-set-sequence-number (event event-etag)
  "Set sequence number in ics and in eventdb for EVENT.
EVENT-ETAG is the current list of events and etags on the server.
The ics must be in the current buffer."
  (save-excursion
    (let ((seq (org-caldav-event-sequence event))
	  retrieve)
      (unless (or seq
		  (not (assoc (car event) event-etag)))
	;; We don't have a sequence yet, but event is already in the
	;; calendar, hence we have to get the current number first.
	(setq retrieve (org-caldav-get-event (car event)))
	(when (null retrieve)
	  ;; Retrieving the event failed... so let's just use '1' and
	  ;; hope it works.
	  (org-caldav-debug-print 1 (format "UID %s: Failed to retrieve item from server." (car event)))
	  (org-caldav-debug-print 1 (format "UID %s: Use sequence number 1 and hope for the best." (car event)))
	  (setq seq 0)) ;; incremented below
	(unless seq
	  (with-current-buffer (org-caldav-get-event (car event))
	    (goto-char (point-min))
	    (if (re-search-forward "^SEQUENCE:\\s-*\\([0-9]+\\)" nil t)
		(progn
		  (setq seq (string-to-number (match-string 1)))
		  (org-caldav-debug-print 1 (format "UID %s: Got sequence number %d" (car event) seq)))
	      (org-caldav-debug-print 1 (format "UID %s: Event does not have sequence number, start with 1." (car event)))
	      (setq seq 0))))) ;; incremented below
      (when seq
        (setq seq (1+ seq))
        (goto-char (point-min))
        (if (re-search-forward "^SEQUENCE:" nil t)
            (delete-region (line-beginning-position) (+ 1 (line-end-position)))
	  (goto-char (point-min))
	  (re-search-forward "^SUMMARY:")
	  (forward-line))
        (beginning-of-line)
        (insert "SEQUENCE:" (number-to-string seq) "\n")
        (org-caldav-event-set-sequence event seq)))))

(defun org-caldav-cleanup-ics-description ()
  "Cleanup description for event in current buffer.
This removes an initial timestamp or range if it wasn't removed
by ox-icalendar."
  (save-excursion
    (goto-char (point-min))
    (when (re-search-forward
           ;; Can't use org-tsr-regexp because -- is converted to
           ;; unicode emdash –
           (concat "^DESCRIPTION:\\(\\s-*"
                   org-ts-regexp
                   "\\(–"
                   org-ts-regexp
                   "\\)?\\(\\\\n\\\\n\\)?\\)")
            nil t)
      (replace-match "" nil nil nil 1))))

(defun org-caldav-maybe-fix-timezone ()
  "Fix the timezone if it is all uppercase.
This is a bug in older Org versions."
  (when org-icalendar-timezone
    (save-excursion
      (goto-char (point-min))
      (while (search-forward (upcase org-icalendar-timezone) nil t)
        (replace-match org-icalendar-timezone t)))))

(defun org-caldav-fix-todo-priority ()
  "icalendar exports default priority with ical export.  We want
  a priority of 0 if is not set."
  (save-excursion
    (goto-char (point-min))
    (when (search-forward "BEGIN:VTODO" nil t)
      (search-forward "PRIORITY:")
      (unless (eq (thing-at-point 'number) 0)
        ;; NOTE: Deletion up to eol-1 assumes the line ends with ^M
        (delete-region (point) (- (line-end-position) 1))
        (insert (number-to-string
                  (save-excursion
                    (goto-char (point-min))
                    (org-id-goto (org-caldav-get-uid))
                    (org-narrow-to-subtree)
                    (let ((nprio (if (re-search-forward org-priority-regexp nil t)
                                     (let* ((prio (org-entry-get nil "PRIORITY"))
                                            (r 0))
                                       (dolist (pri org-caldav-todo-priority r)
                                         (when (string= (car (cdr pri)) prio)
                                           (setq r (car pri))))
                                       r)
                                   0)))
                      (widen)
                      nprio))))))))

(defun org-caldav-fix-todo-status-percent-state ()
  "icalendar exports only sets the STATUS but not the
PERCENT-COMPLETE.  This works great if you have only TODO and
DONE, but I like to use other states like STARTED or NEXT to
indicate the process.  This fixes the ical values for that.

TODO: save percent-complete also as a property in org"
  (save-excursion
    (goto-char (point-min))
    (when (search-forward "BEGIN:VTODO" nil t)
      (if (search-forward "STATUS:" nil t)
        (delete-region (line-beginning-position) (+ 1 (line-end-position)))
        (progn (search-forward "END:VTODO")
          (beginning-of-line)))


      (let* ((state (save-excursion
                      (goto-char (point-min))
                      (org-id-goto (org-caldav-get-uid))
                      (substring-no-properties (org-get-todo-state))))
             (r nil)
             (percent (dolist (p org-caldav-todo-percent-states r)
                        (when (string= state (car (cdr p)))
                          (setq r (car p)))))
             (status (if r
                         (cond ((= percent 0) "NEEDS-ACTION")
                               ((= percent 100) "COMPLETED")
                               (t "IN-PROCESS"))
                       (error "Error setting percent state: '%s' not present in org-caldav-todo-percent-states" state)))
             (completed (save-excursion
                          (goto-char (point-min))
                          (org-id-goto (org-caldav-get-uid))
                          (org-element-property :closed (org-element-at-point)))))
        (insert "PERCENT-COMPLETE:" (number-to-string percent) "\n")
        (insert "STATUS:" status "\n")
        ;; if closed missing but in DONE state:
        (when (and (= percent 100) (not completed))
          (setq completed (save-excursion
                            (goto-char (point-min))
                            (org-id-goto (org-caldav-get-uid))
                            (org-add-planning-info 'closed (org-current-effective-time))
                            (org-element-property :closed (org-element-at-point)))))
        (when completed
          (insert (org-icalendar-convert-timestamp
                    completed "COMPLETED") "\n"))))))


(defun org-caldav-fix-categories ()
  "Nextcloud creates an empty category if this is set without any
  entry.  We fix this by removing the CATEGORIES entry."
  (save-excursion
    (goto-char (point-min))
    (when (and (search-forward "CATEGORIES:" nil t)
            (not (thing-at-point 'word)))
      (delete-region (line-beginning-position) (+ (line-end-position) 1)))))

(defun org-caldav-fix-todo-dtstart ()
  "ox-icalendar includes the actual time as DTSTART into the
vtodo.  For nextcloud this behaviour is undesired, because
dtstart is used for the beginning of the task, which is in the
SCHEDULED of the org entry.  Lets see if the org entry has a
scheduled time and remove dtstart if it doesn't.

If `org-caldav-todo-deadline-schedule-warning-days' is set, this will
also look if there is a deadline."
  (save-excursion
    (goto-char (point-min))
    (when (search-forward "BEGIN:VTODO" nil t)
      (when
        (search-forward "DTSTART" nil t)
        (unless
          (save-excursion
            (goto-char (point-min))
            (org-id-goto (org-caldav-get-uid))
            (if (and org-caldav-todo-deadline-schedule-warning-days
                     ;; has deadline warning days set too:
                     (string-match "-\\([0-9]+\\)\\([hdwmy]\\)\\(\\'\\|>\\| \\)"
                                   (or (org-entry-get nil "DEADLINE" nil) "")))
                (or (org-get-scheduled-time nil) (org-get-deadline-time nil))
              (org-get-scheduled-time nil)))
          (delete-region (line-beginning-position) (+ 1 (line-end-position))))))))

(defun org-caldav-fix-todo-remove-until ()
  "Remove RRULE UNTIL from VTODOs in ox-icalendar export.
ox-icalendar has confusing behavior around RRULE UNTIL in todos:
Todos with repeating SCHEDULED timestamp and non-repeating
DEADLINE timestamp treat the latter as RRULE UNTIL.  This makes
sense for users who set
`org-agenda-skip-scheduled-repeats-after-deadline' but that
option is not well known and nil by default.  A better and more
flexible approach (that applies to both Todos and non-Todos)
would be to use diary-style sexp timestamps for UNTIL and other
complex RRULEs, but this requires implementing sexp timestamps
during import, as well as upstream work to fix sexp timestamps on
export (ox-icalendar export of sexp timestamps appears broken as
of current writing 2024-08-26).  For now, we simply ignore UNTIL
during Cal->Org, and strip out UNTIL during Org->Cal, until we
figure out a better path forward -- ideally in collaboration with
upstream ox-icalendar."
  (save-excursion
    (goto-char (point-min))
    (when (search-forward "BEGIN:VTODO" nil t)
      (when (re-search-forward "^RRULE:\\(.*UNTIL=[^\^M\n]+\\)" nil t)
        (replace-match
         (save-match-data
           (string-join (cl-loop for x in (string-split (match-string 1) ";")
                                 unless (string-prefix-p "UNTIL=" x)
                                 collect x)
                        ";"))
         nil nil nil 1)))))

(defun org-caldav-inbox-file (inbox)
  "Return file name associated with INBOX.
For format of INBOX, see `org-caldav-inbox'."
  (cond ((stringp inbox)
	 inbox)
	((memq (car inbox) '(file file+headline file+olp file+olp+datetree))
	 (nth 1 inbox))
	((eq (car inbox) 'id)
	 (org-id-find-id-file (nth 1 inbox)))))

(defun org-caldav-inbox-point-and-level (inbox eventdata-alist)
  "Return position and level where to add new entries in INBOX.
For format of INBOX, see `org-caldav-inbox'.  The values are
returned as a cons (POINT . LEVEL)."
  (save-excursion
    (cond ((or (stringp inbox) (eq (car inbox) 'file))
	   (cons (point-max) 1))
	  ((eq (car inbox) 'file+headline)
           ;; FIXME: org-link-search-inhibit-query removed in Org 9.3,
           ;; so byte-compile gives unused lexical variable warning
	   (let ((org-link-search-inhibit-query t))
	     (org-link-search (concat "*" (nth 2 inbox)) nil t)
             (org-caldav--point-level-helper)))
          ((eq (car inbox) 'file+olp)
	   (goto-char (org-find-olp (cdr inbox)))
	   (org-caldav--point-level-helper))
          ((eq (car inbox) 'file+olp+datetree)
           (let ((outline-path (cdr (cdr inbox))))
             (when outline-path
               (goto-char (org-find-olp (cdr inbox))))
             (funcall
              (pcase org-caldav-datetree-treetype
	        (`week #'org-datetree-find-iso-week-create)
	        (`month #'org-caldav--datetree-find-month-create)
	        (`day #'org-datetree-find-date-create))
              (let ((start-d (alist-get 'start-d eventdata-alist)))
                (if start-d (org-caldav--convert-to-calendar start-d)
                  ;; Use current date for a VTODO without DTSTART
                  (calendar-current-date)))
              (when outline-path 'subtree-at-point))
             (org-caldav--point-level-helper)))
	  ((eq (car inbox) 'id)
	   (goto-char (cdr (org-id-find (nth 1 inbox))))
	   (org-caldav--point-level-helper)))))

(defun org-caldav--datetree-find-month-create (d keep-restriction)
  "Helper function for compatibility.
To be removed when emacs dependency reaches >=27.2."
  (if (fboundp 'org-datetree-find-month-create)
      (org-datetree-find-month-create d keep-restriction)
    (error "Need to update to Org 9.4 to use monthtree.")))

(defun org-caldav--point-level-helper ()
  "Helper function for `org-caldav-inbox-point-and-level'.
Go to the end of the current subtree, and return the point and
level to add a new child entry."
  (let ((level (1+ (org-current-level))))
    (org-end-of-subtree t t)
    (cons (point) level)))

(defun org-caldav--todo-percent-to-state (npercent)
  "Converts percentage to keyword in `org-caldav-todo-percent-states'."
  (let (tstate)
    (dolist (to org-caldav-todo-percent-states
                tstate)
      (when (>= npercent (car to))
        (setq tstate (car (cdr to)))))))

(defun org-caldav--atomically (function)
  "Call FUNCTION, and undo its changes in the synced Org files if it fails."
  (let* ((undo-outer-limit nil)
	 (undo-limit most-positive-fixnum)
	 (undo-strong-limit most-positive-fixnum)
	 (changes (mapcan (lambda (file)
			    (prepare-change-group (org-caldav--org-buffer file)))
			  (seq-filter #'file-exists-p (org-caldav--org-files))))
	 success)
    (unwind-protect
	(progn
	  (activate-change-group changes)
	  (prog1 (funcall function)
	    (setq success t)))
      (if success
	  (accept-change-group changes)
	(cancel-change-group changes)))))

(defun org-caldav--import-failed (event err)
  "Note that EVENT could not be changed in Org because of the error ERR.
The next sync tries again."
  (org-caldav-debug-print
   1 (format "Event UID %s: Error while doing Cal --> Org: %s"
	     (car event) (error-message-string err)))
  (push (list org-caldav-calendar-id (car event)
	      (org-caldav-event-status event) 'error:cal->org)
	org-caldav-sync-result)
  (pcase (org-caldav-event-status event)
    ;; The sync state leaves these out.
    ('new-in-cal (org-caldav-event-set-status event 'error))
    ('back-in-cal (org-caldav-event-set-status event 'gone))
    (_
     ;; Differs from the etag in the calendar, as before the sync.
     (org-caldav-event-set-etag event "")
     (org-caldav-event-set-status event 'synced))))

(defun org-caldav--update-event-in-org (cur counter total)
  "Update the event CUR in Org, which is number COUNTER of TOTAL."
  (let ((uid (car cur))
	eventdata-alist event-exceptions event-exdates buf timesync is-todo
	timestamps written)
    (catch 'next
      (let ((event-buf (org-caldav-get-event uid)))
	(unless event-buf
	  ;; Event was deleted from server — skip it.
	  (message "Event UID %s no longer exists on server, skipping." uid)
	  (org-caldav-event-set-status
	   cur (if (eq (org-caldav-event-status cur) 'back-in-cal)
		   'gone
		 'deleted-in-cal))
	  (push (list org-caldav-calendar-id uid 'deleted-in-cal 'removed-from-cal)
		org-caldav-sync-result)
	  (throw 'next nil))
	(with-current-buffer event-buf
	  ;; Get sequence number
	  (goto-char (point-min))
          (setq is-todo (when (save-excursion (re-search-forward
                                               "^BEGIN:VTODO$" nil t))
                          t))
	  (when (and is-todo (not org-caldav-sync-todo))
	    (message "Skipping TODO entry.")
	    (org-caldav-event-set-status cur 'ignored)
	    (throw 'next nil))
          (save-excursion
	    (when (re-search-forward "^SEQUENCE:\\s-*\\([0-9]+\\)" nil t)
	      (org-caldav-event-set-sequence
	       cur (string-to-number (match-string 1)))))
	  (let ((parsed (org-caldav-convert-event-or-todo--from-buffer is-todo)))
	    (setq eventdata-alist (plist-get parsed :master))
	    (setq event-exceptions (plist-get parsed :exceptions))
	    (setq event-exdates (plist-get parsed :exdates)))))
      (setq timestamps
	    (lambda (&optional own)
	      (unless is-todo
		(setq written (org-caldav--event-timestamps
			       eventdata-alist event-exceptions event-exdates own)))))
      (message "Getting event %d of %d Cal --> Org: %s"
	       counter total
	       (or (alist-get 'summary eventdata-alist) uid))
      (cond
       ((eq (org-caldav-event-status cur) 'new-in-cal)
	;; This is a new event.
	(with-current-buffer (find-file-noselect
			      (org-caldav-inbox-file org-caldav-inbox))
	  (let* ((base-uid (org-caldav--subseries-base-uid uid))
		 (parent-marker (when base-uid
				  (org-id-find base-uid t)))
		 (full-alist (append eventdata-alist
				     `((timestamps . ,(funcall timestamps))))))
	    (if (and parent-marker
		     (eq (marker-buffer parent-marker)
			 (current-buffer)))
		;; Sub-series with parent in same file:
		;; insert as child of parent heading.
		(progn
		  (org-caldav-debug-print
		   1 (format "Event UID %s: New sub-series --> child of %s."
			     uid base-uid))
		  (goto-char (marker-position parent-marker))
		  (let ((level (org-current-level)))
		    (org-end-of-subtree t t)
		    (unless (bolp) (insert "\n"))
		    (org-caldav-insert-org-event-or-todo
		     (append full-alist
			     `((uid . ,uid)
			       (level . ,(1+ level)))))))
	      ;; Normal insertion into inbox.
	      (let ((point-and-level (org-caldav-inbox-point-and-level
				      org-caldav-inbox eventdata-alist)))
		(org-caldav-debug-print
		 1 (format "Event UID %s: New in Cal --> Org inbox." uid))
		(goto-char (car point-and-level))
		(org-caldav-insert-org-event-or-todo
		 (append full-alist
			 `((uid . ,uid)
			   (level . ,(cdr point-and-level))))))))
	  (push (list org-caldav-calendar-id uid
		      (org-caldav-event-status cur) 'cal->org)
		org-caldav-sync-result)
	  (setq buf (current-buffer))
	  ;; Store imported reply in sync state.
	  (let ((att (cdr (assq 'attendee-data eventdata-alist))))
	    (when att
	      (org-caldav-event-set-reply
	       cur (org-caldav--partstat-to-reply
		    (plist-get att :my-partstat)))))
          ))
       ((string-match "^orgsexp-" uid)
	;; This was generated by a org-sexp, we cannot sync it this way.
	(org-caldav-debug-print
	 1 (format "Event UID %s: Changed in Cal, but this is a sexp entry \
which can only be synced to calendar. Ignoring." uid))
	(org-caldav-event-set-status cur 'synced)
	(push (list org-caldav-calendar-id uid
		    (org-caldav-event-status cur) 'error:changed-orgsexp)
	      org-caldav-sync-result)
	(throw 'next nil))
       (t
	;; This is a changed event.
	(org-caldav-debug-print
	 1 (format "Event UID %s: Changed in Cal --> Org" uid))
	(let-alist (append eventdata-alist
                           `((marker . ,(org-id-find (car cur) t))))
	  (when (null .marker)
	    (error "Could not find UID %s." (car cur)))
	  (when (or is-todo (eq org-caldav-sync-changes-to-org 'title-only))
	    (unless (org-caldav--canceled-timestamp (funcall timestamps))
	      (org-caldav--set-active cur .marker t))
	    (setq written nil))
	  (with-current-buffer (marker-buffer .marker)
	    (goto-char (marker-position .marker))
	    (when org-caldav-backup-file
	      (org-caldav-backup-item))
	    ;; See what we should sync.
	    (when (or (eq org-caldav-sync-changes-to-org 'title-only)
		      (eq org-caldav-sync-changes-to-org 'title-and-timestamp))
	      ;; Sync title
	      (org-caldav-change-heading .summary)
              ;; Sync categories
              (save-excursion
                (org-back-to-heading)
                (org-caldav--org-set-tags-to .categories))
              ;; Sync location
	      (org-caldav-change-location .location)
              (when is-todo
                ;; Sync priority
                (let* ((nprio (string-to-number (or .priority "0")))
                       (r nil)
                       (vprio (dolist (p org-caldav-todo-priority r)
                                (when (>= nprio (car p))
                                  (setq r (car (cdr p)))))))
                  (when vprio
                    (org-priority (string-to-char vprio))))
                ;; Sync todo status
                (org-todo (org-caldav--todo-percent-to-state
                           (string-to-number .percent-complete)))))
	    (when (or (eq org-caldav-sync-changes-to-org 'timestamp-only)
		      (eq org-caldav-sync-changes-to-org 'title-and-timestamp))
              (if (not is-todo)
                  ;; Sync timestamp; also sets timesync to 'orgsexp
                  ;; if unable to sync due to s-expression
                  (progn
                    (save-restriction
		      (org-narrow-to-subtree)
		      (goto-char (point-min))
		      (setq timesync
			    (if (search-forward "<%%(" nil t)
				'orgsexp
			      (let ((own (not (org-entry-get nil "ICAL_EVENT"))))
				(org-caldav--replace-timestamps
				 .marker (funcall timestamps own)
				 (org-with-point-at .marker
				   (org-caldav--inactive-timestamps cur))
				 (org-caldav--inactive
				  (org-caldav-create-time-range
				   .start-d .start-t .end-d .end-t nil))
				 own))
			      t)))
                    (widen))
                ;; Sync scheduled
                (when .start-d
                  (org--deadline-or-schedule
                   nil 'scheduled (org-caldav-convert-to-org-time
                                   .start-d .start-t)))
                ;; Sync deadline
                (when .due-d
                  (org--deadline-or-schedule
                   nil 'deadline (org-caldav-convert-to-org-time
                                  .due-d .due-t)))
                ;; Sync completion time
                (when .completed-d (org-add-planning-info
                                    'closed (org-caldav-convert-to-org-time
                                             .completed-d .completed-t)))))
	    (when (eq org-caldav-sync-changes-to-org 'all)
	      ;; Sync everything, so first remove the old one.
	      (let ((level (org-current-level)))
		(delete-region (org-entry-beginning-position)
			       (org-entry-end-position))
		(org-caldav-insert-org-event-or-todo
		 (append eventdata-alist `((uid . ,uid)
                                           (level . ,level)
                                           (timestamps . ,(funcall timestamps)))))))
	    (setq buf (current-buffer))
	    (push (list org-caldav-calendar-id uid
			(org-caldav-event-status cur)
			(if (eq timesync 'orgsexp)
			    'error:changed-orgsexp 'cal->org))
		  org-caldav-sync-result)
            ))))
      ;; Update the event database.
      (when written
	(org-caldav-event-set-inactive cur (org-caldav--canceled-timestamp written)))
      (org-caldav-event-set-status cur 'synced)
      ;; Store imported reply in sync state and update org heading.
      (let ((att (cdr (assq 'attendee-data eventdata-alist))))
	(when att
	  (let ((server-reply (org-caldav--partstat-to-reply
			       (plist-get att :my-partstat))))
	    (org-caldav-event-set-reply cur server-reply)
	    ;; Keep the org REPLY property in sync with the server so
	    ;; that push-reply-changes won't push a stale acceptance
	    ;; when the organizer has updated the event.
	    (when server-reply
	      (let ((marker (org-id-find uid t)))
		(when marker
		  (let ((org-reply (org-entry-get marker "REPLY")))
		    (when (and org-reply
			       (not (string= org-reply server-reply)))
		      (org-caldav-debug-print
		       1 (format "UID %s: Updating org REPLY '%s' -> '%s' to match server."
				 uid org-reply server-reply))
		      (org-entry-put marker "REPLY" server-reply)))))))))
      (with-current-buffer buf
	(org-caldav-event-set-md5
	 cur (md5 (buffer-substring-no-properties
		   (org-entry-beginning-position)
		   (org-entry-end-position))))))))

(defun org-caldav--find-entry (uid)
  "Return a new marker at the Org entry of the event UID, or nil."
  (let ((marker (car (gethash uid (org-caldav--entries)))))
    ;; The sync can have deleted the entry, or added another one here.
    (if (and marker (equal uid (org-entry-get marker "ID")))
	(copy-marker marker)
      (org-id-find uid t))))

(defun org-caldav--other-children-p (marker &optional uids)
  "Return non-nil if the Org entry at MARKER has children.
Those of the events UIDS do not count."
  (org-with-point-at marker
    (let ((level (org-current-level))
	  other)
      (while (and (not other)
		  (outline-next-heading)
		  (> (org-current-level) level))
	(setq other (not (member (org-entry-get nil "ID") uids))))
      other)))

(defun org-caldav--entries-to-delete ()
  "Return the events deleted in the calendar whose entry in Org can go too.
An entry stays if one of its children stays, or if its file is not
synced.  One that stayed at an earlier sync can go once its children did."
  (when (memq org-caldav-delete-org-entries '(ask always))
    (let* ((events (append (org-caldav-filter-events 'deleted-in-cal)
			   (when (eq org-caldav-delete-org-entries 'always)
			     (org-caldav-filter-events 'gone))))
	   (uids (mapcar #'car events)))
      (seq-filter (lambda (event)
		    (when-let* (((gethash (car event) (org-caldav--entries)))
				(marker (org-caldav--find-entry (car event))))
		      (prog1 (not (org-caldav--other-children-p marker uids))
			(set-marker marker nil))))
		  events))))

(defun org-caldav--event-names (events)
  "Return the titles of the first five of EVENTS as text."
  ;; A background sync that lacks one event asks for all in this list.
  (let ((org-caldav-event-list (seq-take events 5)))
    (concat
     (mapconcat
      (lambda (event)
	(let ((marker (org-id-find (car event) t)))
	  (or (when marker
		(prog1 (org-string-nw-p (org-entry-get marker "ITEM"))
		  (set-marker marker nil)))
	      (org-string-nw-p
	       (ignore-errors
		 (org-caldav-get-calendar-summary-from-uid (car event))))
	      "(unknown event)")))
      org-caldav-event-list ", ")
     (when (> (length events) 5) ", ..."))))

(defun org-caldav--deletion-warning (events place explanation)
  "Return a warning if deleting EVENTS from PLACE is too much, else nil.
EXPLANATION says what the sync does about it, and what the user can do."
  (when (and org-caldav-max-deletions
	     (not org-caldav--allow-deletions)
	     (> (length events) org-caldav-max-deletions))
    (format "Too many deletions from %s: %d, and the limit is %d.
They are: %s.
%s"
	    place (length events) org-caldav-max-deletions
	    (org-caldav--event-names events) explanation)))

(defun org-caldav--most-gone-p ()
  "Return non-nil if the calendar lost more than half of its events.
Its list of events is then probably wrong."
  (let ((gone 0) (there 0))
    (dolist (event org-caldav-event-list)
      (pcase (org-caldav-event-status event)
	('deleted-in-cal (cl-incf gone))
	((or 'gone 'ignored 'new-in-cal 'new-in-org))
	(_ (cl-incf there))))
    (> gone there)))

(defun org-caldav--check-deletions (resume)
  "Signal an error if this sync must not start to change either side.
This is so if it would delete too much from the calendar, or too much
from Org because most of the calendar is gone.  Unless RESUME is non-nil,
it has not changed any event yet."
  (let ((calendar
	 (unless (or (not (org-caldav-sync-do-org->cal))
		     (eq org-caldav-delete-calendar-entries 'never))
	   (org-caldav--deletion-warning
	    (org-caldav-filter-events 'deleted-in-org) "the calendar"
	    "Their entries are gone from Org.  The sync stopped before it changed anything.
If the events should go, use `M-x org-caldav-sync-allow-deletions'.
If not, bring their entries back.")))
	(org (when (org-caldav-sync-do-cal->org)
	       (org-caldav--deletion-warning
		(org-caldav--entries-to-delete) "Org"
		"Their events are gone from the calendar.  The sync stopped before it changed anything.
If the entries should go, use `M-x org-caldav-sync-allow-deletions'."))))
    (when-let* (((or calendar (and org (org-caldav--most-gone-p))))
		(warnings (delq nil (list calendar org))))
      ;; Resuming would refuse the same events, even once they are back.
      (unless resume
	(setq org-caldav-event-list nil))
      (dolist (warning warnings)
	(display-warning 'org-caldav warning :warning))
      (error "%s" (string-join warnings "\n")))))

(defun org-caldav--inactive-timestamps (event)
  "Return what a sync made inactive in the entry of EVENT at point.
This is the text of its timestamps, or nil if the user changed them.
Older versions did not note them.  They are then the lines where the import
writes timestamps, in an entry whose event is gone or back."
  (save-excursion
    (if-let* ((text (org-caldav-event-inactive event)))
	(progn
	  (org-back-to-heading t)
	  (when (search-forward text (org-entry-end-position) t)
	    text))
      (when-let* (((memq (org-caldav-event-status event) '(gone back-in-cal)))
		  ((org-entry-get nil "ICAL_EVENT"))
		  (place (progn (org-end-of-meta-data t)
				(org-caldav--timestamp-lines org-ts-regexp-inactive))))
	(buffer-substring-no-properties (car place) (cdr place))))))

(defun org-caldav--set-active (event marker active)
  "Make the timestamps of EVENT in its entry at MARKER ACTIVE, or inactive.
Only those become active that a sync made inactive.  Return non-nil if
this changed the entry."
  (org-with-point-at marker
    (let ((synced (equal (org-caldav-event-md5 event) (org-caldav--entry-md5)))
	  (inactive (org-caldav--inactive-timestamps event)))
      (when-let* ((place (if active
			     (and inactive (org-caldav--timestamps-place inactive))
			   (unless inactive
			     (org-caldav--timestamps-place
			      nil (not (org-entry-get nil "ICAL_EVENT")))))))
	(pcase-dolist (`(,from ,to) (if active '((?\[ ?<) (?\] ?>)) '((?< ?\[) (?> ?\]))))
	  (subst-char-in-region (car place) (cdr place) from to))
	(org-caldav-event-set-inactive
	 event (unless active
		 (buffer-substring-no-properties (car place) (cdr place))))
	;; A change that the user made in Org still counts as one.
	(when synced
	  (org-caldav-event-set-md5 event (org-caldav--entry-md5)))
	t))))

(defun org-caldav--check-gone (event)
  "Ask the server if EVENT, which it did not list, is really gone.
If it is not, or if the answer is not clear, its entry stays as it is."
  (when-let* ((problem
	       (condition-case err
		   (when-let* ((buffer (org-caldav-get-event (car event))))
		     (kill-buffer buffer)
		     "The server has it")
		 (org-caldav-no-answer (signal (car err) (cdr err)))
		 (error (error-message-string err)))))
    (org-caldav-debug-print
     1 (format "Event UID %s: Not in the list of events, keeping its entry: %s"
	       (car event) problem))
    (push (list org-caldav-calendar-id (car event) 'not-listed 'error:cal->org)
	  org-caldav-sync-result)
    (org-caldav-event-set-status event 'synced)))

(defun org-caldav--other-calendars ()
  "Return what the other calendars sync, as a list of (FILES . UIDS).
UIDS are the events that such a calendar has an entry for in FILES."
  (let ((current (org-caldav-events-url)))
    (delq nil
	  (mapcar
	   (lambda (calendar)
	     (org-caldav--call-with-calendar
	      calendar
	      (lambda ()
		(unless (equal current (org-caldav-events-url))
		  (cons (mapcar #'file-truename (org-caldav--org-files))
			(org-caldav--call-with-saved-state
			 (lambda ()
			   (mapcar #'car
				   (seq-remove
				    (lambda (event)
				      (eq (org-caldav-event-status event) 'gone))
				    org-caldav-event-list)))))))))
	   org-caldav-calendars))))

(defun org-caldav--forget-events ()
  "Forget the events gone from the calendar that have no entry to delete.
Their entry is gone too, or it was imported and another calendar still has
its event, for example because someone moved the event there."
  (when-let* ((events (append (org-caldav-filter-events 'deleted-in-cal)
			      (org-caldav-filter-events 'gone))))
    (let ((calendars (org-caldav--other-calendars)))
      (dolist (event events)
	(let* ((uid (car event))
	       (marker (org-caldav--find-entry uid))
	       (file (when marker
		       (file-truename (buffer-file-name (marker-buffer marker)))))
	       (other (when (and calendars marker (org-entry-get marker "ICAL_EVENT"))
			(seq-some (pcase-lambda (`(,files . ,uids))
				    (and (member file files) (member uid uids)))
				  calendars))))
	  (when marker
	    (set-marker marker nil))
	  (when (if marker other (org-caldav--entry-gone-p uid))
	    (org-caldav-debug-print
	     1 (format (if other
			   "Event UID %s: In another calendar now"
			 "Event UID %s: Neither in Cal nor in Org")
		       uid))
	    (setq org-caldav-event-list (delq event org-caldav-event-list))))))))

(defun org-caldav--keep-entry (event marker)
  "Keep the entry at MARKER of EVENT, which is gone from the calendar.
The entry leaves the agenda."
  (org-caldav-debug-print
   1 (format "Event UID %s: Deleted in Cal, keeping its entry" (car event)))
  (let* ((buffer (marker-buffer marker))
	 (saved (not (buffer-modified-p buffer))))
    (when (org-caldav--set-active event marker nil)
      (push (list org-caldav-calendar-id (car event) 'deleted-in-cal 'deactivated)
	    org-caldav-sync-result)
      (when (and saved (not (gethash (car event) (org-caldav--entries))))
	(cl-pushnew buffer org-caldav--changed-buffers))))
  (org-caldav-event-set-status event 'gone))

(defun org-caldav--keep-entries (events requested)
  "Keep the entries of EVENTS, which are gone from the calendar.
If the server listed one of the events REQUESTED but did not have it, the
next sync asks for it again."
  (let (names)
    (dolist (event events)
      ;; Org does not find an entry with a broken drawer.
      (when-let* ((marker (org-caldav--find-entry (car event))))
	(when (and (org-caldav--other-children-p marker)
		   (not (member (car event) org-caldav--kept-entries)))
	  (push (car event) org-caldav--kept-entries)
	  (push (concat "  - " (org-entry-get marker "ITEM")) names))
	(if (memq event requested)
	    (org-caldav--import-failed event '(error "Not on the server"))
	  (org-caldav--keep-entry event marker))
	(set-marker marker nil)))
    (when names
      (display-warning
       'org-caldav
       (format "These events are gone from the calendar, but their Org entries \
have children:\n%s\nThe entries stay, but not in the agenda.  \
Delete them yourself if you do not need them."
	       (string-join (nreverse names) "\n"))
       :warning))))

(defun org-caldav--delete-entry (event)
  "Delete the entry of EVENT, which is gone from the calendar, if the user agrees.
Its children were deleted before, if they can go."
  (let* ((marker (org-caldav--find-entry (car event)))
	 (heading (org-entry-get marker "ITEM")))
    (cond
     ;; The user wanted to keep one of them.
     ((org-caldav--other-children-p marker)
      (org-caldav--keep-entry event marker))
     ((or (eq org-caldav-delete-org-entries 'always)
	  (y-or-n-p (format "Delete '%s' locally? " heading)))
      (message "Deleting from org: %s" heading)
      (org-with-point-at marker
	(delete-region (org-entry-beginning-position)
		       (org-entry-end-position)))
      (setq org-caldav-event-list
	    (delete event org-caldav-event-list))
      (org-caldav-debug-print
       1 (format "Event UID %s: Deleted from Org" (car event)))
      (push (list org-caldav-calendar-id (car event)
		  'deleted-in-cal 'removed-from-org)
	    org-caldav-sync-result))
     ;; Nothing would bring this event back to the calendar.
     ((org-entry-get marker "ICAL_EVENT")
      (org-caldav--keep-entry event marker)))
    (set-marker marker nil)))

(defun org-caldav--update-gone-events (requested)
  "Delete the entries of events that are gone from the calendar, or keep them.
REQUESTED are the events that this sync asked the server for."
  (org-caldav--forget-events)
  (let* ((doomed (org-caldav--entries-to-delete))
	 (warning (org-caldav--deletion-warning
		   doomed "Org"
		   "Their events are gone from the calendar.  The sync kept the entries, and did the rest.
To delete them, use `M-x org-caldav-sync-allow-deletions'.
To keep them out of the agenda instead, set `org-caldav-delete-org-entries' to `deactivate'."))
	 (refused (when warning doomed)))
    ;; The list of events alone is no proof that an event is gone.
    (setq org-caldav--gone-events
	  (cl-set-difference (org-caldav-filter-events 'deleted-in-cal)
			     (append refused requested)))
    (mapc #'org-caldav--check-gone org-caldav--gone-events)
    (setq org-caldav--gone-events nil)
    (if warning
	(display-warning 'org-caldav warning :warning)
      (setq doomed (org-caldav--entries-to-delete)))
    (dolist (event refused)
      (if (memq event requested)
	  (org-caldav--import-failed event '(error "Too many deletions"))
	(push (list org-caldav-calendar-id (car event) 'deleted-in-cal 'kept-in-org)
	      org-caldav-sync-result)))
    (org-caldav--keep-entries
     (cl-set-difference (org-caldav-filter-events 'deleted-in-cal) doomed)
     requested)
    (unless warning
      ;; Children first.
      (let ((position (lambda (event)
			(let ((marker (org-caldav--find-entry (car event))))
			  (prog1 (marker-position marker)
			    (set-marker marker nil))))))
	(mapc #'org-caldav--delete-entry
	      (mapcar #'cdr
		      (sort (mapcar (lambda (event) (cons (funcall position event) event))
				    doomed)
			    (lambda (a b) (> (car a) (car b))))))))))

(defun org-caldav-update-events-in-org ()
  "Update events in Org files."
  (org-caldav-debug-print 1 "=== Updating events in Org")
  (let ((events (append (org-caldav-filter-events 'new-in-cal)
			(org-caldav-filter-events 'changed-in-cal)
			(org-caldav-filter-events 'back-in-cal)))
	(url-show-status nil)
	(counter 0))
    (dolist (cur events)
      (setq counter (1+ counter))
      ;; One event that Org cannot take must not stop the others.
      (let ((before (copy-sequence (cdr cur))))
	(condition-case err
	    (org-caldav--atomically
	     (lambda ()
	       (org-caldav--update-event-in-org cur counter (length events))))
	  (org-caldav-no-answer (signal (car err) (cdr err)))
	  ;; Its entry is as before too.
	  (error (setcdr cur before)
		 (org-caldav--import-failed cur err)))))
    (unless (eq org-caldav-delete-org-entries 'never)
      (org-caldav--update-gone-events events)))
  ;; Save the inbox file once at the end.
  (when org-caldav-save-buffers
    (dolist (buffer (cons (org-find-base-buffer-visiting
                           (org-caldav-inbox-file org-caldav-inbox))
                          org-caldav--changed-buffers))
      (when (and buffer (buffer-modified-p buffer))
        (with-current-buffer buffer
          (let ((inhibit-message t)) (save-buffer)))))
    (setq org-caldav--changed-buffers nil)))

(defun org-caldav-push-reply-changes ()
  "Scan events for REPLY property changes and push them to CalDAV.
This runs early in the sync, after loading state and clearing
statuses (so event status is nil for previously synced events).
It updates MD5 and etag after push to prevent the normal Org->Cal
pipeline from re-exporting the event."
  (org-caldav-debug-print 1 "=== Checking for REPLY changes to push")
  (let ((entries (org-caldav--entries))
	events-pushed)
    (dolist (cur org-caldav-event-list)
      ;; After sync-state load and status clear, previously synced
      ;; events have nil status.  Also accept 'synced for robustness.
      (when (memq (org-caldav-event-status cur) '(nil synced))
	(let* ((uid (car cur))
	       (stored-reply (org-caldav-event-reply cur))
	       (entry (gethash uid entries))
	       (marker (car entry))
	       (org-reply (nth 2 entry))
	       (summary (when (and marker (not (equal org-reply stored-reply)))
			  (org-entry-get marker "ITEM"))))
	  ;; Bootstrap: when stored-reply is nil but org has a REPLY,
	  ;; fetch the server's PARTSTAT to establish baseline.
	  (when (and (null stored-reply) org-reply
		     (org-caldav--reply-to-partstat org-reply))
	    (org-caldav-debug-print
	     1 (format "UID %s (%s): No stored reply, fetching from server."
		       uid (or summary "?")))
	    (let ((server-reply (org-caldav-get-server-reply uid)))
	      (org-caldav-debug-print
	       1 (format "UID %s: Server reply=%s, org reply=%s"
			 uid server-reply org-reply))
	      (if server-reply
		  ;; Store server reply as baseline.
		  (progn
		    (org-caldav-event-set-reply cur server-reply)
		    (setq stored-reply server-reply))
		;; No ATTENDEE on server, store org reply as baseline.
		(org-caldav-event-set-reply cur org-reply)
		(setq stored-reply org-reply))))
	  (org-caldav-debug-print
	   2 (format "UID %s (%s): stored-reply=%s org-reply=%s"
		     uid (or summary "?") stored-reply org-reply))
	  (when (and stored-reply
		     org-reply
		     (not (string= org-reply stored-reply))
		     (org-caldav--reply-to-partstat org-reply))
	    ;; Check if org is stale: "Not replied yet" is the default
	    ;; import value which sync-changes-to-org doesn't update.
	    ;; The stored reply reflects the last known server state.
	    (if (string= org-reply "Not replied yet")
		;; Org is stale — update it to match stored, don't push.
		(progn
		  (org-caldav-debug-print
		   1 (format "UID %s (%s): Org REPLY stale ('%s'), updating to '%s'."
			     uid (or summary "?") org-reply stored-reply))
		  (when marker
		    (org-entry-put marker "REPLY" stored-reply)))
		;; Org reply genuinely changed — push to server.
		(message "Pushing REPLY change for '%s': %s -> %s"
			 (or summary uid) stored-reply org-reply)
		(org-caldav-debug-print
		 1 (format "UID %s (%s): REPLY changed '%s' -> '%s', pushing."
			   uid (or summary "?") stored-reply org-reply))
		(condition-case err
		    (let ((push-result (org-caldav-push-reply uid org-reply)))
		      (cond
		       (push-result
			(org-caldav-event-set-reply cur org-reply)
			(push uid events-pushed)
			(push (list org-caldav-calendar-id uid
				    'reply-pushed 'org->cal)
			      org-caldav-sync-result)
			(message "REPLY push succeeded for '%s'."
				 (or summary uid))
			(org-caldav-debug-print
			 1 (format "UID %s: REPLY push succeeded." uid)))
		       (t
			;; No ATTENDEE found (organizer-owned event).
			;; Accept the org reply as the new baseline.
			(org-caldav-debug-print
			 1 (format "UID %s: No ATTENDEE on server, accepting org reply '%s'."
				   uid org-reply))
			(org-caldav-event-set-reply cur org-reply))))
		  (error
		   (message "REPLY push error for '%s': %s"
			    (or summary uid) err)
		   (org-caldav-debug-print
		    1 (format "UID %s: REPLY push error: %s" uid err))
		   (push (list org-caldav-calendar-id uid
			       'reply-pushed 'error:reply-push)
			 org-caldav-sync-result))))))))
    ;; Refresh etags and MD5 for pushed events to prevent
    ;; the Org->Cal pipeline from re-exporting them.
    (when events-pushed
      (org-caldav-debug-print
       1 (format "Refreshing etags for %d pushed reply events."
		 (length events-pushed)))
      (let ((fresh-etags (org-caldav-get-event-etag-list)))
	(dolist (uid events-pushed)
	  (let ((cur (org-caldav-search-event uid))
		(etag-entry (assoc uid fresh-etags)))
	    (when (and cur etag-entry)
	      (org-caldav-event-set-etag cur (cdr etag-entry))
	      (org-caldav-debug-print
	       1 (format "UID %s: Updated etag to %s" uid (cdr etag-entry))))
	    ;; Update MD5 so Org->Cal pipeline sees no change.
	    (let ((marker (org-id-find uid t)))
	      (when (and cur marker)
		(with-current-buffer (marker-buffer marker)
		  (goto-char (marker-position marker))
		  (let ((new-md5 (md5 (buffer-substring-no-properties
				       (org-entry-beginning-position)
				       (org-entry-end-position)))))
		    (org-caldav-event-set-md5 cur new-md5)
		    (org-caldav-debug-print
		     1 (format "UID %s: Updated MD5 to %s" uid new-md5))))))))))))

(defun org-caldav--org-show-subtree ()
  "Helper function for compatibility.
To be removed when org dependency reaches >=9.6."
  (if (fboundp 'org-fold-show-subtree)
      (org-fold-show-subtree)
    (org-caldav--suppress-obsolete-warning org-show-subtree
      (org-show-subtree))))

(defun org-caldav-change-heading (newheading)
  "Change heading from Org item under point to NEWHEADING.
Timestamps in the heading stay, before the title if they come first."
  (org-narrow-to-subtree)
  (goto-char (point-min))
  (org-caldav--org-show-subtree)
  (when (and (re-search-forward org-complex-heading-regexp nil t)
	     (match-string 4))
    (let* ((start (match-beginning 4))
	   (end (match-end 4))
	   (old (match-string-no-properties 4))
	   (dates (let ((pos 0) dates)
		    (while (string-match org-tsr-regexp-both old pos)
		      (push (match-string 0 old) dates)
		      (setq pos (match-end 0)))
		    (nreverse dates)))
	   ;; Org exports them as a part of the title.
	   (title (lambda (text)
		    (if dates
			(string-join (split-string text org-tsr-regexp-both t "[ \t]+") " ")
		      text)))
	   (new (funcall title newheading)))
      (unless (equal new (funcall title old))
	(delete-region start end)
	(goto-char start)
	(insert (string-join
		 (remove "" (if (string-match-p (concat "\\`" org-tsr-regexp-both) old)
				`(,@dates ,new)
			      `(,new ,@dates)))
		 " ")))))
  (widen))

(defun org-caldav-change-location (newlocation)
  "Change the LOCATION property from ORG item under point to
NEWLOCATION. If NEWLOCATION is \"\", removes the location property. If
NEWLOCATION contains newlines, replace them with
`org-caldav-location-newline-replacement'."
  (let ((replacement org-caldav-location-newline-replacement))
    (cl-assert (not (string-match-p "\n" replacement)))
    (if (> (length newlocation) 0)
	(org-set-property "LOCATION"
			  (replace-regexp-in-string "\n" replacement newlocation))
      (let ((inhibit-message t))
	(org-delete-property "LOCATION")))))

(defun org-caldav-backup-item ()
  "Put current item in backup file."
  (let ((item (buffer-substring (org-entry-beginning-position)
				(org-entry-end-position))))
    (with-temp-buffer
      (org-mode)
      (insert item "\n")
      ;; Rename the ID property to OLDID, to prevent org-id-find from
      ;; returning the backup entry in future syncs
      (goto-char (point-min))
      (let* ((entry (org-element-at-point))
             (uid (org-element-property :ID entry)))
        (when uid
          (org-set-property "OLDID" uid)
          (let ((inhibit-message t))
            (org-delete-property "ID")))
      (write-region (point-min) (point-max) org-caldav-backup-file t 'nomessage)))))

(defun org-caldav-skip-function (backend)
  (org-caldav-debug-print 2 "Skipping over excluded entries")
  (when (eq backend 'icalendar)
    (org-map-entries
     (lambda ()
       (let ((pt (save-excursion (apply 'org-agenda-skip-entry-if org-caldav-skip-conditions)))
              (ts (when org-caldav-days-in-past (* (abs org-caldav-days-in-past) -1)))
              (stamp (or (org-entry-get nil "TIMESTAMP" t) (org-entry-get nil "CLOSED" t)))
	      (imported (org-entry-get nil "ICAL_EVENT")))
	 (when (or pt imported (and stamp ts (> ts (org-time-stamp-to-now stamp))))
           (delete-region (point) (org-end-of-subtree t t))
           (setq org-map-continue-from (point)))))))
  (org-caldav-debug-print 2 "Finished skipping"))

(defun org-caldav-timestamp-has-time-p (timestamp)
  "Checks whether a timestamp has a time.
Returns nil if not and (sec min hour) if it has."
  (let ((ti (org-parse-time-string timestamp)))
    (or (nth 0 ti) (nth 1 ti) (nth 2 ti))))

(defun org-caldav-prepare-scheduled-deadline-timestamps (orgfiles)
  "For nextcloud (or maybe the ical standard?) in vtodo the
scheduled and deadline have all have a time specified or none of
them.  So we find todo items which have deadline and scheduled
specified, but one of them has and the other do not have any
time, and we ask the user to fix that."
  (org-map-entries
    (lambda ()
      (let ((sched (org-entry-get nil "SCHEDULED"))
             (deadl (org-entry-get nil "DEADLINE"))
             kchoice)
        (when (and sched deadl)
          (when (and (org-caldav-timestamp-has-time-p sched)
                  (not (org-caldav-timestamp-has-time-p deadl)))
            (org-id-goto (org-id-get-create))
            (setq kchoice (read-char-choice "Scheduled and Deadline
            set.  For syncing you need to (s) set time on
            DEADLINE, or (d) delete SCHEDULED time."
                        '(?s ?d)))
            (cond ((= kchoice ?s) (org-deadline nil))
              ((= kchoice ?d) (org--deadline-or-schedule nil 'scheduled
                                (replace-regexp-in-string " [0-2][0-9]:[0-5][0-9]" "" sched)))))
          (when (and (not (org-caldav-timestamp-has-time-p sched))
                  (org-caldav-timestamp-has-time-p deadl))
            (org-id-goto (org-entry-get nil "ID"))
            (setq kchoice (read-char-choice "Scheduled and Deadline
            set.  For syncing you need to (s) set time on
            SCHEDULED, or (d) delete DEADLINE time."
                        '(?s ?d)))
            (cond ((= kchoice ?s) (org-schedule nil))
              ((= kchoice ?d) (org--deadline-or-schedule nil 'deadline
                                (replace-regexp-in-string " [0-2][0-9]:[0-5][0-9]" "" sched))))))))
    nil orgfiles))

(defun org-caldav-create-uid (file &optional bell)
  "Set ID property on headlines missing it in FILE.
When optional argument BELL is non-nil, inform the user with
a message if the file was modified. This func is the same as
org-icalendar-create-uid except that it ignores entries that
match org-caldav-skip-conditions."
  (let (modified-flag)
    (org-map-entries
     (lambda ()
       (let ((entry (org-element-at-point)))
         (unless (org-element-property :ID entry)
           (unless (apply 'org-agenda-skip-entry-if org-caldav-skip-conditions)
             (org-id-get-create)
             (setq modified-flag t)
             (forward-line)))))
     nil nil 'comment)
    (when (and bell modified-flag)
      (message "ID properties created in file \"%s\"" file)
      (sit-for 2))))

(defun org-caldav-generate-ics ()
  "Generate ICS file from `org-caldav-files'.
Returns buffer containing the ICS file."
  (if org-caldav--prepared
      (with-current-buffer (get-buffer-create " *org-caldav-ics*")
	(erase-buffer)
	(insert (plist-get org-caldav--prepared :ics))
	(current-buffer))
    (org-caldav--export)))

(defun org-caldav--export ()
  "Export the Org files to a buffer with iCalendar text, and return it."
  (let ((_icalendar-file
	 (if (featurep 'ox-icalendar)
	     'org-icalendar-combined-agenda-file
	   'org-combined-agenda-icalendar-file))
	(orgfiles (org-caldav-get-org-files-for-sync))
	(org-export-select-tags org-caldav-select-tags)
	(org-icalendar-exclude-tags org-caldav-exclude-tags)
        ;; We create UIDs ourselves and do not rely on ox-icalendar.el
	(org-icalendar-store-UID nil)
	;; Does not work yet
	(org-icalendar-include-bbdb-anniversaries nil)
	;; One dead link in any entry would end every sync.
	(org-export-with-broken-links (or org-export-with-broken-links 'mark))
	(icalendar-uid-format "orgsexp-%h")
	(org-icalendar-date-time-format
	 (cond
	  ((and org-icalendar-timezone
		(string= org-icalendar-timezone "UTC"))
	   ":%Y%m%dT%H%M%SZ")
	  (org-icalendar-timezone
	   ";TZID=%Z:%Y%m%dT%H%M%S")
	  (t
	   ":%Y%m%dT%H%M%S")))
        (org-icalendar-categories (if (eq org-caldav-sync-direction 'twoway)
                                      '(local-tags)
                                    org-icalendar-categories)))
    (dolist (orgfile orgfiles)
      (with-current-buffer (org-get-agenda-file-buffer orgfile)
        (org-caldav-debug-print
         2 (format "Checking %s for new entries & unsaved changes" orgfile))
        (org-caldav-create-uid orgfile t)
        (when (and org-caldav-save-buffers
                   (buffer-modified-p))
          (org-caldav-debug-print 2 (format "Saving %s" orgfile))
          (save-buffer))))
    ;; check scheduled and deadline for having both time or none (vtodo)
    (org-caldav-prepare-scheduled-deadline-timestamps orgfiles)
    (org-caldav-debug-print 1 "Generating ICS buffer.")
    ;; compat: use org-export-before-parsing-functions after org >=9.6
    (org-caldav--suppress-obsolete-warning org-export-before-parsing-hook
      (let ((inhibit-message t)
            (org-export-before-parsing-hook
	     (append org-export-before-parsing-hook
                     '(org-caldav-skip-function)
                     (when org-caldav-todo-deadline-schedule-warning-days
                       '(org-caldav-scheduled-from-deadline))))
	    (org-export-before-processing-functions
	     (append org-export-before-processing-functions
		     '(org-caldav--trim-export)))
	    (org-agenda-new-buffers nil))
	(unwind-protect
	    (let ((ics-string
		   (org-icalendar--vcalendar
		    org-icalendar-combined-name
		    user-full-name
		    (or (org-string-nw-p org-icalendar-timezone)
			(format-time-string "%Z"))
		    org-icalendar-combined-description
		    org-icalendar-ttl
		    (mapconcat
		     (lambda (file)
		       (catch 'nextfile
			 (org-check-agenda-file file)
			 (with-current-buffer (org-get-agenda-file-buffer file)
			   (org-export-as
			    'icalendar nil nil t
			    '(:ascii-charset utf-8 :ascii-links-to-notes nil)))))
		     orgfiles ""))))
	      (with-current-buffer (get-buffer-create " *org-caldav-ics*")
		(erase-buffer)
		(insert ics-string)
		(org-caldav--strip-zero-width-spaces)
		(current-buffer)))
	  (org-release-buffers org-agenda-new-buffers))))))

(defconst org-caldav--export-whole-regexp
  (rx (or (seq "<" (= 4 digit) "-" (= 2 digit) "-" (= 2 digit))
	  (seq (or "SCHEDULED:" "DEADLINE:") (* blank) "[" (= 4 digit))
	  "<%%(" (seq bol "%%(")
	  "<<" "[fn:" "{{{" "src_" "call_"
	  (seq bol (* blank) "#+" (or "include:" "call:" "begin_src"))))
  "Text of an entry that can become an event, or that other entries use.
Inactive timestamps are not in it, see `org-icalendar-with-timestamps'.")

(defun org-caldav--export-headings ()
  "Return a vector with (BEG LEVEL META-END IMPORTED WHOLE) for each heading.
META-END is the end of its planning line and property drawer.
IMPORTED is non-nil in an event that came from the calendar, and
WHOLE if its entry can become an event, or if other entries use it."
  (let ((case-fold-search nil)
	(regexp (if (memq org-icalendar-with-timestamps '(t inactive))
		    (concat org-caldav--export-whole-regexp "\\|\\[[0-9]\\{4\\}-")
		  org-caldav--export-whole-regexp))
	headings)
    (goto-char (point-min))
    (while (re-search-forward org-outline-regexp-bol nil t)
      (let* ((beg (match-beginning 0))
	     (level (save-excursion
		      (goto-char beg)
		      (skip-chars-forward "*")))
	     (drawer (org-caldav--skip-heading))
	     (case-fold-search t))
	(push (list beg level (point)
		    (org-caldav--drawer-value "ICAL_EVENT" drawer)
		    nil)
	      headings)))
    (setq headings (vconcat (nreverse headings)))
    (let ((case-fold-search t))
      (dotimes (i (length headings))
	(goto-char (nth 0 (aref headings i)))
	(setf (nth 4 (aref headings i))
	      (re-search-forward regexp
				 (if (< (1+ i) (length headings))
				     (nth 0 (aref headings (1+ i)))
				   (point-max))
				 t))))
    headings))

(defun org-caldav--trim-export (backend)
  "Delete what cannot become an event from the copy that BACKEND exports.
This is only to save time, as Org would otherwise process each entry
of the file.  It keeps the text before the first heading, the entries
that match `org-caldav--export-whole-regexp', and the heading and
properties of their parents, which they can inherit.

If tasks are exported, any entry can matter, so it deletes nothing."
  (when (and (eq backend 'icalendar)
	     (not org-icalendar-include-todo))
    (save-excursion
      (let* ((headings (org-caldav--export-headings))
	     (n (length headings))
	     (start (lambda (i)
		      (if (< i n) (nth 0 (aref headings i)) (point-max))))
	     (gone (make-vector n nil))
	     (kept (make-vector n nil))
	     ranges)
	;; An inline task ends where no heading shows it.
	(unless (and (featurep 'org-inlinetask)
		     (cl-some (lambda (h) (>= (nth 1 h) org-inlinetask-min-level))
			      headings))
	  ;; An imported event goes with its whole subtree, as in
	  ;; `org-caldav-skip-function'.
	  (let ((i 0))
	    (while (< i n)
	      (if (not (nth 3 (aref headings i)))
		  (setq i (1+ i))
		(let ((level (nth 1 (aref headings i)))
		      (j (1+ i)))
		  (aset gone i t)
		  (while (and (< j n) (> (nth 1 (aref headings j)) level))
		    (aset gone j t)
		    (setq j (1+ j)))
		  (push (cons (funcall start i) (funcall start j)) ranges)
		  (setq i j)))))
	  (let (parents)
	    (dotimes (i n)
	      (unless (aref gone i)
		(while (and parents
			    (>= (nth 1 (aref headings (car parents)))
				(nth 1 (aref headings i))))
		  (pop parents))
		(when (nth 4 (aref headings i))
		  (aset kept i 'whole)
		  (dolist (parent parents)
		    (unless (aref kept parent)
		      (aset kept parent 'heading))))
		(push i parents))))
	  (dotimes (i n)
	    (unless (or (aref gone i) (eq (aref kept i) 'whole))
	      (let ((from (if (aref kept i)
			      (nth 2 (aref headings i))
			    (funcall start i)))
		    (to (funcall start (1+ i))))
		(when (< from to)
		  (push (cons from to) ranges)))))
	  ;; From the end, so that the other positions stay valid.
	  (dolist (range (sort ranges (lambda (a b) (> (car a) (car b)))))
	    (delete-region (car range) (cdr range))))))))

(defun org-caldav-get-uid ()
  "Get UID for event in current buffer."
  (if (re-search-forward "^UID:\\s-*\\(.+\\)\\s-*$" nil t)
      (let ((case-fold-search nil)
            (uid (match-string 1)))
	(while (progn (forward-line)
		      (looking-at " \\(.+\\)\\s-*$"))
	  (setq uid (concat uid (match-string 1))))
	(while (string-match "\\s-+" uid)
	  (setq uid (replace-match "" nil nil uid)))
        (when (string-match "^\\(\\(DL\\|SC\\|TS\\|TODO\\|DS\\)[0-9]*-\\)" uid)
	  (setq uid (replace-match "" nil nil uid)))
	uid)
    (error "No UID could be found for current event.")))

(defun org-caldav-narrow-next-event ()
  "Narrow next event in the current buffer.
If buffer is currently not narrowed, narrow to the first one.
Returns nil if there are no more events."
  (if (not (org-caldav-buffer-narrowed-p))
      (goto-char (point-min))
    (goto-char (point-max))
    (widen))
  (if (null (re-search-forward "BEGIN:V[EVENT|TODO]" nil t))
      (progn
	;; No more events.
	(widen)	nil)
    (beginning-of-line)
    (narrow-to-region (point)
		      (save-excursion
                        (re-search-forward "END:V[EVENT|TODO]")
			(forward-line 1)
			(point)))
    t))

(defun org-caldav-narrow-event-under-point ()
  "Narrow ics event in the current buffer under point."
  (unless (or (looking-at "BEGIN:VEVENT") (looking-at "BEGIN:VTODO"))
    (when (null (re-search-backward "BEGIN:V[EVENT|TODO]" nil t))
      (error "Cannot find event under point."))
    (beginning-of-line))
  (narrow-to-region (point)
		    (save-excursion
                      (re-search-forward "END:V[EVENT|TODO]")
		      (forward-line 1)
		      (point))))

(defun org-caldav-rewrite-uid-in-event ()
  "Rewrite UID in current buffer.
This will strip prefixes like `DL' or `TS' the Org exporter puts
in the UID and also remove whitespaces. Throws an error if there
is no UID to rewrite. Returns the UID."
  (save-excursion
    (goto-char (point-min))
    (let ((uid (org-caldav-get-uid)))
      (when uid
	(goto-char (point-min))
	(re-search-forward "^UID:")
	(let ((pos (point)))
	  (while (progn (forward-line)
			(looking-at " \\(.+\\)\\s-*$")))
	  (delete-region pos (point)))
	(insert uid "\n"))
      uid)))

(defun org-caldav-debug-print (level &rest objects)
  "Print OBJECTS into debug buffer with debug level LEVEL.
Do nothing if LEVEL is larger than `org-caldav-debug-level'."
  (unless (or (null org-caldav-debug-level)
	      (> level org-caldav-debug-level))
    (with-current-buffer (get-buffer-create org-caldav-debug-buffer)
      (goto-char (point-max))
      (when org-caldav--sync-start-time
	(insert (format "[+%6.2fs] " (- (float-time) org-caldav--sync-start-time))))
      (dolist (cur objects)
	(if (stringp cur)
	    (insert cur)
	  (prin1 cur (current-buffer)))
	(insert "\n")))))

(defun org-caldav-buffer-narrowed-p ()
  "Return non-nil if current buffer is narrowed."
  (> (buffer-size) (- (point-max)
		      (point-min))))

(defun org-caldav--my-email ()
  "Return the current user's email for attendee matching.
Uses `org-caldav-my-email' if set, otherwise tries to extract
an email from `org-caldav-calendar-id'."
  (or org-caldav-my-email
      (when (and (stringp org-caldav-calendar-id)
                 (string-match "\\`\\([^/]+@[^/]+\\)" org-caldav-calendar-id))
        (match-string 1 org-caldav-calendar-id))))

(defun org-caldav--extract-attendees (e)
  "Extract attendee information from icalendar element E.
Returns a plist with keys :organizer, :req-participants,
:opt-participants, :my-role and :my-partstat."
  (let* ((props (car (cddr e)))
         (attendee-props (seq-filter
                          (lambda (p) (eq (car p) 'ATTENDEE))
                          props))
         (organizer-raw (or (org-caldav-ical-property e 'ORGANIZER) ""))
         (organizer (replace-regexp-in-string
                     "^[Mm][Aa][Ii][Ll][Tt][Oo]:" ""
                     organizer-raw))
         (my-email (org-caldav--my-email))
         my-role my-partstat req opt)
    (dolist (att attendee-props)
      (let* ((attrs (cadr att))
             (value (car (cddr att)))
             (cn (plist-get attrs 'CN))
             (role (or (plist-get attrs 'ROLE) "REQ-PARTICIPANT"))
             (partstat (plist-get attrs 'PARTSTAT))
             (email (replace-regexp-in-string
                     "^[Mm][Aa][Ii][Ll][Tt][Oo]:" "" (or value "")))
             (name (or cn email)))
        (when (and my-email
                   (string-equal-ignore-case email my-email))
          (setq my-role role
                my-partstat partstat))
        (if (string= role "OPT-PARTICIPANT")
            (push name opt)
          (push name req))))
    (list :organizer organizer
          :req-participants (nreverse req)
          :opt-participants (nreverse opt)
          :my-role my-role
          :my-partstat my-partstat)))

(defun org-caldav--format-participant-list (participants)
  "Format list of PARTICIPANTS as a comma-separated string."
  (mapconcat #'identity participants ", "))

(defun org-caldav--partstat-to-reply (partstat)
  "Convert iCalendar PARTSTAT value to a human-readable reply string."
  (pcase partstat
    ("ACCEPTED"     "Accepted")
    ("DECLINED"     "Declined")
    ("TENTATIVE"    "Tentative")
    (_              "Not replied yet")))

(defun org-caldav--reply-to-partstat (reply)
  "Convert human-readable REPLY string to iCalendar PARTSTAT value.
Returns nil for unknown values."
  (pcase reply
    ("Accepted"  "ACCEPTED")
    ("Declined"  "DECLINED")
    ("Tentative" "TENTATIVE")
    (_           nil)))

(defun org-caldav--insert-description (description)
  (when (and org-caldav-description-function
             (> (length description) 0))
    (setq description (funcall org-caldav-description-function description)))
  (when (> (length description) 0)
    (when org-caldav-description-blank-line-before (newline))
    (let ((beg (point)))
      (insert description)
      (org-indent-region beg (point))
      ;; Escape any remaining lines starting with asterisks (whatever
      ;; their level), so the description cannot break the heading
      ;; structure of the inbox (see issue #323).  This must happen
      ;; after `org-indent-region', which would re-indent
      ;; space-escaped lines back to column 0.
      (let ((end (point-marker))
            (esc (org-caldav--description-escape-string)))
        (save-excursion
          (goto-char beg)
          (while (re-search-forward "^\\*" end t)
            (replace-match (concat esc "*") t t)))))
    (when org-caldav-description-blank-line-after (newline))
    (newline)))

(defun org-caldav--ensure-blank-line-before-timestamp ()
  "Ensure a blank line precedes the entry's first bare timestamp.
Only modify entries whose first body element is a timestamp."
  (save-excursion
    (org-back-to-heading)
    (org-end-of-meta-data t)
    (when (looking-at (concat "^[ \t]*" org-tsr-regexp-both "[ \t]*$"))
      (unless (save-excursion
                (forward-line -1)
                (looking-at-p "^[ \t]*$"))
        (insert "\n")))))

(defun org-caldav--description-escape-string ()
  "Return the escape string according to `org-caldav-description-heading-escape'."
  (if (eq org-caldav-description-heading-escape 'space) " " "\u200B"))

(defun org-caldav--strip-zero-width-spaces ()
  "Remove zero-width-spaces (U+200B) escaping asterisks on new lines.
Inverse of the escaping done by `org-caldav--insert-description':
zero-width-space escaped asterisk lines survive the icalendar export
literally, so stripping the escape character from the exported ICS
restores the original description on the calendar server."
  (save-excursion
    (goto-char (point-min))
    (while (re-search-forward (rx bol ?\u200b ?*) nil t)
      (replace-match "*" t t))))

(defun org-caldav-insert-org-event-or-todo (eventdata-alist)
  "Insert org block from given event data at current position.
Returns MD5 from entry."
  (let-alist eventdata-alist
    (if (eq .component-type 'todo)
        (progn
          (let* ((nprio (string-to-number (or .priority "0")))
                 (r nil)
                 (vprio (dolist (p org-caldav-todo-priority r)
                          (when (>= nprio (car p))
                            (setq r (car (cdr p))))))
                 (prio (if vprio (concat "[#" vprio "] ") "")))
            (insert (make-string (or .level 1) ?*) " "
                    (org-caldav--todo-percent-to-state
                     (string-to-number (or .percent-complete "0")))
                    " " prio .summary "\n"))
          (org-caldav--insert-description .description)
          (forward-line -1)
          (when .start-d
            ;; FIXME use `org-schedule' or `org-deadline' instead
            ;; (here and elsewhere)
            (org--deadline-or-schedule
             nil 'scheduled (org-caldav--convert-to-org-time-with-brackets
                             .start-d .start-t
                             .rrule-props)))
          (when .due-d
            (org--deadline-or-schedule
             nil 'deadline (org-caldav--convert-to-org-time-with-brackets
                            .due-d .due-t
                            .rrule-props)))
          (when .completed-d
            (org-add-planning-info 'closed (org-caldav-convert-to-org-time .completed-d .completed-t)))
          (when .uid (org-set-property "ID" (url-unhex-string .uid)))
          (org-caldav-insert-org-entry--wrapup .categories))
      (insert (make-string (or .level 1) ?*) " " .summary "\n")
      (dolist (timestamp (or .timestamps
                             (org-caldav--event-timestamps eventdata-alist)))
        (insert (if org-adapt-indentation "  " "") timestamp "\n"))
      (org-caldav--insert-description .description)
      (forward-line -1)
      (when .uid
        (org-set-property "ID" (url-unhex-string .uid)))
      (org-caldav-change-location .location)
      (when .attendee-data
        (let ((att .attendee-data))
          (org-set-property "ICAL_EVENT" "t")
          (org-set-property "ORGANIZER" (or (plist-get att :organizer) ""))
          (org-set-property "REQ_PARTICIPANTS"
                            (org-caldav--format-participant-list
                             (plist-get att :req-participants)))
          (org-set-property "OPT_PARTICIPANTS"
                            (org-caldav--format-participant-list
                             (plist-get att :opt-participants)))
          (org-set-property "RRULE" (or .rrule ""))
          (org-set-property "PARTICIPATION_TYPE"
                            (pcase (plist-get att :my-role)
                              ("OPT-PARTICIPANT" "optional")
                              ("REQ-PARTICIPANT" "required")
                              (_ "required")))
          (org-set-property "REPLY"
                            (org-caldav--partstat-to-reply
                             (plist-get att :my-partstat)))))
      (org-caldav-insert-org-entry--wrapup .categories))))

(defun org-caldav--org-set-tags-to (tags)
  "Helper function for compatibility.
To be removed when org dependency reaches >=9.2."
  (org-caldav--suppress-obsolete-warning org-set-tags-to
    (org-set-tags-to tags)))

(defun org-caldav-insert-org-entry--wrapup (tags)
  "Helper function to finish inserting an org entry or todo.
Sets the block's TAGS, and return its md5."
  (org-back-to-heading)
  (org-caldav--ensure-blank-line-before-timestamp)
  (org-caldav--org-set-tags-to (seq-union tags org-caldav-select-tags))
  (md5 (buffer-substring-no-properties
	(org-entry-beginning-position)
	(org-entry-end-position))))

(defun org-caldav-scheduled-from-deadline (backend)
  "Create a scheduled entry from deadline."
  (when (eq backend 'icalendar)
    (org-map-entries
     (lambda ()
       (let* ((sched (org-element-property :scheduled (org-element-at-point)))
              (ts (org-element-property :deadline (org-element-at-point)))
              (raw (org-element-property :raw-value ts))
              (wu (org-element-property :warning-unit ts))
              (wv (org-element-property :warning-value ts))
              (dip (when org-caldav-days-in-past (* (abs org-caldav-days-in-past) -1)))
              (stamp (org-entry-get nil "DEADLINE")))
         ;; skip if too old:
         (unless (and dip stamp (> dip (org-time-stamp-to-now stamp)))
         (when (and ts (not sched))
           (org--deadline-or-schedule nil 'scheduled raw)
           (search-forward "SCHEDULED: ")
           (forward-char)
           (if wv
               (progn
                 (cond ((eq wu 'week) (setq wu 'day wv (* wv 7)))
                       ((eq wu 'hour) (setq wu 'minute wv (* wv 60))))
                 (org-timestamp-change (* wv -1) wu))
               (org-timestamp-change (* org-deadline-warning-days -1) 'day))))
         (org-back-to-heading)
         (org-caldav-debug-print 2 (format "scheduled: %s" (org-entry-get nil
                                                                 "SCHEDULED" t))))))))

(defun org-caldav--tags-str-to-list (tags)
  "Convert comma-separated TAGS from iCalendar to a list."
  (when (> (length tags) 0)
      (let (cleantags)
        (dolist (i (split-string tags ","))
          (setq cleantags (cons
                            (replace-regexp-in-string " " "-" (string-trim i))
                            cleantags)))
        (reverse cleantags))))

(defun org-caldav--rrule-count (rrule-props)
  "Return RRULE COUNT, or 0 when COUNT is present but malformed.
The zero value prevents a malformed finite rule from becoming an
unbounded Org repeater."
  (when-let* ((raw (cadr (assq 'COUNT rrule-props))))
    (if (string-match-p "\\`[1-9][0-9]*\\'" raw)
        (string-to-number raw)
      0)))

(defun org-caldav--rrule-bounded-p (rrule-props)
  "Return non-nil when RRULE has a finite UNTIL or COUNT bound."
  (or (assq 'UNTIL rrule-props)
      (assq 'COUNT rrule-props)))

(defun org-caldav-create-time-range (start-d start-t end-d end-t
                                             e-type &optional rrule-props)
  "Create an Org timestamp range from START-D/T, END-D/T."
  (with-temp-buffer
    (cond
     ((string= "S" e-type) (insert "SCHEDULED: "))
     ((string= "DL" e-type) (insert "DEADLINE: ")))
    (org-caldav-insert-org-time-stamp start-d start-t)
    (if (and end-d
	     (not (equal end-d start-d)))
	(progn
	  (insert "--")
	  (org-caldav-insert-org-time-stamp end-d end-t)
          (when rrule-props
            ;; TODO Implement repeating multiday events upstrean in ox-icalendar
            (org-caldav-debug-print 1 "Skipping repeater for multiday timestamp (ox-icalendar does not yet support repeating multiday time ranges)")))
      (backward-char 1)
      (when end-t
        (insert "-" end-t))
      (when (and rrule-props (not (org-caldav--rrule-bounded-p rrule-props)))
        (insert (format " +%d%s"
                        (read (or (cadr (assoc 'INTERVAL rrule-props)) "1"))
                        (downcase (substring (cadr (assoc 'FREQ rrule-props)) 0 1))))))
    (buffer-string)))

(defun org-caldav-insert-org-time-stamp (date &optional time)
  "Insert org time stamp using DATE and TIME at point.
DATE is given as european date (DD MM YYYY)."
  (insert
   (org-caldav--convert-to-org-time-with-brackets date time)))

(defun org-caldav--convert-to-org-time-with-brackets (&rest args)
  "Wraps `org-caldav-convert-to-org-time' results with angle brackets."
  (concat "<" (apply 'org-caldav-convert-to-org-time args) ">"))

(defun org-caldav-convert-to-org-time (date &optional time rrule-props)
  "Convert to org time stamp using DATE and TIME.
DATE is given as european date \"DD MM YYYY\"."
  (let* ((stime (when time (mapcar 'string-to-number
                             (split-string time ":"))))
          (hours (if time (car stime) 0))
          (minutes (if time (nth 1 stime) 0))
          (sdate (org-caldav--convert-to-calendar date))
          (internaltime (encode-time 0 minutes hours
                                     (calendar-extract-day sdate)
                                     (calendar-extract-month sdate)
                                     (calendar-extract-year sdate))))
    (concat
     (if time
         (format-time-string "%Y-%m-%d %a %H:%M" internaltime)
       (format-time-string "%Y-%m-%d %a" internaltime))
     (when (and rrule-props (not (org-caldav--rrule-bounded-p rrule-props)))
       (format " +%d%s" (read (or (cadr (assoc 'INTERVAL rrule-props)) "1"))
               (downcase (substring (cadr (assoc 'FREQ rrule-props)) 0 1)))))))

(defun org-caldav--convert-to-calendar (date)
  "Convert DATE to calendar.el-style list (month day year).
DATE is given as european date \"DD MM YYYY\"."
  (let ((sdate (mapcar 'string-to-number (split-string date))))
    (list (nth 1 sdate) (nth 0 sdate) (nth 2 sdate))))

(defconst org-caldav--max-instances 5000
  "Number of instances of an event that are computed at most.
Others can send an invitation that repeats forever.")

(defconst org-caldav--max-days 36525
  "Number of days after the first instance that are searched for others.
A rule can have no other instance at all, such as each February 30.")

(defun org-caldav--horizon ()
  "Return the date up to which instances of a series without an end are computed.
This is the last day of next year, as an absolute date."
  (calendar-absolute-from-gregorian
   (list 12 31 (1+ (decoded-time-year (decode-time))))))

(defun org-caldav--ical-day (text)
  "Return the absolute date of the iCalendar date or date-time TEXT."
  (calendar-absolute-from-gregorian
   (mapcar #'string-to-number
	   (list (substring text 4 6) (substring text 6 8) (substring text 0 4)))))

(defun org-caldav--decoded-day (datetime)
  "Return the absolute date of the decoded DATETIME."
  (calendar-absolute-from-gregorian
   (list (decoded-time-month datetime) (decoded-time-day datetime)
	 (decoded-time-year datetime))))

(defun org-caldav--weekday (name)
  "Return the number of the weekday NAME of iCalendar, or nil."
  (seq-position '("SU" "MO" "TU" "WE" "TH" "FR" "SA") name))

(defun org-caldav--rrule-parts (first rule)
  "Return on which days RULE repeats an event that starts on FIRST.
This is an alist from the names of its parts to their numbers.  Those of
BYDAY are pairs (WEEKDAY . N), for the Nth such day of the month or of the
year.  N is 0 for all of them.  FIRST, an absolute date, gives what RULE
leaves out."
  (pcase-let* ((`(,month ,date ,_) (calendar-gregorian-from-absolute first))
	       (weekday (list 'BYDAY (cons (mod first 7) 0)))
	       (freq (cadr (assq 'FREQ rule)))
	       (parts nil)
	       (has (lambda (&rest names)
		      (seq-some (lambda (name) (assq name parts)) names))))
    (dolist (name '(BYMONTH BYMONTHDAY BYYEARDAY BYWEEKNO BYDAY BYSETPOS))
      (dolist (text (cdr (assq name rule)))
	(when (string-match "\\`\\([-+]?[0-9]*\\)\\([A-Z]*\\)\\'" text)
	  (let ((number (string-to-number (match-string 1 text)))
		(weekday (org-caldav--weekday (match-string 2 text))))
	    (when (if (eq name 'BYDAY) weekday (/= number 0))
	      (push (if (eq name 'BYDAY)
			(cons weekday (if (member freq '("MONTHLY" "YEARLY")) number 0))
		      number)
		    (alist-get name parts)))))))
    (pcase freq
      ("WEEKLY"
       (unless (funcall has 'BYDAY)
	 (push weekday parts)))
      ("MONTHLY"
       (unless (funcall has 'BYDAY 'BYMONTHDAY)
	 (push (list 'BYMONTHDAY date) parts)))
      ("YEARLY"
       (cond ((funcall has 'BYDAY 'BYMONTHDAY 'BYYEARDAY))
	     ((funcall has 'BYWEEKNO)
	      (push weekday parts))
	     (t
	      (push (list 'BYMONTHDAY date) parts)
	      (unless (funcall has 'BYMONTH)
		(push (list 'BYMONTH month) parts))))))
    parts))

(defun org-caldav--rrule-day-p (day rule parts)
  "Return non-nil if RULE can repeat an event on DAY, an absolute date.
PARTS is from `org-caldav--rrule-parts'.  This does not look at the
interval of RULE, nor at its BYSETPOS."
  (pcase-let* ((`(,month ,date ,year) (calendar-gregorian-from-absolute day))
	       (month-length (calendar-last-day-of-month month year))
	       (new-year (calendar-absolute-from-gregorian (list 1 1 year)))
	       (year-length (if (calendar-leap-year-p year) 366 365))
	       (in-month (or (assq 'BYMONTH parts)
			     (equal (cadr (assq 'FREQ rule)) "MONTHLY"))))
    (cl-flet* ((nth-p (numbers n total)
		 ;; Negative numbers count from the end.
		 (or (memql n numbers) (memql (- n total 1) numbers)))
	       (allowed (name n total)
		 (or (not (assq name parts)) (nth-p (alist-get name parts) n total))))
      (and (allowed 'BYMONTH month 12)
	   (allowed 'BYMONTHDAY date month-length)
	   (allowed 'BYYEARDAY (- day new-year -1) year-length)
	   (or (not (assq 'BYWEEKNO parts))
	       (apply #'allowed 'BYWEEKNO (org-caldav--week-number day rule)))
	   (or (not (assq 'BYDAY parts))
	       (seq-some
		(pcase-lambda (`(,weekday . ,n))
		  (and (= weekday (mod day 7))
		       (or (= n 0)
			   (pcase-let ((`(,before . ,total)
					(if in-month
					    (cons (1- date) month-length)
					  (cons (- day new-year) year-length))))
			     (= n (if (> n 0)
				      (1+ (/ before 7))
				    (- (1+ (/ (- total before 1) 7)))))))))
		(alist-get 'BYDAY parts)))))))

(defun org-caldav--week-start (day rule)
  "Return the first day of the week of DAY, with weeks as in RULE."
  (- day (mod (- day (or (org-caldav--weekday (cadr (assq 'WKST rule))) 1)) 7)))

(defun org-caldav--week-number (day rule)
  "Return the week number of DAY and the number of weeks of its year.
A week belongs to the year that has at least four of its days."
  (let* ((middle (+ 3 (org-caldav--week-start day rule)))
	 (year (calendar-extract-year (calendar-gregorian-from-absolute middle)))
	 (new-year (calendar-absolute-from-gregorian (list 1 1 year)))
	 (last (org-caldav--week-start
		(calendar-absolute-from-gregorian (list 12 28 year)) rule)))
    (list (1+ (/ (- middle new-year) 7))
	  (1+ (/ (- (+ 3 last) new-year) 7)))))

(defun org-caldav--rrule-period (first rule n)
  "Return the days in which RULE finds instances after N intervals.
FIRST is the first day of the event.  The value is a cons cell with the
first of these days, and the one after the last."
  (pcase-let* ((`(,month ,_ ,year) (calendar-gregorian-from-absolute first))
	       (n (* n (cdr (org-caldav--rrule-interval rule))))
	       (months (+ (* 12 year) (1- month))))
    (cl-flet ((month-start (months)
		(calendar-absolute-from-gregorian
		 (list (1+ (% months 12)) 1 (/ months 12)))))
      (pcase (cadr (assq 'FREQ rule))
	("DAILY" (cons (+ first n) (+ first n 1)))
	("WEEKLY" (let ((week (+ (org-caldav--week-start first rule) n)))
		    (cons week (+ week 7))))
	("MONTHLY" (cons (month-start (+ months n)) (month-start (+ months n 1))))
	("YEARLY" (let ((months (+ (* 12 year) n)))
		    (cons (month-start months) (month-start (+ months 12)))))))))

(defun org-caldav--rrule-days (period rule parts)
  "Return the days of PERIOD on which RULE repeats an event.
PERIOD is from `org-caldav--rrule-period', and PARTS is from
`org-caldav--rrule-parts'."
  (let* ((days (seq-filter (lambda (day) (org-caldav--rrule-day-p day rule parts))
			   (number-sequence (car period) (1- (cdr period)))))
	 (positions (alist-get 'BYSETPOS parts))
	 (total (length days))
	 (n 0))
    (if (null positions)
	days
      (seq-filter (lambda (_)
		    (setq n (1+ n))
		    (or (memql n positions) (memql (- n total 1) positions)))
		  days))))

(defun org-caldav--rrule-interval (rule)
  "Return the interval of RULE as (UNIT . NUMBER), or nil if Org has none.
UNIT is `day' or `month'."
  (let ((interval (max 1 (string-to-number (or (cadr (assq 'INTERVAL rule)) "1")))))
    (pcase (cadr (assq 'FREQ rule))
      ("DAILY" (cons 'day interval))
      ("WEEKLY" (cons 'day (* 7 interval)))
      ("MONTHLY" (cons 'month interval))
      ("YEARLY" (cons 'month (* 12 interval))))))

(defun org-caldav--rrule-cycle (rule parts)
  "Return a rule after whose interval the days of RULE are the same again.
PARTS is from `org-caldav--rrule-parts'.  An event on several weekdays
gets one Org repeater for each, with this interval."
  (pcase-let ((`(,_ . ,number) (org-caldav--rrule-interval rule)))
    (pcase (cadr (assq 'FREQ rule))
      ((and "DAILY" (guard (assq 'BYDAY parts)))
       `((FREQ "WEEKLY") (INTERVAL ,(number-to-string (/ (cl-lcm number 7) 7)))))
      ((and "MONTHLY" (guard (assq 'BYMONTH parts)))
       `((FREQ "YEARLY") (INTERVAL ,(number-to-string (/ (cl-lcm number 12) 12)))))
      (_ rule))))

(defun org-caldav--after-interval (day interval)
  "Return the date INTERVAL after DAY, both absolute.
INTERVAL is from `org-caldav--rrule-interval'."
  (pcase-let ((`(,month ,date ,year) (calendar-gregorian-from-absolute day)))
    (if (eq (car interval) 'day)
	(+ day (cdr interval))
      (let* ((months (+ (* 12 year) (1- month) (cdr interval)))
	     (month (1+ (% months 12)))
	     (year (/ months 12)))
	(calendar-absolute-from-gregorian
	 (list month (min date (calendar-last-day-of-month month year)) year))))))

(defun org-caldav--repeater-p (day first rule parts)
  "Return non-nil if an Org repeater on DAY gives only instances of RULE.
The repeater has the interval of `org-caldav--rrule-cycle'.  DAY is one of
the `org-caldav--series-dates' for FIRST and RULE, and PARTS is from
`org-caldav--rrule-parts'."
  (pcase-let ((`(,month ,date ,_) (calendar-gregorian-from-absolute day))
	      (`(,unit . ,number)
	       (org-caldav--rrule-interval (org-caldav--rrule-cycle rule parts))))
    (and (not (or (assq 'BYYEARDAY parts) (assq 'BYWEEKNO parts)))
	 (if (eq unit 'day)
	     (not (or (assq 'BYMONTH parts) (assq 'BYMONTHDAY parts)))
	   (and (not (or (assq 'BYDAY parts) (assq 'BYSETPOS parts)))
		;; Months, or Februaries, have other lengths.
		(or (and (<= date 28)
			 (not (seq-some #'cl-minusp (alist-get 'BYMONTHDAY parts))))
		    (and (= 0 (% number 12)) (/= month 2)))))
	 ;; An event can start on a day that its rule does not have.
	 (or (/= day first)
	     (memql first (org-caldav--rrule-days
			   (org-caldav--rrule-period first rule 0) rule parts))))))

(defun org-caldav--series-dates (first rule limit)
  "Return the dates on which RULE repeats an event that starts on FIRST.
Dates are absolute, and none is after LIMIT, unless it is nil.  FIRST is
always one of them, and counts for the COUNT of RULE."
  (let ((parts (org-caldav--rrule-parts first rule))
	(limit (min (+ first org-caldav--max-days) (or limit most-positive-fixnum)))
	(left (1- (min org-caldav--max-instances
		       (if (assq 'COUNT rule)
			   (org-caldav--rrule-count rule)
			 org-caldav--max-instances))))
	(dates (list first))
	(n 0)
	period)
    (while (and (> left 0)
		(<= (car (setq period (org-caldav--rrule-period first rule n))) limit))
      (dolist (day (org-caldav--rrule-days period rule parts))
	(when (and (> left 0) (< first day) (<= day limit))
	  (push day dates)
	  (setq left (1- left))))
      (setq n (1+ n)))
    (nreverse dates)))

(defun org-caldav--decode-local (date time)
  "Return DATE and TIME as a decoded time without a zone.
DATE is \"DD MM YYYY\", and TIME is \"HH:MM\"."
  (pcase-let ((`(,month ,day ,year) (org-caldav--convert-to-calendar date))
	      (`(,hour ,minute) (mapcar #'string-to-number (split-string time ":"))))
    (list 0 minute hour day month year nil -1 nil)))

(defun org-caldav--first-day (event)
  "Return the date on which EVENT starts in its time zone, as an absolute date."
  (let-alist event
    (if (and .start-t .clock)
	(org-caldav--decoded-day .clock)
      (calendar-absolute-from-gregorian (org-caldav--convert-to-calendar .start-d)))))

(defun org-caldav--series (event limit)
  "Return the instances of EVENT, which repeats, as a list of events.
Each has the dates and the hours of an instance in local time, and also:
  day   Its date in the time zone of EVENT, as an absolute date.
  time  The Lisp time at which it starts, or nil without hours.
LIMIT is as in `org-caldav--series-dates'.

An instance starts when clocks in the time zone of EVENT show the same
hour as for the first one, and lasts as long.  This moves its local hours
while clocks here and there are not on the same side of a change."
  (let-alist event
    (let ((calendar-date-style 'european))
      (if (null .start-t)
	  (let* ((first (org-caldav--first-day event))
		 (more (- (calendar-absolute-from-gregorian
			   (org-caldav--convert-to-calendar (or .end-d .start-d)))
			  first)))
	    (mapcar
	     (lambda (day)
	       (cl-flet ((date (day)
			   (pcase-let ((`(,month ,day ,year)
					(calendar-gregorian-from-absolute day)))
			     (format "%d %d %d" day month year))))
		 `((day . ,day)
		   (start-d . ,(date day))
		   (end-d . ,(date (+ day more))))))
	     (org-caldav--series-dates first .rrule-props limit)))
	(let* ((clock (or .clock (org-caldav--decode-local .start-d .start-t)))
	       (start (org-caldav-ical-encode clock .zone))
	       (length (when .end-t
			 (time-subtract
			  (encode-time (or .dtend-dec
					   (org-caldav--decode-local
					    (or .end-d .start-d) .end-t)))
			  start))))
	  (mapcar
	   (lambda (day)
	     (pcase-let* ((`(,month ,date ,year) (calendar-gregorian-from-absolute day))
			  (time (org-caldav-ical-encode
				 (append (seq-take clock 3) (list date month year nil -1 nil))
				 .zone))
			  (local (decode-time time))
			  (end (when length (decode-time (time-add time length)))))
	       `((day . ,day)
		 (time . ,time)
		 (start-d . ,(org-caldav-ical-date local))
		 (start-t . ,(org-caldav-ical-time local))
		 (end-d . ,(org-caldav-ical-date end))
		 (end-t . ,(org-caldav-ical-time end)))))
	   (org-caldav--series-dates (org-caldav--first-day event)
				     .rrule-props limit)))))))

(defun org-caldav--repeats-p (instance next interval)
  "Return non-nil if an Org repeater of INTERVAL leads from INSTANCE to NEXT.
These are instances whose dates in the time zone of their event are that
far apart.  In local time, this can be different."
  (let-alist (list (cons 'a instance) (cons 'b next))
    (cl-flet ((day (date)
		(calendar-absolute-from-gregorian (org-caldav--convert-to-calendar date))))
      (and (equal .a.start-t .b.start-t)
	   (equal .a.end-t .b.end-t)
	   (equal .b.start-d (or .b.end-d .b.start-d))
	   (= (day .b.start-d)
	      (org-caldav--after-interval (day .a.start-d) interval))))))

(defun org-caldav--split-series (instances interval repeater-p)
  "Return those of INSTANCES that need a timestamp, and those with a repeater.
The value is a cons cell with two lists, the second one a part of the
first.  REPEATER-P is called with an instance, and returns nil if the
repeater of INTERVAL cannot follow it.

Each instance is in a chain with those that a repeater leads to, such as
all Mondays.  The part of a chain that has only right instances up to its
end needs one timestamp with a repeater."
  (let ((last (alist-get 'day (car (last instances))))
	(chains (make-hash-table))
	timestamps repeaters)
    (dolist (instance (reverse instances))
      (let* ((day (alist-get 'day instance))
	     (next-day (org-caldav--after-interval day interval))
	     (next (gethash next-day chains)))
	(when (and (funcall repeater-p instance)
		   (or (> next-day last)
		       (and next (org-caldav--repeats-p instance next interval))))
	  (setq timestamps (delq next timestamps)
		repeaters (delq next repeaters))
	  (push instance repeaters)
	  (puthash day instance chains))
	(push instance timestamps)))
    (cons timestamps repeaters)))

(defun org-caldav--inactive (timestamp)
  "Return TIMESTAMP as an inactive one, which the agenda does not show."
  (subst-char-in-string ?< ?\[ (subst-char-in-string ?> ?\] timestamp)))

(defun org-caldav--event-timestamps (event &optional exceptions exdates own)
  "Return the Org timestamps of EVENT as a list of strings.
EXCEPTIONS are its moved instances, and EXDATES the dates of the canceled
ones.  All are as from `org-caldav-convert-event-or-todo--from-buffer'.

A moved instance counts even if the rule of EVENT does not have it, as
after a change of the rule.  If no instance is left, the only timestamp is
an inactive one with the date of EVENT.

An event that repeats until some time gets one timestamp for each
instance.  One without an end gets a repeater, or several, such as one
for each weekday.  Before its repeater, each weekday has a timestamp for
each instance up to the last one that the repeater would get wrong.  This
is one that was moved or canceled, or that has other local hours because
clocks in the time zone of EVENT change on other days than here.
Instances after `org-caldav--horizon' do not count.

Org has no repeater for some rules, such as one for the third Friday of
each month.  Their instances get timestamps up to that horizon.

If OWN is non-nil, the entry comes from Org.  Its repeater then says how
it repeats, so only EXCEPTIONS and EXDATES count."
  (let-alist event
    (let* ((rule .rrule-props)
	   (bounded (org-caldav--rrule-bounded-p rule))
	   (until (cadr (assq 'UNTIL rule)))
	   (until-day (when until
			(org-caldav--ical-day
			 (org-caldav-ical-date-in-zone until .zone .zone))))
	   (until-time (when (and until .start-t (> (length until) 8))
			 (encode-time (org-caldav-ical-decode until nil .zone))))
	   (changes (append (mapcar (lambda (exception)
				      (cons (org-caldav--ical-day
					     (alist-get 'recurrence-id exception))
					    exception))
				    exceptions)
			    (mapcar (lambda (date) (list (org-caldav--ical-day date)))
				    exdates)))
	   (cycle rule)
	   (day (lambda (instance) (alist-get 'day instance)))
	   (itself (list (cons (cons 'day (org-caldav--first-day event)) event)))
	   timestamps instances repeaters)
      (when (org-caldav--rrule-interval rule)
	(if bounded
	    (setq instances
		  (seq-filter
		   (lambda (instance)
		     (cond (until-time
			    (not (time-less-p until-time (alist-get 'time instance))))
			   (until (<= (funcall day instance) until-day))
			   (t t)))
		   (org-caldav--series event until-day)))
	  (let* ((first (org-caldav--first-day event))
		 (parts (org-caldav--rrule-parts first rule))
		 (interval (org-caldav--rrule-interval
			    (setq cycle (org-caldav--rrule-cycle rule parts))))
		 (by-parts (seq-some (lambda (part)
				       (string-prefix-p "BY" (symbol-name (car part))))
				     rule))
		 (repeater-p (lambda (day)
			       (or (and own (not by-parts))
				   (org-caldav--repeater-p day first rule parts))))
		 (last (apply #'max (1- first) (mapcar #'car changes))))
	    (unless (and own
			 (seq-every-p repeater-p
				      (org-caldav--series-dates
				       first rule (org-caldav--after-interval last interval))))
	      (setq last (max last (org-caldav--horizon))))
	    (let ((split (org-caldav--split-series
			  ;; With one more instance for each repeater.
			  (org-caldav--series
			   event (org-caldav--after-interval last interval))
			  interval
			  (lambda (instance)
			    (let ((day (funcall day instance)))
			      (and (not (assq day changes))
				   (funcall repeater-p day)))))))
	      (setq instances (car split)
		    repeaters (cdr split))))))
      (setq instances
	    (cond ((or .canceled .recurrence-id) nil)
		  ;; Its instances are not days, so the changes tell nothing
		  ;; about them.  Months and minutes have the same letter.
		  ((and rule (null (org-caldav--rrule-interval rule)))
		   (unless (member (cadr (assq 'FREQ rule)) '("MINUTELY" "SECONDLY"))
		     (setq repeaters itself))
		   itself)
		  (t (seq-remove (lambda (instance) (assq (funcall day instance) changes))
				 (or instances itself)))))
      (setq instances
	    (append instances
		    (mapcar (pcase-lambda (`(,day . ,exception)) `((day . ,day) ,@exception))
			    (seq-filter #'cdr changes))))
      (dolist (instance (sort instances (lambda (a b) (< (funcall day a) (funcall day b)))))
	(let-alist instance
	  (push (org-caldav-create-time-range
		 .start-d .start-t .end-d .end-t
		 (unless timestamps (alist-get 'e-type event))
		 (and (memq instance repeaters) cycle))
		timestamps)))
      (or (nreverse timestamps)
	  (list (org-caldav--inactive
		 (org-caldav-create-time-range
		  .start-d .start-t .end-d .end-t .e-type)))))))

(defun org-caldav--canceled-timestamp (timestamps)
  "Return the inactive timestamp in TIMESTAMPS, or nil.
TIMESTAMPS is from `org-caldav--event-timestamps', which returns one if
the event has no instance left."
  (when (string-match "\\[.*" (or (car timestamps) ""))
    (match-string 0 (car timestamps))))

(defun org-caldav--timestamp-lines (regexp)
  "Return where the lines from point on have only timestamps like REGEXP.
The value is (BEG . END) without the space around them, or nil."
  (let ((line (format "[ \t]*\\(%s\\(?:--?-?%s\\)?\\)[ \t]*$" regexp regexp))
	beg end)
    (save-excursion
      (while (and (not (eobp)) (looking-at line))
	(setq beg (or beg (match-beginning 1))
	      end (match-end 1))
	(forward-line)))
    (when beg
      (cons beg end))))

(defun org-caldav--timestamps-place (&optional inactive own dates)
  "Return where the entry at point has the timestamps of its event.
The value is (BEG . END), or nil.  If a sync made them inactive, INACTIVE is
their text.  The import writes them on lines of their own, between the
drawers of the entry and its text.

If OWN is non-nil, the entry comes from Org.  The first active timestamp
in its heading or its text then counts too.

If there is none, the text can also begin with DATES, the first date of the
event as an inactive timestamp.  Another Emacs that syncs the same file, or
the user, wrote it."
  (save-excursion
    (let* ((beg (progn (org-back-to-heading t) (point)))
	   (end (org-entry-end-position))
	   (text (progn (org-end-of-meta-data t) (point)))
	   (first-active
	    (lambda (from to)
	      (goto-char from)
	      (catch 'found
		(while (re-search-forward org-tsr-regexp to t)
		  (let ((place (cons (match-beginning 0) (match-end 0))))
		    ;; It is none in some places, such as source code.
		    (when (save-excursion
			    (goto-char (1+ (car place)))
			    (save-match-data (org-at-timestamp-p)))
		      (goto-char (car place))
		      (beginning-of-line)
		      (throw 'found (or (org-caldav--timestamp-lines org-ts-regexp)
					place)))))))))
      (or (when inactive
	    (goto-char beg)
	    (when (search-forward inactive end t)
	      (cons (match-beginning 0) (match-end 0))))
	  (progn (goto-char text)
		 (org-caldav--timestamp-lines org-ts-regexp))
	  (when own
	    (or (funcall first-active beg (progn (goto-char beg) (line-end-position)))
		(funcall first-active text end)))
	  (progn (goto-char text)
		 (when (and dates
			    (looking-at (format "[ \t]*\\(%s\\)[ \t]*$" (regexp-quote dates))))
		   (cons (match-beginning 1) (match-end 1))))))))

(defconst org-caldav--timestamps-version 3
  "Number that grows when `org-caldav--event-timestamps' gives other results.
The next sync then corrects the timestamps of all imported events.")

(defconst org-caldav--multiget-size 50
  "Number of events to ask the server for in one request.")

(defun org-caldav--zone ()
  "Return what the timestamps of an imported event depend on.
This is a list (VERSION (DAY . OFFSET)...).  VERSION is
`org-caldav--timestamps-version'.  The rest describes the local time
zone, as the days since 1970 on which clocks changed, and their offset
from UTC after it.  Two zones can have the same offset today, such as
London and UTC in winter.

The first DAY is where the description begins, five years ago.  It ends
with next year, like `org-caldav--horizon'.  So a new year changes it."
  (let* ((year (decoded-time-year (decode-time)))
	 (days (mapcar (lambda (year)
			 (/ (time-convert (encode-time 0 0 0 1 1 year t) 'integer) 86400))
		       (list (- year 5) (+ year 2))))
	 (day (car days))
	 offset changes)
    (while (< day (cadr days))
      (let ((now (car (current-time-zone (* 86400 day)))))
	(unless (eql now offset)
	  (push (cons day now) changes)
	  (setq offset now)))
      (setq day (1+ day)))
    (cons org-caldav--timestamps-version (nreverse changes))))

(defun org-caldav--outdated-uids (events)
  "Return the UIDs of EVENTS whose timestamps the sync has to check.
These are the imported ones, if the previous sync was in another time
zone.  An entry that comes from Org keeps the hours that it has there."
  (let ((zone (equal (org-caldav--zone) (car org-caldav-previous-zone)))
	(uids (cdr org-caldav-previous-zone)))
    (unless (or (and zone (null uids))
		(eq org-caldav-sync-changes-to-org 'title-only))
      (seq-filter (lambda (uid)
		    (and (nth 1 (gethash uid (org-caldav--entries)))
			 (or (not zone) (member uid uids))))
		  (mapcar #'car events)))))

(defun org-caldav--temporary-status-p (status)
  "Return non-nil if a later request may get another answer than STATUS."
  (or (memq status '(408 425 429))
      ;; 501 is about a method that the server does not have.
      (and (>= status 500) (/= status 501))))

(defun org-caldav--timestamps-request (asked)
  "Return a request for the event ASKED, as (URL METHOD DATA HEADERS).
If ASKED is a list of UIDs, the request is for all of them."
  (if (stringp asked)
      (list (org-caldav--event-url asked) "GET" nil nil)
    (let* ((url (org-caldav-events-url))
	   ;; Encoded as servers do it, some of which compare the text.
	   (path (mapconcat (lambda (part) (url-hexify-string (url-unhex-string part)))
			    (split-string (url-filename (url-generic-parse-url url)) "/")
			    "/")))
      (list url "REPORT"
	    (concat "<?xml version=\"1.0\" encoding=\"utf-8\" ?>\n"
		    "<C:calendar-multiget xmlns:D=\"DAV:\""
		    " xmlns:C=\"urn:ietf:params:xml:ns:caldav\">"
		    "<D:prop><C:calendar-data/></D:prop>"
		    (mapconcat (lambda (uid)
				 (format "<D:href>%s%s%s</D:href>"
					 path (url-hexify-string uid)
					 org-caldav-uuid-extension))
			       asked "")
		    "</C:calendar-multiget>\n")
	    '(("Depth" . "1") ("Content-type" . "text/xml"))))))

(defun org-caldav--ics-timestamps (ics)
  "Return the timestamps of the event ICS, or what is wrong with it as a string."
  (condition-case err
      (with-temp-buffer
	(set-buffer-multibyte nil)
	(insert (encode-coding-string ics 'utf-8))
	(goto-char (point-min))
	(org-caldav--unfold)
	(let ((event (org-caldav-convert-event-or-todo--from-buffer nil)))
	  (org-caldav--event-timestamps (plist-get event :master)
					(plist-get event :exceptions)
					(plist-get event :exdates))))
    (error (error-message-string err))))

(defun org-caldav--response-timestamps (asked response)
  "Return the timestamps of the events in RESPONSE, as an alist from UID.
RESPONSE is the answer of the server, with its headers, to the
`org-caldav--timestamps-request' for ASKED.

A value is a list of timestamps, nil if the server does not have the
event, or a string that says why there are none.  An event that is
missing in the alist needs a request of its own."
  (let* ((status (if (string-match "\\`HTTP[^ ]* \\([0-9]+\\)" response)
		     (string-to-number (match-string 1 response))
		   0))
	 (failure (format "The server answered with status %d" status)))
    (cond
     ((stringp asked)
      (list (cons asked
		  (cond ((memq status '(404 410)) nil)
			((<= 200 status 299)
			 (org-caldav--ics-timestamps
			  (decode-coding-string
			   (substring response (string-match "BEGIN:VCALENDAR\\|\\'" response))
			   'utf-8)))
			(t failure)))))
     ((= status 207)
      (delq nil
	    (mapcar
	     (lambda (resource)
	       (let-alist resource
		 ;; Only the answer to its own request tells that an event is
		 ;; gone.  It was in the list of the server just before.
		 (when-let* ((uid (org-caldav--href-uid .href))
			     ((not (string-empty-p .calendar-data))))
		   (cons uid (org-caldav--ics-timestamps .calendar-data)))))
	     (ignore-errors (org-caldav--parse-multistatus response)))))
     ;; Requests for each event would not help.
     ((org-caldav--temporary-status-p status)
      (mapcar (lambda (uid) (cons uid failure)) asked)))))

(defun org-caldav--get-timestamps (uids)
  "Return a hash table from each of UIDS to its timestamps.
The values are as in `org-caldav--response-timestamps'."
  (let* ((prepared (plist-get org-caldav--prepared :timestamps))
	 (timestamps (or prepared (make-hash-table :test #'equal)))
	 (ask (lambda (asked)
		(let ((buffer (apply #'org-caldav-url-retrieve-synchronously
				     (org-caldav--timestamps-request asked))))
		  (pcase-dolist (`(,uid . ,value)
				 (org-caldav--response-timestamps
				  asked (with-current-buffer buffer (buffer-string))))
		    (puthash uid value timestamps))
		  (kill-buffer buffer)))))
    (unless prepared
      (mapc ask (seq-partition uids org-caldav--multiget-size)))
    ;; Not every server can answer for several events.
    (mapc ask (org-caldav--missing-timestamps uids timestamps))
    timestamps))

(defun org-caldav--missing-timestamps (uids timestamps)
  "Return those of UIDS that the hash table TIMESTAMPS does not have."
  (seq-filter (lambda (uid) (eq 'missing (gethash uid timestamps 'missing))) uids))

(defun org-caldav--replace-timestamps (marker timestamps &optional inactive dates own)
  "Give the entry at MARKER the TIMESTAMPS, if it has others.
Return non-nil if this changed the entry.  Nothing else in it changes.
INACTIVE, DATES and OWN are as in `org-caldav--timestamps-place'.

An entry without timestamps in that place stays as it is.  But if DATES is
non-nil, because its event changed, it gets them at the start of its text."
  (org-with-point-at marker
    (let ((canceled (org-caldav--canceled-timestamp timestamps))
	  changed place)
      (when (string-match "\\`[A-Z]+: " (or (car timestamps) ""))
	(let* ((keyword (match-string 0 (car timestamps)))
	       (first (pop timestamps)))
	  (forward-line)
	  (cond
	   ((not (and (looking-at-p org-planning-line-re)
		      (re-search-forward (concat keyword org-tsr-regexp-both)
					 (line-end-position) t)))
	    (when dates
	      (push (string-remove-prefix keyword first) timestamps)))
	   ((not (equal (match-string 0) first))
	    (replace-match first t t)
	    (setq changed t)))
	  (goto-char marker)))
      (setq place (if timestamps
		      (org-caldav--timestamps-place inactive own (or dates canceled))
		    (org-caldav--timestamps-place)))
      (cond
       ((null place)
	(when (and timestamps dates)
	  (org-caldav--insert-timestamps timestamps)
	  (setq changed t)))
       ((null timestamps)
	;; The planning line has the only one.
	(when (or dates canceled)
	  (delete-region (progn (goto-char (car place)) (line-beginning-position))
			 (progn (goto-char (cdr place)) (forward-line) (point)))
	  (setq changed t)))
       ((equal timestamps
	       (split-string (buffer-substring-no-properties (car place) (cdr place))
			     "\n" t "[ \t]+")))
       (t
	(goto-char (car place))
	(let* ((indent (buffer-substring (line-beginning-position) (point)))
	       (alone (and (string-blank-p indent)
			   (save-excursion
			     (goto-char (cdr place))
			     (looking-at-p "[ \t]*$"))))
	       (old (delete-and-extract-region (car place) (cdr place))))
	  (if (or alone (null (cdr timestamps)))
	      (insert (string-join timestamps (concat "\n" indent)))
	    ;; A heading or a sentence has no place for several.
	    (insert (org-caldav--inactive old))
	    (org-caldav--insert-timestamps timestamps)))
	(setq changed t)))
      (when dates
	(org-caldav--ensure-blank-line-before-timestamp))
      changed)))

(defun org-caldav--insert-timestamps (timestamps)
  "Insert TIMESTAMPS at the start of the text of the entry at point."
  (org-back-to-heading t)
  (org-end-of-meta-data t)
  ;; Before the end of the last line, so that markers at the next heading stay.
  (when (bolp)
    (backward-char))
  (dolist (timestamp timestamps)
    (insert "\n" (if org-adapt-indentation "  " "") timestamp)))

(defun org-caldav--correct-timestamps (event timestamps)
  "Give the entry of EVENT in Org the TIMESTAMPS, if it has others."
  (let* ((marker (car (gethash (car event) (org-caldav--entries))))
	 (md5 (lambda ()
		(org-with-point-at marker
		  (org-caldav--entry-md5))))
	 (synced (equal (org-caldav-event-md5 event) (funcall md5)))
	 (changed (org-caldav--replace-timestamps
		   marker timestamps
		   (org-with-point-at marker
		     (org-caldav--inactive-timestamps event))))
	 (canceled (org-caldav--canceled-timestamp timestamps)))
    (when (or changed canceled)
      (org-caldav-event-set-inactive event canceled))
    (when changed
      (org-caldav-debug-print
       1 (format "Event UID %s: New timestamps" (car event)))
      ;; A change that the user made in Org still counts as one.
      (when synced
	(org-caldav-event-set-md5 event (funcall md5)))
      (push (list org-caldav-calendar-id (car event) 'new-timestamps 'cal->org)
	    org-caldav-sync-result)
      (when org-caldav-save-buffers
	(marker-buffer marker)))))

(defun org-caldav--update-timestamps ()
  "Correct the timestamps of imported entries after a change of the time zone.
Events that the sync is about to import do not need this.  Without an
answer for some event, the next sync tries it again."
  (let* ((zone (org-caldav--zone))
	 (uids (org-caldav--outdated-uids
		(seq-remove (lambda (event)
			      (memq (org-caldav-event-status event)
				    '(changed-in-cal back-in-cal)))
			    org-caldav-event-list)))
	 ;; An entry can stay after its event is gone.
	 (etags (when uids (org-caldav-get-event-etag-list)))
	 buffers left)
    (when (setq uids (seq-filter (lambda (uid) (assoc uid etags)) uids))
      (org-caldav-debug-print
       1 (format "=== Checking the timestamps of %d events" (length uids)))
      (let ((timestamps (org-caldav--get-timestamps uids)))
	(dolist (uid uids)
	  (condition-case err
	      (pcase (gethash uid timestamps)
		('nil nil)
		((and (pred stringp) failure) (error "%s" failure))
		(value (cl-pushnew
			(org-caldav--atomically
			 (lambda ()
			   (org-caldav--correct-timestamps
			    (org-caldav-search-event uid) value)))
			buffers)))
	    (error
	     (org-caldav-debug-print
	      1 (format "Event UID %s: No new timestamps: %s"
			uid (error-message-string err)))
	     (push uid left)
	     (push (list org-caldav-calendar-id uid 'new-timestamps 'error:cal->org)
		   org-caldav-sync-result)))))
      (dolist (buffer (delq nil buffers))
	(with-current-buffer buffer
	  (let ((inhibit-message t))
	    (save-buffer)))))
    (setq org-caldav-previous-zone
	  (cond ((not (eq org-caldav-sync-changes-to-org 'title-only))
		 (cons zone left))
		;; New events get the hours of this zone, others keep theirs.
		((equal zone (car org-caldav-previous-zone))
		 org-caldav-previous-zone)))))

(defun org-caldav--subseries-base-uid (uid)
  "Extract the base UID from a Google Calendar sub-series UID.
When a recurring event is edited with \"this and following events\",
Google creates sub-series VEVENTs with UIDs like
\"baseUID_R20260210T160000@google.com\".  Returns the base UID
\(e.g., \"baseUID@google.com\"), or nil if UID is not a sub-series."
  (when (string-match "\\(.+\\)_R[0-9]\\{8\\}T[0-9]\\{6\\}\\(@.+\\)" uid)
    (concat (match-string 1 uid) (match-string 2 uid))))

(defun org-caldav-save-sync-state ()
  "Save org-caldav sync database to disk.
See also `org-caldav-save-directory'."
  (with-temp-buffer
    (insert ";;; -*- lexical-binding: t; -*-\n")
    (insert ";; This is the sync state from org-caldav\n;; calendar-id: "
	    org-caldav-calendar-id "\n;; Do not modify this file.\n\n")
    (insert "(setq org-caldav-event-list\n'")
    (let ((print-length nil)
	  (print-level nil))
      (prin1 (delq nil
		   (mapcar (lambda (ev) (unless (eq (org-caldav-event-status ev) 'error) ev))
			   org-caldav-event-list))
	     (current-buffer)))
    (insert ")\n")
    ;; This is just cosmetics.
    (goto-char (point-min))
    (while (re-search-forward ")[^)]" nil t)
      (insert "\n"))
    ;; Save the current value of org-caldav-files
    (insert "(setq org-caldav-previous-files '"
            (let ((print-length nil)
                  (print-level nil))
	            (prin1-to-string org-caldav-files))
      ")\n")
    (insert "(setq org-caldav-previous-zone '"
	    (let ((print-length nil)
		  (print-level nil))
	      (prin1-to-string org-caldav-previous-zone))
	    ")\n")
    ;; Save it.
    (write-region (point-min) (point-max)
		  (org-caldav-sync-state-filename org-caldav-calendar-id)
		  nil 'nomessage)))

(defun org-caldav-load-sync-state ()
  "Load org-caldav sync database from disk."
  (let ((filename (org-caldav-sync-state-filename org-caldav-calendar-id)))
    (when (file-exists-p filename)
      (with-temp-buffer
	(insert-file-contents filename)
	(eval-buffer)))))

(defun org-caldav--call-with-saved-state (function)
  "Call FUNCTION with the sync state on disk in effect.
A global event list would make the next sync resume from it."
  (let ((org-caldav-event-list nil)
	(org-caldav-previous-files nil)
	(org-caldav-previous-zone nil))
    (org-caldav-load-sync-state)
    (funcall function)))

(defun org-caldav-audit-saved-state ()
  "Correct the saved sync state where it takes an event for deleted in Org.
An event whose ID is still in a synced Org file is marked as synced.
This does not contact the server.  A sync finds the deletions anew, so
this is for who inspects the saved state."
  (interactive)
  (let ((corrected 0)
	(gone 0))
    (dolist (calendar (or org-caldav-calendars (list nil)))
      (org-caldav--call-with-calendar
       calendar
       (lambda ()
	 (org-caldav--call-with-saved-state
	  (lambda ()
	    (let ((before corrected))
	      (dolist (event (org-caldav-filter-events 'deleted-in-org))
		(if (org-caldav--id-in-files-p (car event))
		    (progn
		      (org-caldav-event-set-status event 'synced)
		      (cl-incf corrected))
		  (cl-incf gone)))
	      (when (> corrected before)
		;; This is what the state saves as the files of the last sync.
		(let ((org-caldav-files org-caldav-previous-files))
		  (org-caldav-save-sync-state)))))))))
    (message "org-caldav audit: %d event(s) still in Org, now marked as synced, \
and %d deleted in Org."
	     corrected gone)))

(defun org-caldav-sync-state-filename (id)
  "Return filename for saving the sync state of calendar with ID."
  (expand-file-name
   (concat "org-caldav-" (substring (md5 id) 1 8) ".el")
   org-caldav-save-directory))

(defvar org-caldav-sync-results-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map [(tab)] 'forward-button)
    (define-key map [(backtab)] 'backward-button)
    map)
  "Keymap for org-caldav result buffer.")

(defun org-caldav-display-sync-results ()
  "Display results of sync in a buffer."
  (with-current-buffer (get-buffer-create "*org caldav sync result*")
    (setq buffer-read-only nil)
    (erase-buffer)
    (insert "CalDAV Sync finished.\n\n")
    (if (null org-caldav-sync-result)
	(insert "Nothing was done.")
      (insert "== Sync errors: \n\n")
      (org-caldav-sync-result-print-entries
       (org-caldav-sync-result-filter-errors))
      (insert "\n== Successful syncs: \n\n")
      (org-caldav-sync-result-print-entries
       (org-caldav-sync-result-filter-errors t)))
    (if (fboundp 'pop-to-buffer-same-window)
	(pop-to-buffer-same-window (current-buffer))
      (pop-to-buffer (current-buffer)))
    (setq buffer-read-only t)
    (goto-char (point-min))
    (view-mode-enter)
    (use-local-map org-caldav-sync-results-mode-map)))

(defun org-caldav-sync-result-filter-errors (&optional complement)
  "Return items from sync results with errors.
If COMPLEMENT is non-nil, return all item without errors."
  (delq nil
	(mapcar
	 (lambda (x)
	   (if (string-match "^error" (symbol-name (car (last x))))
	       (unless complement x)
	     (when complement x)))
	 org-caldav-sync-result)))

(defun org-caldav-sync-result-print-entries (entries)
  "Helper function to print ENTRIES."
  (if (null entries)
      (insert "None.\n")
    (dolist (entry entries)
      (let ((deleted (or (eq (nth 2 entry) 'deleted-in-org)
			 (eq (nth 2 entry) 'deleted-in-cal))))
	(insert "UID: ")
	(let ((start (point)))
	  (insert (nth 1 entry))
	  (unless deleted
	    (make-button start (point)
             'action (lambda (&rest _ignore)
                       (org-caldav-goto-uid))
             'follow-link t)))
	(when (and (eq org-caldav-show-sync-results 'with-headings)
		   (not deleted))
	  (insert "\n   Title: "
		  (or (org-caldav-get-heading-from-uid (nth 1 entry))
		      "(no title)")))
	(insert "\n   Status: "
		(symbol-name (nth 2 entry))
		"  Action: "
		(symbol-name (nth 3 entry)))
	(when org-caldav-calendars
	  (insert "\n   Calendar: " (car entry)))
	(insert "\n\n")))))

(defun org-caldav-get-heading-from-uid (uid)
  "Get org heading from entry with UID."
  (let ((marker (org-id-find uid t)))
    (if (null marker)
	"(Could not find UID)"
      (with-current-buffer (marker-buffer marker)
	(goto-char (marker-position marker))
	(org-narrow-to-subtree)
	(goto-char (point-min))
	(org-caldav--org-show-subtree)
	(prog1
	    (if (re-search-forward org-complex-heading-regexp nil t)
		(match-string 4)
	      "(Could not find heading)")
	  (widen))))))

(defun org-caldav-goto-uid ()
  "Jump to UID under point."
  (when (button-at (point))
    (beginning-of-line)
    (looking-at "UID: \\(.+\\)$")
    (org-id-goto (match-string 1))))

(defun org-caldav-get-calendar-summary-from-uid (uid)
  "Get summary from UID from calendar."
  (let ((buf (org-caldav-get-event uid))
	(heading ""))
    (when buf
      (with-current-buffer buf
	(goto-char (point-min))
	(when (re-search-forward "^SUMMARY:\\(.*\\)$" nil t)
	  (setq heading (match-string 1)))))
    heading))

(defun org-caldav--datetime-to-colontime (datetime e property &optional default)
  "Extract time part of decoded datetime.
If PROPERTY in event E contains has valuetype \"DATE\" instead of
\"DATE-TIME\", return DEFAULT instead."
  (if (and datetime
             (not (string= 
                   (plist-get (or (org-caldav-ical-attributes e property)
                                  (and (eq property 'DTEND)
                                       (org-caldav-ical-attributes e 'DTSTART)))
                              'VALUE)
                   "DATE")))
      (org-caldav-ical-time datetime)
    default))

(defun org-caldav--event-date-plist (e property zone-map)
  "Helper function for `org-caldav-convert-event-or-todo--from-buffer'.
Extracts datetime-related attributes from PROPERTY of event E and
puts them in a plist."
  (let* ((dt-prop (org-caldav-ical-property e property))
	 (dt-zone (org-caldav-ical-zone
		   (org-caldav-ical-attributes
		    e property)
		   zone-map))
	 (dt-dec (org-caldav-ical-decode dt-prop nil dt-zone)))
    (list 'event-property dt-prop
          'zone (if (string-suffix-p "Z" (or dt-prop "")) t dt-zone)
          'clock (when (> (length dt-prop) 8)
                   (org-caldav-ical-clock dt-prop))
          'decoded dt-dec
          'date (org-caldav-ical-date dt-dec)
          'time (org-caldav--datetime-to-colontime dt-dec e property))))

(defun org-caldav--icalendar--all-todos (icalendar)
  "Return the list of all existing todos in the given ICALENDAR."
  (let ((result '()))
    (mapc (lambda (elt)
            (setq result (append (org-caldav-ical-children elt 'VTODO)
                           result)))
      (nreverse icalendar))
    result))

;; The following is taken from icalendar.el, written by Ulf Jasper.
(defun org-caldav-convert-event-or-todo--from-buffer (is-todo)
  "Convert icalendar event or todo in current buffer.
Returns a plist (:master ALIST :exceptions LIST :exdates LIST).
:master is the main event/todo alist (fed into
`org-caldav-insert-org-event-or-todo').  :exceptions is a list of
alists for VEVENT instances with RECURRENCE-ID (modified single
instances).  :exdates is a list of cancelled-instance date strings.
These dates are in the time zone of the main event, as YYYYMMDD.
When there are no exceptions or exdates those keys are nil.

Without a main event, :master is one of the exceptions."
  (let ((decoded (decode-coding-region (point-min) (point-max) 'utf-8 t)))
    (erase-buffer)
    (set-buffer-multibyte t)
    (setq buffer-file-coding-system 'utf-8)
    (insert decoded))
  (goto-char (point-min))
  (let* ((calendar-date-style 'european)
	 (ical-list (org-caldav-ical-read))
	 (zone-map (org-caldav-ical-timezones ical-list))
         (all-elements (if is-todo
                           (org-caldav--icalendar--all-todos ical-list)
                         (org-caldav-ical-events ical-list)))
         master-element master-zone exceptions-elements exdates recurrence-id)
    ;; Classify VEVENTs: master (no RECURRENCE-ID) vs exception.
    (dolist (e all-elements)
      (if (org-caldav-ical-property e 'RECURRENCE-ID)
          (push e exceptions-elements)
        (setq master-element e)))
    ;; Fall back to first element if no master found.
    (unless master-element
      (setq master-element (car all-elements)))
    (setq master-zone
          (plist-get (org-caldav--event-date-plist master-element 'DTSTART zone-map)
                     'zone))
    (setq recurrence-id
          (lambda (e)
            (org-caldav-ical-date-in-zone
             (org-caldav-ical-property e 'RECURRENCE-ID)
             (org-caldav-ical-zone
              (org-caldav-ical-attributes e 'RECURRENCE-ID) zone-map)
             master-zone)))
    ;; Extract EXDATE from master (may be comma-separated or multiple props).
    (pcase-dolist (`(,name ,params ,value) (nth 2 master-element))
      (when (eq name 'EXDATE)
        (dolist (date (split-string value "," t "[ \t]+"))
          (push (org-caldav-ical-date-in-zone
                 date (org-caldav-ical-zone params zone-map) master-zone)
                exdates))))
    (let ((master-alist
           (when master-element
             (org-caldav-convert-event-or-todo--from-element
              is-todo zone-map master-element)))
          (exception-alists
           (mapcar (lambda (e)
                     (append (org-caldav-convert-event-or-todo--from-element
                              is-todo zone-map e)
                             `((recurrence-id . ,(funcall recurrence-id e)))))
                   (nreverse exceptions-elements))))
      (when (and master-element
                 (org-caldav-ical-property master-element 'RECURRENCE-ID))
        (setf (alist-get 'recurrence-id master-alist)
              (funcall recurrence-id master-element)))
      ;; Some servers cancel an instance in this way.
      (dolist (exception exception-alists)
        (when (alist-get 'canceled exception)
          (push (alist-get 'recurrence-id exception) exdates)))
      (list :master master-alist
            :exceptions (seq-remove (lambda (exception) (alist-get 'canceled exception))
                                    exception-alists)
            :exdates (nreverse exdates)))))

(defun org-caldav-convert-event-or-todo--from-element (is-todo zone-map e)
  "Convert event/todo from icalendar element E.
If IS-TODO, it is a VTODO, else a VEVENT.  Returns an alist of properties
which can be fed into `org-caldav-insert-org-event-or-todo'."
  (let* ((dtstart-plist (org-caldav--event-date-plist e 'DTSTART zone-map))
         (eventdata-alist
          `((start-d . ,(plist-get dtstart-plist 'date))
            (start-t . ,(plist-get dtstart-plist 'time))
            (dtstart-dec . ,(plist-get dtstart-plist 'decoded))
            (clock . ,(plist-get dtstart-plist 'clock))
            (zone . ,(plist-get dtstart-plist 'zone))
            (summary . ,(icalendar--convert-string-for-import
		         (or (org-caldav-ical-property e 'SUMMARY)
		             "No Title")))
            (description . ,(icalendar--convert-string-for-import
		             (or (org-caldav-ical-property e 'DESCRIPTION)
			         "")))
            (rrule-props . ,(org-caldav-ical-split-rule
                             (org-caldav-ical-property e 'RRULE)))
            (rrule . ,(or (org-caldav-ical-property e 'RRULE) ""))
            (attendee-data . ,(org-caldav--extract-attendees e))
            (categories . ,(org-caldav--tags-str-to-list
                            (icalendar--convert-string-for-import
                             (or (org-caldav-ical-property e 'CATEGORIES)
                                 "")))))))
    (if is-todo
        (org-caldav-convert-event-or-todo--todo e zone-map eventdata-alist)
      (org-caldav-convert-event-or-todo--event e zone-map eventdata-alist))))

(defun org-caldav-convert-event-or-todo--event (e zone-map eventdata-alist)
  "Helper function of `org-caldav-event-or-todo' to handle VEVENT."
  (let* ((start-d (cdr (assq 'start-d eventdata-alist)))
         (start-t (cdr (assq 'start-t eventdata-alist)))
         (dtstart-dec (cdr (assq 'dtstart-dec eventdata-alist)))
         (summary (cdr (assq 'summary eventdata-alist)))
         (dtend-plist (org-caldav--event-date-plist e 'DTEND zone-map))
	 (dtend-dec (plist-get dtend-plist 'decoded))
	 (dtend-1-dec (org-caldav-ical-decode
		       (plist-get dtend-plist 'event-property) -1
		       (plist-get dtend-plist 'zone)))
	 e-type
	 (duration (org-caldav-ical-property e 'DURATION)))
    (when (string-match "^\\(?:\\(DL\\|S\\):\s+\\)?\\(.*\\)$" summary)
      (setq e-type (match-string 1 summary))
      (setq summary (match-string 2 summary)))
    (when duration
      (let ((dtend-dec-d (org-caldav-ical-add
			  dtstart-dec
			  (org-caldav-ical-duration duration)))
	    (dtend-1-dec-d (org-caldav-ical-add
			    dtstart-dec
			    (org-caldav-ical-duration duration
							   t))))
	(if (and dtend-dec (not (eq dtend-dec dtend-dec-d)))
	    (message "Inconsistent endtime and duration for %s"
		     summary))
	(setq dtend-dec dtend-dec-d)
	(setq dtend-1-dec dtend-1-dec-d)))
    (let ((end-t (org-caldav--datetime-to-colontime
		  dtend-dec e 'DTEND start-t)))
      ;; Return result
      (append `((component-type . event)
		(end-d
		 . ,(if end-t
			(if dtend-dec
			    (org-caldav-ical-date dtend-dec)
			  start-d)
		      (if dtend-1-dec
			  (org-caldav-ical-date dtend-1-dec)
			start-d)))
		(end-t . ,end-t)
		(dtend-dec . ,(and end-t dtend-dec))
		(canceled . ,(equal "CANCELLED"
				    (upcase (or (org-caldav-ical-property e 'STATUS) ""))))
		(location
		 . ,(icalendar--convert-string-for-import
		     (or (org-caldav-ical-property e 'LOCATION) "")))
		(e-type . ,e-type))
	      eventdata-alist))))

(defun org-caldav-convert-event-or-todo--todo (e zone-map eventdata-alist)
  "Helper function of `org-caldav-event-or-todo' to handle VTODO."
  (let* ((dtdue-plist (org-caldav--event-date-plist e 'DUE zone-map))
	 (dtcomplete-plist (org-caldav--event-date-plist
			    e 'COMPLETED zone-map))
         (percent-complete (org-caldav-ical-property e 'PERCENT-COMPLETE))
         (stat (org-caldav-ical-property e 'STATUS)))
    (unless percent-complete
      (setq percent-complete
        (cond
          ((string= stat "NEEDS-ACTION") "0")
          ((string= stat "IN-PROCESS") "50")
          ((string= stat "COMPLETED") "100")
          (t "0"))))
    (append `((component-type . todo)
	      (due-d . ,(plist-get dtdue-plist 'date))
	      (due-t . ,(plist-get dtdue-plist 'time))
	      (priority . ,(org-caldav-ical-property e 'PRIORITY))
              (percent-complete ., percent-complete)
	      (status . ,stat)
	      (completed-d . ,(plist-get dtcomplete-plist 'date))
	      (completed-t . ,(plist-get dtcomplete-plist 'time)))
	    eventdata-alist)))

;; This is adapted from url-dav.el, written by Bill Perry.
;; This does more error checking on the headers and retries
;; in case of an error.
(defun org-caldav-save-resource (url obj)
  "Save string OBJ as URL using WebDAV.
This switches to OAuth2 if necessary."
  (let* ((counter 0)
         errormessage full-response buffer)
    (while (and (not buffer)
		(< counter org-caldav-retry-attempts))
      (with-current-buffer
          (org-caldav-url-retrieve-synchronously
           url "PUT" obj
           '(("Content-type" . "text/calendar; charset=UTF-8")))
        (goto-char (point-min))
        (if (looking-at "HTTP.*2[0-9][0-9]")
            (setq buffer (current-buffer))
          ;; There was an error putting the resource, try again.
          (when (> org-caldav-debug-level 1)
              (setq full-response (buffer-string)))
          (setq errormessage (buffer-substring (point-min) (line-end-position)))
          (setq counter (1+ counter))
	  (org-caldav-debug-print
	   1 (format "(Try %d) Error when trying to put URL %s: %s"
		     counter url errormessage))
	  (kill-buffer))))
    (if buffer
	(kill-buffer buffer)
      (org-caldav-debug-print
       1
       (format "Failed to put URL %s after %d tries with error %s"
               url org-caldav-retry-attempts errormessage))
      (org-caldav-debug-print
       2
        (format "Full error response:\n %s" full-response)))
    (< counter org-caldav-retry-attempts)))

(defun org-caldav-import-ics-buffer--intern (inbox &optional import-todos)
  "Add ics content in current buffer to INBOX.
See `org-caldav-inbox' for the format of INBOX.

If IMPORT-TODOS, imports vtodos only. Else imports vevents only.

Currently, this function only adds entries, and does not
overwrite existing entries in INBOX, even if the event has an
existing ID.  This behavior may change in future."
  (with-current-buffer (org-caldav-ical-unfolded-buffer (current-buffer))
    (goto-char (point-min))
    (if (save-excursion (re-search-forward "^BEGIN:VCALENDAR\\s-*$" nil t))
        (let* ((calendar-date-style 'european)
               (ical-list (org-caldav-ical-read))
               (event-list (if import-todos
                               (org-caldav--icalendar--all-todos ical-list)
                             (org-caldav-ical-events ical-list)))
               (zone-map (org-caldav-ical-timezones ical-list))
               (nevents (length event-list))
               event)
          (with-current-buffer (find-file-noselect
                                (org-caldav-inbox-file inbox))
            ;; step through all events/appointments
            (while event-list
              (setq event (org-caldav-convert-event-or-todo--from-element
                           import-todos zone-map (car event-list)))
              (setq event-list (cdr event-list))
              (let* ((point-and-level (org-caldav-inbox-point-and-level
                                       inbox event))
                     (point (or (car point-and-level) (point-max)))
                     (level (or (cdr point-and-level) 1)))
                (goto-char point)
                (org-caldav-insert-org-event-or-todo
                 (append event `((uid . nil) (level . ,level))))
                (org-caldav-debug-print
                 1 (format "Added %d entries to %s"
                           nevents (org-caldav-inbox-file inbox)))))))
      (message "Current buffer does not contain iCalendar contents!"))))

;;;###autoload
(defun org-caldav-convert-ics-to-datetree ()
  "Convert ics content in current buffer to Org datetree format.
Output is displayed in the buffer *org-caldav-convert-ics-to-datetree*."
  (interactive)
  (let* ((tmp-file (make-temp-file "org-caldav"))
         (tmp-buf (find-file-noselect tmp-file))
         (output-buffer (get-buffer-create
                         "*org-caldav-convert-ics-to-datetree*")))
    (unwind-protect
        (progn
          (with-current-buffer tmp-buf (org-mode))
          (org-caldav-import-ics-buffer--intern `(file+olp+datetree ,tmp-file))
          (when org-caldav-sync-todo
            (org-caldav-import-ics-buffer--intern `(file+olp+datetree ,tmp-file) t))
          (let ((contents (with-current-buffer tmp-buf (buffer-string))))
            (with-current-buffer output-buffer
              (unless (eq major-mode 'org-mode) (org-mode))
              (erase-buffer)
              (insert contents)))
          (pop-to-buffer output-buffer))
      (when (buffer-live-p tmp-buf)
        (with-current-buffer tmp-buf (set-buffer-modified-p nil))
        (kill-buffer tmp-buf))
      (when (file-exists-p tmp-file) (delete-file tmp-file)))))

;;;###autoload
(defun org-caldav-import-ics-buffer-to-org ()
  "Add ics content in current buffer to `org-caldav-inbox'."
  (interactive)
  (org-caldav-import-ics-buffer--intern org-caldav-inbox)
  (when org-caldav-sync-todo
    (org-caldav-import-ics-buffer--intern org-caldav-inbox t)))

;;;###autoload
(defun org-caldav-import-ics-to-org (path)
  "Add ics content in PATH to `org-caldav-inbox'."
  (interactive "f")
  (with-temp-buffer
    (insert-file-contents path)
    (org-caldav-import-ics-buffer-to-org)))

(provide 'org-caldav)

;;; org-caldav.el ends here
