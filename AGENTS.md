# AGENTS.md - org-caldav

A fork of dengste/org-caldav, which syncs Org files with a CalDAV calendar. `FORK.org` says what the fork adds and why: read the section of what you change first.

## Commands

- While working: `emacs -Q --batch -L . -l org-caldav-deletions-test.el --eval '(ert-run-tests-batch-and-exit "REGEXP")'`, or the same with another test file.
- Before merging: all tests of `org-caldav-background-test.el`, `org-caldav-deletions-test.el`, `org-caldav-request-test.el` and `org-caldav-ical-test.el`. They bring their own server. The first two need curl.

## Boundaries

- WARNING: `org-caldav-tests.el` deletes every event of the calendars `test1` and `test2` at `org-caldav-url`. Run it only on a throwaway server.
- Keep private data out of commits, tests and documents: the fork is public.

## Conventions

- Delete events or Org entries only in `org-caldav-update-events-in-cal` and `org-caldav-update-events-in-org`, which run after `org-caldav--check-deletions`.
- Inside a background sync, ask the server only through `org-caldav-url-retrieve-synchronously`, and send nothing before both sides are applied.
- Give a behavior that not every user wants an option, whose default is the behavior of upstream. Describe it in `FORK.org`.
- Commit each feature or fix alone, with its tests, on the branch `feat/attendee-properties`.
