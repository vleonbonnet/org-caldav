;;; org-caldav-request-test.el --- Tests of requests left without an answer  -*- lexical-binding: t; -*-
;; Copyright, authorship, license: see org-caldav.el.

;; These need no CalDAV server.  Run them from the org-caldav directory:
;;   emacs -Q --batch -L . -l org-caldav-request-test.el -f ert-run-tests-batch-and-exit

(require 'ert)
(require 'cl-lib)
(require 'org-caldav)

(defmacro org-caldav-request-test-with-server (answer &rest body)
  "Run BODY with `org-caldav-url' at a local server sending ANSWER, or nothing if nil.
In BODY, `requests' counts the requests received, and `clients' lists
the connections."
  (declare (indent 1) (debug t))
  `(let* ((requests 0)
	  (clients nil)
	  (server (make-network-process
		   :name "org-caldav-request-test" :server t :host "127.0.0.1" :service t
		   :family 'ipv4 :noquery t
		   :filter (lambda (process _text)
			     (cl-incf requests)
			     (cl-pushnew process clients)
			     (when-let* ((answer ,answer))
			       (process-send-string process answer)))))
	  (org-caldav-url (format "http://127.0.0.1:%d" (process-contact server :service)))
	  (org-caldav-calendar-id "test")
	  (org-caldav-request-timeout 0.5)
	  (org-caldav-debug-level nil)
	  (url-proxy-services nil))
     (ignore requests clients)
     (unwind-protect
	 (progn ,@body)
       (mapc #'delete-process clients)
       (delete-process server))))

(defun org-caldav-request-test-connections ()
  "Return the buffers of the requests to the test server."
  (seq-filter (lambda (buffer) (string-prefix-p " *http 127.0.0.1" (buffer-name buffer)))
	      (buffer-list)))

(ert-deftest org-caldav-request-answered ()
  "An answer is returned, as without a limit."
  (org-caldav-request-test-with-server "HTTP/1.1 200 OK\r\nContent-Length: 2\r\n\r\nhi"
    (let ((buffer (org-caldav-url-retrieve-synchronously (org-caldav-events-url))))
      (should (with-current-buffer buffer
		(goto-char (point-min))
		(looking-at "HTTP/1.1 200")))
      (kill-buffer buffer))))

(ert-deftest org-caldav-request-unanswered ()
  "A request without an answer fails at the limit, and its connection is closed."
  (org-caldav-request-test-with-server nil
    (let ((start (float-time)))
      (should-error (org-caldav-url-retrieve-synchronously (org-caldav-events-url))
		    :type 'org-caldav-no-answer)
      (should (< 0.4 (- (float-time) start) 2))
      (should (= requests 1))
      (should-not (org-caldav-request-test-connections)))
    ;; Outside of a sync, the next request is sent all the same.
    (should-error (org-caldav-url-retrieve-synchronously (org-caldav-events-url))
		  :type 'org-caldav-no-answer)
    (should (= requests 2))))

(ert-deftest org-caldav-request-connection-gone ()
  "A request whose connection is gone, which no answer can end, fails at the limit."
  (org-caldav-request-test-with-server nil
    (run-at-time 0.1 nil
		 (lambda ()
		   (dolist (buffer (org-caldav-request-test-connections))
		     (when-let* ((process (get-buffer-process buffer)))
		       (set-process-sentinel process #'ignore)
		       (delete-process process)))))
    (with-timeout (5 (ert-fail "Still waiting"))
      (should-error (org-caldav-url-retrieve-synchronously (org-caldav-events-url))
		    :type 'org-caldav-no-answer))))

(ert-deftest org-caldav-request-unanswered-ends-sync ()
  "A sync waits once for a server that does not answer, and changes nothing."
  (let* ((directory (file-name-as-directory (make-temp-file "org-caldav-request" t)))
	 (inbox (expand-file-name "inbox.org" directory))
	 (text "* Meeting\n:PROPERTIES:\n:ID: one\n:END:\n<2030-01-01 Tue 10:00-11:00>\n")
	 (org-caldav-inbox inbox)
	 (org-caldav-files nil)
	 (org-caldav-save-directory directory)
	 (org-caldav-backup-file nil)
	 (org-caldav-delete-org-entries 'always)
	 (org-caldav-delete-calendar-entries 'always)
	 (org-id-locations-file (expand-file-name "ids" directory))
	 (org-id-locations nil)
	 (org-id-files nil)
	 (org-agenda-files nil)
	 (org-caldav-event-list nil))
    (unwind-protect
	(progn
	  (write-region text nil inbox nil 'silent)
	  (dolist (org-caldav--connection-verified '(nil t))
	    (org-caldav-request-test-with-server nil
	      (let ((start (float-time)))
		(should-error (org-caldav-sync-calendar) :type 'org-caldav-no-answer)
		(should (= requests 1))
		(should (< (- (float-time) start) 3)))))
	  (should-not org-caldav--unanswered)
	  (should-not (directory-files directory nil "\\`org-caldav-.*\\.el\\'"))
	  (should (equal text (with-temp-buffer (insert-file-contents inbox) (buffer-string)))))
      (when-let* ((buffer (find-buffer-visiting inbox)))
	(with-current-buffer buffer (set-buffer-modified-p nil))
	(kill-buffer buffer))
      (delete-directory directory t))))

(ert-deftest org-caldav-request-unanswered-delete ()
  "Events whose deletion got no answer stay to be deleted."
  (org-caldav-request-test-with-server nil
    (let ((org-caldav-event-list nil)
	  (org-caldav-sync-result nil)
	  (org-caldav-delete-calendar-entries 'always)
	  (org-caldav--unanswered (list nil)))
      (org-caldav-add-event "one" nil "etag" nil 'deleted-in-org)
      (org-caldav-add-event "two" nil "etag" nil 'deleted-in-org)
      (cl-letf (((symbol-function 'org-caldav-get-calendar-summary-from-uid) (lambda (_uid) "Event")))
	(should-error (org-caldav-update-events-in-cal nil) :type 'org-caldav-no-answer))
      (should (= requests 1))
      (should-not org-caldav-sync-result)
      (should (= 2 (length (org-caldav-filter-events 'deleted-in-org)))))))

(provide 'org-caldav-request-test)
;;; org-caldav-request-test.el ends here
