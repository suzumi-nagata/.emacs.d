;;; init-gcal.el --- One-way Google Calendar mirror for org-agenda -*- lexical-binding: t; -*-
;;; Commentary:
;; Google's "secret address in iCal format" is a read-only feed, so this
;; mirrors it into an org file inside `org-agenda-directory'.  Events become
;; ordinary org headings with active timestamps; recurring events are expanded
;; for a rolling window, with overrides and cancellations handled.
;;
;; Configure the feed by setting `my/gcal-ics-url', or (preferred) by putting
;; the URL on the first line of `my/gcal-ics-url-file' so the secret stays out
;; of version control.  Nothing is ever written back to Google.
;;
;; Refresh manually with M-x my/gcal-refresh.  With `my/gcal-auto-refresh'
;; non-nil, the mirror is refreshed on idle at startup and checked periodically.
;;
;; This relies on the recurrence and time zone support in Emacs 31's
;; `diary-icalendar' library.
;;; Code:

(require 'diary-icalendar nil t)
(require 'url)
(require 'seq)
(require 'subr-x)

(defgroup my/gcal nil
  "One-way mirror of a Google Calendar iCal feed."
  :group 'org)

(defcustom my/gcal-ics-url nil
  "Private iCal URL for the Google Calendar feed.
Prefer `my/gcal-ics-url-file' so the secret stays out of version control.
The feed is read-only; this configuration never writes back to Google."
  :type '(choice (const :tag "Use URL file" nil) string)
  :group 'my/gcal)

(defcustom my/gcal-ics-url-file (expand-file-name "~/.config/emacs/gcal-ics-url")
  "File whose first non-empty line is the private Google Calendar iCal URL."
  :type 'file
  :group 'my/gcal)

(defcustom my/gcal-org-file
  (expand-file-name "gcal.org"
                    (or (bound-and-true-p org-agenda-directory)
                        "~/Org/agenda/"))
  "Org file regenerated from the Google Calendar feed."
  :type 'file
  :group 'my/gcal)

(defcustom my/gcal-ics-cache-file (expand-file-name "~/.cache/emacs/gcal.ics")
  "Where to keep the last downloaded iCalendar feed."
  :type 'file
  :group 'my/gcal)

(defcustom my/gcal-past-days 30
  "How many days into the past to expand recurring events."
  :type 'integer
  :group 'my/gcal)

(defcustom my/gcal-future-days 365
  "How many days into the future to expand recurring events."
  :type 'integer
  :group 'my/gcal)

(defcustom my/gcal-refresh-interval (* 6 60 60)
  "Seconds between automatic refreshes of the mirror."
  :type 'integer
  :group 'my/gcal)

(defcustom my/gcal-auto-refresh t
  "Whether to refresh the mirror periodically."
  :type 'boolean
  :group 'my/gcal)

(defvar my/gcal--refreshing nil
  "Non-nil while a refresh is in progress.")

(defun my/gcal--ics-url ()
  "Return the configured iCal URL, or nil."
  (or (and (stringp my/gcal-ics-url)
           (not (string-empty-p (string-trim my/gcal-ics-url)))
           (string-trim my/gcal-ics-url))
      (and (file-readable-p my/gcal-ics-url-file)
           (with-temp-buffer
             (insert-file-contents my/gcal-ics-url-file)
             (let ((url (string-trim
                         (or (car (split-string (buffer-string) "\n" t)) ""))))
               (unless (string-empty-p url) url))))))

;;; iCalendar helpers

(defun my/gcal--prop-node (event type)
  "Return EVENT's first property node of TYPE."
  (icalendar-ast-node-first-child-of type event))

(defun my/gcal--prop (event type)
  "Return EVENT's TYPE property value, unwrapping AST nodes."
  (let ((node (my/gcal--prop-node event type)))
    (when node
      (let ((value (icalendar-ast-node-value node)))
        (if (and value (icalendar-ast-node-p value))
            (icalendar-ast-node-value value)
          value)))))

(defun my/gcal--date-p (dt)
  "Non-nil when DT is an `icalendar-date' (MONTH DAY YEAR)."
  (and (listp dt) (= (length dt) 3)))

(defun my/gcal--dt-to-time (dt)
  "Convert icalendar DT to an Emacs time value in local time."
  (let ((local (icalendar-date/time-to-local dt)))
    (if (my/gcal--date-p local)
        (encode-time 0 0 0 (nth 1 local) (nth 0 local) (nth 2 local) nil nil nil)
      (apply #'encode-time local))))

(defun my/gcal--key (dt)
  "Return a comparison key for DT, ignoring time zone representation."
  (format-time-string "%Y%m%dT%H%M" (my/gcal--dt-to-time dt)))

(defun my/gcal--tzid (event)
  "Return EVENT's DTSTART TZID, if any."
  (let* ((node (my/gcal--prop-node event 'icalendar-dtstart))
         (tz-node (and node
                       (icalendar-ast-node-first-child-of
                        'icalendar-tzidparam node))))
    (when tz-node
      (let ((value (icalendar-ast-node-value tz-node)))
        (if (and value (icalendar-ast-node-p value))
            (icalendar-ast-node-value value)
          value)))))

(defun my/gcal--duration (event)
  "Return EVENT's duration as an `icalendar-dur-value', or nil."
  (let ((start (icalendar-component-dtstart event))
        (end (icalendar-component-dtend event)))
    (when (and start end)
      (icalendar-duration-between start end))))

(defun my/gcal--bounds ()
  "Return (LO-TIME HI-TIME LO-DT HI-DT LO-DATE HI-DATE)."
  (let* ((now (current-time))
         (lo (time-subtract now (days-to-time my/gcal-past-days)))
         (hi (time-add now (days-to-time my/gcal-future-days)))
         (lo-dt (decode-time lo))
         (hi-dt (decode-time hi)))
    (list lo hi lo-dt hi-dt
          (list (decoded-time-month lo-dt) (decoded-time-day lo-dt)
                (decoded-time-year lo-dt))
          (list (decoded-time-month hi-dt) (decoded-time-day hi-dt)
                (decoded-time-year hi-dt)))))

(defun my/gcal--occurrences (event index lo hi lo-date hi-date)
  "Return (START END) pairs for EVENT inside the window.
LO and HI are decoded times for timed events; LO-DATE and HI-DATE are
`icalendar-date' values for all-day events."
  (let* ((start (icalendar-component-dtstart event))
         (recurring (or (my/gcal--prop-node event 'icalendar-rrule)
                        (my/gcal--prop-node event 'icalendar-rdate)))
         (tz (let ((tzid (my/gcal--tzid event)))
               (and tzid (icalendar-index-get index :tzid tzid))))
         (duration (my/gcal--duration event)))
    (if (not recurring)
        (list (list start (or (icalendar-component-dtend event) start)))
      (let* ((rrule (my/gcal--prop event 'icalendar-rrule))
             (count (and rrule (icalendar-rrule-count rrule)))
             ;; `icalendar-recur-recurrences-in-window' returns a circular
             ;; list for some COUNT rules in Emacs 31, so expand those exactly.
             (starts (if count
                         (icalendar-recur-recurrences-to-count event tz)
                       (mapcar #'car
                               (icalendar-recur-recurrences-in-window-w/end-times
                                (if (my/gcal--date-p start) lo-date lo)
                                (if (my/gcal--date-p start) hi-date hi)
                                event tz)))))
        (mapcar (lambda (s)
                  (list s (if duration
                              (icalendar-date/time-add-duration s duration tz)
                            s)))
                starts)))))

(defun my/gcal--in-window-p (start end lo hi)
  "Non-nil when the event from START to END intersects [LO, HI]."
  (let ((s (my/gcal--dt-to-time start))
        (e (my/gcal--dt-to-time end)))
    (and (not (time-less-p hi s))
         (not (time-less-p e lo)))))

(defun my/gcal--cancelled-p (event)
  "Non-nil when EVENT has STATUS:CANCELLED."
  (equal "CANCELLED" (my/gcal--prop event 'icalendar-status)))

(defun my/gcal--record (event start end &optional recurring)
  "Build a record for EVENT occurring from START to END."
  (list :start start :end end
        :summary (or (icalendar-component-summary event) "(no title)")
        :location (my/gcal--prop event 'icalendar-location)
        :description (icalendar-component-description event)
        :uid (or (icalendar-component-uid event) "")
        :recurring recurring))

(defun my/gcal--collect (ics-file)
  "Parse ICS-FILE and return a list of event records."
  (with-temp-buffer
    (insert-file-contents ics-file)
    (set-buffer-multibyte t)
    (let* ((parsed (icalendar-parse-and-index (current-buffer)))
           (vcal (car parsed))
           (index (cadr parsed))
           (events (seq-filter #'icalendar-vevent-component-p
                               (icalendar-ast-node-children vcal)))
           (overrides (make-hash-table :test 'equal))
           (records nil)
           (bounds (my/gcal--bounds))
           (lo-time (nth 0 bounds)) (hi-time (nth 1 bounds))
           (lo-dt (nth 2 bounds)) (hi-dt (nth 3 bounds))
           (lo-date (nth 4 bounds)) (hi-date (nth 5 bounds)))
      ;; Group recurrence overrides by UID.
      (dolist (event events)
        (let ((rid (my/gcal--prop event 'icalendar-recurrence-id)))
          (when rid
            (push (list :rid rid :event event)
                  (gethash (icalendar-component-uid event) overrides)))))
      ;; Recurring masters and one-off events.
      (dolist (event events)
        (unless (or (my/gcal--cancelled-p event)
                    (my/gcal--prop event 'icalendar-recurrence-id))
          (condition-case err
              (let* ((uid (icalendar-component-uid event))
                     (ovs (gethash uid overrides))
                     (rid-keys (mapcar (lambda (o)
                                         (my/gcal--key (plist-get o :rid)))
                                       ovs))
                     (recurring (or (my/gcal--prop-node event 'icalendar-rrule)
                                    (my/gcal--prop-node event 'icalendar-rdate)))
                     (occurrences
                      (my/gcal--occurrences event index lo-dt hi-dt
                                            lo-date hi-date)))
                (dolist (occurrence occurrences)
                  (unless (member (my/gcal--key (car occurrence)) rid-keys)
                    (when (my/gcal--in-window-p (car occurrence)
                                                (cadr occurrence)
                                                lo-time hi-time)
                      (push (my/gcal--record event (car occurrence)
                                             (cadr occurrence) recurring)
                            records)))))
            (error
             (message "Google Calendar: skipping %s: %s"
                      (icalendar-component-summary event)
                      (error-message-string err))))))
      ;; Moved instances (overrides), unless cancelled.
      (maphash
       (lambda (_uid ovs)
         (dolist (o ovs)
           (condition-case err
               (let* ((event (plist-get o :event))
                      (start (icalendar-component-dtstart event))
                      (end (or (icalendar-component-dtend event) start)))
                 (unless (my/gcal--cancelled-p event)
                   (when (my/gcal--in-window-p start end lo-time hi-time)
                     (push (my/gcal--record event start end t) records))))
             (error
              (message "Google Calendar: skipping override %s: %s"
                       (icalendar-component-summary (plist-get o :event))
                       (error-message-string err))))))
       overrides)
      records)))

;;; Rendering

(defun my/gcal--clean (string)
  "Collapse newlines in STRING so it fits on one org line."
  (when string
    (string-trim (replace-regexp-in-string "[\r\n]+" " " string))))

(defun my/gcal--clean-description (string)
  "Sanitize STRING for use inside a drawer."
  (when string
    (string-trim
     (mapconcat
      (lambda (line)
        (if (or (string-match-p "\\`[ \t]*:[A-Za-z0-9_-]+:[ \t]*\\'" line)
                (string-match-p "\\`\\*+ " line))
            (concat " " line)
          line))
      (split-string (replace-regexp-in-string "\r" "" string) "\n")
      "\n"))))

(defun my/gcal--timestamp (start end)
  "Format START and END as an org timestamp."
  (let* ((s (icalendar-date/time-to-local start))
         (e (icalendar-date/time-to-local end))
         (s-time (my/gcal--dt-to-time s))
         (e-time (my/gcal--dt-to-time e)))
    (if (my/gcal--date-p s)
        (let* ((last (time-subtract e-time 86400))
               (start-date (format-time-string "%Y-%m-%d %a" s-time))
               (last-date (format-time-string "%Y-%m-%d %a" last)))
          (if (string= start-date last-date)
              (format "<%s>" start-date)
            (format "<%s>--<%s>" start-date last-date)))
      (cond
       ((time-equal-p s-time e-time)
        (format "<%s>" (format-time-string "%Y-%m-%d %a %H:%M" s-time)))
       ((string= (format-time-string "%Y-%m-%d" s-time)
                 (format-time-string "%Y-%m-%d" e-time))
        (format "<%s-%s>"
                (format-time-string "%Y-%m-%d %a %H:%M" s-time)
                (format-time-string "%H:%M" e-time)))
       (t
        (format "<%s>--<%s>"
                (format-time-string "%Y-%m-%d %a %H:%M" s-time)
                (format-time-string "%Y-%m-%d %a %H:%M" e-time)))))))

(defun my/gcal--insert-record (record)
  "Insert RECORD as an org entry."
  (insert "* " (my/gcal--clean (plist-get record :summary)) "\n")
  (insert ":PROPERTIES:\n")
  (insert ":GCAL-UID: " (my/gcal--clean (plist-get record :uid)) "\n")
  (let ((location (my/gcal--clean (plist-get record :location))))
    (when (and location (not (string-empty-p location)))
      (insert ":LOCATION: " location "\n")))
  (insert ":END:\n")
  (insert (my/gcal--timestamp (plist-get record :start)
                              (plist-get record :end))
          "\n")
  (let ((description (my/gcal--clean-description
                      (plist-get record :description))))
    (when (and description (not (string-empty-p description)))
      (insert ":GCAL:\n" description "\n:END:\n")))
  (insert "\n"))

(defun my/gcal--convert (ics-file org-file)
  "Convert ICS-FILE to ORG-FILE.  Return the number of entries written."
  (let* ((records (my/gcal--collect ics-file))
         (sorted
          (sort records
                (lambda (a b)
                  (let ((ta (my/gcal--dt-to-time (plist-get a :start)))
                        (tb (my/gcal--dt-to-time (plist-get b :start))))
                    (if (time-equal-p ta tb)
                        (string< (plist-get a :summary)
                                 (plist-get b :summary))
                      (time-less-p ta tb))))))
         (content
          (with-temp-buffer
            (insert "#+TITLE: Google Calendar mirror\n")
            (insert "#+FILETAGS: :gcal:\n")
            (insert "# This file is generated by `my/gcal-refresh'.\n")
            (insert "# Do not edit it; changes are overwritten on refresh.\n\n")
            (dolist (record sorted)
              (my/gcal--insert-record record))
            (buffer-string))))
    (with-temp-file org-file
      (insert content))
    (length sorted)))

;;; Refresh

(defun my/gcal--valid-ics-p (file)
  "Non-nil when FILE looks like an iCalendar feed."
  (with-temp-buffer
    (insert-file-contents file)
    (goto-char (point-min))
    (re-search-forward "^BEGIN:VCALENDAR" nil t)))

(defun my/gcal--register-agenda-file ()
  "Add `my/gcal-org-file' to `org-agenda-files' when possible."
  (when (and (boundp 'org-agenda-files)
             (listp org-agenda-files)
             (file-exists-p my/gcal-org-file)
             (not (member my/gcal-org-file org-agenda-files)))
    (add-to-list 'org-agenda-files my/gcal-org-file)))

(defun my/gcal--stale-p ()
  "Non-nil when the mirror is older than `my/gcal-refresh-interval'."
  (let ((attrs (file-attributes my/gcal-org-file)))
    (or (null attrs)
        (time-less-p
         (time-add (file-attribute-modification-time attrs)
                   my/gcal-refresh-interval)
         (current-time)))))

(defun my/gcal--download (url file)
  "Download URL to FILE, giving up after 30 seconds."
  (let ((buffer (url-retrieve-synchronously url t nil 30)))
    (unless buffer
      (error "Timed out downloading calendar feed"))
    (unwind-protect
        (with-current-buffer buffer
          (unless (and (boundp 'url-http-response-status)
                       (integerp url-http-response-status)
                       (<= 200 url-http-response-status 299))
            (error "HTTP %s downloading calendar feed"
                   (if (boundp 'url-http-response-status)
                       url-http-response-status
                     "error")))
          (goto-char (point-min))
          (unless (re-search-forward "^$" nil t)
            (error "Malformed HTTP response"))
          (forward-char)
          (let ((coding-system-for-write 'utf-8-unix))
            (write-region (point) (point-max) file nil 'silent)))
      (kill-buffer buffer))))

(defun my/gcal-refresh (&optional quiet)
  "Download the Google Calendar feed and regenerate `my/gcal-org-file'.
When QUIET is non-nil, suppress the success message."
  (interactive)
  (unless (fboundp 'icalendar-parse-and-index)
    (user-error "Google Calendar mirror requires Emacs 31 or newer"))
  (if my/gcal--refreshing
      (unless quiet
        (message "Google Calendar refresh already in progress"))
    (let* ((my/gcal--refreshing t)
           (url (my/gcal--ics-url)))
      (unless url
        (user-error "Set `my/gcal-ics-url' or put the URL in %s"
                    my/gcal-ics-url-file))
      (condition-case err
          (progn
            (make-directory (file-name-directory my/gcal-ics-cache-file) t)
            (make-directory (file-name-directory my/gcal-org-file) t)
            (unless quiet
              (message "Google Calendar: downloading feed..."))
            (my/gcal--download url my/gcal-ics-cache-file)
            (ignore-errors
              (set-file-modes my/gcal-ics-cache-file #o600))
            (unless (my/gcal--valid-ics-p my/gcal-ics-cache-file)
              (error "Downloaded data is not an iCalendar feed"))
            (let ((count (my/gcal--convert my/gcal-ics-cache-file
                                            my/gcal-org-file)))
              (my/gcal--register-agenda-file)
              (when (buffer-live-p (get-file-buffer my/gcal-org-file))
                (with-current-buffer (get-file-buffer my/gcal-org-file)
                  (revert-buffer t t t)))
              (unless quiet
                (message "Google Calendar: mirrored %d entries" count))))
        (error
         (message "Google Calendar refresh failed: %s"
                  (error-message-string err)))))))

(defun my/gcal-maybe-refresh ()
  "Refresh the mirror when it is stale and auto refresh is enabled."
  (condition-case err
      (when (and my/gcal-auto-refresh
                 (my/gcal--ics-url)
                 (my/gcal--stale-p))
        (my/gcal-refresh t))
    (error
     (message "Google Calendar auto-refresh failed: %s"
              (error-message-string err)))))

(when (and my/gcal-auto-refresh
           (fboundp 'icalendar-parse-and-index)
           (not noninteractive))
  (run-with-idle-timer 5 nil #'my/gcal-maybe-refresh)
  (run-with-timer 900 900 #'my/gcal-maybe-refresh))

(provide 'init-gcal)
;;; init-gcal.el ends here
