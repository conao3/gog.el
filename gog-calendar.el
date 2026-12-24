;;; gog-calendar.el --- Google Calendar through the gog CLI  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Naoya Yamashita

;; Author: Naoya Yamashita <conao3@gmail.com>
;; URL: https://github.com/conao3/gog.el

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; `gog-calendar' lists the events of every calendar of every account
;; for a week, one heading per day.  Events can be created, changed,
;; deleted and answered from the list.

;;; Code:

(require 'gog)
(require 'calendar)
(require 'org)
(require 'hl-line)

(defvar org-time-was-given)
(defvar org-read-date-final-answer)

(defcustom gog-calendar-days 7
  "Number of days that the calendar buffer shows."
  :type 'natnum
  :group 'gog)

(defcustom gog-calendar-default-account nil
  "Account that new events go to, as a gog alias or address.
When nil, ask for the account each time."
  :type '(choice (const :tag "Ask" nil) string)
  :group 'gog)

(defcustom gog-calendar-max-events 250
  "Number of events that one page of a calendar request reads."
  :type 'natnum
  :group 'gog)

(defcustom gog-calendar-timezone nil
  "Default IANA time zone for timed events, such as \"Asia/Tokyo\".
When nil, detect the local IANA time zone from `TZ' or `/etc/localtime'."
  :type '(choice (const :tag "Detect local time zone" nil) string)
  :group 'gog)

(defface gog-calendar-date
  '((t :inherit (bold font-lock-function-name-face)))
  "Face for the date headings of the calendar buffer."
  :group 'gog)

(defface gog-calendar-weekend
  '((t :inherit (bold font-lock-builtin-face)))
  "Face for the headings of Saturdays and Sundays."
  :group 'gog)

(defface gog-calendar-today
  '((t :inherit (highlight gog-calendar-date) :extend t))
  "Face for the heading of today in the calendar buffer."
  :group 'gog)

(defface gog-calendar-time
  '((t :inherit font-lock-constant-face))
  "Face for the time of an event."
  :group 'gog)

(defface gog-calendar-calendar
  '((t :inherit font-lock-variable-name-face))
  "Face for the calendar name of an event."
  :group 'gog)

(defface gog-calendar-location
  '((t :inherit shadow))
  "Face for the location of an event."
  :group 'gog)

(defface gog-calendar-past
  '((t :inherit shadow))
  "Face for events that have ended."
  :group 'gog)

;; The declined face only adds a line, so it combines with the other faces.
(defface gog-calendar-declined
  '((t :strike-through t))
  "Face for the title of an event whose invitation you declined."
  :group 'gog)

(defface gog-calendar-needs-action
  '((t :inherit warning))
  "Face for the mark of an invitation that waits for your answer."
  :group 'gog)

(defface gog-calendar-now
  '((t :inherit warning))
  "Face for the line that marks the current time."
  :group 'gog)

(defface gog-calendar-account
  '((t :inherit gog-account))
  "Face for the account of an event."
  :group 'gog)

(defface gog-calendar-field
  '((t :inherit font-lock-keyword-face))
  "Face for the field names of the event details."
  :group 'gog)

(defvar gog-calendar--calendars nil
  "Alist of (ACCOUNT . CALENDARS).
CALENDARS is a list of (ID NAME ROLE), where ROLE is the access role
of the account, such as \"owner\" or \"reader\", or nil when unknown.")


;;; Events

(cl-defstruct (gog-calendar-event (:constructor gog-calendar-event-create)
                                  (:copier nil))
  "A Google Calendar event.
ACCOUNT is the account that changes the event.  ACCOUNTS lists every
account that has a copy of it, ACCOUNT first.  RESPONSE is your answer
to the invitation, such as \"accepted\", or nil."
  account calendar id summary start end all-day location description
  link status json accounts response)

(defun gog-calendar--parse-date (string)
  "Return the start of local day STRING (YYYY-MM-DD), or nil if invalid."
  (when (and (stringp string)
             (string-match-p "\\`[0-9]\\{4\\}-[0-9][0-9]-[0-9][0-9]\\'" string))
    (pcase-let ((`(,year ,month ,day) (mapcar #'string-to-number (split-string string "-"))))
      (when (calendar-date-is-valid-p (list month day year))
        (encode-time (list 0 0 0 day month year nil -1 nil))))))

(defun gog-calendar--event-from-json (account json)
  "Return the event of ACCOUNT from JSON, or nil if unusable."
  (let* ((id (alist-get 'id json))
         (start (alist-get 'start json))
         (end (alist-get 'end json))
         (all-day (and (alist-get 'date start) t))
         (parse (if all-day #'gog-calendar--parse-date #'gog-parse-time))
         (key (if all-day 'date 'dateTime))
         (from (funcall parse (alist-get key start)))
         (until (if-let* ((value (alist-get key end)))
                    (funcall parse value)
                  (if (and all-day from)
                      (gog-calendar--add-days from 1)
                    from))))
    (when (and (stringp id) (not (string-empty-p id)) from until
               (if all-day (time-less-p from until) (not (time-less-p until from))))
      (gog-calendar-event-create
       :account account :calendar (alist-get 'calendarId json)
       :id id :summary (or (alist-get 'summary json) "")
       :start from :end until :all-day all-day
       :location (alist-get 'location json)
       :description (alist-get 'description json)
       :link (alist-get 'htmlLink json)
       :status (alist-get 'status json)
       :json json
       :accounts (list account)
       :response (alist-get 'responseStatus
                            (seq-find (lambda (attendee) (alist-get 'self attendee))
                                      (alist-get 'attendees json)))))))

(defun gog-calendar--access-role (event)
  "Return the access role of the account of EVENT on its calendar, or nil."
  (nth 2 (assoc (gog-calendar-event-calendar event)
                (alist-get (gog-calendar-event-account event)
                           gog-calendar--calendars nil nil #'equal))))

(defun gog-calendar--read-only-p (event)
  "Return non-nil if the calendar of EVENT is known to be read-only."
  (and (member (gog-calendar--access-role event) '("reader" "freeBusyReader")) t))

(defun gog-calendar--copy-rank (event)
  "Return how well EVENT represents its copies; higher is better."
  (cond ((equal (gog-calendar--access-role event) "owner") 2)
        ((gog-calendar--read-only-p event) 0)
        (t 1)))

(defun gog-calendar--unify-copies (events)
  "Unify the EVENTS that are copies of one event in several calendars.
Copies share the iCalendar UID and the start.  The copy in a calendar
that its account owns represents the others, then a writable copy, then
the first one."
  (let ((groups (make-hash-table :test #'equal))
        order)
    (dolist (event events)
      (let* ((uid (alist-get 'iCalUID (gog-calendar-event-json event)))
             (key (if (and (stringp uid) (not (string-empty-p uid)))
                      (list uid (gog-calendar-event-all-day event)
                            (float-time (gog-calendar-event-start event)))
                    event)))
        (unless (gethash key groups)
          (push key order))
        (push event (gethash key groups))))
    (mapcar
     (lambda (key)
       (let* ((copies (reverse (gethash key groups)))
              (best (car (sort copies :key #'gog-calendar--copy-rank :reverse t))))
         (setf (gog-calendar-event-accounts best)
               (seq-uniq (cons (gog-calendar-event-account best)
                               (mapcar #'gog-calendar-event-account copies))))
         best))
     (nreverse order))))

(defun gog-calendar--merge (results)
  "Merge the event RESULTS of several accounts.
RESULTS is the value of `gog-run-all'.  Return (EVENTS ERRORS), where
EVENTS are sorted by start time and ERRORS is a list of (ACCOUNT .
MESSAGE).  Cancelled or unusable events are left out, and copies of
one event become one event."
  (let (events errors)
    (pcase-dolist (`(,account . ,result) results)
      (if (gog-result-error-p result)
          (push (cons account (gog-error-message result)) errors)
        (let ((invalid 0))
          (dolist (json (alist-get 'events result))
            (unless (equal (and (listp json) (alist-get 'status json)) "cancelled")
              (if-let* ((event (and (listp json) (gog-calendar--event-from-json account json))))
                  (push event events)
                (cl-incf invalid))))
          (when (> invalid 0)
            (push (cons account (format "Ignored %d invalid calendar %s"
                                        invalid (if (= invalid 1) "event" "events")))
                  errors)))))
    (list (sort (gog-calendar--unify-copies (nreverse events))
                :key (lambda (event)
                       (list (if (gog-calendar-event-all-day event) 0 1)
                             (float-time (or (gog-calendar-event-start event) 0))
                             (gog-calendar-event-summary event)))
                :lessp #'value<)
          (nreverse errors))))

(defun gog-calendar--day-start (time)
  "Return the start of the local day that contains TIME."
  (let ((decoded (decode-time time)))
    (encode-time (list 0 0 0
                       (decoded-time-day decoded)
                       (decoded-time-month decoded)
                       (decoded-time-year decoded)
                       nil -1 nil))))

(defun gog-calendar--add-days (time days)
  "Return the start of the local day DAYS days after the day of TIME."
  (let ((decoded (decode-time (gog-calendar--day-start time))))
    (encode-time (list 0 0 0
                       (+ (decoded-time-day decoded) days)
                       (decoded-time-month decoded)
                       (decoded-time-year decoded)
                       nil -1 nil))))

(defun gog-calendar-events-on (events day)
  "Return the EVENTS that take place on the local DAY.
DAY is the start of the day.  An all-day event takes place on every
day from its start date up to, but not including, its end date.  A
timed event takes place on every day that it overlaps, so an event
that ends at midnight does not take place on the day that begins then."
  (let ((next (gog-calendar--add-days day 1)))
    (seq-filter
     (lambda (event)
       (let ((start (gog-calendar-event-start event))
             (end (gog-calendar-event-end event)))
         (and start
              (if (gog-calendar-event-all-day event)
                  (and (time-less-p start next)
                       (time-less-p day (if (time-less-p start end) end next)))
                (and (time-less-p start next)
                     (or (not (time-less-p start day))
                         (time-less-p day end)))))))
     events)))

(defun gog-calendar-week-start (time)
  "Return the start of the week that contains TIME.
The week starts on `calendar-week-start-day'."
  (let* ((day (gog-calendar--day-start time))
         (weekday (decoded-time-weekday (decode-time day))))
    (gog-calendar--add-days day (- (mod (- weekday calendar-week-start-day) 7)))))

(defun gog-calendar-load-calendars (account)
  "Read the calendars of ACCOUNT into `gog-calendar--calendars' as a vow."
  (if (assoc account gog-calendar--calendars)
      (vow-resolved (alist-get account gog-calendar--calendars nil nil #'equal))
    (vow-then (gog-run-read account "calendar" "calendars")
              (lambda (json)
                (let ((calendars (mapcar (lambda (calendar)
                                           (list (alist-get 'id calendar)
                                                 (alist-get 'summary calendar)
                                                 (alist-get 'accessRole calendar)))
                                         (alist-get 'calendars json))))
                  (when calendars
                    (setf (alist-get account gog-calendar--calendars nil nil #'equal) calendars))
                  calendars))
              (lambda (_) nil))))

(defun gog-calendar--calendar-name (event)
  "Return the name of the calendar of EVENT."
  (let ((id (gog-calendar-event-calendar event)))
    (or (nth 1 (assoc id (alist-get (gog-calendar-event-account event)
                                    gog-calendar--calendars nil nil #'equal)))
        id
        "")))


;;; Calendar buffer

(defvar-local gog-calendar--start nil
  "The start of the first day that the calendar buffer shows.")

(defvar-local gog-calendar--accounts nil
  "The accounts that the calendar buffer reads.")

(defvar-local gog-calendar--events nil
  "The `gog-calendar-event' values of the calendar buffer.")

(defvar-local gog-calendar--loading nil
  "Non-nil while the calendar buffer waits for gog.")

(defvar-local gog-calendar--target nil
  "A Lisp time whose day point moves to after the events are read.")

(defvar-local gog-calendar--errors nil
  "Alist of (ACCOUNT . MESSAGE) for accounts whose events failed to load.")

(defvar-keymap gog-calendar-mode-map
  :doc "Keymap for `gog-calendar-mode'."
  :parent special-mode-map
  "n" #'gog-calendar-next-event
  "p" #'gog-calendar-previous-event
  "f" #'gog-calendar-forward
  "b" #'gog-calendar-backward
  "." #'gog-calendar-goto-today
  "j" #'gog-calendar-goto-date
  "RET" #'gog-calendar-show-event
  "c" #'gog-calendar-create-event
  "e" #'gog-calendar-edit-event
  "d" #'gog-calendar-delete-event
  "R" #'gog-calendar-respond
  "o" #'gog-calendar-browse
  "W" #'gog-calendar-copy-link
  "g" #'revert-buffer)

(defvar gog-calendar-event-change-functions nil
  "Functions called after a calendar event is created, changed or deleted.")

(defun gog-calendar--event-changed (&optional _event)
  "Reread every live calendar buffer after an event change."
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (when (and (derived-mode-p 'gog-calendar-mode)
                 revert-buffer-function)
        (funcall revert-buffer-function nil t)))))

(define-derived-mode gog-calendar-mode special-mode "Gog-Calendar"
  "Major mode for the events of every account, one heading per day.
Events that have ended are dimmed, and a line marks the current time
in today's events.

\\{gog-calendar-mode-map}"
  (setq-local revert-buffer-function #'gog-calendar--revert)
  (setq-local bookmark-make-record-function #'gog-calendar--bookmark-record)
  (setq-local truncate-lines t)
  (hl-line-mode 1)
  (add-hook 'gog-calendar-event-change-functions #'gog-calendar--event-changed))

(defun gog-calendar--format-time (event &optional day)
  "Return the time column of EVENT.
When DAY, the start of a local day, is non-nil, show only the part of
EVENT on that day.  That part starts at 00:00 when EVENT began earlier
and ends at 24:00 when EVENT goes on until midnight or later."
  (if (gog-calendar-event-all-day event)
      "all-day    "
    (let ((start (gog-calendar-event-start event))
          (end (gog-calendar-event-end event)))
      (format "%s-%s"
              (if (and day (time-less-p start day))
                  "00:00"
                (format-time-string "%H:%M" start))
              (if (and day
                       (time-less-p start end)
                       (not (time-less-p end (gog-calendar--add-days day 1))))
                  "24:00"
                (format-time-string "%H:%M" end))))))

(defun gog-calendar--summary (event)
  "Return the title of EVENT, or \"(busy)\" when it has none."
  (let ((summary (gog-calendar-event-summary event)))
    (if (string-empty-p summary) "(busy)" summary)))

(defun gog-calendar--past-p (event &optional now)
  "Return non-nil if EVENT ended before NOW (default: the current time)."
  (when-let* ((end (gog-calendar-event-end event)))
    (time-less-p end (or now (current-time)))))

(defun gog-calendar--accounts-label (event)
  "Return the labels of the accounts that have a copy of EVENT."
  (mapconcat #'gog-account-label
             (or (gog-calendar-event-accounts event)
                 (list (gog-calendar-event-account event)))
             ","))

(defun gog-calendar--title-cell (event)
  "Return the title of EVENT for a list, marked with your answer."
  (let ((title (gog--one-line (gog-calendar--summary event))))
    (pcase (gog-calendar-event-response event)
      ("declined" (propertize title 'face 'gog-calendar-declined))
      ("needsAction" (concat (propertize "? " 'face 'gog-calendar-needs-action
                                         'help-echo "Waiting for your answer")
                             title))
      (_ title))))

(defun gog-calendar--insert-event (event &optional now day)
  "Insert the line of EVENT; dim it when it ended before NOW.
When DAY is non-nil, show the time of the part of EVENT on that day."
  (let ((start (point)))
    (insert "  "
            (propertize (gog-calendar--format-time event day) 'face 'gog-calendar-time)
            "  "
            (propertize (truncate-string-to-width
                         (gog-calendar--accounts-label event) 8 nil ?\s "...")
                        'face 'gog-calendar-account)
            " "
            (propertize (truncate-string-to-width
                         (gog-calendar--calendar-name event) 16 nil ?\s "...")
                        'face 'gog-calendar-calendar)
            " "
            (gog-calendar--title-cell event)
            (if-let* ((location (gog-calendar-event-location event))
                      (location (gog--one-line location))
                      ((not (string-empty-p location))))
                (propertize (concat "  @ " location) 'face 'gog-calendar-location)
              "")
            "\n")
    (when (gog-calendar--past-p event now)
      (add-face-text-property start (point) 'gog-calendar-past))
    (put-text-property start (point) 'gog-calendar-event event)))

(defun gog-calendar--insert-now (now)
  "Insert the line that marks the time NOW."
  (insert (propertize (format "  %s  now %s\n"
                              (format-time-string "%H:%M" now)
                              (make-string 40 ?-))
                      'face 'gog-calendar-now
                      'gog-calendar-now t)))

(defun gog-calendar-insert-day (day events &optional now)
  "Insert the heading of DAY and EVENTS, the events of that day.
NOW is the current time; when DAY is today, a line marks it between
the events."
  (let* ((now (or now (current-time)))
         (today (gog-calendar--day-start now))
         (weekday (decoded-time-weekday (decode-time day)))
         (relative (cond ((time-equal-p day today) "today")
                         ((time-equal-p day (gog-calendar--add-days today 1)) "tomorrow")
                         ((time-equal-p day (gog-calendar--add-days today -1)) "yesterday")))
         (face (cond ((time-equal-p day today) 'gog-calendar-today)
                     ((memq weekday '(0 6)) 'gog-calendar-weekend)
                     (t 'gog-calendar-date)))
         (marked nil))
    (insert (propertize (concat (format-time-string "%a %Y-%m-%d" day)
                                (if relative (concat "  " relative) "")
                                "\n")
                        'face face
                        'gog-calendar-day day))
    (dolist (event events)
      (when (and (time-equal-p day today) (not marked)
                 (not (gog-calendar-event-all-day event))
                 (time-less-p now (gog-calendar-event-start event)))
        (gog-calendar--insert-now now)
        (setq marked t))
      (gog-calendar--insert-event event now day))
    (when (and (time-equal-p day today) (not marked))
      (gog-calendar--insert-now now))))

(defun gog-calendar--header-line ()
  "Return the header line of the calendar buffer."
  (let ((end (gog-calendar--add-days gog-calendar--start (1- gog-calendar-days))))
    (concat (string-replace
             "%" "%%"
             (format " %s - %s   %s"
                     (format-time-string "%Y-%m-%d %a" gog-calendar--start)
                     (format-time-string "%m-%d %a" end)
                     (mapconcat #'gog-account-label gog-calendar--accounts ", ")))
            "   "
            (gog-help-hint 'gog-calendar-mode-map))))

(defun gog-calendar--render ()
  "Show the events of the calendar buffer."
  (let ((inhibit-read-only t)
        (line (line-number-at-pos))
        (now (current-time)))
    (erase-buffer)
    (setq header-line-format (gog-calendar--header-line))
    (dotimes (i gog-calendar-days)
      (let ((day (gog-calendar--add-days gog-calendar--start i)))
        (unless (= i 0) (insert "\n"))
        (gog-calendar-insert-day day (gog-calendar-events-on gog-calendar--events day) now)))
    (insert "\n")
    (when gog-calendar--loading
      (insert (propertize "Loading...\n" 'face 'gog-calendar-past)))
    (dolist (err gog-calendar--errors)
      (insert (propertize (format "%s: %s\n" (gog-account-label (car err)) (cdr err))
                          'face 'error)))
    (goto-char (point-min))
    (forward-line (1- line))))

(vow-defun gog-calendar--load (buffer)
  "Read the events of the days of BUFFER and show them."
  (let* ((load (buffer-local-value 'gog--load buffer))
         (start (buffer-local-value 'gog-calendar--start buffer))
         (accounts (buffer-local-value 'gog-calendar--accounts buffer))
         (end (gog-calendar--add-days start gog-calendar-days)))
    (vow-await (let ((gog--process-load load))
                 (vow-all (cons (gog-load-aliases)
                                (mapcar #'gog-calendar-load-calendars accounts)))))
    (when (gog--current-load-p buffer load)
      (let ((results (vow-await
                      (let ((gog--process-load load))
                        (gog-run-all accounts "calendar" "events" "--all"
                                     "--from" (format-time-string "%FT%T%:z" start)
                                     "--to" (format-time-string "%FT%T%:z" end)
                                     "--max" (number-to-string gog-calendar-max-events)
                                     "--all-pages")))))
        (when (gog--current-load-p buffer load)
          (with-current-buffer buffer
            (pcase-let ((`(,events ,errors) (gog-calendar--merge results)))
              (setq gog-calendar--events events)
              (setq gog-calendar--errors errors)
              (setq gog-calendar--loading nil)
              (setq mode-line-process (format ":%d" (length events)))
              (gog-calendar--render)
              (when gog-calendar--target
                (gog-calendar--goto-day gog-calendar--target)
                (setq gog-calendar--target nil)))))))))

(defun gog-calendar--revert (&rest _)
  "Read the events of the calendar buffer again."
  (when current-prefix-arg
    (gog-clear-caches (and (local-variable-p 'gog-calendar--accounts)
                           gog-calendar--accounts)))
  (setq gog-calendar--loading t)
  (setq gog-calendar--errors nil)
  (setq mode-line-process ":loading")
  (gog-calendar--render)
  (if (not (local-variable-p 'gog-calendar--accounts))
      (gog--load-accounts
       (current-buffer)
       (lambda (accounts)
         (setq gog-calendar--accounts accounts)
         (gog-calendar--revert))
       (lambda (reason)
         (setq gog-calendar--loading nil)
         (setq gog-calendar--errors (list (cons "gog" (gog-error-message reason))))
         (setq mode-line-process ":error")
         (gog-calendar--render)))
    (let ((buffer (current-buffer))
          (load (gog--begin-load)))
      (vow-catch (gog-calendar--load buffer)
                 (lambda (reason)
                   (when (gog--current-load-p buffer load)
                     (with-current-buffer buffer
                       (setq gog-calendar--loading nil)
                       (setq mode-line-process ":error")
                       (gog-calendar--render))
                     (gog-report reason)))))))

;;;###autoload
(defun gog-calendar (&optional date)
  "List the events of every calendar of every account.
Show `gog-calendar-days' days from the week of DATE, a Lisp time, or today."
  (interactive)
  (let ((buffer (get-buffer-create "*gog-calendar*")))
    (with-current-buffer buffer
      (unless (derived-mode-p 'gog-calendar-mode)
        (gog-calendar-mode))
      (when (or date (not gog-calendar--start))
        (setq gog-calendar--start (gog-calendar-week-start date))))
    (pop-to-buffer-same-window buffer)
    (with-current-buffer buffer
      (kill-local-variable 'gog-calendar--accounts)
      (setq gog-calendar--target (or date (current-time)))
      (gog-calendar--revert))
    buffer))

(defun gog-calendar--goto-day (time)
  "Move to the heading of the day of TIME, if the buffer shows it."
  (let ((day (gog-calendar--day-start time))
        (pos (point-min))
        found)
    (while (and (not found) (setq pos (next-single-property-change pos 'gog-calendar-day)))
      (when (and (get-text-property pos 'gog-calendar-day)
                 (time-equal-p (get-text-property pos 'gog-calendar-day) day))
        (setq found pos)))
    (when (and (not found) (get-text-property (point-min) 'gog-calendar-day)
               (time-equal-p (get-text-property (point-min) 'gog-calendar-day) day))
      (setq found (point-min)))
    (when found
      (goto-char found)
      (dolist (window (get-buffer-window-list (current-buffer) nil t))
        (set-window-point window found)))
    found))

(defun gog-calendar--move (days)
  "Show the days DAYS days later and read their events."
  (setq gog-calendar--start (gog-calendar--add-days gog-calendar--start days))
  (setq gog-calendar--events nil)
  (gog-calendar--revert)
  (goto-char (point-min)))

(defun gog-calendar-forward ()
  "Show the next `gog-calendar-days' days."
  (interactive nil gog-calendar-mode)
  (gog-calendar--move gog-calendar-days))

(defun gog-calendar-backward ()
  "Show the previous `gog-calendar-days' days."
  (interactive nil gog-calendar-mode)
  (gog-calendar--move (- gog-calendar-days)))

(defun gog-calendar-goto-today ()
  "Show this week and move to today."
  (interactive nil gog-calendar-mode)
  (let ((start (gog-calendar-week-start nil)))
    (if (time-equal-p start gog-calendar--start)
        (gog-calendar--goto-day (current-time))
      (setq gog-calendar--start start)
      (setq gog-calendar--target (current-time))
      (gog-calendar--move 0))))

(defun gog-calendar-goto-date (date)
  "Show the week of DATE and move to it."
  (interactive (list (org-read-date nil t nil "Go to date: ")) gog-calendar-mode)
  (let ((start (gog-calendar-week-start date)))
    (if (time-equal-p start gog-calendar--start)
        (gog-calendar--goto-day date)
      (setq gog-calendar--start start)
      (setq gog-calendar--target date)
      (gog-calendar--move 0))))

(defun gog-calendar--bookmark-record ()
  "Return a bookmark record that opens the calendar buffer."
  `("gog-calendar"
    (handler . gog-calendar-bookmark-jump)))

;;;###autoload
(defun gog-calendar-bookmark-jump (_bookmark)
  "Open the calendar on this week."
  (set-buffer (save-window-excursion (gog-calendar (current-time)))))

(put 'gog-calendar-bookmark-jump 'bookmark-handler-type "Gog-Calendar")

(defun gog-calendar--event-at-point ()
  "Return the event at point, or signal an error."
  (or (get-text-property (point) 'gog-calendar-event)
      (user-error "No event here")))

(defun gog-calendar-next-event ()
  "Move to the next event."
  (interactive nil gog-calendar-mode)
  (let ((pos (save-excursion
               (forward-line 1)
               (while (and (not (eobp)) (not (get-text-property (point) 'gog-calendar-event)))
                 (forward-line 1))
               (and (get-text-property (point) 'gog-calendar-event) (point)))))
    (if pos (goto-char pos) (message "gog-calendar: last event"))))

(defun gog-calendar-previous-event ()
  "Move to the previous event."
  (interactive nil gog-calendar-mode)
  (let ((pos (save-excursion
               (forward-line -1)
               (while (and (not (bobp)) (not (get-text-property (point) 'gog-calendar-event)))
                 (forward-line -1))
               (and (get-text-property (point) 'gog-calendar-event) (point)))))
    (if pos (goto-char pos) (message "gog-calendar: first event"))))

(defun gog-calendar--event-when (event)
  "Return the date and time range of EVENT for its details."
  (let* ((start (gog-calendar-event-start event))
         (end (gog-calendar-event-end event))
         (start-day (gog-calendar--day-start start)))
    (if (gog-calendar-event-all-day event)
        (let ((last-day (gog-calendar--add-days end -1)))
          (concat (format-time-string "%F" start-day)
                  (when (time-less-p start-day last-day)
                    (format-time-string " - %F" last-day))
                  " (all day)"))
      (format "%s - %s"
              (format-time-string "%F %a %R" start)
              (format-time-string
               (if (time-equal-p start-day (gog-calendar--day-start end))
                   "%R"
                 "%F %a %R")
               end)))))

(defun gog-calendar-show-event ()
  "Show the details of the event at point."
  (interactive nil gog-calendar-mode)
  (let* ((event (gog-calendar--event-at-point))
         (json (gog-calendar-event-json event)))
    (with-help-window "*gog-event*"
      (with-current-buffer standard-output
        (insert (propertize (gog-calendar--summary event) 'face 'bold) "\n\n")
        (pcase-dolist (`(,name . ,value)
                       `(("When" . ,(gog-calendar--event-when event))
                         ("Account" . ,(string-join
                                        (or (gog-calendar-event-accounts event)
                                            (list (gog-calendar-event-account event)))
                                        ", "))
                         ("Calendar" . ,(gog-calendar--calendar-name event))
                         ("Where" . ,(gog-calendar-event-location event))
                         ("Organizer" . ,(alist-get 'email (alist-get 'organizer json)))
                         ("Attendees" . ,(mapconcat
                                          (lambda (attendee)
                                            (format "%s (%s)" (alist-get 'email attendee)
                                                    (alist-get 'responseStatus attendee)))
                                          (alist-get 'attendees json) ", "))
                         ("Link" . ,(gog-calendar-event-link event))))
          (when (and value (not (string-empty-p value)))
            (insert (propertize (format "%-10s" name) 'face 'gog-calendar-field))
            (if (equal name "Link")
                (insert-text-button
                 (gog--one-line value)
                 'face 'link
                 'follow-link t
                 'gog-url value
                 'action (lambda (button)
                           (browse-url (gog--validate-url (button-get button 'gog-url))))
                 'help-echo "Open event in browser")
              (insert value))
            (insert "\n")))
        (when-let* ((description (gog-calendar-event-description event))
                    ((not (string-empty-p description))))
          (insert "\n" description "\n"))))))

(defun gog-calendar--event-link-at-point ()
  "Return the link of the event at point, or signal an error."
  (let ((link (gog-calendar-event-link (gog-calendar--event-at-point))))
    (if (and (stringp link) (not (string-blank-p link)))
        link
      (user-error "The event has no link"))))

(defun gog-calendar-browse ()
  "Open the event at point in Google Calendar in a web browser."
  (interactive nil gog-calendar-mode)
  (browse-url (gog--validate-url (gog-calendar--event-link-at-point))))

(defun gog-calendar-copy-link ()
  "Copy the link of the event at point to the kill ring."
  (interactive nil gog-calendar-mode)
  (kill-new (gog-calendar--event-link-at-point))
  (message "gog-calendar: copied event link"))


;;; Changing events

(defun gog-calendar--iana-timezone-p (zone)
  "Return non-nil if ZONE looks like an IANA time zone identifier."
  (and (stringp zone)
       (string-match-p "\\`\\(?:UTC\\|GMT\\|[A-Za-z_]+/[A-Za-z0-9_+/-]+\\)\\'" zone)
       t))

(defun gog-calendar--effective-timezone ()
  "Return the configured or detected local IANA time zone, or nil."
  (let ((tz-env (let ((raw (getenv "TZ")))
                  (and raw (string-trim-left raw ":")))))
    (cond
     ((and (stringp gog-calendar-timezone)
           (not (string-blank-p gog-calendar-timezone)))
      (string-trim gog-calendar-timezone))
     ((gog-calendar--iana-timezone-p tz-env) tz-env)
     ((when-let* (((file-readable-p "/etc/timezone"))
                  (zone (with-temp-buffer
                          (insert-file-contents "/etc/timezone")
                          (string-trim (buffer-string))))
                  ((gog-calendar--iana-timezone-p zone)))
        zone))
     ((when-let* (((file-exists-p "/etc/localtime"))
                  (true (file-truename "/etc/localtime"))
                  ((string-match "/zoneinfo/\\(.+\\)\\'" true))
                  (zone (match-string 1 true))
                  ((gog-calendar--iana-timezone-p zone)))
        zone)))))

(defun gog-calendar--require-calendar (event)
  "Return the writable calendar ID of EVENT, or signal a user error."
  (let ((calendar (gog-calendar-event-calendar event)))
    (unless (and (stringp calendar) (not (string-blank-p calendar)))
      (user-error "The event has no calendar"))
    (when (gog-calendar--read-only-p event)
      (user-error "The calendar %s is read-only for %s"
                  (gog--one-line (gog-calendar--calendar-name event))
                  (gog-account-label (gog-calendar-event-account event))))
    calendar))

(defun gog-calendar--series-id (event)
  "Return the ID of the series that EVENT belongs to, or nil."
  (let ((id (alist-get 'recurringEventId (gog-calendar-event-json event))))
    (and (stringp id) (not (string-empty-p id)) id)))

(defconst gog-calendar--scope-descriptions
  '(("single" . "this event only")
    ("future" . "this and following events")
    ("all" . "every event of the series"))
  "Alist of (SCOPE . DESCRIPTION) for changes to repeating events.")

(defun gog-calendar--read-scope (event prompt &optional scopes)
  "Read with PROMPT the scope of a change to EVENT, or return nil.
The value is nil when EVENT does not repeat.  SCOPES are the scopes to
offer; the default is every scope."
  (when (gog-calendar--series-id event)
    (let* ((scopes (or scopes (mapcar #'car gog-calendar--scope-descriptions)))
           (completion-extra-properties
            (list :annotation-function
                  (lambda (scope)
                    (concat "  " (cdr (assoc scope gog-calendar--scope-descriptions))))))
           (scope (completing-read (format "%s (%s): " prompt (string-join scopes ", "))
                                   scopes nil t)))
      (unless (member scope scopes)
        (user-error "No scope selected"))
      scope)))

(defun gog-calendar--scope-target (event scope)
  "Return (ID . ARGUMENTS) for gog to change EVENT within SCOPE.
SCOPE is the value of `gog-calendar--read-scope'."
  (let* ((json (gog-calendar-event-json event))
         (value (lambda (key)
                  (let ((time (alist-get key json)))
                    (or (alist-get 'dateTime time) (alist-get 'date time)))))
         (start (funcall value 'start))
         (original (or (funcall value 'originalStartTime) start))
         (id (gog-calendar-event-id event)))
    (pcase scope
      ('nil (list id))
      ;; For "all", gog changes the event with the given ID as it is.
      ("all" (list (gog-calendar--series-id event) "--scope" "all"))
      ;; gog looks an instance up by its original start among the events
      ;; that take place then, so it cannot find one that was moved.  The
      ;; instance ID alone already names that one event.
      ((and "single" (guard (not (gog-calendar--same-time-p original start)))) (list id))
      (_ (list id "--scope" scope "--original-start" original)))))

(defun gog-calendar--same-time-p (a b)
  "Return non-nil if the ISO 8601 strings A and B name the same time."
  (or (equal a b)
      (let ((time-a (gog-parse-time a))
            (time-b (gog-parse-time b)))
        (and time-a time-b (time-equal-p time-a time-b)))))

(defun gog-calendar--read-notification (event)
  "Read who hears about a change to EVENT and return the gog arguments.
Return nil without asking when EVENT has no other attendees."
  (when (seq-some (lambda (attendee) (not (alist-get 'self attendee)))
                  (alist-get 'attendees (gog-calendar-event-json event)))
    (let* ((choices '("none" "all" "externalOnly"))
           (choice (completing-read "Notify attendees (default none): "
                                    choices nil t nil nil "none")))
      (list "--send-updates" (if (member choice choices) choice "none")))))

(defun gog-calendar--validate-times (start end all-day)
  "Validate START and END for an event (whole days when ALL-DAY is non-nil)."
  (if all-day
      (when (time-less-p (gog-calendar--day-start end)
                         (gog-calendar--day-start start))
        (user-error "End date must not be before start date"))
    (unless (time-less-p start end)
      (user-error "End time must be after start time"))))

(defun gog-calendar--read-time (prompt &optional default date-only)
  "Read a date and an optional time with PROMPT and `org-read-date'.
DEFAULT is a Lisp time.  When DATE-ONLY is non-nil, suggest only the
date.  Return (TIME . ALL-DAY), with ALL-DAY non-nil when no time of
day was given."
  (let* ((org-time-was-given nil)
         (org-read-date-final-answer nil)
         (time (org-read-date (not date-only) t nil prompt default))
         (kept-default (and default
                            (stringp org-read-date-final-answer)
                            (string-empty-p (string-trim org-read-date-final-answer)))))
    (cons (if kept-default default time)
          (if kept-default (and date-only t) (not org-time-was-given)))))

(defun gog-calendar-time-arguments (start end all-day &optional timezone end-timezone)
  "Return the gog arguments for an event from START to END.
START and END are Lisp times.  When ALL-DAY is non-nil, the event
lasts the days from the day of START through the day of END.
For timed events, pass `--timezone' when TIMEZONE is given alone, or
`--start-timezone' and `--end-timezone' when END-TIMEZONE is non-nil."
  (gog-calendar--validate-times start end all-day)
  (if all-day
      (list "--all-day"
            "--from" (format-time-string "%F" start)
            "--to" (format-time-string "%F" (gog-calendar--add-days end 1)))
    (append (list "--from" (format-time-string "%FT%T%:z" start)
                  "--to" (format-time-string "%FT%T%:z" end))
            (cond
             (end-timezone
              (let ((end-tz (if (stringp end-timezone) end-timezone timezone)))
                (append (and timezone (list "--start-timezone" timezone))
                        (and end-tz (list "--end-timezone" end-tz)))))
             (timezone
              (list "--timezone" timezone))))))

(defun gog-calendar--read-account ()
  "Return the account for a new event."
  (or gog-calendar-default-account
      (let* ((known (and (local-variable-p 'gog-calendar--accounts) gog-calendar--accounts))
             (accounts (gog--wait-cancellable
                        (lambda ()
                          (vow-then (gog-load-aliases)
                                    (lambda (_)
                                      (if known
                                          (vow-resolved known)
                                        (gog-account-list)))))))
             (labels (mapcar (lambda (account) (cons (gog-account-label account) account))
                             accounts)))
        (cond ((null labels) (user-error "No gog accounts configured"))
              ((cdr labels)
               (cdr (assoc (completing-read "Account: " labels nil t) labels)))
              (t (cdar labels))))))

(defun gog-calendar--after-change (message &optional event)
  "Return a callback that logs MESSAGE and runs change hooks for EVENT."
  (lambda (_)
    (message "gog-calendar: %s" message)
    (run-hook-with-args 'gog-calendar-event-change-functions event)))

;;;###autoload
(defun gog-calendar-create-event (account summary start end all-day location)
  "Create an event SUMMARY of ACCOUNT from START to END.
When ALL-DAY is non-nil, the event lasts whole days.  LOCATION may be
empty.  The event goes to the primary calendar of ACCOUNT."
  (interactive
   (let* ((account (gog-calendar--read-account))
          (summary (read-string "Title: "))
          (_ (when (string-blank-p summary)
               (user-error "Event title cannot be empty")))
          (start (gog-calendar--read-time "Start: "))
          (end (gog-calendar--read-time
                "End: " (if (cdr start)
                            (car start)
                          (time-add (car start) 3600))
                (cdr start)))
          (_ (gog-calendar--validate-times (car start) (car end) (cdr start)))
          (location (read-string "Location: ")))
     (list account summary (car start) (car end) (cdr start) location))
   gog-calendar-mode)
  (when (string-blank-p summary)
    (user-error "Event title cannot be empty"))
  (gog-calendar--validate-times start end all-day)
  (let ((tz (and (not all-day) (gog-calendar--effective-timezone))))
    (vow-catch
     (vow-then (apply #'gog-run account "calendar" "create" "primary"
                      "--summary" summary
                      (append (gog-calendar-time-arguments start end all-day tz)
                              (and (not (string-empty-p location))
                                   (list "--location" location))))
               (gog-calendar--after-change (format "created \"%s\"" summary)))
     #'gog-report)))

(defun gog-calendar--series-times (event start end all-day zone)
  "Return a vow for the (START . END) of the series of EVENT.
START and END are the new times of EVENT, on the day that it already
has.  The series keeps the day of its first event and takes the time
of day in ZONE and the length from them.  ALL-DAY means whole days."
  (vow-then
   (gog-run (gog-calendar-event-account event) "calendar" "event"
            (gog-calendar-event-calendar event) (gog-calendar--series-id event))
   (lambda (json)
     (let ((first (gog-calendar--event-from-json (gog-calendar-event-account event)
                                                 (alist-get 'event json))))
       (unless (and first
                    (eq (and all-day t) (gog-calendar-event-all-day first)))
         (signal 'gog-error '("Cannot read the first event of the series" nil invalid-series)))
       (if all-day
           (let ((first-day (gog-calendar-event-start first)))
             (cons first-day
                   (gog-calendar--add-days
                    first-day (- (time-to-days end) (time-to-days start)))))
         (let* ((day (decode-time (gog-calendar-event-start first) zone))
                (time (decode-time start zone))
                (from (encode-time (list (decoded-time-second time)
                                         (decoded-time-minute time)
                                         (decoded-time-hour time)
                                         (decoded-time-day day)
                                         (decoded-time-month day)
                                         (decoded-time-year day)
                                         nil -1 zone))))
           (cons from (time-add from (time-subtract end start)))))))))

(defun gog-calendar-edit-event ()
  "Change the title, time or location of the event at point.
For a repeating event, ask which events of the series to change.  When
the event has other attendees, ask whether to notify them."
  (interactive nil gog-calendar-mode)
  (let* ((event (gog-calendar--event-at-point))
         (calendar (gog-calendar--require-calendar event))
         (old-summary (gog-calendar-event-summary event))
         (old-all-day (and (gog-calendar-event-all-day event) t))
         (old-start (gog-calendar-event-start event))
         (old-end (if old-all-day
                      (gog-calendar--add-days (gog-calendar-event-end event) -1)
                    (gog-calendar-event-end event)))
         (old-location (or (gog-calendar-event-location event) ""))
         (summary (read-string "Title: " old-summary))
         (_ (when (string-blank-p summary)
              (user-error "Event title cannot be empty")))
         (start (gog-calendar--read-time "Start: " old-start old-all-day))
         (new-all-day (and (cdr start) t))
         (end (gog-calendar--read-time
               "End: "
               (cond
                ((eq new-all-day old-all-day) old-end)
                (new-all-day (car start))
                (t (time-add (car start) 3600)))
               new-all-day))
         (_ (gog-calendar--validate-times (car start) (car end) new-all-day))
         (location (read-string "Location: " (gog-calendar-event-location event)))
         (time-changed
          (or (not (eq new-all-day old-all-day))
              (if new-all-day
                  (not (and (time-equal-p (gog-calendar--day-start (car start))
                                          (gog-calendar--day-start old-start))
                            (time-equal-p (gog-calendar--day-start (car end))
                                          (gog-calendar--day-start old-end))))
                (not (and (time-equal-p (car start) old-start)
                          (time-equal-p (car end) old-end))))))
         (json (gog-calendar-event-json event))
         (local-tz (gog-calendar--effective-timezone))
         (start-tz (or (alist-get 'timeZone (alist-get 'start json)) local-tz))
         (end-tz (or (alist-get 'timeZone (alist-get 'end json)) start-tz local-tz))
         (changes
          (append (and (not (equal summary old-summary))
                       (list "--summary" summary))
                  (and (not (equal location old-location))
                       (list "--location" location)))))
    (if (not (or changes time-changed))
        (progn
          (message "gog-calendar: no changes")
          (vow-resolved nil))
      (let* ((zone (and (not new-all-day) start-tz))
             ;; The rule of a series names its days, so an event that moves
             ;; to another day leaves the series.
             (moved (not (and (eq new-all-day old-all-day)
                              (equal (format-time-string "%F" (car start) zone)
                                     (format-time-string "%F" old-start zone)))))
             (scope (gog-calendar--read-scope
                     event "Change" (and moved '("single"))))
             (target (gog-calendar--scope-target event scope))
             (notification (gog-calendar--read-notification event))
             (account (gog-calendar-event-account event)))
        (vow-catch
         (vow-then
          (vow-then
           (if (and time-changed (equal scope "all"))
               (gog-calendar--series-times event (car start) (car end) new-all-day zone)
             (vow-resolved (cons (car start) (car end))))
           (lambda (times)
             (apply #'gog-run account "calendar" "update" calendar (car target)
                    (append changes
                            (and time-changed
                                 (gog-calendar-time-arguments
                                  (car times) (cdr times) new-all-day
                                  start-tz (or end-tz t)))
                            (cdr target)
                            notification))))
          (gog-calendar--after-change (format "changed \"%s\"" summary)))
         #'gog-report)))))

(defun gog-calendar-delete-event ()
  "Delete the event at point.
For a repeating event, ask which events of the series to delete.  When
the event has other attendees, ask whether to notify them."
  (interactive nil gog-calendar-mode)
  (let* ((event (gog-calendar--event-at-point))
         (calendar (gog-calendar--require-calendar event))
         (scope (gog-calendar--read-scope event "Delete"))
         (target (gog-calendar--scope-target event scope))
         (notification (gog-calendar--read-notification event)))
    (when (y-or-n-p (format "Delete \"%s\"%s? "
                            (gog-calendar-event-summary event)
                            (if scope
                                (format " (%s)" (cdr (assoc scope gog-calendar--scope-descriptions)))
                              "")))
      (vow-catch
       (vow-then (apply #'gog-run (gog-calendar-event-account event)
                        "calendar" "delete" calendar (car target)
                        (append (cdr target) notification '("--force")))
                 (gog-calendar--after-change
                  (format "deleted \"%s\"" (gog-calendar-event-summary event))))
       #'gog-report))))

(defun gog-calendar-respond (status)
  "Answer the invitation of the event at point with STATUS.
STATUS is \"accepted\", \"declined\" or \"tentative\"."
  (interactive
   (progn
     (gog-calendar--require-calendar (gog-calendar--event-at-point))
     (list (completing-read "Response: " '("accepted" "declined" "tentative") nil t)))
   gog-calendar-mode)
  (let* ((event (gog-calendar--event-at-point))
         (calendar (gog-calendar--require-calendar event)))
    (when (string-blank-p status)
      (user-error "Response status cannot be empty"))
    (vow-catch
     (vow-then (gog-run (gog-calendar-event-account event)
                        "calendar" "respond"
                        calendar (gog-calendar-event-id event)
                        "--status" status)
               (gog-calendar--after-change
                (format "%s \"%s\"" status (gog-calendar-event-summary event))))
     #'gog-report)))

(provide 'gog-calendar)

;;; gog-calendar.el ends here
