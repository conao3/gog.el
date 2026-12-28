;;; gog-tests.el --- Test definitions for gog  -*- lexical-binding: t; -*-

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

;; Test definitions for `gog'.  The tests that run gog use
;; test/fake-gog, which returns the JSON in test/fixtures and records
;; its arguments.

;;; Code:

(require 'cort)
(require 'gog)
(require 'gog-mail)
(require 'gog-calendar)
(require 'gog-dashboard)

(defvar gog-tests--directory
  (file-name-directory (or load-file-name buffer-file-name))
  "The directory of this file.")

(defun gog-tests--file (dir name)
  "Return the contents of NAME in DIR, or nil when it does not exist."
  (let ((file (expand-file-name name dir)))
    (when (file-exists-p file)
      (with-temp-buffer
        (insert-file-contents file)
        (buffer-string)))))

(defun gog-tests--calls (dir)
  "Return the recorded gog calls in DIR as a list of lines."
  (split-string (or (gog-tests--file dir "calls") "") "\n" t))

(defvar gog-tests--real-gog (executable-find "gog")
  "Path to the real gog binary on the system, or nil if unavailable.")

(defmacro gog-tests--with-fake (dir &rest body)
  "Run BODY with test/fake-gog as gog, binding DIR to its record directory."
  (declare (indent 1))
  `(let* ((,dir (make-temp-file "gog-tests-" t))
          (process-environment (cons (concat "GOG_FAKE_DIR=" ,dir) process-environment))
          (gog-program (expand-file-name "fake-gog" gog-tests--directory))
          (gog-accounts nil)
          (gog--aliases nil)
          (gog-mail--labels nil)
          (gog-calendar--calendars nil))
     (unwind-protect
         (progn ,@body)
       (delete-directory ,dir t))))

(defun gog-tests--rejection (vow)
  "Wait for VOW and return the reason it was rejected with, or nil."
  (condition-case err
      (progn (vow-wait vow 10) nil)
    (error err)))


(defmacro gog-tests--in-toronto (&rest body)
  "Run BODY with the local time zone set to America/Toronto."
  (declare (indent 0))
  `(let ((process-environment (cons "TZ=America/Toronto" process-environment))
         (system-time-locale "C"))
     (set-time-zone-rule "America/Toronto")
     (unwind-protect (progn ,@body)
       (set-time-zone-rule nil))))

;;; gog.el

(cort-deftest gog/arguments
  '((:equal (gog--arguments "me" '("gmail" "search" "in:inbox"))
            '("--gmail-no-send" "--json" "--no-input" "--account" "me" "gmail" "search" "in:inbox"))
    (:equal (gog--arguments nil '("auth" "list"))
            '("--gmail-no-send" "--json" "--no-input" "auth" "list"))))

(cort-deftest gog/error-data
  '((:equal (gog--error-data '(vow-process-failed ("gog") exit 4 "No auth for gmail x.\n\nOAuth:\n"))
            '("No auth for gmail x." 4 nil))
    (:equal (gog--error-data '(vow-process-failed ("gog") exit 1 ""))
            '("exited with code 1" 1 nil))))

(cort-deftest gog/error-message
  '((:equal (gog-error-message '(gog-error "No auth" 4 nil))
            "No auth  (authorize again with `gog auth add <email>')")
    (:equal (gog-error-message '(gog-error "Bad flag" 2 nil)) "Bad flag")))

(cort-deftest gog/parse-time
  '((:equal (format-time-string "%F %T" (gog-parse-time "2026-11-27T10:00:00-05:00") "UTC")
            "2026-11-27 15:00:00")
    (:equal (gog-parse-time "") nil)
    (:equal (gog-parse-time nil) nil)))

(cort-deftest gog/run
  '((:equal (gog-tests--with-fake dir
              (vow-wait (gog-account-list) 10))
            '("you@example.com" "you@example.org"))
    (:equal (gog-tests--with-fake dir
              (vow-wait (gog-run-read "empty@example.com" "gmail" "search" "x") 10))
            nil)
    (:equal (gog-tests--with-fake dir
              (gog-tests--rejection (gog-run "empty@example.com" "gmail" "search" "x")))
            '(gog-error "exited with code 3" 3 nil))
    (:equal (gog-tests--with-fake dir
              (gog-tests--rejection (gog-run "broken@example.com" "gmail" "search" "x")))
            '(gog-error "No auth for gmail broken@example.com." 4 "auth_required"))
    (:equal (gog-tests--with-fake dir
              (vow-wait (gog-run "me" "auth" "list") 10)
              (gog-tests--calls dir))
            '("--gmail-no-send --json --no-input --account me auth list"))))

(cort-deftest gog/run-all
  '((:equal (gog-tests--with-fake dir
              (mapcar (lambda (pair) (cons (car pair) (gog-result-error-p (cdr pair))))
                      (vow-wait (gog-run-all '("you@example.org" "broken@example.com")
                                             "gmail" "search" "in:inbox")
                                10)))
            '(("you@example.org" . nil) ("broken@example.com" . t)))))

(cort-deftest gog/aliases
  '((:equal (gog-tests--with-fake dir
              (vow-wait (gog-load-aliases) 10)
              (list (gog-account-label "you@example.com")
                    (gog-account-label "you@example.org")
                    (gog-account-label "other@example.com")))
            '("me" "work" "other@example.com"))))


;;; gog-mail.el: search

(defun gog-tests--search (accounts)
  "Run the search \"in:inbox\" for ACCOUNTS and return the search buffer."
  (let ((buffer (generate-new-buffer "*gog-tests-search*")))
    (with-current-buffer buffer
      (gog-mail-search-mode)
      (setq gog-mail--query "in:inbox")
      (setq gog-mail--accounts accounts))
    (vow-wait (gog-mail--search buffer) 10)
    buffer))

(cort-deftest gog-mail/short-from
  '((:equal (gog-mail--short-from "Friend <friend@example.com>") "Friend")
    (:equal (gog-mail--short-from "\"Team\" <team@example.org>") "Team")
    (:equal (gog-mail--short-from "friend@example.com") "friend@example.com")
    (:equal (gog-mail--short-from "経理 <keiri@example.org>") "経理")
    (:equal (gog-mail--short-from "=?UTF-8?B?57WM55CG?= <keiri@example.org>") "経理")))

(cort-deftest gog-mail/search
  '((:equal (gog-tests--with-fake dir
              (with-current-buffer (gog-tests--search '("you@example.com" "you@example.org"))
                (prog1 (mapcar (lambda (thread)
                                 (list (gog-mail-thread-account thread)
                                       (gog-mail-thread-id thread)))
                               gog-mail--threads)
                  (kill-buffer))))
            '(("you@example.com" "t-1") ("you@example.org" "t-2") ("you@example.com" "t-3")))
    (:equal (gog-tests--with-fake dir
              (with-current-buffer (gog-tests--search '("you@example.com" "you@example.org"))
                (prog1 gog-mail--tokens (kill-buffer))))
            '(("you@example.com" . "page-2")))
    (:equal (gog-tests--with-fake dir
              (with-current-buffer (gog-tests--search '("you@example.org" "broken@example.com"))
                (prog1 (list (length gog-mail--threads) (mapcar #'car gog-mail--errors))
                  (kill-buffer))))
            '(1 ("broken@example.com")))
    (:equal (gog-tests--with-fake dir
              (with-current-buffer (gog-tests--search '("you@example.com"))
                (goto-char (point-min))
                (forward-line 1)
                (prog1 (let ((thread (gog-mail--current-thread)))
                         (list (rfc2047-decode-string (gog-mail-thread-subject thread))
                               (gog-mail--visible-labels thread)))
                  (kill-buffer))))
            '("こんにちは" "Projects"))))

(cort-deftest gog-mail/search-arguments
  '((:equal (gog-tests--with-fake dir
              (kill-buffer (gog-tests--search '("you@example.org")))
              (seq-filter (lambda (call) (string-match-p "gmail search" call))
                          (gog-tests--calls dir)))
            '("--gmail-no-send --json --no-input --account you@example.org gmail search --max 50 -- in:inbox"))))

(cort-deftest gog-mail/actions
  '((:equal (gog-tests--with-fake dir
              (with-current-buffer (gog-tests--search '("you@example.com"))
                (goto-char (point-min))
                (vow-wait (gog-mail-toggle-unread) 10)
                (prog1 (list (gog-mail-thread-labels (gog-mail--current-thread))
                             (car (last (gog-tests--calls dir))))
                  (kill-buffer))))
            '(("INBOX")
              "--gmail-no-send --json --no-input --account you@example.com gmail labels modify t-1 --remove UNREAD"))
    (:equal (gog-tests--with-fake dir
              (with-current-buffer (gog-tests--search '("you@example.com"))
                (goto-char (point-min))
                (vow-wait (gog-mail-archive) 10)
                (prog1 (list (gog-mail-thread-labels (car gog-mail--threads))
                             (gog-mail--thread-face (car gog-mail--threads))
                             (gog-mail--thread-face (cadr gog-mail--threads))
                             (car (last (gog-tests--calls dir))))
                  (kill-buffer))))
            '(("UNREAD") gog-mail-dimmed nil
              "--gmail-no-send --json --no-input --account you@example.com gmail archive --thread t-1"))))


;;; gog-mail.el: messages

(defun gog-tests--raw ()
  "Return the RFC 822 text of test/fixtures/raw.json."
  (let ((json (gog--parse-json
               (gog-tests--file (expand-file-name "fixtures" gog-tests--directory) "raw.json"))))
    (base64-decode-string (alist-get 'raw json) t)))

(cort-deftest gog-mail/mime
  '((:equal (let ((handle (gog-mail-dissect (gog-tests--raw))))
              (mapcar #'mm-handle-media-type (gog-mail-body-parts handle)))
            '("text/plain"))
    (:equal (let ((gog-mail-prefer-html t)
                  (handle (gog-mail-dissect (gog-tests--raw))))
              (mapcar #'mm-handle-media-type (gog-mail-body-parts handle)))
            (if (gog-mail--html-available-p) '("text/html") '("text/plain")))
    (:equal (let ((handle (gog-mail-dissect (gog-tests--raw))))
              (gog-mail-part-text (car (gog-mail-body-parts handle))))
            "Shall we meet at noon?\nこんにちは\n")
    (:equal (let ((handle (gog-mail-dissect (gog-tests--raw))))
              (mapcar #'gog-mail--part-filename (gog-mail-attachments handle)))
            '("menu.pdf"))))

(cort-deftest gog-mail/show
  '((:equal (gog-tests--with-fake dir
              (let ((buffer (generate-new-buffer "*gog-tests-show*"))
                    (gog-mail-mark-read-on-open nil))
                (with-current-buffer buffer
                  (gog-mail-show-mode)
                  (setq gog-mail--thread
                        (gog-mail-thread-create :account "you@example.com" :id "t-1"
                                                :subject "Lunch on Friday" :labels '("INBOX"))))
                (vow-wait (gog-mail--show buffer) 10)
                (with-current-buffer buffer
                  (prog1 (list (length gog-mail--messages)
                               buffer-invisibility-spec
                               (progn (goto-char (point-min))
                                      (search-forward "Loading...")
                                      (and (invisible-p (1- (point))) t))
                               (progn (goto-char (point-max))
                                      (search-backward "Shall we meet")
                                      (and (invisible-p (point)) t))
                               (and (string-match-p "\\[menu.pdf  application/pdf, 13 B\\]"
                                                    (buffer-string))
                                    t))
                    (kill-buffer)))))
            '(2 (gog-mail-snippet-1 gog-mail-message-0) t nil t))))


;;; gog-mail.el: drafts

(defvar gog-tests--headers
  '(((name . "From") (value . "Friend <friend@example.com>"))
    ((name . "To") (value . "you@example.com, Other <other@example.com>"))
    ((name . "Cc") (value . "team@example.org"))
    ((name . "Subject") (value . "Lunch on Friday"))
    ((name . "Date") (value . "Fri, 27 Nov 2026 10:00:00 -0500")))
  "Headers of a message as gog returns them.")

(cort-deftest gog-mail/reply-headers
  '((:equal (gog-mail-reply-headers gog-tests--headers "you@example.com" nil)
            '("Friend <friend@example.com>" "" "Re: Lunch on Friday"))
    (:equal (gog-mail-reply-headers gog-tests--headers "YOU@example.com" t)
            '("Friend <friend@example.com>" "Other <other@example.com>, team@example.org"
              "Re: Lunch on Friday"))
    (:equal (nth 2 (gog-mail-reply-headers
                    '(((name . "From") (value . "a@example.com"))
                      ((name . "Subject") (value . "Re: Hello")))
                    "you@example.com" nil))
            "Re: Hello")
    (:equal (car (gog-mail-reply-headers
                  '(((name . "From") (value . "you@example.com"))
                    ((name . "To") (value . "friend@example.com"))
                    ((name . "Subject") (value . "Hi")))
                  "you@example.com" nil))
            "friend@example.com")))

(cort-deftest gog-mail/addresses
  '((:equal (gog-mail--addresses "山田 太郎 <yamada@example.org>, friend@example.com" nil)
            '(("yamada@example.org" . "山田 太郎") ("friend@example.com")))))

(cort-deftest gog-mail/quote
  '((:equal (let ((system-time-locale "C"))
              (gog-tests--in-toronto
                (gog-mail-quote gog-tests--headers "Hello\n\nBye\n")))
            "On Fri, Nov 27 2026, Friend wrote:\n> Hello\n>\n> Bye\n")))

(cort-deftest gog-mail/draft-arguments
  '((:equal (gog-mail-draft-arguments '(:account "me" :reply-to "m-2")
                                      "friend@example.com" "" "" "Re: Lunch" "/tmp/body")
            '("gmail" "drafts" "create" "--to" "friend@example.com"
              "--subject" "Re: Lunch" "--body-file" "/tmp/body"
              "--reply-to-message-id" "m-2"))
    (:equal (gog-mail-draft-arguments '(:account "me" :forward "m-2")
                                      "a@example.com" "b@example.com" "" "Fwd: x" "/tmp/note")
            '("gmail" "drafts" "forward" "m-2" "--to" "a@example.com" "--cc" "b@example.com"
              "--note-file" "/tmp/note"))
    (:equal (gog-mail-draft-arguments '(:account "me" :reply-to "m-2" :draft-id "r-1")
                                      "friend@example.com" "" "" "Re: Lunch" "/tmp/body")
            '("gmail" "drafts" "update" "r-1"
              "--to" "friend@example.com" "--cc" "" "--bcc" ""
              "--subject" "Re: Lunch" "--body-file" "/tmp/body"
              "--reply-to-message-id" "m-2"))))

(cort-deftest gog-mail/save-draft-keeps-point
  '((:equal (gog-tests--with-fake dir
              (let ((buffer (gog-mail--draft-buffer "you@example.com" "friend@example.com" ""
                                                    "Re: Lunch" "See you at noon.\n"
                                                    (list :reply-to "m-2"))))
                (with-current-buffer buffer
                  (goto-char (point-max))
                  (let ((before (point)))
                    (vow-wait (gog-mail-save-draft-and-continue) 10)
                    (prog1 (list (= (point) before)
                                 (plist-get gog-mail--draft :draft-id)
                                 (buffer-modified-p))
                      (set-buffer-modified-p nil)
                      (kill-buffer))))))
            '(t "r-1" nil))))

(cort-deftest gog-mail/save-draft
  '((:equal (gog-tests--with-fake dir
              (let ((buffer (gog-mail--draft-buffer "you@example.com" "friend@example.com" ""
                                                    "Re: Lunch" "See you at noon.\n"
                                                    (list :reply-to "m-2"))))
                (vow-wait (with-current-buffer buffer
                            (gog-mail-save-draft))
                          10)
                (list (buffer-live-p buffer)
                      (gog-tests--file dir "body")
                      (replace-regexp-in-string "--body-file [^ ]+" "--body-file FILE"
                                                (car (last (gog-tests--calls dir)))))))
            (list nil "See you at noon.\n"
                  "--gmail-no-send --json --no-input --account you@example.com gmail drafts create --to friend@example.com --subject Re: Lunch --body-file FILE --reply-to-message-id m-2"))))


;;; gog-calendar.el

(defun gog-tests--events ()
  "Return the events of test/fixtures/events.json, merged."
  (car (gog-calendar--merge
        (list (cons "you@example.com"
                    (gog--parse-json
                     (gog-tests--file (expand-file-name "fixtures" gog-tests--directory)
                                      "events.json")))))))

(cort-deftest gog-calendar/merge
  '((:equal (gog-tests--in-toronto
              (mapcar #'gog-calendar-event-id (gog-tests--events)))
            '("e-3" "e-1" "e-2"))))

(cort-deftest gog-calendar/events-on
  '((:equal (gog-tests--in-toronto
              (mapcar #'gog-calendar-event-id
                      (gog-calendar-events-on (gog-tests--events)
                                              (gog-calendar--parse-date "2026-11-27"))))
            '("e-3" "e-1" "e-2"))
    (:equal (gog-tests--in-toronto
              (mapcar #'gog-calendar-event-id
                      (gog-calendar-events-on (gog-tests--events)
                                              (gog-calendar--parse-date "2026-11-28"))))
            '("e-3"))
    (:equal (gog-tests--in-toronto
              (mapcar #'gog-calendar-event-id
                      (gog-calendar-events-on (gog-tests--events)
                                              (gog-calendar--parse-date "2026-11-29"))))
            nil)))

(cort-deftest gog-calendar/week-start
  '((:equal (gog-tests--in-toronto
              (let ((calendar-week-start-day 1))
                (format-time-string "%F %a" (gog-calendar-week-start
                                             (gog-calendar--parse-date "2026-11-27")))))
            "2026-11-23 Mon")
    (:equal (gog-tests--in-toronto
              (let ((calendar-week-start-day 0))
                (format-time-string "%F %a" (gog-calendar-week-start
                                             (gog-calendar--parse-date "2026-11-27")))))
            "2026-11-22 Sun")))

(cort-deftest gog-calendar/time-arguments
  '((:equal (gog-tests--in-toronto
              (gog-calendar-time-arguments (gog-calendar--parse-date "2026-11-27")
                                           (gog-calendar--parse-date "2026-11-28") t))
            '("--all-day" "--from" "2026-11-27" "--to" "2026-11-29"))
    (:equal (gog-tests--in-toronto
              (gog-calendar-time-arguments (encode-time '(0 0 10 27 11 2026 nil -1 nil))
                                           (encode-time '(0 30 11 27 11 2026 nil -1 nil)) nil))
            '("--from" "2026-11-27T10:00:00-05:00" "--to" "2026-11-27T11:30:00-05:00"))))

(cort-deftest gog-calendar/load
  '((:equal (gog-tests--with-fake dir
              (gog-tests--in-toronto
                (let ((buffer (generate-new-buffer "*gog-tests-calendar*"))
                      (gog-calendar--calendars nil))
                  (with-current-buffer buffer
                    (gog-calendar-mode)
                    (setq gog-calendar--start (gog-calendar--parse-date "2026-11-23"))
                    (setq gog-calendar--accounts '("you@example.com"))
                    (setq gog-calendar--target (gog-calendar--parse-date "2026-11-27")))
                  (vow-wait (gog-calendar--load buffer) 10)
                  (with-current-buffer buffer
                    (prog1 (list (looking-at-p "Fri 2026-11-27")
                                 (and (string-match-p "Fri 2026-11-27[a-z ]*\n  all-day      me       Personal         Trip\n  all-day      me       Holidays         Holiday\n  14:00-15:00  me       Personal         Design review  @ Room 1"
                                                      (buffer-string))
                                      t)
                                 (seq-find (lambda (call) (string-match-p "calendar events" call))
                                           (gog-tests--calls dir)))
                      (kill-buffer))))))
            '(t t "--gmail-no-send --json --no-input --account you@example.com calendar events --all --from 2026-11-23T00:00:00-05:00 --to 2026-11-30T00:00:00-05:00 --max 250 --all-pages"))))


;;; gog-dashboard.el

(cort-deftest gog-dashboard/load
  '((:equal (gog-tests--with-fake dir
              (gog-tests--in-toronto
                (let ((buffer (generate-new-buffer "*gog-tests-dashboard*"))
                      (gog-calendar--calendars nil))
                  (with-current-buffer buffer
                    (gog-dashboard-mode)
                    (setq gog-dashboard--accounts '("you@example.com")))
                  (vow-wait (gog-dashboard--load buffer) 10)
                  (with-current-buffer buffer
                    (prog1 (list (length gog-dashboard--threads)
                                 (and (string-match-p "\\`Mail: is:unread in:inbox  1\n" (buffer-string)) t)
                                 (progn (goto-char (point-min))
                                        (gog-dashboard-next-item)
                                        (gog-mail-thread-id (get-text-property (point) 'gog-mail-thread)))
                                 (seq-find (lambda (call) (string-match-p "gmail search" call))
                                           (gog-tests--calls dir)))
                      (kill-buffer))))))
            '(2 t "t-1"
                "--gmail-no-send --json --no-input --account you@example.com gmail search --max 20 -- is:unread in:inbox"))))

(cort-deftest gog-dashboard/mail-status
  '((:equal (let ((thread (gog-mail-thread-create :labels '("STARRED")))
                  (gog-dashboard-mail-query "is:unread OR is:starred"))
              (list (gog-dashboard--matching-thread-p thread)
                    (let ((gog-dashboard-mail-query "is:unread in:inbox"))
                      (gog-dashboard--matching-thread-p thread))
                    (progn (setf (gog-mail-thread-state thread) 'archived)
                           (gog-dashboard--matching-thread-p thread))))
            '(t nil nil))
    (:equal (gog-tests--with-fake dir
              (with-temp-buffer
                (gog-dashboard-mode)
                (setq gog-dashboard--accounts '("you@example.com"))
                (cl-letf (((symbol-function 'gog-run-all)
                           (lambda (_accounts service &rest _args)
                             (vow-resolved
                              (when (equal service "calendar")
                                '(("you@example.com" gog-error "Calendar failed" 1 nil)))))))
                  (vow-wait (gog-dashboard--load (current-buffer)) 10))
                (and (string-search "No threads match" (buffer-string))
                     (string-search "Calendar failed" (buffer-string)) t)))
            t)))

(cort-deftest gog/timeout
  '((:equal (gog-tests--with-fake dir
              (let* ((gog-process-timeout 0.1)
                     (before (process-list))
                     (reason (gog-tests--rejection
                              (gog-run "slow@example.com" "gmail" "search" "x"))))
                (list (cadr reason)
                      (seq-difference (process-list) before))))
            '("gog timed out after 0.1 seconds" nil))))

(cort-deftest gog/temporary-file-on-error
  '((:equal (let (file)
              (unwind-protect
                  (progn
                    (ignore-errors
                      (gog-with-text-file "hello" (lambda (path)
                                                    (setq file path)
                                                    (error "Failed to start"))))
                    (file-exists-p file))
                (when (and file (file-exists-p file))
                  (delete-file file))))
            nil)))

(cort-deftest gog-mail/reopen-frees-parts
  '((:equal (gog-tests--with-fake dir
              (save-window-excursion
                (let* ((gog-mail-mark-read-on-open nil)
                       (thread (gog-mail-thread-create :account "you@example.com"
                                                       :id "t-1" :subject "Lunch"))
                       (buffer (gog-mail-show-thread thread)))
                  (unwind-protect
                      (with-current-buffer buffer
                        (vow-wait (gog-mail--show buffer) 10)
                        (let* ((handle (gog-mail-message-handle (cadr gog-mail--messages)))
                               (part (mm-handle-buffer (car (gog-mail--leaves handle)))))
                          (gog-mail-show-thread thread)
                          (buffer-live-p part)))
                    (kill-buffer buffer)))))
            nil)))

(cort-deftest gog-mail/draft-edited-during-save
  '((:equal (gog-tests--with-fake dir
              (save-window-excursion
                (let ((buffer (gog-mail--draft-buffer "you@example.com" "friend@example.com"
                                                     "" "予定: 100% \"はい\"" "一行目\n" nil)))
                  (unwind-protect
                      (with-current-buffer buffer
                        (let ((saving (gog-mail-save-draft)))
                          (goto-char (point-max))
                          (insert "二行目\n")
                          (vow-wait saving 10)
                          (and (buffer-live-p buffer)
                               (list (buffer-modified-p)
                                     (plist-get gog-mail--draft :draft-id)
                                     (gog-tests--file dir "body")))))
                    (when (buffer-live-p buffer)
                      (with-current-buffer buffer (set-buffer-modified-p nil))
                      (kill-buffer buffer))))))
            '(t "r-1" "一行目\n"))))

(cort-deftest gog-calendar/ignore-old-load
  '((:equal (gog-tests--with-fake dir
              (with-temp-buffer
                (gog-calendar-mode)
                (setq gog-calendar--start (gog-calendar--parse-date "2026-11-23")
                      gog-calendar--accounts '("you@example.com"))
                (let ((slow (vow-with-resolvers))
                      (fast (vow-with-resolvers))
                      (started (vow-with-resolvers)))
                  (cl-letf (((symbol-function 'gog-run-all)
                             (lambda (_accounts &rest args)
                               (if (string-prefix-p "2026-11-23" (cadr (member "--from" args)))
                                   (progn (funcall (cadr started)) (car slow))
                                 (car fast)))))
                    (let ((old (gog-calendar--revert)))
                      (vow-wait (car started) 10)
                      (setq gog-calendar--start (gog-calendar--parse-date "2026-11-30"))
                      (let ((new (gog-calendar--revert)))
                        (funcall (cadr fast) nil)
                        (vow-wait new 10))
                      (funcall (cadr slow)
                               '(("you@example.com" . ((events . (((id . "old")
                                                                  (summary . "Old event")
                                                                  (start (date . "2026-11-24"))
                                                                  (end (date . "2026-11-25")))))))))
                      (vow-wait old 10)
                      (mapcar #'gog-calendar-event-id gog-calendar--events))))))
            nil)))

(cort-deftest gog/kill-buffer-cancels-read
  '((:equal (gog-tests--with-fake dir
              (let ((buffer (generate-new-buffer " *gog-tests-cancel*"))
                    (before (process-list))
                    running)
                (with-current-buffer buffer
                  (let ((gog--process-load (gog--begin-load)))
                    (setq running (gog-run "slow@example.com" "gmail" "search" "x"))))
                (kill-buffer buffer)
                (list (car (gog-tests--rejection running))
                      (seq-difference (process-list) before))))
            '(vow-buffer-killed nil))))

(cort-deftest gog-mail/threads-with-the-same-subject
  '((:equal (gog-tests--with-fake dir
              (save-window-excursion
                (let* ((first (gog-mail-show-thread
                               (gog-mail-thread-create :account "you@example.com"
                                                       :id "t-1" :subject "Lunch")))
                       (second (gog-mail-show-thread
                                (gog-mail-thread-create :account "you@example.org"
                                                        :id "t-1" :subject "Lunch"))))
                  (unwind-protect
                      (list (eq first second)
                            (with-current-buffer first
                              (gog-mail-thread-account gog-mail--thread)))
                    (kill-buffer first)
                    (when (buffer-live-p second)
                      (kill-buffer second))))))
            '(nil "you@example.com"))))

(cort-deftest gog-calendar/read-time
  '((:equal (gog-tests--in-toronto
              (let ((org-read-date-popup-calendar nil))
                (mapcar (lambda (answer)
                          (cl-letf (((symbol-function 'read-string)
                                     (lambda (&rest _) answer)))
                            (pcase-let ((`(,time . ,all-day) (gog-calendar--read-time "Start:")))
                              (list (format-time-string (if all-day "%F" "%F %R") time)
                                    all-day))))
                        '("2026-12-05 10:00" "2026-12-05"))))
            '(("2026-12-05 10:00" nil) ("2026-12-05" t)))))

(cort-deftest gog-mail/search-error-footer
  '((:equal (with-temp-buffer
              (setq gog-mail--query "in:inbox"
                    gog-mail--errors '(("broken@example.com" . "No auth")))
              (list (not (null (string-match-p "Search returned errors" (gog-mail--footer))))
                    (string-match-p "No threads match" (gog-mail--footer))))
            '(t nil))))

(cort-deftest gog-mail/search-query-spaces
  '((:equal (cl-letf (((symbol-function 'completing-read)
                       (lambda (&rest _)
                         (when (eq (lookup-key minibuffer-local-completion-map (kbd "SPC"))
                                   #'self-insert-command)
                           "-in:inbox \"100%\""))))
              (gog-mail--read-query))
            "-in:inbox \"100%\"")))

(cort-deftest gog-mail/retry-next-page
  '((:equal (gog-tests--with-fake dir
              (let ((buffer (gog-tests--search '("you@example.com" "broken@example.com"))))
                (unwind-protect
                    (with-current-buffer buffer
                      (vow-wait (gog-mail-search-next-page) 10)
                      (let ((failed (list (mapcar #'car gog-mail--errors) gog-mail--tokens)))
                        (vow-wait (gog-mail-search-next-page) 10)
                        (list failed (mapcar #'car gog-mail--errors)
                              gog-mail--tokens
                              (mapcar #'gog-mail-thread-id gog-mail--threads))))
                  (kill-buffer buffer))))
            '((("broken@example.com" "you@example.com") (("you@example.com" . "page-2")))
              ("broken@example.com") nil ("t-1" "t-3" "t-4")))))

(cort-deftest gog-calendar/multi-day-details
  '((:equal (gog-tests--in-toronto
              (save-window-excursion
                (with-temp-buffer
                  (let ((inhibit-read-only t))
                    (gog-calendar-mode)
                    (gog-calendar--insert-event (car (gog-tests--events)))
                    (goto-char (point-min))
                    (gog-calendar-show-event)
                    (with-current-buffer "*gog-event*"
                      (prog1 (and (string-match-p "2026-11-26 - 2026-11-28 (all day)" (buffer-string)) t)
                        (kill-buffer)))))))
            t)))

(cort-deftest gog-calendar/overnight-details
  '((:equal (gog-tests--in-toronto
              (gog-calendar--event-when
               (gog-calendar-event-create
                :start (gog-parse-time "2026-11-27T23:00:00-05:00")
                :end (gog-parse-time "2026-11-28T01:30:00-05:00"))))
            "2026-11-27 Fri 23:00 - 2026-11-28 Sat 01:30")))


(cort-deftest gog/structured-error-and-invalid-json
  '((:equal (gog-tests--with-fake dir
              (gog-tests--rejection
               (gog-run "structured@example.com" "gmail" "search" "x")))
            '(gog-error "Wait and retry. Further details." 8 "rate_limit"))
    (:equal (gog-tests--with-fake dir
              (vow-wait (gog-run-all '("invalid@example.com" "empty@example.com")
                                    "gmail" "search" "x") 10))
            '(("invalid@example.com" gog-error "gog returned invalid JSON" nil invalid-json)
              ("empty@example.com")))
    (:equal (gog--error-data '(vow-process-failed ("gog") signal 3 ""))
            '("terminated by signal 3" nil nil))))

(cort-deftest gog/retry-alias-list
  '((:equal (gog-tests--with-fake dir
              (write-region "" nil (expand-file-name "fail-alias-list" dir) nil 'silent)
              (vow-wait (gog-load-aliases) 10)
              (let ((before (gog-account-label "you@example.com")))
                (vow-wait (gog-load-aliases) 10)
                (list before (gog-account-label "you@example.com"))))
            '("you@example.com" "me"))))

(cort-deftest gog/change-mode-cancels-read
  '((:equal (gog-tests--with-fake dir
              (with-temp-buffer
                (text-mode)
                (let* ((before (process-list))
                       (gog--process-load (gog--begin-load))
                       (running (gog-run "slow@example.com" "gmail" "search" "x")))
                  (fundamental-mode)
                  (list (car (gog-tests--rejection running))
                        (seq-difference (process-list) before)))))
            '(vow-buffer-killed nil))))

(cort-deftest gog-mail/folded-headers
  '((:equal (gog-mail--header '(((value . "Unknown"))
                                ((name . "sUbJeCt") (value . "One\r\n two")))
                              "Subject")
            "One two")
    (:equal (gog-mail--header '(((name . "Subject"))) "Subject") nil)))

(cort-deftest gog-mail/named-text-attachment
  '((:equal (let ((handle (gog-mail-dissect
                           (encode-coding-string
                            "MIME-Version: 1.0\r\nContent-Type: text/plain; name=\"note.txt\"\r\n\r\nExample\r\n"
                            'us-ascii))))
              (unwind-protect
                  (list (gog-mail-body-parts handle)
                        (mapcar #'gog-mail--part-filename (gog-mail-attachments handle)))
                (mm-destroy-parts handle)))
            '(nil ("note.txt")))))

(cort-deftest gog-mail/unconfirmed-draft-stays-open
  '((:equal (gog-tests--with-fake dir
              (save-window-excursion
                (let ((buffer (gog-mail--draft-buffer "invalid@example.com" "friend@example.com"
                                                     "" "Example" "Example\n" nil))
                      reports)
                  (unwind-protect
                      (with-current-buffer buffer
                        (set-buffer-modified-p t)
                        (cl-letf (((symbol-function 'gog-report)
                                   (lambda (reason) (push reason reports))))
                          (vow-wait (gog-mail-save-draft) 10))
                        (and (buffer-live-p buffer)
                             (list (buffer-modified-p) gog-mail--saving-draft
                                   (plist-get gog-mail--draft :draft-id)
                                   (nth 3 (car reports)))))
                    (when (buffer-live-p buffer)
                      (with-current-buffer buffer (set-buffer-modified-p nil))
                      (kill-buffer buffer))))))
            '(t nil nil missing-draft-id))))

(cort-deftest gog-calendar/invalid-and-multiline-events
  '((:equal (gog-tests--in-toronto
              (pcase-let* ((`(,events ,errors)
                            (gog-calendar--merge
                             '(("you@example.com"
                                (events . (((id . "e-bad") (start (date . "2026-02-30")))
                                           ((id . "e-dst") (start (date . "2026-11-01"))
                                            (summary . "First\n second")
                                            (location . "Room\r\n 1"))))))))
                           (event (car events)))
                (with-temp-buffer
                  (gog-calendar--insert-event event)
                  (list (mapcar #'gog-calendar-event-id events) errors
                        (round (float-time (time-subtract (gog-calendar-event-end event)
                                                         (gog-calendar-event-start event))))
                        (how-many "\n" (point-min) (point-max))
                        (and (string-match-p "First second  @ Room 1" (buffer-string)) t)
                        (gog-calendar-event-location event)))))
            '(("e-dst") (("you@example.com" . "Ignored 1 invalid calendar event"))
              90000 1 t "Room\r\n 1"))))

(cort-deftest gog-calendar/change-stale-mode
  '((:equal (with-temp-buffer
              (gog-calendar-mode)
              (let ((callback (gog-calendar--after-change "changed an event")))
                (fundamental-mode)
                (setq-local revert-buffer-function (lambda (&rest _) (error "Wrong mode")))
                (funcall callback nil)
                t))
            t)))

(cort-deftest gog/copy-links-in-views
  '((:equal (gog-tests--with-fake dir
              (let ((search (gog-tests--search '("you@example.com")))
                    (kill-ring nil)
                    (interprogram-cut-function nil)
                    (thread (gog-mail-thread-create :account "you@example.org" :id "t-1"))
                    (event (gog-calendar-event-create :link "https://calendar.example.org/event/e-1"))
                    records)
                (unwind-protect
                    (progn
                      (with-current-buffer search
                        (goto-char (point-min))
                        (vow-wait (call-interactively (key-binding (kbd "W"))) 10)
                        (push (car kill-ring) records))
                      (with-temp-buffer
                        (gog-mail-show-mode)
                        (setq gog-mail--thread thread)
                        (vow-wait (call-interactively (key-binding (kbd "W"))) 10)
                        (push (car kill-ring) records))
                      (with-temp-buffer
                        (gog-calendar-mode)
                        (let ((inhibit-read-only t))
                          (insert (propertize "event\n" 'gog-calendar-event event)))
                        (goto-char (point-min))
                        (call-interactively (key-binding (kbd "W")))
                        (push (car kill-ring) records))
                      (with-temp-buffer
                        (gog-dashboard-mode)
                        (let ((inhibit-read-only t))
                          (insert (propertize "thread\n" 'gog-mail-thread thread)
                                  (propertize "event\n" 'gog-calendar-event event)))
                        (goto-char (point-min))
                        (vow-wait (call-interactively (key-binding (kbd "W"))) 10)
                        (push (car kill-ring) records)
                        (forward-line)
                        (call-interactively (key-binding (kbd "W")))
                        (push (car kill-ring) records))
                      (nreverse records))
                  (kill-buffer search))))
            '("https://mail.example.com/threads/t-1"
              "https://mail.example.org/threads/t-1"
              "https://calendar.example.org/event/e-1"
              "https://mail.example.org/threads/t-1"
              "https://calendar.example.org/event/e-1"))
    (:equal (with-temp-buffer
              (insert (propertize "event" 'gog-calendar-event
                                  (gog-calendar-event-create :link "")))
              (goto-char (point-min))
              (condition-case err (gog-calendar-copy-link) (user-error err)))
            '(user-error "The event has no link"))
    (:equal (gog-tests--with-fake dir
              (gog-tests--rejection
               (gog-mail--thread-url (gog-mail-thread-create :account "empty@example.com" :id "t-1"))))
            '(gog-error "The thread has no link" nil missing-link))))

(cort-deftest gog-mail/draft-forbid-send
  '((:equal (save-window-excursion
              (let* ((sent nil)
                     (send-mail-function (lambda () (setq sent t)))
                     (message-send-mail-function (lambda () (setq sent t)))
                     (buffer (gog-mail--draft-buffer "you@example.com" "friend@example.com"
                                                     "" "Subject" "Body\n" nil)))
                (unwind-protect
                    (with-current-buffer buffer
                      (save-excursion
                        (goto-char (point-min))
                        (insert "From: you@example.com\n"))
                      (set-buffer-modified-p nil)
                      (list (command-remapping 'message-send)
                            (command-remapping 'message-send-and-exit)
                            (car (condition-case err (message-send) (user-error err)))
                            (car (condition-case err (message-send-and-exit) (user-error err)))
                            sent))
                  (when (buffer-live-p buffer)
                    (with-current-buffer buffer (set-buffer-modified-p nil))
                    (kill-buffer buffer)))))
            '(gog-mail-save-draft gog-mail-save-draft user-error user-error nil))))

(cort-deftest gog-mail/draft-update-clears-cc-bcc
  '((:equal (gog-tests--with-fake dir
              (save-window-excursion
                (let ((buffer (gog-mail--draft-buffer "you@example.com" "friend@example.com"
                                                      "team@example.org" "Re: Lunch" "Hello\n"
                                                      (list :reply-to "m-2"))))
                  (unwind-protect
                      (with-current-buffer buffer
                        (vow-wait (gog-mail-save-draft-and-continue) 10)
                        (goto-char (point-min))
                        (re-search-forward "^Cc: .*$")
                        (replace-match "Cc: ")
                        (vow-wait (gog-mail-save-draft-and-continue) 10)
                        (replace-regexp-in-string "--body-file [^ ]+" "--body-file FILE"
                                                  (car (last (gog-tests--calls dir)))))
                    (when (buffer-live-p buffer)
                      (with-current-buffer buffer (set-buffer-modified-p nil))
                      (kill-buffer buffer))))))
            "--gmail-no-send --json --no-input --account you@example.com gmail drafts update r-1 --to friend@example.com --cc  --bcc  --subject Re: Lunch --body-file FILE --reply-to-message-id m-2")))

(cort-deftest gog-mail/draft-kill-query
  '((:equal (save-window-excursion
              (let ((asked 0)
                    (clean (gog-mail--draft-buffer "you@example.com" "a@example.com" "" "S" "B" nil))
                    (dirty (gog-mail--draft-buffer "you@example.com" "a@example.com" "" "S" "B" nil)))
                (unwind-protect
                    (progn
                      (cl-letf (((symbol-function 'y-or-n-p)
                                 (lambda (_) (cl-incf asked) nil)))
                        (kill-buffer clean))
                      (let ((clean-killed (not (buffer-live-p clean)))
                            (clean-asked asked))
                        (with-current-buffer dirty
                          (goto-char (point-max))
                          (insert "edit"))
                        (let ((refused-kill
                               (cl-letf (((symbol-function 'y-or-n-p)
                                          (lambda (_) (cl-incf asked) nil)))
                                 (kill-buffer dirty)
                                 (buffer-live-p dirty)))
                              (refused-exit
                               (cl-letf (((symbol-function 'y-or-n-p)
                                          (lambda (_) nil)))
                                 (run-hook-with-args-until-failure 'kill-emacs-query-functions))))
                          (list clean-killed clean-asked refused-kill refused-exit))))
                  (dolist (buf (list clean dirty))
                    (when (buffer-live-p buf)
                      (with-current-buffer buf (set-buffer-modified-p nil))
                      (kill-buffer buf))))))
            '(t 0 t nil))))

(cort-deftest gog/mutating-exit-3-fails
  '((:equal (gog-tests--with-fake dir
              (let ((buffer (gog-tests--search '("you@example.com")))
                    reports)
                (unwind-protect
                    (with-current-buffer buffer
                      (write-region "" nil (expand-file-name "mutate-exit-3" dir) nil 'silent)
                      (goto-char (point-min))
                      (cl-letf (((symbol-function 'gog-report)
                                 (lambda (reason) (push reason reports))))
                        (vow-wait (gog-mail-archive) 10)
                        (goto-char (point-min))
                        (vow-wait (gog-mail-toggle-unread) 10))
                      (list (gog-mail-thread-labels (car gog-mail--threads))
                            (gog-mail-thread-state (car gog-mail--threads))
                            (mapcar (lambda (r) (list (car r) (nth 2 r))) (nreverse reports))))
                  (kill-buffer buffer))))
            '(("UNREAD" "INBOX") nil ((gog-error 3) (gog-error 3))))))

(cort-deftest gog/url-scheme-and-sanitization
  '((:equal (gog-tests--with-fake dir
              (let ((browsed nil))
                (cl-letf (((symbol-function 'browse-url)
                           (lambda (url &rest _) (push url browsed))))
                  (list
                   (with-temp-buffer
                     (gog-calendar-mode)
                     (let ((inhibit-read-only t))
                       (insert (propertize "e1\n" 'gog-calendar-event
                                           (gog-calendar-event-create :link "file:///etc/passwd"))
                               (propertize "e2\n" 'gog-calendar-event
                                           (gog-calendar-event-create :link "javascript:alert(1)"))))
                     (goto-char (point-min))
                     (let ((r1 (car (condition-case err (gog-calendar-browse) (user-error err)))))
                       (forward-line 1)
                       (list r1 (car (condition-case err (gog-calendar-browse) (user-error err))))))
                   (with-temp-buffer
                     (gog-mail-show-mode)
                     (setq gog-mail--thread (gog-mail-thread-create :account "fileurl@example.com" :id "t-1"))
                     (let ((r1 (car (condition-case err (gog-mail-browse) (user-error err)))))
                       (setq gog-mail--thread (gog-mail-thread-create :account "jsurl@example.com" :id "t-1"))
                       (list r1 (car (condition-case err (gog-mail-browse) (user-error err))))))
                   browsed))))
            '((user-error user-error) (user-error user-error) nil))
    (:equal (gog--one-line "report\u202egnp.exe\u0007\u007f\u0085\u2066")
            "reportgnp.exe")
    (:equal (let ((handle (gog-mail-dissect
                           (encode-coding-string
                            (concat "MIME-Version: 1.0\r\n"
                                    "Content-Type: application/octet-stream\r\n"
                                    "Content-Disposition: attachment; filename*=utf-8''doc%E2%80%AEfdp.scr\r\n\r\n"
                                    "abc\r\n")
                            'us-ascii))))
              (unwind-protect
                  (with-temp-buffer
                    (gog-mail--insert-attachment (car (gog-mail-attachments handle)))
                    (list (not (null (string-search "docfdp.scr" (buffer-string))))
                          (string-search "\u202e" (buffer-string))))
                (mm-destroy-parts handle)))
            '(t nil))))

(cort-deftest gog/temp-file-modes-and-cancellable-wait
  '((:equal (let ((orig (default-file-modes))
                  modes)
              (unwind-protect
                  (progn
                    (set-default-file-modes #o755)
                    (vow-wait
                     (gog-with-text-file "secret"
                                         (lambda (path)
                                           (setq modes (logand (file-modes path) #o777))
                                           (vow-resolved t)))
                     10)
                    modes)
                (set-default-file-modes orig)))
            #o600)
    (:equal (gog-tests--with-fake dir
              (write-region "" nil (expand-file-name "slow-auth-list" dir) nil 'silent)
              (let ((before (process-list))
                    (inhibit-quit nil)
                    (timer (run-at-time 0.05 nil (lambda () (setq quit-flag t)))))
                (unwind-protect
                    (list (condition-case nil
                              (progn (gog-mail--read-account) 'completed)
                            (quit 'quit))
                          (seq-difference (process-list) before))
                  (cancel-timer timer)
                  (setq quit-flag nil))))
            '(quit nil))))

(cort-deftest gog-mail/label-normalization-and-comma
  '((:equal (gog-tests--with-fake dir
              (let ((buffer (gog-tests--search '("you@example.com")))
                    offered)
                (unwind-protect
                    (with-current-buffer buffer
                      (goto-char (point-min))
                      (forward-line 1)
                      (let* ((thread (gog-mail--current-thread))
                             (initial (gog-mail--visible-labels thread)))
                        (cl-letf (((symbol-function 'completing-read)
                                   (lambda (_prompt collection &rest _)
                                     (setq offered collection)
                                     "Tax, 2026")))
                          (vow-wait (gog-mail-add-label) 10))
                        (let ((after-add (gog-mail--visible-labels thread))
                              (add-call (car (last (gog-tests--calls dir)))))
                          (cl-letf (((symbol-function 'completing-read)
                                     (lambda (&rest _) "Projects")))
                            (vow-wait (gog-mail-remove-label) 10))
                          (list initial
                                (not (null (member "Projects" offered)))
                                (not (null (member "Tax, 2026" offered)))
                                after-add
                                add-call
                                (gog-mail--visible-labels thread)
                                (car (last (gog-tests--calls dir)))))))
                  (kill-buffer buffer))))
            '("Projects" nil t "Projects Tax, 2026"
              "--gmail-no-send --json --no-input --account you@example.com gmail labels modify t-3 --add Label_2"
              "Tax, 2026"
              "--gmail-no-send --json --no-input --account you@example.com gmail labels modify t-3 --remove Label_1"))))

(cort-deftest gog-mail/trash-empty-thread
  '((:equal (gog-tests--with-fake dir
              (let ((buffer (gog-tests--search '("you@example.com")))
                    reports)
                (unwind-protect
                    (with-current-buffer buffer
                      (write-region "" nil (expand-file-name "empty-thread-get" dir) nil 'silent)
                      (goto-char (point-min))
                      (cl-letf (((symbol-function 'y-or-n-p) (lambda (_) t))
                                ((symbol-function 'gog-report)
                                 (lambda (reason) (push reason reports))))
                        (vow-wait (gog-mail-trash) 10))
                      (list (gog-mail-thread-state (car gog-mail--threads))
                            (seq-some (lambda (c) (string-search "gmail trash" c))
                                      (gog-tests--calls dir))
                            (car (car reports))))
                  (kill-buffer buffer))))
            '(nil nil gog-error))))

(cort-deftest gog-mail/reply-special-names-and-forward
  '((:equal (let* ((headers '(((name . "From") (value . "\"Yamada, Taro\" <taro@example.com>"))
                              ((name . "To") (value . "you@example.com, \"Team (Dev)\" <dev@example.org>"))
                              ((name . "Subject") (value . "Report"))))
                   (reply (gog-mail-reply-headers headers "you@example.com" t)))
              (list (gog-mail-parse-addresses (nth 0 reply))
                    (gog-mail-parse-addresses (nth 1 reply))))
            '((("taro@example.com" . "Yamada, Taro"))
              (("dev@example.org" . "Team (Dev)"))))
    (:equal (gog-tests--with-fake dir
              (save-window-excursion
                (write-region "" nil (expand-file-name "fail-alias-list" dir) nil 'silent)
                (with-temp-buffer
                  (gog-mail-show-mode)
                  (setq gog-mail--thread (gog-mail-thread-create :account "me" :id "t-1" :subject "Lunch"))
                  (vow-wait (gog-mail-reply-all) 10))
                (let ((draft (get-buffer "*gog-draft: me*")))
                  (unwind-protect
                      (with-current-buffer draft
                        (save-excursion
                          (save-restriction
                            (message-narrow-to-headers)
                            (message-fetch-field "Cc"))))
                    (when (buffer-live-p draft)
                      (with-current-buffer draft (set-buffer-modified-p nil))
                      (kill-buffer draft))))))
            "team@example.org")
    (:equal (gog-tests--with-fake dir
              (save-window-excursion
                (let (draft)
                  (unwind-protect
                      (progn
                        (with-temp-buffer
                          (gog-mail-show-mode)
                          (setq gog-mail--thread
                                (gog-mail-thread-create :account "you@example.com" :id "t-1" :subject "Fwd: Lunch")
                                gog-mail--messages
                                (list (gog-mail-message-create
                                       :id "m-2"
                                       :headers '(((name . "Subject") (value . "Fwd: Lunch")))
                                       :start 1
                                       :snippet "")))
                          (let ((inhibit-read-only t)) (insert "msg\n"))
                          (goto-char (point-min))
                          (vow-wait (gog-mail-forward) 10))
                        (setq draft (car (seq-filter (lambda (b)
                                                       (string-prefix-p "*gog-draft:" (buffer-name b)))
                                                     (buffer-list))))
                        (with-current-buffer draft
                          (goto-char (point-min))
                          (end-of-line)
                          (insert "friend@example.com")
                          (let ((subj (save-excursion
                                        (save-restriction
                                          (message-narrow-to-headers)
                                          (message-fetch-field "Subject"))))
                                (before (gog-mail--draft-header-line))
                                (saving (gog-mail-save-draft)))
                            ;; An edit during the save keeps the buffer open.
                            (goto-char (point-max))
                            (insert "edit\n")
                            (vow-wait saving 10)
                            (let ((hline (gog-mail--draft-header-line)))
                              (list subj
                                    (string-search "C-x C-s" before)
                                    (not (null (string-search "Gmail" hline)))
                                    (string-search "C-x C-s" hline))))))
                    (when (and draft (buffer-live-p draft))
                      (with-current-buffer draft (set-buffer-modified-p nil))
                      (kill-buffer draft))))))
            '("Fwd: Lunch" nil t nil))))

(cort-deftest gog-calendar/validation-partial-edit-and-timezone
  '((:equal (gog-tests--with-fake dir
              (gog-tests--in-toronto
                (let ((t1 (encode-time '(0 0 14 27 11 2026 nil -1 nil)))
                      (t2 (encode-time '(0 0 13 27 11 2026 nil -1 nil)))
                      (d1 (gog-calendar--parse-date "2026-11-28"))
                      (d2 (gog-calendar--parse-date "2026-11-27")))
                  (list
                   (car (condition-case err
                            (gog-calendar-create-event "you@example.com" "Meet" t1 t2 nil "")
                          (user-error err)))
                   (car (condition-case err
                            (gog-calendar-create-event "you@example.com" "Meet" t1 t1 nil "")
                          (user-error err)))
                   (car (condition-case err
                            (gog-calendar-create-event "you@example.com" "Trip" d1 d2 t "")
                          (user-error err)))
                   (car (condition-case err
                            (gog-calendar-create-event "you@example.com" "   " d2 d1 t "")
                          (user-error err)))
                   (gog-tests--calls dir)))))
            '(user-error user-error user-error user-error nil))
    (:equal (gog-tests--with-fake dir
              (gog-tests--in-toronto
                (let ((t1 (encode-time '(0 0 14 27 11 2026 nil -1 nil)))
                      (t2 (encode-time '(0 0 15 27 11 2026 nil -1 nil)))
                      (d1 (gog-calendar--parse-date "2026-11-27")))
                  (vow-wait (gog-calendar-create-event "you@example.com" "Timed" t1 t2 nil "") 10)
                  (vow-wait (gog-calendar-create-event "you@example.com" "AllDay" d1 d1 t "") 10)
                  (gog-tests--calls dir))))
            '("--gmail-no-send --json --no-input --account you@example.com calendar create primary --summary Timed --from 2026-11-27T14:00:00-05:00 --to 2026-11-27T15:00:00-05:00 --timezone America/Toronto"
              "--gmail-no-send --json --no-input --account you@example.com calendar create primary --summary AllDay --all-day --from 2026-11-27 --to 2026-11-28"))
    (:equal (gog-tests--with-fake dir
              (gog-tests--in-toronto
                (let* ((org-read-date-popup-calendar nil)
                       (event (gog-calendar--event-from-json
                               "you@example.com"
                               '((id . "e-2")
                                 (calendarId . "you@example.com")
                                 (summary . "Design review")
                                 (location . "Room 1")
                                 (start (dateTime . "2026-11-27T14:00:00-05:00")
                                        (timeZone . "Europe/Rome"))
                                 (end (dateTime . "2026-11-27T15:00:00-05:00")
                                      (timeZone . "America/New_York"))))))
                  (with-temp-buffer
                    (gog-calendar-mode)
                    (setq-local revert-buffer-function #'ignore)
                    (let ((inhibit-read-only t))
                      (insert (propertize "event\n" 'gog-calendar-event event)))
                    (goto-char (point-min))
                    (let ((answers '("Design review" "" "" "Room 1")))
                      (cl-letf (((symbol-function 'read-string)
                                 (lambda (&rest _) (pop answers))))
                        (vow-wait (gog-calendar-edit-event) 10)))
                    (let ((answers '("Updated review" "" "" "Room 1")))
                      (cl-letf (((symbol-function 'read-string)
                                 (lambda (&rest _) (pop answers))))
                        (vow-wait (gog-calendar-edit-event) 10)))
                    (let ((answers '("Updated review" "2026-11-27 16:00" "2026-11-27 17:00" "Room 1")))
                      (cl-letf (((symbol-function 'read-string)
                                 (lambda (&rest _) (pop answers))))
                        (vow-wait (gog-calendar-edit-event) 10)))
                    (gog-tests--calls dir)))))
            '("--gmail-no-send --json --no-input --account you@example.com calendar update you@example.com e-2 --summary Updated review"
              "--gmail-no-send --json --no-input --account you@example.com calendar update you@example.com e-2 --summary Updated review --from 2026-11-27T16:00:00-05:00 --to 2026-11-27T17:00:00-05:00 --start-timezone Europe/Rome --end-timezone America/New_York"))
    (:equal (with-temp-buffer
              (gog-calendar-mode)
              (let ((inhibit-read-only t))
                (insert (propertize "event\n" 'gog-calendar-event
                                    (gog-calendar-event-create :id "e-no-cal" :summary "Orphan"))))
              (goto-char (point-min))
              (cl-letf (((symbol-function 'y-or-n-p)
                         (lambda (_) (error "Prompted before checking calendar"))))
                (list (car (condition-case err (gog-calendar-delete-event) (user-error err)))
                      (car (condition-case err (gog-calendar-edit-event) (user-error err)))
                      (car (condition-case err (gog-calendar-respond "accepted") (user-error err))))))
            '(user-error user-error user-error))))

(cort-deftest gog/cross-buffer-sync-and-navigation
  '((:equal (gog-tests--with-fake dir
              (gog-tests--in-toronto
                (let ((search (gog-tests--search '("you@example.com")))
                      (dash (generate-new-buffer "*gog-tests-dash-sync*")))
                  (unwind-protect
                      (progn
                        (with-current-buffer dash
                          (gog-dashboard-mode)
                          (setq gog-dashboard--accounts '("you@example.com")))
                        (vow-wait (gog-dashboard--load dash) 10)
                        (with-current-buffer search
                          (goto-char (point-min))
                          (vow-wait (gog-mail-archive) 10))
                        (with-current-buffer dash
                          (goto-char (point-min))
                          (let ((heading-zero (not (null (string-match-p "\\`Mail: is:unread in:inbox  0\n"
                                                                         (buffer-string)))))
                                (t1-state (gog-mail-thread-state (car gog-dashboard--threads))))
                            (gog-dashboard-next-item)
                            (gog-dashboard-next-item)
                            (gog-mail--advance)
                            (list heading-zero t1-state
                                  (not (null (get-text-property (point) 'gog-mail-thread)))))))
                    (kill-buffer search)
                    (kill-buffer dash)))))
            '(t archived t))
    (:equal (gog-tests--with-fake dir
              (let ((buffer (generate-new-buffer "*gog-tests-show-unread*"))
                    (gog-mail-mark-read-on-open t))
                (unwind-protect
                    (progn
                      (with-current-buffer buffer
                        (gog-mail-show-mode)
                        (setq gog-mail--thread
                              (gog-mail-thread-create :account "you@example.com" :id "t-1"
                                                      :subject "Lunch" :labels '("INBOX" "UNREAD"))))
                      (vow-wait (gog-mail--show buffer) 10)
                      (with-current-buffer buffer
                        (let ((before-toggle (string-search "(unread)" (buffer-string))))
                          (gog-mail-show-toggle-html)
                          (list before-toggle (string-search "(unread)" (buffer-string))))))
                  (kill-buffer buffer))))
            '(nil nil))
    (:equal (gog-tests--with-fake dir
              (save-window-excursion
                (let ((search (gog-tests--search '("you@example.com" "you@example.org")))
                      show1 show2)
                  (unwind-protect
                      (with-current-buffer search
                        (setf (gog-mail-thread-state (cadr gog-mail--threads)) 'archived)
                        (gog-mail--search-render)
                        (goto-char (point-min))
                        (let ((start-pos (point)))
                          (setq show1 (gog-mail-show-thread (car gog-mail--threads) search))
                          (vow-wait (with-current-buffer show1 (gog-mail--show show1)) 10)
                          (let ((prev-err (with-current-buffer show1
                                            (car (condition-case err
                                                     (gog-mail-show-previous-thread)
                                                   (user-error err)))))
                                (unchanged (= (with-current-buffer search (point)) start-pos)))
                            (with-current-buffer show1
                              (gog-mail-show-next-thread))
                            (setq show2 (current-buffer))
                            (list prev-err unchanged
                                  (with-current-buffer show2
                                    (gog-mail-thread-id gog-mail--thread))
                                  (with-current-buffer search
                                    (gog-mail-thread-id (gog-mail--current-thread)))))))
                    (dolist (b (list search show1 show2))
                      (when (and b (buffer-live-p b)) (kill-buffer b)))))))
            '(user-error t "t-3" "t-3"))
    (:equal (gog-tests--with-fake dir
              (let ((cal (generate-new-buffer "*gog-tests-cal-sync*"))
                    (dash (generate-new-buffer "*gog-tests-dash-cal*"))
                    (reverted nil))
                (unwind-protect
                    (progn
                      (with-current-buffer cal
                        (gog-calendar-mode)
                        (setq-local revert-buffer-function (lambda (&rest _) (push 'cal reverted)))
                        (let ((inhibit-read-only t))
                          (insert (propertize "ev\n" 'gog-calendar-event
                                              (gog-calendar-event-create
                                               :account "you@example.com"
                                               :calendar "primary" :id "e-2" :summary "Meet")))))
                      (with-current-buffer dash
                        (gog-dashboard-mode)
                        (setq-local revert-buffer-function (lambda (&rest _) (push 'dash reverted))))
                      (with-current-buffer cal
                        (goto-char (point-min))
                        (cl-letf (((symbol-function 'y-or-n-p) (lambda (_) t)))
                          (vow-wait (gog-calendar-delete-event) 10)))
                      (list (not (null (memq 'cal reverted)))
                            (not (null (memq 'dash reverted)))))
                  (kill-buffer cal)
                  (kill-buffer dash))))
            '(t t))))

(cort-deftest gog-mail/quotes-related-future-and-libxml
  '((:equal (with-temp-buffer
              (setq buffer-invisibility-spec nil)
              (let ((q (mapconcat (lambda (n) (format "> quote line %d" n))
                                  (number-sequence 1 10) "\n")))
                (insert q "\nReply right after quote.\n" q "\n")
                (let ((wash-end (point)))
                  (insert "> trailing outside region\n")
                  (gog-mail--wash-quotes (point-min) wash-end))
                (goto-char (point-min))
                (search-forward "Reply right after quote.")
                (let ((reply-hidden (not (null (invisible-p (line-beginning-position))))))
                  (goto-char (point-max))
                  (forward-line -1)
                  (let ((trailing-face (get-text-property (point) 'face))
                        (trailing-hidden (not (null (invisible-p (point))))))
                    (forward-line -1)
                    (let ((last-quote-face (get-text-property (point) 'face))
                          (last-quote-hidden (not (null (invisible-p (point))))))
                      (goto-char (point-min))
                      (let ((btn (next-button (point))))
                        (push-button btn)
                        (goto-char (point-min))
                        (search-forward "> quote line 8")
                        (let ((unfolded-visible (null (invisible-p (line-beginning-position)))))
                          (push-button btn)
                          (list (length buffer-invisibility-spec)
                                reply-hidden
                                last-quote-face
                                last-quote-hidden
                                trailing-face
                                trailing-hidden
                                unfolded-visible
                                (not (null (invisible-p (line-beginning-position))))))))))))
            '(2 nil message-cited-text-1 t nil nil t t))
    (:equal (let* ((raw (encode-coding-string
                         (concat "MIME-Version: 1.0\r\n"
                                 "Content-Type: multipart/alternative; boundary=\"alt\"\r\n\r\n"
                                 "--alt\r\n"
                                 "Content-Type: text/plain; charset=utf-8\r\n\r\n"
                                 "Plain body\r\n"
                                 "--alt\r\n"
                                 "Content-Type: multipart/related; boundary=\"rel\"\r\n\r\n"
                                 "--rel\r\n"
                                 "Content-Type: text/html; charset=utf-8\r\n\r\n"
                                 "<p>HTML <b>body</b></p>\r\n"
                                 "--rel\r\n"
                                 "Content-Type: image/png\r\n"
                                 "Content-Transfer-Encoding: base64\r\n\r\n"
                                 "iVBORw0KGgo=\r\n"
                                 "--rel--\r\n"
                                 "--alt--\r\n")
                         'us-ascii))
                   (handle (gog-mail-dissect raw)))
              (unwind-protect
                  (list (let ((gog-mail-prefer-html nil))
                          (mapcar #'mm-handle-media-type (gog-mail-body-parts handle)))
                        (let ((gog-mail-prefer-html t))
                          (mapcar #'mm-handle-media-type (gog-mail-body-parts handle)))
                        (cl-letf (((symbol-function 'libxml-available-p) (lambda () nil)))
                          (let ((gog-mail-prefer-html t))
                            (mapcar #'mm-handle-media-type (gog-mail-body-parts handle)))))
                (mm-destroy-parts handle)))
            (list '("text/plain")
                  (if (gog-mail--html-available-p) '("text/html") '("text/plain"))
                  '("text/plain")))
    (:equal (let* ((system-time-locale "C")
                   (future (time-add (current-time) (* 3 86400)))
                   (next-year (encode-time (list 0 0 12 15 6
                                                 (1+ (decoded-time-year (decode-time)))
                                                 nil -1 nil))))
              (list (not (null (string-match-p "\\`\\(?:[A-Z][a-z][a-z] [0-9][0-9]\\|[0-9]\\{4\\}-[0-9][0-9]-[0-9][0-9]\\)\\'"
                                               (gog-mail-format-time future))))
                    (not (null (string-match-p "\\`[0-9]\\{4\\}-06-15\\'"
                                               (gog-mail-format-time next-year))))))
            '(t t))
    (:equal (let ((handle (gog-mail-dissect
                           (encode-coding-string
                            (concat "MIME-Version: 1.0\r\n"
                                    "Content-Type: text/plain; charset=utf-8\r\n"
                                    "Content-Transfer-Encoding: base64\r\n\r\n"
                                    (base64-encode-string "One\r\nTwo\r\n" t)
                                    "\r\n")
                            'us-ascii))))
              (unwind-protect
                  (gog-mail-part-text handle)
                (mm-destroy-parts handle)))
            "One\nTwo\n")))

(cort-deftest gog/account-errors-partial-raw-and-draft-separator
  '((:equal (gog-tests--with-fake dir
              (write-region "" nil (expand-file-name "empty-auth-list" dir) nil 'silent)
              (save-window-excursion
                (let ((m (gog-mail "in:inbox"))
                      (c (gog-calendar))
                      (d (gog-dashboard))
                      (deadline (+ (float-time) 10.0)))
                  (unwind-protect
                      (progn
                        (while (and (< (float-time) deadline)
                                    (seq-some (lambda (buf)
                                                (not (equal (buffer-local-value 'mode-line-process buf)
                                                            ":error")))
                                              (list m c d)))
                          (accept-process-output nil 0.01))
                        (mapcar (lambda (buf)
                                  (with-current-buffer buf
                                    (not (null (string-search "gog auth add" (buffer-string))))))
                                (list m c d)))
                    (dolist (buf (list m c d))
                      (when (buffer-live-p buf) (kill-buffer buf)))))))
            '(t t t))
    (:equal (gog-tests--with-fake dir
              (let ((gog-program "/nonexistent/gog-missing-binary"))
                (cadddr (gog-tests--rejection (gog-run nil "auth" "list")))))
            'program-not-found)
    (:equal (gog-tests--with-fake dir
              (write-region "" nil (expand-file-name "fail-raw-m-1" dir) nil 'silent)
              (write-region "" nil (expand-file-name "mutate-exit-3" dir) nil 'silent)
              (let ((buffer (generate-new-buffer "*gog-tests-partial*"))
                    (gog-mail-mark-read-on-open t))
                (unwind-protect
                    (progn
                      (with-current-buffer buffer
                        (gog-mail-show-mode)
                        (setq gog-mail--thread
                              (gog-mail-thread-create :account "you@example.com" :id "t-1"
                                                      :subject "Lunch" :labels '("INBOX" "UNREAD"))))
                      (vow-wait (gog-mail--show buffer) 10)
                      (with-current-buffer buffer
                        (goto-char (point-min))
                        (vow-wait (gog-mail-show-toggle-message) 10)
                        (let ((text (buffer-string))
                              (mlp mode-line-process))
                          (setq gog-mail--labels nil)
                          (delete-file (expand-file-name "mutate-exit-3" dir))
                          (cl-letf (((symbol-function 'completing-read)
                                     (lambda (&rest _) "Projects")))
                            (vow-wait (gog-mail-add-label) 10))
                          (list (not (null (string-search "Message m-1 temporarily unavailable" text)))
                                (not (null (string-search "Shall we meet at noon?" text)))
                                mlp
                                (not (null (assoc "you@example.com" gog-mail--labels)))))))
                  (kill-buffer buffer))))
            '(t t nil t))
    (:equal (save-window-excursion
              (let ((buffer (gog-mail--draft-buffer "you@example.com" "friend@example.com"
                                                    "" "Hi" "" nil)))
                (unwind-protect
                    (with-current-buffer buffer
                      (erase-buffer)
                      (insert "To: friend@example.com\nSubject: Hi\nBody without separator\n")
                      (car (condition-case err (gog-mail-save-draft) (user-error err))))
                  (when (buffer-live-p buffer)
                    (with-current-buffer buffer (set-buffer-modified-p nil))
                    (kill-buffer buffer)))))
            'user-error)))


(cort-deftest gog/process-concurrency-and-queue-cancel
  '((:equal (gog-tests--with-fake dir
              (write-region "0.06\n" nil (expand-file-name "track-concurrency" dir) nil 'silent)
              (let* ((gog-process-max 3)
                     (vows (mapcar (lambda (_) (gog-run nil "auth" "list"))
                                   (number-sequence 1 12)))
                     (results (vow-wait (vow-all vows) 15))
                     (max-active (string-to-number
                                  (string-trim (or (gog-tests--file dir "max-active") "0")))))
                (list (length results)
                      (<= max-active 3)
                      (>= max-active 2)
                      gog--process-running
                      gog--process-queue)))
            '(12 t t 0 nil))
    (:equal (gog-tests--with-fake dir
              (write-region "0.08\n" nil (expand-file-name "track-concurrency" dir) nil 'silent)
              (let ((gog-process-max 2)
                    (buf-a (generate-new-buffer " *gog-tests-slot-a*"))
                    (buf-b (generate-new-buffer " *gog-tests-slot-b*"))
                    active-vows queued-vows)
                (unwind-protect
                    (progn
                      (with-current-buffer buf-a
                        (let ((gog--process-load (gog--begin-load)))
                          (setq active-vows
                                (list (gog-run nil "auth" "list")
                                      (gog-run nil "auth" "list")))))
                      (with-current-buffer buf-b
                        (let ((gog--process-load (gog--begin-load)))
                          (setq queued-vows
                                (mapcar (lambda (_)
                                          (vow-catch (gog-run nil "auth" "list")
                                                     #'car))
                                        (number-sequence 1 4)))))
                      (kill-buffer buf-b)
                      (vow-wait (vow-all active-vows) 10)
                      (list (vow-wait (vow-all queued-vows) 10)
                            (length (gog-tests--calls dir))
                            gog--process-running
                            gog--process-queue))
                  (when (buffer-live-p buf-a) (kill-buffer buf-a))
                  (when (buffer-live-p buf-b) (kill-buffer buf-b)))))
            '((vow-buffer-killed vow-buffer-killed vow-buffer-killed vow-buffer-killed)
              2 0 nil))))

(cort-deftest gog/cache-refresh-sort-and-no-timeout
  '((:equal (gog-tests--with-fake dir
              (with-current-buffer (gog-tests--search '("you@example.com" "you@example.org"))
                (unwind-protect
                    (cl-letf (((symbol-function 'gog-mail--find-thread)
                               (lambda (_) (error "Linear lookup in date sort"))))
                      (goto-char (point-min))
                      (tabulated-list-sort 0)
                      (let ((asc (mapcar #'car tabulated-list-entries)))
                        (tabulated-list-sort 0)
                        (let ((desc (mapcar #'car tabulated-list-entries)))
                          (list (not (equal asc desc))
                                (equal asc (reverse desc))))))
                  (kill-buffer))))
            '(t t))
    (:equal (gog-tests--with-fake dir
              (setq gog--aliases '(("stale" . "stale@example.com"))
                    gog-mail--labels '(("you@example.com" ("STALE" . "Stale")))
                    gog-calendar--calendars '(("you@example.com" ("stale" "Stale" "owner"))))
              (let ((search (gog-tests--search '("you@example.com"))))
                (unwind-protect
                    (with-current-buffer search
                      (let ((current-prefix-arg '(4))
                            (deadline (+ (float-time) 10.0)))
                        (revert-buffer nil t)
                        (while (and (< (float-time) deadline) gog-mail--loading)
                          (accept-process-output nil 0.01))
                        (list (assoc "stale" gog--aliases)
                              (assoc "STALE" (alist-get "you@example.com" gog-mail--labels nil nil #'equal))
                              (assoc "you@example.com" gog-calendar--calendars))))
                  (kill-buffer search))))
            '(nil nil nil))
    (:equal (gog-tests--with-fake dir
              (let ((gog-process-timeout nil))
                (vow-wait (gog-account-list) 10)))
            '("you@example.com" "you@example.org"))))

(cort-deftest gog/search-bounds-event-link-and-cjk-width
  '((:equal (gog-tests--with-fake dir
              (with-current-buffer (gog-tests--search '("you@example.com" "you@example.org"))
                (unwind-protect
                    (progn
                      (goto-char (point-min))
                      (gog-mail-search-previous-thread)
                      (let ((at-first (gog-mail-thread-id (gog-mail--current-thread))))
                        (dotimes (_ 10) (gog-mail-search-next-thread))
                        (let ((at-last (gog-mail-thread-id (gog-mail--current-thread)))
                              (on-footer (get-text-property (point) 'gog-mail-footer)))
                          (goto-char (point-max))
                          (forward-line -1)
                          (gog-mail-search-previous-thread)
                          (list at-first at-last on-footer
                                (gog-mail-thread-id (gog-mail--current-thread))))))
                  (kill-buffer))))
            '("t-1" "t-3" nil "t-3"))
    (:equal (save-window-excursion
              (let (opened bad-err)
                (cl-letf (((symbol-function 'browse-url) (lambda (url &rest _) (setq opened url))))
                  (let ((ev-ok (gog-calendar-event-create
                                :account "you@example.com" :calendar "primary" :id "e-1"
                                :summary "Sync" :start (encode-time 0 0 10 27 11 2026)
                                :end (encode-time 0 0 11 27 11 2026)
                                :link "https://calendar.example.com/e-1"
                                :json '((status . "confirmed"))))
                        (ev-bad (gog-calendar-event-create
                                 :account "you@example.com" :calendar "primary" :id "e-2"
                                 :summary "Bad" :start (encode-time 0 0 10 27 11 2026)
                                 :end (encode-time 0 0 11 27 11 2026)
                                 :link "javascript:alert(1)"
                                 :json '((status . "confirmed")))))
                    (unwind-protect
                        (progn
                          (with-temp-buffer
                            (gog-calendar-mode)
                            (let ((inhibit-read-only t))
                              (insert (propertize "ev\n" 'gog-calendar-event ev-ok)))
                            (goto-char (point-min))
                            (gog-calendar-show-event))
                          (with-current-buffer "*gog-event*"
                            (goto-char (point-min))
                            (let ((btn (next-button (point))))
                              (push-button btn)))
                          (with-temp-buffer
                            (gog-calendar-mode)
                            (let ((inhibit-read-only t))
                              (insert (propertize "ev\n" 'gog-calendar-event ev-bad)))
                            (goto-char (point-min))
                            (gog-calendar-show-event))
                          (with-current-buffer "*gog-event*"
                            (goto-char (point-min))
                            (let ((btn (next-button (point))))
                              (setq bad-err
                                    (car (condition-case err (push-button btn) (user-error err))))))
                          (list opened bad-err))
                      (when (get-buffer "*gog-event*") (kill-buffer "*gog-event*")))))))
            '("https://calendar.example.com/e-1" user-error))
    (:equal (let ((orig-lang current-language-environment)
                  (orig-cjk cjk-ambiguous-chars-are-wide))
              (cl-flet ((measure ()
                          (let* ((gog--aliases '(("longaccount@example.com" . "very-long-account-alias")))
                                 (t1 (gog-mail-thread-create
                                      :account "longaccount@example.com" :id "t-1"
                                      :from "Very Long Sender Name Example <sender@example.com>"
                                      :subject "AlphaSubject" :labels '("INBOX" "STARRED")
                                      :time (encode-time 0 0 10 15 5 2025)))
                                 (t2 (gog-mail-thread-create
                                      :account "longaccount@example.com" :id "t-2"
                                      :from "Short <s@example.com>"
                                      :subject "BetaSubject" :labels '("INBOX")
                                      :time (encode-time 0 0 10 15 5 2025)))
                                 (ev (gog-calendar-event-create
                                      :account "longaccount@example.com"
                                      :calendar "very-long-calendar-name@example.com"
                                      :id "e-1" :summary "GammaEvent" :all-day t
                                      :start (encode-time 0 0 0 15 5 2025) :end (encode-time 0 0 0 16 5 2025))))
                            (list
                             (with-temp-buffer
                               (gog-dashboard--thread-line t1)
                               (gog-dashboard--thread-line t2)
                               (goto-char (point-min))
                               (search-forward "AlphaSubject")
                               (let ((c1 (string-width (buffer-substring (line-beginning-position)
                                                                         (match-beginning 0)))))
                                 (forward-line 1)
                                 (search-forward "BetaSubject")
                                 (list c1 (string-width (buffer-substring (line-beginning-position)
                                                                          (match-beginning 0))))))
                             (with-temp-buffer
                               (gog-calendar--insert-event ev nil)
                               (goto-char (point-min))
                               (search-forward "GammaEvent")
                               (string-width (buffer-substring (line-beginning-position)
                                                               (match-beginning 0))))))))
                (unwind-protect
                    (let ((narrow (progn
                                    (set-language-environment "English")
                                    (setopt cjk-ambiguous-chars-are-wide nil)
                                    (measure)))
                          (wide (progn
                                  (set-language-environment "Japanese")
                                  (setopt cjk-ambiguous-chars-are-wide t)
                                  (measure))))
                      (list (equal narrow wide)
                            (= (caar wide) (cadar wide))))
                  (setopt cjk-ambiguous-chars-are-wide orig-cjk)
                  (set-language-environment orig-lang))))
            '(t t))))


(cort-deftest gog/autoloads
  '((:equal (let* ((repo-root (expand-file-name ".." gog-tests--directory))
                   (emacs-bin (expand-file-name invocation-name invocation-directory))
                   (expr (prin1-to-string
                          '(progn
                             (require 'gog)
                             (prin1
                              (list
                               (mapcar #'featurep '(gog-mail gog-calendar gog-dashboard))
                               (mapcar #'commandp '(gog-mail
                                                    gog-mail-compose
                                                    gog-calendar
                                                    gog-calendar-create-event
                                                    gog-dashboard))
                               (mapcar #'fboundp '(gog-mail-bookmark-jump
                                                   gog-mail-show-bookmark-jump
                                                   gog-calendar-bookmark-jump
                                                   gog-dashboard-bookmark-jump))))))))
              (with-temp-buffer
                (let ((code (call-process emacs-bin nil t nil
                                          "-Q" "--batch" "-L" repo-root "--eval" expr)))
                  (list code (read (buffer-string))))))
            '(0 ((nil nil nil) (t t t t t) (t t t t))))))

(defconst gog-tests--mail-features
  '(gog-mail-core gog-mail-search gog-mail-show gog-mail-draft gog-mail)
  "The features of the mail files.")

(defun gog-tests--require-graph ()
  "Return the top-level `require' forms between the files of the package.
The value is an alist of (FEATURE . REQUIRED-FEATURES)."
  (let* ((root (expand-file-name ".." gog-tests--directory))
         (features (mapcar (lambda (file) (intern (file-name-base file)))
                           (seq-remove
                            (lambda (file) (string-suffix-p "-autoloads.el" file))
                            (directory-files root nil "\\`gog.*\\.el\\'")))))
    (mapcar
     (lambda (feature)
       (with-temp-buffer
         (insert-file-contents (expand-file-name (format "%s.el" feature) root))
         (let (required)
           (condition-case nil
               (while t
                 (pcase (read (current-buffer))
                   (`(require ',(and name (guard (memq name features))) . ,_)
                    (push name required))))
             (end-of-file nil))
           (cons feature (nreverse required)))))
     features)))

(defun gog-tests--cyclic-features (graph)
  "Return the features of GRAPH that are in a cycle or require one."
  (let ((ready t))
    (while ready
      (setq ready (seq-filter (lambda (entry)
                                (not (seq-some (lambda (name) (assq name graph))
                                               (cdr entry))))
                              graph))
      (setq graph (seq-difference graph ready #'eq)))
    (mapcar #'car graph)))

(defun gog-tests--require-alone (feature)
  "Require FEATURE in a new Emacs and return what it loads.
The value is (EXIT-CODE (LOADED UNBOUND UNRESOLVED)).  LOADED is the
list of mail features after the `require', UNBOUND the gog commands in
the search and thread keymaps that are not defined, and UNRESOLVED those
whose autoload fails to define them."
  (let ((root (expand-file-name ".." gog-tests--directory))
        (emacs-bin (expand-file-name invocation-name invocation-directory))
        (expr (prin1-to-string
               `(prin1
                 (condition-case err
                     (progn
                       (require ',feature)
                       (let ((loaded (seq-filter #'featurep ',gog-tests--mail-features))
                             (commands nil))
                         (dolist (map '(gog-mail-search-mode-map gog-mail-show-mode-map))
                           (when (boundp map)
                             (map-keymap (lambda (_ command)
                                           (when (and command (symbolp command)
                                                      (string-prefix-p "gog-" (symbol-name command)))
                                             (push command commands)))
                                         (symbol-value map))))
                         (list loaded
                               (seq-remove #'commandp commands)
                               (seq-filter
                                (lambda (command)
                                  (autoload-do-load (symbol-function command) command)
                                  (autoloadp (symbol-function command)))
                                (seq-filter #'commandp commands)))))
                   (error (list 'error err)))))))
    (with-temp-buffer
      (let ((code (call-process emacs-bin nil '(t nil) nil
                                "-Q" "--batch" "-L" root "--eval" expr)))
        (list code (read (buffer-string)))))))

(cort-deftest gog/require-graph
  '((:equal (let ((graph (gog-tests--require-graph)))
              (mapcar (lambda (feature) (assq feature graph)) gog-tests--mail-features))
            '((gog-mail-core gog)
              (gog-mail-search gog gog-mail-core)
              (gog-mail-show gog gog-mail-core)
              (gog-mail-draft gog gog-mail-core gog-mail-show)
              (gog-mail gog-mail-core gog-mail-search gog-mail-show gog-mail-draft)))
    (:equal (gog-tests--cyclic-features (gog-tests--require-graph)) nil)
    (:equal (gog-tests--cyclic-features '((a) (b a c) (c b) (d a))) '(b c))
    (:equal (mapcar #'gog-tests--require-alone gog-tests--mail-features)
            '((0 ((gog-mail-core) nil nil))
              (0 ((gog-mail-core gog-mail-search) nil nil))
              (0 ((gog-mail-core gog-mail-show) nil nil))
              (0 ((gog-mail-core gog-mail-show gog-mail-draft) nil nil))
              (0 ((gog-mail-core gog-mail-search gog-mail-show gog-mail-draft gog-mail)
                  nil nil))))))

(defun gog-tests--wait-until (predicate)
  "Spin event loop up to 10 seconds until PREDICATE returns non-nil."
  (let ((deadline (+ (float-time) 10.0)))
    (while (and (< (float-time) deadline)
                (not (funcall predicate)))
      (accept-process-output nil 0.01))
    (unless (funcall predicate)
      (error "Timed out waiting for condition"))))

(cort-deftest gog/bookmarks
  '((:equal (gog-tests--with-fake dir
              (require 'bookmark)
              (save-window-excursion
                (let (b-search b-show b-cal b-dash rec-search rec-show rec-cal rec-dash)
                  (unwind-protect
                      (progn
                        (setq b-search (gog-mail "is:starred"))
                        (gog-tests--wait-until
                         (lambda () (not (buffer-local-value 'gog-mail--loading b-search))))
                        (with-current-buffer b-search
                          (setq rec-search (funcall bookmark-make-record-function)))
                        (kill-buffer b-search)
                        (gog-mail-bookmark-jump (cons "bm-mail" (cdr rec-search)))
                        (setq b-search (current-buffer))
                        (gog-tests--wait-until
                         (lambda () (not (buffer-local-value 'gog-mail--loading b-search))))

                        (setq b-show (gog-mail-show-thread
                                      (gog-mail-thread-create :account "you@example.com"
                                                              :id "t-1" :subject "Lunch")))
                        (gog-tests--wait-until
                         (lambda () (null (buffer-local-value 'mode-line-process b-show))))
                        (with-current-buffer b-show
                          (setq rec-show (funcall bookmark-make-record-function)))
                        (kill-buffer b-show)
                        (gog-mail-show-bookmark-jump (cons "bm-thread" (cdr rec-show)))
                        (setq b-show (current-buffer))
                        (gog-tests--wait-until
                         (lambda () (null (buffer-local-value 'mode-line-process b-show))))

                        (setq b-cal (gog-calendar))
                        (gog-tests--wait-until
                         (lambda () (not (buffer-local-value 'gog-calendar--loading b-cal))))
                        (with-current-buffer b-cal
                          (setq rec-cal (funcall bookmark-make-record-function)))
                        (kill-buffer b-cal)
                        (gog-calendar-bookmark-jump (cons "bm-cal" (cdr rec-cal)))
                        (setq b-cal (current-buffer))
                        (gog-tests--wait-until
                         (lambda () (not (buffer-local-value 'gog-calendar--loading b-cal))))

                        (setq b-dash (gog-dashboard))
                        (gog-tests--wait-until
                         (lambda () (not (buffer-local-value 'gog-dashboard--loading b-dash))))
                        (with-current-buffer b-dash
                          (setq rec-dash (funcall bookmark-make-record-function)))
                        (kill-buffer b-dash)
                        (gog-dashboard-bookmark-jump (cons "bm-dash" (cdr rec-dash)))
                        (setq b-dash (current-buffer))
                        (gog-tests--wait-until
                         (lambda () (not (buffer-local-value 'gog-dashboard--loading b-dash))))

                        (list (with-current-buffer b-search
                                (list major-mode gog-mail--query (> (length gog-mail--threads) 0)))
                              (with-current-buffer b-show
                                (list major-mode
                                      (gog-mail-thread-id gog-mail--thread)
                                      (not (null (string-search "Shall we meet at noon?"
                                                                (buffer-string))))))
                              (with-current-buffer b-cal
                                (list major-mode (null gog-calendar--loading)))
                              (with-current-buffer b-dash
                                (list major-mode (> (length gog-dashboard--threads) 0)))))
                    (dolist (buf (list b-search b-show b-cal b-dash))
                      (when (and buf (buffer-live-p buf)) (kill-buffer buf)))))))
            '((gog-mail-search-mode "is:starred" t)
              (gog-mail-show-mode "t-1" t)
              (gog-calendar-mode t)
              (gog-dashboard-mode t)))))

(cort-deftest gog-mail/trash-labels-star-and-mutation-error
  '((:equal (gog-tests--with-fake dir
              (with-current-buffer (gog-tests--search '("you@example.com"))
                (unwind-protect
                    (progn
                      (goto-char (point-min))
                      (vow-wait (gog-mail-toggle-star) 10)
                      (let ((starred (not (null (member "STARRED"
                                                        (gog-mail-thread-labels (car gog-mail--threads)))))))
                        (vow-wait (gog-mail-toggle-star) 10)
                        (let ((unstarred (null (member "STARRED"
                                                       (gog-mail-thread-labels (car gog-mail--threads))))))
                          (cl-letf (((symbol-function 'completing-read)
                                     (lambda (&rest _) "Projects")))
                            (vow-wait (gog-mail-add-label) 10))
                          (let ((added (not (null (member "Label_1"
                                                          (gog-mail-thread-labels (car gog-mail--threads)))))))
                            (cl-letf (((symbol-function 'completing-read)
                                       (lambda (&rest _) "Projects")))
                              (vow-wait (gog-mail-remove-label) 10))
                            (let ((removed (null (or (member "Label_1"
                                                             (gog-mail-thread-labels (car gog-mail--threads)))
                                                     (member "Projects"
                                                             (gog-mail-thread-labels (car gog-mail--threads)))))))
                              (cl-letf (((symbol-function 'y-or-n-p) (lambda (_) t)))
                                (vow-wait (gog-mail-trash) 10))
                              (list starred unstarred added removed
                                    (gog-mail-thread-state (car gog-mail--threads))
                                    (gog-mail-thread-id (gog-mail--current-thread))
                                    (car (last (gog-tests--calls dir)))))))))
                  (kill-buffer))))
            '(t t t t trashed "t-3"
              "--gmail-no-send --json --no-input --account you@example.com gmail trash m-1 m-2"))
    (:equal (gog-tests--with-fake dir
              (with-current-buffer (gog-tests--search '("you@example.com"))
                (unwind-protect
                    (progn
                      (write-region "" nil (expand-file-name "mutate-exit-1" dir) nil 'silent)
                      (goto-char (point-min))
                      (let ((orig-labels (copy-sequence
                                          (gog-mail-thread-labels (car gog-mail--threads)))))
                        (vow-wait (gog-mail-toggle-star) 10)
                        (goto-char (point-min))
                        (vow-wait (gog-mail-archive) 10)
                        (list (equal (gog-mail-thread-labels (car gog-mail--threads)) orig-labels)
                              (gog-mail-thread-state (car gog-mail--threads)))))
                  (kill-buffer))))
            '(t nil))))

(cort-deftest gog-mail/reply-and-remote-images
  '((:equal (gog-tests--with-fake dir
              (save-window-excursion
                (let ((show (generate-new-buffer "*gog-tests-reply*"))
                      (gog-mail-mark-read-on-open nil)
                      draft1 draft2)
                  (unwind-protect
                      (progn
                        (with-current-buffer show
                          (gog-mail-show-mode)
                          (setq gog-mail--thread
                                (gog-mail-thread-create :account "you@example.com"
                                                        :id "t-1" :subject "Lunch on Friday")))
                        (vow-wait (gog-mail--show show) 10)
                        (with-current-buffer show
                          (goto-char (point-max))
                          (search-backward "Shall we meet at noon?")
                          (setq draft1 (vow-wait (gog-mail-reply) 10)))
                        (let ((to1 (with-current-buffer draft1
                                     (save-excursion
                                       (save-restriction
                                         (message-narrow-to-headers)
                                         (list (message-fetch-field "To")
                                               (message-fetch-field "Cc")
                                               (message-fetch-field "Subject")
                                               (plist-get gog-mail--draft :reply-to)))))))
                          (with-current-buffer show
                            (setq draft2 (vow-wait (gog-mail-reply-all) 10)))
                          (let ((cc2 (with-current-buffer draft2
                                       (save-excursion
                                         (save-restriction
                                           (message-narrow-to-headers)
                                           (message-fetch-field "Cc"))))))
                            (list to1 cc2))))
                    (dolist (b (list show draft1 draft2))
                      (when (and b (buffer-live-p b))
                        (with-current-buffer b (set-buffer-modified-p nil))
                        (kill-buffer b)))))))
            '(("Friend <friend@example.com>" nil "Re: Lunch on Friday" "m-2")
              "team@example.org"))
    (:equal (let* ((raw (encode-coding-string
                         (concat "MIME-Version: 1.0\r\n"
                                 "Content-Type: text/html; charset=utf-8\r\n\r\n"
                                 "<p>Hi <img src=\"https://tracker.example.com/p.png\"></p>\r\n")
                         'us-ascii))
                   (handle (gog-mail-dissect raw))
                   (seen nil))
              (unwind-protect
                  (with-temp-buffer
                    (gog-mail-show-mode)
                    (setq gog-mail--thread
                          (gog-mail-thread-create :account "you@example.com" :id "t-1" :subject "Img")
                          gog-mail--html t
                          gog-mail--messages
                          (list (gog-mail-message-create
                                 :id "m-1"
                                 :headers '(((name . "From") (value . "a@example.com")))
                                 :handle handle
                                 :labels '("INBOX"))))
                    (cl-letf (((symbol-function 'shr-insert-document)
                               (lambda (_dom) (push shr-blocked-images seen))))
                      (gog-mail--show-render)
                      (gog-mail-show-load-images))
                    (if (gog-mail--html-available-p)
                        (nreverse seen)
                      (and (null seen)
                           (string-search "built without libxml2" (buffer-string)) t)))
                (mm-destroy-parts handle)))
            (if (gog-mail--html-available-p) '("." nil) t))))

(cort-deftest gog-calendar/respond-and-mutation-error
  '((:equal (gog-tests--with-fake dir
              (let ((notified 0))
                (with-temp-buffer
                  (gog-calendar-mode)
                  (let ((gog-calendar-event-change-functions
                         (list (lambda (_ev) (cl-incf notified))))
                        (inhibit-read-only t))
                    (insert (propertize "ev\n" 'gog-calendar-event
                                        (gog-calendar-event-create
                                         :account "you@example.com"
                                         :calendar "primary" :id "e-1" :summary "Sync")))
                    (goto-char (point-min))
                    (vow-wait (gog-calendar-respond "accepted") 10)
                    (write-region "" nil (expand-file-name "mutate-exit-1" dir) nil 'silent)
                    (vow-wait (gog-calendar-respond "declined") 10)
                    (list notified (car (gog-tests--calls dir)))))))
            '(1 "--gmail-no-send --json --no-input --account you@example.com calendar respond primary e-1 --status accepted"))))

(defvar gog-tests--cli-contract
  '((("auth" "list") "--gmail-no-send" "--json" "--no-input" "--account")
    (("auth" "alias" "list") "--gmail-no-send" "--json" "--no-input")
    (("gmail" "search") "--max" "--page")
    (("gmail" "labels" "list") "--account" "--json")
    (("gmail" "labels" "modify") "--add" "--remove")
    (("gmail" "archive") "--thread")
    (("gmail" "trash") "--json" "--no-input")
    (("gmail" "thread" "get") "--json")
    (("gmail" "url") "--json")
    (("gmail" "raw") "--format")
    (("gmail" "drafts" "create") "--to" "--cc" "--bcc" "--subject" "--body-file" "--reply-to-message-id")
    (("gmail" "drafts" "update") "--to" "--cc" "--bcc" "--subject" "--body-file" "--reply-to-message-id")
    (("gmail" "drafts" "forward") "--to" "--cc" "--bcc" "--note-file")
    (("calendar" "calendars") "--json")
    (("calendar" "events") "--from" "--to" "--max" "--all-pages")
    (("calendar" "create") "--summary" "--location" "--from" "--to" "--all-day" "--timezone")
    (("calendar" "update") "--summary" "--location" "--from" "--to" "--all-day" "--start-timezone" "--end-timezone" "--scope" "--original-start" "--send-updates")
    (("calendar" "event") "--json")
    (("calendar" "delete") "--force" "--scope" "--original-start" "--send-updates")
    (("calendar" "respond") "--status"))
  "Subcommands and flags required by `gog.el' against the real gog CLI.")

(if (not gog-tests--real-gog)
    (message "SKIPPED gog/cli-help-contract (gog executable unavailable)")
  (cort-deftest gog/cli-help-contract
    '((:equal (let (failures)
                (dolist (spec gog-tests--cli-contract)
                  (let ((subcmd (car spec))
                        (flags (cdr spec)))
                    (with-temp-buffer
                      (let ((code (apply #'call-process gog-tests--real-gog nil t nil
                                         (append subcmd '("--help"))))
                            (help (buffer-string)))
                        (unless (zerop code)
                          (push (list subcmd 'exit code) failures))
                        (dolist (flag flags)
                          (unless (string-search flag help)
                            (push (list subcmd 'missing-flag flag) failures)))))))
                (nreverse failures))
              nil))))


(cort-deftest gog/documentation-documents-all-defcustoms
  '((:equal (let* ((root (expand-file-name ".." gog-tests--directory))
                   (docs (mapcar (lambda (file)
                                   (with-temp-buffer
                                     (insert-file-contents (expand-file-name file root))
                                     (buffer-string)))
                                 '("README.org" "docs/reference.org")))
                   (missing nil))
              (dolist (file (directory-files root nil "\\`gog\\(?:-[a-z]+\\)*\\.el\\'"))
                (with-temp-buffer
                  (insert-file-contents (expand-file-name file root))
                  (goto-char (point-min))
                  (while (re-search-forward "^(defcustom \\([^ \t\n]+\\)" nil t)
                    (let ((sym (match-string 1)))
                      (unless (cl-some (lambda (doc)
                                         (string-search (format "=%s=" sym) doc))
                                       docs)
                        (push sym missing))))))
              (nreverse missing))
            nil)))

;;; Calendar: spans, copies, answers and scopes

(defun gog-tests--event (account &rest fields)
  "Return the event of ACCOUNT whose JSON is FIELDS and the defaults."
  (gog-calendar--event-from-json
   account
   (append fields
           '((id . "e-1") (calendarId . "you@example.com") (summary . "Meet")
             (start (dateTime . "2026-11-27T23:00:00-05:00"))
             (end (dateTime . "2026-11-28T01:30:00-05:00"))))))

(defmacro gog-tests--on-event (event answers &rest body)
  "Run BODY on a calendar line of EVENT, reading ANSWERS in the minibuffer.
Strings are popped from ANSWERS by every prompt, and every yes-or-no
question is answered with yes."
  (declare (indent 2))
  `(with-temp-buffer
     (gog-calendar-mode)
     (setq-local revert-buffer-function #'ignore)
     (let ((inhibit-read-only t)
           (org-read-date-popup-calendar nil)
           (answers ,answers))
       (insert (propertize "event\n" 'gog-calendar-event ,event))
       (goto-char (point-min))
       (cl-letf (((symbol-function 'read-string) (lambda (&rest _) (pop answers)))
                 ((symbol-function 'completing-read) (lambda (&rest _) (pop answers)))
                 ((symbol-function 'y-or-n-p) (lambda (_) t)))
         ,@body))))

(defun gog-tests--mutations (dir)
  "Return the calendar changes recorded in DIR without the common arguments."
  (delq nil (mapcar (lambda (call)
                      (and (string-match "calendar \\(?:update\\|delete\\|respond\\|create\\) .*" call)
                           (match-string 0 call)))
                    (gog-tests--calls dir))))

(cort-deftest gog-calendar/spans-midnight
  '((:equal (gog-tests--in-toronto
              (let ((overnight (gog-tests--event "you@example.com")))
                (mapcar (lambda (date)
                          (let ((day (gog-calendar--parse-date date)))
                            (mapcar (lambda (event) (gog-calendar--format-time event day))
                                    (gog-calendar-events-on (list overnight) day))))
                        '("2026-11-26" "2026-11-27" "2026-11-28" "2026-11-29"))))
            '(nil ("23:00-24:00") ("00:00-01:30") nil))
    (:equal (gog-tests--in-toronto
              (let ((long (gog-tests--event "you@example.com"
                                            '(end (dateTime . "2026-11-29T00:00:00-05:00"))))
                    (instant (gog-tests--event "you@example.com"
                                               '(start (dateTime . "2026-11-28T00:00:00-05:00"))
                                               '(end (dateTime . "2026-11-28T00:00:00-05:00")))))
                (mapcar (lambda (date)
                          (let ((day (gog-calendar--parse-date date)))
                            (mapcar (lambda (event) (gog-calendar--format-time event day))
                                    (gog-calendar-events-on (list long instant) day))))
                        '("2026-11-27" "2026-11-28" "2026-11-29"))))
            '(("23:00-24:00") ("00:00-24:00" "00:00-00:00") nil))))

(cort-deftest gog-calendar/unify-copies
  '((:equal (let ((gog-calendar--calendars
                   '(("a@example.com" ("team" "Team" "reader"))
                     ("b@example.com" ("b@example.com" "B" "owner"))))
                  (gog--aliases '(("a@example.com" . "a") ("b@example.com" . "b")))
                  (copy '((id . "e-1") (iCalUID . "uid-1") (summary . "Meet")
                          (start (dateTime . "2026-11-27T10:00:00-05:00"))
                          (end (dateTime . "2026-11-27T11:00:00-05:00")))))
              (pcase-let* ((`(,events ,_)
                            (gog-calendar--merge
                             `(("a@example.com"
                                (events ((calendarId . "team") ,@copy)
                                        ((id . "e-next") (calendarId . "team") (iCalUID . "uid-1")
                                         (start (dateTime . "2026-12-04T10:00:00-05:00"))
                                         (end (dateTime . "2026-12-04T11:00:00-05:00")))))
                               ("b@example.com"
                                (events ((calendarId . "b@example.com") ,@copy)))))))
                (mapcar (lambda (event)
                          (list (gog-calendar-event-id event)
                                (gog-calendar-event-account event)
                                (gog-calendar--accounts-label event)))
                        events)))
            '(("e-1" "b@example.com" "b,a") ("e-next" "a@example.com" "a")))))

(cort-deftest gog-calendar/own-answer
  '((:equal (mapcar
             (lambda (status)
               (let ((title (gog-calendar--title-cell
                             (gog-tests--event
                              "you@example.com"
                              `(attendees ((email . "a@example.org") (responseStatus . "declined"))
                                          ((email . "you@example.com") (self . t)
                                           (responseStatus . ,status)))))))
                 (list (substring-no-properties title) (get-text-property 0 'face title))))
             '("accepted" "declined" "needsAction"))
            '(("Meet" nil)
              ("Meet" gog-calendar-declined)
              ("? Meet" gog-calendar-needs-action)))))

(defvar gog-tests--instance
  '((recurringEventId . "s-1") (id . "s-1_20261130T150000Z")
    (originalStartTime (dateTime . "2026-11-30T10:00:00-05:00") (timeZone . "America/Toronto"))
    (start (dateTime . "2026-11-30T10:00:00-05:00") (timeZone . "America/Toronto"))
    (end (dateTime . "2026-11-30T10:30:00-05:00") (timeZone . "America/Toronto")))
  "JSON of one event of the series in test/fixtures/event-series.json.")

(cort-deftest gog-calendar/series-scope
  '((:equal (gog-tests--with-fake dir
              (dolist (scope '("single" "future" "all"))
                (gog-tests--on-event (apply #'gog-tests--event "you@example.com" gog-tests--instance)
                    (list scope)
                  (vow-wait (gog-calendar-delete-event) 10)))
              (gog-tests--mutations dir))
            '("calendar delete you@example.com s-1_20261130T150000Z --scope single --original-start 2026-11-30T10:00:00-05:00 --force"
              "calendar delete you@example.com s-1_20261130T150000Z --scope future --original-start 2026-11-30T10:00:00-05:00 --force"
              "calendar delete you@example.com s-1 --scope all --force"))
    ;; gog cannot look up an instance that was moved, so its ID is enough.
    (:equal (gog-calendar--scope-target
             (apply #'gog-tests--event "you@example.com"
                    '(start (dateTime . "2026-12-01T10:00:00-05:00"))
                    '(end (dateTime . "2026-12-01T10:30:00-05:00"))
                    gog-tests--instance)
             "single")
            '("s-1_20261130T150000Z"))
    ;; Without a scope, nothing is deleted.
    (:equal (gog-tests--with-fake dir
              (list (gog-tests--on-event (apply #'gog-tests--event "you@example.com" gog-tests--instance)
                        (list "")
                      (car (condition-case err (gog-calendar-delete-event) (user-error err))))
                    (gog-tests--mutations dir)))
            '(user-error nil))
    ;; A new time for the whole series keeps the day of its first event,
    ;; which is in daylight saving time.
    (:equal (gog-tests--with-fake dir
              (gog-tests--in-toronto
                (gog-tests--on-event (apply #'gog-tests--event "you@example.com" gog-tests--instance)
                    (list "Meet" "2026-11-30 11:00" "2026-11-30 12:00" "" "all")
                  (vow-wait (gog-calendar-edit-event) 10)))
              (gog-tests--mutations dir))
            '("calendar update you@example.com s-1 --from 2026-10-05T11:00:00-04:00 --to 2026-10-05T12:00:00-04:00 --start-timezone America/Toronto --end-timezone America/Toronto --scope all"))
    ;; Only the single scope is offered for a move to another day.
    (:equal (gog-tests--with-fake dir
              (gog-tests--in-toronto
                (list (gog-tests--on-event (apply #'gog-tests--event "you@example.com" gog-tests--instance)
                          (list "Meet" "2026-12-01 10:00" "2026-12-01 10:30" "" "all")
                        (car (condition-case err (gog-calendar-edit-event) (user-error err))))
                      (gog-tests--mutations dir))))
            '(user-error nil))))

(cort-deftest gog-calendar/notify-attendees-and-read-only
  '((:equal (gog-tests--with-fake dir
              (gog-tests--on-event
                  (gog-tests--event "you@example.com"
                                    '(attendees ((email . "you@example.com") (self . t))
                                                ((email . "friend@example.com"))))
                  (list "all")
                (vow-wait (gog-calendar-delete-event) 10))
              (gog-tests--on-event
                  (gog-tests--event "you@example.com"
                                    '(attendees ((email . "you@example.com") (self . t))))
                  nil
                (vow-wait (gog-calendar-delete-event) 10))
              (gog-tests--mutations dir))
            '("calendar delete you@example.com e-1 --send-updates all --force"
              "calendar delete you@example.com e-1 --force"))
    (:equal (gog-tests--with-fake dir
              (vow-wait (gog-calendar-load-calendars "you@example.com") 10)
              (gog-tests--on-event
                  (gog-tests--event "you@example.com" '(calendarId . "holidays@example.com"))
                  nil
                (list (mapcar (lambda (command)
                                (cadr (condition-case err (call-interactively command)
                                        (user-error err))))
                              '(gog-calendar-edit-event gog-calendar-delete-event gog-calendar-respond))
                      (gog-tests--mutations dir))))
            '(("The calendar Holidays is read-only for you@example.com"
               "The calendar Holidays is read-only for you@example.com"
               "The calendar Holidays is read-only for you@example.com")
              nil))))


;;; Dashboard, search and window behavior

(cort-deftest gog-dashboard/dispatch-by-line
  '((:equal (with-temp-buffer
              (gog-dashboard-mode)
              (let ((inhibit-read-only t) called)
                (insert (propertize "thread\n" 'gog-mail-thread (gog-mail-thread-create :id "t-1"))
                        (propertize "event\n" 'gog-calendar-event (gog-calendar-event-create :id "e-1")))
                (cl-letf (((symbol-function 'call-interactively)
                           (lambda (command &rest _) (push command called))))
                  (dolist (line '(1 2))
                    (goto-char (point-min))
                    (forward-line (1- line))
                    (dolist (key '("R" "c"))
                      (funcall (keymap-lookup gog-dashboard-mode-map key)))))
                (cons (keymap-lookup gog-dashboard-mode-map "e") (nreverse called))))
            '(gog-calendar-edit-event
              gog-mail-reply-all gog-mail-compose
              gog-calendar-respond gog-calendar-create-event))))

(cort-deftest gog-mail/search-again
  '((:equal (gog-tests--with-fake dir
              (save-window-excursion
                (let ((idle (lambda (buffer)
                              (gog-tests--wait-until
                               (lambda () (not (buffer-local-value 'gog-mail--loading buffer))))))
                      (first (gog-mail "in:inbox"))
                      second)
                  (unwind-protect
                      (progn
                        (funcall idle first)
                        (with-current-buffer first
                          (gog-mail-search-again "is:starred")
                          (funcall idle first)
                          (let ((reused (list (buffer-name) gog-mail--query
                                              (length gog-mail--threads)
                                              (get-buffer "*gog-mail: in:inbox*"))))
                            (setq second (gog-mail-search-again "in:sent" t))
                            (funcall idle second)
                            (list reused
                                  (buffer-name second)
                                  (buffer-name first)))))
                    (kill-buffer first)
                    (when second (kill-buffer second))))))
            '(("*gog-mail: is:starred*" "is:starred" 3 nil)
              "*gog-mail: in:sent*" "*gog-mail: is:starred*"))))

(cort-deftest gog-mail/windows
  '((:equal (save-window-excursion
              (cl-letf (((symbol-function 'gog-mail--show-revert) #'ignore))
                (let* ((shown (lambda ()
                                (list (length (window-list))
                                      (buffer-name (window-buffer (selected-window))))))
                       (threads (mapcar (lambda (id)
                                          (gog-mail-thread-create
                                           :account "you@example.com" :id id :count 1
                                           :from "a@example.com" :subject id))
                                        '("w-1" "w-2")))
                       (list-buffer (generate-new-buffer "*gog-tests-windows*"))
                       states)
                  (unwind-protect
                      (progn
                        (delete-other-windows)
                        (switch-to-buffer list-buffer)
                        (gog-mail-search-mode)
                        (setq gog-mail--query "q" gog-mail--threads threads)
                        (gog-mail--search-render)
                        (gog-mail-show-thread (car threads) list-buffer)
                        (push (funcall shown) states)
                        (gog-mail-show-next-thread)
                        (push (funcall shown) states)
                        (push (not (null (get-buffer-window list-buffer))) states)
                        (gog-mail--draft-buffer "you@example.com" "a@example.com" "" "S" "" nil)
                        (push (not (null (get-buffer-window "*gog-thread: w-2*"))) states)
                        (gog-mail-discard-draft)
                        (select-window (get-buffer-window "*gog-thread: w-2*"))
                        (gog-mail-show-quit)
                        (push (funcall shown) states)
                        (nreverse states))
                    (kill-buffer list-buffer)))))
            '((2 "*gog-thread: w-1*") (2 "*gog-thread: w-2*") t t
              (1 "*gog-tests-windows*")))))


;;; Folded messages and draft limits

(defun gog-tests--thread-buffer ()
  "Return a thread buffer of the thread in test/fixtures/thread.json."
  (let ((buffer (generate-new-buffer "*gog-tests-folded*")))
    (with-current-buffer buffer
      (gog-mail-show-mode)
      (setq gog-mail--thread
            (gog-mail-thread-create :account "you@example.com" :id "t-1" :subject "Lunch")))
    (vow-wait (gog-mail--show buffer) 10)
    buffer))

(defun gog-tests--raw-calls (dir)
  "Return the IDs of the messages whose bodies were read in DIR."
  (delq nil (mapcar (lambda (call)
                      (and (string-match "gmail raw \\([^ ]+\\)" call) (match-string 1 call)))
                    (gog-tests--calls dir))))

(cort-deftest gog-mail/read-folded-body-on-demand
  '((:equal (gog-tests--with-fake dir
              (let* ((gog-mail-mark-read-on-open nil)
                     (buffer (gog-tests--thread-buffer)))
                (unwind-protect
                    (with-current-buffer buffer
                      (let ((at-first (gog-tests--raw-calls dir)))
                        (goto-char (point-min))
                        (let ((first (gog-mail-show-toggle-message)))
                          ;; Folding and unfolding again shares the read.
                          (gog-mail-show-toggle-message)
                          (vow-wait (vow-all (list first (gog-mail-show-toggle-message))) 10))
                        (goto-char (point-min))
                        (search-forward "Shall we meet")
                        (list at-first (gog-tests--raw-calls dir)
                              (invisible-p (point))
                              (gog-mail--message-index-at (point)))))
                  (kill-buffer buffer))))
            '(("m-2") ("m-2" "m-1") nil 0))
    ;; A failed read is shown, and opening the message again repeats it.
    (:equal (gog-tests--with-fake dir
              (write-region "" nil (expand-file-name "fail-raw-m-1" dir) nil 'silent)
              (let* ((gog-mail-mark-read-on-open nil)
                     (buffer (gog-tests--thread-buffer)))
                (unwind-protect
                    (with-current-buffer buffer
                      (goto-char (point-min))
                      (vow-wait (gog-mail-show-toggle-message) 10)
                      (let ((failed (gog-mail-message-error (car gog-mail--messages))))
                        (delete-file (expand-file-name "fail-raw-m-1" dir))
                        (gog-mail-show-toggle-message)
                        (vow-wait (gog-mail-show-toggle-message) 10)
                        (list failed
                              (gog-mail-message-error (car gog-mail--messages))
                              (and (gog-mail-message-handle (car gog-mail--messages)) t))))
                  (kill-buffer buffer))))
            '("Message m-1 temporarily unavailable" nil t))
    ;; A reply to a folded message reads the body that it quotes.
    (:equal (gog-tests--with-fake dir
              (save-window-excursion
                (let* ((gog-mail-mark-read-on-open nil)
                       (buffer (gog-tests--thread-buffer))
                       draft)
                  (unwind-protect
                      (with-current-buffer buffer
                        (goto-char (point-min))
                        (setq draft (vow-wait (gog-mail-reply) 10))
                        (with-current-buffer draft
                          (list (plist-get gog-mail--draft :reply-to)
                                (and (string-search "> Shall we meet at noon?" (buffer-string)) t))))
                    (kill-buffer buffer)
                    (when draft (kill-buffer draft))))))
            '("m-1" t))
    ;; Killing the buffer cancels the read.
    (:equal (gog-tests--with-fake dir
              (let* ((gog-mail-mark-read-on-open nil)
                     (buffer (gog-tests--thread-buffer))
                     (before (process-list))
                     reading)
                (with-current-buffer buffer
                  (setq reading (gog-mail--load-body (car gog-mail--messages))))
                (kill-buffer buffer)
                (list (car (gog-tests--rejection reading))
                      (seq-difference (process-list) before))))
            '(vow-buffer-killed nil))))

(cort-deftest gog-mail/redraw-keeps-point
  '((:equal (gog-tests--with-fake dir
              (let* ((gog-mail-mark-read-on-open nil)
                     (buffer (gog-tests--thread-buffer)))
                (unwind-protect
                    (with-current-buffer buffer
                      (goto-char (point-min))
                      (let ((reading (gog-mail-show-toggle-message)))
                        (goto-char (point-max))
                        (search-backward "noon")
                        (vow-wait reading 10)
                        (list (looking-at-p "noon")
                              (gog-mail--message-index-at (point)))))
                  (kill-buffer buffer))))
            '(t 1))))

(defmacro gog-tests--in-draft (draft body &rest forms)
  "Run FORMS in a draft buffer with the plist DRAFT and the text BODY."
  (declare (indent 2))
  `(save-window-excursion
     (let ((buffer (gog-mail--draft-buffer "you@example.com" "friend@example.com" ""
                                           "Fwd: Lunch" ,body ,draft)))
       (unwind-protect
           (with-current-buffer buffer ,@forms)
         (when (buffer-live-p buffer)
           (with-current-buffer buffer (set-buffer-modified-p nil))
           (kill-buffer buffer))))))

(cort-deftest gog-mail/forward-limits
  '((:equal (mapcar #'gog-mail--forward-subject
                    '("Lunch" "Fwd: Lunch" "FW: fwd:Lunch" "" "Forward plan"))
            '("Fwd: Lunch" "Fwd: Lunch" "Fwd: Lunch" "Fwd: (no subject)" "Fwd: Forward plan"))
    (:equal (gog-tests--with-fake dir
              (gog-tests--in-draft (list :forward "m-2") ""
                (goto-char (point-min))
                (search-forward "Subject: Fwd")
                (let ((edit (car (condition-case err (insert "x") (error err)))))
                  (goto-char (point-min))
                  (end-of-line)
                  (insert ", other@example.com")
                  (goto-char (point-max))
                  (insert "note")
                  (list edit
                        (car (condition-case err (gog-mail-save-draft-and-continue)
                               (user-error err)))
                        (gog-tests--calls dir)
                        (progn (vow-wait (gog-mail-save-draft) 10)
                               (buffer-live-p buffer))
                        (gog-tests--file dir "note")))))
            '(text-read-only user-error nil nil "note"))
    (:equal (gog-tests--in-draft nil ""
              (goto-char (point-min))
              (search-forward "Subject: ")
              (insert "x")
              (message-fetch-field "Subject"))
            "xFwd: Lunch")))

(cort-deftest gog-mail/no-mml-attachments
  '((:equal (gog-tests--with-fake dir
              (list
               (mapcar (lambda (body)
                         (gog-tests--in-draft nil body
                           (car (condition-case err (gog-mail-save-draft) (user-error err)))))
                       '("<#part type=\"text/plain\" filename=\"~/a.txt\">\n<#/part>\n"
                         "See <#multipart type=mixed>\n"))
               (gog-tests--calls dir)
               ;; A quoted message may contain anything.
               (gog-tests--in-draft nil "> <#part type=x>\nSee <#particle>\n"
                 (vow-wait (gog-mail-save-draft) 10)
                 (buffer-live-p buffer))
               (gog-tests--in-draft nil ""
                 (list (key-binding (kbd "C-c C-a"))
                       (command-remapping 'mml-attach-file)
                       (car (condition-case err (gog-mail-draft-attach) (user-error err)))))))
            '((user-error user-error) nil nil
              (gog-mail-draft-attach gog-mail-draft-attach user-error)))))


;;; Compatibility

(cort-deftest gog/compatibility
  '((:equal (list (with-temp-buffer
                    (gog-mail-search-mode)
                    (setq gog-mail--query "is:starred")
                    (cdr (funcall bookmark-make-record-function)))
                  (with-temp-buffer
                    (gog-mail-show-mode)
                    (setq gog-mail--thread
                          (gog-mail-thread-create :account "you@example.com" :id "t-1"
                                                  :subject "Lunch"))
                    (cdr (funcall bookmark-make-record-function)))
                  (with-temp-buffer
                    (gog-calendar-mode)
                    (cdr (funcall bookmark-make-record-function)))
                  (with-temp-buffer
                    (gog-dashboard-mode)
                    (cdr (funcall bookmark-make-record-function))))
            '(((query . "is:starred") (handler . gog-mail-bookmark-jump))
              ((account . "you@example.com") (thread-id . "t-1") (subject . "Lunch")
               (handler . gog-mail-show-bookmark-jump))
              ((handler . gog-calendar-bookmark-jump))
              ((handler . gog-dashboard-bookmark-jump))))
    (:equal (seq-remove #'custom-variable-p
                        '(gog-program gog-process-timeout gog-process-max gog-accounts
                          gog-mail-search-max gog-mail-saved-searches gog-mail-mark-read-on-open
                          gog-mail-prefer-html gog-mail-hidden-labels gog-mail-cited-lines-shown
                          gog-mail-cited-lines-max gog-calendar-days gog-calendar-default-account
                          gog-calendar-max-events gog-calendar-timezone gog-dashboard-mail-query
                          gog-dashboard-mail-max gog-dashboard-days))
            nil)
    (:equal (let* ((received nil)
                   (gog-mail-thread-change-functions
                    (list (lambda (&rest args) (push args received))))
                   (thread (gog-mail-thread-create :account "you@example.com" :id "t-1"
                                                   :labels '("INBOX"))))
              (gog-mail--update-thread thread #'identity)
              (equal received (list (list thread))))
            t)
    (:equal (let ((root (expand-file-name ".." gog-tests--directory)))
              (with-temp-buffer
                (insert-file-contents (expand-file-name "gog.el" root))
                (re-search-forward "^;; Version: \\(.+\\)$")
                (let ((version (match-string 1)))
                  (erase-buffer)
                  (insert-file-contents (expand-file-name "flake.nix" root))
                  (re-search-forward "pname = \"gog\";\n *version = \"\\([^\"]+\\)\"")
                  (equal version (match-string 1)))))
            t)))

;;; gog-tests.el ends here
