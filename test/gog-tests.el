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

(defmacro gog-tests--with-fake (dir &rest body)
  "Run BODY with test/fake-gog as gog, binding DIR to its record directory."
  (declare (indent 1))
  `(let* ((,dir (make-temp-file "gog-tests-" t))
          (process-environment (cons (concat "GOG_FAKE_DIR=" ,dir) process-environment))
          (gog-program (expand-file-name "fake-gog" gog-tests--directory))
          (gog-accounts nil)
          (gog--aliases nil)
          (gog-mail--labels nil))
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
            '("--json" "--no-input" "--account" "me" "gmail" "search" "in:inbox"))
    (:equal (gog--arguments nil '("auth" "list"))
            '("--json" "--no-input" "auth" "list"))))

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
              (vow-wait (gog-run "empty@example.com" "gmail" "search" "x") 10))
            nil)
    (:equal (gog-tests--with-fake dir
              (gog-tests--rejection (gog-run "broken@example.com" "gmail" "search" "x")))
            '(gog-error "No auth for gmail broken@example.com." 4 "auth_required"))
    (:equal (gog-tests--with-fake dir
              (vow-wait (gog-run "me" "auth" "list") 10)
              (gog-tests--calls dir))
            '("--json --no-input --account me auth list"))))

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
            '("--json --no-input --account you@example.org gmail search --max 50 -- in:inbox"))))

(cort-deftest gog-mail/actions
  '((:equal (gog-tests--with-fake dir
              (with-current-buffer (gog-tests--search '("you@example.com"))
                (goto-char (point-min))
                (gog-mail-toggle-unread)
                (vow-wait (vow-delay 0.3) 10)
                (prog1 (list (gog-mail-thread-labels (gog-mail--current-thread))
                             (car (last (gog-tests--calls dir))))
                  (kill-buffer))))
            '(("INBOX")
              "--json --no-input --account you@example.com gmail labels modify t-1 --remove UNREAD"))
    (:equal (gog-tests--with-fake dir
              (with-current-buffer (gog-tests--search '("you@example.com"))
                (goto-char (point-min))
                (gog-mail-archive)
                (vow-wait (vow-delay 0.3) 10)
                (prog1 (list (gog-mail-thread-labels (car gog-mail--threads))
                             (gog-mail--thread-face (car gog-mail--threads))
                             (gog-mail--thread-face (cadr gog-mail--threads))
                             (car (last (gog-tests--calls dir))))
                  (kill-buffer))))
            '(("UNREAD") gog-mail-dimmed nil
              "--json --no-input --account you@example.com gmail archive --thread t-1"))))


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
            '("text/html"))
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
                                      (search-forward "Shall we meet")
                                      (and (invisible-p (point)) t))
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
            '("gmail" "drafts" "update" "r-1" "--to" "friend@example.com"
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
                    (gog-mail-save-draft-and-continue)
                    (vow-wait (vow-delay 0.5) 10)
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
                (with-current-buffer buffer
                  (gog-mail-save-draft))
                (vow-wait (vow-delay 0.5) 10)
                (list (buffer-live-p buffer)
                      (gog-tests--file dir "body")
                      (replace-regexp-in-string "--body-file [^ ]+" "--body-file FILE"
                                                (car (last (gog-tests--calls dir)))))))
            (list nil "\nSee you at noon.\n"
                  "--json --no-input --account you@example.com gmail drafts create --to friend@example.com --subject Re: Lunch --body-file FILE --reply-to-message-id m-2"))))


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
            '(t t "--json --no-input --account you@example.com calendar events --all --from 2026-11-23T00:00:00-05:00 --to 2026-11-30T00:00:00-05:00 --max 250 --all-pages"))))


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
                "--json --no-input --account you@example.com gmail search --max 20 -- is:unread in:inbox"))))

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
                        (let* ((handle (nth 2 (car gog-mail--messages)))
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
            '(t "r-1" "\n一行目\n"))))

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

;;; gog-tests.el ends here
