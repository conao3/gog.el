;;; gog-dashboard.el --- Unread mail and upcoming events through gog  -*- lexical-binding: t; -*-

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

;; `gog-dashboard' shows, in one buffer, the unread inbox threads and
;; the events of today and tomorrow of every account.  The keys of the
;; search buffer work on a thread line, and the keys of the calendar
;; buffer work on an event line.

;;; Code:

(require 'gog)
(require 'gog-mail)
(require 'gog-calendar)

(defcustom gog-dashboard-mail-query "is:unread in:inbox"
  "Gmail query of the threads that the dashboard shows."
  :type 'string
  :group 'gog)

(defcustom gog-dashboard-mail-max 20
  "Number of threads that the dashboard reads from each account."
  :type 'natnum
  :group 'gog)

(defcustom gog-dashboard-days 2
  "Number of days, from today, whose events the dashboard shows."
  :type 'natnum
  :group 'gog)

(defface gog-dashboard-heading
  '((t :inherit (bold font-lock-function-name-face)))
  "Face for the section headings of the dashboard."
  :group 'gog)

(defvar-local gog-dashboard--threads nil
  "The `gog-mail-thread' values of the dashboard.")

(defvar-local gog-dashboard--events nil
  "The `gog-calendar-event' values of the dashboard.")

(defvar-local gog-dashboard--accounts nil
  "The accounts that the dashboard reads.")

(defvar-local gog-dashboard--loading nil
  "Non-nil while the dashboard waits for gog.")

(defvar-local gog-dashboard--mail-errors nil
  "Alist of (ACCOUNT . MESSAGE) for mail or account discovery errors.")

(defvar-local gog-dashboard--calendar-errors nil
  "Alist of (ACCOUNT . MESSAGE) for calendar errors.")

(defvar-keymap gog-dashboard-mode-map
  :doc "Keymap for `gog-dashboard-mode'."
  :parent special-mode-map
  "RET" #'gog-dashboard-open
  "n" #'gog-dashboard-next-item
  "p" #'gog-dashboard-previous-item
  "a" #'gog-mail-archive
  "u" #'gog-mail-toggle-unread
  "*" #'gog-mail-toggle-star
  "+" #'gog-mail-add-label
  "-" #'gog-mail-remove-label
  "d" #'gog-dashboard-delete
  "r" #'gog-mail-reply
  "R" #'gog-dashboard-reply-all-or-respond
  "f" #'gog-mail-forward
  "c" #'gog-dashboard-compose-or-create
  "e" #'gog-calendar-edit-event
  "o" #'gog-dashboard-browse
  "W" #'gog-dashboard-copy-link
  "m" #'gog-mail
  "C" #'gog-calendar
  "g" #'revert-buffer)

(defun gog-dashboard--event-changed (&optional _event)
  "Reread every live dashboard buffer after a calendar event change."
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (when (and (derived-mode-p 'gog-dashboard-mode)
                 revert-buffer-function)
        (funcall revert-buffer-function nil t)))))

(define-derived-mode gog-dashboard-mode special-mode "Gog-Dashboard"
  "Major mode for the unread threads and upcoming events of every account.

\\{gog-dashboard-mode-map}"
  (setq-local revert-buffer-function #'gog-dashboard--revert)
  (setq-local truncate-lines t)
  (setq-local bookmark-make-record-function #'gog-dashboard--bookmark-record)
  (hl-line-mode 1)
  (add-hook 'gog-mail-thread-change-functions #'gog-dashboard--thread-changed)
  (add-hook 'gog-calendar-event-change-functions #'gog-dashboard--event-changed))

(defun gog-dashboard--thread-line (thread)
  "Insert the line of THREAD."
  (let ((start (point))
        (face (gog-mail--thread-face thread)))
    (insert "  "
            (propertize (truncate-string-to-width (gog-mail--format-date thread) 10 nil ?\s)
                        'face (or face 'gog-mail-date))
            "  "
            (propertize (truncate-string-to-width
                         (gog-account-label (gog-mail-thread-account thread)) 8 nil ?\s "...")
                        'face (if (memq face '(gog-mail-dimmed gog-mail-trashed))
                                  face
                                'gog-mail-account))
            " "
            (propertize (truncate-string-to-width
                         (gog-mail--short-from (gog-mail-thread-from thread)) 22 nil ?\s "...")
                        'face face)
            " "
            (if (gog-mail--starred-p thread)
                (propertize "* " 'face 'gog-mail-star)
              "  ")
            (gog-mail--subject-cell thread face)
            "\n")
    (put-text-property start (point) 'gog-mail-thread thread)))

(defun gog-dashboard--heading (title &optional count)
  "Insert the section heading TITLE, followed by COUNT when non-nil."
  (insert (propertize title 'face 'gog-dashboard-heading)
          (if count (propertize (format "  %d" count) 'face 'shadow) "")
          "\n"))

(defun gog-dashboard--matching-thread-p (thread)
  "Return non-nil if THREAD still matches `gog-dashboard-mail-query'."
  (let ((query (downcase gog-dashboard-mail-query)))
    (cond
     ((gog-mail-thread-state thread) nil)
     ;; Trust server matches when terms may be alternatives or negated.
     ((string-match-p (rx (or (any "{}()\"")
                              (seq (or string-start space) (or "-" "or " "around "))))
                      query)
      t)
     (t
      (and (or (not (string-match-p "\\_<\\(?:is\\|label\\):unread\\_>" query))
               (gog-mail--unread-p thread))
           (or (not (string-match-p "\\_<\\(?:is\\|label\\):starred\\_>" query))
               (gog-mail--starred-p thread)))))))

(defun gog-dashboard--render ()
  "Show the threads and events of the dashboard."
  (let ((inhibit-read-only t)
        (line (line-number-at-pos)))
    (erase-buffer)
    (setq header-line-format
          (concat (string-replace
                   "%" "%%"
                   (format " %s   %s"
                           (mapconcat #'gog-account-label gog-dashboard--accounts ", ")
                           (if gog-dashboard--loading
                               "loading..."
                             (format-time-string "updated %H:%M"))))
                  "   "
                  (gog-help-hint 'gog-dashboard-mode-map)))
    (gog-dashboard--heading (format "Mail: %s" gog-dashboard-mail-query)
                            (and (not gog-dashboard--loading)
                                 (seq-count #'gog-dashboard--matching-thread-p
                                            gog-dashboard--threads)))
    (cond
     (gog-dashboard--threads (mapc #'gog-dashboard--thread-line gog-dashboard--threads))
     (gog-dashboard--loading (insert (propertize "  Loading...\n" 'face 'gog-mail-footer)))
     (gog-dashboard--mail-errors
      (insert (propertize "  Search returned errors.\n" 'face 'gog-mail-footer)))
     (t (insert (propertize (format "  No threads match %s.\n" gog-dashboard-mail-query)
                            'face 'gog-mail-footer))))
    (insert "\n")
    (gog-dashboard--heading "Events")
    (let ((today (gog-calendar--day-start nil))
          (now (current-time)))
      (dotimes (i gog-dashboard-days)
        (let ((day (gog-calendar--add-days today i)))
          (gog-calendar-insert-day day (gog-calendar-events-on gog-dashboard--events day) now))))
    (when (or gog-dashboard--mail-errors gog-dashboard--calendar-errors)
      (insert "\n")
      (dolist (err (append gog-dashboard--mail-errors gog-dashboard--calendar-errors))
        (insert (propertize (format "%s: %s\n" (gog-account-label (car err)) (cdr err))
                            'face 'error))))
    (goto-char (point-min))
    (forward-line (1- line))))

(defun gog-dashboard--thread-changed (thread)
  "Sync THREAD and redraw any dashboards that list it."
  (let ((key (gog-mail--thread-key thread))
        (labels (gog-mail-thread-labels thread))
        (state (gog-mail-thread-state thread)))
    (dolist (buffer (buffer-list))
      (with-current-buffer buffer
        (when (derived-mode-p 'gog-dashboard-mode)
          (let ((found nil))
            (dolist (other gog-dashboard--threads)
              (when (equal (gog-mail--thread-key other) key)
                (setf (gog-mail-thread-labels other) labels)
                (when state (setf (gog-mail-thread-state other) state))
                (setq found t)))
            (when found
              (gog-dashboard--render))))))))

(vow-defun gog-dashboard--load (buffer)
  "Read the threads and events of BUFFER and show them."
  (let* ((load (buffer-local-value 'gog--load buffer))
         (accounts (buffer-local-value 'gog-dashboard--accounts buffer))
         (today (gog-calendar--day-start nil))
         (end (gog-calendar--add-days today gog-dashboard-days)))
    (vow-await (let ((gog--process-load load))
                 (vow-all (append (list (gog-load-aliases))
                                  (mapcar #'gog-mail-load-labels accounts)
                                  (mapcar #'gog-calendar-load-calendars accounts)))))
    (when (gog--current-load-p buffer load)
      (pcase-let* ((`(,mail ,calendar)
                    (vow-await
                     (let ((gog--process-load load))
                       (vow-all
                        (list (gog-run-all accounts "gmail" "search"
                                           "--max" (number-to-string gog-dashboard-mail-max)
                                           "--" gog-dashboard-mail-query)
                              (gog-run-all accounts "calendar" "events" "--all"
                                           "--from" (format-time-string "%FT%T%:z" today)
                                           "--to" (format-time-string "%FT%T%:z" end)
                                           "--max" (number-to-string gog-calendar-max-events)
                                           "--all-pages"))))))
                   (`(,threads ,mail-errors ,_) (gog-mail--merge mail))
                   (`(,events ,calendar-errors) (gog-calendar--merge calendar)))
        (when (gog--current-load-p buffer load)
          (with-current-buffer buffer
            (setq gog-dashboard--threads threads)
            (setq gog-dashboard--events events)
            (setq gog-dashboard--mail-errors mail-errors)
            (setq gog-dashboard--calendar-errors calendar-errors)
            (setq gog-dashboard--loading nil)
            (setq mode-line-process nil)
            (gog-dashboard--render)
            (unless (gog-dashboard--item-p (point))
              (goto-char (point-min))
              (gog-dashboard-next-item))))))))

(defun gog-dashboard--revert (&rest _)
  "Read the threads and events of the dashboard again."
  (when current-prefix-arg
    (gog-clear-caches (and (local-variable-p 'gog-dashboard--accounts)
                           gog-dashboard--accounts)))
  (setq gog-dashboard--loading t)
  (setq gog-dashboard--mail-errors nil)
  (setq gog-dashboard--calendar-errors nil)
  (setq mode-line-process ":loading")
  (gog-dashboard--render)
  (if (not (local-variable-p 'gog-dashboard--accounts))
      (gog--load-accounts
       (current-buffer)
       (lambda (accounts)
         (setq gog-dashboard--accounts accounts)
         (gog-dashboard--revert))
       (lambda (reason)
         (setq gog-dashboard--loading nil)
         (setq gog-dashboard--mail-errors (list (cons "gog" (gog-error-message reason))))
         (setq mode-line-process ":error")
         (gog-dashboard--render)))
    (let ((buffer (current-buffer))
          (load (gog--begin-load)))
      (vow-catch (gog-dashboard--load buffer)
                 (lambda (reason)
                   (when (gog--current-load-p buffer load)
                     (with-current-buffer buffer
                       (setq gog-dashboard--loading nil)
                       (setq mode-line-process ":error")
                       (gog-dashboard--render))
                     (gog-report reason)))))))

(defun gog-dashboard--bookmark-record ()
  "Return a bookmark record that opens the dashboard."
  `("gog-dashboard" (handler . gog-dashboard-bookmark-jump)))

;;;###autoload
(defun gog-dashboard-bookmark-jump (_bookmark)
  "Open the dashboard."
  (set-buffer (save-window-excursion (gog-dashboard))))

(put 'gog-dashboard-bookmark-jump 'bookmark-handler-type "Gog-Dashboard")

;;;###autoload
(defun gog-dashboard ()
  "Show the unread threads and the events of today and tomorrow."
  (interactive)
  (let ((buffer (get-buffer-create "*gog-dashboard*")))
    (with-current-buffer buffer
      (unless (derived-mode-p 'gog-dashboard-mode)
        (gog-dashboard-mode)))
    (pop-to-buffer-same-window buffer)
    (with-current-buffer buffer
      (kill-local-variable 'gog-dashboard--accounts)
      (gog-dashboard--revert))
    buffer))

(defun gog-dashboard--item-p (pos)
  "Return non-nil if POS is on a thread or an event."
  (or (get-text-property pos 'gog-mail-thread)
      (get-text-property pos 'gog-calendar-event)))

(defun gog-dashboard-next-item ()
  "Move to the next thread or event."
  (interactive nil gog-dashboard-mode)
  (let ((pos (save-excursion
               (forward-line 1)
               (while (and (not (eobp)) (not (gog-dashboard--item-p (point))))
                 (forward-line 1))
               (and (gog-dashboard--item-p (point)) (point)))))
    (if pos (goto-char pos) (message "gog-dashboard: last item"))))

(defun gog-dashboard-previous-item ()
  "Move to the previous thread or event."
  (interactive nil gog-dashboard-mode)
  (let ((pos (save-excursion
               (forward-line -1)
               (while (and (not (bobp)) (not (gog-dashboard--item-p (point))))
                 (forward-line -1))
               (and (gog-dashboard--item-p (point)) (point)))))
    (if pos (goto-char pos) (message "gog-dashboard: first item"))))

(defun gog-dashboard-open ()
  "Open the thread or show the event at point."
  (interactive nil gog-dashboard-mode)
  (cond
   ((get-text-property (point) 'gog-mail-thread)
    (gog-mail-show-thread (get-text-property (point) 'gog-mail-thread) (current-buffer)))
   ((get-text-property (point) 'gog-calendar-event)
    (gog-calendar-show-event))
   (t (user-error "No thread or event here"))))

(defun gog-dashboard-delete ()
  "Move the thread at point to the trash, or delete the event at point."
  (interactive nil gog-dashboard-mode)
  (if (get-text-property (point) 'gog-calendar-event)
      (gog-calendar-delete-event)
    (gog-mail-trash)))

(defun gog-dashboard-reply-all-or-respond ()
  "Reply to all on a thread line, or answer the invitation on an event line."
  (interactive nil gog-dashboard-mode)
  (call-interactively (if (get-text-property (point) 'gog-calendar-event)
                          #'gog-calendar-respond
                        #'gog-mail-reply-all)))

(defun gog-dashboard-compose-or-create ()
  "Create an event on an event line, or write a new message elsewhere."
  (interactive nil gog-dashboard-mode)
  (call-interactively (if (get-text-property (point) 'gog-calendar-event)
                          #'gog-calendar-create-event
                        #'gog-mail-compose)))

(defun gog-dashboard-browse ()
  "Open the thread or event at point in a web browser."
  (interactive nil gog-dashboard-mode)
  (if (get-text-property (point) 'gog-calendar-event)
      (gog-calendar-browse)
    (gog-mail-browse)))

(defun gog-dashboard-copy-link ()
  "Copy the link of the thread or event at point to the kill ring."
  (interactive nil gog-dashboard-mode)
  (if (get-text-property (point) 'gog-calendar-event)
      (gog-calendar-copy-link)
    (gog-mail-copy-link)))

(provide 'gog-dashboard)

;;; gog-dashboard.el ends here
