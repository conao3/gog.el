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

(defvar-keymap gog-dashboard-mode-map
  :doc "Keymap for `gog-dashboard-mode'."
  :parent special-mode-map
  "RET" #'gog-dashboard-open
  "n" #'gog-dashboard-next-item
  "p" #'gog-dashboard-previous-item
  "a" #'gog-mail-archive
  "u" #'gog-mail-toggle-unread
  "+" #'gog-mail-add-label
  "-" #'gog-mail-remove-label
  "d" #'gog-dashboard-delete
  "r" #'gog-mail-reply
  "R" #'gog-mail-reply-all
  "f" #'gog-mail-forward
  "c" #'gog-mail-compose
  "o" #'gog-dashboard-browse
  "m" #'gog-mail
  "C" #'gog-calendar
  "g" #'revert-buffer)

(define-derived-mode gog-dashboard-mode special-mode "Gog-Dashboard"
  "Major mode for the unread threads and upcoming events of every account.

\\{gog-dashboard-mode-map}"
  (setq-local revert-buffer-function #'gog-dashboard--revert)
  (setq-local truncate-lines t)
  (add-hook 'gog-mail-thread-change-functions #'gog-dashboard--thread-changed))

(defun gog-dashboard--thread-line (thread)
  "Insert the line of THREAD."
  (let ((start (point))
        (face (and (gog-mail--unread-p thread) 'gog-mail-unread)))
    (insert "  "
            (propertize (gog-mail--format-date thread) 'face face)
            "  "
            (propertize (truncate-string-to-width
                         (gog-account-label (gog-mail-thread-account thread)) 8 nil ?\s "…")
                        'face 'gog-mail-account)
            " "
            (propertize (truncate-string-to-width
                         (gog-mail--short-from (gog-mail-thread-from thread)) 22 nil ?\s "…")
                        'face face)
            " "
            (propertize (rfc2047-decode-string (gog-mail-thread-subject thread)) 'face face)
            "\n")
    (put-text-property start (point) 'gog-mail-thread thread)))

(defun gog-dashboard--render ()
  "Show the threads and events of the dashboard."
  (let ((inhibit-read-only t)
        (line (line-number-at-pos)))
    (erase-buffer)
    (insert (propertize (format "Unread mail (%s)" gog-dashboard-mail-query)
                        'face 'gog-dashboard-heading)
            (format "  %d\n" (length (seq-filter #'gog-mail--unread-p gog-dashboard--threads))))
    (if gog-dashboard--threads
        (mapc #'gog-dashboard--thread-line gog-dashboard--threads)
      (insert "  (none)\n"))
    (insert "\n" (propertize "Events" 'face 'gog-dashboard-heading) "\n")
    (let ((today (gog-calendar--day-start nil)))
      (dotimes (i gog-dashboard-days)
        (let* ((day (gog-calendar--add-days today i))
               (events (gog-calendar-events-on gog-dashboard--events day)))
          (insert (propertize (format-time-string "%a %Y-%m-%d" day)
                              'face (if (= i 0) 'gog-calendar-today 'gog-calendar-date))
                  "\n")
          (if events
              (mapc #'gog-calendar--insert-event events)
            (insert "  (none)\n")))))
    (goto-char (point-min))
    (forward-line (1- line))))

(defun gog-dashboard--thread-changed (thread)
  "Redraw the dashboards that list THREAD."
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (when (and (derived-mode-p 'gog-dashboard-mode)
                 (memq thread gog-dashboard--threads))
        (gog-dashboard--render)))))

(vow-defun gog-dashboard--load (buffer)
  "Read the threads and events of BUFFER and show them."
  (let* ((accounts (buffer-local-value 'gog-dashboard--accounts buffer))
         (today (gog-calendar--day-start nil))
         (end (gog-calendar--add-days today gog-dashboard-days)))
    (vow-await (vow-all (append (list (gog-load-aliases))
                                (mapcar #'gog-mail-load-labels accounts)
                                (mapcar #'gog-calendar-load-calendars accounts))))
    (pcase-let* ((`(,mail ,calendar)
                  (vow-await
                   (vow-all
                    (list (gog-run-all accounts "gmail" "search"
                                       "--max" (number-to-string gog-dashboard-mail-max)
                                       "--" gog-dashboard-mail-query)
                          (gog-run-all accounts "calendar" "events" "--all"
                                       "--from" (format-time-string "%FT%T%:z" today)
                                       "--to" (format-time-string "%FT%T%:z" end)
                                       "--max" (number-to-string gog-calendar-max-events)
                                       "--all-pages")))))
                 (`(,threads ,mail-errors ,_) (gog-mail--merge mail))
                 (`(,events ,calendar-errors) (gog-calendar--merge calendar)))
      (when (buffer-live-p buffer)
        (with-current-buffer buffer
          (setq gog-dashboard--threads threads)
          (setq gog-dashboard--events events)
          (setq mode-line-process nil)
          (gog-dashboard--render)
          (when-let* ((errors (append mail-errors calendar-errors)))
            (message "gog-dashboard: %s"
                     (mapconcat (lambda (err)
                                  (format "%s: %s" (gog-account-label (car err)) (cdr err)))
                                errors "  "))))))))

(defun gog-dashboard--revert (&rest _)
  "Read the threads and events of the dashboard again."
  (setq mode-line-process ":loading")
  (vow-catch (gog-dashboard--load (current-buffer)) #'gog-report))

;;;###autoload
(defun gog-dashboard ()
  "Show the unread threads and the events of today and tomorrow."
  (interactive)
  (let ((buffer (get-buffer-create "*gog-dashboard*")))
    (with-current-buffer buffer
      (unless (derived-mode-p 'gog-dashboard-mode)
        (gog-dashboard-mode)))
    (pop-to-buffer-same-window buffer)
    (vow-catch
     (vow-then (gog-account-list)
               (lambda (accounts)
                 (with-current-buffer buffer
                   (setq gog-dashboard--accounts accounts)
                   (setq mode-line-process ":loading"))
                 (gog-dashboard--load buffer)))
     #'gog-report)))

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

(defun gog-dashboard-browse ()
  "Open the thread or event at point in a web browser."
  (interactive nil gog-dashboard-mode)
  (if (get-text-property (point) 'gog-calendar-event)
      (gog-calendar-browse)
    (gog-mail-browse)))

(provide 'gog-dashboard)

;;; gog-dashboard.el ends here
