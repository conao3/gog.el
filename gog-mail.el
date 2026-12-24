;;; gog-mail.el --- Gmail threads through the gog CLI  -*- lexical-binding: t; -*-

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

;; This file holds the threads that the mail buffers share, their labels
;; and the commands that change them: archive, trash, toggle the unread
;; state and the star, add and remove labels.  It loads the buffers:
;;
;; - gog-mail-search.el: `gog-mail', the list of threads.
;; - gog-mail-show.el: the messages of one thread.
;; - gog-mail-draft.el: new messages, replies and forwards.

;;; Code:

(require 'gog)
(require 'mail-parse)
(require 'rfc2047)
(require 'tabulated-list)

(declare-function gog-mail--search-render "gog-mail-search")

(defcustom gog-mail-hidden-labels
  '("INBOX" "UNREAD" "STARRED" "IMPORTANT" "CATEGORY_PERSONAL" "CATEGORY_SOCIAL"
    "CATEGORY_PROMOTIONS" "CATEGORY_UPDATES" "CATEGORY_FORUMS")
  "Gmail label IDs that the search buffer does not show."
  :type '(repeat string)
  :group 'gog)

(defface gog-mail-unread
  '((t :inherit bold))
  "Face for unread threads in the search buffer."
  :group 'gog)

(defface gog-mail-account
  '((t :inherit gog-account))
  "Face for the account column and the account of a thread."
  :group 'gog)

(defface gog-mail-labels
  '((t :inherit font-lock-constant-face))
  "Face for the labels of a thread."
  :group 'gog)

(defface gog-mail-star
  '((t :inherit warning))
  "Face for the star of a starred thread."
  :group 'gog)

(defface gog-mail-date
  '((t :inherit shadow))
  "Face for the date of a read thread."
  :group 'gog)

(defface gog-mail-dimmed
  '((t :inherit shadow))
  "Face for a thread that left the search, such as an archived one."
  :group 'gog)

(defface gog-mail-trashed
  '((t :inherit gog-mail-dimmed :strike-through t))
  "Face for a thread moved to the trash."
  :group 'gog)

(defface gog-mail-footer
  '((t :inherit shadow :slant italic))
  "Face for the line after the last thread of a search."
  :group 'gog)

(defvar gog-mail--labels nil
  "Alist of (ACCOUNT . LABELS) where LABELS is a list of (ID . NAME).")


;;; Threads

(cl-defstruct (gog-mail-thread (:constructor gog-mail-thread-create)
                               (:copier nil))
  "A Gmail thread as listed by a search."
  account id date time from subject labels count state)

(defun gog-mail--thread-from-json (account json)
  "Return a `gog-mail-thread' of ACCOUNT from the search result JSON."
  (gog-mail-thread-create
   :account account
   :id (alist-get 'id json)
   :date (alist-get 'date json)
   :time (gog-parse-time (alist-get 'internalDateIso json))
   :from (or (alist-get 'from json) "")
   :subject (or (alist-get 'subject json) "")
   :labels (alist-get 'labels json)
   :count (or (alist-get 'messageCount json) 1)))

(defun gog-mail--merge (results)
  "Merge the search RESULTS of several accounts, newest thread first.
RESULTS is the value of `gog-run-all'.  Return (THREADS ERRORS
TOKENS), where ERRORS is a list of (ACCOUNT . MESSAGE) and TOKENS is
a list of (ACCOUNT . NEXT-PAGE-TOKEN)."
  (let (threads errors tokens)
    (pcase-dolist (`(,account . ,result) results)
      (if (gog-result-error-p result)
          (push (cons account (gog-error-message result)) errors)
        (dolist (json (alist-get 'threads result))
          (push (gog-mail--thread-from-json account json) threads))
        (let ((token (alist-get 'nextPageToken result)))
          (when (and token (not (string-empty-p token)))
            (push (cons account token) tokens)))))
    (list (sort threads
                :key (lambda (thread)
                       (float-time (or (gog-mail-thread-time thread) 0)))
                :reverse t)
          (nreverse errors)
          (nreverse tokens))))

(defun gog-mail-parse-addresses (value)
  "Return the addresses in the header VALUE as (ADDRESS . NAME) pairs.
NAME is nil when the address has no display name.  Unquoted names
with non-ASCII characters are kept."
  (let ((decoded (rfc2047-decode-string value)))
    (mapcar (lambda (pair)
              (if (and (cdr pair) (not (string-empty-p (cdr pair))))
                  pair
                (let ((name (and (string-match
                                  (concat "\\(?:\\`\\|,\\)[ \t]*\\([^,<>\"]*[^,<>\" \t]\\)[ \t]*<"
                                          (regexp-quote (car pair)) ">")
                                  decoded)
                                 (match-string 1 decoded))))
                  (cons (car pair) name))))
            (ignore-errors (mail-header-parse-addresses decoded)))))

(defun gog-mail--short-from (from)
  "Return the display name of the From header FROM, or its address."
  (let ((pair (car (gog-mail-parse-addresses from))))
    (gog--one-line
     (string-trim
      (or (cdr pair) (car pair) (rfc2047-decode-string from))
      "[\" ]+" "[\" ]+"))))

(defconst gog-mail--system-label-regexp
  "\\`\\(?:INBOX\\|UNREAD\\|STARRED\\|IMPORTANT\\|SENT\\|DRAFT\\|TRASH\\|SPAM\\|CHAT\\|CATEGORY_[A-Z0-9_]+\\)\\'"
  "Regular expression matching Gmail system label IDs.")

(defun gog-mail--system-label-p (label)
  "Return non-nil if LABEL is a known Gmail system label ID."
  (let ((case-fold-search nil))
    (and (stringp label)
         (string-match-p gog-mail--system-label-regexp label)
         t)))

(defun gog-mail--normalize-label-id (account label)
  "Return the canonical label ID of LABEL for ACCOUNT.
LABEL may be a label ID or a label display name."
  (let ((labels (alist-get account gog-mail--labels nil nil #'equal)))
    (cond
     ((assoc label labels) label)
     ((car (rassoc label labels)))
     (t label))))

(defun gog-mail--label-display-name (account label)
  "Return the display name of LABEL for ACCOUNT."
  (let* ((labels (alist-get account gog-mail--labels nil nil #'equal))
         (id (gog-mail--normalize-label-id account label))
         (name (or (cdr (assoc id labels)) label)))
    (if (gog-mail--system-label-p id)
        (downcase name)
      name)))

(defun gog-mail--label-name (account id)
  "Return the name of the label ID of ACCOUNT."
  (let ((labels (alist-get account gog-mail--labels nil nil #'equal)))
    (or (cdr (assoc id labels))
        (cdr (assoc (gog-mail--normalize-label-id account id) labels))
        id)))

(defun gog-mail--visible-labels (thread)
  "Return the label names of THREAD to show, as one string."
  (let ((account (gog-mail-thread-account thread)))
    (mapconcat
     (lambda (label)
       (gog-mail--label-display-name account label))
     (seq-remove (lambda (label)
                   (or (member label gog-mail-hidden-labels)
                       (member (gog-mail--normalize-label-id account label)
                               gog-mail-hidden-labels)))
                 (gog-mail-thread-labels thread))
     " ")))

(defun gog-mail--unread-p (thread)
  "Return non-nil if THREAD is unread."
  (member "UNREAD" (gog-mail-thread-labels thread)))

(defun gog-mail-load-labels (account)
  "Return a vow that reads the labels of ACCOUNT into `gog-mail--labels'."
  (if (assoc account gog-mail--labels)
      (vow-resolved (alist-get account gog-mail--labels nil nil #'equal))
    (vow-then (gog-run-read account "gmail" "labels" "list")
              (lambda (json)
                (let ((labels (mapcar (lambda (label)
                                        (cons (alist-get 'id label)
                                              (alist-get 'name label)))
                                      (alist-get 'labels json))))
                  (when labels
                    (setf (alist-get account gog-mail--labels nil nil #'equal) labels))
                  labels))
              (lambda (_) nil))))

(defvar-local gog-mail--threads nil
  "The `gog-mail-thread' values listed in the search buffer.")

(defvar-local gog-mail--thread-table nil
  "Hash table mapping (ACCOUNT . ID) keys to `gog-mail-thread' objects.")

(defun gog-mail-format-time (time &optional with-time)
  "Return TIME as a short date for a list.
Today shows the time, the last week the weekday and time, this year
the month and day, and earlier years or future dates the month/day or
full date.  When WITH-TIME is non-nil, show the time too."
  (let ((days (- (time-to-days nil) (time-to-days time))))
    (cond
     ((= days 0) (format-time-string "%H:%M" time))
     ((= days 1) (format-time-string "Yest %H:%M" time))
     ((and (> days 1) (< days 7)) (format-time-string "%a %H:%M" time))
     ((equal (format-time-string "%Y" time) (format-time-string "%Y"))
      (format-time-string (if with-time "%b %d %H:%M" "%b %d") time))
     (t (format-time-string (if with-time "%Y-%m-%d %H:%M" "%Y-%m-%d") time)))))

(defun gog-mail--format-date (thread)
  "Return the date of THREAD for a list, with the full date as `help-echo'."
  (let ((time (gog-mail-thread-time thread)))
    (if time
        (propertize (gog-mail-format-time time)
                    'help-echo (format-time-string "%Y-%m-%d %a %H:%M" time))
      (or (gog-mail-thread-date thread) ""))))

(defun gog-mail--thread-key (thread)
  "Return the (ACCOUNT . ID) key of THREAD."
  (cons (gog-mail-thread-account thread) (gog-mail-thread-id thread)))

(defun gog-mail--find-thread (key)
  "Return the thread of the search buffer whose key is KEY."
  (or (and (hash-table-p gog-mail--thread-table)
           (gethash key gog-mail--thread-table))
      (seq-find (lambda (thread) (equal (gog-mail--thread-key thread) key))
                gog-mail--threads)))

(defun gog-mail--starred-p (thread)
  "Return non-nil if THREAD is starred."
  (member "STARRED" (gog-mail-thread-labels thread)))

(defun gog-mail--thread-face (thread)
  "Return the face of the line of THREAD.
A thread that was archived or moved to the trash from Emacs is dimmed."
  (pcase (gog-mail-thread-state thread)
    ('trashed 'gog-mail-trashed)
    ('archived 'gog-mail-dimmed)
    (_ (and (gog-mail--unread-p thread) 'gog-mail-unread))))

(defun gog-mail--subject-cell (thread face)
  "Return the labels and subject of THREAD with FACE."
  (let ((labels (gog-mail--visible-labels thread))
        (subject (gog--one-line (rfc2047-decode-string (gog-mail-thread-subject thread)))))
    (concat (if (string-empty-p labels)
                ""
              (propertize (concat labels " ")
                          'face (if (memq face '(gog-mail-dimmed gog-mail-trashed))
                                    face
                                  (if face (list 'gog-mail-labels face) 'gog-mail-labels))))
            (propertize (if (string-empty-p subject) "(no subject)" subject)
                        'face face))))


;;; Thread actions

(defvar-local gog-mail--thread nil
  "The `gog-mail-thread' that the thread buffer shows.")

(defvar gog-mail-thread-change-functions nil
  "Functions called with a `gog-mail-thread' whose labels changed.")

(defun gog-mail--current-thread ()
  "Return the thread at point or of the thread buffer."
  (or (and (derived-mode-p 'gog-mail-search-mode)
           (tabulated-list-get-id)
           (gog-mail--find-thread (tabulated-list-get-id)))
      (get-text-property (point) 'gog-mail-thread)
      gog-mail--thread
      (user-error "No thread here")))

(defun gog-mail--update-thread (thread function &optional state)
  "Call FUNCTION with the labels of THREAD and store its value as the labels.
When STATE is non-nil, also set the state of THREAD to it.  Every
search buffer that lists the same thread is redrawn."
  (let ((labels (funcall function (gog-mail-thread-labels thread))))
    (dolist (buffer (buffer-list))
      (with-current-buffer buffer
        (when (derived-mode-p 'gog-mail-search-mode)
          (let ((found nil))
            (dolist (other gog-mail--threads)
              (when (and (equal (gog-mail-thread-account other)
                                (gog-mail-thread-account thread))
                         (equal (gog-mail-thread-id other)
                                (gog-mail-thread-id thread)))
                (setf (gog-mail-thread-labels other) labels)
                (when state (setf (gog-mail-thread-state other) state))
                (setq found t)))
            (when found
              (gog-mail--search-render))))))
    (setf (gog-mail-thread-labels thread) labels)
    (when state (setf (gog-mail-thread-state thread) state))
    (run-hook-with-args 'gog-mail-thread-change-functions thread)))

(defun gog-mail--modify-labels (thread add remove)
  "Add the labels ADD to THREAD and remove the labels REMOVE.
ADD and REMOVE are lists of label IDs or names.  Return a vow."
  (let* ((account (gog-mail-thread-account thread))
         (normalize (lambda (label)
                      (let ((id (gog-mail--normalize-label-id account label)))
                        (when (string-search "," id)
                          (user-error "Cannot resolve label ID for %s" label))
                        id)))
         (add-ids (mapcar normalize add))
         (remove-ids (mapcar normalize remove)))
    (vow-then (apply #'gog-run account
                     "gmail" "labels" "modify" (gog-mail-thread-id thread)
                     (append (mapcan (lambda (id) (list "--add" id)) add-ids)
                             (mapcan (lambda (id) (list "--remove" id)) remove-ids)))
              (lambda (_)
                (gog-mail--update-thread
                 thread
                 (lambda (labels)
                   (let ((current (mapcar (lambda (l)
                                            (gog-mail--normalize-label-id account l))
                                          labels)))
                     (seq-uniq (append (seq-difference current remove-ids #'equal)
                                       add-ids)
                               #'equal))))))))

(defun gog-mail-archive ()
  "Archive the thread at point by removing it from the inbox."
  (interactive nil gog-mail-search-mode gog-mail-show-mode)
  (let ((thread (gog-mail--current-thread)))
    (gog-mail--advance)
    (vow-catch
     (vow-then (gog-run (gog-mail-thread-account thread)
                        "gmail" "archive" "--thread" (gog-mail-thread-id thread))
               (lambda (_)
                 (gog-mail--update-thread
                  thread (lambda (labels) (remove "INBOX" labels)) 'archived)
                 (message "gog-mail: archived")))
     #'gog-report)))

(defun gog-mail-toggle-star ()
  "Star the thread at point, or remove its star."
  (interactive nil gog-mail-search-mode gog-mail-show-mode)
  (let ((thread (gog-mail--current-thread)))
    (vow-catch
     (if (gog-mail--starred-p thread)
         (gog-mail--modify-labels thread nil '("STARRED"))
       (gog-mail--modify-labels thread '("STARRED") nil))
     #'gog-report)))

(defun gog-mail--advance ()
  "Move to the next thread line in a list buffer, if there is one."
  (unless (derived-mode-p 'gog-mail-show-mode)
    (let ((origin (point)))
      (unless (and (zerop (forward-line 1))
                   (not (get-text-property (point) 'gog-mail-footer))
                   (gog-mail--line-thread))
        (goto-char origin)))))

(defun gog-mail-toggle-unread ()
  "Mark the thread at point as read, or as unread when it is read."
  (interactive nil gog-mail-search-mode gog-mail-show-mode)
  (let ((thread (gog-mail--current-thread)))
    (vow-catch
     (if (gog-mail--unread-p thread)
         (gog-mail--modify-labels thread nil '("UNREAD"))
       (gog-mail--modify-labels thread '("UNREAD") nil))
     #'gog-report)))

(defun gog-mail--ensure-labels (account)
  "Ensure label metadata and aliases are loaded for ACCOUNT."
  (unless (assoc account gog-mail--labels)
    (gog--wait-cancellable
     (lambda ()
       (vow-all (list (gog-load-aliases)
                      (gog-mail-load-labels account)))))))

(defun gog-mail--read-label (thread prompt candidates)
  "Read a label name of THREAD with PROMPT among the label IDs CANDIDATES."
  (unless candidates
    (user-error "No labels available"))
  (let* ((account (gog-mail-thread-account thread))
         (pairs (mapcar (lambda (id)
                          (let ((norm (gog-mail--normalize-label-id account id)))
                            (cons (gog-mail--label-name account norm) norm)))
                        candidates))
         (name (completing-read prompt (mapcar #'car pairs) nil t)))
    (when (string-empty-p name)
      (user-error "No label selected"))
    (or (cdr (assoc name pairs))
        (gog-mail--normalize-label-id account name))))

(defun gog-mail-add-label ()
  "Add a label to the thread at point."
  (interactive nil gog-mail-search-mode gog-mail-show-mode)
  (let* ((thread (gog-mail--current-thread))
         (account (gog-mail-thread-account thread)))
    (gog-mail--ensure-labels account)
    (let* ((labels (mapcar #'car (alist-get account gog-mail--labels nil nil #'equal)))
           (current (mapcar (lambda (l) (gog-mail--normalize-label-id account l))
                            (gog-mail-thread-labels thread)))
           (label (gog-mail--read-label
                   thread "Add label: "
                   (seq-difference labels current #'equal))))
      (vow-catch (gog-mail--modify-labels thread (list label) nil) #'gog-report))))

(defun gog-mail-remove-label ()
  "Remove a label from the thread at point."
  (interactive nil gog-mail-search-mode gog-mail-show-mode)
  (let* ((thread (gog-mail--current-thread))
         (account (gog-mail-thread-account thread)))
    (gog-mail--ensure-labels account)
    (let* ((current (mapcar (lambda (l) (gog-mail--normalize-label-id account l))
                            (gog-mail-thread-labels thread)))
           (label (gog-mail--read-label thread "Remove label: " current)))
      (vow-catch (gog-mail--modify-labels thread nil (list label)) #'gog-report))))

(defun gog-mail-trash ()
  "Move the thread at point to the trash."
  (interactive nil gog-mail-search-mode gog-mail-show-mode)
  (let ((thread (gog-mail--current-thread)))
    (when (y-or-n-p (format "Move \"%s\" to the trash? "
                            (rfc2047-decode-string (gog-mail-thread-subject thread))))
      (gog-mail--advance)
      (vow-catch
       (vow-then
        (vow-then (gog-run-read (gog-mail-thread-account thread)
                                "gmail" "thread" "get" (gog-mail-thread-id thread))
                  (lambda (json)
                    (let ((ids (delq nil
                                     (mapcar (lambda (message) (alist-get 'id message))
                                             (alist-get 'messages (alist-get 'thread json))))))
                      (unless ids
                        (signal 'gog-error
                                '("Thread has no messages to move to trash" nil empty-thread)))
                      (apply #'gog-run (gog-mail-thread-account thread)
                             "gmail" "trash" ids))))
        (lambda (_)
          (gog-mail--update-thread
           thread (lambda (labels) (cons "TRASH" (remove "INBOX" labels))) 'trashed)
          (message "gog-mail: moved to the trash")))
       #'gog-report))))

(defun gog-mail--thread-url (thread)
  "Return a vow for the Gmail URL of THREAD."
  (vow-then (gog-run-read (gog-mail-thread-account thread)
                          "gmail" "url" (gog-mail-thread-id thread))
            (lambda (json)
              (let ((url (alist-get 'url (car (alist-get 'urls json)))))
                (if (and (stringp url) (not (string-blank-p url)))
                    url
                  (signal 'gog-error '("The thread has no link" nil missing-link)))))))

(defun gog-mail-browse ()
  "Open the thread at point in Gmail in a web browser."
  (interactive nil gog-mail-search-mode gog-mail-show-mode)
  (let ((thread (gog-mail--current-thread)))
    (when-let* ((url (condition-case err
                         (gog--wait-cancellable
                          (lambda () (gog-mail--thread-url thread)))
                       (gog-error (gog-report err) nil))))
      (browse-url (gog--validate-url url)))))

(defun gog-mail-copy-link ()
  "Copy the Gmail URL of the thread at point to the kill ring."
  (interactive nil gog-mail-search-mode gog-mail-show-mode)
  (vow-catch (vow-then (gog-mail--thread-url (gog-mail--current-thread))
                       (lambda (url)
                         (kill-new url)
                         (message "gog-mail: copied thread link")))
             #'gog-report))

(defun gog-mail--line-key ()
  "Return the thread key of the line at point in a list buffer."
  (if (derived-mode-p 'gog-mail-search-mode)
      (tabulated-list-get-id)
    (when-let* ((thread (get-text-property (point) 'gog-mail-thread)))
      (gog-mail--thread-key thread))))

(defun gog-mail--line-thread ()
  "Return the thread of the line at point in a list buffer."
  (if (derived-mode-p 'gog-mail-search-mode)
      (and (tabulated-list-get-id) (gog-mail--find-thread (tabulated-list-get-id)))
    (get-text-property (point) 'gog-mail-thread)))

(provide 'gog-mail)
;; The files below require this one, so load them after `provide'.
(require 'gog-mail-search)
(require 'gog-mail-show)
(require 'gog-mail-draft)

;;; gog-mail.el ends here
