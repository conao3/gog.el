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

;; `gog-mail' searches the Gmail threads of every account and lists
;; them in one buffer, newest first.  RET opens a thread, whose
;; messages are rendered with the MIME code of Gnus.  The search and
;; thread buffers archive threads, toggle the unread state, add and
;; remove labels and move threads to the trash.

;;; Code:

(require 'gog)
(require 'tabulated-list)
(require 'mm-decode)
(require 'mail-parse)
(require 'mail-utils)
(require 'rfc2047)
(require 'shr)
(require 'hl-line)
(require 'message)

(declare-function bookmark-prop-get "bookmark" (bookmark prop))
(defvar mail-extr-ignore-realname-equals-mailbox-name)

(defcustom gog-mail-search-max 50
  "Number of threads that one search reads from each account."
  :type 'natnum
  :group 'gog)

(defcustom gog-mail-saved-searches
  '(("inbox" . "in:inbox")
    ("unread" . "is:unread in:inbox")
    ("starred" . "is:starred")
    ("sent" . "in:sent")
    ("drafts" . "in:drafts"))
  "Searches offered by `gog-mail', as (NAME . QUERY).
QUERY uses the Gmail search syntax."
  :type '(alist :key-type string :value-type string)
  :group 'gog)

(defcustom gog-mail-mark-read-on-open t
  "Non-nil means opening a thread marks it as read."
  :type 'boolean
  :group 'gog)

(defcustom gog-mail-prefer-html nil
  "Non-nil means show the HTML part of a message when it has both.
When nil, show the plain text part and fall back to HTML."
  :type 'boolean
  :group 'gog)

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

(defface gog-mail-header-name
  '((t :inherit message-header-name))
  "Face for header names in the thread buffer."
  :group 'gog)

(defface gog-mail-subject
  '((t :inherit message-header-subject))
  "Face for the subject of a message in the thread buffer."
  :group 'gog)

(defvar gog-mail--search-history nil
  "History of queries read by `gog-mail'.")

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


;;; Search buffer

(defvar-local gog-mail--query nil
  "The Gmail query of the search buffer.")

(defvar-local gog-mail--accounts nil
  "The accounts that the search buffer reads.")

(defvar-local gog-mail--threads nil
  "The `gog-mail-thread' values listed in the search buffer.")

(defvar-local gog-mail--tokens nil
  "Alist of (ACCOUNT . NEXT-PAGE-TOKEN) of the search buffer.")

(defvar-local gog-mail--errors nil
  "Alist of (ACCOUNT . MESSAGE) for accounts whose search failed.")

(defvar-local gog-mail--loading nil
  "Non-nil while the search buffer waits for gog.")

(defvar-local gog-mail--thread-table nil
  "Hash table mapping (ACCOUNT . ID) keys to `gog-mail-thread' objects.")

(defvar-keymap gog-mail-search-mode-map
  :doc "Keymap for `gog-mail-search-mode'."
  :parent tabulated-list-mode-map
  "RET" #'gog-mail-search-show-thread
  "SPC" #'gog-mail-search-show-thread
  "n" #'gog-mail-search-next-thread
  "p" #'gog-mail-search-previous-thread
  "a" #'gog-mail-archive
  "u" #'gog-mail-toggle-unread
  "*" #'gog-mail-toggle-star
  "+" #'gog-mail-add-label
  "-" #'gog-mail-remove-label
  "d" #'gog-mail-trash
  "o" #'gog-mail-browse
  "W" #'gog-mail-copy-link
  "r" #'gog-mail-reply
  "R" #'gog-mail-reply-all
  "f" #'gog-mail-forward
  "c" #'gog-mail-compose
  "s" #'gog-mail
  "g" #'revert-buffer
  ">" #'gog-mail-search-next-page
  "q" #'quit-window)

(define-derived-mode gog-mail-search-mode tabulated-list-mode "Gog-Mail"
  "Major mode for the list of Gmail threads that a search found.
Bold threads are unread, a star marks starred threads, and dimmed
threads were archived or moved to the trash after the search ran.

\\{gog-mail-search-mode-map}"
  (setq-local tabulated-list-format
              [("Date" 10 gog-mail--date-lessp)
               ("Account" 8 t)
               ("From" 22 t)
               ("" 1 nil)
               ("#" 2 nil :right-align t)
               ("Subject" 30 t)])
  (setq-local tabulated-list-padding 1)
  (setq-local tabulated-list-sort-key nil)
  (setq-local revert-buffer-function #'gog-mail--search-revert)
  (setq-local bookmark-make-record-function #'gog-mail--search-bookmark-record)
  (hl-line-mode 1)
  (tabulated-list-init-header))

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

(defun gog-mail--date-lessp (a b)
  "Return non-nil if the thread of entry A is older than that of entry B."
  (let ((time-a (or (get-text-property 0 'gog-mail-time (aref (cadr a) 0)) 0.0))
        (time-b (or (get-text-property 0 'gog-mail-time (aref (cadr b) 0)) 0.0)))
    (< time-a time-b)))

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

(defun gog-mail--entry (thread)
  "Return the `tabulated-list-entries' entry of THREAD."
  (let* ((face (gog-mail--thread-face thread))
         (count (gog-mail-thread-count thread))
         (stamp (float-time (or (gog-mail-thread-time thread) 0)))
         (date-str (gog-mail--format-date thread)))
    (list (gog-mail--thread-key thread)
          (vector (propertize (if (string-empty-p date-str) " " date-str)
                              'face (or face 'gog-mail-date)
                              'gog-mail-time stamp)
                  (propertize (gog-account-label (gog-mail-thread-account thread))
                              'face (if (memq face '(gog-mail-dimmed gog-mail-trashed))
                                        face
                                      'gog-mail-account))
                  (propertize (gog-mail--short-from (gog-mail-thread-from thread))
                              'face face)
                  (if (gog-mail--starred-p thread)
                      (propertize "*" 'face 'gog-mail-star)
                    "")
                  (if (> count 1) (propertize (number-to-string count) 'face face) "")
                  (gog-mail--subject-cell thread face)))))

(defun gog-mail--footer ()
  "Return the text after the last thread of the search buffer."
  (concat
   "\n"
   (propertize
    (cond
     (gog-mail--loading "Searching...")
     ((and (null gog-mail--threads) gog-mail--errors) "Search returned errors.")
     ((null gog-mail--threads) (format "No threads match %s." gog-mail--query))
     (gog-mail--tokens
      (substitute-command-keys
       "More threads are available: \\<gog-mail-search-mode-map>\\[gog-mail-search-next-page] reads the next page."))
     (t "End of search results."))
    'face 'gog-mail-footer)
   "  " (gog-help-hint 'gog-mail-search-mode-map)
   "\n"
   (mapconcat (lambda (err)
                (propertize (format "%s: %s\n" (gog-account-label (car err)) (cdr err))
                            'face 'error))
              gog-mail--errors "")))

(defun gog-mail--search-render ()
  "Show the threads of the search buffer."
  (let ((table (make-hash-table :test #'equal :size (max 16 (length gog-mail--threads)))))
    (dolist (thread gog-mail--threads)
      (puthash (gog-mail--thread-key thread) thread table))
    (setq gog-mail--thread-table table))
  (setq tabulated-list-entries (mapcar #'gog-mail--entry gog-mail--threads))
  (tabulated-list-print t)
  (let ((inhibit-read-only t))
    (save-excursion
      (goto-char (point-max))
      (insert (propertize (gog-mail--footer) 'gog-mail-footer t)))))

(defun gog-mail-search-next-thread ()
  "Move to the next thread line in the search buffer."
  (interactive nil gog-mail-search-mode)
  (let ((pos (save-excursion
               (and (zerop (forward-line 1))
                    (not (get-text-property (point) 'gog-mail-footer))
                    (tabulated-list-get-id)
                    (point)))))
    (if pos
        (goto-char pos)
      (message "gog-mail: last thread"))))

(defun gog-mail-search-previous-thread ()
  "Move to the previous thread line in the search buffer."
  (interactive nil gog-mail-search-mode)
  (let ((pos (save-excursion
               (if (and (not (get-text-property (point) 'gog-mail-footer))
                        (tabulated-list-get-id))
                   (and (zerop (forward-line -1))
                        (not (get-text-property (point) 'gog-mail-footer))
                        (tabulated-list-get-id)
                        (point))
                 (while (and (zerop (forward-line -1))
                             (or (get-text-property (point) 'gog-mail-footer)
                                 (null (tabulated-list-get-id)))))
                 (and (not (get-text-property (point) 'gog-mail-footer))
                      (tabulated-list-get-id)
                      (point))))))
    (if pos
        (goto-char pos)
      (message "gog-mail: first thread"))))

(defun gog-mail--load-labels-for (accounts)
  "Return a vow that reads the labels of every account in ACCOUNTS."
  (vow-all (mapcar #'gog-mail-load-labels accounts)))

(vow-defun gog-mail--search (buffer &optional append)
  "Run the search of BUFFER and show the threads.
When APPEND is non-nil, read the next page and add its threads."
  (with-current-buffer buffer
    (let* ((load gog--load)
           (query gog-mail--query)
           (tokens gog-mail--tokens)
           (accounts (if append (mapcar #'car tokens) gog-mail--accounts)))
      (setq gog-mail--loading t)
      (setq mode-line-process ":searching")
      (gog-mail--search-render)
      (vow-await (let ((gog--process-load load))
                   (vow-all (list (gog-load-aliases)
                                  (gog-mail--load-labels-for accounts)))))
      (when (gog--current-load-p buffer load)
        (let ((results
               (vow-await
                (let ((gog--process-load load))
                  (vow-all
                   (mapcar
                    (lambda (account)
                      (vow-then
                       (apply #'gog-run-all (list account)
                              "gmail" "search"
                              "--max" (number-to-string gog-mail-search-max)
                              (append (and append
                                           (list "--page" (cdr (assoc account tokens))))
                                      (list "--" query)))
                       #'car))
                    accounts))))))
          (when (gog--current-load-p buffer load)
            (with-current-buffer buffer
              (pcase-let ((`(,threads ,errors ,next) (gog-mail--merge results)))
                (setq gog-mail--threads
                      (if append
                          (seq-uniq (append gog-mail--threads threads)
                                    (lambda (a b)
                                      (equal (gog-mail--thread-key a)
                                             (gog-mail--thread-key b))))
                        threads))
                (setq gog-mail--errors
                      (append (and append
                                   (seq-remove (lambda (entry) (member (car entry) accounts))
                                               gog-mail--errors))
                              errors))
                (setq gog-mail--tokens
                      (append next
                              (and append
                                   (seq-filter (lambda (entry) (assoc (car entry) errors))
                                               tokens)))))
              (setq gog-mail--loading nil)
              (setq mode-line-process
                    (if (and (null gog-mail--threads) gog-mail--errors)
                        ":error"
                      (format ":%d%s" (length gog-mail--threads)
                              (if gog-mail--tokens "+" ""))))
              (gog-mail--search-render))))))))

(defun gog-mail--search-load (append)
  "Load search results, adding the next page when APPEND is non-nil."
  (let ((buffer (current-buffer))
        (load (gog--begin-load)))
    (vow-catch (gog-mail--search buffer append)
               (lambda (reason)
                 (when (gog--current-load-p buffer load)
                   (with-current-buffer buffer
                     (setq gog-mail--loading nil)
                     (setq mode-line-process ":error")
                     (gog-mail--search-render))
                   (gog-report reason))))))

(defun gog-mail--search-revert (&rest _)
  "Run the search of the current buffer again."
  (when current-prefix-arg
    (gog-clear-caches (and (local-variable-p 'gog-mail--accounts)
                           gog-mail--accounts)))
  (if (local-variable-p 'gog-mail--accounts)
      (gog-mail--search-load nil)
    (setq gog-mail--loading t)
    (setq gog-mail--errors nil)
    (setq mode-line-process ":searching")
    (gog-mail--search-render)
    (gog--load-accounts
     (current-buffer)
     (lambda (accounts)
       (setq gog-mail--accounts accounts)
       (gog-mail--search-load nil))
     (lambda (reason)
       (setq gog-mail--loading nil)
       (setq gog-mail--errors (list (cons "gog" (gog-error-message reason))))
       (setq mode-line-process ":error")
       (gog-mail--search-render)))))

(defun gog-mail--read-query ()
  "Read a Gmail query, offering `gog-mail-saved-searches'."
  (let ((minibuffer-local-completion-map (copy-keymap minibuffer-local-completion-map)))
    (keymap-set minibuffer-local-completion-map "SPC" #'self-insert-command)
    (let ((choice (completing-read "Gmail search: "
                                   (mapcar #'car gog-mail-saved-searches)
                                   nil nil nil 'gog-mail--search-history)))
      (or (cdr (assoc choice gog-mail-saved-searches)) choice))))

;;;###autoload
(defun gog-mail (query)
  "Search the Gmail threads of every account for QUERY and list them.
QUERY uses the Gmail search syntax, such as \"in:inbox\" or
\"from:friend@example.com newer_than:7d\"."
  (interactive (list (gog-mail--read-query)))
  (let ((buffer (get-buffer-create (format "*gog-mail: %s*" query))))
    (with-current-buffer buffer
      (unless (derived-mode-p 'gog-mail-search-mode)
        (gog-mail-search-mode))
      (setq gog-mail--query query))
    (pop-to-buffer-same-window buffer)
    (with-current-buffer buffer
      (kill-local-variable 'gog-mail--accounts)
      (gog-mail--search-revert))
    buffer))

(defun gog-mail-search-next-page ()
  "Read the next page of the search and add it to the list."
  (interactive nil gog-mail-search-mode)
  (cond
   (gog-mail--loading (message "gog-mail: search already in progress"))
   (gog-mail--tokens (gog-mail--search-load t))
   (t (message "gog-mail: no more threads"))))

(defun gog-mail--search-bookmark-record ()
  "Return a bookmark record that reruns the search of the current buffer."
  `(,(format "gog-mail: %s" gog-mail--query)
    (query . ,gog-mail--query)
    (handler . gog-mail-bookmark-jump)))

;;;###autoload
(defun gog-mail-bookmark-jump (bookmark)
  "Rerun the search of BOOKMARK."
  (set-buffer (save-window-excursion
                (gog-mail (bookmark-prop-get bookmark 'query)))))

(put 'gog-mail-bookmark-jump 'bookmark-handler-type "Gog-Mail")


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


;;; Thread buffer

(defcustom gog-mail-cited-lines-shown 3
  "Number of lines of a long quote that stay visible when it is folded."
  :type 'natnum
  :group 'gog)

(defcustom gog-mail-cited-lines-max 8
  "Maximum number of lines in a quote before it is folded."
  :type 'natnum
  :group 'gog)

(defface gog-mail-message-heading
  '((t :inherit header-line :extend t))
  "Face for the heading line of each message in the thread buffer."
  :group 'gog)

(defface gog-mail-snippet
  '((t :inherit shadow))
  "Face for the snippet of a folded message."
  :group 'gog)

(defface gog-mail-button
  '((t :inherit link))
  "Face for attachment and quote buttons in the thread buffer."
  :group 'gog)

(cl-defstruct (gog-mail-message (:constructor gog-mail-message-create)
                                (:copier nil))
  "A message displayed in a `gog-mail-show-mode' buffer."
  id headers handle start labels snippet attachments error)

(defvar-local gog-mail--messages nil
  "List of `gog-mail-message' values in the thread buffer.")

(defvar-local gog-mail--parent nil
  "The search buffer that the thread buffer was opened from, or nil.")

(defvar-local gog-mail--load-images nil
  "Non-nil means the thread buffer loads remote images in HTML parts.")

(defvar-local gog-mail--html nil
  "Non-nil means the thread buffer prefers HTML parts.
The initial value comes from `gog-mail-prefer-html'.")

(defvar-keymap gog-mail-show-mode-map
  :doc "Keymap for `gog-mail-show-mode'."
  :parent special-mode-map
  "n" #'gog-mail-show-next-message
  "p" #'gog-mail-show-previous-message
  "SPC" #'gog-mail-show-scroll-or-next
  "DEL" #'gog-mail-show-scroll-back
  "S-SPC" #'gog-mail-show-scroll-back
  "TAB" #'gog-mail-show-toggle-message
  "<backtab>" #'gog-mail-show-previous-button
  "M-n" #'gog-mail-show-next-thread
  "M-p" #'gog-mail-show-previous-thread
  "a" #'gog-mail-archive
  "u" #'gog-mail-toggle-unread
  "*" #'gog-mail-toggle-star
  "+" #'gog-mail-add-label
  "-" #'gog-mail-remove-label
  "d" #'gog-mail-trash
  "o" #'gog-mail-browse
  "W" #'gog-mail-copy-link
  "w" #'gog-mail-show-save-part
  "i" #'gog-mail-show-load-images
  "H" #'gog-mail-show-toggle-html
  "r" #'gog-mail-reply
  "R" #'gog-mail-reply-all
  "f" #'gog-mail-forward
  "c" #'gog-mail-compose
  "g" #'revert-buffer
  "q" #'gog-mail-show-quit)

(defun gog-mail--show-thread-changed (thread)
  "Sync THREAD labels and redraw matching `gog-mail-show-mode' buffers."
  (let ((key (gog-mail--thread-key thread))
        (labels (gog-mail-thread-labels thread))
        (state (gog-mail-thread-state thread)))
    (dolist (buffer (buffer-list))
      (with-current-buffer buffer
        (when (and (derived-mode-p 'gog-mail-show-mode)
                   gog-mail--thread
                   (equal (gog-mail--thread-key gog-mail--thread) key))
          (setf (gog-mail-thread-labels gog-mail--thread) labels)
          (when state (setf (gog-mail-thread-state gog-mail--thread) state))
          (when gog-mail--messages
            (let ((unread (member "UNREAD" labels))
                  (line (line-number-at-pos))
                  (col (current-column)))
              (unless unread
                (dolist (msg gog-mail--messages)
                  (setf (gog-mail-message-labels msg)
                        (remove "UNREAD" (gog-mail-message-labels msg)))))
              (when (and unread
                         (not (seq-some (lambda (msg)
                                          (member "UNREAD" (gog-mail-message-labels msg)))
                                        gog-mail--messages)))
                (push "UNREAD" (gog-mail-message-labels (car (last gog-mail--messages)))))
              (gog-mail--show-render)
              (goto-char (point-min))
              (forward-line (1- line))
              (move-to-column col))))))))

(define-derived-mode gog-mail-show-mode special-mode "Gog-Thread"
  "Major mode for the messages of one Gmail thread.
Read messages are folded to a heading and a snippet; the last message
and unread messages are open.  Remote images in HTML parts are not
loaded until \\<gog-mail-show-mode-map>\\[gog-mail-show-load-images] is pressed.

\\{gog-mail-show-mode-map}"
  (setq-local revert-buffer-function #'gog-mail--show-revert)
  (setq-local buffer-invisibility-spec nil)
  (setq-local truncate-lines nil)
  (setq-local gog-mail--html gog-mail-prefer-html)
  (setq-local imenu-create-index-function #'gog-mail--imenu-index)
  (setq-local bookmark-make-record-function #'gog-mail--show-bookmark-record)
  (visual-line-mode 1)
  (add-hook 'gog-mail-thread-change-functions #'gog-mail--show-thread-changed)
  (add-hook 'kill-buffer-hook #'gog-mail--destroy-handles nil t)
  (add-hook 'change-major-mode-hook #'gog-mail--destroy-handles nil t))

(defun gog-mail--destroy-handles ()
  "Free the MIME handles of the thread buffer."
  (dolist (message gog-mail--messages)
    (when-let* ((handle (gog-mail-message-handle message)))
      (ignore-errors (mm-destroy-parts handle)))))

(defun gog-mail-dissect (raw)
  "Return the MIME handle of the RFC 822 message RAW.
RAW is a unibyte string, possibly with CRLF line ends."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert raw)
    (goto-char (point-min))
    (while (search-forward "\r\n" nil t)
      (replace-match "\n" t t))
    (mm-dissect-buffer t)))

(defun gog-mail-part-text (handle)
  "Return the text of the leaf MIME HANDLE, decoded to a string."
  (let* ((charset (mail-content-type-get (mm-handle-type handle) 'charset))
         (coding (or (and charset (mm-charset-to-coding-system charset nil t))
                     'utf-8)))
    (string-replace "\r\n" "\n"
                    (decode-coding-string (mm-get-part handle) coding))))

(defun gog-mail--leaves (handle)
  "Return the leaf MIME handles of HANDLE in order."
  (if (stringp (car handle))
      (mapcan #'gog-mail--leaves (cdr handle))
    (list handle)))

(defun gog-mail--html-available-p ()
  "Return non-nil if Emacs can parse HTML with libxml2."
  (and (fboundp 'libxml-available-p) (libxml-available-p)))

(defun gog-mail--part-has-type-p (part media-type)
  "Return non-nil if MIME PART or a body child of it has MEDIA-TYPE."
  (if (stringp (car part))
      (seq-some (lambda (child) (gog-mail--part-has-type-p child media-type))
                (cdr part))
    (and (not (gog-mail--attachment-p part))
         (equal (mm-handle-media-type part) media-type))))

(defun gog-mail--alternative-choice (handle)
  "Return the part of the multipart/alternative HANDLE to show."
  (let* ((parts (cdr handle))
         (html (and (gog-mail--html-available-p)
                    (if (local-variable-p 'gog-mail--html)
                        gog-mail--html
                      gog-mail-prefer-html)))
         (want (if html "text/html" "text/plain"))
         (other (if html "text/plain" "text/html")))
    (or (seq-find (lambda (part) (gog-mail--part-has-type-p part want)) parts)
        (seq-find (lambda (part) (gog-mail--part-has-type-p part other)) parts)
        (car (last parts)))))

(defun gog-mail--attachment-p (part)
  "Return non-nil if the leaf MIME PART is an attachment."
  (or (equal (car (mm-handle-disposition part)) "attachment")
      (mail-content-type-get (mm-handle-disposition part) 'filename)
      (mail-content-type-get (mm-handle-type part) 'name)
      (not (string-prefix-p "text/" (mm-handle-media-type part)))))

(defun gog-mail-body-parts (handle)
  "Return the leaf parts of HANDLE that form the body, in order.
Of a multipart/alternative, only the preferred part is returned.
Attachments are left out."
  (cond
   ((not (stringp (car handle)))
    (unless (gog-mail--attachment-p handle) (list handle)))
   ((string-prefix-p "multipart/alternative" (car handle))
    (gog-mail-body-parts (gog-mail--alternative-choice handle)))
   (t (mapcan #'gog-mail-body-parts (cdr handle)))))

(defun gog-mail-attachments (handle)
  "Return the leaf parts of HANDLE that are attachments."
  (seq-filter #'gog-mail--attachment-p (gog-mail--leaves handle)))

(defun gog-mail--part-filename (part)
  "Return the file name of the MIME PART, or a name made from its type."
  (or (mail-content-type-get (mm-handle-disposition part) 'filename)
      (mail-content-type-get (mm-handle-type part) 'name)
      (replace-regexp-in-string "/" "." (mm-handle-media-type part))))

(defvar-local gog-mail--fold-count 0
  "Counter that makes the invisibility symbols of quotes unique.")

(defun gog-mail--add-invisible (start end spec)
  "Add SPEC to the `invisible' property of the text from START to END.
Text that already has an `invisible' property keeps it, so the text
is hidden when any of its symbols is in `buffer-invisibility-spec'."
  (let ((pos start))
    (while (< pos end)
      (let ((next (next-single-property-change pos 'invisible nil end))
            (old (get-text-property pos 'invisible)))
        (put-text-property pos next 'invisible
                           (cons spec (if (listp old) old (list old))))
        (setq pos next)))))

(defun gog-mail--quote-depth (line)
  "Return the quote depth of LINE, the number of leading \">\"."
  (if (string-match "\\`\\(?:[ \t]*>\\)+" line)
      (cl-count ?> (match-string 0 line))
    0))

(defun gog-mail--toggle-quote (button)
  "Show or hide the folded quote of BUTTON."
  (let ((spec (button-get button 'gog-mail-spec)))
    (if (memq spec buffer-invisibility-spec)
        (progn (remove-from-invisibility-spec spec)
               (button-put button 'display "[hide quote]"))
      (add-to-invisibility-spec spec)
      (button-put button 'display (button-get button 'gog-mail-label)))
    (force-window-update (current-buffer))))

(defun gog-mail--wash-quotes (start end)
  "Give quote faces to the lines between START and END and fold long quotes."
  (let ((end-marker (copy-marker end)))
    (unwind-protect
        (save-excursion
          (goto-char start)
          (let ((block-start nil) (block-lines 0))
            (cl-flet ((finish ()
                        (let ((hidden (- block-lines gog-mail-cited-lines-shown)))
                          (when (and block-start
                                     (> block-lines gog-mail-cited-lines-max)
                                     (> hidden 0))
                            (save-excursion
                              (goto-char block-start)
                              (forward-line gog-mail-cited-lines-shown)
                              (let* ((hidden-start (point))
                                     (hidden-end (progn (forward-line hidden)
                                                        (min (point) end-marker (point-max))))
                                     (spec (intern (format "gog-mail-quote-%d"
                                                           (cl-incf gog-mail--fold-count))))
                                     (label (format "[%d more quoted lines]" hidden)))
                                (gog-mail--add-invisible hidden-start hidden-end spec)
                                (add-to-invisibility-spec spec)
                                (goto-char hidden-start)
                                (insert-text-button " " 'display label
                                                    'gog-mail-label label
                                                    'gog-mail-spec spec
                                                    'face 'gog-mail-button
                                                    'follow-link t
                                                    'action #'gog-mail--toggle-quote
                                                    'help-echo "Show or hide the quote")
                                (insert "\n")))))
                        (setq block-start nil block-lines 0)))
              (while (< (point) (min end-marker (point-max)))
                (let* ((line (buffer-substring-no-properties
                              (line-beginning-position) (line-end-position)))
                       (depth (gog-mail--quote-depth line)))
                  (if (> depth 0)
                      (progn
                        (add-face-text-property
                         (line-beginning-position) (line-end-position)
                         (intern (format "message-cited-text-%d"
                                         (1+ (mod (1- depth) 4)))))
                        (unless block-start (setq block-start (line-beginning-position)))
                        (cl-incf block-lines))
                    (finish)))
                (unless (zerop (forward-line 1))
                  (goto-char (min end-marker (point-max)))))
              (finish))))
      (set-marker end-marker nil))))

(defun gog-mail--insert-part (part)
  "Insert the body PART at point."
  (let ((type (mm-handle-media-type part)))
    (cond
     ((equal type "text/html")
      (if (not (gog-mail--html-available-p))
          (insert (propertize "[HTML part is not shown: Emacs was built without libxml2]\n"
                              'face 'gog-mail-footer))
        (let ((start (point))
              (shr-blocked-images (if gog-mail--load-images nil "."))
              (untrusted-content t))
          (insert (gog-mail-part-text part))
          (save-restriction
            (narrow-to-region start (point))
            (let ((dom (libxml-parse-html-region (point-min) (point-max))))
              (delete-region (point-min) (point-max))
              (shr-insert-document dom))))))
     ((string-prefix-p "text/" type)
      (let ((start (point)))
        (insert (string-trim-right (gog-mail-part-text part)) "\n")
        (gog-mail--wash-quotes start (point))))
     (t nil))))

(defun gog-mail--header (headers name)
  "Return the decoded value of the header NAME in HEADERS, or nil."
  (when-let* ((header (seq-find (lambda (header)
                                  (when-let* ((key (alist-get 'name header))
                                              ((stringp key)))
                                    (string-equal-ignore-case key name)))
                                headers)))
    (when-let* ((value (alist-get 'value header))
                ((stringp value)))
      (gog--one-line (rfc2047-decode-string value)))))

(defun gog-mail--fold-symbol (index)
  "Return the invisibility symbol of the body of the message at INDEX."
  (intern (format "gog-mail-message-%d" index)))

(defun gog-mail--snippet-symbol (index)
  "Return the invisibility symbol of the snippet of the message at INDEX."
  (intern (format "gog-mail-snippet-%d" index)))

(defun gog-mail--message-time (headers)
  "Return the Lisp time of the Date header in HEADERS, or nil."
  (when-let* ((date (gog-mail--header headers "Date")))
    (ignore-errors (date-to-time date))))

(defun gog-mail--attachment-entries (handle)
  "Return pre-sized attachment pairs (PART . SIZE) for MIME HANDLE."
  (mapcar (lambda (part) (cons part (length (mm-get-part part))))
          (gog-mail-attachments handle)))

(defun gog-mail--insert-attachment (part &optional size)
  "Insert a button that saves the attachment PART with optional byte SIZE."
  (let ((bytes (or size (length (mm-get-part part)))))
    (insert-text-button (format "[%s  %s, %s]"
                                (gog--one-line (gog-mail--part-filename part))
                                (mm-handle-media-type part)
                                (file-size-human-readable bytes nil " " "B"))
                        'face 'gog-mail-button
                        'follow-link t
                        'gog-mail-part part
                        'action (lambda (button)
                                  (mm-save-part (button-get button 'gog-mail-part)))
                        'help-echo "Save the attachment")
    (insert "\n")))

(defun gog-mail--insert-message (index msg collapsed)
  "Insert `gog-mail-message' MSG at INDEX, folded when COLLAPSED is non-nil.
Return the start position of the message."
  (let* ((start (point))
         (id (gog-mail-message-id msg))
         (headers (gog-mail-message-headers msg))
         (labels (gog-mail-message-labels msg))
         (handle (gog-mail-message-handle msg))
         (snippet (gog-mail-message-snippet msg))
         (attachments (gog-mail-message-attachments msg))
         (err-text (gog-mail-message-error msg))
         (body-spec (gog-mail--fold-symbol index))
         (snippet-spec (gog-mail--snippet-symbol index))
         (time (gog-mail--message-time headers))
         (date (if time (gog-mail-format-time time t) (or (gog-mail--header headers "Date") "")))
         (unread (member "UNREAD" labels)))
    (insert (propertize (concat " "
                                (gog-mail--short-from (or (gog-mail--header headers "From") ""))
                                (if unread "  (unread)" ""))
                        'face (if unread
                                  '(bold gog-mail-message-heading)
                                'gog-mail-message-heading))
            (propertize " " 'display `(space :align-to (- right ,(+ 2 (string-width date))))
                        'face 'gog-mail-message-heading)
            (propertize (concat date " ") 'face 'gog-mail-message-heading
                        'help-echo (and time (format-time-string "%Y-%m-%d %a %H:%M:%S" time)))
            (propertize "\n" 'face 'gog-mail-message-heading))
    (let ((snippet-start (point))
          (snippet (string-trim (or snippet ""))))
      (unless (string-empty-p snippet)
        (insert (propertize (concat " " snippet "\n") 'face 'gog-mail-snippet))
        (gog-mail--add-invisible snippet-start (point) snippet-spec)))
    (let ((body-start (point)))
      (dolist (name '("From" "To" "Cc" "Date"))
        (when-let* ((value (gog-mail--header headers name)))
          (insert (propertize (concat name ": ") 'face 'gog-mail-header-name)
                  value "\n")))
      (insert "\n")
      (cond
       (err-text
        (insert (propertize (format "[Could not load message body: %s]\n" err-text)
                            'face 'error)))
       (handle
        (dolist (part (gog-mail-body-parts handle))
          (gog-mail--insert-part part))
        (when attachments
          (insert "\n")
          (pcase-dolist (`(,part . ,size) attachments)
            (gog-mail--insert-attachment part size)))))
      (insert "\n")
      (gog-mail--add-invisible body-start (point) body-spec))
    (add-to-invisibility-spec (if collapsed body-spec snippet-spec))
    (put-text-property start (point) 'gog-mail-message id)
    start))

(defun gog-mail--raw (account id)
  "Return a vow for the RFC 822 text of the message ID of ACCOUNT."
  (vow-then (gog-run account "gmail" "raw" id "--format" "raw")
            (lambda (json)
              (let ((raw (alist-get 'raw json)))
                (unless (and (stringp raw) (not (string-empty-p raw)))
                  (signal 'gog-error
                          (list (format "Message %s has no raw content" id)
                                nil 'missing-raw)))
                (condition-case nil
                    (base64-decode-string raw t)
                  (error
                   (signal 'gog-error
                           (list (format "Message %s has invalid base64 content" id)
                                 nil 'invalid-raw))))))))

(defun gog-mail--show-render ()
  "Draw the messages of the thread buffer from `gog-mail--messages'."
  (let* ((inhibit-read-only t)
         (thread gog-mail--thread)
         (last (1- (length gog-mail--messages)))
         (open (let (result)
                 (dolist (spec buffer-invisibility-spec result)
                   (when (and (symbolp spec)
                              (string-prefix-p "gog-mail-snippet-" (symbol-name spec)))
                     (push (string-to-number (substring (symbol-name spec) 17)) result)))))
         (first-render (null (get-text-property (point-min) 'gog-mail-rendered)))
         (index 0)
         (point-index (gog-mail--message-index-at (point)))
         first-open)
    (erase-buffer)
    (setq buffer-invisibility-spec nil)
    (setq gog-mail--fold-count 0)
    (setq header-line-format
          (list " "
                (propertize (string-replace
                             "%" "%%" (rfc2047-decode-string (gog-mail-thread-subject thread)))
                            'face 'gog-mail-subject)
                "  "
                (propertize (gog-account-label (gog-mail-thread-account thread))
                            'face 'gog-mail-account)
                (propertize (format "  %d message%s" (length gog-mail--messages)
                                    (if (= (length gog-mail--messages) 1) "" "s"))
                            'face 'shadow)
                "   "
                (gog-help-hint 'gog-mail-show-mode-map)))
    (setq gog-mail--messages
          (mapcar
           (lambda (msg)
             (let* ((labels (gog-mail-message-labels msg))
                    (collapsed (if first-render
                                   (not (or (= index last)
                                            (member "UNREAD" labels)
                                            (gog-mail-message-error msg)))
                                 (not (memq index open))))
                    (start (gog-mail--insert-message index msg collapsed)))
               (setf (gog-mail-message-start msg) start)
               (unless (or collapsed first-open)
                 (setq first-open start))
               (cl-incf index)
               msg))
           gog-mail--messages))
    (put-text-property (point-min) (min (1+ (point-min)) (point-max)) 'gog-mail-rendered t)
    (goto-char (or (and point-index
                        (gog-mail-message-start (nth point-index gog-mail--messages)))
                   first-open
                   (point-min)))))

(vow-defun gog-mail--show (buffer)
  "Read the thread of BUFFER and show its messages."
  (let* ((load (buffer-local-value 'gog--load buffer))
         (thread (buffer-local-value 'gog-mail--thread buffer))
         (account (gog-mail-thread-account thread))
         (fetched (vow-await
                   (let ((gog--process-load load))
                     (vow-all (list (gog-load-aliases)
                                    (gog-mail-load-labels account)
                                    (gog-run-read account "gmail" "thread" "get"
                                                  (gog-mail-thread-id thread)))))))
         (json (nth 2 fetched))
         (messages (alist-get 'messages (alist-get 'thread json))))
    (when (gog--current-load-p buffer load)
      (let ((outcomes
             (vow-await
              (let ((gog--process-load load))
                (vow-all
                 (mapcar (lambda (message)
                           (vow-then (gog-mail--raw account (alist-get 'id message))
                                     (lambda (raw) (cons 'ok raw))
                                     (lambda (reason)
                                       (if (eq (car-safe reason) 'vow-buffer-killed)
                                           (vow-rejected reason)
                                         (cons 'error reason)))))
                         messages))))))
        (when (gog--current-load-p buffer load)
          (let (failures)
            (with-current-buffer buffer
              (gog-mail--destroy-handles)
              (setq gog-mail--messages
                    (cl-mapcar
                     (lambda (message outcome)
                       (let ((handle (and (eq (car outcome) 'ok)
                                          (gog-mail-dissect (cdr outcome))))
                             (err (and (eq (car outcome) 'error) (cdr outcome))))
                         (when err (push err failures))
                         (gog-mail-message-create
                          :id (alist-get 'id message)
                          :headers (alist-get 'headers (alist-get 'payload message))
                          :handle handle
                          :start nil
                          :labels (alist-get 'labelIds message)
                          :snippet (alist-get 'snippet message)
                          :attachments (and handle (gog-mail--attachment-entries handle))
                          :error (and err (gog-error-message err)))))
                     messages outcomes))
              (let ((inhibit-read-only t))
                (remove-text-properties (point-min) (point-max) '(gog-mail-rendered nil)))
              (gog-mail--show-render)
              (setq mode-line-process nil))
            (dolist (err (nreverse failures))
              (gog-report err)))
          (when (and gog-mail-mark-read-on-open
                     (or (gog-mail--unread-p thread)
                         (seq-some (lambda (message)
                                     (member "UNREAD" (alist-get 'labelIds message)))
                                   messages)))
            (vow-await
             (vow-catch (gog-mail--modify-labels thread nil '("UNREAD"))
                        #'gog-report))))))
    buffer))

(defun gog-mail--show-revert (&rest _)
  "Read the thread of the current buffer again."
  (when current-prefix-arg
    (gog-clear-caches (and gog-mail--thread
                           (list (gog-mail-thread-account gog-mail--thread)))))
  (setq mode-line-process ":loading")
  (let ((buffer (current-buffer))
        (load (gog--begin-load)))
    (vow-catch (gog-mail--show buffer)
               (lambda (reason)
                 (when (gog--current-load-p buffer load)
                   (with-current-buffer buffer
                     (setq mode-line-process ":error")
                     (unless gog-mail--messages
                       (let ((inhibit-read-only t))
                         (erase-buffer)
                         (insert (propertize (gog-error-message reason) 'face 'error) "\n"))))
                   (gog-report reason))))))

(defun gog-mail-show-thread (thread &optional parent)
  "Show the messages of THREAD, a `gog-mail-thread'.
PARENT is the list buffer it was opened from."
  (let* ((key (gog-mail--thread-key thread))
         (buffer
          (or (seq-find (lambda (candidate)
                          (when-let* ((shown (buffer-local-value 'gog-mail--thread candidate)))
                            (equal (gog-mail--thread-key shown) key)))
                        (buffer-list))
              (generate-new-buffer
               (format "*gog-thread: %s*"
                       (truncate-string-to-width
                        (rfc2047-decode-string (gog-mail-thread-subject thread)) 40 nil nil t))))))
    (with-current-buffer buffer
      (unless (derived-mode-p 'gog-mail-show-mode)
        (gog-mail-show-mode))
      (setq gog-mail--thread thread)
      (setq gog-mail--parent parent)
      (gog-mail--destroy-handles)
      (let ((inhibit-read-only t))
        (erase-buffer)
        (setq gog-mail--messages nil)
        (insert (propertize "Loading..." 'face 'gog-mail-footer) "\n")))
    (pop-to-buffer-same-window buffer)
    (with-current-buffer buffer
      (gog-mail--show-revert))
    buffer))

(defun gog-mail-search-show-thread ()
  "Show the messages of the thread at point."
  (interactive nil gog-mail-search-mode)
  (gog-mail-show-thread (gog-mail--current-thread) (current-buffer)))

(defun gog-mail--message-starts ()
  "Return the start positions of the messages in the thread buffer."
  (mapcar #'gog-mail-message-start gog-mail--messages))

(defun gog-mail--message-index-at (pos)
  "Return the index of the message that contains POS."
  (let ((index nil))
    (cl-loop for start in (gog-mail--message-starts)
             for i from 0
             when (and start (>= pos start)) do (setq index i))
    index))

(defun gog-mail--message-open-p (index)
  "Return non-nil if the message at INDEX is unfolded."
  (not (memq (gog-mail--fold-symbol index) buffer-invisibility-spec)))

(defun gog-mail--set-message-open (index open)
  "Unfold the message at INDEX when OPEN is non-nil, fold it otherwise."
  (let ((body (gog-mail--fold-symbol index))
        (snippet (gog-mail--snippet-symbol index)))
    (if open
        (progn (remove-from-invisibility-spec body)
               (add-to-invisibility-spec snippet))
      (remove-from-invisibility-spec snippet)
      (add-to-invisibility-spec body))
    (force-window-update (current-buffer))))

(defun gog-mail-show-next-message ()
  "Move to the next message of the thread."
  (interactive nil gog-mail-show-mode)
  (if-let* ((next (seq-find (lambda (start) (> start (point)))
                            (gog-mail--message-starts))))
      (progn (goto-char next)
             (recenter 0))
    (message "gog-mail: last message")))

(defun gog-mail-show-previous-message ()
  "Move to the previous message of the thread."
  (interactive nil gog-mail-show-mode)
  (if-let* ((previous (seq-find (lambda (start) (< start (point)))
                                (reverse (gog-mail--message-starts)))))
      (progn (goto-char previous)
             (recenter 0))
    (message "gog-mail: first message")))

(defun gog-mail-show-toggle-message ()
  "Fold or unfold the message at point, or press the button at point."
  (interactive nil gog-mail-show-mode)
  (if-let* ((button (button-at (point))))
      (button-activate button)
    (when-let* ((index (gog-mail--message-index-at (point))))
      (gog-mail--set-message-open index (not (gog-mail--message-open-p index)))
      (goto-char (nth index (gog-mail--message-starts))))))

(defun gog-mail-show-previous-button ()
  "Move to the previous button."
  (interactive nil gog-mail-show-mode)
  (backward-button 1 t))

(defun gog-mail-show-scroll-or-next ()
  "Scroll the thread; at its end, open the next message or thread."
  (interactive nil gog-mail-show-mode)
  (cond
   ((not (pos-visible-in-window-p (point-max)))
    (scroll-up-command))
   ((when-let* ((next (seq-position (gog-mail--message-starts) nil
                                    (lambda (start _) (> start (point))))))
      (gog-mail--set-message-open next t)
      (goto-char (nth next (gog-mail--message-starts)))
      (recenter 0)
      t))
   ((buffer-live-p gog-mail--parent)
    (gog-mail-show-next-thread))
   (t (message "gog-mail: end of the thread"))))

(defun gog-mail-show-scroll-back ()
  "Scroll the thread back."
  (interactive nil gog-mail-show-mode)
  (scroll-down-command))

(defun gog-mail--show-sibling (offset)
  "Show the thread OFFSET lines away from this one in the parent list."
  (let ((parent gog-mail--parent)
        (key (gog-mail--thread-key gog-mail--thread))
        (step (if (> offset 0) 1 -1))
        (this (current-buffer)))
    (unless (buffer-live-p parent)
      (user-error "This thread was not opened from a list"))
    (let ((target
           (with-current-buffer parent
             (save-excursion
               (goto-char (point-min))
               (while (and (not (eobp))
                           (not (equal (gog-mail--line-key) key)))
                 (forward-line 1))
               (when (equal (gog-mail--line-key) key)
                 (let (found done)
                   (while (and (not found) (not done))
                     (if (not (zerop (forward-line step)))
                         (setq done t)
                       (let ((candidate (gog-mail--line-thread)))
                         (cond
                          ((null candidate) (setq done t))
                          ((memq (gog-mail-thread-state candidate) '(archived trashed)) nil)
                          (t (setq found (cons candidate (point))))))))
                   found))))))
      (unless target
        (user-error "No %s thread" (if (> offset 0) "next" "previous")))
      (with-current-buffer parent
        (goto-char (cdr target))
        (let ((marker (copy-marker (cdr target))))
          (dolist (win (window-list nil 'no-minibuf))
            (when (eq (window-buffer win) parent)
              (set-window-point win (cdr target)))
            (let ((prev (window-prev-buffers win)))
              (when (assq parent prev)
                (set-window-prev-buffers
                 win
                 (mapcar (lambda (entry)
                           (if (eq (car entry) parent)
                               (list (car entry) (nth 1 entry) marker)
                             entry))
                         prev)))))))
      (let ((next-buf (gog-mail-show-thread (car target) parent)))
        (unless (eq next-buf this)
          (kill-buffer this))))))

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

(defun gog-mail-show-next-thread ()
  "Show the next thread of the list this thread was opened from."
  (interactive nil gog-mail-show-mode)
  (gog-mail--show-sibling 1))

(defun gog-mail-show-previous-thread ()
  "Show the previous thread of the list this thread was opened from."
  (interactive nil gog-mail-show-mode)
  (gog-mail--show-sibling -1))

(defun gog-mail-show-quit ()
  "Quit the thread window and kill the thread buffer."
  (interactive nil gog-mail-show-mode)
  (quit-window t))

(defun gog-mail-show-save-part ()
  "Save the attachment at point to a file."
  (interactive nil gog-mail-show-mode)
  (let ((part (or (get-text-property (point) 'gog-mail-part)
                  (user-error "No attachment at point"))))
    (mm-save-part part)))

(defun gog-mail-show-load-images ()
  "Draw the thread again with the remote images of HTML parts."
  (interactive nil gog-mail-show-mode)
  (setq gog-mail--load-images t)
  (gog-mail--show-render)
  (message "gog-mail: remote images are loaded in this thread"))

(defun gog-mail-show-toggle-html ()
  "Switch between the plain text and HTML parts of the messages."
  (interactive nil gog-mail-show-mode)
  (setq gog-mail--html (not gog-mail--html))
  (gog-mail--show-render)
  (message "gog-mail: showing %s parts" (if gog-mail--html "HTML" "plain text")))

(defun gog-mail--imenu-index ()
  "Return an imenu index of the messages of the thread buffer."
  (mapcar (lambda (message)
            (let ((headers (gog-mail-message-headers message)))
              (cons (format "%s  %s"
                            (gog-mail--short-from (or (gog-mail--header headers "From") ""))
                            (or (gog-mail--header headers "Date") ""))
                    (gog-mail-message-start message))))
          gog-mail--messages))

(defun gog-mail--show-bookmark-record ()
  "Return a bookmark record that opens the thread of the current buffer."
  (let ((thread gog-mail--thread))
    `(,(format "gog-thread: %s" (rfc2047-decode-string (gog-mail-thread-subject thread)))
      (account . ,(gog-mail-thread-account thread))
      (thread-id . ,(gog-mail-thread-id thread))
      (subject . ,(gog-mail-thread-subject thread))
      (handler . gog-mail-show-bookmark-jump))))

;;;###autoload
(defun gog-mail-show-bookmark-jump (bookmark)
  "Open the thread of BOOKMARK."
  (set-buffer (save-window-excursion
                (gog-mail-show-thread
                 (gog-mail-thread-create :account (bookmark-prop-get bookmark 'account)
                                         :id (bookmark-prop-get bookmark 'thread-id)
                                         :subject (or (bookmark-prop-get bookmark 'subject) "")
                                         :labels nil :count 1)))))

(put 'gog-mail-show-bookmark-jump 'bookmark-handler-type "Gog-Thread")


;;; Drafts

(defvar-local gog-mail--draft nil
  "Plist of the draft in a draft buffer.
:account is the account that saves the draft, :reply-to the ID of
the message it answers, and :forward the ID of the message it
forwards.")

(defvar-local gog-mail--saving-draft nil
  "Non-nil while a save is in progress for this draft buffer.")

(defvar-keymap gog-mail-draft-mode-map
  :doc "Keymap for `gog-mail-draft-mode'."
  "C-c C-c" #'gog-mail-save-draft
  "C-c C-s" #'gog-mail-save-draft
  "C-c C-d" #'gog-mail-save-draft
  "C-x C-s" #'gog-mail-save-draft-and-continue
  "C-c C-k" #'gog-mail-discard-draft
  "<remap> <message-send>" #'gog-mail-save-draft
  "<remap> <message-send-and-exit>" #'gog-mail-save-draft
  "<remap> <mail-send>" #'gog-mail-save-draft
  "<remap> <mail-send-and-exit>" #'gog-mail-save-draft)

(defun gog-mail--forbid-send (&rest _)
  "Refuse to send mail from a gog draft buffer."
  (user-error "Sending mail is disabled in gog.el; save the draft with `C-c C-c'"))

(defun gog-mail--draft-kill-query ()
  "Ask before killing a draft buffer with unsaved edits or an active save."
  (cond
   ((not gog-mail-draft-mode) t)
   (gog-mail--saving-draft
    (y-or-n-p (format "Draft save in progress in %s; discard anyway? " (buffer-name))))
   ((buffer-modified-p)
    (y-or-n-p (format "Discard unsaved draft in %s? " (buffer-name))))
   (t t)))

(defun gog-mail--draft-kill-emacs-query ()
  "Ask before exiting Emacs when unsaved gog draft buffers exist."
  (or (not (seq-some (lambda (buffer)
                       (and (buffer-local-value 'gog-mail-draft-mode buffer)
                            (or (buffer-local-value 'gog-mail--saving-draft buffer)
                                (buffer-modified-p buffer))))
                     (buffer-list)))
      (y-or-n-p "Unsaved gog draft buffers exist; exit anyway? ")))

(define-minor-mode gog-mail-draft-mode
  "Minor mode for a message buffer that is saved as a Gmail draft.
\\[gog-mail-save-draft] saves the message as a draft of the account
shown in the header line and closes the buffer,
\\[gog-mail-save-draft-and-continue] saves it and keeps the buffer, and
\\[gog-mail-discard-draft] discards it.  Saving again updates the same
draft.  The message is never sent.

\\{gog-mail-draft-mode-map}"
  :lighter " Gog-Draft"
  :keymap gog-mail-draft-mode-map
  (if gog-mail-draft-mode
      (progn
        (setq-local message-send-mail-function #'gog-mail--forbid-send)
        (setq-local send-mail-function #'gog-mail--forbid-send)
        (setq-local buffer-offer-save t)
        (add-hook 'message-send-hook #'gog-mail--forbid-send nil t)
        (add-hook 'kill-buffer-query-functions #'gog-mail--draft-kill-query nil t)
        (add-hook 'kill-emacs-query-functions #'gog-mail--draft-kill-emacs-query))
    (remove-hook 'message-send-hook #'gog-mail--forbid-send t)
    (remove-hook 'kill-buffer-query-functions #'gog-mail--draft-kill-query t)))

(defun gog-mail--account-email (account)
  "Return the email address of ACCOUNT, an alias or an address."
  (if (string-search "@" account)
      account
    (or (car (rassoc account (and (consp gog--aliases) gog--aliases)))
        account)))

(defun gog-mail--self-addresses (account)
  "Return a vow for the known email addresses of ACCOUNT."
  (let ((email (gog-mail--account-email account)))
    (if (string-search "@" email)
        (vow-resolved (list email))
      (vow-then (gog-run-read nil "auth" "list")
                (lambda (json)
                  (or (seq-filter (lambda (addr)
                                    (and (stringp addr) (string-search "@" addr)))
                                  (append (mapcar (lambda (a) (alist-get 'email a))
                                                  (alist-get 'accounts json))
                                          gog-accounts))
                      (list email)))
                (lambda (_) (list email))))))

(defun gog-mail--addresses (&rest values)
  "Return the addresses in the header VALUES as (ADDRESS . NAME) pairs.
Nil values are skipped."
  (mapcan (lambda (value) (and value (gog-mail-parse-addresses value)))
          values))

(defun gog-mail--format-addresses (addresses)
  "Return ADDRESSES, a list of (ADDRESS . NAME), as a header value."
  (mapconcat (lambda (pair)
               (let ((name (and (cdr pair) (gog--one-line (cdr pair)))))
                 (if (and name (not (string-empty-p name)))
                     (format "%s <%s>"
                             (if (string-match-p "[][()<>@,;:\\\".]" name)
                                 (mail-quote-string name)
                               name)
                             (car pair))
                   (car pair))))
             addresses ", "))

(defun gog-mail-reply-headers (headers self all)
  "Return the (TO CC SUBJECT) of a reply to a message with HEADERS.
HEADERS is the header list of the message from gog.  SELF is the
address (or list of addresses) of the account that replies; it is
left out of the recipients.  When ALL is non-nil, the other To and
Cc recipients go to Cc."
  (let* ((from (or (gog-mail--header headers "Reply-To")
                   (gog-mail--header headers "From")))
         (self-list (mapcar #'downcase (if (listp self) self (list self))))
         (self-p (lambda (pair) (member (downcase (car pair)) self-list)))
         (to (seq-remove self-p (gog-mail--addresses from)))
         (to (or to (gog-mail--addresses (gog-mail--header headers "To"))))
         (cc (and all
                  (seq-remove (lambda (pair)
                                (or (funcall self-p pair)
                                    (assoc-string (car pair) to t)))
                              (gog-mail--addresses (gog-mail--header headers "To")
                                                   (gog-mail--header headers "Cc")))))
         (subject (or (gog-mail--header headers "Subject") "")))
    (list (gog-mail--format-addresses to)
          (gog-mail--format-addresses (seq-uniq cc (lambda (a b) (string-equal-ignore-case (car a) (car b)))))
          (if (string-match-p "\\`[Rr][Ee]:" subject) subject (concat "Re: " subject)))))

(defun gog-mail-message-text (handle)
  "Return the body of the MIME HANDLE as plain text."
  (unless handle
    (user-error "Message body was not loaded"))
  (mapconcat (lambda (part)
               (if (equal (mm-handle-media-type part) "text/html")
                   (if (not (gog-mail--html-available-p))
                       (gog-mail-part-text part)
                     (with-temp-buffer
                       (insert (gog-mail-part-text part))
                       (let ((dom (libxml-parse-html-region (point-min) (point-max))))
                         (erase-buffer)
                         (let ((shr-use-fonts nil)
                               (shr-width 72)
                               (shr-blocked-images ".")
                               (untrusted-content t))
                           (shr-insert-document dom)))
                       (buffer-substring-no-properties (point-min) (point-max))))
                 (gog-mail-part-text part)))
             (let ((gog-mail-prefer-html nil))
               (gog-mail-body-parts handle))
             "\n"))

(defun gog-mail-quote (headers text)
  "Return TEXT quoted for a reply to the message with HEADERS.
The first line follows `message-citation-line-format'."
  (concat (with-temp-buffer
            (let ((mail-extr-ignore-realname-equals-mailbox-name nil))
              (message-insert-formatted-citation-line
               (or (gog-mail--header headers "From") "")
               (or (gog-mail--header headers "Date") (message-make-date))))
            (string-trim-right (buffer-string)))
          "\n"
          (mapconcat (lambda (line) (if (string-empty-p line) ">" (concat "> " line)))
                     (split-string (string-trim-right text) "\n")
                     "\n")
          "\n"))

(defun gog-mail--draft-buffer (account to cc subject body draft)
  "Open a draft buffer of ACCOUNT with TO, CC, SUBJECT and BODY.
DRAFT is the plist stored in `gog-mail--draft'.  Return the buffer."
  (let ((buffer (generate-new-buffer
                 (format "*gog-draft: %s*" (gog-account-label account)))))
    (with-current-buffer buffer
      (message-mode)
      (insert "To: " (or to "") "\n"
              "Cc: " (or cc "") "\n"
              "Bcc: \n"
              "Subject: " (or subject "") "\n"
              mail-header-separator "\n"
              (or body ""))
      (setq gog-mail--draft (plist-put draft :account account))
      (gog-mail-draft-mode 1)
      (setq header-line-format '(:eval (gog-mail--draft-header-line)))
      (set-buffer-modified-p nil)
      (goto-char (point-min))
      (if (and to (not (string-empty-p to)))
          (progn (re-search-forward (regexp-quote mail-header-separator))
                 (forward-line 1))
        (end-of-line)))
    (pop-to-buffer-same-window buffer)
    buffer))

(defun gog-mail--draft-header-line ()
  "Return the header line of a draft buffer."
  (let ((saved-forward (and (plist-get gog-mail--draft :forward)
                            (plist-get gog-mail--draft :draft-id))))
    (string-replace
     "%" "%%"
     (concat " Draft of "
             (gog-mail--account-email (plist-get gog-mail--draft :account))
             (cond
              (gog-mail--saving-draft "  saving...")
              (saved-forward
               (format-time-string "  saved %H:%M" (plist-get gog-mail--draft :saved)))
              ((buffer-modified-p) "  unsaved edits")
              ((plist-get gog-mail--draft :saved)
               (format-time-string "  saved %H:%M" (plist-get gog-mail--draft :saved)))
              (t "  not saved"))
             "   "
             (substitute-command-keys
              (if saved-forward
                  "saved; edit further in Gmail  \\`C-c C-k' close"
                "\\`C-c C-c' save and close  \\`C-x C-s' save  \\`C-c C-k' discard"))))))

(defun gog-mail--message-at-point ()
  "Return (ID HEADERS HANDLE) of the message at point in a thread buffer."
  (when-let* ((index (gog-mail--message-index-at (point)))
              (msg (nth index gog-mail--messages)))
    (list (gog-mail-message-id msg)
          (gog-mail-message-headers msg)
          (gog-mail-message-handle msg))))

(vow-defun gog-mail--last-message (thread include-text)
  "Return the last message ID, headers and optional text of THREAD.
Fetch and decode the message body when INCLUDE-TEXT is non-nil."
  (let* ((account (gog-mail-thread-account thread))
         (json (vow-await (gog-run-read account "gmail" "thread" "get"
                                        (gog-mail-thread-id thread))))
         (message (car (last (alist-get 'messages (alist-get 'thread json)))))
         (id (or (alist-get 'id message) (user-error "This thread has no messages")))
         (headers (alist-get 'headers (alist-get 'payload message))))
    (list id headers
          (when include-text
            (let* ((raw (vow-await (gog-mail--raw account id)))
                   (handle (gog-mail-dissect raw)))
              (unwind-protect
                  (gog-mail-message-text handle)
                (when handle (mm-destroy-parts handle))))))))

(defun gog-mail--target-message (&optional include-text)
  "Return a vow for (THREAD ID HEADERS TEXT) of the message to answer.
Read the body when INCLUDE-TEXT is non-nil.  In a thread buffer
use the message at point, elsewhere use the last message."
  (let ((thread (gog-mail--current-thread)))
    (if-let* (((derived-mode-p 'gog-mail-show-mode))
              (message (gog-mail--message-at-point)))
        (pcase-let ((`(,id ,headers ,handle) message))
          (vow-resolved (list thread id headers
                              (when include-text (gog-mail-message-text handle)))))
      (vow-then (gog-mail--last-message thread include-text)
                (lambda (message) (cons thread message))))))

(defun gog-mail--reply (all)
  "Open a reply draft to the message at point; to every recipient if ALL."
  (vow-catch
   (vow-then
    (vow-all (list (gog-load-aliases) (gog-mail--target-message t)))
    (lambda (values)
      (pcase-let* ((`(,thread ,id ,headers ,text) (nth 1 values))
                   (account (gog-mail-thread-account thread)))
        (vow-then
         (gog-mail--self-addresses account)
         (lambda (self)
           (pcase-let ((`(,to ,cc ,subject)
                        (gog-mail-reply-headers headers self all)))
             (gog-mail--draft-buffer
              account to cc subject
              (concat "\n\n" (gog-mail-quote headers text))
              (list :reply-to id))))))))
   #'gog-report))

(defun gog-mail-reply ()
  "Write a reply to the message at point and save it as a draft."
  (interactive nil gog-mail-search-mode gog-mail-show-mode)
  (gog-mail--reply nil))

(defun gog-mail-reply-all ()
  "Write a reply to every recipient of the message at point as a draft."
  (interactive nil gog-mail-search-mode gog-mail-show-mode)
  (gog-mail--reply t))

(defun gog-mail--forward-subject (subject)
  "Return SUBJECT prefixed with \"Fwd: \" unless it already has one."
  (let ((case-fold-search t))
    (if (string-match-p "\\`fwd:" subject)
        subject
      (concat "Fwd: " subject))))

(defun gog-mail-forward ()
  "Write a forward of the message at point and save it as a draft.
The text of the draft buffer becomes the note above the forwarded
message, whose attachments are kept."
  (interactive nil gog-mail-search-mode gog-mail-show-mode)
  (vow-catch
   (vow-then (gog-mail--target-message)
             (lambda (target)
               (pcase-let* ((`(,thread ,id ,headers ,_text) target)
                            (subject (or (gog-mail--header headers "Subject") "")))
                 (gog-mail--draft-buffer
                  (gog-mail-thread-account thread) "" ""
                  (gog-mail--forward-subject subject) ""
                  (list :forward id)))))
   #'gog-report))

(defun gog-mail--read-account ()
  "Read an account for a new draft."
  (let* ((known (and (local-variable-p 'gog-mail--accounts) gog-mail--accounts))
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
          (t (cdar labels)))))

;;;###autoload
(defun gog-mail-compose (account)
  "Write a new message from ACCOUNT and save it as a draft."
  (interactive
   (list (if-let* ((thread (ignore-errors (gog-mail--current-thread))))
             (if current-prefix-arg
                 (gog-mail--read-account)
               (gog-mail-thread-account thread))
           (gog-mail--read-account))))
  (gog-mail--draft-buffer account "" "" "" "" nil))

(defun gog-mail-draft-arguments (draft to cc bcc subject file)
  "Return the gog arguments that save DRAFT with the body in FILE.
DRAFT is the plist of `gog-mail--draft'.  TO, CC, BCC and SUBJECT
are header values; empty ones are left out for new drafts and
passed explicitly when updating an existing draft."
  (let ((addresses (append (and (not (string-empty-p to)) (list "--to" to))
                           (and (not (string-empty-p cc)) (list "--cc" cc))
                           (and (not (string-empty-p bcc)) (list "--bcc" bcc)))))
    (cond
     ((plist-get draft :draft-id)
      (append (list "gmail" "drafts" "update" (plist-get draft :draft-id)
                    "--to" to "--cc" cc "--bcc" bcc
                    "--subject" subject "--body-file" file)
              (and (plist-get draft :reply-to)
                   (list "--reply-to-message-id" (plist-get draft :reply-to)))))
     ((plist-get draft :forward)
      (append (list "gmail" "drafts" "forward" (plist-get draft :forward)) addresses
              (list "--note-file" file)))
     (t
      (append (list "gmail" "drafts" "create") addresses
              (list "--subject" subject "--body-file" file)
              (and (plist-get draft :reply-to)
                   (list "--reply-to-message-id" (plist-get draft :reply-to))))))))

(defun gog-mail-save-draft ()
  "Save the message in the current buffer as a Gmail draft and close it."
  (interactive nil gog-mail-draft-mode)
  (gog-mail--save-draft t))

(defun gog-mail-save-draft-and-continue ()
  "Save the message in the current buffer as a Gmail draft and keep editing."
  (interactive nil gog-mail-draft-mode)
  (gog-mail--save-draft nil))

(defun gog-mail--save-draft (close)
  "Save the message in the current buffer as a Gmail draft.
When CLOSE is non-nil, kill the buffer after saving."
  (when gog-mail--saving-draft
    (user-error "A draft save is already in progress"))
  (let* ((draft (or gog-mail--draft (user-error "Not a gog draft buffer")))
         (field (lambda (name)
                  (string-trim (or (save-excursion
                                     (save-restriction
                                       (message-narrow-to-headers)
                                       (message-fetch-field name)))
                                   ""))))
         (to (funcall field "To"))
         (cc (funcall field "Cc"))
         (bcc (funcall field "Bcc"))
         (subject (funcall field "Subject"))
         (body (save-excursion
                 (goto-char (point-min))
                 (unless (re-search-forward
                          (concat "^" (regexp-quote mail-header-separator) "$")
                          nil t)
                   (user-error "Missing mail header separator (%s)" mail-header-separator))
                 (if (zerop (forward-line 1))
                     (buffer-substring-no-properties (point) (point-max))
                   "")))
         (buffer (current-buffer))
         (tick (buffer-chars-modified-tick)))
    (when (and (plist-get draft :forward) (string-empty-p to))
      (user-error "A forward needs a To address"))
    (when (and (plist-get draft :forward) (plist-get draft :draft-id))
      (user-error "This forward is saved; change it in Gmail"))
    (message "gog-mail: saving the draft...")
    (setq gog-mail--saving-draft t)
    (vow-catch
     (vow-then
      (vow-try
       (lambda ()
         (gog-with-text-file
          body
          (lambda (file)
            (apply #'gog-run (plist-get draft :account)
                   (gog-mail-draft-arguments draft to cc bcc subject file))))))
      (lambda (json)
        (let ((id (or (alist-get 'draftId json)
                      (and json (plist-get draft :draft-id)))))
          (unless (and (stringp id) (not (string-blank-p id)))
            (signal 'gog-error '("Draft save could not be confirmed (no draft ID)"
                                 nil missing-draft-id)))
          (when (buffer-live-p buffer)
            (with-current-buffer buffer
              (when (and gog-mail-draft-mode (eq draft gog-mail--draft))
                (setq gog-mail--draft
                      (plist-put (plist-put gog-mail--draft :saved (current-time)) :draft-id id))
                (setq gog-mail--saving-draft nil)
                (force-mode-line-update)
                (when (= tick (buffer-chars-modified-tick))
                  (set-buffer-modified-p nil)
                  (when close
                    (kill-buffer))))))
          (message "gog-mail: saved draft %s in %s" id
                   (gog-account-label (plist-get draft :account))))))
     (lambda (reason)
       (when (buffer-live-p buffer)
         (with-current-buffer buffer
           (when (and gog-mail-draft-mode (eq draft gog-mail--draft))
             (setq gog-mail--saving-draft nil)
             (force-mode-line-update))))
       (gog-report reason)))))

(defun gog-mail-discard-draft ()
  "Discard the draft in the current buffer."
  (interactive nil gog-mail-draft-mode)
  (when gog-mail--saving-draft
    (user-error "A draft save is already in progress"))
  (when (or (not (buffer-modified-p)) (y-or-n-p "Discard this draft? "))
    (set-buffer-modified-p nil)
    (kill-buffer)))

(provide 'gog-mail)

;;; gog-mail.el ends here
