;;; gog-mail-search.el --- List of Gmail threads for gog-mail  -*- lexical-binding: t; -*-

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
;; them in one buffer, newest first.  RET opens a thread.

;;; Code:

(require 'gog)
(require 'gog-mail-core)
(require 'tabulated-list)
(require 'hl-line)

(declare-function bookmark-prop-get "bookmark" (bookmark prop))

;; The keymap runs these commands, so load their files on first use.
(autoload 'gog-mail-search-show-thread "gog-mail-show"
  "Show the messages of the thread at point." t)
(autoload 'gog-mail-reply "gog-mail-draft"
  "Write a reply to the message at point and save it as a draft." t)
(autoload 'gog-mail-reply-all "gog-mail-draft"
  "Write a reply to every recipient of the message at point as a draft." t)
(autoload 'gog-mail-forward "gog-mail-draft"
  "Write a forward of the message at point and save it as a draft." t)
(autoload 'gog-mail-compose "gog-mail-draft"
  "Write a new message from ACCOUNT and save it as a draft." t)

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

(defvar gog-mail--search-history nil
  "History of queries read by `gog-mail'.")

(defvar-local gog-mail--query nil
  "The Gmail query of the search buffer.")

(defvar-local gog-mail--tokens nil
  "Alist of (ACCOUNT . NEXT-PAGE-TOKEN) of the search buffer.")

(defvar-local gog-mail--errors nil
  "Alist of (ACCOUNT . MESSAGE) for accounts whose search failed.")

(defvar-local gog-mail--loading nil
  "Non-nil while the search buffer waits for gog.")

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
  "s" #'gog-mail-search-again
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

(defun gog-mail--date-lessp (a b)
  "Return non-nil if the thread of entry A is older than that of entry B."
  (let ((time-a (or (get-text-property 0 'gog-mail-time (aref (cadr a) 0)) 0.0))
        (time-b (or (get-text-property 0 'gog-mail-time (aref (cadr b) 0)) 0.0)))
    (< time-a time-b)))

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

(defun gog-mail--append-page (old page)
  "Append PAGE to OLD, keeping the first thread for each account and ID."
  (let ((seen (make-hash-table :test #'equal)) result)
    (dolist (thread (append old page) (nreverse result))
      (let ((key (gog-mail--thread-key thread)))
        (unless (gethash key seen)
          (puthash key t seen)
          (push thread result))))))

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
                          (gog-mail--append-page gog-mail--threads threads)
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
  (let ((buffer (get-buffer-create (gog-mail--search-buffer-name query))))
    (with-current-buffer buffer
      (unless (derived-mode-p 'gog-mail-search-mode)
        (gog-mail-search-mode))
      (setq gog-mail--query query))
    (pop-to-buffer-same-window buffer)
    (with-current-buffer buffer
      (kill-local-variable 'gog-mail--accounts)
      (gog-mail--search-revert))
    buffer))

(defun gog-mail--search-buffer-name (query)
  "Return the name of the search buffer for QUERY."
  (format "*gog-mail: %s*" query))

(defun gog-mail-search-again (query &optional new-buffer)
  "Search for QUERY in this search buffer, which is renamed to match.
With a prefix argument, or when NEW-BUFFER is non-nil, keep this
buffer and list the threads in the buffer of QUERY, like `gog-mail'."
  (interactive (list (gog-mail--read-query) current-prefix-arg) gog-mail-search-mode)
  (if new-buffer
      ;; The prefix argument chose the buffer; it does not clear caches.
      (let ((current-prefix-arg nil))
        (gog-mail query))
    (unless (equal query gog-mail--query)
      (setq gog-mail--query query)
      (setq gog-mail--threads nil)
      (setq gog-mail--tokens nil)
      (setq gog-mail--errors nil)
      (rename-buffer (gog-mail--search-buffer-name query) t)
      (goto-char (point-min)))
    (kill-local-variable 'gog-mail--accounts)
    (gog-mail--search-revert)
    (current-buffer)))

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

(provide 'gog-mail-search)

;;; gog-mail-search.el ends here
