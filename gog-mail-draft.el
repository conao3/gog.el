;;; gog-mail-draft.el --- Gmail drafts for gog-mail  -*- lexical-binding: t; -*-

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

;; New messages, replies and forwards are written in a `message-mode'
;; buffer with `gog-mail-draft-mode' and saved as Gmail drafts.  They are
;; never sent.

;;; Code:

(require 'gog)
(require 'gog-mail-core)
(require 'gog-mail-show)
(require 'mail-utils)
(require 'mm-decode)
(require 'shr)
(require 'message)

(defvar mail-extr-ignore-realname-equals-mailbox-name)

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
  "C-c C-a" #'gog-mail-draft-attach
  "<remap> <mml-attach-file>" #'gog-mail-draft-attach
  "<remap> <mml-attach-buffer>" #'gog-mail-draft-attach
  "<remap> <mml-attach-external>" #'gog-mail-draft-attach
  "<remap> <message-send>" #'gog-mail-save-draft
  "<remap> <message-send-and-exit>" #'gog-mail-save-draft
  "<remap> <mail-send>" #'gog-mail-save-draft
  "<remap> <mail-send-and-exit>" #'gog-mail-save-draft)

(defun gog-mail--forbid-send (&rest _)
  "Refuse to send mail from a gog draft buffer."
  (user-error "Sending mail is disabled in gog.el; save the draft with `C-c C-c'"))

(defun gog-mail-draft-attach ()
  "Explain that files are attached to a saved draft in Gmail."
  (interactive nil gog-mail-draft-mode)
  (user-error "Save the draft without attachments and attach files in Gmail"))

(defconst gog-mail--mml-tag-regexp
  "^\\(?:[^>\n].*\\)?<#\\(?:multipart\\|part\\|external\\|secure\\)\\_>"
  "Regular expression matching an MML tag outside quoted lines.")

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
draft.  A forward has a fixed subject and is saved once, when it is
closed.  The message is never sent.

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
      (when (plist-get draft :forward)
        (gog-mail--protect-subject))
      (setq header-line-format '(:eval (gog-mail--draft-header-line)))
      (set-buffer-modified-p nil)
      (goto-char (point-min))
      (if (and to (not (string-empty-p to)))
          (progn (re-search-forward (regexp-quote mail-header-separator))
                 (forward-line 1))
        (end-of-line)))
    (pop-to-buffer buffer)
    buffer))

(defun gog-mail--protect-subject ()
  "Make the Subject line read-only, because gog sets it for a forward."
  (save-excursion
    (goto-char (point-min))
    (re-search-forward "^Subject: .*\n")
    ;; Message mode strips `read-only' from text that changes.
    (with-silent-modifications
      (add-text-properties (match-beginning 0) (match-end 0)
                           '(read-only "gog sets the subject of a forward"
                             front-sticky (read-only)
                             rear-nonsticky (read-only))))))

(defun gog-mail--draft-header-line ()
  "Return the header line of a draft buffer."
  (let* ((forward (plist-get gog-mail--draft :forward))
         (saved-forward (and forward (plist-get gog-mail--draft :draft-id))))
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
              (cond
               (saved-forward "saved; edit further in Gmail  \\`C-c C-k' close")
               (forward "\\`C-c C-c' save and close  \\`C-c C-k' discard")
               (t "\\`C-c C-c' save and close  \\`C-x C-s' save  \\`C-c C-k' discard")))))))

(defun gog-mail--message-at-point ()
  "Return the `gog-mail-message' at point in a thread buffer, or nil."
  (when-let* ((index (gog-mail--message-index-at (point))))
    (nth index gog-mail--messages)))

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
              (msg (gog-mail--message-at-point)))
        (vow-then (if include-text (gog-mail--load-body msg) (vow-resolved nil))
                  (lambda (_)
                    (list thread (gog-mail-message-id msg) (gog-mail-message-headers msg)
                          (when include-text
                            (gog-mail-message-text (gog-mail-message-handle msg))))))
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
  "Return the subject that gog gives to a forward of SUBJECT.
One \"Fwd: \" replaces the forward prefixes of SUBJECT."
  (let ((case-fold-search t)
        (subject (string-trim subject)))
    (concat "Fwd: "
            (if (string-empty-p subject)
                "(no subject)"
              (replace-regexp-in-string "\\`\\(?:fwd?:[ \t]*\\)+" "" subject)))))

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
  "Save the message in the current buffer as a Gmail draft and keep editing.
A forward cannot be saved again, so it is only saved with
\\<gog-mail-draft-mode-map>\\[gog-mail-save-draft]."
  (interactive nil gog-mail-draft-mode)
  (when (plist-get gog-mail--draft :forward)
    (user-error "A forward is saved once; save and close it with `C-c C-c'"))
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
    (when (string-match-p gog-mail--mml-tag-regexp body)
      (user-error "Remove the MML tags (<#part ...>) and attach files in Gmail"))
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
                    (gog-mail--close-draft))))))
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
    (gog-mail--close-draft)))

(defun gog-mail--close-draft ()
  "Kill the draft buffer and give its windows back."
  (let ((buffer (current-buffer)))
    (dolist (window (get-buffer-window-list buffer nil t))
      (quit-restore-window window))
    (kill-buffer buffer)))

(provide 'gog-mail-draft)

;;; gog-mail-draft.el ends here
