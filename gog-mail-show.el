;;; gog-mail-show.el --- Messages of a Gmail thread for gog-mail  -*- lexical-binding: t; -*-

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

;; The thread buffer shows the messages of one Gmail thread, rendered
;; with the MIME code of Gnus.

;;; Code:

(require 'gog)
(require 'gog-mail-core)
(require 'mm-decode)
(require 'mail-parse)
(require 'rfc2047)
(require 'shr)
(require 'message)

(declare-function bookmark-prop-get "bookmark" (bookmark prop))

;; The keymap runs these commands, so load their files on first use.
(autoload 'gog-mail-reply "gog-mail-draft"
  "Write a reply to the message at point and save it as a draft." t)
(autoload 'gog-mail-reply-all "gog-mail-draft"
  "Write a reply to every recipient of the message at point as a draft." t)
(autoload 'gog-mail-forward "gog-mail-draft"
  "Write a forward of the message at point and save it as a draft." t)
(autoload 'gog-mail-compose "gog-mail-draft"
  "Write a new message from ACCOUNT and save it as a draft." t)

(defcustom gog-mail-mark-read-on-open t
  "Non-nil means opening a thread marks it as read."
  :type 'boolean
  :group 'gog)

(defcustom gog-mail-prefer-html nil
  "Non-nil means show the HTML part of a message when it has both.
When nil, show the plain text part and fall back to HTML."
  :type 'boolean
  :group 'gog)

(defface gog-mail-header-name
  '((t :inherit message-header-name))
  "Face for header names in the thread buffer."
  :group 'gog)

(defface gog-mail-subject
  '((t :inherit message-header-subject))
  "Face for the subject of a message in the thread buffer."
  :group 'gog)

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
  "A message displayed in a `gog-mail-show-mode' buffer.
PENDING is t while the body is not loaded, a vow while it is being
read, and nil once HANDLE holds it."
  id headers handle start labels snippet attachments error pending)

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
and unread messages are open.  The body of a folded message is read
when the message is opened.  Remote images in HTML parts are not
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
       ((gog-mail-message-pending msg)
        (insert (propertize "Loading...\n" 'face 'gog-mail-footer)))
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

(defun gog-mail--show-position (pos)
  "Return POS as (INDEX . OFFSET) from the start of its message."
  (let ((index (gog-mail--message-index-at pos)))
    (cons index (if index
                    (- pos (gog-mail-message-start (nth index gog-mail--messages)))
                  pos))))

(defun gog-mail--show-restore-position (position)
  "Return the buffer position of POSITION, from `gog-mail--show-position'."
  (pcase-let ((`(,index . ,offset) position))
    (if (null index)
        (min offset (point-max))
      (let ((start (gog-mail-message-start (nth index gog-mail--messages)))
            (next (nth (1+ index) gog-mail--messages)))
        (min (+ start offset)
             (if next (1- (gog-mail-message-start next)) (point-max)))))))

(defun gog-mail--show-redraw ()
  "Draw the messages again and keep every window where it is."
  (let ((point (gog-mail--show-position (point)))
        (windows (mapcar (lambda (window)
                           (list window
                                 (gog-mail--show-position (window-start window))
                                 (gog-mail--show-position (window-point window))))
                         (get-buffer-window-list (current-buffer) nil t))))
    (gog-mail--show-render)
    (goto-char (gog-mail--show-restore-position point))
    (pcase-dolist (`(,window ,start ,window-point) windows)
      (set-window-start window (gog-mail--show-restore-position start) t)
      (set-window-point window (gog-mail--show-restore-position window-point)))))

(defun gog-mail--set-message-body (msg raw)
  "Store the decoded RFC 822 text RAW as the body of the message MSG."
  (let ((handle (gog-mail-dissect raw)))
    (setf (gog-mail-message-handle msg) handle)
    (setf (gog-mail-message-attachments msg)
          (and handle (gog-mail--attachment-entries handle)))
    (setf (gog-mail-message-error msg) nil)
    (setf (gog-mail-message-pending msg) nil)))

(defun gog-mail--load-body (msg)
  "Return a vow that settles when the body of the message MSG is loaded.
Read the body when it is not loaded, and draw the thread again.  Calls
during the read share it.  A failed read can be repeated."
  (pcase (gog-mail-message-pending msg)
    ('nil (vow-resolved nil))
    ((and (pred vow-p) vow) vow)
    (_
     (let* ((buffer (current-buffer))
            (load gog--load)
            (current (lambda ()
                       (and (gog--current-load-p buffer load)
                            (memq msg (buffer-local-value 'gog-mail--messages buffer))))))
       (setf (gog-mail-message-pending msg)
             (let ((gog--process-load load))
               (vow-then
                (gog-mail--raw (gog-mail-thread-account gog-mail--thread)
                               (gog-mail-message-id msg))
                (lambda (raw)
                  (unless (funcall current)
                    (signal 'vow-buffer-killed nil))
                  (with-current-buffer buffer
                    (gog-mail--set-message-body msg raw)
                    (gog-mail--show-redraw)))
                (lambda (reason)
                  (setf (gog-mail-message-pending msg) t)
                  (when (and (funcall current)
                             (not (eq (car-safe reason) 'vow-buffer-killed)))
                    (with-current-buffer buffer
                      (setf (gog-mail-message-error msg) (gog-error-message reason))
                      (gog-mail--show-redraw)))
                  (vow-rejected reason)))))))))

(vow-defun gog-mail--show (buffer)
  "Read the thread of BUFFER and show its messages.
Read the bodies of the messages that are open at first, the last one
and the unread ones; `gog-mail--load-body' reads the others."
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
         (messages (alist-get 'messages (alist-get 'thread json)))
         (last (car (last messages))))
    (when (gog--current-load-p buffer load)
      (let ((outcomes
             (vow-await
              (let ((gog--process-load load))
                (vow-all
                 (mapcar (lambda (message)
                           (if (or (eq message last)
                                   (member "UNREAD" (alist-get 'labelIds message)))
                               (vow-then (gog-mail--raw account (alist-get 'id message))
                                         (lambda (raw) (cons 'ok raw))
                                         (lambda (reason)
                                           (if (eq (car-safe reason) 'vow-buffer-killed)
                                               (vow-rejected reason)
                                             (cons 'error reason))))
                             (vow-resolved '(folded))))
                         messages))))))
        (when (gog--current-load-p buffer load)
          (let (failures)
            (with-current-buffer buffer
              (gog-mail--destroy-handles)
              (setq gog-mail--messages
                    (cl-mapcar
                     (lambda (message outcome)
                       (let* ((err (and (eq (car outcome) 'error) (cdr outcome)))
                              (msg (gog-mail-message-create
                                    :id (alist-get 'id message)
                                    :headers (alist-get 'headers (alist-get 'payload message))
                                    :labels (alist-get 'labelIds message)
                                    :snippet (alist-get 'snippet message)
                                    :error (and err (gog-error-message err))
                                    :pending t)))
                         (when err (push err failures))
                         (when (eq (car outcome) 'ok)
                           (gog-mail--set-message-body msg (cdr outcome)))
                         msg))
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
    (pop-to-buffer buffer)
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
  "Unfold the message at INDEX when OPEN is non-nil, fold it otherwise.
Return a vow that settles when the body of an unfolded message is
loaded."
  (let ((body (gog-mail--fold-symbol index))
        (snippet (gog-mail--snippet-symbol index)))
    (if open
        (progn (remove-from-invisibility-spec body)
               (add-to-invisibility-spec snippet))
      (remove-from-invisibility-spec snippet)
      (add-to-invisibility-spec body))
    (force-window-update (current-buffer))
    (if open
        (vow-catch (gog-mail--load-body (nth index gog-mail--messages))
                   #'gog-report)
      (vow-resolved nil))))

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
      (goto-char (nth index (gog-mail--message-starts)))
      (gog-mail--set-message-open index (not (gog-mail--message-open-p index))))))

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
      ;; The next thread takes over this window, and quitting it later
      ;; does what quitting this one would do.
      (let* ((quit (and (eq (window-buffer) this)
                        (window-parameter nil 'quit-restore)))
             (next-buf (let ((display-buffer-overriding-action
                              '(display-buffer-same-window)))
                         (gog-mail-show-thread (car target) parent))))
        (when (and quit (eq (window-buffer) next-buf))
          (set-window-parameter nil 'quit-restore
                                (append (take 3 quit) (list next-buf))))
        (unless (eq next-buf this)
          (kill-buffer this))))))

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

(provide 'gog-mail-show)

;;; gog-mail-show.el ends here
