;;; gog.el --- Gmail and Google Calendar through the gog CLI  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Naoya Yamashita

;; Author: Naoya Yamashita <conao3@gmail.com>
;; Version: 0.1.0
;; Keywords: mail, calendar, comm
;; Package-Requires: ((emacs "31.1") (vow "0.1.0"))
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

;; gog.el reads, organizes and drafts Gmail messages and Google
;; Calendar events of several Google accounts from Emacs.  It runs the
;; gog CLI (https://github.com/openclaw/gogcli) with `--json' for every
;; request, so the accounts are the ones gog has authorized.
;;
;; Authorize the accounts with gog first:
;;
;;     gog auth credentials ~/Downloads/client_secret.json
;;     gog auth add you@example.com --services gmail,calendar
;;
;; Then start with:
;;
;;     M-x gog-mail RET in:inbox RET
;;
;; This file holds the parts shared by the mail and calendar commands:
;; running gog, the list of accounts and the error messages.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'parse-time)
(require 'json)
(require 'vow)

(defgroup gog nil
  "Gmail and Google Calendar through the gog CLI."
  :group 'mail
  :link '(url-link :tag "Github" "https://github.com/conao3/gog.el"))

(defcustom gog-program "gog"
  "The gog executable."
  :type 'string)

(defcustom gog-process-timeout 30
  "Maximum time in seconds to wait for a gog command, or nil for no limit."
  :type '(choice (const :tag "No timeout" nil)
                 (number :tag "Seconds")))

(defcustom gog-process-max 6
  "Maximum number of gog processes that may run at once."
  :type 'natnum)

(defcustom gog-accounts nil
  "Accounts that the commands read, as gog aliases or email addresses.
When nil, use every account that `gog auth list' reports."
  :type '(repeat string))

(defface gog-account
  '((t :inherit font-lock-type-face))
  "Face for the account of a thread or an event."
  :group 'gog)

(define-error 'gog-error "gog failed")

(defvar gog--aliases nil
  "Alist of (EMAIL . ALIAS) read from `gog auth alias list', or t if read.")


;;; Running gog

(defun gog--local-directory ()
  "Return a local directory to run gog in."
  (if (and (not (file-remote-p default-directory))
           (file-directory-p default-directory))
      default-directory
    (expand-file-name "~/")))

(defun gog--arguments (account args)
  "Return the gog arguments for ACCOUNT and ARGS.
ACCOUNT is an alias or an email address, or nil for no account."
  (append (list "--gmail-no-send" "--json" "--no-input")
          (and account (list "--account" account))
          args))

(defun gog--parse-json (string)
  "Parse STRING as JSON into alists and lists, or return nil if it is empty."
  (unless (string-empty-p (string-trim string))
    (json-parse-string string
                       :object-type 'alist
                       :array-type 'list
                       :null-object nil
                       :false-object nil)))

(defun gog--decode-response (output)
  "Decode successful gog OUTPUT, rejecting malformed JSON."
  (condition-case nil
      (gog--parse-json output)
    ((json-parse-error json-end-of-file json-trailing-content)
     (signal 'gog-error '("gog returned invalid JSON" nil invalid-json)))))

(defun gog--one-line (string)
  "Return STRING as one sanitized line without BiDi or control characters."
  (string-trim
   (replace-regexp-in-string
    "[\u0000-\u0008\u000b-\u001f\u007f-\u009f\u061c\u200e\u200f\u202a-\u202e\u2066-\u2069]+"
    ""
    (replace-regexp-in-string "[ \t]*[\r\n]+[ \t\r\n]*" " " string))))

(defun gog--validate-url (url)
  "Return URL when it uses HTTP or HTTPS, or signal a user error."
  (let ((case-fold-search t))
    (if (and (stringp url)
             (string-match-p "\\`https?://[^ \t\r\n]+" url))
        url
      (user-error "Refusing to open non-HTTP(S) URL: %s"
                  (gog--one-line (or url ""))))))

(defun gog--json-error (output)
  "Return the error object encoded in gog OUTPUT, if present."
  (when-let* ((json (ignore-errors (gog--parse-json output)))
              (err (and (listp json) (alist-get 'error json))))
    (and (listp err) err)))

(defun gog--error-data (reason)
  "Return the data of a `gog-error' for the rejection REASON of a gog run.
The data is (MESSAGE CODE CLASS)."
  (pcase reason
    (`(vow-process-failed ,_command ,status ,code ,stderr . ,outputs)
     (let* ((stderr-error (gog--json-error stderr))
            (err (or (gog--json-error (car outputs)) stderr-error))
            (message (alist-get 'message err)))
       (list (or (and (not stderr-error)
                      (car (split-string (or stderr "") "[\r\n]+" t "[ \t]+")))
                 (and (stringp message) (not (string-blank-p message))
                      (gog--one-line message))
                 (if (eq status 'signal)
                     (format "terminated by signal %s" code)
                   (format "exited with code %s" code)))
             (and (eq status 'exit) code)
             (alist-get 'class err))))
    (`(,symbol . ,data) (list (error-message-string (cons symbol data)) nil nil))
    (_ (list (format "%S" reason) nil nil))))

(defvar-local gog--load nil
  "Current view load and its process cancellation functions.")

(defvar gog--process-load nil
  "View load to which a newly started process belongs.")

(defun gog--cancel-load ()
  "Cancel the current view load."
  (let ((load gog--load))
    (setq gog--load nil)
    (dolist (cancel (cdr load))
      (funcall cancel))))

(defun gog--begin-load ()
  "Replace the current view load and return its new identity."
  (gog--cancel-load)
  (add-hook 'kill-buffer-hook #'gog--cancel-load nil t)
  (add-hook 'change-major-mode-hook #'gog--cancel-load nil t)
  (setq gog--load (list 'load)))

(defun gog--current-load-p (buffer load)
  "Return non-nil if BUFFER still expects results from LOAD."
  (and (buffer-live-p buffer)
       (eq load (buffer-local-value 'gog--load buffer))))

(defvar gog--process-running 0
  "Number of gog child processes currently running.")

(defvar gog--process-queue nil
  "FIFO list of pending zero-argument functions waiting for a process slot.")

(defun gog--drain-process-queue ()
  "Start queued gog jobs while slots below `gog-process-max' are free."
  (let ((limit (max 1 (or gog-process-max 1))))
    (while (and gog--process-queue (< gog--process-running limit))
      (let ((job (pop gog--process-queue)))
        (funcall job)))))

(defun gog--process (command)
  "Run COMMAND and return a vow for its standard output."
  (vow-new
   (lambda (resolve reject)
     (let ((timeout gog-process-timeout)
           (load gog--process-load)
           (dir default-directory)
           stdout stderr process errors timer cancel job started done)
       (cl-labels
           ((cleanup ()
              (unless done
                (setq done t)
                (when job
                  (setq gog--process-queue (delq job gog--process-queue)))
                (when load
                  (setcdr load (delq cancel (cdr load))))
                (when timer
                  (cancel-timer timer))
                (dolist (child (list process errors))
                  (when (and child (process-live-p child))
                    (delete-process child)))
                (when (and stdout (buffer-live-p stdout))
                  (kill-buffer stdout))
                (when (and stderr (buffer-live-p stderr))
                  (kill-buffer stderr))
                (when started
                  (setq started nil)
                  (setq gog--process-running (max 0 (1- gog--process-running)))
                  (gog--drain-process-queue))))
            (finish (&rest _)
              (when (and process (not done)
                         (not (process-live-p process))
                         (not (process-live-p errors)))
                (let ((status (process-status process))
                      (code (process-exit-status process))
                      (output (with-current-buffer stdout (buffer-string)))
                      (diagnostic (with-current-buffer stderr (buffer-string))))
                  (cleanup)
                  (if (and (eq status 'exit) (zerop code))
                      (funcall resolve output)
                    (funcall reject
                             (list 'vow-process-failed command status code diagnostic output))))))
            (expire ()
              (unless done
                (cleanup)
                (funcall reject
                         (list 'gog-error (format "gog timed out after %s seconds" timeout)
                               nil 'timeout))))
            (start ()
              (unless done
                (let ((default-directory dir))
                  (setq started t)
                  (cl-incf gog--process-running)
                  (setq stdout (generate-new-buffer " *gog stdout*"))
                  (setq stderr (generate-new-buffer " *gog stderr*"))
                  (condition-case err
                      (progn
                        (setq errors (make-pipe-process :name "gog stderr" :buffer stderr
                                                        :noquery t :coding 'utf-8-unix
                                                        :sentinel #'finish))
                        (setq process (make-process :name "gog" :command command
                                                    :buffer stdout :stderr errors
                                                    :connection-type 'pipe :noquery t
                                                    :coding 'utf-8-unix :sentinel #'finish))
                        (when (and (numberp timeout) (> timeout 0))
                          (setq timer (run-at-time timeout nil #'expire)))
                        (finish))
                    (file-missing
                     (cleanup)
                     (funcall reject
                              (list 'gog-error
                                    (format "%s was not found; install gog or customize `gog-program'"
                                            (car command))
                                    nil 'program-not-found)))
                    (error
                     (cleanup)
                     (funcall reject err)))))))
         (when load
           (setq cancel
                 (lambda ()
                   (unless done
                     (cleanup)
                     (funcall reject '(vow-buffer-killed)))))
           (push cancel (cdr load)))
         (setq job #'start)
         (setq gog--process-queue (nconc gog--process-queue (list job)))
         (gog--drain-process-queue))))))

(defun gog--wait-cancellable (thunk)
  "Call THUNK and wait synchronously for its vow to settle.
Cancel any started gog processes if the wait does not complete."
  (let* ((load (list 'sync-load))
         (gog--process-load load)
         vow settled)
    (unwind-protect
        (progn
          (setq vow (funcall thunk))
          (prog1 (vow-wait vow gog-process-timeout)
            (setq settled t)))
      (unless settled
        (when (vow-p vow)
          (vow-catch vow #'ignore))
        (dolist (cancel (copy-sequence (cdr load)))
          (funcall cancel))))))

(defun gog--run (empty-ok account args)
  "Run gog for ACCOUNT with ARGS and return a vow for the parsed JSON.
When EMPTY-OK is non-nil, exit code 3 fulfills the vow with nil."
  (let ((default-directory (gog--local-directory)))
    (vow-then (gog--process (cons gog-program (gog--arguments account args)))
              #'gog--decode-response
              (lambda (reason)
                (pcase reason
                  ((or `(gog-error . ,_) `(vow-buffer-killed . ,_)) (vow-rejected reason))
                  ((and `(vow-process-failed ,_command exit 3 . ,_) (guard empty-ok)) nil)
                  (_ (vow-rejected (cons 'gog-error (gog--error-data reason)))))))))

(defun gog-run (account &rest args)
  "Run gog for ACCOUNT with ARGS and return a vow for the parsed JSON.
ACCOUNT is an alias or an email address, or nil.  `--gmail-no-send',
`--json' and `--no-input' are added.  Failures reject the vow with a
`gog-error' whose data is (MESSAGE CODE CLASS)."
  (gog--run nil account args))

(defun gog-run-read (account &rest args)
  "Run a read-only gog command for ACCOUNT with ARGS.
Like `gog-run', except an exit with code 3 (no results) fulfills the
vow with nil."
  (gog--run t account args))

(defun gog-error-message (reason)
  "Return a one-line message for the rejection REASON of a gog call."
  (pcase reason
    (`(gog-error ,message ,code . ,_)
     (concat message
             (pcase code
               (4 "  (authorize again with `gog auth add <email>')")
               (10 "  (set up the OAuth client with `gog auth credentials')")
               (_ ""))))
    (`(vow-buffer-killed . ,_) "buffer was killed")
    (`(,symbol . ,data) (error-message-string (cons symbol data)))
    (_ (format "%S" reason))))

(defun gog-report (reason)
  "Show the rejection REASON of a gog call in the echo area."
  (unless (eq (car-safe reason) 'vow-buffer-killed)
    (message "gog: %s" (gog-error-message reason))))

(defun gog-with-text-file (text function)
  "Write TEXT to a private temporary file and call FUNCTION with its name.
FUNCTION returns a vow.  The file is deleted when the vow settles."
  (let ((file (with-file-modes #o600 (make-temp-file "gog-")))
        (started nil))
    (unwind-protect
        (prog1
            (progn
              (with-file-modes #o600
                (let ((coding-system-for-write 'utf-8-unix))
                  (with-temp-file file
                    (insert text)))
                (set-file-modes file #o600 'nofollow))
              (vow-finally (funcall function file)
                           (lambda () (ignore-errors (delete-file file)))))
          (setq started t))
      (unless started
        (ignore-errors (delete-file file))))))


;;; Accounts

(defun gog-account-list ()
  "Return a vow for the accounts to read.
The value is `gog-accounts', or the email addresses of every account
that gog has authorized."
  (if gog-accounts
      (vow-resolved gog-accounts)
    (vow-then (gog-run-read nil "auth" "list")
              (lambda (json)
                (let ((accounts (delq nil
                                      (mapcar (lambda (account) (alist-get 'email account))
                                              (alist-get 'accounts json)))))
                  (unless accounts
                    (signal 'gog-error
                            '("No accounts are authorized; run `gog auth add <email>'"
                              nil no-accounts)))
                  accounts)))))

(defun gog--load-accounts (buffer function &optional error-function)
  "Call FUNCTION in BUFFER with its accounts when they are ready.
When loading fails and ERROR-FUNCTION is non-nil, call it with the
rejection reason in BUFFER before reporting the error."
  (with-current-buffer buffer
    (let* ((load (gog--begin-load))
           (gog--process-load load))
      (vow-then (gog-account-list)
                (lambda (accounts)
                  (when (gog--current-load-p buffer load)
                    (with-current-buffer buffer
                      (funcall function accounts))))
                (lambda (reason)
                  (when (gog--current-load-p buffer load)
                    (when error-function
                      (with-current-buffer buffer
                        (funcall error-function reason)))
                    (gog-report reason)))))))

(defun gog-load-aliases ()
  "Return a vow that reads the gog aliases into `gog--aliases'."
  (if gog--aliases
      (vow-resolved gog--aliases)
    (vow-then (gog-run-read nil "auth" "alias" "list")
              (lambda (json)
                (setq gog--aliases
                      (or (mapcar (lambda (pair)
                                    (cons (cdr pair) (symbol-name (car pair))))
                                  (alist-get 'aliases json))
                          t)))
              ;; Alias labels are optional.  A failed lookup can be retried.
              (lambda (_) nil))))

(defun gog-account-label (account)
  "Return a short label for ACCOUNT, its gog alias when it has one."
  (or (and (consp gog--aliases) (cdr (assoc account gog--aliases)))
      account))

(defun gog--read-account (known)
  "Choose from KNOWN accounts, discovering them when KNOWN is nil."
  (let* ((accounts (gog--wait-cancellable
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

(defun gog-run-all (accounts &rest args)
  "Run gog with ARGS for each of ACCOUNTS at once.
Return a vow for a list of (ACCOUNT . RESULT) in the order of
ACCOUNTS.  RESULT is the parsed JSON, or (gog-error MESSAGE CODE
CLASS) when the run for that account failed."
  (vow-all
   (mapcar (lambda (account)
             (vow-then (apply #'gog-run-read account args)
                       (lambda (json) (cons account json))
                       (lambda (reason)
                         (cons account
                               (if (eq (car-safe reason) 'gog-error)
                                   reason
                                 (cons 'gog-error (gog--error-data reason)))))))
           accounts)))

(defun gog-result-error-p (result)
  "Return non-nil if RESULT from `gog-run-all' is an error."
  (eq (car-safe result) 'gog-error))


(defun gog-help-hint (map)
  "Return a short hint for the help key of the keymap MAP.
The hint names \"?\" when MAP binds it to `describe-mode'."
  (propertize (if (eq (keymap-lookup (symbol-value map) "?") 'describe-mode)
                  (substitute-command-keys "\\`?' help")
                (substitute-command-keys
                 (format "\\<%s>\\[describe-mode] help" map)))
              'face 'shadow))


;;; Time

(defun gog-parse-time (string)
  "Return the Lisp time of the ISO 8601 STRING, or nil."
  (and (stringp string)
       (not (string-empty-p string))
       (ignore-errors (parse-iso8601-time-string string))))

(defvar gog-mail--labels)
(defvar gog-calendar--calendars)

(defun gog-clear-caches (&optional accounts)
  "Clear cached aliases, labels and calendars for ACCOUNTS (or all accounts)."
  (setq gog--aliases nil)
  (when (boundp 'gog-mail--labels)
    (setq gog-mail--labels
          (and accounts
               (seq-remove (lambda (entry) (member (car entry) accounts))
                           gog-mail--labels))))
  (when (boundp 'gog-calendar--calendars)
    (setq gog-calendar--calendars
          (and accounts
               (seq-remove (lambda (entry) (member (car entry) accounts))
                           gog-calendar--calendars)))))


;;; Public entry points

(autoload 'gog-mail "gog-mail"
  "Search the Gmail threads of every account for QUERY and list them." t)
(autoload 'gog-mail-compose "gog-mail"
  "Write a new message from ACCOUNT and save it as a draft." t)
(autoload 'gog-mail-bookmark-jump "gog-mail"
  "Rerun the search of BOOKMARK.")
(autoload 'gog-mail-show-bookmark-jump "gog-mail"
  "Open the thread of BOOKMARK.")
(autoload 'gog-calendar "gog-calendar"
  "List the events of every calendar of every account." t)
(autoload 'gog-calendar-create-event "gog-calendar"
  "Create an event SUMMARY of ACCOUNT from START to END." t)
(autoload 'gog-calendar-bookmark-jump "gog-calendar"
  "Open the calendar on this week.")
(autoload 'gog-dashboard "gog-dashboard"
  "Show the unread threads and the events of today and tomorrow." t)
(autoload 'gog-dashboard-bookmark-jump "gog-dashboard"
  "Open the dashboard.")

(provide 'gog)

;;; gog.el ends here
