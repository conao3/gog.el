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

;; This file loads every mail feature of gog:
;;
;; - gog-mail-core.el: the threads that the mail buffers share.
;; - gog-mail-search.el: `gog-mail', the list of threads.
;; - gog-mail-show.el: the messages of one thread.
;; - gog-mail-draft.el: new messages, replies and forwards.

;;; Code:

(require 'gog-mail-core)
(require 'gog-mail-search)
(require 'gog-mail-show)
(require 'gog-mail-draft)

(provide 'gog-mail)

;;; gog-mail.el ends here
