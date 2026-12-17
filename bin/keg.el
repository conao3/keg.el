;;; keg.el --- Command-line entry point  -*- lexical-binding: t; -*-

;; Copyright (C) 2020  Naoya Yamashita

;; Author: Naoya Yamashita <conao3@gmail.com>
;; URL: https://github.com/conao3/keg.el

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <http://www.gnu.org/licenses/>.

;;; Commentary:

;; Entry point loaded by the Keg shell launcher.

;;; Code:

(setq debug-on-error (equal (getenv "KEGDEBUG") "1"))
(when (string= "--" (car command-line-args-left))
  (pop command-line-args-left))

(condition-case err
    (progn
      ;; Load this copy of Keg without adding it to the project's load-path.
      (let ((load-path load-path))
        (add-to-list 'load-path
                     (expand-file-name "../" (file-name-directory (file-truename load-file-name))))
        (require 'keg))
      (keg-command))
  ((debug error)
   (message "keg: %s" (error-message-string err))
   (kill-emacs 1)))

;;; keg.el ends here
