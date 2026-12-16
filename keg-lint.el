;;; keg-lint.el --- Linter included by keg           -*- lexical-binding: t; -*-

;; Copyright (C) 2021  Naoya Yamashita, ROCKTAKEY

;; Author: Naoya Yamashita <conao3@gmail.com>
;; Author: ROCKTAKEY <rocktakey@gmail.com>

;; This program is free software; you can redistribute it and/or modify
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

;; Independent linter included by keg.

;;; Code:

(require 'package)
(require 'bytecomp)

(declare-function package-lint-batch-and-exit-1 "ext:package-lint")

(defvar package-gnupghome-dir)
(defvar checkdoc-diagnostic-buffer)

(defun keg-lint--package-lint-batch ()
  "Run `package-lint' for files specified CLI arguments."
  (unless noninteractive
    (error "`keg-lint--package-lint-batch' is to be used only with --batch"))

  (setq user-emacs-directory (or (getenv "KEGLINTUSEREMACSDIRECTORY") user-emacs-directory))
  (setq package-user-dir (or (getenv "KEGLINTPACKAGEUSERDIR") package-user-dir))
  (setq package-archives (or (read (or (getenv "KEGLINTPACKAGEARCHIVES") "nil")) package-archives))
  (setq package-gnupghome-dir (expand-file-name "gnupg" package-user-dir))
  (package-initialize)
  (prog1 'package-lint
    (require 'package-lint)
    (defvar package-lint-main-file)
    (setq package-lint-main-file (when (< 1 (length command-line-args-left))
                                   (car command-line-args-left))))

  (let ((success (package-lint-batch-and-exit-1 command-line-args-left)))
    (kill-emacs (if success 0 1))))

(defun keg-lint--byte-compile-batch ()
  "Run `byte-compile-file' for files specified CLI arguments."
  (unless noninteractive
    (error "`keg-lint--byte-compile-batch' is to be used only with --batch"))

  (let* ((code 0)
         (output-dir (make-temp-file "keg-lint-" t))
         (byte-compile-dest-file-function
          (lambda (_file) (expand-file-name "lint.elc" output-dir))))
    (unwind-protect
        (dolist (file command-line-args-left)
          (when (get-buffer "*Compile-Log*")
            (kill-buffer "*Compile-Log*"))
          (unless (and (byte-compile-file file)
                       (with-current-buffer (get-buffer-create "*Compile-Log*")
                         (<= (buffer-size) 3)))
            (setq code 1)))
      (delete-directory output-dir t))
    (kill-emacs code)))

(defun keg-lint--checkdoc-batch ()
  "Run `checkdoc' for files specified CLI arguments."
  (unless noninteractive
    (error "`keg-lint--checkdoc-batch' is to be used only with --batch"))
  (require 'checkdoc)
  (let ((checkdoc-diagnostic-buffer (generate-new-buffer-name " *keg-checkdoc*")))
    (dolist (file command-line-args-left)
      (with-current-buffer (find-file-noselect file)
        (checkdoc-current-buffer t)))
    (let ((failed
           (and (get-buffer checkdoc-diagnostic-buffer)
                (with-current-buffer checkdoc-diagnostic-buffer
                  (save-excursion
                    (goto-char (point-min))
                    (re-search-forward "^[^\n]+:[0-9]+:" nil t))))))
      (when failed
        (with-current-buffer checkdoc-diagnostic-buffer
          (princ (buffer-string))))
      (kill-emacs (if failed 1 0)))))

(provide 'keg-lint)
;;; keg-lint.el ends here
