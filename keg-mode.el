;;; keg-mode.el --- Major mode for editing Keg files  -*- lexical-binding: t; -*-

;; Copyright (C) 2020 Naoya Yamashita

;; Author: Naoya Yamashita <conao3@gmail.com>
;; Keywords: convenience
;; URL: https://github.com/conao3/keg.el
;; Package-Requires: ((emacs "24.4"))
;; Version: 0.0.1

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

;; Major mode for editing Keg files.

;;; Code:

(require 'lisp-mode)

(defvar keg-lisp-mode-symbol-regexp "\\(?:\\sw\\|\\s_\\|\\\\.\\)+"
  "Lisp symbol regexp.
This variable defined as backward compatibility.
Original variable is `lisp-mode-symbol-regexp'.")

(defconst keg-mode--section-regexp
  (regexp-opt '("source" "package" "dev-dependency" "disable-lint" "script")
              'symbols)
  "Match Keg section names.")

(defconst keg-mode--archive-regexp
  (regexp-opt '("gnu" "org" "melpa" "nongnu" "celpa") 'symbols)
  "Match built-in archive names.")

(defun keg-mode--match-section-or-archive (regexp archive limit)
  "Match REGEXP before LIMIT at a section head or, if ARCHIVE, in source."
  (let (found)
    (while (and (not found) (re-search-forward regexp limit t))
      (setq found
            (save-excursion
              (save-match-data
                (let* ((start (match-beginning 0))
                       (state (syntax-ppss start)))
                  (when (and (= (car state) 1)
                             (not (nth 3 state))
                             (not (nth 4 state)))
                    (goto-char (1+ (nth 1 state)))
                    (forward-comment (point-max))
                    (if archive
                        (and (< (point) start) (looking-at "source\\_>"))
                      (= (point) start))))))))
    found))

(defun keg-mode--match-section (limit)
  "Match a top-level section name before LIMIT."
  (keg-mode--match-section-or-archive keg-mode--section-regexp nil limit))

(defun keg-mode--match-archive (limit)
  "Match a built-in archive name inside a source section before LIMIT."
  (keg-mode--match-section-or-archive keg-mode--archive-regexp t limit))

(defvar keg-mode-font-lock-keywords
  `((keg-mode--match-section . font-lock-keyword-face)
    (keg-mode--match-archive . font-lock-variable-name-face)
    (,(concat "\\_<:" keg-lisp-mode-symbol-regexp "\\_>")
     (0 font-lock-builtin-face))))

;;;###autoload
(define-derived-mode keg-mode prog-mode "Keg"
  "Major mode for editing Keg files."
  (lisp-mode-variables t nil t)
  (setq font-lock-defaults '(keg-mode-font-lock-keywords)))

;;;###autoload
(add-to-list 'auto-mode-alist '("/Keg\\'" . keg-mode))

(provide 'keg-mode)
;;; keg-mode.el ends here
