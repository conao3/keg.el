;;; keg-tests.el --- Test definitions for keg  -*- lexical-binding: t; -*-

;; Copyright (C) 2019  Naoya Yamashita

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

;; Test definitions for `keg'.


;;; Code:

(require 'cl-lib)
(require 'cort)
(require 'keg)

(defvar eshell-directory-name)

(defsubst keg-tests--string-trim-right (string &optional regexp)
  "Trim STRING of trailing string matching REGEXP.

REGEXP defaults to  \"[ \\t\\n\\r]+\"."
  (let ((i (string-match-p (concat "\\(?:" (or regexp "[ \t\n\r]+") "\\)\\'")
                           string)))
    (if i (substring string 0 i) string)))

(defmacro cort-deftest-with-shell-command (name form)
  "Return `cort-deftest' compare with `string=' for NAME, FORM.

  (cort-deftest-with-shell-command keg/subcommand-help
    '((\"keg version\"
       \"Keg 0.0.1 running on Emacs 26.3\")
      (\"keg files\"
       \"keg-ansi.el\\nkeg-mode.el\\nkeg.el\")))

  => (cort-deftest keg/subcommand-help
       '((:string= \"Keg 0.0.1 running on Emacs 26.3\"
                   (string-trim-right
                    (shell-command-to-string \"keg version\")))
         (:string= \"keg-ansi.el\\nkeg-mode.el\\nkeg.el\"
                   (string-trim-right
                    (shell-command-to-string \"keg files\")))))"
(declare (indent 1))
  `(cort-deftest ,name
     ',(apply #'nconc
              (mapcar (lambda (elm)
                        (mapcar
                         (lambda (regexp)
                           `(:string-match-p
                             ,regexp
                             (keg-tests--string-trim-right (shell-command-to-string ,(car elm)))))
                         (cdr elm)))
                      (cadr form)))))

(cort-deftest-with-shell-command keg/subcommand-simple
  '(("./bin/keg version"
     "Keg [0-9.]+ running on Emacs [0-9.]+")
    ("./bin/keg help"
     "USAGE: keg \\[SUBCOMMAND\\] \\[OPTIONS\\.\\.\\.\\]$"
     "^ build \\[PACKAGE\\]$"
     "^ clean$"
     "^ clean-elc \\[PACKAGE\\]$"
     "^ debug$"
     "^ elisp-files \\[PACKAGE\\]$"
     "^ emacs \\[ARGS\\.\\.\\.\\]$"
     "^ eval \\[SEXP\\]$"
     "^ exec COMMAND \\[ARGS\\.\\.\\.\\]$"
     "^ files \\[PACKAGE\\]$"
     "^ help \\[SUBCOMMAND\\]$"
     "^ info \\[PACKAGE\\]$"
     "^ init$"
     "^ install \\[--frozen | PACKAGES\\.\\.\\.\\]$"
     "^ lint \\[PACKAGE\\]$"
     "^ `?load-path'?$"                 ; Symbol is automatically quoted on Emacs 24.5>=.
     "^ lock$"
     "^ run SCRIPT$"
     "^ validate$"
     "^ version$")))

(cort-deftest-generate keg/ansi-cl-macrolet :macroexpand
  '(
    ;; With 1 argument
    ((keg-ansi--cl-macrolet
         ((macro-1-arg (arg1) `(let ((x 1)) ,arg1)))
       (macro-1-arg x))
     (let ((x 1)) x))
    ((keg-ansi--cl-macrolet
         ((macro-1-arg (arg1) (message "Expand") `(let ((x 1)) ,arg1)))
       (macro-1-arg x))
     (let ((x 1)) x))

    ;;With &rest arguments
    ((keg-ansi--cl-macrolet
         ((macro-&rest-args (arg1 &rest args) `(let ((x 1)) ,arg1 ,@args)))
       (macro-&rest-args x 1 (2 3) 4))
     (let ((x 1)) x 1 (2 3) 4))
    ((keg-ansi--cl-macrolet
         ((macro-&rest-args (arg1 &rest args) (message "Expand") `(let ((x 1)) ,arg1 ,@args)))
       (macro-&rest-args x 1 (2 3) 4))
     (let ((x 1)) x 1 (2 3) 4))
    ((keg-ansi--cl-macrolet
         ((macro-&rest-args (arg1 &rest args) `(let ((x 1)) ,arg1 ,@args)))
       (macro-&rest-args x [1] (2 3) 4))
     (let ((x 1)) x [1] (2 3) 4))
    ((keg-ansi--cl-macrolet
         ((macro-&rest-args (arg1 &rest args) (message "Expand") `(let ((x 1)) ,arg1 ,@args)))
       (macro-&rest-args x [1] (2 3) 4))
     (let ((x 1)) x [1] (2 3) 4))

    ;; With 1 &optional argument
    ((keg-ansi--cl-macrolet
         ((macro-1-optional-arg (arg1 &optional arg2) `(let ((x 1)) ,arg1 ,arg2)))
       (macro-1-optional-arg x))
     (let ((x 1)) x nil))
    ((keg-ansi--cl-macrolet
         ((macro-1-optional-arg (arg1 &optional arg2) `(let ((x 1)) ,arg1 ,arg2)))
       (macro-1-optional-arg x 1))
     (let ((x 1)) x 1))

    ;; With 2 &optional arguments
    ((keg-ansi--cl-macrolet
         ((macro-2-optional-args (arg1 &optional arg2 arg3) `(let ((x 1)) ,arg1 ,arg2 ,arg3)))
       (macro-2-optional-args x))
     (let ((x 1)) x nil nil))
    ((keg-ansi--cl-macrolet
         ((macro-2-optional-args (arg1 &optional arg2 arg3) `(let ((x 1)) ,arg1 ,arg2 ,arg3)))
       (macro-2-optional-args x 2))
     (let ((x 1)) x 2 nil))
    ((keg-ansi--cl-macrolet
         ((macro-2-optional-args (arg1 &optional arg2 arg3) `(let ((x 1)) ,arg1 ,arg2 ,arg3)))
       (macro-2-optional-args x 2 3))
     (let ((x 1)) x 2 3))

    ;; With multiple bindings
    ((keg-ansi--cl-macrolet
         ((macro-1-arg (arg1) `(let ((x 1)) ,arg1))
          (macro-&rest-args (arg1 &rest args) `(let ((x 1)) ,arg1 ,@args)))
       (macro-1-arg x)
       (macro-&rest-args x 1 2))
     (progn
       (let ((x 1)) x)
       (let ((x 1)) x 1 2)))))

(cort-deftest-generate keg/with-keg-ansi :string=
  '(((with-keg-ansi
      (red "foo"))
     (keg-ansi 'red "foo"))
    ((with-keg-ansi
      (blue "foo"))
     (keg-ansi 'blue "foo"))
    ((with-keg-ansi
      (red "foo")
      (blue "bar"))
     (concat (keg-ansi 'red "foo")
             (keg-ansi 'blue "bar")))
    ((with-keg-ansi
      (red "foo")
      (blue "bar")
      (green "baz"))
     (concat (keg-ansi 'red "foo")
             (keg-ansi 'blue "bar")
             (keg-ansi 'green "baz")))))

(cort-deftest-generate keg/build--package-archives :equal
  '(((let ((keg-archives '((gnu . "https://example.test/packages/"))))
       (keg-build--package-archives '(gnu)))
     '(("gnu" . "https://example.test/packages/")))
    ((keg-build--package-archives
      '((gnu . "http://elpa.zilongshanren.com/gnu/")))
     '(("gnu" . "http://elpa.zilongshanren.com/gnu/")))
    ((keg-build--package-archives
      '("http://elpa.zilongshanren.com/gnu/"))
     '(("http://elpa.zilongshanren.com/gnu/" . "http://elpa.zilongshanren.com/gnu/")))
    ((keg-build--package-archives
      '((gnu . "http://elpa.zilongshanren.com/gnu/")
        (melpa . "http://elpa.zilongshanren.com/melpa/")))
     '(("gnu" . "http://elpa.zilongshanren.com/gnu/")
       ("melpa" . "http://elpa.zilongshanren.com/melpa/")))))

(cort-deftest-generate keg/elisp-files :equal
  '(((cl-letf (((symbol-function 'keg-files)
                (lambda (&optional _) '("foo-bar.el" "foo-mode.el" "README.org"))))
       (keg-elisp-files 'foo-mode))
     '("foo-mode.el" "foo-bar.el"))
    ((cl-letf (((symbol-function 'keg-files)
                (lambda (&optional _) '("foo-bar.el" "foo-baz.el"))))
       (keg-elisp-files 'foo-mode))
     '("foo-bar.el" "foo-baz.el"))))

(defun keg-tests--cli (directory &rest args)
  "Run Keg in DIRECTORY with ARGS and return (STATUS . OUTPUT)."
  (let ((default-directory directory))
    (with-temp-buffer
      (let ((status (apply #'call-process "sh" nil t nil
                           (expand-file-name "bin/keg" keg-directory) args)))
        (cons status (buffer-string))))))

(defun keg-tests--cli-matches (directory status pattern &rest args)
  "Check that Keg in DIRECTORY returns STATUS and matches PATTERN for ARGS."
  (let ((result (apply #'keg-tests--cli directory args)))
    (and (equal status (car result)) (not (null (string-match-p pattern (cdr result)))))))

(defun keg-tests--lock-command (status pattern &rest args)
  "Require STATUS and PATTERN from Keg with ARGS in the fixture project."
  (let ((result (apply #'keg-tests--cli default-directory args)))
    (unless (and (equal status (car result)) (string-match-p pattern (cdr result)))
      (error "Unexpected result for keg %S: %S" args result))))

(defun keg-tests--lock ()
  "Exercise locking and frozen installs using an isolated local archive."
  (let* ((root (file-name-as-directory (make-temp-file "keg-lock-" t)))
         (default-directory root)
         (process-environment (copy-sequence process-environment))
         (archive (expand-file-name "archive/"))
         (manifest (format "(source (fixture . %S))\n(package (app))\n%s"
                           archive "(dev-dependency fixture-dev)\n")))
    (setenv "EMACS" (keg-emacs-executable))
    (setenv "KEGINSTALLPACKAGES" "unknown")
    (unwind-protect
        (progn
          (make-directory archive)
          (with-temp-file "Keg" (insert manifest))
          (with-temp-file "app.el"
            (insert ";;; app.el --- App\n;; Package-Requires: ((fixture-app \"1.0\"))\n"))
          (with-temp-file "archive/archive-contents"
            (insert "(1 (fixture-dev . [(2 0) nil \"Dev\" single])\n"
                    "   (fixture-lib . [(1 1) nil \"Library\" single])\n"
                    "   (fixture-app . [(1 0) ((fixture-lib (1 0))) \"App\" single]))"))
          (dolist (spec '((fixture-app "1.0") (fixture-lib "1.1") (fixture-dev "2.0")))
            (let ((name (car spec)) (version (cadr spec)))
              (with-temp-file (format "archive/%s-%s.el" name version)
                (insert (format ";;; %s.el --- Fixture  -*- lexical-binding: t; -*-\n" name)
                        (format ";; Version: %s\n;;; Code:\n(provide '%s)\n" version name)
                        (format ";;; %s.el ends here\n" name)))))
          (keg-tests--lock-command 1 "Missing Keg.lock" "install" "--frozen")
          (keg-tests--lock-command 1 "Usage" "lock" "app")
          (keg-tests--lock-command 1 "Usage" "install" "--frozen" "app")
          (keg-tests--lock-command 0 "Locked 3" "lock")
          (let* ((lock (keg-lock--read))
                 (entries (nthcdr 4 lock))
                 (hash (keg-lock--hash "Keg.lock"))
                 (digest (keg-lock--hash "archive/fixture-lib-1.1.el"))
                 (cache (keg-lock--cache digest)))
            (unless (and (equal (mapcar #'car entries)
                                '(fixture-app fixture-dev fixture-lib))
                         (equal (car (last entries))
                                (list 'fixture-lib "1.1" "fixture" archive 'single nil digest)))
              (error "Unexpected lock entries %S" entries))
            (copy-file "Keg.lock" "original")
            (with-temp-file "Keg.lock"
              (prin1 (butlast lock) (current-buffer)))
            (keg-tests--lock-command 1 "fixture-lib" "install" "--frozen")
            (rename-file "original" "Keg.lock" t)
            (rename-file archive (expand-file-name "offline"))
            (keg-tests--lock-command 0 "Installed 3" "install" "--frozen")
            (dolist (file '("fixture-app-1.0/fixture-app.el" "fixture-lib-1.1/fixture-lib.el"
                            "fixture-dev-2.0/fixture-dev.el"))
              (unless (file-exists-p (expand-file-name file (keg-elpa-dir)))
                (error "Missing installed file %s" file)))
            (rename-file "offline" (directory-file-name archive))
            (keg-tests--lock-command 0 "Locked 3" "lock")
            (unless (equal hash (keg-lock--hash "Keg.lock"))
              (error "Lock changed after installation"))
            (delete-directory (keg-home-dir) t)
            (with-temp-file cache (insert "corrupt"))
            (keg-tests--lock-command 1 "checksum mismatch" "install" "--frozen")
            (when (file-directory-p (keg-elpa-dir))
              (error "Partial installation after checksum failure"))
            (delete-file cache)
            (keg-tests--lock-command 0 "Installed 3" "install" "--frozen")
            (delete-directory archive t)
            (keg-tests--lock-command 1 "Missing cached" "install" "--frozen")
            (keg-tests--lock-command 1 "." "lock")
            (unless (equal hash (keg-lock--hash "Keg.lock"))
              (error "Failed resolution changed the lock"))
            (with-temp-file "Keg" (insert manifest ";; changed\n"))
            (keg-tests--lock-command 1 "differ" "install" "--frozen")
            (with-temp-file "Keg" (insert manifest))
            (with-temp-file "app.el" (insert ";;; app.el --- App\n"))
            (keg-tests--lock-command 1 "differ" "install" "--frozen")
            (with-temp-file "Keg.lock" (insert "(keg-lock 99)"))
            (keg-tests--lock-command 1 "unsupported" "install" "--frozen")
            (with-temp-file "Keg" (insert "(source)\n"))
            (keg-tests--lock-command 0 "Locked 0" "lock")
            (keg-tests--lock-command 0 "Installed 0" "install" "--frozen")
            t))
      (delete-directory root t))))

(cort-deftest-generate keg/lock :equal
  '(((keg-tests--lock) t)))

(defun keg-tests--cli-diagnostics ()
  "Return results for metadata commands and early CLI diagnostics."
  (let* ((directory (file-name-as-directory (make-temp-file "keg-diagnostics-" t)))
         (default-directory directory)
         (process-environment (copy-sequence process-environment)))
    (setenv "EMACS" (keg-emacs-executable))
    (setenv "KEGNOINSTALL" nil)
    (unwind-protect
        (progn
          (make-directory "child")
          (with-temp-file "Keg"
            (insert ";; First line\n(package (sample (recipe . (sample :files (\"sample*.el\"))))\n"
                    "         (missing))\n"
                    "(script (empty) (other (write-region \"ran\" nil \"ran\")))\n"
                    ";; No final newline."))
          (with-temp-file "sample.el"
            (insert ";;; sample.el --- Sample\n;; Package-Requires: ((emacs \"24.1\"))\n"))
          (with-temp-file "sample%extra.el")
          (let* ((child (expand-file-name "child/" directory))
                 (results
                  (list (keg-tests--cli-matches child 0 "^USAGE: keg elisp-files \\[PACKAGE\\]$"
                                                "--help" "elisp-files")
                        (keg-tests--cli-matches child 0 "^Keg .* running on Emacs" "--version")
                        (keg-tests--cli-matches child 0 "^Valid Keg file: .*Keg$" "validate")
                        (keg-tests--cli-matches child 0 "^ Package: sample$" "info" "sample")
                        (keg-tests--cli-matches child 0 "^sample%extra.el$" "files" "sample")
                        (keg-tests--cli-matches child 1 "^keg: Usage: keg build" "build" "sample" "extra")
                        (keg-tests--cli-matches child 1 "Package nil is not defined" "lint" "nil")
                        (keg-tests--cli-matches child 1 "Subcommand .*unknown.* is not defined" "unknown")
                        (keg-tests--cli-matches child 1 "expects exactly 1" "run")
                        (zerop (car (keg-tests--cli child "run" "empty")))
                        (not (file-exists-p "ran"))
                        (not (file-exists-p ".keg"))
                        (let ((default-directory child))
                          (equal (sort (keg-files "sample") #'string<)
                                 '("sample%extra.el" "sample.el"))))))
            (with-temp-file "Keg"
              (insert "(package (sample))\n\n(unknown value)\n"))
            (setq results (append results
                                  (list (keg-tests--cli-matches child 1 "Keg:3: Unknown Keg section" "validate")
                                        (equal (keg-packages) '(sample)))))
            (with-temp-file "Keg"
              (insert ";; First line\n(package (sample)"))
            (append results
                    (list (keg-tests--cli-matches child 1 "^keg: .*Keg:2:" "validate")
                          (keg-tests--cli-matches child 1 "^keg: .*Keg:2:" "files")))))
      (delete-directory directory t))))

(cort-deftest-generate keg/cli-diagnostics :equal
  '(((keg-tests--cli-diagnostics)
     '(t t t t t t t t t t t t t t t t t))))

(defun keg-tests--local-dependencies ()
  "Resolve a local sibling and its transitive requirement without an archive."
  (let* ((directory (file-name-as-directory (make-temp-file "keg-local-" t)))
         (default-directory directory)
         (process-environment (copy-sequence process-environment)))
    (setenv "EMACS" (keg-emacs-executable))
    (setenv "KEGINSTALLPACKAGES" nil)
    (unwind-protect
        (progn
          (with-temp-file "Keg"
            (insert "(package (app) (sibling))\n(dev-dependency sibling)\n"))
          (with-temp-file "app.el"
            (insert ";;; app.el --- Test package\n;; Version: 1.0\n"
                    ";; Package-Requires: ((sibling \"1.2\"))\n"))
          (with-temp-file "sibling.el"
            (insert ";;; sibling.el --- Local dependency\n;; Version: 1.2\n"
                    ";; Package-Requires: ((app \"1.0\") (emacs \"24.1\"))\n"))
          (let ((resolved (keg-build--external-requirements '((sibling (1 2)))))
                (installed (keg-tests--cli-matches directory 0 "All dependencies already satisfied"
                                                    "install" "app"))
                (no-local-elpa
                 (not (file-expand-wildcards
                       (expand-file-name (format ".keg/%s/elpa/sibling-*" emacs-version)
                                         directory)))))
            (with-temp-file "sibling.el"
              (insert ";;; sibling.el --- Local dependency\n;; Package-Version: 1.1\n"))
            (list resolved installed no-local-elpa
                  (keg-tests--cli-matches directory 1 "version 1.1; version 1.2 or newer is required"
                                          "install" "app"))))
      (delete-directory directory t))))

(cort-deftest-generate keg/local-dependencies :equal
  '(((keg-tests--local-dependencies) '(((emacs (24 1))) t t t))))

(defun keg-tests--checkdoc-failure ()
  "Return whether the checkdoc-only linter fails for a bad docstring."
  (let* ((directory (file-name-as-directory (make-temp-file "keg-checkdoc-" t)))
         (default-directory directory)
         (process-environment (copy-sequence process-environment)))
    (setenv "EMACS" (keg-emacs-executable))
    (setenv "KEGNOINSTALL" "t")
    (unwind-protect
        (progn
          (with-temp-file "Keg"
            (insert "(package (example))\n(disable-lint package-lint byte-compile)\n"))
          (with-temp-file "example.el"
            (insert ";;; example.el --- Example\n\n;;; Commentary:\n\n;;; Code:\n\n"
                    "(defun example () \"bad sentence\" nil)\n"
                    "(provide 'example)\n\n;;; example.el ends here\n"))
          (keg-tests--cli-matches directory 1 "checkdoc-batch" "lint" "example"))
      (delete-directory directory t))))

(cort-deftest-generate keg/checkdoc-failure :equal
  '(((keg-tests--checkdoc-failure) t)))

(defun keg-tests--cli-round-trip ()
  "Check CLI statuses, selected recipes, and lint output isolation."
  (let* ((directory (file-name-as-directory (make-temp-file "keg test " t)))
         (default-directory directory)
         (process-environment (copy-sequence process-environment)))
    (setenv "EMACS" (keg-emacs-executable))
    (setenv "KEGNOINSTALL" nil)
    (setenv "KEGINSTALLPACKAGES" nil)
    (unwind-protect
        (progn
          (with-temp-file "Keg"
            (insert "(package (sample (recipe . (sample :files (\"sample.el\"))))\n"
                    "         (other (recipe . (other :files (\"extra/*.el\")))))\n"
                    "(disable-lint package-lint checkdoc)\n"
                    "(script (post-exec (princ \"post-exec ran\\n\")))\n"
                    ";; No final newline."))
          (with-temp-file "sample.el"
            (insert ";;; sample.el --- Test package  -*- lexical-binding: t; -*-\n"
                    ";; Package-Requires: ((emacs \"24.1\"))\n\n"
                    "(provide 'sample)\n"))
          (with-temp-file "ignored.el"
            (insert "("))
          (let* ((version (keg-tests--cli directory "version"))
                 (build (keg-tests--cli directory "build" "sample"))
                 (artifact (with-temp-buffer
                             (insert-file-contents-literally "sample.elc")
                             (buffer-string)))
                 (lint (keg-tests--cli directory "lint" "sample"))
                 (lint-preserves-build
                  (with-temp-buffer
                    (insert-file-contents-literally "sample.elc")
                    (equal artifact (buffer-string)))))
            (setenv "KEGNOINSTALL" "t")
            (setenv "SHELL" (expand-file-name "missing-shell" directory))
            (make-directory "subdirectory")
            (let* ((exec (keg-tests--cli (expand-file-name "subdirectory/" directory) "exec" "emacs" "-Q" "--batch"
                                        "--eval" "(require 'sample)"))
                   (failed-exec (keg-tests--cli directory "exec" "sh" "-c" "exit 7"))
                   (failed-clean (keg-tests--cli directory "clean-elc" "unknown"))
                   (unknown-preserves-build (file-exists-p "sample.elc")))
              (with-temp-file "sample.el"
                (insert ";;; sample.el --- Bad input  -*- lexical-binding: t; -*-\n("))
              (let ((bad-build (keg-tests--cli directory "build" "sample")))
                (make-directory "extra")
                (with-temp-file "extra/other.el" (insert "(provide 'other)\n"))
                (with-temp-file "extra/other.elc" (insert "generated"))
                (let* ((clean (keg-tests--cli directory "clean"))
                       (clean-again (keg-tests--cli directory "clean")))
                  (list (car version)
                        (not (string-match-p "lexical-binding" (cdr version)))
                        (car build) (car lint) lint-preserves-build
                        (car exec) (not (null (string-match-p "^post-exec ran" (cdr exec))))
                        (car failed-exec)
                        (not (string-match-p "^post-exec ran" (cdr failed-exec)))
                        (not (zerop (car failed-clean))) unknown-preserves-build
                        (car bad-build) (car clean) (car clean-again)
                        (file-exists-p "sample.elc")
                        (file-exists-p "extra/other.elc")))))))
      (delete-directory directory t))))

(cort-deftest-generate keg/cli-round-trip :equal
  '(((keg-tests--cli-round-trip)
     '(0 t 0 0 t 0 t 7 t t t 1 0 0 nil nil))))

(defun keg-tests--shell-output ()
  "Return the status and output of a command that exits before Keg waits."
  (let* ((start (symbol-function 'keg-start-process))
         status
         (output
          (with-output-to-string
            (cl-letf (((symbol-function 'keg-start-process)
                       (lambda (&rest command)
                         (prog1 (apply start command)
                           ;; Block without reading output from the process.
                           (call-process "sleep" nil nil nil "0.5")))))
              (setq status (keg-shell '("sh" "-c" "echo forwarded; exit 7")))))))
    (list status (not (null (string-match-p "^forwarded" output))))))

(cort-deftest-generate keg/shell-output :equal
  '(((keg-tests--shell-output) '(7 t))))

(defun keg-tests--command-lookup ()
  "Return statuses of commands found by relative path and by a script's PATH."
  (let* ((directory (file-name-as-directory (make-temp-file "keg lookup " t)))
         (default-directory directory)
         (process-environment (copy-sequence process-environment)))
    (setenv "EMACS" (keg-emacs-executable))
    (setenv "KEGNOINSTALL" "t")
    (unwind-protect
        (progn
          (make-directory "scripts")
          (with-temp-file "Keg"
            (insert "(package (sample))\n"
                    "(script (relative (keg-shell '(\"scripts/keg-tests-command\")))\n"
                    "        (path (setenv \"PATH\" (concat default-directory \"scripts:\" (getenv \"PATH\")))\n"
                    "              (keg-shell '(\"keg-tests-command\"))))\n"))
          (with-temp-file "scripts/keg-tests-command"
            (insert "#!/bin/sh\nexit 5\n"))
          (set-file-modes "scripts/keg-tests-command" 493)
          (list (car (keg-tests--cli directory "exec" "./scripts/keg-tests-command"))
                (car (keg-tests--cli directory "exec" "scripts/keg-tests-command"))
                (car (keg-tests--cli directory "run" "relative"))
                (car (keg-tests--cli directory "run" "path"))))
      (delete-directory directory t))))

(cort-deftest-generate keg/command-lookup :equal
  '(((keg-tests--command-lookup) '(5 5 5 5))))

(cort-deftest-generate keg/resolve-versions :equal
  '(((let (result)
       (cl-letf (((symbol-function 'keg-build--package-archives) #'ignore)
                 ((symbol-function 'package-compute-transaction)
                  (lambda (_packages requirements)
                    (setq result requirements)
                    nil))
                 ((symbol-function 'package-download-transaction) #'ignore))
         (keg-build--resolve-dependency
          '((example (0)) (another (1)) (example (2 1)) (example (1))))
         result))
     '((example (2 1)) (another (1))))))

(cort-deftest-generate keg/keep-running-tool-on-install :equal
  '(((let* ((keg-directory "/tool/")
            (tool-entry '("/tool/keg.el" (provide . keg)))
            (package-entry '("/other/package.el" (provide . package)))
            (new-entry '("/elpa/another.el" (provide . another)))
            (load-history (list tool-entry package-entry))
            visible-history)
       (cl-letf (((symbol-function 'package-download-transaction)
                  (lambda (_transaction)
                    (setq visible-history load-history)
                    (push new-entry load-history))))
         (keg-build--download-transaction '(keg)))
       (list (equal visible-history (list package-entry))
             (not (null (memq tool-entry load-history)))
             (not (null (memq new-entry load-history)))))
     '(t t t))))

(defun keg-tests--init ()
  "Check init creates a configuration and refuses to overwrite it."
  (let* ((parent (make-temp-file "keg-init-" t))
         (default-directory (file-name-as-directory (expand-file-name "demo.el" parent))))
    (unwind-protect
        (progn
          (make-directory default-directory)
          (let ((created (keg-tests--cli default-directory "init"))
                (rerun (keg-tests--cli default-directory "init")))
            (list (car created)
                  (car rerun)
                  (keg-packages)
                  (keg-file-read-section 'devs))))
      (delete-directory parent t))))

(cort-deftest-generate keg/init :equal
  '(((keg-tests--init) '(0 1 (demo) (cort)))))

(defun keg-tests--subcommand-install ()
  "Verify subcommand-controlled dependency installation and KEGNOINSTALL."
  (let* ((directory (file-name-as-directory (make-temp-file "keg-subcmd-" t)))
         (default-directory directory)
         (process-environment (copy-sequence process-environment)))
    (setenv "EMACS" (keg-emacs-executable))
    (setenv "KEGNOINSTALL" nil)
    (setenv "KEGINSTALLPACKAGES" nil)
    (unwind-protect
        (progn
          (with-temp-file "Keg"
            (insert "(package (foo))\n"
                    "(script (pre-install (if (file-directory-p user-emacs-directory) 0 9)))\n"))
          (with-temp-file "foo.el"
            (insert ";;; foo.el --- Test package  -*- lexical-binding: t; -*-\n"
                    ";; Package-Requires: ((emacs \"24.1\"))\n\n"
                    "(provide 'foo)\n"
                    ";;; foo.el ends here\n"))
          (let* ((bare-eval (keg-tests--cli directory "eval"))
                 (no-keg-after-bare-eval (not (file-exists-p ".keg")))
                 (bad-install (keg-tests--cli directory "install" "unknown"))
                 (no-keg-after-bad-install (not (file-exists-p ".keg")))
                 (fresh-install (keg-tests--cli directory "install")))
            (with-temp-file "Keg"
              (insert "(package (foo))\n"
                      "(script (pre-install 42))\n"))
            (let* ((build-blocked (keg-tests--cli directory "build" "foo"))
                   (exec-blocked (keg-tests--cli directory "exec" "true"))
                   (eval-blocked (keg-tests--cli directory "eval" "(princ \"ran\")"))
                   (load-path-blocked (keg-tests--cli directory "load-path"))
                   (emacs-noinstall
                    (let ((process-environment (cons "KEGNOINSTALL=(emacs)" process-environment)))
                      (keg-tests--cli directory "emacs" "-Q" "--batch" "--eval" "(princ \"ok\")")))
                   (eval-noinstall
                    (let ((process-environment (cons "KEGNOINSTALL=(eval)" process-environment)))
                      (keg-tests--cli directory "eval" "(princ \"ok\")"))))
              (list (car bare-eval)
                    (not (string-match-p "Install dependencies" (cdr bare-eval)))
                    no-keg-after-bare-eval
                    (car bad-install)
                    (not (string-match-p "Install dependencies" (cdr bad-install)))
                    no-keg-after-bad-install
                    (car fresh-install)
                    (car build-blocked)
                    (car exec-blocked)
                    (car eval-blocked)
                    (car load-path-blocked)
                    (car emacs-noinstall)
                    (not (null (string-match-p "ok" (cdr emacs-noinstall))))
                    (car eval-noinstall)
                    (not (null (string-match-p "ok" (cdr eval-noinstall))))))))
      (delete-directory directory t))))

(cort-deftest-generate keg/subcommand-install :equal
  '(((keg-tests--subcommand-install)
     '(0 t t 1 t t 0 42 42 42 42 0 t 0 t))))

(defun keg-tests--load-path-special-chars ()
  "Verify `keg-load-path' and `keg lint' preserve `@' without shell escaping."
  (let* ((root (file-name-as-directory (make-temp-file "keg-at-" t)))
         (lisp-dir (expand-file-name "emacs-head@28/lisp" root))
         (proj-dir (file-name-as-directory (expand-file-name "emacs-head@28/proj" root)))
         (process-environment (copy-sequence process-environment)))
    (setenv "EMACS" (keg-emacs-executable))
    (setenv "KEGNOINSTALL" "t")
    (unwind-protect
        (progn
          (make-directory lisp-dir t)
          (make-directory proj-dir t)
          (let ((serialized (let ((load-path (list lisp-dir)))
                              (keg-load-path))))
            (with-temp-file (expand-file-name "Keg" proj-dir)
              (insert "(package (sample))\n(disable-lint package-lint)\n"))
            (with-temp-file (expand-file-name "sample.el" proj-dir)
              (insert ";;; sample.el --- Sample package  -*- lexical-binding: t; -*-\n\n"
                      ";; Package-Requires: ((emacs \"24.1\"))\n\n"
                      ";;; Commentary:\n\n"
                      ";; Sample commentary.\n\n"
                      ";;; Code:\n\n"
                      "(defun sample-fn ()\n"
                      "  \"Return t.\"\n"
                      "  t)\n\n"
                      "(provide 'sample)\n"
                      ";;; sample.el ends here\n"))
            (let ((lint (keg-tests--cli proj-dir "lint" "sample")))
              (list (not (string-match-p "\\\\@" serialized))
                    (not (null (string-match-p "emacs-head@28/lisp" serialized)))
                    (car lint)))))
      (delete-directory root t))))

(cort-deftest-generate keg/load-path-special-chars :equal
  '(((keg-tests--load-path-special-chars) '(t t 0))))

(defun keg-tests--launcher ()
  "Verify `bin/keg' works via `start-process', `eshell', and symlinks."
  (let* ((root (file-name-as-directory (make-temp-file "keg launcher " t)))
         (keg (expand-file-name "bin/keg" keg-directory))
         (abs-link (expand-file-name "keg-abs" root))
         (sub-dir (expand-file-name "sub" root))
         (rel-link (expand-file-name "keg-rel" sub-dir))
         (eshell-dir (expand-file-name "eshell" root))
         (process-environment (copy-sequence process-environment)))
    (setenv "EMACS" (keg-emacs-executable))
    (unwind-protect
        (progn
          (make-directory sub-dir t)
          (make-symbolic-link keg abs-link)
          (make-symbolic-link "../keg-abs" rel-link)
          (let* ((version-res (keg-tests--cli root "version"))
                 (help-res (keg-tests--cli root "help"))
                 (sp-res
                  (with-temp-buffer
                    (let ((proc (start-process "keg-test" (current-buffer) keg "version")))
                      (while (not (memq (process-status proc) '(exit closed failed signal)))
                        (accept-process-output proc 0 50))
                      (cons (process-exit-status proc) (buffer-string)))))
                 (eshell-res
                  (progn
                    (require 'eshell)
                    (let ((eshell-directory-name eshell-dir))
                      (eshell-command-result
                       (concat (eshell-quote-argument keg) " version")))))
                 (abs-res
                  (with-temp-buffer
                    (cons (call-process abs-link nil t nil "version") (buffer-string))))
                 (rel-res
                  (with-temp-buffer
                    (cons (call-process rel-link nil t nil "version") (buffer-string))))
                 (pattern "Keg [0-9.]+ running on Emacs [0-9.]+"))
            (list (car version-res)
                  (not (null (string-match-p pattern (cdr version-res))))
                  (car help-res)
                  (not (null (string-match-p "^USAGE: keg " (cdr help-res))))
                  (car sp-res)
                  (not (null (string-match-p pattern (cdr sp-res))))
                  (not (null (string-match-p pattern eshell-res)))
                  (car abs-res)
                  (not (null (string-match-p pattern (cdr abs-res))))
                  (car rel-res)
                  (not (null (string-match-p pattern (cdr rel-res)))))))
      (delete-directory root t))))

(cort-deftest-generate keg/launcher :equal
  '(((keg-tests--launcher) '(0 t 0 t 0 t t 0 t 0 t))))

(defun keg-tests--mode ()
  "Return font-lock faces and indentation from a Keg buffer."
  (require 'keg-mode)
  (with-temp-buffer
    (insert "(source gnu)\n(script\n(package\n(message (quote gnu))))\n")
    (keg-mode)
    (indent-region (point-min) (point-max))
    (if (fboundp 'font-lock-ensure)
        (font-lock-ensure)
      (font-lock-set-defaults)
      (font-lock-fontify-region (point-min) (point-max)))
    (cons (buffer-substring-no-properties (point-min) (point-max))
          (mapcar (lambda (token)
                    (search-forward token)
                    (get-text-property (1- (point)) 'face))
                  (progn (goto-char (point-min))
                         '("source" "gnu" "script" "package" "gnu"))))))

(cort-deftest-generate keg/mode :equal
  '(((keg-tests--mode)
     '("(source gnu)\n(script\n (package\n  (message (quote gnu))))\n"
       font-lock-keyword-face font-lock-variable-name-face
       font-lock-keyword-face nil nil))))

;; (provide 'keg-tests)

;; Local Variables:
;; indent-tabs-mode: nil
;; End:

;;; keg-tests.el ends here
