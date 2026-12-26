;;; keg-command.el --- CLI subcommand definition  -*- lexical-binding: t; -*-

;; Copyright (C) 2020 Naoya Yamashita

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

;; CLI subcommand definition

;;; Code:

(provide 'keg-command)

(require 'keg)

(defvar keg-directory)

(defvar keg-version)

(defconst keg--command-arity
  '((build 0 1) (clean 0 0) (clean-elc 0 1) (debug 0 0)
    (elisp-files 0 1) (exec 1 nil) (files 0 1) (help 0 1)
    (info 0 1) (init 0 0) (lint 0 1) (load-path 0 0) (lock 0 0)
    (run 1 1) (validate 0 0) (version 0 0))
  "Minimum and maximum argument counts for built-in commands.")

(defun keg--check-command-arity (subcommand args)
  "Check that ARGS has the right length for SUBCOMMAND."
  (let ((limits (assq subcommand keg--command-arity))
        (count (length args)))
    (when limits
      (let ((min (nth 1 limits))
            (max (nth 2 limits)))
        (when (or (< count min) (and max (> count max)))
          (error "Usage: keg %s\nThe %s command expects %s; got %d argument(s)"
                      (or (keg-argument-usage subcommand) subcommand)
                      subcommand
                      (cond
                       ((null max) (format "at least %d argument(s)" min))
                       ((= min max) (format "exactly %d argument(s)" min))
                       ((zerop min) (format "at most %d argument(s)" max))
                       (t (format "%d to %d arguments" min max)))
                      count))))))

(defun keg--argument-package-check (package &optional allow-nil)
  "Check PACKAGE is one of defined packages.
Accept PACKAGE as a symbol or string and return the package symbol.
If ALLOW-NIL is non-nil, accept a nil PACKAGE."
  (let ((packages (keg-packages))
        (pkg (if (stringp package) (intern package) package)))
    (cond
     ((and pkg (memq pkg packages)) pkg)
     ((and (null package) allow-nil) nil)
     (packages
      (error "Package %s is not defined.  Choose from: %s"
                  package (mapconcat #'symbol-name packages ", ")))
     (t (error "Package %s is not defined.  No packages are configured" package)))))

(defun keg-command-help (&optional subcommand)
  "Show general help or help for SUBCOMMAND.

USAGE: keg help [SUBCOMMAND]"
  (if subcommand
      (let ((op (intern subcommand)))
        (unless (memq op (keg-subcommands))
          (error "Subcommand '%s' is not defined.  Run 'keg help'" subcommand))
        (keg--princ "USAGE: keg %s" (or (keg-argument-usage op) op))
        (keg--princ)
        (keg--princ "%s" (keg-usage op)))
    (keg--princ
     "USAGE: keg [SUBCOMMAND] [OPTIONS...]

Modern Elisp package development system.

SUBCOMMANDS:")
    (dolist (op (keg-subcommands))
      (keg--princ " %s" (or (keg-argument-usage op) op))
      (keg--princ "%s" (keg--indent 5 (keg-usage op))))))

(defun keg-command-version ()
  "Show `keg' version.

USAGE: keg version"
  (keg--princ
   (format "Keg %s running on Emacs %s"
           keg-version
           emacs-version)))

(defun keg-command-init ()
  "Create Keg template file.

USAGE: keg init"
  (when (or (file-exists-p "Keg") (file-symlink-p "Keg"))
    (error "Keg file already exists"))
  (let ((name (replace-regexp-in-string
               "\\.el\\'" ""
               (file-name-nondirectory (directory-file-name default-directory)))))
    (unless (and (string-match-p "\\`[[:alpha:]][[:alnum:]-]*\\'" name)
                 (not (member name '("nil" "t"))))
      (setq name "my-package")
      (keg--princ "Replace my-package with your package name in Keg"))
    (write-region
     (format "(source gnu melpa)\n\n(package\n (%s))\n\n(dev-dependency cort)\n" name)
     nil "Keg" nil 'silent nil 'excl))
  (keg--princ "Created Keg file"))

(defun keg-command-lock ()
  "Resolve all project dependencies and write Keg.lock.

USAGE: keg lock"
  (keg-lock-write))

(defun keg-command-install (&rest args)
  "Install PACKAGES dependencies in .keg sandbox folder.
ARGS is CLI argument.

Use --frozen alone to verify and install Keg.lock offline.

USAGE: keg install [--frozen | PACKAGES...]"
  (if (member "--frozen" args)
      (progn
        (unless (equal args '("--frozen"))
          (error "Usage: keg install --frozen"))
        (keg-lock-install))
    (keg--install-packages args)))

(defun keg--install-packages (args)
  "Install dependencies for the packages selected by ARGS."
  (let* ((selection (or args (split-string (or (getenv "KEGINSTALLPACKAGES") ""))))
         (packages (mapcar #'keg--argument-package-check selection))
         (reqinfo (keg-build--project-requirements packages)))
    (when user-emacs-directory
      (make-directory user-emacs-directory 'parent))
    (keg--princ "Install dependencies")
    (dolist (info reqinfo)
      (let ((name (car info))
            (reqs (cdr info)))
        (unless (eq name 'keg--devs)
          (keg--princ (format " Package: %s" name))
          (keg--princ (format "     Dependency: %s"
                              (mapcar
                               (lambda (elm)
                                 (let ((pkg (car elm))
                                       (ver (cadr elm)))
                                   `(,pkg ,(package-version-join ver))))
                               reqs))))))
    (keg--princ (format " DevDependency: %s"
                        (mapcar
                         (lambda (elm)
                           (let ((pkg (car elm))
                                 (ver (cadr elm)))
                             `(,pkg ,(package-version-join ver))))
                         (keg--alist-get 'keg--devs reqinfo))))
    (keg-around-script install
      (keg-build--resolve-dependency
       (keg-build--external-requirements (apply #'append (mapcar #'cdr reqinfo)))))))

(defun keg--ensure-installed (op &optional package)
  "Install dependencies for OP unless inhibited.
When PACKAGE is non-nil and KEGINSTALLPACKAGES is unset, install only PACKAGE.
Return 0 when installation succeeds or is skipped, or the nonzero exit status."
  (if (keg--no-install-p op keg-no-install-commands)
      0
    (let ((status
           (apply #'keg-command-install
                  (when (and package (not (getenv "KEGINSTALLPACKAGES")))
                    (list package)))))
      (if (integerp status) status 0))))

(defun keg--exec (args)
  "Run ARGS with Keg environment and exec hooks."
  (when (member (car args) '("emacs" "Emacs"))
    (setq args (cons (keg-emacs-executable) (cdr args))))
  (keg-around-script exec
    (keg-shell args)))

(defun keg-command-exec (&rest args)
  "Exec COMMAND with appropriate environment variables.
ARGS is list of string.

USAGE: keg exec COMMAND [ARGS...]"
  (let ((status (keg--ensure-installed 'exec)))
    (if (/= 0 status)
        status
      (keg--exec args))))

(defun keg-command-emacs (&rest args)
  "Exec Emacs with appropriate environment variables.
Exec Emacs with ARGS.

USAGE: keg Emacs [ARGS...]"
  (let ((status (keg--ensure-installed 'emacs)))
    (if (/= 0 status)
        status
      (keg-around-script emacs
        (keg--exec (cons "emacs" args))))))

(defun keg-command-eval (&rest args)
  "Eval SEXP via batch Emacs with appropriate environment variables.
ARGS are (separated) SEXP.

USAGE: keg eval [SEXP]"
  (when args
    (let ((status (keg--ensure-installed 'eval)))
      (if (/= 0 status)
          status
        (keg-around-script eval
          (keg--exec (list "emacs" "--batch" "--no-site-file"
                           (format "--eval=%s" (keg--string-join args " ")))))))))

(defun keg-command-lint (&rest args)
  "Exec linters for PACKAGE.
ARGS first value is specified package.

USAGE: keg lint [PACKAGE]"
  (let* ((pkg (keg--argument-package-check (car args) 'allow))
         (status (keg--ensure-installed 'lint pkg)))
    (if (/= 0 status)
        status
      (keg-around-script lint
        (keg-lint pkg)))))

(defun keg-command-build (&rest args)
  "Byte compile for PACKAGE.
ARGS first value is specified package.

USAGE: keg build [PACKAGE]"
  (let* ((pkg (keg--argument-package-check (car args) 'allow))
         (status (keg--ensure-installed 'build pkg)))
    (if (/= 0 status)
        status
      (keg-around-script build
        (let ((build-status 0))
          (dolist (file (keg-elisp-files pkg))
            (unless (if (fboundp 'byte-recompile-file)
                        (byte-recompile-file file 'force 0)
                      (byte-compile-file file))
              (setq build-status 1)))
          build-status)))))

(defun keg-command-clean-elc (&rest args)
  "Clean `.elc' files.
ARGS first value is specified package.

USAGE: keg clean-elc [PACKAGE]"
  (keg-around-script clean-elc
    (let ((pkg (keg--argument-package-check (car args) 'allow)))
      (dolist (file (keg-elisp-files pkg))
        (let ((elc (concat file "c")))
          (when (or (file-exists-p elc) (file-symlink-p elc))
            (keg--princ (format "Removing %s..." elc))
            (delete-file elc)))))))

(defun keg-command-clean ()
  "Clean `.elc' files and `.keg' sandbox.

USAGE: keg clean"
  (keg-around-script clean
    (when (or (file-directory-p ".keg") (file-symlink-p ".keg"))
      (keg--princ "Removing .keg...")
      (delete-directory ".keg" 'recursive))
    (keg-command-clean-elc)))

(defun keg--format-requirements (requirements)
  "Format REQUIREMENTS with printable versions."
  (mapcar (lambda (requirement)
            (list (car requirement) (package-version-join (cadr requirement))))
          requirements))

(defun keg--print-package-info (&optional package)
  "Print metadata for PACKAGE, or for all configured packages."
  (let ((section (keg-file-read-section 'packages))
        (reqinfo (keg-build--project-requirements (when package (list package)))))
    (dolist (entry (if package (list (assq package section)) section))
      (let ((name (car entry)))
        (keg--princ " Package: %s" name)
        (keg--princ "     Recipe: %s" (keg--alist-get 'recipe (cdr entry)))
        (keg--princ "     Dependency: %s"
                    (keg--format-requirements (keg--alist-get name reqinfo)))))
    (keg--princ " DevDependency: %s"
                (keg--format-requirements (keg--alist-get 'keg--devs reqinfo)))))

(defun keg-command-info (&rest args)
  "Show package information.
ARGS optionally names one package.

USAGE: keg info [PACKAGE]"
  (keg--print-package-info (keg--argument-package-check (car args) t)))

(defun keg-command-validate ()
  "Validate the Keg file without installing dependencies or running scripts.

USAGE: keg validate"
  (keg-file-read t)
  (keg--princ "Valid Keg file: %s" (keg-file-path)))

(defun keg-command-load-path ()
  "Show Emacs appropriate `load-path' same format as PATH.

USAGE: keg `load-path'"
  (let ((status (keg--ensure-installed 'load-path)))
    (if (/= 0 status)
        status
      (keg--princ "%s" (keg-load-path)))))

(defun keg-command-files (&rest args)
  "Show files associated with PACKAGE.
ARGS is specified package.

USAGE: keg files [PACKAGE]"
  (let ((pkg (keg--argument-package-check (car args) 'allow)))
    (dolist (elm (keg-files pkg))
      (keg--princ "%s" elm))))

(defun keg-command-elisp-files (&rest args)
  "Show Elisp files associated with PACKAGE.
ARGS is specified package.

USAGE: keg elisp-files [PACKAGE]"
  (let ((pkg (keg--argument-package-check (car args) 'allow)))
    (dolist (elm (keg-elisp-files pkg))
      (keg--princ "%s" elm))))

(defun keg-command-debug ()
  "Show debug information.

USAGE: keg debug"
  (keg--princ "Keg debug information")
  (keg--print-package-info)
  (keg--princ " Keg file: %s" (keg-file-path))
  (keg--princ " Keg file parsed")
  (keg--princ "%s" (keg--indent 5 (pp-to-string (keg-file-read)))))

(defun keg-command-run (&rest args)
  "Run the script named by ARGS.

USAGE: keg run SCRIPT"
  (keg-run-script (car args)))

(defvar keg-global-commands '(init help version debug)
  "List of commands that don't require a Keg file.")

(defconst keg--metadata-commands '(elisp-files files info validate)
  "Project commands that do not initialize the sandbox.")

(defvar keg-no-install-commands
  (append keg-global-commands keg--metadata-commands '(install lock clean clean-elc run))
  "List of commands that don't require dependency installation.")

(defun keg-command ()
  "Initialize Keg and run a subcommand."
  (unless noninteractive
    (error "Use keg-command only with --batch"))
  (let* ((opraw (pop command-line-args-left))
         (args command-line-args-left)
         (op (cond
              ((equal opraw "--help") 'help)
              ((equal opraw "--version") 'version)
              (opraw (intern opraw))
              ((keg-file-dir) 'install)
              (t 'help)))
         (global (memq op keg-global-commands))
         (project (unless global (keg-file-dir)))
         (default-directory (or project default-directory)))
    (setq command-line-args-left nil)
    (unless (memq op (keg-subcommands))
      (error "Subcommand '%s' is not defined.  Run 'keg help'" op))
    (keg--check-command-arity op args)
    (unless global
      (unless project
        (error "The %s command needs a Keg file.  Run 'keg init' to create one" op))
      (when (and args (memq op '(build clean-elc elisp-files files info lint)))
        (keg--argument-package-check (car args)))
      (unless (memq op keg--metadata-commands)
        (keg-initialize (or (eq op 'lock)
                            (and (eq op 'install) (member "--frozen" args))))))
    (let ((status (apply (keg-function op) args)))
      (when (integerp status) (kill-emacs status)))))

;;; keg-command.el ends here
