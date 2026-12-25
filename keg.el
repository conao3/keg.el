;;; keg.el --- Modern Elisp package development system  -*- lexical-binding: t; -*-

;; Copyright (C) 2020  Naoya Yamashita

;; Author: Naoya Yamashita <conao3@gmail.com>
;; Version: 0.0.1
;; Keywords: convenience
;; Package-Requires: ((emacs "24.1"))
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

;; Modern Elisp package development system


;;; Code:

(require 'lisp-mnt)
(require 'package)
(require 'keg-command)
(require 'keg-ansi)

(defgroup keg nil
  "Modern Elisp package development system."
  :group 'convenience
  :link '(url-link :tag "Github" "https://github.com/conao3/keg.el"))

(defconst keg-directory
  (eval-when-compile
    (expand-file-name
     (file-name-directory (or (and (boundp 'byte-compile-current-file)
                                   byte-compile-current-file)
                              load-file-name
                              buffer-file-name))))
  "Path to keg root.")

(defvar keg-archives
  (or
   (read (or (getenv "KEGPACKAGEARCHIVES") "nil"))
   '((gnu . "https://elpa.gnu.org/packages/")
     (org . "https://orgmode.org/elpa/")
     (melpa . "https://melpa.org/packages/")
     (nongnu . "https://elpa.nongnu.org/nongnu/")
     (celpa . "https://celpa.conao3.com/packages/")))
  "Alist for symbol to ELPA url.")

(defvar keg-version
  (eval-when-compile
    (lm-version (expand-file-name "keg.el" keg-directory)))
  "Keg version.")


;;; Keg file

(defun keg-file-dir ()
  "Get directory path which Keg located search from `default-directory'.
If no found the directory, returns nil."
  (locate-dominating-file default-directory "Keg"))

(defun keg-file-path ()
  "Get file path to Keg file search from `default-directory'.
If no found the directory, returns nil."
  (let ((kegdir (keg-file-dir)))
    (when kegdir (expand-file-name "Keg" kegdir))))

(defun keg-file--error (path line message)
  "Report MESSAGE at LINE in PATH."
  (error "%s:%d: %s" path line message))

(defun keg-file--read-forms (path)
  "Read PATH as a list of (LINE . FORM) pairs without evaluating forms."
  (let (forms)
    (with-temp-buffer
      (insert-file-contents path)
      (set-syntax-table emacs-lisp-mode-syntax-table)
      (goto-char (point-min))
      (while (progn (forward-comment (buffer-size)) (not (eobp)))
        (let* ((line (line-number-at-pos))
               (form (condition-case err
                         (read (current-buffer))
                       (error (keg-file--error path line (error-message-string err))))))
          (unless (and (listp form) (ignore-errors (length form)))
            (keg-file--error path line "Expected a list of the form (OP ...)"))
          (push (cons line form) forms))))
    (nreverse forms)))

(defun keg-file--validate-form (path line form)
  "Validate FORM from LINE in PATH without evaluating scripts."
  (let ((op (car form))
        (args (cdr form)))
    (condition-case err
        (cond
         ((eq op 'source) (when args (keg-build--package-archives args)))
         ((memq op '(package script))
          (dolist (entry args)
            (unless (and (consp entry) (symbolp (car entry)) (car entry)
                         (ignore-errors (length entry)))
              (error "Expected a named %s list, got %S" op entry))
            (when (eq op 'package)
              (dolist (option (cdr entry))
                (unless (and (consp option) (symbolp (car option)) (car option))
                  (error "Expected a package option (KEY . VALUE), got %S" option))))))
         ((memq op '(dev-dependency disable-lint))
          (dolist (entry args)
            (unless (and (symbolp entry) entry)
              (error "Expected a symbol in %s, got %S" op entry))))
         (t (error "Unknown Keg section %S" op)))
      (error (keg-file--error path line (error-message-string err))))))

(defun keg-file-read (&optional validate)
  "Return the parsed Keg file found from `default-directory', or nil.
If VALIDATE is non-nil, check the syntax of each section."
  (let ((path (keg-file-path))
        sources devs packages lint-disables scripts)
    (when path
      (dolist (location (keg-file--read-forms path))
        (let* ((form (cdr location))
               (op (car form))
               (args (cdr form)))
          (when validate (keg-file--validate-form path (car location) form))
          (cond
           ((eq 'source op)
            (dolist (elm args) (push elm sources)))
           ((eq 'dev-dependency op)
            (dolist (elm args) (push elm devs)))
           ((eq 'package op)
            (dolist (elm args) (push elm packages)))
           ((eq 'disable-lint op)
            (dolist (elm args) (push elm lint-disables)))
           ((eq 'script op)
            (dolist (elm args) (push elm scripts))))))
      (list (cons 'sources (nreverse (delete-dups sources)))
            (cons 'devs (nreverse (delete-dups devs)))
            (cons 'packages (nreverse (delete-dups packages)))
            (cons 'disables (nreverse (delete-dups lint-disables)))
            (cons 'scripts (nreverse (delete-dups scripts)))))))

(defun keg-file-read-section (section)
  "Return SECTION value from Keg file."
  (keg--alist-get section (keg-file-read)))

(defun keg-home-dir ()
  "Get package ELPA dir."
  (let ((kegdir (keg-file-dir)))
    (when kegdir
      (expand-file-name (format ".keg/%s/" emacs-version) kegdir))))

(defun keg-elpa-dir ()
  "Get package ELPA dir."
  (let ((keghomedir (keg-home-dir)))
    (when keghomedir
      (expand-file-name "elpa/" keghomedir))))


;;; Resolve dependencies

(defconst keg-build-default-files-spec
  '("*.el" "*.el.in" "dir"
    "*.info" "*.texi" "*.texinfo"
    "doc/dir" "doc/*.info" "doc/*.texi" "doc/*.texinfo"
    (:exclude ".dir-locals.el" "test.el" "tests.el" "*-test.el" "*-tests.el"))
  "Default value for :files attribute in recipes.

See `package-build-default-files-spec' from MELPA package-build.")

(defun keg-build--expand-file-specs (dir specs &optional subdir allow-empty)
  "In DIR, expand SPECS, optionally under SUBDIR.
The result is a list of (SOURCE . DEST), where SOURCE is a source
file path and DEST is the relative path to which it should be copied.

If the resulting list is empty, an error will be reported.  Pass t
for ALLOW-EMPTY to prevent this error.

See `package-build-expand-file-specs' from MELPA package-build."
  (let ((default-directory dir)
        (prefix (if subdir (format "%s/" subdir) ""))
        (lst))
    (dolist (entry specs lst)
      (setq lst
            (if (consp entry)
                (if (eq :exclude (car entry))
                    (delq nil
                          (let ((alist (keg-build--expand-file-specs
                                        dir (cdr entry) nil t)))
                            (mapcar
                             (lambda (elt) (unless (assoc (car elt) alist) elt))
                             lst)))
                  (nconc lst
                         (keg-build--expand-file-specs
                          dir
                          (cdr entry)
                          (concat prefix (car entry))
                          t)))
              (nconc
               lst (mapcar (lambda (f)
                             (cons f
                                   (concat prefix
                                           (replace-regexp-in-string
                                            "\\.el\\.in\\'"
                                            ".el"
                                            (file-name-nondirectory f)))))
                           (file-expand-wildcards entry))))))
    (when (and (null lst) (not allow-empty))
      (error "No matching file(s) found in %s: %s" dir specs))
    lst))

(defun keg-build--config-file-list (recipe)
  "Build full source file specification from RECIPE.
See `package-build--config-file-list' from MELPA package-build."
  (let ((file-list (plist-get (cdr recipe) :files)))
    (cond
     ((null file-list)
      keg-build-default-files-spec)
     ((eq :defaults (car file-list))
      (append keg-build-default-files-spec (cdr file-list)))
     (t
      file-list))))

(defun keg-build--expand-source-file-list (&optional recipe dir)
  "Resolve source file from RECIPE in DIR.
See `package-build--expand-source-file-list' from MELPA package-build."
  (delq nil
        (mapcar
         (lambda (elm)
           (when (string-match-p "\\.el$" elm) elm))
         (mapcar #'car
                 (keg-build--expand-file-specs
                  (or dir default-directory)
                  (keg-build--config-file-list recipe))))))

(defun keg-build--get-dependency-from-elisp-file (file)
  "Read package dependencies and their minimum versions from FILE."
  (if (not (file-readable-p file))
      (error "File %s is missing" file)
    (let ((reqs-str (lm-with-file file
                      (lm-header "package-requires"))))
      (when reqs-str
        (mapcar
         (lambda (elm)
           (let ((req (car elm))
                 (ver (cadr elm)))
             `(,req ,(version-to-list ver))))
         (read reqs-str))))))

(defun keg-build--get-dependency-from-keg-file ()
  "Get the Keg file requirements for all packages."
  (keg-build--project-requirements))

(defun keg-build--project-requirements (&optional packages)
  "Get dependencies from the Keg file for PACKAGES.
If PACKAGES is nil, include all packages.  Always include dev dependencies.

Return value is below form:
  <result>  := (<pkg-req>* <dev-req>)
  <pkg-req> := (<pkg> . (<req>*))
  <dev-req> := (keg--devs . (<req>*))
  <pkg>     := SYMBOL
  <req>     := (<req-pkg> <req-ver>)
  <req-pkg> := SYMBOL
  <req-ver> := LIST                   ; like `version-to-list'"
  (let* ((default-directory (or (keg-file-dir) default-directory))
         (config (keg-file-read))
         (devs (keg--alist-get 'devs config))
         ret)
    (dolist (package (keg--alist-get 'packages config))
      (let ((name (car package)))
        (when (or (null packages) (memq name packages))
          (push (cons name
                      (keg-build--get-dependency-from-elisp-file (format "%s.el" name)))
                ret))))
    (push (cons 'keg--devs (mapcar (lambda (dev) (list dev '(0))) devs)) ret)
    (nreverse ret)))

(defun keg-build--external-requirements (requirements)
  "Return REQUIREMENTS that cannot be provided by configured local packages.
Include external requirements of local dependencies, visiting each local
package once even if the dependency graph contains a cycle."
  (let ((local (keg-packages))
        (default-directory (or (keg-file-dir) default-directory))
        checked external)
    (while requirements
      (let* ((requirement (pop requirements))
             (name (car requirement))
             (minimum (cadr requirement)))
        (cond
         ((or (eq name 'emacs) (not (memq name local)))
          (push requirement external))
         (t
          (let* ((file (format "%s.el" name))
                 (previous (assq name checked))
                 (version
                  (if previous
                      (cdr previous)
                    (unless (and (file-regular-p file) (file-readable-p file))
                      (error "Local package %s is missing its main file: %s" name file))
                    (version-to-list
                     (lm-with-file file
                       (or (lm-header "package-version") (lm-version) "0"))))))
            (when (version-list-< version minimum)
              (error "Local package %s is version %s; version %s or newer is required"
                          name (package-version-join version) (package-version-join minimum)))
            (unless previous
              (push (cons name version) checked)
              (setq requirements
                    (append (keg-build--get-dependency-from-elisp-file file)
                            requirements))))))))
    (nreverse external)))

(defun keg-build--package-archives (&optional syms)
  "Return appropriate `packages-archives' using Keg sources value.
If SYMS is omitted, assume ELPA symbol from reading Keg file.
See `keg-archives' for symbol url mapping."
  (mapcar
   (lambda (elm)
     (cond
      ((stringp elm)
       `(,elm . ,elm))
      ((and (consp elm)
            (symbolp (car elm))
            (stringp (cdr elm)))
       `(,(symbol-name (car elm)) . ,(cdr elm)))
      ((symbolp elm)
       (let ((url (keg--alist-get elm keg-archives)))
         (if (not url)
             (error "Source %s is unknown" elm)
           `(,(symbol-name elm) . ,url))))
      (t
       (error "%S is invalid source" elm))))
   (or syms (keg-file-read-section 'sources))))

(defun keg-build--download-transaction (transaction)
  "Download TRANSACTION without reloading the running Keg's libraries."
  (when transaction
    (let (tool-history package-history)
      ;; Installing the archive copy must not overwrite the running tool.
      (dolist (entry load-history)
        (let ((file (car entry)))
          (if (and (stringp file)
                   (equal (file-name-directory file) keg-directory))
              (push entry tool-history)
            (push entry package-history))))
      (setq load-history (nreverse package-history))
      (unwind-protect
          (package-download-transaction transaction)
        (setq load-history (append load-history (nreverse tool-history)))))))

(defun keg-build--resolve-dependency (requirements)
  "Install REQUIREMENTS in the .keg sandbox.
See `package-compute-transaction'."
  (let ((package-archives (keg-build--package-archives))
        minimums transaction)
    (dolist (requirement requirements)
      (let ((previous (assq (car requirement) minimums)))
        (cond
         ((not previous) (push (copy-sequence requirement) minimums))
         ((version-list-< (cadr previous) (cadr requirement))
          (setcar (cdr previous) (cadr requirement))))))
    (setq minimums (nreverse minimums))
    (condition-case nil
        (keg-build--download-transaction
         (setq transaction (package-compute-transaction nil minimums)))
      (error
       (package-refresh-contents)
       (keg-build--download-transaction
        (setq transaction (package-compute-transaction nil minimums)))))
    ;; Package activation prepends installed directories.  Keep project
    ;; sources first when a sandbox also contains an archive copy.
    (let ((root (keg-file-dir)))
      (when root
        (let ((directory (expand-file-name root)))
          (setq load-path (cons directory (delete directory load-path))))))
    (unless transaction
      (keg--princ)
      (keg--princ "All dependencies already satisfied"))
    nil))


;;; Lint

(defvar keg-linters '(package-lint byte-compile checkdoc)
  "List of checkers.")

(defvar keg-current-linters nil)

(defun keg-lint-run-1 (files)
  "Run the remaining linters on FILES and return their exit status."
  (let ((code 0))
    (dolist (linter keg-current-linters)
      (let ((status
             (keg-shell `(,(keg-emacs-executable) "--batch" "--no-site-file"
                          "-l" ,(expand-file-name "keg-lint.el" keg-directory)
                          ,(format "--funcall=keg-lint--%s-batch" linter)
                          ,@files))))
        (unless (= 0 status)
          (setq code status))))
    code))

(defun keg-lint (&optional package)
  "Exec linters for PACKAGE."
  (let* ((default-directory (or (keg-file-dir) default-directory))
         (section (keg-file-read-section 'packages))
         (linters keg-linters)
         (code 0))
    (dolist (elm (keg-file-read-section 'disables))
      (unless (memq elm linters)
        (warn "Linter %s is disabled, but definition is missing" elm))
      (setq linters (remq elm linters)))
    (when (memq 'package-lint linters)
      (keg-install-package 'package-lint))
    (dolist (info (if (not package)
                      section
                    (list (assoc package section))))
      (let* ((name (car info))
             (files (keg-elisp-files name))
             (keg-current-linters linters))
        (unless linters
          (warn "All linters are disabled"))
        (let ((pcode (keg-lint-run-1 files)))
          (unless (= 0 pcode)
            (setq code pcode)))))
    code))


;;; Script

(defun keg-shell (&rest commands)
  "Run shell command COMMANDS."
  (let (command
        (status 0))
    (while (and commands (= status 0))
      (setq command (car commands))
      (setq commands (cdr commands))
      (with-temp-buffer
        (let ((process (if (listp command)
                           (apply #'keg-start-process command)
                         (keg-start-process-shell-command command)))
              (running t))
          ;; Emacs runs the sentinel after forwarding all remaining output.
          (set-process-sentinel
           process
           (lambda (process _event)
             (when (memq (process-status process) '(exit closed failed signal))
               (setq running nil))))
          (while running
            (accept-process-output process 0 100))
          (setq status (process-exit-status process)))))
    status))

(defun keg-run-script (script &optional ignore)
  "Run script named SCRIPT defined in Keg file.
Ignore absence of the script if IGNORE is non-nil."
  (let* ((scripts (keg-file-read-section 'scripts))
         (entry (assq (intern script) scripts))
         (form (if entry (cdr entry)
                 (unless ignore
                   (error "Script named `%s' does not exist" script))))
         (result (eval (cons #'progn form)))
         (status (cond
                  ((integerp result) result)
                  ((numberp result)
                   (error "Script %s returned a noninteger exit status: %S" script result))
                  (t 0))))
    (unless (= status 0)
      (keg--princ "Script \"%s\" exit abnormally with status code %d"
                  script status))
    status))

(defmacro keg-around-script (subcommand &rest body)
  "Run script named SUBCOMMAND prefixed with `pre-'/`post' before/after BODY."
  (declare (indent defun))
  (let ((status (make-symbol "status")))
    `(let ((,status (keg-run-script ,(format "pre-%s" subcommand) t)))
       (when (= 0 ,status)
         (setq ,status (progn ,@body))
         (when (or (not (integerp ,status)) (= 0 ,status))
           (setq ,status (keg-run-script ,(format "post-%s" subcommand) t))))
       ,status)))


;;; Functions

(defun keg--princ (&optional str &rest args)
  "Do `princ' STR with format ARGS and put \n."
  (when str (princ (if (stringp str)
                       (replace-regexp-in-string
                        "\\(\\`[\n\r]+\\)\\|\\([\n\r]+\\'\\)" ""
                        (apply #'format str args))
                     str)))
  (princ "\n"))

(defun keg--indent (width str)
  "Add indent of WIDTH for STR each lines."
  (declare (indent 1))
  (replace-regexp-in-string "^" (make-string width ?\s) str))

(defun keg--alist-get (key alist &optional default)
  "Find the first element of ALIST whose `car' equals KEY and return its `cdr'.
If KEY is not found in ALIST, return DEFAULT.
For backward compatibility, TESTFN is always `eq'.

This function is `alist-get' polifill for Emacs < 25.1."
  (declare (indent 1))
  (let ((x (assq key alist)))
    (if x (cdr x) default)))

(defun keg--string-join (strings &optional separator)
  "Join all STRINGS using SEPARATOR.
This function is `string-join' polifill for Emacs < 24.4."
  (mapconcat #'identity strings separator))

(defun keg--no-install-p (op no-install-commands)
  "Return t if keg should not run install command.
OP is operator which indicates subcommand.  NO-INSTALL-COMMANDS is list
of symbol which means operators which should not cause installation.

If environmental variable \"KEGNOINSTALL\" can be read, it should be list
which means NO-INSTALL-COMMANDS, or t which means all commands should not
causes any installation."
  (let* ((env (getenv "KEGNOINSTALL"))
         (sexp-env (when env (read env)))
         (no-install-commands (append no-install-commands (when (listp sexp-env) sexp-env))))
    (if (eq sexp-env t)
        t
      (memq op no-install-commands))))

(defun keg-install-package (pkg)
  "Install PKG in .keg folder."
  (let ((package-archives (keg-build--package-archives '(gnu melpa))))
    (unless (package-installed-p pkg)
      (condition-case _err
          (package-install pkg)
        (error
         (package-refresh-contents)
         (package-install pkg))))))

(defun keg-subcommands ()
  "Return keg subcommands."
  (let (res)
    (mapatoms
     (lambda (elm)
       (when (and (fboundp elm) (string-prefix-p "keg-command-" (symbol-name elm)))
         (push (intern (replace-regexp-in-string "^keg-command-" "" (symbol-name elm))) res))))
    (sort res (lambda (a b) (string< (symbol-name a) (symbol-name b))))))

(defun keg-load-path ()
  "Serialize existing directories in `load-path' for EMACSLOADPATH."
  (let (directories)
    (dolist (entry load-path)
      (let ((directory (expand-file-name (or entry default-directory))))
        (when (file-directory-p directory)
          (push directory directories))))
    (mapconcat #'identity (nreverse directories)
               (if (eq system-type 'windows-nt) ";" ":"))))

(defun keg-process-environment (&optional no-install)
  "Return `process-environment' for keg.
Add environmental variable which inhibit installation if NO-INSTALL is non-nil."
  (append (list (format "EMACSLOADPATH=%s" (keg-load-path))
                (format "KEGLINTUSEREMACSDIRECTORY=%s" (keg-home-dir))
                (format "KEGLINTPACKAGEUSERDIR=%s" (keg-elpa-dir))
                (format "KEGLINTPACKAGEARCHIVES=%S" (keg-build--package-archives)))
          (when no-install (list (format "KEGNOINSTALL=%S" t)))
          process-environment))

(defun keg-emacs-executable ()
  "Return the absolute path of the Emacs executable running Keg.
Spawning child processes through this path, rather than resolving
\"emacs\" via variable `exec-path', keeps Keg's tooling on the same
Emacs that is running Keg.  Fall back to \"emacs\" when the path
cannot be determined."
  (or (and invocation-directory
           invocation-name
           (let ((path (expand-file-name invocation-name invocation-directory)))
             (and (file-executable-p path) path)))
      (executable-find "emacs")
      "emacs"))

(defun keg-start-process (&rest command)
  "Run COMMAND directly and return its process.
Resolve a program containing a directory from `default-directory', and
search for other programs in the PATH environment variable first."
  (keg--princ "Exec command: %s" (mapconcat #'shell-quote-argument command " "))
  (let ((process-environment (keg-process-environment t))
        (exec-path (append (parse-colon-path (getenv "PATH")) exec-path))
        (program (car command)))
    (when (file-name-directory program)
      (setq program (expand-file-name program)))
    (keg--configure-process
     (apply #'start-process "keg" nil program (cdr command)))))

(defun keg-start-process-shell-command (command)
  "Run COMMAND with the shell and return its process."
  (keg--princ "Exec command: %s" command)
  (let ((process-environment (keg-process-environment t)))
    (keg--configure-process (start-process-shell-command "keg" nil command))))

(defun keg--configure-process (process)
  "Forward PROCESS output to standard output."
  (set-process-filter process (lambda (_process output) (princ output)))
  (set-process-sentinel process #'ignore)
  process)

(defun keg-packages ()
  "Return packages list."
  (mapcar #'car (keg-file-read-section 'packages)))

(defun keg-files (&optional package)
  "Return source files for PACKAGE, or for all configured packages."
  (let* ((default-directory (or (keg-file-dir) default-directory))
         (pkg (keg--argument-package-check package t))
         (packages (keg-file-read-section 'packages))
         (selected (if pkg (list (assq pkg packages)) (or packages '(nil)))))
    (delete-dups
     (apply #'append
            (mapcar (lambda (info)
                      (keg-build--expand-source-file-list
                       (keg--alist-get 'recipe (cdr info))))
                    selected)))))

(defun keg-elisp-files (&optional package)
  "Return sorted Lisp files for PACKAGE, with its main file first.
If PACKAGE is nil, list the files of each configured package in order."
  (let ((packages (unless package (keg-packages))))
    (if packages
        (delete-dups (apply #'append (mapcar #'keg-elisp-files packages)))
      (let* ((main-file (format "%s.el" package))
             (files (sort (delq nil
                                (mapcar (lambda (file)
                                          (and (string-match "\\.el\\'" file) file))
                                        (keg-files package)))
                          (lambda (a b)
                            (string< (substring a 0 -3) (substring b 0 -3))))))
        (if (member main-file files)
            (cons main-file (delete main-file files))
          files)))))

(defun keg-function (subcommand)
  "Return function symbol from SUBCOMMAND."
  (intern (format "keg-command-%s" subcommand)))

(defun keg-usage (subcommand)
  "Return SUBCOMMAND CLI usage."
  (if (not (memq subcommand (keg-subcommands)))
      (error "Subcommand `%s' is not defined" subcommand)
    (let ((doc (documentation (keg-function subcommand))))
      (string-match "\\`.*$" doc)
      (match-string 0 doc))))

(defun keg-argument-usage (subcommand)
  "Return SUBCOMMAND CLI usage."
  (if (not (memq subcommand (keg-subcommands)))
      (error "Subcommand `%s' is not defined" subcommand)
    (let ((doc (documentation (keg-function subcommand))))
      (when (and doc (string-match "^USAGE: keg \\(.*\\)$" doc))
        (replace-regexp-in-string
         "‘\\(.*\\)’" "\\1"
         (replace-regexp-in-string
          "Emacs" "emacs"
          (match-string 1 doc)
          'case))))))

(defvar ert-batch-backtrace-right-margin)

(defun keg-initialize ()
  "Set Emacs work in keg sandbox."
  (setq user-emacs-directory (keg-home-dir))
  (setq package-user-dir (keg-elpa-dir))
  (setq package-gnupghome-dir (expand-file-name "gnupg" package-user-dir))
  (package-initialize)
  (add-to-list 'load-path (expand-file-name (keg-file-dir)))
  (setq ert-batch-backtrace-right-margin nil))

(provide 'keg)

;; Local Variables:
;; indent-tabs-mode: nil
;; End:

;;; keg.el ends here
