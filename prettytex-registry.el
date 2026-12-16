;;; prettytex-registry.el --- Rules for mathematical notation -*- lexical-binding: t; -*-

;;; Commentary:
;; Only trusted Lisp registers rules.  No command from a document is evaluated.

;;; Code:
(require 'cl-lib)
(require 'subr-x)

(defvar prettytex--rules (make-hash-table :test #'equal))
(defvar prettytex--session-rules (make-hash-table :test #'equal))
(defvar-local prettytex-preamble-profile nil
  "Selected notation profile, independent of the typography profile.")
(defvar-local prettytex--manual-default nil)
(defvar-local prettytex--auto-rules nil)
(defvar-local prettytex--auto-profile nil)
(defvar-local prettytex--sources nil)
(defvar-local prettytex--environment-function nil
  "Return (RULES SOURCES PROFILE ID) effective at a buffer position.")

(defun prettytex--environment-at (pos)
  (when (and prettytex--environment-function
             (not (or prettytex-preamble-profile prettytex--manual-default)))
    (funcall prettytex--environment-function pos)))
(defvar prettytex--record-names nil)
(defvar prettytex-auto-profile-function nil
  "Optional function of the selected template and local declarations.
Return a registered profile symbol or nil.  Called in the source buffer.")
(defvar prettytex--rules-changed-hook nil)
(defvar prettytex--config-file nil)

(defun prettytex--lookup (name)
  (when prettytex--record-names
    (push name (cdr prettytex--record-names)))
  (let ((key (cons prettytex-preamble-profile name))
        (global (cons nil name)))
    (or (and prettytex-preamble-profile
             (or (gethash key prettytex--session-rules)
                 (gethash key prettytex--rules)))
        (gethash global prettytex--session-rules)
        (and prettytex--auto-rules
             (not (or prettytex-preamble-profile prettytex--manual-default))
             (gethash name prettytex--auto-rules))
        (gethash global prettytex--rules))))

(defun prettytex--put (name rule profile)
  (unless (and (string-match-p "\\`\\\\[a-zA-Z]+\\'" name) (symbolp profile))
    (user-error "Expected a backslash and a command name, and a symbol profile"))
  (puthash (cons profile (substring name 1)) rule prettytex--rules)
  (run-hook-with-args 'prettytex--rules-changed-hook profile))

(defun prettytex-register (name text &optional profile)
  "Register a literal replacement TEXT for NAME in PROFILE or globally."
  (unless (and (stringp text) (not (string-empty-p text)))
    (user-error "Expected a non-empty replacement"))
  (prettytex--put name (list 'literal text) profile))

(defun prettytex-register-macro (name arity template &optional profile default)
  "Register NAME with ARITY arguments in PROFILE or globally.
TEMPLATE is math with placeholders #1 through #9.  DEFAULT, when set,
makes the first argument optional and enclosed in square brackets."
  (unless (and (integerp arity) (<= 0 arity 9) (stringp template)
               (or (null default) (and (stringp default) (> arity 0))))
    (user-error "Invalid macro signature"))
  (prettytex--put name (list 'macro arity template default) profile))

(defun prettytex-register-handler (name arity function &optional profile)
  "Register a trusted FUNCTION accepting ARITY parsed argument trees.
It must return a display string or nil to decline rendering."
  (unless (and (functionp function) (integerp arity) (<= 0 arity 9))
    (user-error "Invalid handler"))
  (prettytex--put name (list 'handler arity function) profile))

(defun prettytex-register-scale (name &optional profile)
  "Register NAME in PROFILE to scale math by a literal factor.
The first braced argument is a decimal number, the second is math."
  (prettytex--put name '(scale 2) profile))

(defun prettytex-select-preamble (profile)
  "Choose PROFILE manually, nil for global rules, or `auto' to follow the document."
  (interactive
   (list (let ((choices '("auto" "default")))
           (maphash (lambda (k _)
                      (when (car k) (cl-pushnew (symbol-name (car k)) choices :test #'equal)))
                    prettytex--rules)
           (let ((value (completing-read "Preamble: " choices nil t)))
             (unless (equal value "default") (intern value))))))
  (setq prettytex--manual-default (null profile)
        prettytex-preamble-profile (unless (eq profile 'auto) profile))
  (run-hooks 'prettytex--profile-changed-hook))

(defvar prettytex--profile-changed-hook nil)

(defun prettytex-add-command (name text)
  "Add a literal NAME and TEXT to the current profile for this session."
  (interactive (list (read-string "Command: " "\\") (read-string "Display: ")))
  (let ((prettytex--rules prettytex--session-rules)
        (prettytex--rules-changed-hook nil))
    (prettytex-register name text prettytex-preamble-profile))
  (run-hook-with-args 'prettytex--rules-changed-hook prettytex-preamble-profile))

(defun prettytex-describe-command (name)
  "Show NAME and its source under the notation in effect at point."
  (interactive (list (read-string "Command: " "\\")))
  (let* ((key (string-remove-prefix "\\" name))
         (env (prettytex--environment-at (point)))
         (prettytex--auto-rules (if env (car env) prettytex--auto-rules))
         (sources (if env (cadr env) prettytex--sources))
         (rule (prettytex--lookup key))
         (origin (and rule sources prettytex--auto-rules
                      (not (or prettytex-preamble-profile prettytex--manual-default))
                      (eq rule (gethash key prettytex--auto-rules))
                      (gethash key sources))))
    (if rule
        (message "%s → %S (%s)" name rule
                 (or (car origin) prettytex-preamble-profile (nth 2 env)
                     prettytex--auto-profile prettytex--config-file "user"))
      (message "No user rule for %s" name))))

(defun prettytex-list-commands ()
  "List all registered user rules and their profiles."
  (interactive)
  (let (lines)
    (dolist (table (list prettytex--rules prettytex--session-rules))
      (maphash (lambda (key rule)
                 (push (format "%s\t\\%s\t%S%s\n" (or (car key) 'global) (cdr key) rule
                               (if (eq table prettytex--session-rules) " (session)" ""))
                       lines))
               table))
    (with-output-to-temp-buffer "*PrettyTeX rules*"
      (mapc #'princ (sort lines #'string<)))))

(defun prettytex-reload-commands (file)
  "Load trusted user Lisp FILE, preserving separately registered rules."
  (interactive (list (read-file-name "Trusted Lisp file: " nil prettytex--config-file t)))
  (setq prettytex--rules
        (let ((prettytex--rules-changed-hook nil)
              (prettytex--rules (make-hash-table :test #'equal)))
          (load (expand-file-name file) nil t t)
          prettytex--rules))
  (setq prettytex--config-file (expand-file-name file))
  (run-hook-with-args 'prettytex--rules-changed-hook nil))

(defun prettytex-edit-command ()
  "Open the trusted user configuration to edit persistent rules."
  (interactive)
  (find-file (or prettytex--config-file (read-file-name "User rules: "))))

(provide 'prettytex-registry)
;;; prettytex-registry.el ends here
