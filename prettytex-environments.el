;;; prettytex-environments.el --- Shared mathematical block roles -*- lexical-binding: t; -*-

;;; Code:
(require 'prettytex)

(defgroup prettytex-environments nil
  "Titles and faces of mathematical environments."
  :group 'prettytex)

(defcustom prettytex-block-language 'auto
  "Choose label language from the document or explicitly."
  :type '(choice (const auto) (const ru) (const en)))
(defcustom prettytex-block-labels
  '(("definition" "Определение" "Definition" prettytex-definition-face)
    ("theorem" "Теорема" "Theorem" prettytex-theorem-face)
    ("lemma" "Лемма" "Lemma" prettytex-lemma-face)
    ("proposition" "Предложение" "Proposition" prettytex-proposition-face)
    ("statement" "Утверждение" "Statement" prettytex-statement-face)
    ("assertion" "Утверждение" "Assertion" prettytex-assertion-face)
    ("corollary" "Следствие" "Corollary" prettytex-corollary-face)
    ("problem" "Задача" "Problem" prettytex-problem-face)
    ("task" "Задача" "Task" prettytex-task-face)
    ("exercise" "Упражнение" "Exercise" prettytex-exercise-face)
    ("proof" "Доказательство" "Proof" prettytex-proof-face)
    ("remark" "Замечание" "Remark" prettytex-remark-face)
    ("exmpl" "Пример" "Example" prettytex-example-face))
  "Names of special blocks with Russian and English titles and label faces."
  :type '(repeat (list string string string face)))
(defcustom prettytex-proof-end "□"
  "End mark for proofs.  Nil disables it."
  :type '(choice (const nil) string))
(defface prettytex-theorem-face '((t :inherit (success default) :weight bold))
  "Theorem heading.")
(defface prettytex-definition-face '((t :inherit (font-lock-type-face default) :weight bold))
  "Definition heading.")
(defface prettytex-lemma-face '((t :inherit prettytex-theorem-face))
  "Lemma heading.")
(defface prettytex-proposition-face '((t :inherit prettytex-theorem-face))
  "Proposition heading.")
(defface prettytex-statement-face '((t :inherit prettytex-theorem-face))
  "Statement heading.")
(defface prettytex-assertion-face '((t :inherit prettytex-theorem-face))
  "Assertion heading.")
(defface prettytex-corollary-face '((t :inherit prettytex-theorem-face))
  "Corollary heading.")
(defface prettytex-problem-face '((t :inherit (font-lock-constant-face default) :weight bold))
  "Problem heading.")
(defface prettytex-task-face '((t :inherit prettytex-problem-face))
  "Task heading.")
(defface prettytex-exercise-face '((t :inherit prettytex-problem-face))
  "Exercise heading.")
(defface prettytex-proof-face '((t :inherit default :slant italic))
  "Proof heading.")
(defface prettytex-proof-end-face '((t :inherit default :slant normal))
  "End mark, kept upright even when the proof heading is italic.")
(defface prettytex-remark-face '((t :inherit (font-lock-constant-face default) :slant italic))
  "Remark heading.")
(defface prettytex-example-face '((t :inherit prettytex-remark-face))
  "Example heading.")
(defconst prettytex--proof-mark-regexp
  (rx (or "□" "∎" "▯" (seq "\\" (or "qed" "qedhere" "square" "Box") word-end))))

(defvar prettytex-environment-rules nil
  "Manual rules for mathematical environments in Org and LaTeX.")
(defvar prettytex-text-command-rules nil
  "Manual LaTeX command rules, keyed by name without the backslash.")
(defvar prettytex--structure-changed-hook nil)

(defun prettytex--register-structure (table name props)
  (unless (and (stringp name) (not (string-empty-p name)) (plistp props))
    (user-error "Expected a name and a property list"))
  (set table (cons (cons name (copy-tree props))
                   (assoc-delete-all name (copy-sequence (symbol-value table)))))
  (run-hooks 'prettytex--structure-changed-hook))

;;;###autoload
(defun prettytex-register-environment (name &rest props)
  "Register environment NAME in Org and LaTeX, overriding declarations.
PROPS may specify :title, :role, :face, :argument (optional, required
or nil), and :end-display (a string, nil to hide, or source)."
  (unless (and (or (stringp (plist-get props :title))
                   (when-let* ((role (plist-get props :role)))
                     (prettytex--block-role (symbol-name role))))
               (memq (plist-get props :argument) '(nil optional required))
               (let ((end (plist-get props :end-display)))
                 (or (stringp end) (memq end '(nil source)))))
    (user-error "Invalid environment rule for %s" name))
  (prettytex--register-structure 'prettytex-environment-rules name props))

;;;###autoload
(defun prettytex-register-text-command (name &rest props)
  "Register a LaTeX command NAME with a braced argument.
Use :face for the argument and :prefix and :suffix for its delimiters.
A :kind may also select an existing handler such as heading or ref."
  (prettytex--register-structure 'prettytex-text-command-rules
                                (string-remove-prefix "\\" name) props))

(defun prettytex--block-role (name)
  (when (stringp name)
    (let ((key (downcase (string-remove-suffix "*" name))))
      (or (assoc key prettytex-block-labels)
          (cl-find-if (lambda (item)
                        (or (equal key (downcase (nth 1 item)))
                            (equal key (downcase (nth 2 item)))))
                      prettytex-block-labels)))))

(defun prettytex--resolve-environment (name bindings &optional seen preset)
  "Resolve NAME in BINDINGS, guarding against cycles through SEEN.
PRESET describes a known template declaration.  Manual rules override it.
An unknown opaque declaration blocks the fallback."
  (unless (or (member name seen) (> (length seen) 12))
    (let* ((declared (or preset (cadr (assoc (cons 'environment name) bindings))))
           (manual (cdr (assoc name prettytex-environment-rules)))
           ;; A presentation override does not start a new TeX counter.
           (props (cond ((and manual preset) (append manual preset))
                        ((and manual (plist-member declared :numbered))
                         (append manual (list :numbered (plist-get declared :numbered)
                                              :sibling (plist-get declared :sibling))))
                        (t (or manual declared))))
           (wrap (plist-get props :wrap)))
      (cond
       ((plist-get props :unsupported) nil)
       (wrap
        (when-let* ((base (prettytex--resolve-environment wrap bindings (cons name seen))))
          (append props base)))
       (t
        (let* ((ru (prettytex--russian-labels-p))
               (title (plist-get props :title))
               (translation (and (plist-get props :translate)
                                 ru
                                 (nth 1 (prettytex--block-role title))))
               (role (or (when-let* ((type (plist-get props :role)))
                           (prettytex--block-role (symbol-name type)))
                         (prettytex--block-role name)
                         (prettytex--block-role title))))
          (when (or role title)
            (plist-put
             (append props
                     (list :face (or (nth 3 role)
                                     (if (member (plist-get props :style) '("remark" "textit" "emph"))
                                         'prettytex-remark-face 'prettytex-theorem-face))
                           :argument 'optional :proof (equal (car role) "proof")))
             :title (or translation title
                        (and ru (not manual)
                             (cdr (assoc (string-remove-suffix "*" name)
                                         (plist-get (prettytex--class-labels) :titles))))
                        (nth (if ru 1 2) role))))))))))

(provide 'prettytex-environments)
;;; prettytex-environments.el ends here
