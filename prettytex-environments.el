;;; prettytex-environments.el --- Shared mathematical block roles -*- lexical-binding: t; -*-

;;; Code:
(require 'prettytex)

(defgroup prettytex-environments nil
  "Titles and faces of mathematical environments."
  :group 'prettytex)

(defcustom org-pretty-math-block-language 'auto
  "Choose label language from the document or explicitly."
  :type '(choice (const auto) (const ru) (const en)))
(defcustom org-pretty-math-block-labels
  '(("definition" "Определение" "Definition" org-pretty-math-definition-face)
    ("theorem" "Теорема" "Theorem" org-pretty-math-theorem-face)
    ("lemma" "Лемма" "Lemma" org-pretty-math-lemma-face)
    ("proposition" "Предложение" "Proposition" org-pretty-math-proposition-face)
    ("corollary" "Следствие" "Corollary" org-pretty-math-corollary-face)
    ("problem" "Задача" "Problem" org-pretty-math-problem-face)
    ("proof" "Доказательство" "Proof" org-pretty-math-proof-face)
    ("remark" "Замечание" "Remark" org-pretty-math-remark-face)
    ("exmpl" "Пример" "Example" org-pretty-math-example-face))
  "Names of special blocks with Russian and English titles and label faces."
  :type '(repeat (list string string string face)))
(defcustom org-pretty-math-proof-end "□"
  "End mark for proofs.  Nil disables it."
  :type '(choice (const nil) string))
(defface org-pretty-math-theorem-face '((t :inherit (success default) :weight bold))
  "Theorem heading.")
(defface org-pretty-math-definition-face '((t :inherit (font-lock-type-face default) :weight bold))
  "Definition heading.")
(defface org-pretty-math-lemma-face '((t :inherit org-pretty-math-theorem-face))
  "Lemma heading.")
(defface org-pretty-math-proposition-face '((t :inherit org-pretty-math-theorem-face))
  "Proposition heading.")
(defface org-pretty-math-corollary-face '((t :inherit org-pretty-math-theorem-face))
  "Corollary heading.")
(defface org-pretty-math-problem-face '((t :inherit (font-lock-constant-face default) :weight bold))
  "Problem heading.")
(defface org-pretty-math-proof-face '((t :inherit default :slant italic))
  "Proof heading.")
(defface org-pretty-math-proof-end-face '((t :inherit default :slant normal))
  "End mark, kept upright even when the proof heading is italic.")
(defface org-pretty-math-remark-face '((t :inherit (font-lock-constant-face default) :slant italic))
  "Remark heading.")
(defface org-pretty-math-example-face '((t :inherit org-pretty-math-remark-face))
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
      (or (assoc key org-pretty-math-block-labels)
          (cl-find-if (lambda (item)
                        (or (equal key (downcase (nth 1 item)))
                            (equal key (downcase (nth 2 item)))))
                      org-pretty-math-block-labels)))))

(defun prettytex--resolve-environment (name bindings &optional seen)
  "Resolve NAME in BINDINGS.  An opaque declaration blocks the fallback."
  (unless (or (member name seen) (> (length seen) 12))
    (let* ((props (or (cdr (assoc name prettytex-environment-rules))
                      (cadr (assoc (cons 'environment name) bindings))))
           (wrap (plist-get props :wrap)))
      (cond
       ((plist-get props :unsupported) nil)
       (wrap
        (when-let* ((base (prettytex--resolve-environment wrap bindings (cons name seen))))
          (append props base)))
       (t
        (let* ((title (plist-get props :title))
               (role (or (when-let* ((type (plist-get props :role)))
                           (prettytex--block-role (symbol-name type)))
                         (prettytex--block-role name)
                         (prettytex--block-role title))))
          (when (or role title)
            (append props
                    (list :title (or title (nth (if (eq org-pretty-math-block-language 'ru) 1 2)
                                                 role))
                          :face (or (nth 3 role)
                                    (if (member (plist-get props :style) '("remark" "textit" "emph"))
                                        'org-pretty-math-remark-face 'org-pretty-math-theorem-face))
                          :argument 'optional :proof (equal (car role) "proof"))))))))))

(provide 'prettytex-environments)
;;; prettytex-environments.el ends here
