;;; prettytex-cu.el --- Central University LaTeX environments -*- lexical-binding: t; -*-

;;; Commentary:
;; CU uses article, so use the declarations that actually reach the
;; fragment.  Nothing here installs global aliases for short names like Q.

;;; Code:
(require 'prettytex-master)

(defun prettytex-cu--binding (name bindings)
  (assoc (cons 'environment name) bindings))

(defconst prettytex-cu--boxes
  '(("Th" theorem "Теорема" "theoremcount")
    ("Def" definition "Определение" "defcount")
    ("Lem" lemma "Лемма" "lemcount")
    ("Prop" proposition "Утверждение" "propcount")
    ("Con" corollary "Следствие" "concount")
    ("Ex" exmpl "Пример" "excount")
    ("Pb" problem "Задача" "pbcount")
    ("Term" definition "Термин" "termcount")
    ("Note" remark "Замечание" "notecount")
    ("Proof" proof "Доказательство")
    ("Sol" proof "Решение")
    ("Idea" remark "Ключевая идея")
    ("Clue" remark "Подсказка")
    ("Tip" remark "Совет")
    ("Important" remark "Важно")
    ("Spoiler" remark "Спойлер")
    ("Q" problem "Вопрос" "questioncount")
    ("Ans" remark "Ответ" "anscount")
    ("NoteInside" remark "Замечание" "notecount")
    ("PropInside" proposition "Утверждение" "propcount"))
  "CU environment, semantic role, printed title and optional counter.")

(defun prettytex-cu--boxes-file (bindings)
  "Recognize the two characteristic declarations in one active boxes.tex."
  (let* ((th (prettytex-cu--binding "Th" bindings))
         (file (nth 2 th)))
    (when (and (stringp file) (equal (file-name-nondirectory file) "boxes.tex")
               (equal (plist-get (cadr th) :signature) "O{}O{}O{}"))
      (let ((pb (prettytex-cu--binding "Pb" bindings)))
        (when (and (equal file (nth 2 pb))
                   (equal (plist-get (cadr pb) :signature) "O{}O{}O{}"))
          file)))))

;;;###autoload
(defun prettytex-cu-p (&optional pos)
  "Whether all active LaTeX inclusion paths use CU at POS (default point).
Consult only the already resolved preamble, without running TeX."
  (and (bound-and-true-p prettytex-latex-mode)
       prettytex--master-paths
       (cl-every (lambda (path)
                   (let ((points (cdr path)))
                     (prettytex-cu--boxes-file
                      (cdr (aref points (prettytex--checkpoint points (or pos (point))))))))
                 prettytex--master-paths)))

(defun prettytex-cu--rule (name bindings)
  "Return a CU presentation rule for the active declaration of NAME."
  (when-let* ((entry (or (assoc name prettytex-cu--boxes) (equal name "asideblock")))
              (file (prettytex-cu--boxes-file bindings))
              (decl (prettytex-cu--binding name bindings))
              (signature (plist-get (cadr decl) :signature)))
    (if (equal name "asideblock")
        (when (and (equal signature "m")
                   (equal (nth 2 decl) (expand-file-name "brief_blocks.tex"
                                                         (file-name-directory file))))
          '(:title "" :role definition :argument required :title-argument t :numbered nil))
      (let* ((counter (nth 3 entry))
             (options (cond ((equal name "Note") '(mode default-num))
                            ((not counter) '(mode))
                            ((member name '("Q" "Ans" "NoteInside" "PropInside")) '(num))
                            (t '(mode colors num)))))
        (when (and (equal file (nth 2 decl))
                   (equal signature (pcase (length options)
                                      (3 "O{}O{}O{}") (2 "O{}O{num}") (1 "O{}"))))
          (list :title (nth 2 entry) :role (nth 1 entry)
                :argument nil :cu-options options :sibling counter))))))

(defun prettytex-cu--options (rule close)
  "Consume literal CU options up to CLOSE and return a per-use copy of RULE.
An omitted Note number means num, while an explicit empty option disables it.
Keep unfamiliar or unfinished markup visible."
  (let ((case-fold-search nil) numbered)
    (catch 'invalid
      (dolist (kind (plist-get rule :cu-options))
        (let ((value (when (save-excursion (skip-chars-forward " \t\r\n" close)
                                           (eq (char-after) ?\[))
                       (skip-chars-forward " \t\r\n" close)
                       (unless (and (looking-at (rx "[" (group (* (in "a-zA-Z, \t"))) "]"))
                                    (<= (match-end 0) close))
                         (throw 'invalid nil))
                       (goto-char (match-end 0))
                       (match-string-no-properties 1))))
          (pcase kind
            ('mode (unless (member value '(nil "" "wide" "oneline" "twolines"))
                     (throw 'invalid nil)))
            ('colors (when (and value (not (string-empty-p value))
                                (not (cl-every (lambda (c) (member (string-trim c)
                                                                 '("blue" "red" "black")))
                                               (split-string value ","))))
                       (throw 'invalid nil)))
            (_ (unless (member value '(nil "" "num")) (throw 'invalid nil))
               (setq numbered (if value (equal value "num") (eq kind 'default-num)))))))
      (unless (save-excursion (skip-chars-forward " \t\r\n" close)
                              (eq (char-after) ?\[))
        (append (list :numbered numbered) rule)))))

(provide 'prettytex-cu)
;;; prettytex-cu.el ends here
