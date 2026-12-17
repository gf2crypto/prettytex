;;; prettytex-latex-appearance.el --- Reversible AUCTeX markup -*- lexical-binding: t; -*-

;;; Commentary:
;; Keep the argument in the buffer.  Only delimiter overlays replace text,
;; so nested commands, math, search and AUCTeX navigation remain available.
;; One owner tracks all pieces of a command for editing and invalidation.

;;; Code:
(require 'prettytex-latex)
(require 'prettytex-fold)
(require 'prettytex-references)
(require 'jit-lock)

(declare-function LaTeX-current-environment "latex" (&optional arg))
(declare-function TeX-escaped-p "tex" (&optional pos))
(declare-function TeX-in-comment "tex" ())
(defvar prettytex-latex-appearance-mode)
(defvar-local prettytex--revealed-command nil)
(defvar-local prettytex--reference-overlays nil)
(defvar-local prettytex--proof-ends nil)
(defvar-local prettytex--proof-dirty nil)

(defcustom prettytex-latex-appearance-features
  '(text headings metadata preamble environments lists references annotations comments directives)
  "Groups of visual rules enabled by the LaTeX appearance mode."
  :type '(set (const text) (const headings) (const metadata) (const preamble)
              (const environments) (const lists)
              (const references) (const annotations) (const comments) (const directives))
  :group 'prettytex)

(defcustom prettytex-environment-end-display nil
  "Ordinary end marker: hide it with nil, show source, or use a string."
  :type '(choice (const nil) (const source) string) :group 'prettytex)

(defcustom prettytex-latex-item-markers
  '(("itemize" . "•") ("enumerate" . "‣") ("description" . "•"))
  "Unlabelled item markers.  Never count items to guess a number."
  :type '(alist :key-type string :value-type string) :group 'prettytex)

(defcustom prettytex-latex-comment-faces
  '((comments . shadow) (directives . font-lock-preprocessor-face))
  "Faces for ordinary comments and editor directives."
  :type '(alist :key-type symbol :value-type face) :group 'prettytex)

(defconst prettytex--text-commands
  '(("textbf" :face (:weight bold))
    ("textit" :face (:slant italic))
    ("emph" :face italic)
    ("textsl" :face (:slant oblique))
    ("textsc" :kind caps :face (:slant normal))
    ("texttt" :face font-latex-verbatim-face)
    ("textrm" :face (:inherit default :slant normal))
    ("textsf" :face variable-pitch)
    ("underline" :face underline)
    ("title" :kind metadata :face font-latex-sectioning-0-face)
    ("author" :kind metadata :face default)
    ("date" :kind metadata :face shadow)
    ("part" :kind heading :face font-latex-sectioning-0-face)
    ("chapter" :kind heading :face font-latex-sectioning-1-face)
    ("section" :kind heading :face font-latex-sectioning-2-face)
    ("subsection" :kind heading :face font-latex-sectioning-3-face)
    ("subsubsection" :kind heading :face font-latex-sectioning-4-face)
    ("paragraph" :kind heading :face font-latex-sectioning-5-face)
    ("subparagraph" :kind heading :face font-latex-sectioning-5-face)
    ("caption" :kind caption :face italic :prefix "Caption. ")
    ("footnote" :kind footnote :prefix "〔" :suffix "〕")
    ("label" :kind label)
    ("ref" :kind ref) ("eqref" :kind eqref) ("autoref" :kind autoref)
    ("cref" :kind cref) ("cite" :kind cite)
    ("item" :kind item)))
(defconst prettytex--sizes
  '(("tiny" . 0.6) ("scriptsize" . 0.7) ("footnotesize" . 0.8) ("small" . 0.9)
    ("normalsize" . 1.0) ("large" . 1.2) ("Large" . 1.44) ("LARGE" . 1.73)
    ("huge" . 2.07) ("Huge" . 2.49)))

(defun prettytex--structure-drop (owner)
  (when (eq owner prettytex--revealed-command) (setq prettytex--revealed-command nil))
  (when (overlay-get owner 'prettytex-proof-start)
    (setq prettytex--proof-ends (delq owner prettytex--proof-ends)))
  (when (overlay-get owner 'prettytex-reference)
    (setq prettytex--reference-overlays (delq owner prettytex--reference-overlays)))
  (dolist (part (overlay-get owner 'prettytex-parts)) (delete-overlay part))
  (delete-overlay owner))

(defun prettytex--structure-discard (beg end)
  "Retire whole commands even when a fold only covers one delimiter."
  (dolist (ov (overlays-in beg end))
    (when (and (overlay-buffer ov) (overlay-get ov 'prettytex-structure))
      (jit-lock-refontify (overlay-start ov) (overlay-end ov))
      (prettytex--structure-drop ov))))

(defun prettytex--structure-clear ()
  (setq prettytex--revealed-command nil prettytex--reference-overlays nil
        prettytex--proof-ends nil prettytex--proof-dirty nil)
  (save-restriction
    (widen)
    (remove-overlays (point-min) (point-max) 'prettytex-appearance t)))

(defun prettytex--structure-owner (beg end name)
  (when (and (< beg end) (not (prettytex-latex--conflict beg end))
             (not (get-char-property beg 'display))
             (not (cl-some (lambda (ov)
                             (and (overlay-get ov 'prettytex-structure)
                                  (= (overlay-start ov) beg)))
                           (overlays-at beg))))
    (let ((ov (make-overlay beg end nil t nil)))
      (overlay-put ov 'prettytex-appearance t)
      (overlay-put ov 'prettytex-structure name)
      ov)))

(defun prettytex--structure-part (owner beg end display &optional face)
  (when (< beg end)
    (let ((ov (make-overlay beg end nil t nil)))
      (overlay-put ov 'prettytex-appearance t)
      (overlay-put ov 'prettytex-value display)
      (overlay-put ov 'display display)
      (when face (overlay-put ov 'face face))
      (overlay-put owner 'prettytex-parts (cons ov (overlay-get owner 'prettytex-parts)))
      ov)))

(defun prettytex--structure-show (owner reveal)
  (dolist (part (overlay-get owner 'prettytex-parts))
    (overlay-put part 'display (unless reveal (overlay-get part 'prettytex-value)))))

(defun prettytex--structure-line-command ()
  "Find a marker next to point in the indentation or trailing whitespace.
Vertical motion across an empty display string can land just past the
overlay's exclusive end.  Never cross a newline to find its owner."
  (save-excursion
    (skip-chars-backward " \t")
    (when (cond ((bolp) (skip-chars-forward " \t") (eq (char-after) ?\\))
                ((and (eq (char-before) ?\}) (looking-at-p "[ \t]*$"))
                 (backward-char) t))
      (cl-find-if
       (lambda (ov)
         (and (overlay-get ov 'prettytex-structure)
              (save-excursion
                (goto-char (overlay-start ov))
                (looking-at-p (rx "\\" (or "begin" "end" "title" "author" "date")
                                  (not (in "a-zA-Z@")))))))
       (overlays-at (point))))))

(defun prettytex--structure-move ()
  "Reveal the innermost command.  Keep the outer argument styled."
  (let (inner)
    (dolist (ov (overlays-at (point)))
      (when (and (overlay-get ov 'prettytex-structure)
                 (or (not inner) (> (overlay-start ov) (overlay-start inner))))
        (setq inner ov)))
    (unless inner (setq inner (prettytex--structure-line-command)))
    ;; Entering an embedded formula should reveal only its math source.
    (when (and inner prettytex--current
               (<= (car prettytex--current) (point)) (< (point) (cdr prettytex--current)))
      (setq inner nil))
    (unless (eq inner prettytex--revealed-command)
      (when prettytex--revealed-command
        (prettytex--structure-show prettytex--revealed-command nil))
      (when inner (prettytex--structure-show inner t))
      (setq prettytex--revealed-command inner))))

(defun prettytex--structure-replace (beg end name display &optional face)
  (when-let* ((owner (prettytex--structure-owner beg end name)))
    (prettytex--structure-part owner beg end display face)
    owner))

(defun prettytex--structure-argument (beg end name start stop prefix suffix face)
  (when-let* ((owner (prettytex--structure-owner beg end name)))
    (prettytex--structure-part owner beg start prefix face)
    (prettytex--structure-part owner start stop nil face)
    (prettytex--structure-part owner stop end suffix face)
    owner))

(defun prettytex--structure-group (&optional bracket)
  "Return the inner bounds of a balanced argument in the current paragraph."
  (skip-chars-forward " \n\t")
  (let ((beg (point)))
    (when (and (eq (char-after) (if bracket ?\[ ?{))
               (prettytex--tex-group bracket)
               ;; A commented brace can change which delimiter TeX sees.
               (not (save-excursion
                      (let ((end (point)) found)
                        (goto-char beg)
                        (while (and (not found) (search-forward "%" end t))
                          (unless (TeX-escaped-p (1- (point))) (setq found t)))
                        found))))
      (cons (1+ beg) (1- (point))))))

(defun prettytex-latex--fold-fields ()
  "Keep standalone title, author and date lines accessible for editing."
  (let (fields)
    (while (re-search-forward
            (rx bol (* blank) (group "\\" (or "title" "author" "date"))
                (not (in "a-zA-Z@"))) nil t)
      (let ((pos (match-beginning 1)) (start (match-beginning 0)))
        (goto-char (match-end 1))
        (when (and (not (prettytex-latex--excluded-end pos t))
                   (zerop (car (save-excursion (syntax-ppss pos)))))
          (skip-chars-forward " \t\n")
          (when (eq (char-after) ?\[) (prettytex--structure-group t))
          (when (prettytex--structure-group)
            (forward-line)
            (push (cons start (point)) fields)))))
    (nreverse fields)))

(defun prettytex-latex--fold-region ()
  "Use the adapter's protected-region index, never a chapter's master."
  (prettytex-latex--excluded-end (point-min))
  (when prettytex-latex--preamble
    (let ((case-fold-search nil))
      (goto-char (cdr prettytex-latex--preamble))
      (skip-chars-backward " \t")
      (when (bolp)
        (narrow-to-region (point-min) (point))
        (goto-char (car prettytex-latex--preamble))
        (let ((beg (line-beginning-position)))
          (forward-char (length "\\documentclass"))
          (prettytex-latex--skip-space)
          (when (eq (char-after) ?\[) (prettytex--tex-group t))
          (prettytex-latex--skip-space)
          (when-let* ((class (prettytex--tex-group))
                      ((string-match-p (rx bos (+ (or alnum (any "._/-"))) eos) class)))
            (list beg (point-max) class (prettytex-latex--fold-fields))))))))

(defun prettytex--structure-reference (beg kind bounds)
  (let* ((key (buffer-substring-no-properties (car bounds) (cdr bounds)))
         (label (eq kind 'label))
         (value (if label (concat "‹" key "›") (prettytex--reference-text kind key))))
    (when-let* ((value)
                (owner (prettytex--structure-replace beg (point) kind value
                                                     (if label 'shadow 'link))))
      (overlay-put owner 'help-echo (or (prettytex--reference-hint key) key))
      (unless label
        (overlay-put owner 'prettytex-reference t)
        (push owner prettytex--reference-overlays)))))

(defun prettytex--structure-item (beg name)
  (when (memq 'lists prettytex-latex-appearance-features)
    (let ((env (save-excursion (goto-char beg) (LaTeX-current-environment)))
          (end (point)))
      (when-let* ((marker (cdr (assoc env prettytex-latex-item-markers))))
        (skip-chars-forward " \t")
        (if (eq (char-after) ?\[)
            (when-let* ((label (prettytex--structure-group t)))
              (prettytex--structure-argument beg (point) name (car label) (cdr label) "" "" 'bold))
          (prettytex--structure-replace beg end name marker))))))

(defun prettytex--structure-text (beg name props)
  (let* ((kind (plist-get props :kind))
         (feature (pcase kind
                    ('heading 'headings)
                    ('metadata 'metadata)
                    ((or 'caption 'footnote) 'annotations)
                    ((or 'ref 'eqref 'cref 'autoref 'cite 'label) 'references)
                    (_ 'text))))
    (when (memq feature prettytex-latex-appearance-features)
      (cond ((and (memq kind '(heading caption ref eqref autoref cref))
                  (eq (char-after) ?*))
             (forward-char))
            ((memq kind '(heading caption metadata))
             (skip-chars-forward " \t\n")
             (when (eq (char-after) ?\[) (prettytex--structure-group t))))
      (when-let* ((bounds (prettytex--structure-group))
                  ((or (eq kind 'metadata) (< (car bounds) (cdr bounds)))))
        (let ((start (car bounds)) (stop (cdr bounds)))
          (cond
           ((= start stop) (prettytex--structure-replace beg (point) name ""))
           ((eq feature 'references) (prettytex--structure-reference beg kind bounds))
           ((and (eq kind 'caps)
                 (string-match-p (rx (any "\\{}$%")) (buffer-substring-no-properties start stop))))
           (t
            (when-let* ((owner (prettytex--structure-argument
                                beg (point) name start stop (or (plist-get props :prefix) "")
                                (or (plist-get props :suffix) "") (plist-get props :face))))
              (when (eq kind 'caps)
                (goto-char start)
                (while (re-search-forward "[[:lower:]]+" stop t)
                  (prettytex--structure-part owner (match-beginning 0) (point)
                                             (upcase (match-string-no-properties 0))
                                             '(:height 0.82))))))))))))

(defun prettytex--structure-size (beg scale)
  (let ((open (save-excursion (goto-char beg) (skip-chars-backward " \t") (1- (point))))
        (start (progn (skip-chars-forward " \t\n") (point))))
    (when (and (memq 'text prettytex-latex-appearance-features)
               (>= open (point-min)) (eq (char-after open) ?{)
               (not (TeX-escaped-p open))
               ;; Do not take a surrounding macro's argument delimiters.
               (not (save-excursion
                      (goto-char open)
                      (skip-chars-backward " \t")
                      (skip-chars-backward "a-zA-Z@")
                      (eq (char-before) ?\\))))
      (goto-char open)
      (when-let* ((bounds (prettytex--structure-group))
                  ((< start (cdr bounds))))
        (prettytex--structure-argument open (point) 'size start (cdr bounds)
                                       "" "" (list :height scale))))))

(defun prettytex--environment-rule (name pos)
  "Require agreement of all paths that reach POS."
  (let ((rules
         (mapcar (lambda (visit)
                   (let* ((points (cdr visit))
                          (entry (aref points (prettytex--checkpoint points pos))))
                     (prettytex--resolve-environment name (cdr entry))))
                 prettytex--master-paths)))
    (cond ((null rules) (prettytex--resolve-environment name nil))
          ((cl-every (lambda (rule) (equal rule (car rules))) (cdr rules)) (car rules)))))

(defun prettytex--environment-end (rule from to)
  (let ((mark (cond ((plist-member rule :end-display) (plist-get rule :end-display))
                    ((plist-get rule :proof) org-pretty-math-proof-end)
                    (t prettytex-environment-end-display))))
    (when (and mark (plist-get rule :proof) (not (eq mark 'source)))
      (save-excursion
        (goto-char from)
        (while (and mark (re-search-forward prettytex--proof-mark-regexp to t))
          (unless (prettytex-latex--protected-p (match-beginning 0)) (setq mark nil)))))
    mark))

(defun prettytex--structure-environment (beg)
  (when (> (length prettytex-latex--pairs) 0)
    (let* ((index (prettytex--checkpoint prettytex-latex--pairs beg))
           (entry (aref prettytex-latex--pairs index)))
      (when (= (car entry) beg)
        (pcase-let* ((`(,name ,open ,inside ,close ,end) (cdr entry))
                     (listp (assoc name prettytex-latex-item-markers))
                     (rule (if listp
                               (when (memq 'lists prettytex-latex-appearance-features)
                                 '(:title "" :argument nil))
                             (when (memq 'environments prettytex-latex-appearance-features)
                               (prettytex--environment-rule name open)))))
          (when (and rule (<= (point-min) open inside close end (point-max)))
            (goto-char inside)
            (let* ((argument (plist-get rule :argument))
                   (optional (eq argument 'optional))
                   (present (and argument
                                 (save-excursion (skip-chars-forward " \t\n" close)
                                                 (eq (char-after) (if optional ?\[ ?{)))))
                   (bounds (when present (prettytex--structure-group optional)))
                   (face (plist-get rule :face))
                   (title (plist-get rule :title)))
              (when (and (or (and bounds (<= (point) close))
                             (and (not present) (not (eq argument 'required))))
                         (not (and listp (looking-at-p "[ \t]*\\["))))
                (if (= beg open)
                    (if bounds
                        (prettytex--structure-argument beg (point) name (car bounds) (cdr bounds)
                                                       (concat title " (") ")." face)
                      (let ((note (plist-get rule :default)))
                        (prettytex--structure-replace
                         beg inside name
                         (if listp "" (concat title (when (and note (not (string-empty-p note)))
                                                     (concat " (" note ")")) "."))
                         face)))
                  (let ((value (prettytex--environment-end rule inside close)))
                    (unless (eq value 'source)
                      (when-let* ((owner (prettytex--structure-replace
                                          beg end name (or value "")
                                          'org-pretty-math-proof-end-face))
                                  ((plist-get rule :proof)))
                        (overlay-put owner 'prettytex-proof-start inside)
                        (push owner prettytex--proof-ends)))))))))))))

(defun prettytex--structure-comment (beg)
  (let* ((special (looking-at-p "[ \t]*\\(?:!\\|Local Variables:\\|TeX-\\|End:\\)"))
         (feature (if special 'directives 'comments)))
    (when (memq feature prettytex-latex-appearance-features)
      (prettytex--structure-replace beg (line-end-position) feature nil
                                    (alist-get feature prettytex-latex-comment-faces)))))

(defun prettytex--structure-at (beg name)
  (let* ((props (or (cdr (assoc name prettytex-text-command-rules))
                    (cdr (assoc name prettytex--text-commands))))
         (metadata (eq (plist-get props :kind) 'metadata))
         (size (cdr (assoc name prettytex--sizes))))
    (when (and (or props size (member name '("begin" "end" "%")))
               (not (invisible-p beg))
               (not (TeX-escaped-p beg))
               (not (save-excursion (goto-char beg) (TeX-in-comment)))
               ;; The math index excludes a label's own argument as well.
               (or (not metadata) (zerop (car (save-excursion (syntax-ppss beg)))))
               (or (not (prettytex-latex--excluded-end beg metadata))
                   (and (equal name "label")
                        (or (= beg (point-min))
                            (not (prettytex-latex--excluded-end (1- beg))))))
               (not (prettytex-latex--at beg)))
      (cond
       ((equal name "%") (prettytex--structure-comment beg))
       ((member name '("begin" "end")) (prettytex--structure-environment beg))
       ((eq (plist-get props :kind) 'item) (prettytex--structure-item beg name))
       (t
        (save-restriction
          (narrow-to-region (point-min) (save-excursion (prettytex-latex--finish)))
          (if size (prettytex--structure-size beg size)
            (prettytex--structure-text beg name props))))))))

(defun prettytex--structure-fontify (from to)
  (when (and prettytex-latex-appearance-mode (memq prettytex-display '(pretty hybrid)))
    (prettytex--fold-update)
    (save-match-data
      (save-excursion
        (let ((case-fold-search nil))
          (goto-char to)
          (setq to (line-end-position))
          (goto-char from)
          (beginning-of-line)
          (while (re-search-forward (rx (or "%" (seq "\\" (group (+ (in "a-zA-Z@")))))) to t)
            (let ((beg (match-beginning 0)) (name (or (match-string-no-properties 1) "%")))
              (save-excursion (prettytex--structure-at beg name))
              (when (and (equal name "%") (not (TeX-escaped-p beg))) (end-of-line)))))))
    (prettytex--structure-move))
  nil)

(defun prettytex--proof-edit-p (beg end)
  "Check only lines touched by the edit, before and after the change."
  (when prettytex--proof-ends
    (save-match-data
      (save-excursion
        (let ((limit (progn (goto-char end) (line-end-position))))
          (goto-char beg)
          (beginning-of-line)
          (re-search-forward prettytex--proof-mark-regexp limit t))))))

(defun prettytex--structure-before-change (beg end)
  (setq prettytex--proof-dirty (prettytex--proof-edit-p beg end)))

(defun prettytex--structure-change (beg end _len)
  "Revisit edited commands, including the two ends of a changed block."
  (when (memq prettytex-display '(pretty hybrid))
    (save-match-data
      (save-excursion
        (when prettytex--references
          (setq prettytex--references nil)
          (mapc #'prettytex--structure-drop prettytex--reference-overlays)
          (setq prettytex--reference-overlays nil))
        (let ((from (progn (goto-char beg) (line-beginning-position)))
              (to (progn (goto-char end) (line-end-position))))
          (prettytex--structure-discard from to)
          (jit-lock-refontify from to)
          ;; Proof marks can be added or removed anywhere in the body.
          (when (or prettytex--proof-dirty (prettytex--proof-edit-p beg end))
            (dolist (owner prettytex--proof-ends)
              (when (and (overlay-buffer owner)
                         (<= (overlay-get owner 'prettytex-proof-start) end (overlay-start owner)))
                (jit-lock-refontify (overlay-start owner) (overlay-end owner))
                (prettytex--structure-drop owner)))))))))

(defun prettytex--structure-refresh-all ()
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (when prettytex-latex-appearance-mode
        (prettytex--structure-clear)
        (jit-lock-refontify)))))

(defconst prettytex--structure-handlers
  '((prettytex--structure-changed-hook prettytex--structure-refresh-all)))

;;;###autoload
(define-minor-mode prettytex-latex-appearance-mode
  "Show LaTeX structure in Pretty and Hybrid.  Keep the source editable."
  :lighter nil
  (cond
   (prettytex-latex-appearance-mode
    (unless (bound-and-true-p prettytex-latex-mode)
      (setq prettytex-latex-appearance-mode nil)
      (user-error "Enable prettytex-latex-mode first"))
    (prettytex--use-handlers 'prettytex--structure-handlers)
    (setq prettytex-latex--excluded nil
          prettytex--build-files-function #'prettytex--read-references)
    (if (memq 'preamble prettytex-latex-appearance-features)
        (prettytex--fold-start #'prettytex-latex--fold-region)
      (prettytex--fold-stop))
    (add-hook 'before-change-functions #'prettytex--structure-before-change nil t)
    (add-hook 'prettytex--before-refresh-hook #'prettytex--structure-clear nil t)
    (add-hook 'prettytex-latex--yield-hook #'prettytex--structure-discard nil t)
    (add-hook 'after-change-functions #'prettytex--structure-change 85 t)
    (add-hook 'post-command-hook #'prettytex--structure-move 85 t)
    (add-hook 'after-save-hook #'prettytex--master-queue nil t)
    (jit-lock-register #'prettytex--structure-fontify)
    (prettytex--master-update-outputs))
   (prettytex--build-files-function
    (prettytex--fold-stop)
    (prettytex--release-handlers 'prettytex--structure-handlers)
    (remove-hook 'before-change-functions #'prettytex--structure-before-change t)
    (setq prettytex-latex--pairs [])
    (remove-hook 'prettytex--before-refresh-hook #'prettytex--structure-clear t)
    (remove-hook 'prettytex-latex--yield-hook #'prettytex--structure-discard t)
    (remove-hook 'after-change-functions #'prettytex--structure-change t)
    (remove-hook 'post-command-hook #'prettytex--structure-move t)
    (remove-hook 'after-save-hook #'prettytex--master-queue t)
    (jit-lock-unregister #'prettytex--structure-fontify)
    (setq prettytex--build-files-function nil prettytex--references nil)
    (prettytex--structure-clear)
    (when (bound-and-true-p prettytex-latex-mode) (prettytex--master-update-outputs)))))

(provide 'prettytex-latex-appearance)
;;; prettytex-latex-appearance.el ends here
