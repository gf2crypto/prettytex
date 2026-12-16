;;; prettytex-org.el --- Org syntax, folding, export and previews -*- lexical-binding: t; -*-

;;; Code:
(require 'prettytex)
(require 'org)
(require 'org-element)
(require 'org-fold)
(require 'org-pretty-math-auto)

(defgroup org-pretty-math nil "Org integration for PrettyTeX." :group 'prettytex)
(defvar org-fragtog-ignore-predicates)
(defvar prettytex-org-mode)
(defcustom org-pretty-math-auto-preview t
  "Allow Hybrid to run LaTeX when Pretty cannot display a formula.
Leave this off when editing untrusted documents."
  :group 'org-pretty-math :type 'boolean)

(defun prettytex-org--make-fragment (beg end kind body)
  (make-prettytex-fragment
   :beg beg :end end :kind kind :body body
   :source (buffer-substring-no-properties beg end)
   :context (or prettytex-preamble-profile
                (unless prettytex--manual-default prettytex--auto-profile))))

(defun prettytex-org--wrapped-environment (beg)
  "Recognize a display split by Org into a paragraph, environment and paragraph."
  (save-excursion
    (when (and (looking-at (rx (group (or "\\[" "$$")) (* blank) "\n"))
               (string-blank-p (buffer-substring-no-properties (line-beginning-position) (point))))
      (let ((close (if (equal (match-string 1) "$$") "$$" "\\]")))
        (goto-char (match-end 0))
        (when (looking-at-p (rx (* blank) "\\begin{"))
          (let* ((item (org-element-context))
                 (value (org-element-property :value item)))
            (when (and (eq (org-element-type item) 'latex-environment)
                       (= (point) (org-element-property :post-affiliated item))
                       (<= (length value) 4096)
                       (string-match-p (rx string-start (* blank) "\\begin{"
                                           (or "aligned" "split" "gathered" "multlined"
                                               (regexp (regexp-opt prettytex--grid-names))) "}")
                                       value))
              (forward-char (length value))
              (when (looking-at (rx (* blank) (literal close) (group (* blank)) eol))
                (prettytex-org--make-fragment
                 beg (match-beginning 1) 'display (string-trim value))))))))))

(defun prettytex-org--fragment (beg)
  "Return a complete fragment at BEG, or nil outside Org math."
  (let* ((item (org-element-context))
         (value (org-element-property :value item)))
    (cond
     ((eq (org-element-type item) 'paragraph)
      (prettytex-org--wrapped-environment beg))
     ((and (eq (org-element-type item) 'latex-environment)
           (= beg (org-element-property :post-affiliated item)))
      ;; Keep affiliated #+NAME and #+CAPTION outside either representation.
      (let* ((end (+ beg (length (string-trim-right value))))
             (case-fold-search nil)
             (math (and (<= (length value) 4100)
                        (string-match-p
                         (rx string-start (* blank) "\\begin{"
                             (or (seq (or "equation" "eqnarray" "align" "gather" "multline") (? "*"))
                                 "aligned" "split" "gathered" "multlined" "tabular"
                                 (regexp (regexp-opt prettytex--grid-names))) "}")
                         value))))
        (prettytex-org--make-fragment
         beg end 'environment (and math (substring-no-properties value 0 (- end beg))))))
     ((and (eq (org-element-type item) 'latex-fragment)
           (= beg (org-element-property :begin item))
           value (string-match-p (rx string-start (or "\\(" "\\[" "$")) value))
      (let ((end (- (org-element-property :end item)
                    (org-element-property :post-blank item)))
            (n (if (and (string-prefix-p "$" value)
                        (not (string-prefix-p "$$" value))) 1 2)))
        (when (and (= (- end beg) (length value)) (> (length value) (* 2 n)))
          (prettytex-org--make-fragment
           beg end (if (string-match-p (rx string-start (or "\\[" "$$")) value)
                       'display 'inline)
           (and (<= (length value) 4100) (substring-no-properties value n (- n))))))))))

(defun prettytex-org--rewind ()
  "Find a fragment spanning the beginning of a JIT region."
  (let* ((item (save-excursion
                 (when (looking-at-p (rx (* blank) (or "\\]" "$$") (* blank) eol))
                   (forward-line -1))
                 (org-element-context)))
         (beg (pcase (org-element-type item)
                ('latex-environment (org-element-property :post-affiliated item))
                ('latex-fragment (org-element-property :begin item)))))
    (when (and beg (<= (point-min) beg) (<= beg (point)))
      (goto-char beg)
      (when (and (eq (org-element-type item) 'latex-environment)
                 (not (bobp)))
        (forward-line -1)
        (unless (looking-at-p (rx (* blank) (or "\\[" "$$") (* blank) eol))
          (goto-char beg))))))

(defun org-pretty-math--unfold-block (beg end hide &optional spec)
  "Invalidate skipped math in an Org block revealed between BEG and END.
HIDE and SPEC are the visibility flag and folding spec used by Org."
  ;; TAB on a block bypasses org-cycle-hook.  Org refreshes the boundary
  ;; newlines, but the body can still be marked fontified from a hidden pass.
  (when-let* (((and (not hide) spec (bound-and-true-p prettytex-org-mode)
                    (memq prettytex-display '(pretty hybrid))))
              (block (org-fold-core-get-folding-spec-from-alias 'block))
              ((eq block (org-fold-core-get-folding-spec-from-alias spec))))
    ;; Before Org removes the folds we can limit even a buffer-wide
    ;; "show all" to the blocks that were actually hidden.
    (pcase-dolist (`(,start ,stop ,_) (org-fold-get-regions :specs block :from beg :to end))
      (jit-lock-refontify (max beg start) (min end stop)))))

(advice-add 'org-fold-core-region :before #'org-pretty-math--unfold-block)

(defun org-pretty-math--cycle (&optional state)
  (when prettytex-skip-hidden
    ;; JIT can mark hidden text fontified without rendering it.  Invalidate
    ;; the whole newly opened region, including lines below the window.
    (cond
     ((eq state 'all) (jit-lock-refontify))
     ((and (memq state '(children subtree)) (org-at-heading-p))
      (jit-lock-refontify (line-beginning-position)
                          (save-excursion (org-end-of-subtree t t))))
     (t (dolist (window (get-buffer-window-list nil nil 'visible))
          (jit-lock-refontify (window-start window) (window-end window t)))))))

(defun org-pretty-math--theme-updated (&rest _)
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (when (and prettytex-org-mode (eq prettytex-display 'hybrid))
        (org-pretty-math--preview-clear)
        (jit-lock-refontify)))))

(add-hook 'enable-theme-functions #'org-pretty-math--theme-updated)
(add-hook 'disable-theme-functions #'org-pretty-math--theme-updated)

(defun org-pretty-math--ignore-preview ()
  "Avoid a second, synchronous org-fragtog job with a different header."
  prettytex-org-mode)

(defun org-pretty-math--emphasis (limit)
  "Let Org style emphasis up to LIMIT, skipping markers inside math.
For example, the equals signs in two occurrences of x'=\\alpha can otherwise
turn the intervening prose into verbatim text before Org fontifies LaTeX."
  (let ((opener (format "\\([%s]\\|^\\)\\([~=*/_+]\\)"
                        (car org-emphasis-regexp-components))))
    (catch 'found
      (while (re-search-forward opener limit t)
        (let ((start (match-beginning 0)) (marker (match-beginning 2)) (end (point)))
          (goto-char start)
          ;; Ask the parser only for plausible pairs.  Overlays may not
          ;; exist yet, or may have been removed for editing at point.
          (when (and (looking-at (if (memq (char-after marker) '(?= ?~))
                                     org-verbatim-re org-emph-re))
                     (not (save-excursion
                            (goto-char marker)
                            (memq (org-element-type (org-element-context))
                                  '(latex-fragment latex-environment))))
                     (org-do-emphasis-faces end))
            (throw 'found t))
          (goto-char end))))))

(defun org-pretty-math--font-lock (fontify &rest args)
  "Run FONTIFY with ARGS and guard Org's emphasis matcher in this buffer."
  ;; Preserve keyword order and pick up changes by org-modern.  Do not
  ;; mutate Org's shared rules or the cached list used outside this pass.
  (let ((font-lock-keywords
         (mapcar (lambda (rule)
                   (if (eq (car-safe rule) 'org-do-emphasis-faces)
                       (cons #'org-pretty-math--emphasis (cdr rule))
                     rule))
                 font-lock-keywords)))
    (apply fontify args)))

(defconst prettytex-org--adapter
  (make-prettytex-adapter
   :regexp (rx (or "\\(" "\\[" "$" (seq bol (* blank) "\\begin{")))
   :rewind #'prettytex-org--rewind :fragment #'prettytex-org--fragment
   :preview-property 'org-pretty-math-hybrid
   :offer (lambda (fragment)
            (org-pretty-math--preview-offer
             (prettytex-fragment-beg fragment) (prettytex-fragment-end fragment)))
   :clear #'org-pretty-math--preview-clear :move #'org-pretty-math--preview-move
   :resize #'org-pretty-math--preview-resize :rescan #'org-pretty-math--queue-preamble))

(defun prettytex-org--disable ()
  (remove-function (local 'font-lock-fontify-region-function) #'org-pretty-math--font-lock)
  (font-lock-flush)
  (org-pretty-math--auto-stop)
  (remove-hook 'org-pretty-math--notation-updated-hook #'prettytex--update-notation t)
  (remove-hook 'window-scroll-functions #'org-pretty-math--preview-schedule t)
  (remove-hook 'org-cycle-hook #'org-pretty-math--cycle t)
  (remove-hook 'before-change-functions #'org-pretty-math--preview-invalidate t)
  (remove-hook 'after-change-functions #'org-pretty-math--preview-invalidate t)
  (remove-hook 'change-major-mode-hook #'prettytex-org--disable t)
  (remove-hook 'org-fragtog-ignore-predicates #'org-pretty-math--ignore-preview t)
  (prettytex-core-stop)
  (setq org-pretty-math--preview-cache nil))

;;;###autoload
(define-minor-mode prettytex-org-mode
  "Display math in Org while keeping the fragment at point editable."
  :lighter " ∑"
  (cond
   ((not prettytex-org-mode)
    (when (eq prettytex--adapter prettytex-org--adapter) (prettytex-org--disable)))
   ((not (derived-mode-p 'org-mode))
    (setq prettytex-org-mode nil)
    (user-error "This mode requires Org"))
   ((and prettytex--adapter (not (eq prettytex--adapter prettytex-org--adapter)))
    (setq prettytex-org-mode nil)
    (user-error "Another PrettyTeX adapter is active"))
   ((not prettytex--adapter)
    (setq org-pretty-math--preview-cache (make-hash-table :test #'equal))
    (add-function :around (local 'font-lock-fontify-region-function)
                  #'org-pretty-math--font-lock)
    (add-hook 'window-scroll-functions #'org-pretty-math--preview-schedule nil t)
    (add-hook 'before-change-functions #'org-pretty-math--preview-invalidate nil t)
    (add-hook 'after-change-functions #'org-pretty-math--preview-invalidate nil t)
    (add-hook 'org-cycle-hook #'org-pretty-math--cycle nil t)
    (add-hook 'org-fragtog-ignore-predicates #'org-pretty-math--ignore-preview nil t)
    (add-hook 'change-major-mode-hook #'prettytex-org--disable nil t)
    (condition-case err
        (progn
          (org-pretty-math--auto-start)
          (add-hook 'org-pretty-math--notation-updated-hook #'prettytex--update-notation nil t)
          (prettytex-core-start prettytex-org--adapter))
      ((error quit)
       (setq prettytex-org-mode nil)
       (prettytex-org--disable)
       (signal (car err) (cdr err)))))))

(provide 'prettytex-org)
;;; prettytex-org.el ends here
