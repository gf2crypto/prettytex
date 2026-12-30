;;; prettytex-org.el --- Org syntax, folding, export and previews -*- lexical-binding: t; -*-

;;; Code:
(require 'prettytex)
(require 'org)
(require 'org-element)
(require 'org-fold)
(defgroup prettytex-org nil "Org integration for PrettyTeX." :group 'prettytex)
(require 'prettytex-org-auto)

(defvar org-fragtog-ignore-predicates)
(defvar prettytex-org-mode)
(declare-function org-element--cache-sync "org-element" (buffer &optional threshold future-change offset force))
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
             (extra (string-match-p
                     (rx string-start (* blank) "\\begin{"
                         (or "tabular" "tabularx" "longtable" "algorithm" "algorithm*" "pchstack") "}")
                     value)))
        (unless (and extra prettytex-org-math-only)
          (prettytex-org--make-fragment
           beg end 'environment
           (and (<= (length value) 4100)
                (or extra
                    (string-match-p
                     (rx string-start (* blank) "\\begin{"
                         (or (seq (or "equation" "eqnarray" "align" "gather" "multline") (? "*"))
                             "aligned" "split" "gathered" "multlined"
                             (regexp (regexp-opt prettytex--grid-names))) "}")
                     value))
                (substring-no-properties value 0 (- end beg)))))))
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

(defvar-local prettytex-org--checked-line nil
  "One line start where Org found no math continuing from above.")

(defvar-local prettytex-org--checked-tick nil)

(defun prettytex-org--rewind ()
  "Find a fragment spanning the beginning of a JIT region."
  (if (and (eq (point) prettytex-org--checked-line)
           (eq (buffer-chars-modified-tick) prettytex-org--checked-tick)
           (not (buffer-narrowed-p)))
      ;; For graphical redisplay keep the synchronization normally done by
      ;; org-element-at-point before parsing.  In batch this creates extra
      ;; work for each edit without saving any time drawing the window.
      (when (and (display-graphic-p) org-element-use-cache
                 (fboundp 'org-element--cache-sync))
        (org-element--cache-sync (current-buffer) (point)))
    (let* ((closing (looking-at-p (rx (* blank) (or "\\]" "$$") (* blank) eol)))
           (item (save-excursion
                   (when closing (forward-line -1))
                   (org-element-context)))
           (beg (pcase (org-element-type item)
                  ('latex-environment (org-element-property :post-affiliated item))
                  ('latex-fragment (org-element-property :begin item)))))
      (setq prettytex-org--checked-line
            ;; Cache only the decision to stay on this line.  In particular,
            ;; never remember the look-behind for a display's closing line.
            (and (not closing)
                 (memq (org-element-type item) '(paragraph headline plain-list))
                 (not (buffer-narrowed-p)) (point))
            prettytex-org--checked-tick (buffer-chars-modified-tick))
      (when (and beg (<= (point-min) beg) (<= beg (point)))
        (goto-char beg)
        (when (and (eq (org-element-type item) 'latex-environment)
                   (not (bobp)))
          (forward-line -1)
          (unless (looking-at-p (rx (* blank) (or "\\[" "$$") (* blank) eol))
            (goto-char beg)))))))

(defun prettytex-org--unfold-block (beg end hide &optional spec)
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

(defvar prettytex-org--handlers
  '((org-fold-core-region prettytex-org--unfold-block :before)))

(defun prettytex-org--cycle (&optional state)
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

(defun prettytex-org--fit-cell (ov)
  "Keep the original space occupied by OV in a native Org table."
  (let* ((source (buffer-substring-no-properties (overlay-start ov) (overlay-end ov)))
         (text (overlay-get ov 'display))
         (faces face-remapping-alist)
         (table composition-function-table)
         (graphic (display-graphic-p))
         (gap (if graphic
                  (with-temp-buffer
                    (setq-local face-remapping-alist faces composition-function-table table)
                    (insert (propertize source 'face 'org-table))
                    (let ((width (car (buffer-text-pixel-size nil nil t))))
                      (erase-buffer)
                      (insert text)
                      (- width (car (buffer-text-pixel-size nil nil t)))))
                (- (string-width source) (string-width text)))))
    (cond
     ((or (< gap 0) (overlay-get ov 'prettytex-breaks) (string-search "\n" text))
      (delete-overlay ov))
     (t
      (overlay-put ov 'prettytex-fit #'prettytex-org--fit-cell)
      (overlay-put ov 'after-string
                   (when (> gap 0)
                     (if graphic (propertize " " 'display (list 'space :width (list gap)))
                       (make-string gap ?\s))))))))

(defun prettytex-org--table-math (ov)
  "Reserve width only for inline math in a pipe-delimited Org row."
  (save-excursion
    (goto-char (overlay-start ov))
    (beginning-of-line)
    (when (and (looking-at-p (rx (* blank) "|"))
               (<= (overlay-end ov) (line-end-position)))
      (prettytex-org--fit-cell ov))))

(defun prettytex-org--ignore-preview ()
  "Avoid a second, synchronous org-fragtog job with a different header."
  prettytex-org-mode)

(defun prettytex-org--emphasis (limit)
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

(defun prettytex-org--font-lock (fontify &rest args)
  "Run FONTIFY with ARGS and guard Org's emphasis matcher in this buffer."
  ;; Preserve keyword order and pick up changes by org-modern.  Do not
  ;; mutate Org's shared rules or the cached list used outside this pass.
  (let ((font-lock-keywords
         (mapcar (lambda (rule)
                   (if (eq (car-safe rule) 'org-do-emphasis-faces)
                       (cons #'prettytex-org--emphasis (cdr rule))
                     rule))
                 font-lock-keywords)))
    (apply fontify args)))

(defvar-local prettytex-org--word-edit nil
  "Kind of local edit, either prose, math or nil for a possible syntax change.")

(defun prettytex-org--letters-p (beg end)
  (and (<= (- end beg) 512)
       (progn (goto-char beg)
              (skip-chars-forward "[:alpha:] \t" end)
              (= (point) end))))

(defun prettytex-org--prose-start-p (limit)
  "Look back to the line start or a displayed formula before plain words."
  (skip-chars-backward "[:alpha:] \t" limit)
  (or (bolp)
      ;; Leave a separator intact.  A change immediately after a dollar
      ;; can invalidate the delimiter and must recheck the whole line.
      (when (memq (char-after) '(?\s ?\t))
        (when (memq (char-before) '(?, ?. ?\; ?: ?! ??)) (backward-char))
        (and (> (point) limit)
             (get-char-property (1- (point)) 'prettytex-math)
             (not (get-char-property (point) 'prettytex-math))))))

(defun prettytex-org--local-edit (beg end)
  "Classify edits with an unchanged letter to the left of BEG."
  (when (prettytex-org--letters-p beg end)
    (goto-char beg)
    (let ((limit (max (point-min) (- beg 512))))
      (skip-chars-backward " \t" limit)
      (when (< (skip-chars-backward "[:alpha:]" limit) 0)
        (cond
         ;; An open formula needs checking on exit.  Avoid extending
         ;; a control word or an environment name.
         ((and prettytex--current (< (car prettytex--current) beg)
               (< end (cdr prettytex--current)) (> (point) limit)
               (or (memq (char-before) '(?$ ?\( ?+ ?- ?= ?\s ?\t))
                   ;; A script may be exposed alone or with the whole
                   ;; formula when point was already there at JIT time.
                   (and (eq (char-before) ?{)
                        (> (point) (1+ (car prettytex--current)))
                        (memq (char-before (1- (point))) '(?_ ?^)))))
          'math)
         ((and (prettytex-org--prose-start-p limit)
               (progn (goto-char end)
                      (skip-chars-forward "[:alpha:]" (min (point-max) (+ end 512)))
                      (or (eolp) (memq (char-after) '(?\s ?\t)))))
          'prose))))))

(defun prettytex-org--before-change (beg end)
  (unless (eq (buffer-chars-modified-tick) prettytex-org--checked-tick)
    (setq prettytex-org--checked-line nil))
  (setq prettytex-org--word-edit (save-excursion (prettytex-org--local-edit beg end))))

(defun prettytex-org--after-change (beg end _old-length)
  "Retain only a previously verified start on the same line."
  (save-excursion
    (unless (and prettytex-org--word-edit (prettytex-org--letters-p beg end))
      (setq prettytex-org--word-edit nil))
    (if (and prettytex-org--word-edit prettytex-org--checked-line
             (not (buffer-narrowed-p))
             (= prettytex-org--checked-line (line-beginning-position)))
        (setq prettytex-org--checked-tick (buffer-chars-modified-tick))
      (setq prettytex-org--checked-line nil))))

(defun prettytex-org--change-region (_from _to beg end)
  "Keep neighboring displays during plain prose edits."
  (when (and (eq prettytex-org--word-edit 'prose)
             (prettytex-org--letters-p beg end))
    'local))

(defconst prettytex-org--adapter
  (make-prettytex-adapter
   :regexp (rx (or "\\(" "\\[" "$" (seq bol (* blank) "\\begin{")))
   :rewind #'prettytex-org--rewind :fragment #'prettytex-org--fragment
   :change-region #'prettytex-org--change-region
   :preview-property 'prettytex-preview
   :discard #'prettytex--preview-modified
   :offer #'prettytex--preview-offer
   :clear #'prettytex--preview-clear :move #'prettytex--preview-move
   :resize #'prettytex--preview-resize :rescan #'prettytex-org--queue-preamble))

(defun prettytex-org--disable ()
  (prettytex--release-handlers 'prettytex-org--handlers)
  (remove-function (local 'font-lock-fontify-region-function) #'prettytex-org--font-lock)
  (font-lock-flush)
  (prettytex-org--auto-stop)
  (remove-hook 'prettytex-org--notation-updated-hook #'prettytex--update-notation t)
  (remove-hook 'org-cycle-hook #'prettytex-org--cycle t)
  (remove-hook 'prettytex--inline-shown-hook #'prettytex-org--table-math t)
  (remove-hook 'before-change-functions #'prettytex-org--before-change t)
  (remove-hook 'after-change-functions #'prettytex-org--after-change t)
  (setq prettytex-org--word-edit nil prettytex-org--checked-line nil
        prettytex-org--checked-tick nil)
  (remove-hook 'before-change-functions #'prettytex-org--preview-invalidate t)
  (remove-hook 'after-change-functions #'prettytex-org--preview-invalidate t)
  (remove-hook 'change-major-mode-hook #'prettytex-org--disable t)
  (remove-hook 'org-fragtog-ignore-predicates #'prettytex-org--ignore-preview t)
  (prettytex-core-stop)
  (prettytex--preview-disable))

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
    (prettytex--preview-enable prettytex-org--backend)
    (prettytex--use-handlers 'prettytex-org--handlers)
    (add-function :around (local 'font-lock-fontify-region-function)
                  #'prettytex-org--font-lock)
    (add-hook 'before-change-functions #'prettytex-org--before-change nil t)
    (add-hook 'after-change-functions #'prettytex-org--after-change -5 t)
    (add-hook 'before-change-functions #'prettytex-org--preview-invalidate nil t)
    (add-hook 'after-change-functions #'prettytex-org--preview-invalidate nil t)
    (add-hook 'org-cycle-hook #'prettytex-org--cycle nil t)
    (add-hook 'prettytex--inline-shown-hook #'prettytex-org--table-math nil t)
    (add-hook 'org-fragtog-ignore-predicates #'prettytex-org--ignore-preview nil t)
    (add-hook 'change-major-mode-hook #'prettytex-org--disable nil t)
    (condition-case err
        (progn
          (prettytex-org--auto-start)
          (add-hook 'prettytex-org--notation-updated-hook #'prettytex--update-notation nil t)
          (prettytex-core-start prettytex-org--adapter))
      ((error quit)
       (setq prettytex-org-mode nil)
       (prettytex-org--disable)
       (signal (car err) (cdr err)))))))

(provide 'prettytex-org)
;;; prettytex-org.el ends here
