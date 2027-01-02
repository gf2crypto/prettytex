;;; prettytex-latex-appearance.el --- Reversible AUCTeX markup -*- lexical-binding: t; -*-

;;; Commentary:
;; Keep the argument in the buffer.  Only delimiter overlays replace text,
;; so nested commands, math, search and AUCTeX navigation remain available.
;; One owner tracks all pieces of a command for editing and invalidation.

;;; Code:
(require 'prettytex-latex)
(require 'prettytex-fold)
(require 'prettytex-links)
(require 'prettytex-graphics)
(require 'prettytex-beamer)
(require 'prettytex-cu)
(require 'jit-lock)

(declare-function LaTeX-current-environment "latex" (&optional arg))
(declare-function TeX-escaped-p "tex" (&optional pos))
(declare-function TeX-in-comment "tex" ())
(defvar prettytex-latex-appearance-mode)
(defvar-local prettytex--revealed-command nil)
(defvar-local prettytex--reference-overlays nil)
(defvar-local prettytex--saved-numbers nil
  "Current reference table and numbered positions before the first edit.")
(defvar-local prettytex--labels-before-edit nil)
(defvar-local prettytex--numbered-equations nil)
(defvar-local prettytex--algorithm-overlays nil)
(defvar-local prettytex--proof-ends nil)
(defvar-local prettytex--proof-dirty nil)

(defface prettytex-reference-face '((t :inherit (link default)))
  "Resolved references and citations in the body font."
  :group 'prettytex)

(defcustom prettytex-latex-appearance-features (copy-sequence prettytex--latex-full-features)
  "Groups of visual rules enabled by the LaTeX appearance mode."
  :type '(set (const text) (const headings) (const metadata) (const preamble)
              (const environments) (const beamer) (const lists)
              (const references) (const annotations) (const graphics) (const comments) (const directives))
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
    ("title" :kind metadata :face bold)
    ("author" :kind metadata :face default)
    ("date" :kind metadata :face shadow)
    ;; AUCTeX already styles the argument.  Applying the sectioning
    ;; face again in an overlay would multiply its relative height twice.
    ("part" :kind heading)
    ("chapter" :kind heading)
    ("section" :kind heading)
    ("subsection" :kind heading)
    ("subsubsection" :kind heading)
    ("paragraph" :kind heading)
    ("subparagraph" :kind heading)
    ("caption" :kind caption :face italic :prefix "Caption. ")
    ("footnote" :kind footnote :prefix "〔" :suffix "〕")
    ("label" :kind label)
    ("ref" :kind ref) ("eqref" :kind eqref) ("autoref" :kind autoref)
    ("cref" :kind cref)
    ("item" :kind item)))
(defconst prettytex--sizes
  '(("tiny" . 0.6) ("scriptsize" . 0.7) ("footnotesize" . 0.8) ("small" . 0.9)
    ("normalsize" . 1.0) ("large" . 1.2) ("Large" . 1.44) ("LARGE" . 1.73)
    ("huge" . 2.07) ("Huge" . 2.49)))

(defun prettytex--structure-drop (owner)
  (when (overlay-get owner 'prettytex-columns)
    (prettytex--columns-release owner))
  (prettytex--graphic-forget owner)
  (when (eq owner prettytex--revealed-command) (setq prettytex--revealed-command nil))
  (when (overlay-get owner 'prettytex-proof-start)
    (setq prettytex--proof-ends (delq owner prettytex--proof-ends)))
  (when (overlay-get owner 'prettytex-reference)
    (setq prettytex--reference-overlays (delq owner prettytex--reference-overlays)))
  (when-let* ((peer (overlay-get owner 'prettytex-peer)) ((overlay-buffer peer)))
    (overlay-put peer 'prettytex-peer nil)
    (jit-lock-refontify (overlay-start peer) (overlay-end peer))
    (prettytex--structure-drop peer))
  (dolist (part (overlay-get owner 'prettytex-parts)) (delete-overlay part))
  (delete-overlay owner))

(defun prettytex--unchanged-prefix-p (ov edit)
  "Whether EDIT is in the body following the paragraph or list prefix OV."
  (and (< (overlay-end ov) edit)
       (pcase (overlay-get ov 'prettytex-structure)
         ("noindent" t)
         ("item"
          (save-excursion
            (goto-char (overlay-end ov))
            ;; Inserting or exposing a bracket after spaces can add a label.
            (not (looking-at-p "[ \t]*\\[")))))))

(defun prettytex--structure-discard (beg end &optional edit word-edit)
  "Retire whole commands even when a fold only covers one delimiter.
For a line edit at EDIT, retain an unchanged prefix before it.
A verified WORD-EDIT cannot split or join runs of punctuation."
  (dolist (ov (overlays-in beg end))
    (when (and (overlay-buffer ov) (overlay-get ov 'prettytex-structure)
               (not (and word-edit (eq (overlay-get ov 'prettytex-structure) 'punctuation)))
               (not (and edit (prettytex--unchanged-prefix-p ov edit))))
      (jit-lock-refontify (overlay-start ov) (overlay-end ov))
      (prettytex--structure-drop ov))))

(defun prettytex--clear-algorithms ()
  (when prettytex--algorithm-overlays
    (maphash (lambda (ov _)
               (when (overlay-buffer ov)
                 (jit-lock-refontify (overlay-start ov) (overlay-end ov))
                 (delete-overlay ov)))
             prettytex--algorithm-overlays)
    (setq prettytex--algorithm-overlays nil)))

(defun prettytex--clear-equation-numbers ()
  ;; The original numbered overlay is detached while its row is open.
  ;; Retire its copied numbers as well, then refit on the next movement.
  (when (and (prettytex--editing-row-p)
             (overlay-get (car prettytex--cell-edit) 'prettytex-row-numbered))
    (prettytex--expose-row))
  (when prettytex--numbered-equations
    (maphash (lambda (ov original)
               (when (overlay-buffer ov)
                 (jit-lock-refontify (overlay-start ov) (overlay-end ov))
                 (overlay-put ov 'after-string nil)
                 (overlay-put ov 'help-echo nil)
                 (cond
                  ((or (overlay-get ov 'prettytex-row-suffixes)
                       (overlay-get ov 'prettytex-equation-tag))
                   (overlay-put ov 'prettytex-equation-tag nil)
                   (overlay-put ov 'prettytex-row-suffixes nil)
                   (prettytex--center ov))
                  ((stringp original) (overlay-put ov 'display original)))))
             prettytex--numbered-equations)
    (setq prettytex--numbered-equations nil)))

(defun prettytex--equation-label (end)
  "Read one literal label in a numbered row between point and END."
  (when-let* (((not (save-excursion
                      (re-search-forward (rx "\\" (or "notag" "nonumber") symbol-end) end t))))
              ((re-search-forward prettytex-tex-label-regexp end t))
              (key (match-string-no-properties 1))
              (number (prettytex--label-number key (match-beginning 0)))
              ((not (search-forward "\\label" end t))))
    (let ((type (cdr-safe (gethash (cons 'ref key) prettytex--references))))
      (when (or (not type) (equal type "equation"))
        (cons key (concat "(" number ")"))))))

(defun prettytex--equation-rows (end)
  "Return one entry per rendered row, leaving unlabelled rows empty."
  (let ((case-fold-search nil))
    (cond
     ((looking-at-p (rx "\\begin" (* blank) "{" (or "equation" "multline") "}"))
      (list (prettytex--equation-label end)))
     ((and (looking-at (rx "\\begin" (* blank) "{" (or "align" "gather" "eqnarray") "}"))
           (goto-char (match-end 0))
           ;; A nested table can produce several display lines for one row.
           (not (save-excursion (search-forward "\\begin" end t))))
      (let ((start (point)) entries)
        (while (re-search-forward (rx "\\" (or "\\" (group "substack"))) end t)
          (if (match-beginning 1)
              (prettytex--tex-group)
            (let ((limit (- (point) 2)))
              (push (save-excursion (goto-char start) (prettytex--equation-label limit)) entries))
            (setq start (point))))
        (goto-char start)
        (nreverse (cons (prettytex--equation-label end) entries)))))))

(defun prettytex--equation-suffix (entry align)
  (when entry
    (let ((tag (cdr entry)))
      (add-face-text-property 0 (length tag) 'default t tag)
      ;; Character columns use the frame font.  A wider buffer-local font
      ;; would push the number onto the next line in visual-line-mode.
      (if (not align) (concat "  " tag)
        (let ((reserve (if (display-graphic-p)
                           (let ((faces face-remapping-alist))
                             (with-temp-buffer
                               (setq-local face-remapping-alist faces
                                           display-line-numbers nil line-prefix nil wrap-prefix nil)
                               (insert tag)
                               (list (+ (frame-char-width) (car (buffer-text-pixel-size nil nil t))))))
                         (1+ (string-width tag)))))
          (concat (propertize " " 'display (list 'space :align-to (list '- 'right reserve)))
                  tag))))))

(defun prettytex--algorithm-number (key pos type)
  "Use the same record as a reference without guessing line numbers."
  (when (and prettytex--references (memq 'references prettytex-latex-appearance-features))
    (let ((anchor (cdr-safe (gethash (cons 'ref key) prettytex--references))))
      (when (or (null anchor) (equal type anchor))
        (prettytex--label-number key pos)))))

(defun prettytex--track-numbered-block (ov)
  "Keep algorithm labels in sync with references without scanning all math."
  (if (overlay-get ov 'prettytex-algorithm)
      (progn
        (unless prettytex--algorithm-overlays
          (setq prettytex--algorithm-overlays (make-hash-table :test #'eq :weakness 'key)))
        (puthash ov t prettytex--algorithm-overlays))
    (prettytex--number-equation ov)))

(defun prettytex--number-equation (ov)
  "Attach numbers only when the source and displayed rows correspond."
  (when (and prettytex--references (memq 'references prettytex-latex-appearance-features)
             (not (overlay-get ov 'after-string))
             (not (and prettytex--numbered-equations (gethash ov prettytex--numbered-equations)))
             (<= (point-min) (overlay-start ov) (overlay-end ov) (point-max)))
    (save-match-data
      (save-excursion
        (goto-char (overlay-start ov))
        (when-let* ((end (overlay-end ov))
                    (entries (save-excursion (prettytex--equation-rows end)))
                    (keys (delq nil (mapcar #'car entries))))
          (let* ((lines (overlay-get ov 'prettytex-lines))
                 (original (overlay-get ov 'display))
                 (axes (get-text-property 0 'prettytex-axes (or (car lines) original)))
                 ;; A single source row can now occupy three or more lines.
                 ;; Put its number beside the operator, not the denominator.
                 (entries (if (and axes (= (cl-count t axes) (length entries)))
                              (let ((rest entries))
                                (mapcar (lambda (axis) (and axis (pop rest))) axes))
                            entries))
                 (plain (and (cdr entries) (not lines) (split-string original "\n")))
                 (alone (and (progn (skip-chars-backward " \t") (bolp))
                             (progn (goto-char end) (looking-at-p "[ \t]*$"))))
                 (suffixes (mapcar (lambda (entry) (prettytex--equation-suffix entry lines))
                                   (butlast entries))))
            (when (or (not (cdr entries)) (= (length entries) (length (or lines plain))))
              (unless prettytex--numbered-equations
                (setq prettytex--numbered-equations (make-hash-table :test #'eq :weakness 'key)))
              (puthash ov (if plain original t) prettytex--numbered-equations)
              (overlay-put ov 'help-echo (prettytex--reference-help (string-join keys ", ")))
              (overlay-put ov 'after-string (prettytex--equation-suffix (car (last entries)) alone))
              (when (overlay-get ov 'prettytex-flow-tree)
                (overlay-put ov 'prettytex-equation-tag
                             (or (overlay-get ov 'after-string) (cl-find-if #'identity suffixes))))
              (cond
               (plain
                (overlay-put ov 'display
                             (string-join
                              (cl-mapcar #'concat plain (append suffixes '(nil))) "\n")))
               ((or (cdr entries) (overlay-get ov 'prettytex-equation-tag))
                (overlay-put ov 'prettytex-row-suffixes suffixes)
                (prettytex--center ov))))))))))

(defun prettytex--structure-clear ()
  (prettytex--graphics-clear)
  (save-restriction (widen) (prettytex--clear-equation-numbers))
  (setq prettytex-beamer--index nil prettytex-beamer--frames []
        prettytex-beamer--edited nil prettytex--revealed-command nil prettytex--reference-overlays nil
        prettytex--proof-ends nil prettytex--proof-dirty nil)
  (save-restriction
    (widen)
    (prettytex--clear-algorithms)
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
  "Attach a display span to OWNER."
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
    (when (overlay-get part 'prettytex-link)
      (prettytex--show-link part reveal))
    (prettytex--picture-display part (unless reveal (overlay-get part 'prettytex-value))))
  (when (overlay-get owner 'prettytex-columns)
    (overlay-put owner 'before-string (unless reveal (overlay-get owner 'prettytex-row)))))

(defun prettytex--structure-line-command ()
  "Find a marker next to point in the indentation or trailing whitespace.
Vertical motion across an empty display string can land just past the
overlay's exclusive end.  Never cross a newline to find its owner."
  (save-excursion
    (skip-chars-backward " \t")
    (when (cond ((bolp) (skip-chars-forward " \t") (eq (char-after) ?\\))
                ((and (memq (char-before) '(?\} ?\])) (looking-at-p "[ \t]*$"))
                 (backward-char) t))
      (cl-find-if
       (lambda (ov)
         (and (overlay-get ov 'prettytex-structure)
              (save-excursion
                (goto-char (overlay-start ov))
                (looking-at-p (rx "\\" (or "begin" "end" "title" "author" "date" "label"
                                             "includegraphics" "caption" "frametitle" "framesubtitle"
                                             "pause" "column")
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
    (when inner (setq inner (or (overlay-get inner 'prettytex-group) inner)))
    ;; Entering an embedded formula should reveal only its math source.
    (when (or (and inner prettytex--current
                   (<= (car prettytex--current) (point)) (< (point) (cdr prettytex--current)))
              (and inner (when-let* ((fold (overlay-get inner 'prettytex-folded-into)))
                           (overlay-buffer fold))))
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

(defun prettytex-latex--render-fold (beg end)
  "Restore metadata commands throughout an expanded preamble."
  (prettytex--structure-discard beg end)
  (jit-lock-refontify beg end))

(defun prettytex--reference-display (value)
  "Style VALUE without changing the AUX table or the previous-build marker."
  (let ((text (copy-sequence value)))
    (add-face-text-property 0 (length text) 'prettytex-reference-face t text)
    text))

(defun prettytex--cref-list (beg keys)
  "Keep a list editable as one command, with one link per resolved key."
  (let* ((names (split-string keys "," nil "[ \t]+"))
         (values (and (<= 2 (length names) 64) (prettytex--cref-values names))))
    (when-let* ((values)
                (owner (prettytex--structure-owner beg (point) 'cref)))
      (save-excursion
        (let ((end (point)) (start beg))
          (goto-char beg)
          (while names
            (let* ((key (pop names))
                   (stop (if names (1- (search-forward "," end)) end))
                   (part (prettytex--structure-part
                          owner start stop (prettytex--reference-display (pop values)))))
              (prettytex--link-reference part key)
              (setq start stop)))))
      owner)))

(defun prettytex--label-display (key)
  (propertize (concat "‹" key "›") 'face 'prettytex-label-face))

(defun prettytex--citation-parts (beg citation value)
  "Match successive labels in VALUE to the literal keys of CITATION.
Separate notes and delimiters so clicking a page number cannot open a PDF."
  (when-let* ((owner (prettytex--structure-owner beg (point) 'cite)))
    (let ((offset 0))
      (pcase-dolist (`(,start ,stop ,key) (prettytex--citation-spans citation))
        (let* ((from (if (get-text-property offset 'prettytex-cite-key value) offset
                       (next-single-property-change offset 'prettytex-cite-key value)))
               (to (next-single-property-change from 'prettytex-cite-key value (length value)))
               (part (prettytex--structure-part owner start stop (substring value from to))))
          (prettytex--structure-part owner beg start (substring value offset from))
          (overlay-put part 'prettytex-cite-key key)
          (prettytex--init-link part 'cite key nil)
          (setq offset to beg stop)))
      (prettytex--structure-part owner beg (point) (substring value offset)))
    owner))

(defun prettytex--structure-reference (beg kind key &optional citation)
  "Show KEY or a parsed CITATION as one editable reference from BEG."
  (let* ((cite (eq kind 'cite))
         (label (eq kind 'label))
         (multiple (and (eq kind 'cref) (string-search "," key)))
         (value (cond (multiple nil)
                      (label (prettytex--label-display key))
                      (t (when-let* ((text (prettytex--reference-text kind key citation)))
                           (prettytex--reference-display text)))))
         (owner (cond (multiple (prettytex--cref-list beg key))
                      ((not value) nil)
                      ((and cite citation) (prettytex--citation-parts beg citation value))
                      (t (prettytex--structure-replace beg (point) kind value)))))
    (when owner
      (unless multiple
        (overlay-put owner 'help-echo (if cite (prettytex--reference-help key t)
                                        (or (prettytex--reference-hint key) key))))
      (unless label
        (unless (or cite multiple) (prettytex--link-reference owner key))
        (when (and (eq (char-before beg) ?~) (not (TeX-escaped-p (1- beg)))
                   (not (get-char-property (1- beg) 'display))
                   (not (prettytex-latex--conflict (1- beg) beg)))
          (prettytex--structure-part owner (1- beg) beg "\u00a0"))
        (overlay-put owner 'prettytex-reference t)
        (push owner prettytex--reference-overlays)))))

(defun prettytex--list-marker (name pos)
  "Use the configured enumerate marker for CU's numdot at POS."
  (or (assoc name prettytex-latex-item-markers)
      (and (equal name "numdot") (prettytex-cu-p pos)
           (assoc "enumerate" prettytex-latex-item-markers))))

(defun prettytex--structure-item (beg name)
  (when (memq 'lists prettytex-latex-appearance-features)
    (let ((env (save-excursion (goto-char beg) (LaTeX-current-environment)))
          (end (point)))
      (when-let* ((marker (cdr (prettytex--list-marker env beg))))
        (when (and (prettytex-beamer--frame beg) (prettytex-beamer--skip-step))
          (setq end (point)))
        (skip-chars-forward " \t")
        (if (eq (char-after) ?\[)
            (when-let* ((label (prettytex--structure-group t)))
              (prettytex--structure-argument beg (point) name (car label) (cdr label) "" "" 'bold))
          (prettytex--structure-replace beg end name marker))))))

(defun prettytex--prepare-numbered-heading (beg)
  "Replace a plain heading at BEG when its number becomes available."
  (dolist (ov (overlays-at beg))
    (when (and (overlay-get ov 'prettytex-structure)
               (= (overlay-start ov) beg)
               (not (overlay-get ov 'prettytex-reference)))
      (prettytex--structure-drop ov))))

(defun prettytex--float-caption (beg bounds face)
  "Use the selected build's figure or table number before a literal caption."
  (when-let* ((env (save-excursion (goto-char beg) (LaTeX-current-environment)))
              ((member env '("figure" "figure*" "subfigure" "table" "table*")))
              (type (string-remove-suffix "*" env))
              (label (prettytex--heading-label type '(:numbered t) (point-max)))
              (title (if (prettytex--russian-labels-p)
                         (if (equal type "table") "Таблица" "Рисунок")
                       (or (nth 1 (assoc type prettytex-reference-names)) (capitalize type)))))
    (prettytex--prepare-numbered-heading beg)
    (when-let* ((owner (prettytex--structure-argument
                        beg (point) "caption" (car bounds) (cdr bounds)
                        (if (equal type "subfigure")
                            (concat "(" (cadr label) ") ")
                          (concat title " " (cadr label) ". ")) "" face)))
      (prettytex--attach-label owner label)
      owner)))

(defun prettytex--numbered-section (beg name bounds short props)
  "Prefix the full heading at BEG with a number from the selected build.
SHORT supplies the TOC title, never the displayed argument in BOUNDS."
  (when (and prettytex--references (memq 'references prettytex-latex-appearance-features))
    (let* ((label (prettytex--heading-label name '(:numbered t) (point-max)))
           (title (or short bounds))
           (key (prettytex--toc-key name (buffer-substring-no-properties (car title) (cdr title))))
           (toc (and key (prettytex--label-number key beg)))
           (number (or (cadr label) toc)))
      ;; Below secnumdepth a label can inherit the preceding counter.
      (when (and number (not (eq (gethash key prettytex--references) 'unnumbered))
                 (or (not toc) (equal number toc)))
        ;; The hidden control word has a different face than its argument.
        ;; Copy only the sectioning face, preserving the previous-build mark.
        (let* ((face (seq-find (lambda (f) (and (symbolp f)
                                                (string-prefix-p "font-latex-sectioning-"
                                                                 (symbol-name f))))
                               (ensure-list (get-text-property (car bounds) 'face))))
               (prefix (concat number " " (plist-get props :prefix))))
          (prettytex--prepare-numbered-heading beg)
          (add-face-text-property 0 (length prefix) (or face 'default) t prefix)
          (when-let* ((owner (prettytex--structure-argument
                              beg (point) name (car bounds) (cdr bounds) prefix
                              (or (plist-get props :suffix) "") (plist-get props :face))))
            (if label (prettytex--attach-label owner label)
              (overlay-put owner 'help-echo (prettytex--reference-help (nth 2 key)))
              (overlay-put owner 'prettytex-reference t)
              (push owner prettytex--reference-overlays))
            owner))))))

(defun prettytex--structure-text (beg name props)
  (let* ((kind (plist-get props :kind))
         (star (eq (char-after) ?*))
         short
         (feature (pcase kind
                    ('heading 'headings)
                    ('metadata 'metadata)
                    ((or 'caption 'footnote) 'annotations)
                    ((or 'ref 'eqref 'cref 'autoref 'label) 'references)
                    (_ 'text))))
    (when (memq feature prettytex-latex-appearance-features)
      (cond ((and (memq kind '(heading caption ref eqref autoref cref))
                  (eq (char-after) ?*))
             (forward-char))
            ((memq kind '(heading caption metadata))
             (skip-chars-forward " \t\n")
             (when (eq (char-after) ?\[) (setq short (prettytex--structure-group t)))))
      (when-let* ((bounds (prettytex--structure-group))
                  ((or (eq kind 'metadata) (< (car bounds) (cdr bounds)))))
        (let ((start (car bounds)) (stop (cdr bounds)))
          (cond
           ((= start stop) (prettytex--structure-replace beg (point) name ""))
           ((eq feature 'references)
            (prettytex--structure-reference beg kind (buffer-substring-no-properties start stop)))
           ((and (eq kind 'heading) (not star)
                 (prettytex--numbered-section beg name bounds short props)))
           ((and (eq kind 'caption) (not star) prettytex--references
                 (prettytex--float-caption beg bounds (plist-get props :face))))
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
                     (prettytex--resolve-environment
                      name (cdr entry) nil (prettytex-cu--rule name (cdr entry)))))
                 prettytex--master-paths)))
    (cond ((null rules) (prettytex--resolve-environment name nil))
          ((cl-every (lambda (rule) (equal rule (car rules))) (cdr rules)) (car rules)))))

(defun prettytex--environment-end (rule from to)
  (let ((mark (cond ((plist-member rule :end-display) (plist-get rule :end-display))
                    ((plist-get rule :proof) prettytex-proof-end)
                    (t prettytex-environment-end-display))))
    (when (and mark (plist-get rule :proof) (not (eq mark 'source)))
      (save-excursion
        (goto-char from)
        (while (and mark (re-search-forward prettytex--proof-mark-regexp to t))
          (unless (prettytex-latex--protected-p (match-beginning 0)) (setq mark nil)))))
    mark))

(defun prettytex--heading-label (name rule close)
  "Recognize a literal label immediately after a numbered heading.
The anchor may name a shared counter rather than the environment."
  (when (and prettytex--references (memq 'references prettytex-latex-appearance-features)
             (not (or (plist-get rule :proof) (string-suffix-p "*" name)))
             (or (plist-get rule :numbered) (not (plist-member rule :numbered))))
    (save-excursion
      (prettytex-latex--skip-space)
      (when (and (< (point) close)
                 (looking-at prettytex-tex-label-regexp)
                 (<= (match-end 0) close))
        (let* ((key (match-string-no-properties 1))
               (beg (point)) (end (match-end 0))
               (number (prettytex--label-number key beg))
               (anchor (cdr-safe (gethash (cons 'ref key) prettytex--references))))
          (when (and number
                     (or (null anchor) (equal anchor name)
                         (equal anchor (plist-get rule :sibling))
                         (equal anchor (plist-get rule :wrap))
                         (and (not (plist-member rule :numbered))
                              (prettytex--block-role anchor)
                              (not (equal anchor "proof"))))
                     (not (prettytex-latex--conflict beg end)))
            (list key number beg end)))))))

(defun prettytex--structure-heading (beg inside close name rule bounds listp)
  "Render the title and label as separate, independently editable commands."
  (let* ((label (unless listp (prettytex--heading-label name rule close)))
         (_ (when label (prettytex--prepare-numbered-heading beg)))
         (face (plist-get rule :face))
         (title (concat (plist-get rule :title) (when label (concat " " (cadr label)))))
         (note (plist-get rule :default))
         (owner
          (if bounds
              (prettytex--structure-argument beg (point) name (car bounds) (cdr bounds)
                                            (if (plist-get rule :title-argument) "" (concat title " ("))
                                            (if (plist-get rule :title-argument) "" ").") face)
            (prettytex--structure-replace
             beg inside name
             (if listp "" (concat title (when (and note (not (string-empty-p note)))
                                          (concat " (" note ")")) "."))
             face))))
    (prettytex--attach-label owner label)
    owner))

(defun prettytex--attach-label (owner label)
  "Track a numbered heading or caption and its independently editable LABEL."
  (when (and label owner)
    (overlay-put owner 'help-echo (prettytex--reference-help (car label)))
    (overlay-put owner 'prettytex-reference t)
    (push owner prettytex--reference-overlays)
    ;; JIT may already have shown the standalone label on the following line.
    (dolist (old (overlays-at (nth 2 label)))
      (when (and (eq (overlay-get old 'prettytex-structure) 'label)
                 (not (overlay-get old 'prettytex-peer)))
        (prettytex--structure-drop old)))
    ;; Keep a key beside its heading, without adding a line for a separate label.
    (let* ((beg (nth 2 label))
           (after (overlay-end owner))
           (display (if (<= beg (save-excursion (goto-char after) (line-end-position)))
                        (concat (when (= after beg) " ") (prettytex--label-display (car label)))
                      "")))
      (when-let* ((peer (prettytex--structure-replace beg (nth 3 label) 'label display)))
        (overlay-put peer 'help-echo (car label))
        (overlay-put peer 'prettytex-peer owner)
        (overlay-put owner 'prettytex-peer peer)))))

(defun prettytex--figure-marker (beg end)
  "Hide one standalone marker, including its line break."
  (goto-char beg)
  (skip-chars-backward " \t")
  (when (bolp)
    (let ((start (point)))
      (goto-char end)
      (skip-chars-forward " \t")
      (when-let* (((eolp))
                  (owner (prettytex--structure-replace
                          start (min (point-max) (1+ (point))) 'figure-marker "")))
        (overlay-put owner 'prettytex-figure-markup t)))))

(defun prettytex--figure-environment (beg open inside close end)
  (goto-char inside)
  (when (looking-at (rx (* blank) "[" (+ (in "!htbpH")) "]"))
    (goto-char (match-end 0)))
  (when (and (looking-at-p "[ \t]*$") (< (point) close))
    (if (= beg open)
        (prettytex--figure-marker beg (point))
      (prettytex--figure-marker beg end))))

(defun prettytex--structure-environment (beg)
  (when (> (length prettytex-latex--pairs) 0)
    (let* ((index (prettytex--checkpoint prettytex-latex--pairs beg))
           (entry (aref prettytex-latex--pairs index)))
      (when (= (car entry) beg)
        (pcase-let* ((`(,name ,open ,inside ,close ,end) (cdr entry))
                     (frame (prettytex-beamer--frame beg))
                     (listp (prettytex--list-marker name open))
                     (rule (if listp
                               (when (memq 'lists prettytex-latex-appearance-features)
                                 '(:title "" :argument nil))
                             (when (memq 'environments prettytex-latex-appearance-features)
                               (prettytex--environment-rule name open)))))
          (cond
           ((and frame (member name '("frame" "block" "alertblock" "exampleblock" "columns" "column")))
            (prettytex-beamer--environment beg name open inside close end))
           ((and (not rule) (member name '("figure" "figure*"))
                 (memq 'graphics prettytex-latex-appearance-features)
                 (display-graphic-p) (<= (point-min) open inside close end (point-max)))
            (prettytex--figure-environment beg open inside close end))
           ((and rule (<= (point-min) open inside close end (point-max)))
            (goto-char inside)
            (when (and frame (prettytex-beamer--skip-step listp))
              (setq inside (point)))
            (when (plist-get rule :cu-options)
              (setq rule (prettytex-cu--options rule close)
                    inside (point)))
            (let* ((argument (plist-get rule :argument))
                   (optional (eq argument 'optional))
                   (present (and argument
                                 (save-excursion (skip-chars-forward " \t\n" close)
                                                 (eq (char-after) (if optional ?\[ ?{)))))
                   (bounds (when present (prettytex--structure-group optional))))
              (when (and rule (or (and bounds (<= (point) close))
                                  (and (not present) (not (eq argument 'required))))
                         (not (and listp (looking-at-p "[ \t]*\\["))))
                (if (= beg open)
                    (prettytex--structure-heading beg inside close name rule bounds listp)
                  (let ((value (prettytex--environment-end rule inside close)))
                    (unless (eq value 'source)
                      (when-let* ((owner (prettytex--structure-replace
                                          beg end name (or value "")
                                          'prettytex-proof-end-face))
                                  ((plist-get rule :proof)))
                        (overlay-put owner 'prettytex-proof-start inside)
                        (push owner prettytex--proof-ends))))))))))))))

(defun prettytex--structure-comment (beg)
  (let* ((special (looking-at-p "[ \t]*\\(?:!\\|Local Variables:\\|TeX-\\|End:\\)"))
         (feature (if special 'directives 'comments)))
    (when (memq feature prettytex-latex-appearance-features)
      (prettytex--structure-replace beg (line-end-position) feature nil
                                    (alist-get feature prettytex-latex-comment-faces)))))

(defun prettytex--label-heading-p (beg)
  "Handle a JIT pass starting on the label line before its heading."
  (when (and prettytex--references (memq 'references prettytex-latex-appearance-features)
             (> (length prettytex-latex--pairs) 0))
    (let* ((i (prettytex--checkpoint prettytex-latex--pairs beg))
           (entry (aref prettytex-latex--pairs i))
           (open (car entry)))
      (when (and (= open (nth 2 entry)) (<= (point-min) open) (< open beg)
                 (not (invisible-p open)) (not (get-char-property open 'display)))
        (save-excursion (prettytex--structure-environment open)))
      (get-char-property beg 'prettytex-peer))))

(defun prettytex--structure-at (beg name)
  (let* ((props (or (cdr (assoc name prettytex-text-command-rules))
                    (cdr (assoc name prettytex--text-commands))
                    (and (string-match-p prettytex--citation-regexp name) '(:kind cite))))
         (metadata (eq (plist-get props :kind) 'metadata))
         (size (cdr (assoc name prettytex--sizes)))
         (frame (and (member name prettytex-beamer--commands) (prettytex-beamer--frame beg))))
    (when (and (or props size frame (member name '("begin" "end" "%" "includegraphics" "centering" "noindent")))
               (not (invisible-p beg))
               (not (get-char-property beg 'prettytex-columns))
               (not (TeX-escaped-p beg))
               (not (save-excursion (goto-char beg) (TeX-in-comment)))
               ;; The math index excludes a label's own argument as well.
               (or (not metadata) (zerop (car (save-excursion (syntax-ppss beg)))))
               (or (not (prettytex-latex--excluded-end
                         beg (and metadata (not (and prettytex--fold-region prettytex--fold-open)))))
                   (and (equal name "label")
                        (or (= beg (point-min))
                            (not (prettytex-latex--excluded-end (1- beg))))))
               (not (prettytex-latex--at beg)))
      (cond
       ((equal name "%") (prettytex--structure-comment beg))
       (frame (prettytex-beamer--command beg name frame))
       ((member name '("begin" "end")) (prettytex--structure-environment beg))
       ((and (equal name "noindent") (not props) (memq 'text prettytex-latex-appearance-features))
        (goto-char beg)
        (when-let* ((end (prettytex--noindent-end))
                    ((progn (skip-chars-backward " \t") (bolp)))
                    ((prettytex-latex--prose-context-p beg))
                    (owner (prettytex--structure-replace (point) end name prettytex--noindent-mark)))
          (overlay-put owner 'help-echo prettytex--noindent-help)))
       ((and (equal name "centering") (not props) (display-graphic-p)
             (memq 'graphics prettytex-latex-appearance-features)
             (prettytex--inside-figure-p beg))
        (prettytex--figure-marker beg (point)))
       ((and (equal name "includegraphics") (not props))
        (save-restriction
          (narrow-to-region (point-min) (save-excursion (prettytex-latex--finish)))
          (prettytex--graphic-at beg)))
       ((eq (plist-get props :kind) 'item) (prettytex--structure-item beg name))
       ((and (equal name "label") (prettytex--label-heading-p beg)) nil)
       (t
        (save-restriction
          (narrow-to-region (point-min) (save-excursion (prettytex-latex--finish)))
          (cond
           (size (prettytex--structure-size beg size))
           ((eq (plist-get props :kind) 'cite)
            (when-let* (((memq 'references prettytex-latex-appearance-features))
                        (prettytex--references)
                        (citation (prettytex--citation-read name))
                        (keys (mapconcat (lambda (group) (string-join (cdr group) ", "))
                                         (prettytex--citation-groups citation) "; ")))
              (prettytex--structure-reference beg 'cite keys citation)))
           (t (prettytex--structure-text beg name props)))))))))

(defun prettytex-latex--prose-group-p (open)
  "Allow parentheses in prose, but check each enclosing TeX argument."
  (goto-char open)
  (or (eq (char-after) ?\()
      (let ((bracket (eq (char-after) ?\[)) end name)
        (skip-chars-backward " \t\r\n")
        ;; A citation's postnote can follow a separate prenote.
        (when (and bracket (eq (char-before) ?\]))
          (when-let* ((prev (nth 1 (syntax-ppss (1- (point)))))
                      ((eq (char-after prev) ?\[)))
            (goto-char prev)
            (skip-chars-backward " \t\r\n")))
        (skip-chars-backward " \t*")
        (setq end (point))
        (skip-chars-backward "a-zA-Z")
        (setq name (buffer-substring-no-properties (point) end))
        (and (eq (char-before) ?\\)
             (not (TeX-escaped-p (1- (point))))
             (if (and bracket (string-match-p prettytex--citation-regexp name))
                 (progn (goto-char end) (prettytex--citation-read name))
               (when-let* ((entry (assoc name prettytex--text-commands)))
                 (and (not (equal name "texttt"))
                      (memq (plist-get (cdr entry) :kind) '(nil heading footnote caption)))))))))

(defun prettytex-latex--prose-context-p (beg)
  "Allow plain text and known prose arguments, excluding keys and paths."
  (save-excursion
    (goto-char beg)
    (and (not (prettytex-latex--protected-p beg))
         (not (prettytex-latex--at beg))
         (cl-every #'prettytex-latex--prose-group-p (nth 9 (syntax-ppss beg))))))

(defun prettytex-latex--prose (end)
  "Typeset ties and dashes up to END, leaving reference-owned ties alone."
  (while (re-search-forward prettytex--prose-token end t)
    (let ((beg (match-beginning 0)) (stop (point)))
      (when-let* ((symbol (prettytex--prose-symbol beg stop))
                  ((not (invisible-p beg)))
                  ((not (get-char-property beg 'prettytex-value)))
                  ((prettytex-latex--prose-context-p beg)))
        (prettytex--structure-replace beg stop 'punctuation symbol)))))

(defun prettytex--structure-fontify (from to)
  (when (and prettytex-latex-appearance-mode (memq prettytex-display '(pretty hybrid)))
    (prettytex--fold-update)
    ;; Math can predate appearance mode or a newly written AUX file.
    (when prettytex--references
      (dolist (ov (overlays-in from to))
        (when (overlay-get ov 'prettytex-math) (prettytex--number-equation ov))))
    (save-match-data
      (save-excursion
        (let ((case-fold-search nil))
          (goto-char to)
          (setq to (line-end-position))
          (goto-char from)
          (setq from (line-beginning-position))
          (prettytex-beamer--ancestors from)
          (goto-char from)
          (while (re-search-forward (rx (or "%" (seq "\\" (group (+ (in "a-zA-Z@")))))) to t)
            (let ((beg (match-beginning 0)) (name (or (match-string-no-properties 1) "%")))
              (save-excursion (prettytex--structure-at beg name))
              (when (and (equal name "%") (not (TeX-escaped-p beg))) (end-of-line))))
          (when (memq 'text prettytex-latex-appearance-features)
            (goto-char from)
            (prettytex-latex--prose to)))))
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

(defun prettytex--edited-labels (beg end)
  "Collect literal label and inclusion commands on the touched lines."
  (save-excursion
    (save-match-data
      (let ((limit (progn (goto-char end) (line-end-position)))
            (case-fold-search nil) keys)
        (goto-char beg)
        (beginning-of-line)
        (skip-chars-backward " \t\r\n")
        (beginning-of-line)
        (while (re-search-forward (rx "\\" (or "label" "nllabel" "input" "include")
                                     (* (any " \t\r\n")) "{" (+ (not (any "{}\n"))) "}")
                                  limit t)
          (let ((key (match-string-no-properties 0)) (start (match-beginning 0)))
            (unless (or (TeX-in-comment) (TeX-escaped-p start))
              (push key keys))))
        keys))))

(defun prettytex--structure-before-change (beg end)
  (prettytex-beamer--before-change beg end)
  ;; A citation or a number hidden during editing has no overlay left
  ;; to invalidate on undo.  Positions in the saved text are valid again
  ;; when Emacs returns to that exact version.
  (unless (buffer-modified-p)
    (setq prettytex--saved-numbers
          (when (and prettytex--references (not prettytex--reference-previous))
            (let ((sites (delq nil (mapcar #'overlay-start prettytex--reference-overlays))))
              (when prettytex--numbered-equations
                (maphash (lambda (ov _)
                           (when (overlay-buffer ov) (push (overlay-start ov) sites)))
                         prettytex--numbered-equations))
              (cons prettytex--references sites)))))
  (setq prettytex--proof-dirty (prettytex--proof-edit-p beg end)
        prettytex--labels-before-edit (when prettytex--references
                                        (prettytex--edited-labels beg end))))

(defun prettytex--invalidate-numbers ()
  "Revisit only already rendered numbers when the build becomes stale."
  (save-restriction
    (widen)
    (prettytex--clear-equation-numbers)
    (prettytex--clear-algorithms)
    (let ((old prettytex--reference-overlays))
      (setq prettytex--reference-overlays nil)
      (dolist (owner old)
        (when (overlay-buffer owner)
          (jit-lock-refontify (overlay-start owner) (overlay-end owner))
          (prettytex--structure-drop owner))))))

(defun prettytex--finish-undo ()
  "Restore current numbers once Emacs has finished undoing the command."
  (remove-hook 'post-command-hook #'prettytex--finish-undo t)
  (when (and prettytex--saved-numbers (not (buffer-modified-p))
             (not prettytex--master-timer) prettytex--reference-tick
             (eq prettytex--references (car prettytex--saved-numbers)))
    (setq prettytex--reference-previous nil)
    (prettytex--invalidate-numbers)
    (save-restriction
      (widen)
      (dolist (pos (cdr prettytex--saved-numbers))
        (when (< pos (point-max))
          (prettytex--structure-discard pos (1+ pos))
          (jit-lock-refontify pos (1+ pos)))))
    (setq prettytex--saved-numbers nil)))

(defun prettytex--structure-repair-marker (entry)
  "Recheck a changed delimiter and commands whose style depends on it."
  (pcase-let ((`(,pos ,name ,open ,inside ,close ,_) entry))
    (when (< pos (point-max))
      (prettytex--structure-discard pos (1+ pos))
      (jit-lock-refontify pos (1+ pos)))
    (when (and (eq pos open) (< inside close)
               (or (prettytex--list-marker name open)
                   (member name '("figure" "figure*" "subfigure" "table" "table*"))))
      (goto-char inside)
      (let ((case-fold-search nil))
        (while (re-search-forward (rx "\\" (or "item" "caption" "centering" "includegraphics") symbol-end) close t)
          (let ((start (match-beginning 0)))
            (prettytex--structure-discard start (point))
            (jit-lock-refontify start (point))))))))

(defun prettytex--structure-repair-pairs (old new)
  "Revisit delimiters whose mate changed between sorted indexes OLD and NEW.
An incomplete inner environment can also break an enclosing pair."
  (save-restriction
    (widen)
    (let ((i 0) (j 0))
      (while (or (< i (length old)) (< j (length new)))
        (let ((a (and (< i (length old)) (aref old i)))
              (b (and (< j (length new)) (aref new j))))
          (cond ((equal a b) (cl-incf i) (cl-incf j))
                ((or (not b) (and a (<= (car a) (car b))))
                 (prettytex--structure-repair-marker a)
                 (cl-incf i))
                (t (prettytex--structure-repair-marker b)
                   (cl-incf j))))))))

(defun prettytex--structure-change (beg end _len)
  "Revisit edited commands, including the two ends of a changed block."
  (when prettytex--references
    ;; Until the next graph pass, a removed or duplicated key is unsafe.
    ;; Ordinary typing only moves markers and changes the display once.
    (let ((changed (not (equal prettytex--labels-before-edit
                               (prettytex--edited-labels beg end)))))
      (cond (changed (prettytex--master-queue))
            ;; Emacs resets the modified flag after the last change hook.
            ((and undo-in-progress prettytex--saved-numbers)
             (add-hook 'post-command-hook #'prettytex--finish-undo -10 t)))
      (when (or changed (not prettytex--reference-previous))
        (prettytex--invalidate-numbers))
      (setq prettytex--reference-previous t
            prettytex--reference-tick (and (not changed) prettytex--reference-tick
                                           (buffer-chars-modified-tick)))))
  (when (memq prettytex-display '(pretty hybrid))
    (save-match-data
      (save-excursion
        (let* ((from (progn (goto-char beg) (line-beginning-position)))
               (to (progn (goto-char end) (line-end-position)))
               (old prettytex-latex--pairs)
               (range (prettytex-beamer--change-region from to))
               (word-edit (and (not range) (not prettytex-latex--structure-changed)
                               prettytex-latex--word-edit
                               (prettytex-latex--word-edit-p beg end))))
          (when (eq prettytex-latex--structure-changed 'environment)
            (prettytex-latex--excluded-end beg)
            (prettytex--structure-repair-pairs old prettytex-latex--pairs))
          (when range
            (setq from (car range) to (cdr range)))
          (prettytex--structure-discard from to (unless range beg) word-edit)
          ;; JIT already marks the edit, and discarded commands request
          ;; their own spans.  Our matcher expands to line boundaries.
          (unless word-edit (jit-lock-refontify from to))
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
    (when (memq 'references prettytex-latex-appearance-features)
      (add-hook 'reftex-mode-hook #'prettytex--reftex-groups nil t)
      (prettytex--reftex-groups))
    (prettytex-latex--reset-scan)
    (setq prettytex-latex--excluded nil
          prettytex--algorithm-number-function #'prettytex--algorithm-number
          prettytex--build-files-function #'prettytex--read-references)
    (add-hook 'prettytex--fold-render-hook #'prettytex-latex--render-fold nil t)
    (if (memq 'preamble prettytex-latex-appearance-features)
        (prettytex--fold-start #'prettytex-latex--fold-region)
      (prettytex--fold-stop))
    (add-hook 'before-change-functions #'prettytex--structure-before-change nil t)
    (add-hook 'prettytex--before-refresh-hook #'prettytex--structure-clear nil t)
    (add-hook 'prettytex--references-changed-hook #'prettytex--invalidate-numbers nil t)
    (add-hook 'prettytex--environment-shown-hook #'prettytex--track-numbered-block nil t)
    (add-hook 'prettytex-latex--yield-hook #'prettytex--structure-discard nil t)
    (add-hook 'after-change-functions #'prettytex--structure-change 85 t)
    (add-hook 'post-command-hook #'prettytex--structure-move 85 t)
    (add-hook 'after-save-hook #'prettytex--master-after-save nil t)
    (jit-lock-register #'prettytex--structure-fontify)
    ;; An algorithm can predate the optional reference reader.
    (save-restriction
      (widen)
      (remove-overlays (point-min) (point-max) 'prettytex-algorithm t))
    (prettytex--master-update-outputs))
   (prettytex--build-files-function
    (remove-hook 'reftex-mode-hook #'prettytex--reftex-groups t)
    (prettytex--reftex-restore)
    (prettytex--fold-stop)
    (remove-hook 'prettytex--fold-render-hook #'prettytex-latex--render-fold t)
    (prettytex--release-handlers 'prettytex--structure-handlers)
    (remove-hook 'before-change-functions #'prettytex--structure-before-change t)
    (prettytex--drawings-clear)
    (prettytex-latex--reset-scan)
    (setq prettytex-latex--pairs [] prettytex-latex--excluded nil)
    (remove-hook 'prettytex--before-refresh-hook #'prettytex--structure-clear t)
    (remove-hook 'prettytex--references-changed-hook #'prettytex--invalidate-numbers t)
    (remove-hook 'prettytex--environment-shown-hook #'prettytex--track-numbered-block t)
    (remove-hook 'prettytex-latex--yield-hook #'prettytex--structure-discard t)
    (remove-hook 'after-change-functions #'prettytex--structure-change t)
    (remove-hook 'post-command-hook #'prettytex--structure-move t)
    (remove-hook 'post-command-hook #'prettytex--finish-undo t)
    (remove-hook 'after-save-hook #'prettytex--master-after-save t)
    (jit-lock-unregister #'prettytex--structure-fontify)
    (setq prettytex--algorithm-number-function nil
          prettytex--build-files-function nil prettytex--references nil
          prettytex--aux-file nil prettytex--aux-problem nil prettytex--aux-choice nil
          prettytex--last-good-references nil prettytex--reference-tick nil prettytex--bib-cache nil
          prettytex--labels-before-edit nil prettytex--reference-previous nil
          prettytex--saved-numbers nil)
    (prettytex--structure-clear)
    (when (bound-and-true-p prettytex-latex-mode) (prettytex--master-update-outputs)))))

(provide 'prettytex-latex-appearance)
;;; prettytex-latex-appearance.el ends here
