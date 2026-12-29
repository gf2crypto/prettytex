;;; prettytex-latex.el --- Math fragments in AUCTeX buffers -*- lexical-binding: t; -*-

;;; Commentary:
;; Recognize delimiters in reading order, even when JIT starts at a closing
;; dollar.  Keep long non-math regions separate from the local math scan.
;; Loading PrettyTeX in Org does not load this file or AUCTeX.

;;; Code:
(require 'prettytex)
(require 'prettytex-master)
(require 'prettytex-latex-preview)
(autoload 'prettytex-cu-p "prettytex-cu")
(autoload 'prettytex-paper-select-template "prettytex-paper" nil t)

(declare-function TeX-escaped-p "tex" (&optional pos))
(declare-function TeX-in-comment "tex" ())
(declare-function TeX-verbatim-p "tex" (&optional pos))
(declare-function TeX-find-closing-brace "tex" (&optional depth limit))
(declare-function LaTeX-verbatim-environments "latex" ())
(defvar prettytex-latex-appearance-features)

(defconst prettytex-latex--math-environments
  (append '("math" "displaymath" "equation" "equation*" "eqnarray" "eqnarray*"
            "align" "align*" "aligned" "split" "gather" "gather*" "gathered"
            "multline" "multline*" "multlined" "alignat" "alignat*" "flalign" "flalign*")
          prettytex--grid-names))

(defconst prettytex-latex--delimiter
  (rx (or "$$" "$" "\\(" "\\)" "\\[" "\\]"
          (seq "\\" (group (or "begin" "end")) (* blank)
               "{" (group (+ (in "a-zA-Z@*"))) "}")
          (group (regexp prettytex-latex--tikz-opener)))))

(defconst prettytex-latex--paragraph (rx "\n" (* blank) "\n"))
(defconst prettytex-latex--structural
  (rx "\\" (group (or "documentclass" "begin" "end" "verb" "lstinline" "mintinline"
                       "newcommand" "renewcommand" "providecommand" "DeclareRobustCommand"
                       "DeclareMathOperator" "NewDocumentCommand" "RenewDocumentCommand"
                       "ProvideDocumentCommand" "DeclareDocumentCommand"
                       "newenvironment" "renewenvironment" "NewDocumentEnvironment"
                       "RenewDocumentEnvironment" "DeclareDocumentEnvironment"
                       "def" "edef" "gdef" "xdef" "newtheorem" "declaretheorem" "label" "url" "path"))
      (or eol (not (in "a-zA-Z@")))))

(defvar-local prettytex-latex--excluded nil
  "Sorted vector of marker pairs for definitions, code and document boundaries.")
(defvar-local prettytex-latex--preamble-end nil
  "End of the preamble, tracked separately from definitions and literal text.")
(defvar-local prettytex-latex--preamble nil
  "Markers for a document class and its matching document start.")
(defvar-local prettytex-latex--pairs []
  "Matched environment boundaries in buffer order.")
(defvar-local prettytex-latex--structure-changed nil)
(defvar-local prettytex-latex--delimiter-changed nil)
(defvar-local prettytex-latex--word-edit nil)

(defun prettytex-latex--skip-space ()
  "Skip whitespace and TeX comments between declaration arguments."
  (skip-chars-forward " \n\t\r")
  (while (eq (char-after) ?%)
    (forward-line)
    (skip-chars-forward " \n\t\r")))

(defun prettytex-latex--group ()
  "Move over one braced argument or stop at the end of incomplete input."
  (prettytex-latex--skip-space)
  (when (eq (char-after) ?{)
    (forward-char)
    (goto-char (or (TeX-find-closing-brace) (point-max)))))

(defun prettytex-latex--skip-command (name)
  "Skip the arguments of a definition or literal command NAME."
  (skip-chars-forward "* \t\n")
  (cond
   ((member name '("verb" "lstinline" "mintinline"))
    (unless (equal name "verb") (prettytex--tex-group t))
    (when (equal name "mintinline") (prettytex-latex--group))
    (if (and (not (equal name "verb")) (eq (char-after) ?{))
        (prettytex-latex--group)
      (unless (eolp)
        (let ((delim (string (char-after))))
          (forward-char)
          (unless (search-forward delim (line-end-position) t) (end-of-line))))))
   ((member name '("def" "edef" "gdef" "xdef"))
    (when (search-forward "{" nil t)
      (backward-char)
      (prettytex-latex--group)))
   ((member name '("label" "url" "path")) (prettytex-latex--group))
   (t
    (unless (prettytex-latex--group)
      (when (looking-at (rx "\\" (or (+ (in "a-zA-Z@")) nonl)))
        (goto-char (match-end 0))))
    (if (string-match-p "Document" name)
        (prettytex-latex--group)
      (dotimes (_ 2)
        (prettytex-latex--skip-space)
        (prettytex--tex-group t)))
    (prettytex-latex--group)
    (when (string-suffix-p "environment" (downcase name))
      (prettytex-latex--group)))))

(defun prettytex-latex--code-environments ()
  (append (LaTeX-verbatim-environments)
          '("Verbatim" "Verbatim*" "lstlisting" "lstlisting*"
            "minted" "minted*" "comment" "alltt" "code")))

(defun prettytex-latex--index ()
  "Locate regions which may span many paragraphs, without parsing formulas."
  (save-restriction
    (widen)
    (save-excursion
      (goto-char (point-min))
      (let ((case-fold-search nil)
            (code (prettytex-latex--code-environments))
            spans class body document stack pairs)
        (while (re-search-forward prettytex-latex--structural nil t)
          (let ((start (match-beginning 0)) (name (match-string-no-properties 1)))
            (goto-char (match-end 1))
            (unless (or (TeX-escaped-p start)
                        (save-excursion (goto-char start) (TeX-in-comment)))
              (cond
               ((equal name "documentclass") (setq class start))
               ((member name '("begin" "end"))
                (let ((env (prettytex--tex-environment-name)))
                  (cond
                   ((equal env "document")
                    (if (equal name "begin")
                        (setq body (point) document start stack nil pairs nil)
                      (push (cons start (point-max)) spans)
                      (goto-char (point-max))))
                   ((and (equal name "begin") (member env code))
                    (unless (re-search-forward
                             (concat "\\\\end[ \t]*{" (regexp-quote env) "}") nil t)
                      (goto-char (point-max)))
                    (push (cons start (point)) spans))
                   ((not (bound-and-true-p prettytex-latex-appearance-mode)))
                   ((equal name "begin")
                    (push (list env start (point)) stack))
                   ((and stack env (equal (caar stack) env))
                    (let* ((open (pop stack))
                           (bounds (list env (copy-marker (nth 1 open) t)
                                         (copy-marker (nth 2 open)) (copy-marker start t)
                                         (copy-marker (point)))))
                      ;; A drawing owns its labels, including math and nested
                      ;; axis environments.  Keep the index disjoint.
                      (when (equal env "tikzpicture")
                        (while (and spans (> (caar spans) (nth 1 open))) (pop spans))
                        (push (cons (nth 2 open) start) spans))
                      (push (cons (nth 1 bounds) bounds) pairs)
                      (push (cons (nth 3 bounds) bounds) pairs)))
                   (t (setq stack nil)))))
               ((member name '("newtheorem" "declaretheorem"))
                (prettytex--tex-environment name)
                (push (cons start (point)) spans))
               (t (prettytex-latex--skip-command name)
                  (push (cons start (point)) spans))))))
        (setq prettytex-latex--preamble
              (when (and class document (< class document))
                (cons (copy-marker class t) (copy-marker document t)))
              prettytex-latex--preamble-end
              (when (or body class) (copy-marker (or body (point-max)))))
        (setq prettytex-latex--pairs
              (vconcat (sort pairs (lambda (a b) (< (car a) (car b))))))
        (vconcat (mapcar (lambda (pair)
                           (cons (copy-marker (car pair) t) (copy-marker (cdr pair))))
                         (nreverse spans)))))))

(defun prettytex-latex--excluded-end (pos &optional allow-preamble)
  "Return the end of a protected region containing POS.
ALLOW-PREAMBLE admits metadata, still excluding definitions and literal text."
  (unless prettytex-latex--excluded
    (setq prettytex-latex--excluded (prettytex-latex--index)))
  (if (and (not allow-preamble) prettytex-latex--preamble-end
           (< pos prettytex-latex--preamble-end))
      (marker-position prettytex-latex--preamble-end)
    (let ((lo 0) (hi (length prettytex-latex--excluded)))
      (while (< lo hi)
        (let ((mid (/ (+ lo hi) 2)))
          (if (<= (car (aref prettytex-latex--excluded mid)) pos)
              (setq lo (1+ mid))
            (setq hi mid))))
      (when (> lo 0)
        (let ((end (cdr (aref prettytex-latex--excluded (1- lo)))))
          (when (< pos end) (marker-position end)))))))

(defun prettytex-latex--protected-p (pos)
  "Use AUCTeX syntax for ordinary comments, escaped and verbatim text."
  (or (prettytex-latex--excluded-end pos)
      (TeX-escaped-p pos)
      (save-excursion
        (goto-char pos)
        (or (TeX-in-comment) (TeX-verbatim-p)))))

;; Scan each paragraph from the left.  A dollar at a JIT boundary may
;; close a formula, even when the previous overlay is currently revealed.
(defvar-local prettytex-latex--through nil)
(defvar-local prettytex-latex--through-bounds nil)
(defvar-local prettytex-latex--limit nil)
(defvar-local prettytex-latex--scan-start nil)
(defvar-local prettytex-latex--fragments nil
  "Recent fragments in reverse order, including their original source.
The gaps between SCAN-START and THROUGH are known non-math positions.")

(defvar-local prettytex-latex--prefix nil
  "Complete pairs preceding the current line, pending a paragraph check.")
(defvar-local prettytex-latex--block-seen nil)

(defun prettytex-latex--reset-scan ()
  "Forget all positions on an edit or a change of notation."
  (setq prettytex-latex--through nil prettytex-latex--fragments nil
        prettytex-latex--prefix nil))

(defun prettytex-latex--start ()
  (if (re-search-backward prettytex-latex--paragraph nil t)
      (match-end 0)
    (point-min)))

(defun prettytex-latex--finish ()
  (if (re-search-forward prettytex-latex--paragraph nil t)
      (match-beginning 0)
    (point-max)))

(defun prettytex-latex--pair (beg opener env limit)
  "Scan from just after OPENER at BEG through its mate before LIMIT.
ENV is the outer environment name, or nil.  Track nested environment
names explicitly.  On ambiguity leave the remaining paragraph in source."
  (let ((inside (point))
        (stack (and env (list env)))
        (close (pcase opener ("\\(" "\\)") ("\\[" "\\]") (_ opener)))
        done invalid)
    (while (and (not done) (not invalid)
                (re-search-forward prettytex-latex--delimiter limit t))
      (let ((pos (match-beginning 0)) (token (match-string-no-properties 0))
            (action (match-string 1)) (name (match-string-no-properties 2)))
        (unless (prettytex-latex--protected-p pos)
          (cond
           ((equal action "begin") (push name stack))
           ((equal action "end")
            (if (not (equal (pop stack) name)) (setq invalid t)
              (when (and env (null stack)) (setq done pos))))
           ;; The block parser checks math delimiters inside individual cells or steps.
           ((member env '("tabular" "tabularx" "longtable" "algorithm" "algorithm*" "pchstack")))
           ((and (not env) (null stack) (equal close "$") (equal token "$$"))
            ;; Adjacent inline expressions share no delimiter: $a$$b$.
            (backward-char)
            (setq done pos))
           ((and (equal token "$") (memq (char-before pos) '(?\s ?\t ?\n))
                 (looking-at-p (rx (or alnum "\\" "{"))))
            ;; While editing "$x and $y$", the second dollar might
            ;; belong to the next formula.  Do not hide the prose.
            (setq invalid t))
           ((and (not env) (null stack) (equal token close)) (setq done pos))
           (t (setq invalid t))))))
    (if (not done) (progn (goto-char limit) nil)
      (when (and (< inside done) (<= (- (point) beg) 4100))
        (let* ((source (buffer-substring-no-properties beg (point)))
               (wrapped (member env '("math" "displaymath")))
               (kind (cond ((and env (not wrapped)) 'environment)
                           ((or (equal env "math") (member opener '("$" "\\("))) 'inline)
                           (t 'display))))
          (make-prettytex-fragment
           :beg beg :end (point) :kind kind :source source
           :body (if (eq kind 'environment) source
                   (buffer-substring-no-properties inside done))
           :context prettytex-preamble-profile))))))

(defun prettytex-latex--block (beg token name limit)
  "Recognize a standalone table or pseudocode block without swallowing other math.
On failure leave point after TOKEN so the usual inline scan continues."
  (when-let* (prettytex--cache
              (block (save-excursion
                       (prettytex-latex--pair beg token name (min limit (+ beg 4096)))))
              ((prettytex--standalone-p block))
              ((prettytex--parse-stored (prettytex-fragment-body block) beg)))
    (goto-char (prettytex-fragment-end block))
    block))

(defun prettytex-latex--drawing (beg token)
  "Return a standalone TikZ fragment without reading or evaluating its source."
  (when (and (bound-and-true-p prettytex-latex-appearance-mode)
             (not (prettytex-latex--protected-p beg))
             (save-excursion (goto-char beg) (skip-chars-backward " \t") (bolp)))
    (let* ((open (string-match (rx "\\begin" (* blank) "{tikzpicture}") token))
           (start (and open (+ beg open)))
           (pairs prettytex-latex--pairs)
           (entry (and start (> (length pairs) 0)
                       (aref pairs (prettytex--checkpoint pairs start))))
           (end (if open
                    (and entry (= start (nth 2 entry)) (marker-position (nth 5 entry)))
                  (point))))
      (when (and end (<= end (point-max)) (<= (- end beg) 65536)
                 (save-excursion (goto-char end) (looking-at-p "[ \t]*$")))
        (goto-char end)
        (make-prettytex-fragment :beg beg :end end :kind 'tikz
                                 :source (buffer-substring-no-properties beg end))))))

(defun prettytex-latex--scan-to (pos)
  "Scan up to POS and finish the pair containing it, if any."
  (let ((case-fold-search nil))
    (unless (and prettytex-latex--through
                 (<= prettytex-latex--through pos)
                 (<= pos prettytex-latex--limit))
      (goto-char pos)
      (setq prettytex-latex--limit (save-excursion (prettytex-latex--finish))
            prettytex-latex--through (prettytex-latex--start)
            prettytex-latex--through-bounds (cons (point-min) (point-max))
            prettytex-latex--block-seen nil
            prettytex-latex--fragments nil)
      ;; Only resume after a complete delimiter pair in the same paragraph.
      ;; Recompute both paragraph boundaries even for a whitespace edit.
      (let ((start prettytex-latex--through))
        (when (and prettytex-latex--prefix (= start prettytex-latex--scan-start)
                   (<= (prettytex-fragment-end (car prettytex-latex--prefix)) pos))
          (setq prettytex-latex--fragments prettytex-latex--prefix
                prettytex-latex--through (prettytex-fragment-end (car prettytex-latex--prefix))))
        (setq prettytex-latex--prefix nil prettytex-latex--scan-start start)))
    (goto-char prettytex-latex--through)
    (while (and (<= (point) pos)
                (re-search-forward (rx (any "$\\")) (min (point-max) (1+ pos)) t))
      (let ((beg (1- (point))))
        (goto-char beg)
        (if (not (looking-at prettytex-latex--delimiter))
            (forward-char)
          (let ((token (match-string-no-properties 0))
                (drawing (match-beginning 3))
                (name (match-string-no-properties 2)) (action (match-string 1)))
            (goto-char (match-end 0))
            (when-let* ((item
                         (cond
                          ((or drawing (and (equal action "begin") (equal name "tikzpicture")))
                           (prettytex-latex--drawing beg token))
                          ((and (equal action "begin")
                                (member name '("tabular" "tabularx" "longtable"
                                               "algorithm" "algorithm*" "pchstack"))
                                (not (prettytex-latex--protected-p beg)))
                           (prettytex-latex--block beg token name prettytex-latex--limit))
                          ((and (or (and (equal action "begin")
                                         (member name prettytex-latex--math-environments))
                                    (member token '("$" "$$" "\\(" "\\[")))
                                (not (prettytex-latex--protected-p beg)))
                           (prettytex-latex--pair beg token name prettytex-latex--limit)))))
              ;; Bound both retention and backward lookups on a long line.
              (when (length> prettytex-latex--fragments 31)
                (setq prettytex-latex--fragments nil
                      prettytex-latex--scan-start beg))
              (push item prettytex-latex--fragments))))))
    ;; On an unsuccessful search point stays after the last delimiter.
    ;; Everything through POS has still been examined.
    (setq prettytex-latex--through (max (point) (min (point-max) (1+ pos))))))

(defun prettytex-latex--at (pos)
  "Return the whole math fragment containing POS, if any.
Math, punctuation and command fontifiers may revisit the same line
in different orders.  Reuse both hits and gaps in the scanned span."
  (when (and prettytex-latex--through
             (or (/= (car prettytex-latex--through-bounds) (point-min))
                 (/= (cdr prettytex-latex--through-bounds) (point-max))))
    (prettytex-latex--reset-scan))
  (unless (and prettytex-latex--through
               (<= prettytex-latex--scan-start pos) (< pos prettytex-latex--through))
    (save-excursion (prettytex-latex--scan-to pos)))
  (let ((items prettytex-latex--fragments))
    (while (and items (> (prettytex-fragment-beg (car items)) pos))
      (setq items (cdr items)))
    (when (and items (< pos (prettytex-fragment-end (car items))))
      (car items))))

(defun prettytex-latex--fragment (beg)
  (when-let* ((item (prettytex-latex--at beg))
              ((= beg (prettytex-fragment-beg item))))
    item))

(defun prettytex-latex--rewind ()
  (unless (looking-at-p (rx (* blank) eol))
    (when-let* ((item (prettytex-latex--at (point))))
      (goto-char (prettytex-fragment-beg item)))))

(defun prettytex-latex--structural-edit-p (from to beg end)
  (goto-char from)
  (let ((case-fold-search nil) environment)
    (or (and (save-excursion
               (re-search-forward
                (rx "\\" (or "documentclass" (seq "begin" (* blank) "{document}"))) to t))
             'preamble)
        (when-let* ((prettytex-latex--excluded)
                    (stop (prettytex-latex--excluded-end beg)))
          ;; Coordinates and plot data are opaque to the math scanner.
          ;; Edits to the actual delimiters still go through the loop below.
          (unless (and (<= end stop) (> (length prettytex-latex--pairs) 0)
                       (let ((pair (aref prettytex-latex--pairs
                                         (prettytex--checkpoint prettytex-latex--pairs stop))))
                         (and (= stop (nth 4 pair)) (equal (nth 1 pair) "tikzpicture"))))
            stop))
        (catch 'changed
          (while (re-search-forward prettytex-latex--structural to t)
            (unless (prettytex--untouched-directive-p (match-beginning 0) beg end)
              (unless (and (member (match-string 1) '("begin" "end"))
                           (save-excursion
                             (goto-char (match-end 1))
                             (let ((name (prettytex--tex-environment-name)))
                               (not (or (equal name "document")
                                        (member name (prettytex-latex--code-environments)))))))
                (throw 'changed t))
              (setq environment 'environment)))
          environment))))

(defun prettytex-latex--delimiter-edit-p (beg end)
  (goto-char beg)
  (or (eq (char-before) ?\\)
      (re-search-forward (rx (any "$%\\\n")) end t)))

(defun prettytex-latex--argument-edit-p (beg end)
  "Recognize a plain character edit inside an exposed braced argument.
Check both the old and new text via `prettytex-latex--word-edit-p'.
The opening punctuation keeps the line nonempty, even at the
first digit of an exponent.  Commands inside the group need the
usual checks, but a command before it cannot consume these digits."
  (when-let* ((state prettytex-edit--active)
              ((<= (- end beg) 1))
              ((prettytex-edit--inside state beg end))
              (left (overlay-end (prettytex-edit--state-left state)))
              (right (overlay-start (prettytex-edit--state-right state))))
    (and (<= (point-min) left) (< left beg) (< end right) (<= right (point-max))
         (<= (- right left) 1024)
         (eq (char-before right) ?})
         (save-excursion
           (goto-char left)
           (skip-chars-forward "_^ \t" beg)
           (and (< (point) beg) (eq (char-after) ?{)
                (not (save-match-data (search-forward "\\" right t)))
                (progn (goto-char beg) (skip-chars-forward "[:alnum:]" end) (= (point) end)))))))

(defun prettytex-latex--word-edit-p (beg end)
  "Recognize letters and spaces following a word on a simple line.
An unchanged letter keeps the line nonempty.  A preceding command
might introduce verbatim text with an arbitrary delimiter.  Inside
an open inline formula we can start after its known delimiter."
  (goto-char beg)
  (skip-chars-backward " \t")
  (or (prettytex-latex--argument-edit-p beg end)
      (and (not (bolp)) (eq (char-syntax (char-before)) ?w)
           ;; A local syntax table can treat hyphens as word constituents.
           (not (eq (char-before) ?-))
           (let ((start (line-beginning-position))
                 (open (car prettytex--current)))
             (when (and open (<= start open) (< (1+ open) (point) (cdr prettytex--current)))
               (cond ((eq (char-after open) ?$) (setq start (1+ open)))
                     ((and (eq (char-after open) ?\\) (eq (char-after (1+ open)) ?\())
                      (setq start (+ open 2)))))
             (not (search-backward "\\" start t)))
           (progn (goto-char beg) (skip-chars-forward "[:alpha:] \t" end) (= (point) end)))))

(defun prettytex-latex--fontify-argument ()
  "Let JIT finish a single changed character before drawing the window.
Leave pending input, deferred fontification and larger changes to Emacs."
  (when (and prettytex-edit--active prettytex-latex--word-edit
             (not prettytex-latex--structure-changed)
             jit-lock-mode (not jit-lock-defer-time) (not memory-full)
             (not (or (bound-and-true-p multiple-cursors-mode) (use-region-p)
                      (bound-and-true-p isearch-mode)))
             (eq (current-buffer) (window-buffer)) (display-graphic-p)
             (memq this-command '(self-insert-command delete-backward-char
                                  backward-delete-char-untabify delete-char)))
    (let ((pos (if (eq this-command 'self-insert-command) (1- (point)) (point)))
          (line (line-beginning-position)))
      (when (and (< line pos (point-max)) (<= (- pos line) 1024)
                 (not (get-text-property pos 'fontified))
                 (eq (get-text-property (1+ pos) 'fontified) t)
                 (not (text-property-not-all line pos 'fontified t))
                 (prettytex-latex--argument-edit-p pos (point))
                 (not (input-pending-p)))
        ;; JIT skips the clean prefix.  Including it in the request lets
        ;; Font Lock extend back to BOL without scheduling another redraw.
        (jit-lock-fontify-now line (1+ pos))))))

(defun prettytex-latex--before-change (beg end)
  (save-excursion
    (save-match-data
      (setq prettytex-latex--word-edit (prettytex-latex--word-edit-p beg end)
            prettytex-latex--delimiter-changed (prettytex-latex--delimiter-edit-p beg end)
            prettytex-latex--structure-changed
            (prettytex-latex--structural-edit-p
             (progn (goto-char beg) (line-beginning-position))
             (progn (goto-char end) (line-end-position)) beg end))
      (setq prettytex-latex--prefix
            (when (and prettytex-latex--through (not prettytex-latex--block-seen)
                       (not prettytex-latex--delimiter-changed)
                       (not prettytex-latex--structure-changed)
                       (= (point-min) (car prettytex-latex--through-bounds))
                       (= (point-max) (cdr prettytex-latex--through-bounds))
                       (<= prettytex-latex--scan-start beg end prettytex-latex--limit))
              (goto-char beg)
              (let ((line (line-beginning-position))
                    (items prettytex-latex--fragments))
                (while (and items (> (prettytex-fragment-end (car items)) line))
                  (setq items (cdr items)))
                items))
            prettytex-latex--through nil prettytex-latex--fragments nil)
      (when (eq prettytex-display 'source) (setq prettytex-latex--excluded nil)))))

(defun prettytex-latex--after-change (beg end _old-length)
  "Classify both sides of an edit, even inside a revealed formula.
The core defers math repair for that formula until point leaves it."
  (save-excursion
    (save-match-data
      (let ((old prettytex-latex--structure-changed)
            (new (prettytex-latex--structural-edit-p
                  (progn (goto-char beg) (line-beginning-position))
                  (progn (goto-char end) (line-end-position)) beg end)))
        (when (and prettytex-latex--prefix
                   (or old new (prettytex-latex--delimiter-edit-p beg end)))
          (setq prettytex-latex--prefix nil))
        (when (or old new)
          (setq prettytex-latex--excluded nil
                prettytex-latex--structure-changed
                (cond ((memq 'preamble (list old new)) 'preamble)
                      ((and (memq old '(nil environment)) (memq new '(nil environment)))
                       'environment)
                      (t t))
                prettytex--master-dirty prettytex-latex--structure-changed))))))

(defun prettytex-latex--change-region (from to beg end)
  "Repair delimiter pairing across lines, including a deleted closing marker."
  (let ((structural prettytex-latex--structure-changed))
    (cond
     ((or structural prettytex-latex--delimiter-changed
          (prettytex-latex--delimiter-edit-p beg end))
      ;; Ordinary environment edits change pairing, but math cannot
      ;; cross a paragraph.  Protected regions can extend to EOF.
      (cons (if (eq structural 'preamble)
                (point-min)
              (goto-char from)
              (prettytex-latex--start))
            (if (and structural (not (eq structural 'environment))) (point-max)
              (goto-char to)
              (prettytex-latex--finish))))
     ((and prettytex-latex--word-edit (prettytex-latex--word-edit-p beg end))
      'local))))

(defun prettytex-latex--conflict (beg end)
  "Keep folds, preview-latex and composed symbols in control of their text."
  (or (text-property-not-all beg end 'composition nil)
      (cl-some (lambda (ov)
                 (or (eq (overlay-get ov 'category) 'TeX-fold)
                     (overlay-get ov 'preview-state)))
               (overlays-in beg end))))

(defvar-local prettytex-latex--yield-hook nil)
(declare-function prettytex-latex-appearance-mode "prettytex-latex-appearance" (&optional arg))

(defun prettytex-latex--yield (beg end &rest _)
  "Remove complete PrettyTeX overlays when another package takes over."
  (when (bound-and-true-p prettytex-latex-mode)
    (run-hook-with-args 'prettytex-latex--yield-hook beg end)
    (dolist (ov (overlays-in beg end))
      (cond ((overlay-get ov 'prettytex-math) (delete-overlay ov))
            ((overlay-get ov 'prettytex-preview) (prettytex--preview-modified ov))))))

(defun prettytex-latex--unfold (overlays)
  (when (bound-and-true-p prettytex-latex-mode)
    (dolist (ov overlays)
      (when (and (eq (overlay-get ov 'category) 'TeX-fold) (overlay-buffer ov))
        (jit-lock-refontify (overlay-start ov) (overlay-end ov))))))

(defvar LaTeX--flymake-proc)
(declare-function flymake-diagnostic-text "flymake" (diag))
(declare-function flymake-diagnostic-type "flymake" (diag))
(declare-function flymake-diagnostic-beg "flymake" (diag))
(declare-function flymake-make-diagnostic "flymake" (locus beg end type text &optional data overlay-properties))

(defun prettytex-latex--chktex-position (column)
  "Convert ChkTeX's one-based UTF-8 byte column on this line to a position.
ChkTeX expands tabs at eight-byte stops, independent of Emacs display."
  (let ((offset 0) (target (1- column)) (end (line-end-position)))
    (while (and (< offset target) (< (point) end))
      (cl-incf offset (if (eq (char-after) ?\t)
                          (- 8 (% offset 8))
                        (string-bytes (char-to-string (char-after)))))
      (forward-char))
    (and (= offset target) (< (point) end) (point))))

(defun prettytex-latex--literal-bracket-p (pos)
  "Recognize the two warning sites in Org's literal bibliography label {[}12]."
  (save-excursion
    (beginning-of-line)
    (and (looking-at (rx (* blank) "{[" (group "}") (+ digit) (group "]") (or blank eol)))
         (memq pos (list (match-beginning 1) (match-beginning 2))))))

(defun prettytex-latex--chktex-records (diagnostics)
  "Pair AUCTeX DIAGNOSTICS with raw ChkTeX positions before output is discarded."
  (save-excursion
    (goto-char (point-min))
    (catch 'unknown
      (mapcar
       (lambda (diag)
         (unless (and (re-search-forward
                       (rx bol "stdin:" (group (+ digit)) ":" (group (+ digit))
                           ":" (group (+ digit)) ":" (group (+ nonl)) eol) nil t)
                      (equal (match-string-no-properties 4) (flymake-diagnostic-text diag)))
           (throw 'unknown nil))
         (list (string-to-number (match-string 1)) (string-to-number (match-string 2))
               (string-to-number (match-string 3)) diag))
       diagnostics))))

(defun prettytex-latex--chktex-diagnostics (source diagnostics)
  "Adjust byte columns and literal bibliography brackets in SOURCE.
Keep the original report on an unfamiliar format or a source mismatch."
  (save-match-data
    (if-let* ((records (prettytex-latex--chktex-records diagnostics)))
        (with-current-buffer source
          (save-restriction
            (widen)
            (save-excursion
              (goto-char (point-min))
              (let ((line 1) result)
                (pcase-dolist (`(,row ,column ,code ,diag) records)
                  (forward-line (- row line))
                  (setq line row)
                  (let ((pos (prettytex-latex--chktex-position column)))
                    (cond
                     ((and pos (= code 9) (prettytex-latex--literal-bracket-p pos)))
                     ((and pos (or (memq code '(3 9 10))
                                   (not (equal pos (flymake-diagnostic-beg diag)))))
                      ;; ChkTeX points to the backslash for an escaped brace.
                      (when (and (= code 3) (looking-at-p (rx "\\" (any "{}"))))
                        (cl-incf pos))
                      (push (flymake-make-diagnostic source pos (1+ pos)
                                                     (flymake-diagnostic-type diag)
                                                     (flymake-diagnostic-text diag)) result))
                     (t (push diag result)))))
                (nreverse result)))))
      diagnostics)))

(defun prettytex-latex--flymake (check report &rest args)
  "Correct only the results of AUCTeX's own ChkTeX process."
  (if (not (bound-and-true-p prettytex-latex-mode))
      (apply check report args)
    (let ((source (current-buffer)) (tick (buffer-chars-modified-tick)))
      (apply check
             (lambda (diags &rest options)
               (let ((output (current-buffer)))
                 (when (and (consp diags) (buffer-live-p source)
                            (with-current-buffer source
                              (and (bound-and-true-p prettytex-latex-mode)
                                   (= tick (buffer-chars-modified-tick))
                                   (processp LaTeX--flymake-proc)
                                   (eq output (process-buffer LaTeX--flymake-proc)))))
                   (setq diags (prettytex-latex--chktex-diagnostics source diags))))
               (apply report diags options))
             args))))

;; TeX-fold creates overlays without editing or refontifying the underlying
;; text.  Its commands can run after we have already rendered the formula.
(defconst prettytex-latex--handlers
  '((LaTeX-flymake prettytex-latex--flymake :around)
    (LaTeX-fill-region-as-paragraph prettytex--fill-source :around)
    (TeX-fold-make-overlay prettytex-latex--yield :after)
    (TeX-fold-remove-overlays prettytex-latex--unfold :before)
    (preview-toggle prettytex-latex--preview-changed :after)
    (preview-delete prettytex-latex--preview-changed :before)))

(defun prettytex-latex--preview-changed (ov &rest _)
  (when (and (bound-and-true-p prettytex-latex-mode)
             (eq (overlay-buffer ov) (current-buffer)))
    (prettytex-latex--yield (overlay-start ov) (overlay-end ov))
    (jit-lock-refontify (overlay-start ov) (overlay-end ov))))

(defun prettytex-latex--fontified (beg end &rest _)
  (when (and (bound-and-true-p prettify-symbols-mode)
             (text-property-not-all beg end 'composition nil))
    (dolist (ov (overlays-in beg end))
      (when (and (overlay-buffer ov) (overlay-get ov 'prettytex-structure)
                 (text-property-not-all (overlay-start ov) (overlay-end ov) 'composition nil))
        (run-hook-with-args 'prettytex-latex--yield-hook (overlay-start ov) (overlay-end ov)))
      (when (and (overlay-get ov 'prettytex-math)
                 (text-property-not-all (overlay-start ov) (overlay-end ov) 'composition nil))
        (delete-overlay ov)))))

(defun prettytex-latex--offer (fragment)
  (when (or (not (eq (prettytex-fragment-kind fragment) 'tikz))
            (and (bound-and-true-p prettytex-latex-appearance-mode)
                 (memq 'graphics prettytex-latex-appearance-features)
                 (not (prettytex-latex--conflict (prettytex-fragment-beg fragment)
                                                 (prettytex-fragment-end fragment)))))
    (prettytex--preview-offer fragment)))

(defconst prettytex-latex--adapter
  (make-prettytex-adapter
   :regexp prettytex-latex--delimiter
   :preview-property 'prettytex-preview
   :discard #'prettytex--preview-modified
   :offer #'prettytex-latex--offer :move #'prettytex--preview-move
   :clear #'prettytex--preview-clear :resize #'prettytex--preview-resize
   :fragment #'prettytex-latex--fragment :rewind #'prettytex-latex--rewind
   :conflict #'prettytex-latex--conflict :change-region #'prettytex-latex--change-region
   :rescan #'prettytex--master-queue))

(defun prettytex-latex--disable ()
  (prettytex--release-handlers 'prettytex-latex--handlers)
  (when (bound-and-true-p prettytex-latex-appearance-mode)
    (prettytex-latex-appearance-mode -1))
  (prettytex--master-stop)
  (remove-function (local 'font-lock-fontify-region-function) #'prettytex-latex--fontified)
  (remove-hook 'prettytex--before-refresh-hook #'prettytex-latex--reset-scan t)
  (remove-hook 'before-change-functions #'prettytex-latex--before-change t)
  (remove-hook 'after-change-functions #'prettytex-latex--after-change t)
  (remove-hook 'post-command-hook #'prettytex-latex--fontify-argument t)
  (remove-hook 'change-major-mode-hook #'prettytex-latex--disable t)
  (prettytex-core-stop)
  (prettytex--preview-disable)
  (prettytex-latex--reset-scan)
  (setq prettytex-latex--pairs [] prettytex-latex--excluded nil
        prettytex-latex--preamble-end nil prettytex-latex--preamble nil
        prettytex-latex--structure-changed nil))

;;;###autoload
(define-minor-mode prettytex-latex-mode
  "Display math in AUCTeX using the current notation profile.
Use `prettytex-set-display' to switch between Pretty, Hybrid and Source."
  :lighter " ∑"
  :keymap (let ((map (make-sparse-keymap)))
            ;; Reuse the user's selector key without binding a function key globally.
            (define-key map [remap paper-select-template] #'prettytex-paper-select-template)
            map)
  (cond
   ((not prettytex-latex-mode)
    (when (eq prettytex--adapter prettytex-latex--adapter) (prettytex-latex--disable)))
   ((not (and (derived-mode-p 'LaTeX-mode) (featurep 'latex)))
    (setq prettytex-latex-mode nil)
    (user-error "This mode requires AUCTeX LaTeX-mode"))
   ((and prettytex--adapter (not (eq prettytex--adapter prettytex-latex--adapter)))
    (setq prettytex-latex-mode nil)
    (user-error "Another PrettyTeX adapter is active"))
   ((not prettytex--adapter)
    (prettytex--preview-enable prettytex-latex--backend)
    (prettytex--use-handlers 'prettytex-latex--handlers)
    (add-function :after (local 'font-lock-fontify-region-function) #'prettytex-latex--fontified)
    (add-hook 'prettytex--before-refresh-hook #'prettytex-latex--reset-scan nil t)
    (add-hook 'before-change-functions #'prettytex-latex--before-change nil t)
    (add-hook 'after-change-functions #'prettytex-latex--after-change -5 t)
    (add-hook 'post-command-hook #'prettytex-latex--fontify-argument 96 t)
    (add-hook 'change-major-mode-hook #'prettytex-latex--disable nil t)
    (condition-case err
        (progn
          (prettytex--master-start)
          (prettytex-core-start prettytex-latex--adapter))
      ((error quit)
       (setq prettytex-latex-mode nil)
       (prettytex-latex--disable)
       (signal (car err) (cdr err)))))))

(provide 'prettytex-latex)
;;; prettytex-latex.el ends here
