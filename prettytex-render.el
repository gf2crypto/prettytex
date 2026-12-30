;;; prettytex-render.el --- Render parsed math as a string -*- lexical-binding: t; -*-

;;; Code:
(require 'prettytex-parser)
(require 'prettytex-inline)
(require 'prettytex-wide)
(require 'prettytex-table)
(require 'color)

(defgroup prettytex nil
  "Display mathematical notation in text buffers."
  :group 'text)

(defface prettytex-table-face '((t nil)) "Text in table cells." :group 'prettytex)
(declare-function prettytex-edit-table-cell "prettytex-core" (&optional event))

(defconst prettytex--table-map
  (let ((map (make-sparse-keymap)))
    (define-key map [mouse-1] #'prettytex-edit-table-cell)
    map))

(defcustom prettytex-script-scale 0.75
  "Size factor per level of scripts."
  :type 'float)
(defcustom prettytex-script-minimum 0.55
  "Minimum size of nested scripts relative to normal text."
  :type 'float)
(defcustom prettytex-superscript-raise 0.4
  "Raise a superscript by this fraction of its height.
For powers within powers, each further rise uses the parent exponent's height."
  :type 'float)
(defcustom prettytex-subscript-lower 0.22
  "Lower subscripts by this fraction of the parent height."
  :type 'float)
(defcustom prettytex-paired-scripts t
  "Place simple subscripts and superscripts in one column in graphical Emacs.
Allow one trailing nested script per row.  Keep separate shifts for
more complex scripts and missing glyphs."
  :type 'boolean)
(defcustom prettytex-inline-stacks t
  "Use measured horizontal bars for short fractions and roots in paragraphs.
Requires a graphical display and a font with a horizontal extender.
Fractions also require the compact fraction style."
  :type 'boolean)
(defcustom prettytex-wide-accents t
  "Use the math font's wide accents and arrows above short expressions.
If a suitable glyph is missing, keep the ordinary annotation layout."
  :type 'boolean)
(defcustom prettytex-scale 1.0
  "Scale formula text and Hybrid math previews relative to the body font."
  :type 'float)
(defcustom prettytex-fraction-style 'compact
  "How to display fractions.
Nil leaves them to LaTeX in Hybrid and shows source in Pretty.
Linear always uses a slash at the surrounding size.  Compact uses a
horizontal bar in standalone formulas with `prettytex-display-stacks'.
With `prettytex-inline-stacks' it also stacks short fractions in a
graphical paragraph.  Otherwise simple operands flank a diagonal slash."
  :type '(choice (const compact) (const linear) (const :tag "Source or LaTeX" nil)))
(defcustom prettytex-display-stacks t
  "Stack fractions, binomials and operator limits in standalone formulas.
Keep paragraph math compact.  This does not affect matrices or annotations."
  :type 'boolean)
(defcustom prettytex-math-spacing 'auto
  "How to space adjacent mathematical atoms.
Use TeX-like intervals in graphical Emacs and compact spacing in a
terminal with `auto'.  Select `tex' or `compact' to force either style."
  :type '(choice (const auto) (const tex) (const compact)))
(defcustom prettytex-math-spacing-scale 1.0
  "Width multiplier for automatic TeX-like intervals in graphical Emacs.
Explicit spaces and a custom `prettytex-relation-space' keep their width."
  :type 'float)
(defcustom prettytex-relation-space ""
  "Custom spacing around relations.
An empty string uses the current style's default, zero in compact mode."
  :type 'string)
(defcustom prettytex-colors nil
  "Additional xcolor names mapped to six-digit RGB strings."
  :type '(alist :key-type string :value-type string))

(defun prettytex--rgb (name)
  (let ((hex (or (cdr (assoc name prettytex-colors))
                 (cdr (assoc name '(("black" . "#000000") ("white" . "#ffffff")
                                    ("red" . "#ff0000") ("green" . "#00ff00")
                                    ("blue" . "#0000ff") ("cyan" . "#00ffff")
                                    ("magenta" . "#ff00ff") ("yellow" . "#ffff00")
                                    ("orange" . "#ff8000") ("gray" . "#808080")
                                    ("purple" . "#bf0040") ("violet" . "#800080")))))))
    (unless (and hex (string-match-p (rx string-start "#" (repeat 6 xdigit) string-end) hex))
      (throw 'unsupported nil))
    (mapcar (lambda (i) (/ (string-to-number (substring hex i (+ i 2)) 16) 255.0))
            '(1 3 5))))

(defun prettytex--color (spec &optional background)
  "Resolve a literal name or a single xcolor mix in SPEC."
  (pcase-let* ((`(,a ,percent ,b) (split-string spec "!"))
               (weight (if percent (/ (string-to-number percent) 100.0) 1.0)))
    (when (> weight 1) (throw 'unsupported nil))
    (let ((rgb (cl-mapcar (lambda (x y) (+ (* weight x) (* (- 1 weight) y)))
                          (prettytex--rgb a)
                          (prettytex--rgb (or b "white")))))
      (if background
          (list :background (apply #'color-rgb-to-hex (append rgb '(2)))
                :foreground (if (> (apply #'+ rgb) 1.5) "black" "white"))
        (list :foreground (apply #'color-rgb-to-hex (append rgb '(2))))))))

(defun prettytex--style-face (style)
  (pcase style
    (`(color . ,name) (prettytex--color name))
    (`(background . ,name) (prettytex--color name t))
    ("normalcolor" '(:inherit default))
    ("pmb" 'bold)
    ("boxed" '(:box t))
    ("texttt" 'fixed-pitch)
    ("textbf" 'bold)
    ((or "textit" "emph") 'italic)
    ("textsf" 'variable-pitch)
    ("textsc" '(:slant normal))
    (_ (list :height (or (cdr (assoc style '(("small" . 0.9) ("footnotesize" . 0.8)
                                             ("scriptsize" . 0.7) ("scriptstyle" . 0.7)
                                             ("scriptscriptstyle" . 0.55)
                                             ("large" . 1.2) ("Large" . 1.44)))) 1.0)))))
(defcustom prettytex-mathscr-font nil
  "Distinct script family with Latin letters at ASCII positions.
Nil preserves the source to distinguish mathscr from mathcal."
  :type '(choice (const nil) string))

;; Display strings otherwise inherit the size of the hidden LaTeX source.
;; Use the buffer's remapped default, including text-scale-mode, as the base.
(defface prettytex-variable-face '((t :inherit default :slant italic))
  "Mathematical variables.")
(defface prettytex-operator-face '((t :inherit default :slant normal))
  "Named operators.")
(defface prettytex-symbol-face '((t :inherit default))
  "Mathematical symbols.")
(defface prettytex-script-face '((t nil))
  "Additional styling of indices.")
(defface prettytex-number-face '((t :inherit default :slant normal))
  "Numerals in mathematical expressions.")
(defface prettytex-array-rule-face
  '((t :inherit (fixed-pitch prettytex-symbol-face) :height 1.1))
  "Box-drawing characters for array rules and their intersections.")
(defface prettytex-alert-face '((t :inherit warning :weight bold))
  "Emphasis in Beamer math.")

(defvar prettytex--metric-candidate nil
  "Bound to `check' by the overlay owner to detect font-dependent math.")

(defconst prettytex--math-base-face (list (list :font (font-spec)) 'default)
  "Use the remapped default attributes without a concrete source font.
Changing slant or size on a realized font makes Emacs copy its font
specification for each run on every redisplay.  An empty specification
lets glyph faces select fonts from the current attributes instead.")

(defun prettytex--plain-fixed-pitch-p ()
  "Whether fixed-pitch only supplies a family in this buffer."
  (and (not (assq 'fixed-pitch face-remapping-alist))
       (cl-every (lambda (item)
                   (or (eq (car item) :family) (eq (cdr item) 'unspecified)))
                 (face-all-attributes 'fixed-pitch))))

(defun prettytex--inline-space-face (face)
  "Resolve FACE's relative blank size once per graphical layout pass.
The replacement inherits the remapped default face of the overlay.
Store a font specification, never an open font tied to one frame.
A zoom refits the spacing from the tree."
  (let ((cache (prettytex--pass-cache))
        (height (cadar face)))
    (or (and cache (gethash height cache))
        (let ((result face))
          (when-let* (((prettytex--plain-fixed-pitch-p))
                      (sample (propertize " " 'face (append face '(default))))
                      (font (font-at 0 nil sample))
                      (size (font-get font :size))
                      ((and (integerp size) (> size 0)))
                      (family (font-get font :family))
                      (spec (list :font (font-spec :family family :size size)))
                      (probe (propertize " " 'face (list spec 'default)))
                      (match (font-at 0 nil probe))
                      ((or (eq font match) (equal (font-info font) (font-info match)))))
            (setq result spec))
          (when cache (puthash height result cache))
          result))))

(defun prettytex--drop-unit-scales (text &optional inline)
  "Simplify ordinary faces in freshly rendered TEXT after layout.
For INLINE math, retain the pixel width of baseline gaps without
selecting a different font size for each blank at every redisplay."
  (let ((i 0) (end (length text)))
    (while (< i end)
      (let ((face (get-text-property i 'face text))
            (next (next-single-property-change i 'face text end)))
        (when (and (consp face) (consp (cdr face)) (null (cddr face)))
          (cond
           ((and (equal (car face) '(:height 1.0))
                 (memq (cadr face) '(prettytex-variable-face prettytex-operator-face
                                     prettytex-number-face prettytex-symbol-face)))
            (put-text-property i next 'face (cdr face) text))
           ((and inline (eq (cadr face) 'fixed-pitch)
                 (eq (car-safe (car face)) :height) (length= (car face) 2)
                 (cl-loop for pos from i below next always (eq (aref text pos) ?\s))
                 (not (text-property-not-all i next 'display nil text))
                 (not (text-property-not-all i next 'composition nil text)))
            (put-text-property i next 'face (prettytex--inline-space-face face) text))))
        (setq i next)))))

(defun prettytex--prepare-glyphs (text)
  "Simplify a finished graphical string TEXT and return its overlay face.
Compositions are fitted to one concrete font and must keep it."
  (if (text-property-not-all 0 (length text) 'composition nil text)
      'default
    (prettytex--drop-unit-scales text)
    prettytex--math-base-face))

(defconst prettytex--alphabets
  '(("mathbb" #x1D538 #x1D552 "ℂℍℕℙℚℝℤ" "CHNPQRZ")
    ("mathcal" #x1D49C #x1D4B6 "ℬℰℱℋℐℒℳℛℯℊℴ" "BEFHILMRego")
    ("mathfrak" #x1D504 #x1D51E "ℭℌℑℜℨ" "CHIRZ")
    ("symbfit" #x1D468 #x1D482)
    ("boldsymbol" #x1D468 #x1D482)
    ("mathbf" #x1D400 #x1D41A)
    ("symbf" #x1D400 #x1D41A)
    ("symit" #x1D434 #x1D44E "ℎ" "h")
    ("mathsf" #x1D5A0 #x1D5BA)
    ("mathtt" #x1D670 #x1D68A)))

(defun prettytex--styled-greek (char alphabet)
  "Map CHAR within a Unicode Greek block, including its variant letters."
  ;; In unicode-math's default TeX style, \symbf keeps lowercase Greek italic.
  (let ((start (pcase alphabet
                 ("symit" #x1D6E2)
                 ("mathbf" #x1D6A8)
                 ("symbf" (if (<= ?Α char ?Ω) #x1D6A8 #x1D71C))
                 ((or "symbfit" "boldsymbol") #x1D71C))))
    (when start
      (when-let* ((index (cl-position char "ΑΒΓΔΕΖΗΘΙΚΛΜΝΞΟΠΡϴΣΤΥΦΧΨΩ∇αβγδεζηθικλμνξοπρςστυφχψω∂ϵϑϰϕϱϖ")))
        (+ start index)))))

(defun prettytex--styled (char alphabet)
  "Map CHAR to a Unicode mathematical ALPHABET, or reject it."
  (let* ((spec (assoc alphabet prettytex--alphabets))
         (special (cl-position char (nth 4 spec))))
    (cond (special (aref (nth 3 spec) special))
          ((prettytex-inline--sign char))
          ((eq char ?⋆) char)
          ;; Preserve the looped shape of \ell, distinct from bold italic l.
          ((and (eq char ?ℓ) (member alphabet '("boldsymbol" "symbfit"))) ?𝓵)
          ((and spec (<= ?A char ?Z)) (+ (nth 1 spec) (- char ?A)))
          ((and spec (<= ?a char ?z)) (+ (nth 2 spec) (- char ?a)))
          ((and (equal alphabet "symit") (<= ?0 char ?9)) char)
          ((and (equal alphabet "mathsf") (<= ?0 char ?9))
           (+ #x1D7E2 (- char ?0)))
          ((and (equal alphabet "mathbb") (<= ?0 char ?9))
           (+ #x1D7D8 (- char ?0)))
          ((and (equal alphabet "mathtt") (<= ?0 char ?9))
           (+ #x1D7F6 (- char ?0)))
          ;; Unicode provides bold digits, but no bold italic digit series.
          ((and (member alphabet '("mathbf" "symbf" "symbfit" "boldsymbol")) (<= ?0 char ?9))
           (+ #x1D7CE (- char ?0)))
          ((prettytex--styled-greek char alphabet))
          (t (throw 'unsupported nil)))))

(defun prettytex--compact-term-p (nodes)
  "Whether NODES can be reduced to script size without losing detail."
  (or (and (null (cdr nodes))
           (memq (caar nodes) '(variable symbol))
           (string-match-p (rx string-start alpha string-end) (cadar nodes)))
      (and (<= 1 (length nodes) 4)
           (cl-every (lambda (item)
                       (and (eq (car item) 'literal)
                            (string-match-p (rx string-start digit string-end) (cadr item))))
                     nodes))))

(defun prettytex--require-visible (text)
  "Reject an argument consisting only of spacing commands."
  (when (cl-every (lambda (c) (eq (get-char-code-property c 'general-category) 'Zs)) text)
    (throw 'unsupported nil)))

(defun prettytex--check-operand (text)
  "Validate visible delimiters in TEXT and return the first closing position.
The first and last parentheses in (a+b)(c+d) do not enclose the product."
  (prettytex--require-visible text)
  (let (stack end)
    (dotimes (i (length text))
      (let ((c (aref text i)))
        (cond
         ((memq c '(?\( ?\[ ?{ ?⟨ ?⌊ ?⌈))
          (push (aref (cdr (assoc (string c) prettytex--brackets)) 0) stack))
         ((memq c '(?\) ?\] ?} ?⟩ ?⌋ ?⌉))
          (unless (eq c (pop stack)) (throw 'unsupported nil))
          (unless (or stack end) (setq end (1+ i)))))))
    (when stack (throw 'unsupported nil))
    end))

(defun prettytex--inline-fraction-p (text)
  "Whether the whole TEXT is one stacked fraction, not a ratio of stacks."
  (and (> (length text) 0)
       (not (text-property-not-all 0 (length text) 'prettytex-inline-stack 'fraction text))))

(defun prettytex--fraction-atomic-p (nodes text)
  "Can TEXT for NODES stand beside a slash without extra parentheses?"
  (let ((end (prettytex--check-operand text)))
    (or (and (string-prefix-p "(" text) (eq end (length text)))
        (and (eq (caar nodes) 'fraction) (null (cdr nodes))
             (prettytex--inline-fraction-p text))
        (string-match-p (rx string-start alnum string-end) text)
        (and (cl-every (lambda (node) (eq (car node) 'literal)) nodes)
             (string-match-p (rx string-start (+ digit) string-end) text))
        (and (or (memq (caar nodes) '(variable root binomial))
                 (and (memq (caar nodes) '(literal symbol))
                      (string-match-p (rx string-start alnum string-end) (cadar nodes))))
             (cl-every (lambda (node) (eq (car node) 'script)) (cdr nodes))))))

(defun prettytex--fraction-boundary-p (node before)
  "Whether NODE separates a fraction from a neighbouring term."
  (or (null node)
      (and (memq (car node) '(literal symbol))
           (or (member (cadr node) '("=" "+" "-" "±" "∓" "≤" "≥" "<" ">" "≠" "≈" ","))
               (member (cadr node) (if before '("(" "[") '(")" "]")))))))

(defconst prettytex--spaced-relations
  '("=" "∈" "∉" "→" "≤" "≥" "≠" "<" ">" "≈" "≡" "⪯" "⪰" "≳" "≲" "≪̸" "≫̸" "≝"
    "∼" "≅" "≃" "⋍" "≍" "∝" "≐" "≜" "⋘" "⋙" "⊋" "⊏" "⊐" "⊑" "⊒" "⊧" "⊢"
    "↔" "⟷" "⟺" "⟹" "⟸" "⇝" "↪" "↩" "↠" "↞" "↕" "⇑" "⇓" "⇕" "↗" "↘" "↖" "↙"
    "∥" "∦" "≶" "≷" "⋚" "⋛" "≻" "≽" "⊸" "⇜" "⇌" "⇋" "⌣" "⌢" "∴" "∵"
    "∋" "∌" "⊂" "⊃" "⊆" "⊇" "⊊" "⊈" "⊉" "⊄" "∣" "∤" "⊥" "≺" "≼" "≪" "≫"
    "≮" "≯" "≢" "≁" "⩽" "⩾" "←" "↦" "⇒" "⇐" "⇔" "⟶" "⟵" "⟼" "↑" "↓" ":")
  "Relations spaced according to `prettytex-relation-space'.")

(defconst prettytex--glyph-classes
  (let ((classes (make-hash-table :test #'equal)))
    (dolist (entry `((rel . ,prettytex--spaced-relations)
                     (op . ,prettytex--large-operators)
                     (bin "+" "-" "−" "±" "∓" "*" "×" "÷" "⋅" "·" "∗" "∘" "⋆"
                          "∩" "∪" "∖" "⊕" "⊗" "⊙" "⊖" "⊘" "⊞" "⊠" "⊔" "⊓"
                          "⊎" "∧" "∨" "⋄" "∙" "◁" "▷" "⊛" "⊚")
                     (bar "|" "‖") (punct "," ";") (inner "…" "⋯")
                     (open "(" "[" "{" "⟨" "⌊" "⌈")
                     (close ")" "]" "}" "⟩" "⌋" "⌉")))
      (dolist (glyph (cdr entry)) (puthash glyph (car entry) classes)))
    classes)
  "Spacing classes for glyphs without an explicit TeX class.")

(defun prettytex--operator-space-p (left right)
  "Check the adjacent atoms of LEFT and RIGHT through expanded macros."
  ;; Keep the groups intact for scripts and rendering.  Only their edges
  ;; determine spacing, as in \rank\matr{G} or \dim\code{C}.
  (while (eq (car left) 'group)
    (setq left (car (last (nth 2 left)))))
  (when (memq (car left) '(operator mathop))
    (while (eq (car right) 'group)
      (setq right (car (nth 2 right))))
    (and (not (string-match-p (rx space string-end) (cadr left)))
         (or (memq (car right) '(variable alphabet))
             (and (memq (car right) '(operator literal symbol))
                  (string-match-p (rx string-start alnum) (cadr right)))))))

(defun prettytex--math-class (node &optional last)
  "Return the spacing class at the first or LAST edge of NODE."
  (pcase (car node)
    ((or 'group 'style 'scale 'alert)
     (let ((items (nth 2 node)))
       (prettytex--math-class
        (if last (cl-find-if-not (lambda (item) (eq (car item) 'script))
                                 items :from-end t)
          (car items))
        last)))
    ((or 'sample 'arrow) 'rel)
    ('fenced (if last 'close 'open))
    ('annotation
     (if (equal (cadr node) "stackrel") 'rel
       (if (and (member (cadr node) '("overset" "underset" "overunderset"))
                (length= (nth 2 node) 1))
           (prettytex--math-class (car (nth 2 node))) 'ord)))
    ('mathop 'op)
    ('operator
     (cond ((string-match-p (if last (rx (or space " ") eos) (rx bos (or space " "))) (cadr node)) 'space)
           ((eq (nth 2 node) 'text) 'ord)
           (t 'op)))
    ((or 'tight 'table-text 'gap) 'space)
    ('variable (or (nth 3 node) 'ord))
    ((or 'symbol 'literal)
     (or (nth 3 node) (gethash (cadr node) prettytex--glyph-classes)
         (if (prettytex--spacing-node-p node) 'space 'ord)))
    (_ 'ord)))

(defun prettytex--math-gap (left right script)
  "Choose one interval between LEFT and RIGHT, keeping scripts compact."
  (cond ((or (null left) (eq left 'open) (memq right '(close punct))) nil)
        ((and (eq left 'rel) (eq right 'rel)) nil)
        ((or (eq left 'rel) (eq right 'rel))
         (unless script (if (string-empty-p prettytex-relation-space) '(gap " ")
                          (list 'gap prettytex-relation-space 'custom))))
        ((or (eq left 'bin) (eq right 'bin)) (unless script '(gap " ")))
        ((or (eq left 'punct) (eq left 'inner) (eq right 'inner))
         (unless script '(gap " ")))
        ((or (and (eq left 'op) (memq right '(ord op)))
             (and (eq right 'op) (memq left '(ord close)))) '(gap " "))))

(defun prettytex--next-atom-class (nodes)
  "Find the next operand or sign, ignoring explicit spacing and scripts."
  (cl-loop for node in nodes
           unless (eq (car node) 'script)
           thereis (let ((class (prettytex--math-class node)))
                     (unless (eq class 'space) class))))

(defun prettytex--space-list (nodes script &optional aligned)
  "Space NODES without changing the cached tree.
SCRIPT suppresses large intervals.  ALIGNED marks the right half
of an alignment pair, where an initial relation has a left operand."
  (let ((left (and aligned 'ord)) explicit result)
    (while nodes
      (let ((node (pop nodes)))
        (cond
         ((eq prettytex-math-spacing 'compact)
          (when (prettytex--operator-space-p (car result) node)
            (push '(gap " ") result)))
         ;; A script belongs to the preceding atom, even for an operator
         ;; with both limits.  Insert the gap only after the last script.
         ((eq (car node) 'script))
         (t
          (let* ((right (prettytex--math-class node))
                 (prefix (memq left '(nil op bin rel open punct)))
                 (end (if (memq (car node) '(group style scale alert operator fenced))
                          (prettytex--math-class node t) right)))
            (when (eq right 'bar)
              (setq right (if prefix 'open 'close) end right))
            (when (and (eq right 'bin)
                       (or prefix (memq (prettytex--next-atom-class nodes)
                                        '(nil rel close punct))))
              (when (eq end 'bin) (setq end 'ord))
              (setq right 'ord))
            (unless (or explicit (eq right 'space))
              (when-let* ((gap (prettytex--math-gap left right script)))
                (push gap result)))
            (setq explicit (eq end 'space))
            (unless explicit (setq left end)))))
        (push node result)))
    (nreverse result)))

(defun prettytex--column-layout (rows measure gap &optional style)
  "Return the block width and rows of (PADDING . TEXT) for rendered ROWS.
MEASURE returns a width in the same units as GAP.  Each pair of columns
meets at an alignment point.  Missing trailing cells take no space."
  (let* ((columns (cl-loop for row in rows maximize (length row)))
         (widths (make-vector columns 0))
         (sizes (cl-loop for row in rows collect
                         (cl-loop for text in row for i from 0
                                  for w = (if (equal text "") 0 (funcall measure text))
                                  do (aset widths i (max w (aref widths i)))
                                  collect w))))
    (cons (+ (cl-reduce #'+ widths) (* gap (if style (1- columns) (/ (1- columns) 2))))
          (cl-loop for row in rows for ws in sizes collect
                   (let ((pad 0) parts)
                     (cl-loop for text in row for w in ws for i from 0
                              for extra = (- (aref widths i) w)
                              for before = (cond ((eq style 'matrix) (/ extra 2))
                                                 ((or style (cl-oddp i)) 0)
                                                 (t extra)) do
                              (when (and (> i 0) (or style (cl-evenp i))) (cl-incf pad gap))
                              (cl-incf pad before)
                              (unless (equal text "")
                                (push (cons pad text) parts)
                                (setq pad 0))
                              (cl-incf pad (- extra before)))
                     (nreverse parts))))))

(defun prettytex--join-rows (rows align graphical)
  "Lay out ROWS in character columns and retain cells for pixel alignment."
  (when (cl-some (lambda (row) (cl-every #'string-blank-p row)) rows)
    (throw 'unsupported nil))
  (if (not align)
      (mapconcat #'car rows "\n")
    (let ((lines (cdr (prettytex--column-layout rows #'string-width 2))))
      (mapconcat
       (lambda (row)
         (let ((line (mapconcat (lambda (part)
                                  (concat (make-string (car part) ?\s) (cdr part)))
                                (pop lines) "")))
           (when graphical
             (put-text-property 0 1 'prettytex-cells row line))
           line))
       rows "\n"))))

(defun prettytex--compact-grid (rows fences draw &optional array)
  "Keep a matrix in a paragraph on one line, separating rows with semicolons."
  (let ((pair (or (cadr fences) "()"))
        (overrides (and array (prettytex--array-overrides array)))
        (vlines (and array (prettytex--array-vlines array)))
        (rules (and array (copy-sequence (prettytex--array-rules array))))
        (index 0))
    (when (and array (equal pair "{")) (throw 'unsupported nil))
    (cl-labels ((vline (col) (and vlines (gethash (cons index col) vlines)))
                (rule (&optional trailing)
                  (let (lines)
                    (while (and rules (= (caar rules) index))
                      (let ((mask (cdr (pop rules))))
                        (unless (cl-every #'identity mask) (throw 'unsupported nil))
                        ;; A solid stroke next to a number resembles a minus.
                        (push (funcall draw (if trailing '((symbol " ┄")) '((symbol "┄ ")))) lines)))
                    (apply #'concat lines))))
      (concat (funcall draw (list (list 'symbol (substring pair 0 1))))
            (mapconcat
             (lambda (row)
               (let* ((local (and overrides (gethash index overrides)))
                      (bars (if local (prettytex--array-row-bars local)
                              (and array (prettytex--array-bars array))))
                      (i 0) parts)
                 (when (and local (cl-some (lambda (size) (> size 1))
                                           (prettytex--array-row-sizes local)))
                   (throw 'unsupported nil))
                 (dolist (cell row)
                   (let ((bar (and bars (aref bars i))))
                     (cond ((memq bar '(1 2))
                            (push (funcall draw (list (list 'symbol (if (= bar 1) " │ " " ║ ")))) parts))
                           ((> i 0)
                            (push (funcall draw (if (or (vline i) (vline (1- i)))
                                                    '((literal " ")) '((literal ", ")))) parts))))
                   (let ((value (funcall draw (or cell '((literal " "))))))
                     (when (or (and cell (string-blank-p value)) (string-match-p "[;\n]" value))
                       (throw 'unsupported nil))
                     (push (if (and (cdr row) (string-search "," value))
                               (concat "(" value ")")
                             value) parts))
                   (cl-incf i))
                 (when (and bars (> (aref bars i) 0))
                   (push (funcall draw (list (list 'symbol (if (= (aref bars i) 1) " │" " ║")))) parts))
                 (prog1 (concat (rule) (apply #'concat (nreverse parts)))
                   (cl-incf index))))
             rows (funcall draw '((literal "; "))))
            (rule t) (funcall draw (list (list 'symbol (substring pair 1))))))))

(defconst prettytex--integrals '("∫" "∬" "∭" "⨌" "∮" "∯" "∰"))

(defun prettytex--stack-limits-p (op level)
  "Whether OP takes vertical limits at nesting LEVEL in a display."
  (and level (prettytex--limit-operator-p op)
       (pcase (nth 4 op)
         ("nolimits" nil)
         ("limits" t)
         ("displaylimits" (zerop level))
         (_ (and (zerop level)
                 (pcase (car op)
                   ('mathop t)
                   ('operator (member (cadr op) prettytex--limit-names))
                   ('symbol (not (member (cadr op) prettytex--integrals)))))))))

(defun prettytex--stack-ratio-p (node)
  (or (eq (car node) 'binomial)
      (and (eq (car node) 'fraction) (eq prettytex-fraction-style 'compact)
           (not (equal (cadr node) "sfrac")))))

(defvar prettytex--layout-budget nil)

(defun prettytex--tall-root-p (nodes level)
  "Keep a simple radical on one line unless its bar would hide another."
  (or (assq 'root nodes)
      (cl-some (lambda (item) (and (eq (car item) 'accent)
                                   (member (cadr item) '("bar" "overline")))) nodes)
      (prettytex--needs-stack-p nodes level)))

(defvar prettytex--measure-display nil
  "Non-nil while laying out a graphical display formula or its wrapped terms.")

(defun prettytex--display-operator-p (node level)
  "Whether NODE is a large operator at display LEVEL."
  (and prettytex--measure-display (eq level 0) (eq (car node) 'symbol)
       (member (cadr node) prettytex--large-operators)))

(defun prettytex--needs-stack-p (nodes level)
  "Keep single-line expressions on the ordinary fast rendering path."
  (cl-loop for (node next) on nodes
           do (when (< (cl-decf prettytex--layout-budget) 0) (throw 'unsupported nil))
           thereis
           (or (prettytex--stack-ratio-p node)
               (prettytex--display-operator-p node level)
               (and (eq (car next) 'script) (prettytex--stack-limits-p node level))
               (pcase (car node)
                 ((or 'grid 'annotation 'fenced 'arrow 'substack) t)
                 ('root (prettytex--tall-root-p (nth 2 node) level))
                 ('rows (cl-loop for row in (nth 2 node) thereis
                                 (cl-loop for cell in row thereis
                                          (prettytex--needs-stack-p cell level))))
                 ((or 'group 'scale) (prettytex--needs-stack-p (nth 2 node) level))
                 ('style (and (member (cadr node) '("displaystyle" "textstyle"))
                              (prettytex--needs-stack-p
                               (nth 2 node) (if (equal (cadr node) "displaystyle") 0 1))))))))

(defconst prettytex--display-fences
  (append (cl-loop for (_ pair left right) in prettytex--grid-fences
                   when right collect (list pair left right))
          '(("⌊⌋" "⎢⎢⎣" "⎥⎥⎦") ("⌈⌉" "⎡⎢⎢" "⎤⎥⎥")
            ("⟨⟩" "╱⟨╲" "╲⟩╱")))
  "Pairs and their extensible left and right glyphs.")

(defun prettytex--fence-role (node)
  "Classify literal delimiters without treating a relation as a fence."
  (when (memq (car node) '(literal symbol))
    (let ((glyph (cadr node)))
      (cond ((member glyph '("" "|" "‖")) (nth 3 node))
            ((assoc glyph prettytex--brackets) 'open)
            ((rassoc glyph prettytex--brackets) 'close)))))

(defun prettytex--fence-pair (left right)
  "Look up complete and one-sided delimiters, with dots marking hidden sides."
  (cond ((string-empty-p left)
         (when-let* ((pair (rassoc right prettytex--brackets))
                     (spec (assoc (concat (car pair) right) prettytex--display-fences)))
           (list (concat "." right) "" (nth 2 spec))))
        ((string-empty-p right)
         (when-let* ((mate (cdr (assoc left prettytex--brackets)))
                     (spec (assoc (concat left mate) prettytex--display-fences)))
           (list (concat left ".") (nth 1 spec) "")))
        (t (assoc (concat left right) prettytex--display-fences))))

(defun prettytex--group-fences (nodes level)
  "Group matched fences around tall content, leaving the cached NODES intact."
  (let (stack result)
    (dolist (node nodes)
      (pcase (prettytex--fence-role node)
        ('open
         (when (>= (length stack) 24) (throw 'unsupported nil))
         (push (cons node result) stack) (setq result nil))
        ((and 'close (guard stack))
         (let* ((outer (pop stack)) (open (car outer))
                (pair (prettytex--fence-pair (cadr open) (cadr node))))
           (if (and pair (not (and (length= result 1) (eq (caar result) 'grid)
                                    (not (string-search "." (car pair)))
                                    (member (cadar result) '("matrix" "array"))))
                    (if (eq level 'inline)
                        (and (member (car pair) '("()" "[]" "||" "‖‖"))
                             (or (assq 'fraction result) (assq 'fenced result)))
                      (prettytex--needs-stack-p (reverse result) level)))
               (setq result (cons (list 'fenced pair (nreverse result)) (cdr outer)))
             (setq result (cons node (nconc result (cons open (cdr outer))))))))
        (_ (push node result))))
    (dolist (outer stack) (setq result (nconc result outer)))
    (nreverse result)))

(defun prettytex--break-terms (nodes)
  "Find safe breaks in spaced NODES.  Keep the sign with the next term.
An unmatched delimiter makes the whole sequence unsuitable for reflow."
  (catch 'unbalanced
    (let (stack left chunk terms priority)
      (while nodes
        (let* ((node (pop nodes))
               (class (prettytex--math-class node))
               (glyph (cadr node))
               (role (prettytex--fence-role node))
               (bar (and (eq class 'bar) (not role))))
          (cond
           ((or (eq role 'close) (and bar (equal (car stack) glyph)))
            (unless (equal (pop stack) glyph) (throw 'unbalanced nil)))
           ((or (eq role 'open) bar)
            (push (cdr (assoc glyph prettytex--brackets)) stack))
           ;; A condition after ",\quad" reads better as a whole than
           ;; with its variable stranded on the preceding line.
           ((and (not stack) nodes (memq left '(ord close punct inner))
                 (eq class 'space) (member glyph '(" " "  "))
                 (memq (prettytex--math-class (car nodes)) '(ord open op)))
            (push (cons priority (nreverse chunk)) terms)
            (setq chunk nil priority 4 node (list 'gap glyph 'custom)))
           ((and (not stack) nodes (memq class '(rel bin))
                 (memq (car node) '(symbol literal))
                 (not (memq left '(nil op bin rel punct open)))
                 (not (eq (caar chunk) 'tight))
                 (not (memq (prettytex--next-atom-class nodes) '(nil close rel punct))))
            ;; Move automatic glue with the sign, so it can be dropped
            ;; at the start of a continuation without changing unary signs.
            (let ((glue (when (eq (caar chunk) 'gap) (pop chunk))))
              (push (cons priority (nreverse chunk)) terms)
              (setq chunk (when glue (list glue))
                    priority (cond ((eq class 'rel) 3)
                                   ((member glyph '("+" "-" "−" "±" "∓")) 2)
                                   (t 1))))))
          (unless (or (eq class 'space) (eq (car node) 'script))
            (setq left (if (eq (car node) 'fenced) 'close class)))
          (push node chunk)
          ;; A top-level list can continue after punctuation.  The
          ;; following automatic gap belongs to the new term.  Leave
          ;; decimal commas, explicit spaces and tight joins alone.
          (when (and (not stack) (eq class 'punct) (member glyph '("," ";"))
                     (cdr chunk) nodes
                     (let ((next (if (eq (caar nodes) 'gap) (cadr nodes) (car nodes))))
                       (and next (memq (prettytex--math-class next) '(ord open op))
                            (not (and (equal glyph ",") (eq (car next) 'literal)
                                      (string-match-p (rx bos digit) (cadr next)))))))
            (push (cons priority (nreverse chunk)) terms)
            (setq chunk nil priority 4))))
      (when (and terms (not stack))
        (nreverse (cons (cons priority (nreverse chunk)) terms))))))

(defsubst prettytex--script-size (depth)
  "Return the relative font size at DEPTH, including the configured floor."
  (max prettytex-script-minimum (expt prettytex-script-scale depth)))

(defvar prettytex--separate-cases nil
  "When editing one branch, lay out the branches as distinct display lines.")

(defun prettytex--measured-matrix (rows style fences)
  "Try a short, unruled display matrix with a common mathematical axis."
  (when (and (not (and prettytex--separate-cases (eq style 'cases)))
             (<= 2 (length rows) 4) (<= 1 (length (car rows)) 6))
    (when (eq prettytex--metric-candidate 'check)
      (setq prettytex--metric-candidate 'found))
    (prettytex-inline--matrix
     (mapcar (lambda (row)
               (cl-loop for cell in row for i from 0
                        collect (prettytex--space-list cell nil (and (null style) (cl-oddp i)))))
             rows)
     style (cdr fences) prettytex-scale)))

(defun prettytex--grid-model (nodes draw inline &optional display wide)
  "Render leaves of NODES once with DRAW, retaining the table structure."
  (cl-labels
      ((label-lines (arg)
         (when arg
           (mapcar (lambda (line) (funcall draw line nil t))
                   (if (and (length= arg 1) (eq (caar arg) 'substack))
                       (nth 2 (car arg)) (list arg)))))
       (operand (nodes level base)
         ;; A nested box counts as one visible atom.  Check the surrounding
         ;; delimiters and reject blank operands just as in linear fractions.
         (let ((model (sequence-model nodes nil level base)))
           (prettytex--check-operand
            (mapconcat (lambda (item) (if (stringp item) item "x")) model ""))
           model))
       (measured-ratio (node)
         (when (and (eq prettytex-fraction-style 'compact)
                    (or (eq (car node) 'fraction)
                        (and (eq (car node) 'root) (eq (caar (nth 2 node)) 'fraction))))
           (when (eq prettytex--metric-candidate 'check)
             (setq prettytex--metric-candidate 'found))
           (prettytex-inline--display-ratio node prettytex-scale)))
       (measured-fence (node)
         (let ((inside (nth 2 node)))
           (when (and (eq (car node) 'fenced)
                      (cl-every (lambda (item) (memq (car item) '(literal variable root fraction))) inside)
                      (or (assq 'root inside) (assq 'fraction inside)))
             (let ((parts (sequence-model inside nil 0)))
               (when (cl-every #'stringp parts)
                 (prettytex-inline--enclose (cadr node) (apply #'concat parts) prettytex-scale))))))
       (sequence-model (seq &optional aligned level base-scale spaced)
         (let ((seq (if spaced seq
                      (prettytex--space-list (if level (prettytex--group-fences seq level) seq)
                                             nil aligned))) run parts measured)
           (while seq
             (cond
              ((and prettytex--measure-display (eq level 0)
                    (memq (caar seq) '(root fraction fenced))
                    ;; Keep compound scripts on the original grid.
                    (or (not (eq (caadr seq) 'script))
                        (and (eq (caar seq) 'fenced) (eq (cadadr seq) ?^)
                             (not (eq (car-safe (nth 2 seq)) 'script))
                             (cl-every (lambda (item) (memq (car item) '(literal variable symbol)))
                                       (nth 2 (cadr seq)))))
                    (setq measured (or (measured-ratio (car seq)) (measured-fence (car seq)))))
               (when run (push (funcall draw (nreverse run) t nil t) parts) (setq run nil))
               (pop seq)
               (push measured parts)
               (when (eq (caar seq) 'script)
                 (push (prettytex-inline--raise-power
                        (funcall draw (list (pop seq))) (car (prettytex-inline--bounds measured)))
                       parts)))
              ((and (prettytex--display-operator-p (car seq) level)
                    (setq measured (prettytex--display-operator (car seq) (cdr seq) draw)))
               (when run (push (funcall draw (nreverse run) t nil t) parts) (setq run nil))
               (push measured parts)
               (pop seq)
               (while (eq (caar seq) 'script) (pop seq)))
              ((and level (or (eq (caar seq) 'fenced)
                              (and (eq (caar seq) 'root)
                                   (prettytex--tall-root-p (nth 2 (car seq)) level))))
               (when run (push (funcall draw (nreverse run) t nil t) parts) (setq run nil))
               ;; Fences and radical bars still need the original row count.
               (let* ((node (pop seq))
                      (prettytex--measure-display nil)
                      (inner (sequence-model (nth 2 node) nil level base-scale)))
                 (if (eq (car node) 'fenced)
                     (push (list 'fenced inner
                                 (mapcar (lambda (s) (funcall draw (list (list 'symbol s))))
                                         (cadr node))) parts)
                   (let ((degree (and (nth 3 node) (funcall draw (nth 3 node) nil t))))
                     (when degree (prettytex--require-visible degree))
                     (push (list 'radical inner degree prettytex-scale) parts))))
               (while (eq (caar seq) 'script)
                 (let ((script (pop seq)))
                   (push (list 'index (cadr script) (funcall draw (list script))) parts))))
              ((and level (eq (caar seq) 'symbol) (eq (nth 4 (car seq)) 'middle))
               (when run (push (funcall draw (nreverse run) t nil t) parts) (setq run nil))
               (let ((bar (if (equal (cadr (pop seq)) "‖") "║" "│")))
                 (push (list 'middle (funcall draw (list (list 'symbol bar)))) parts)))
              ((and level (prettytex--stack-ratio-p (car seq)))
               (when run (push (funcall draw (nreverse run) t nil t) parts) (setq run nil))
               (let* ((node (pop seq))
                      (binom (eq (car node) 'binomial))
                      (small (member (cadr node) '("tbinom" "tfrac")))
                      (depth (cond (small (1+ level))
                                   ((member (cadr node) '("dbinom" "dfrac" "cfrac")) 0)
                                   (t level)))
                      (factor prettytex-scale)
                      (base (or base-scale factor))
                      (fences (when binom
                                (mapcar (lambda (s) (funcall draw (list (list 'symbol s))))
                                        (cddr (assoc "pmatrix" prettytex--grid-fences)))))
                      (prettytex-scale (* base (prettytex--script-size depth))))
                 (push (list 'ratio (operand (nth 2 node) (1+ depth) base)
                             (operand (nth 3 node) (1+ depth) base)
                             fences (nth 4 node) factor) parts))
               (while (eq (caar seq) 'script)
                 (let ((script (pop seq)))
                   (push (list 'index (cadr script) (funcall draw (list script))) parts))))
              ((and level (or (eq (caar seq) 'group)
                              (and (eq (caar seq) 'style)
                                   (member (cadar seq) '("displaystyle" "textstyle"))))
                    (prettytex--needs-stack-p (nth 2 (car seq)) 0))
               (when run (push (funcall draw (nreverse run) t nil t) parts) (setq run nil))
               (let* ((node (pop seq))
                      (inner (pcase (cadr node) ("displaystyle" 0) ("textstyle" 1) (_ level))))
                 (push (list 'scaled 1.0 (sequence-model (nth 2 node) nil inner base-scale)) parts)))
              ((and (not inline) (eq (caar seq) 'annotation))
               (when run (push (funcall draw (nreverse run) t nil t) parts) (setq run nil))
               (pcase-let ((`(annotation ,name ,base ,above ,below) (pop seq)))
                 (push (or (and wide (not above) (not below) (funcall wide name base))
                           (list 'annotation name (sequence-model base nil level base-scale)
                                 (label-lines above) (label-lines below)
                                 prettytex-scale)) parts)))
              ((and (not inline) (eq (caar seq) 'script)
                    (or (prettytex--stack-limits-p (car run) level)
                        (and (not (eq (caar run) 'script))
                             (not (equal (nth 4 (car run)) "nolimits"))
                             (cl-some (lambda (node)
                                        (and (eq (car node) 'script) (length= (nth 2 node) 1)
                                             (eq (caar (nth 2 node)) 'substack)))
                                      (list (car seq) (cadr seq))))))
               (let* ((atom (when (prettytex--limit-operator-p (car run)) (pop run)))
                      (op (when atom (funcall draw (list atom))))
                      above below)
                 (when run (push (funcall draw (nreverse run) t nil t) parts) (setq run nil))
                 (while (eq (caar seq) 'script)
                   (let* ((node (pop seq)) (labels (label-lines (nth 2 node))))
                     (if (eq (cadr node) ?^) (setq above labels) (setq below labels))))
                 (push (list 'substack op above below) parts)
                 (when (and (eq prettytex-math-spacing 'compact)
                            (prettytex--operator-space-p atom (car seq)))
                   (push (funcall draw '((gap " "))) parts))))
              ((and (not inline) (eq (caar seq) 'arrow))
               (when run (push (funcall draw (nreverse run) t nil t) parts) (setq run nil))
               (pcase-let ((`(arrow ,head ,above ,below) (pop seq)))
                 (push (list 'arrow head
                             (and above (funcall draw above nil t))
                             (and below (funcall draw below nil t))
                             prettytex-scale
                             (and (eq prettytex-math-spacing 'compact) prettytex-relation-space))
                       parts)))
              ((eq (caar seq) 'scale)
               (when run (push (funcall draw (nreverse run) t nil t) parts) (setq run nil))
               (let* ((node (pop seq))
                      (factor (cadr node))
                      (prettytex-scale (* factor prettytex-scale)))
                 (push (list 'scaled factor (sequence-model (nth 2 node) nil level)) parts)))
              ((not (memq (caar seq) '(grid rows))) (push (pop seq) run))
              (t
               (let* ((node (pop seq))
                      (grid (eq (car node) 'grid))
                      (small (and grid (string-suffix-p "smallmatrix" (cadr node))))
                      (name (if small (string-replace "smallmatrix" "matrix" (cadr node))
                              (cadr node)))
                      (explicit (and (member name '("matrix" "array"))
                                     (eq (caar run) 'symbol) (eq (caar seq) 'symbol)
                                     (assoc (concat (cadar run) (cadar seq))
                                            '(("()" . "pmatrix") ("[]" . "bmatrix")
                                              ("{}" . "Bmatrix") ("||" . "vmatrix")
                                              ("‖‖" . "Vmatrix") ("{." . "cases")))))
                      (system (equal name "system"))
                      (fences (assoc (or (cdr explicit) (and system "cases") name) prettytex--grid-fences))
                      (style (cond (system nil)
                                   ((eq (car node) 'rows) (if name nil 'gather))
                                   ((prettytex--array-p (nth 3 node)) (nth 3 node))
                                   ((equal name "cases") 'cases)
                                   (t 'matrix))))
                 (when explicit (pop run) (pop seq))
                 (when (and (prettytex--array-p style) (prettytex--array-sides style))
                   ;; Never modify the parsed tree retained for other styles.
                   (when (and inline
                              (or (prettytex--array-braces style)
                                  (> (hash-table-count (prettytex--array-sides style)) 0)))
                     (throw 'unsupported nil))
                   (setq style (copy-prettytex--array style))
                   (setf (prettytex--array-braces style)
                         (mapcar (pcase-lambda (`(,r ,col ,size ,kind ,label))
                                   (list r col size kind (funcall draw label nil t)))
                                 (prettytex--array-braces style))))
                 ;; A fraction next to a matrix needs the same grouping as
                 ;; a fraction next to an ordinary factor.
                 (when run (push (funcall draw (nreverse run) t nil t) parts) (setq run nil))
                 (cond
                  ((or small (and (eq style 'matrix) inline)
                       (and inline (prettytex--array-p style)))
                   (push (prettytex--compact-grid (nth 2 node) fences draw (nth 3 node)) parts))
                  ((and prettytex--measure-display (eq level 0) grid fences
                        (not (prettytex--array-p style)) (not (eq (caar seq) 'script))
                        (setq measured (prettytex--measured-matrix (nth 2 node) style fences)))
                   (push measured parts))
                  (t
                   (push (list style
                               (mapcar (lambda (row)
                                         (cl-loop for cell in row for i from 0
                                                  collect (sequence-model cell (and (null style) (cl-oddp i))
                                                                          (unless grid level))))
                                       (nth 2 node))
                               (mapcar (lambda (s) (funcall draw (list (list 'symbol s))))
                                       (cdr fences)))
                         parts)
                   (while (and (eq (caar seq) 'script)
                               (not (eq (caar (nth 2 (car seq))) 'substack)))
                     (let ((script (pop seq)))
                       (push (list 'index (cadr script) (funcall draw (list script))) parts)))))))))
           (when run (push (funcall draw (nreverse run) (consp parts) nil t) parts))
           (nreverse parts))))
    (if (eq display 'wrap)
        (let* ((level (and prettytex-display-stacks 0))
               (groups (if level (prettytex--group-fences nodes level) nodes))
               (terms (prettytex--break-terms (prettytex--space-list groups nil))))
          (mapcar (lambda (term)
                    (let* ((seq (cdr term))
                           (gap (when (eq (caar seq) 'gap) (funcall draw (list (pop seq))))))
                      (list (car term) gap (sequence-model seq nil level nil t))))
                  terms))
      (sequence-model nodes nil (and display 0)))))

(defun prettytex--box-row (parts)
  "Combine (PADDING . BOX) pairs at a common vertical midpoint.
A box holds a width and lines of (X . TEXT) runs in absolute coordinates."
  (let* ((height (cl-loop for (_ . box) in parts maximize (length (cdr box))))
         (lines (make-vector (or height 1) nil))
         (x 0))
    (pcase-dolist (`(,pad ,width . ,rows) parts)
      (cl-incf x pad)
      (cl-loop with start = (- (/ (1- height) 2) (/ (1- (length rows)) 2))
               for row in rows for i from start do
               (dolist (run row)
                 (push (cons (+ x (car run)) (cdr run)) (aref lines i))))
      (cl-incf x width))
    (cons x (mapcar #'nreverse lines))))

(defun prettytex--fence-box (pieces height measure)
  "Stack delimiter PIECES to the HEIGHT of a matrix."
  (let ((rows (cl-loop for i below height
                       for index = (cond ((length= pieces 1) 0)
                                         ((zerop i) 0) ((= i (1- height)) 2)
                                         ((and (length= pieces 4) (= i (/ height 2))) 3)
                                         (t 1))
                       collect (list (cons 0 (substring pieces index (1+ index)))))))
    (cons (cl-loop for row in rows maximize (funcall measure (cdar row))) rows)))

(defun prettytex--side-box (pieces height measure)
  "Make a vertical or sloping delimiter with HEIGHT rows."
  (if (not (member pieces '("╱⟨╲" "╲⟩╱")))
      (prettytex--fence-box pieces height measure)
    (let* ((middle (/ (1- height) 2))
           (edge (- height middle 1))
           (unit (cl-loop for i below 3 maximize
                          (funcall measure (substring pieces i (1+ i))))))
      (cons (* (1+ edge) unit)
            (cl-loop for i below height
                     for distance = (abs (- middle i))
                     for x = (if (= (aref pieces 1) ?⟨) distance (- edge distance))
                     for index = (cond ((< i middle) 0) ((= i middle) 1) (t 2))
                     collect (list (cons (* x unit) (substring pieces index (1+ index)))))))))

(defun prettytex--surround-box (box fences measure)
  "Stretch FENCES only across occupied rows, keeping the axis of BOX."
  (let* ((rows (cdr box))
         (top (or (cl-position-if #'identity rows) (throw 'unsupported nil)))
         (end (1+ (cl-position-if #'identity rows :from-end t)))
         (height (- end top)))
    (cl-flet ((side (index)
                (if (string-empty-p (nth index fences)) '(0 nil)
                  (let ((part (if (= height 1)
                                  (substring (car fences) (1- index) index)
                                (nth index fences))))
                    (pcase-let ((`(,width . ,lines) (prettytex--side-box part height measure)))
                      (cons width (append (make-list top nil) lines
                                          (make-list (- (length rows) end) nil))))))))
      (prettytex--box-row (list (cons 0 (side 1)) (cons 0 box) (cons 0 (side 2)))))))

(defun prettytex--radical-box (box degree scale measure)
  "Cover BOX with a radical, reserving room on the left for DEGREE."
  (let* ((face (list (list :height (float scale)) 'fixed-pitch 'prettytex-symbol-face))
         (stroke (propertize "─" 'face face))
         (unit (max 1 (funcall measure stroke)))
         (bar (propertize (concat "┌" (make-string (max 1 (ceiling (car box) unit)) ?─))
                          'face face))
         (stem (propertize "│" 'face face))
         (foot (propertize (if (or noninteractive (char-displayable-p ?⎷)) "⎷" "√") 'face face))
         (left (if degree (funcall measure degree) 0))
         (offset (+ left (max (funcall measure foot) (funcall measure stem))))
         (rows (cdr box))
         (top (or (cl-position-if #'identity rows) (throw 'unsupported nil)))
         (bottom (cl-position-if #'identity rows :from-end t))
         (axis (/ (1- (length rows)) 2))
         (radius (max (1+ (- axis top)) (- bottom axis))))
    (cons (+ left (funcall measure bar))
          (append (make-list (- radius (1+ (- axis top))) nil)
                  (list (append (when degree (list (cons 0 degree))) (list (cons left bar))))
                  (cl-loop for row in (cl-subseq rows top (1+ bottom)) for i from top
                           collect (cons (cons left (if (= i bottom) foot stem))
                                         (mapcar (lambda (run)
                                                   (cons (+ offset (car run)) (cdr run))) row)))
                  (make-list (- radius (- bottom axis)) nil)))))

(defun prettytex--array-junction (bar mask col edge)
  "Pick a junction for BAR at boundary COL of the horizontal rule MASK."
  (let* ((left (and mask (> col 0) (aref mask (1- col))))
         (right (and mask (< col (length mask)) (aref mask col)))
         (glyphs (if (= bar 2)
                     (pcase edge ('top "║╓╖╥") ('bottom "║╙╜╨") (_ "║╟╢╫"))
                   (pcase edge ('top "│┌┐┬") ('bottom "│└┘┴") (_ "│├┤┼")))))
    (aref glyphs (+ (if left 2 0) (if right 1 0)))))

(defun prettytex--array-box (spec boxes measure unit scale)
  "Lay out array BOXES using SPEC in the same units as MEASURE.
Measure single cells first, then widen spans that need more room."
  (let* ((columns (prettytex--array-columns spec))
         (n (length columns))
         (row-count (length boxes))
         (bars (prettytex--array-bars spec))
         (vlines (prettytex--array-vlines spec))
         (overrides (prettytex--array-overrides spec))
         (cells (prettytex--array-cell-starts spec))
         (rules (prettytex--array-rules spec))
         (spacing (prettytex--array-spacing spec))
         (sides (prettytex--array-sides spec))
         (braces (prettytex--array-braces spec))
         (stretch (* 12.0 (1- (or (prettytex--array-stretch spec) 1))))
         (marks (make-hash-table))
         (widths (make-vector n (round (* (or (prettytex--array-min-width spec) 1) unit))))
         (slots (copy-sequence bars))
         (pad (max 1 (/ unit 2)))
         (face (list (list :height (float scale)) 'prettytex-array-rule-face))
         (side-face (list (list :height (float (* 1.12 scale))) 'prettytex-symbol-face))
         (stroke (propertize "─" 'face face))
         (quantum (if rules (max 1 (funcall measure stroke)) 1))
         (lines nil) spans)
    (cl-labels
        ((override (r) (and overrides (gethash r overrides)))
         (edges (r)
           (when (<= 0 r (1- row-count))
             (if-let* ((row (override r))) (prettytex--array-row-bars row) bars)))
         (padding (i)
           (if (or (< 0 i n) (> (aref slots i) 0)) pad 0))
         (mark (c)
           (or (gethash c marks)
               (puthash c (propertize (string c) 'face face) marks)))
         (vline (r i)
           (and vlines (gethash (cons r i) vlines)))
         (rule-offset (i w)
           ;; Snap to the same fixed-pitch stroke as the crossing rule.
           (let* ((left (padding i))
                  (extra (- w left (padding (1+ i)) (funcall measure (mark ?│))))
                  (pos (+ left (pcase (aref columns i)
                                 (?l 0) (?r extra) (?c (/ extra 2))))))
             (if rules (* quantum (min (1- (/ w quantum)) (round pos quantum))) pos)))
         (span-width (i size)
           (cl-loop for k from i below (+ i size)
                    sum (+ (aref widths k) (if (= k i) 0 (aref slots k)))))
         (emit-braces (r)
           (pcase-dolist (`(,at ,i ,size ,kind ,label) braces)
             (when (= at r)
               (let* ((x (+ (span-width 0 i) (aref slots 0) (if (> i 0) (aref slots i) 0)))
                      (w (span-width i size))
                      (over (eq kind 'over))
                      (line (prettytex--brace-line w over scale measure)))
                 (dolist (s (if over (list label line) (list line label)))
                   (push (list (cons (+ x (max 0 (/ (- w (funcall measure s)) 2))) s)) lines))))))
         (emit (r row mask space)
           (let* ((above (and mask (edges (1- r))))
                  (below (edges r))
                  (local (and row (override r)))
                  (align (if local (prettytex--array-row-columns local) columns))
                  (height (if mask 1 (cl-loop for box in row maximize (length (cdr box)))))
                  (output (make-vector height nil))
                  (i 0) (x 0))
             (while (<= i n)
               (let* ((up (if above (aref above i) 0))
                      (down (if below (aref below i) 0))
                      (bar (max up down))
                      (side (and sides (not mask) (gethash (cons r i) sides))))
                 (cond
                  (side
                   (unless (= height 1) (throw 'unsupported nil))
                   (push (cons x (propertize side 'face side-face)) (aref output 0)))
                  ((> bar 0)
                   (let* ((edge (cond ((zerop up) 'top) ((zerop down) 'bottom)))
                          (s (mark (prettytex--array-junction bar mask i edge))))
                     (dotimes (j height) (push (cons x s) (aref output j)))))
                  ((and mask (> (aref slots i) 0)
                        (or (and (> i 0) (aref mask (1- i))) (and (< i n) (aref mask i))))
                   (push (cons x stroke) (aref output 0))))
                 (cl-incf x (aref slots i)))
               (if (= i n) (cl-incf i)
                 (let* ((size (if local (aref (prettytex--array-row-sizes local) i) 1))
                        (w (span-width i size)))
                   (if mask
                       (when (aref mask i)
                         (let ((s (make-string (/ w quantum) ?─))
                               (up (vline (1- r) i)) (down (vline r i)))
                           (when (or up down)
                             (aset s (/ (rule-offset i w) quantum)
                                   (cond ((and up down) ?┼) (up ?┴) (t ?┬))))
                           (push (cons x (propertize s 'face face)) (aref output 0))))
                     (let* ((rule (vline r i))
                            (box (if rule
                                     (cons (funcall measure (mark ?│))
                                           (make-list height (list (cons 0 (mark ?│)))))
                                   (car row)))
                            (cell (and cells (gethash (cons r i) cells)))
                            (left (padding i))
                            (extra (- w left (padding (+ i size)) (car box)))
                            (start (+ x (if rule (rule-offset i w)
                                          (+ left (pcase (aref align i)
                                                    (?l 0) (?r extra) (?c (/ extra 2)))))))
                            (top (if (and cells (text-property-not-all 0 n 'prettytex-width nil columns))
                                     0
                                   (- (/ (1- height) 2) (/ (1- (length (cdr box))) 2)))))
                       (cl-loop for line in (cdr box) for j from top do
                                (dolist (run line)
                                  (let ((text (cdr run)))
                                    (when cell
                                      (setq text (propertize text 'prettytex-cell cell
                                                             'keymap prettytex--table-map
                                                             'mouse-face 'highlight
                                                             'help-echo "Edit this cell"))
                                      ;; Keep the face of the hidden \begin command
                                      ;; from changing the measured cell width.
                                      (add-face-text-property 0 (length text) 'default t text))
                                    (push (cons (+ start (car run)) text) (aref output j)))))
                       (setq row (nthcdr size row))))
                   (cl-incf x w)
                   (cl-incf i size))))
             (dotimes (j height) (push (nreverse (aref output j)) lines))
             (when (and space (car lines))
               (let ((run (caar lines)))
                 (setcdr run (propertize (cdr run) 'prettytex-row-space space)))))))
      (cl-loop for row in boxes for r from 0 for local = (override r) do
               (cl-loop for box in row for i from 0
                        for size = (if local (aref (prettytex--array-row-sizes local) i) 1)
                        for width = (if (vline r i) (funcall measure (mark ?│)) (car box))
                        do (if (= size 1)
                               (aset widths i (max (aref widths i) width))
                             (push (list i size width) spans)))
               (when local
                 (dotimes (i (1+ n))
                   (aset slots i (max (aref slots i) (aref (edges r) i))))))
      ;; Reserve the same boundary positions on all rows, even when a
      ;; multicolumn replaces one of the vertical rules.
      (dotimes (i (1+ n))
        (let ((bar (aref slots i)))
          (when (> bar 0)
            (aset slots i (funcall measure (mark (if (= bar 2) ?║ ?│)))))))
      (when sides
        (maphash (lambda (key side)
                   (let ((i (cdr key)))
                     (aset slots i (max (aref slots i)
                                        (funcall measure (propertize side 'face side-face))))))
                 sides))
      (pcase-dolist (`(,_ ,i ,size ,_ ,label) braces)
        (push (list i size (max (* 3 unit) (funcall measure label))) spans))
      (when (and cells (or (prettytex--array-row-spans spec)
                           (text-property-not-all 0 n 'prettytex-width nil columns)
                           (text-property-not-all 0 n 'prettytex-decimal nil columns)))
        (prettytex--table-columns
         spec boxes widths unit measure
         (+ (cl-reduce #'+ slots)
            (cl-loop for i below n sum (+ (padding i) (padding (1+ i))
                                         (if rules (1- quantum) 0))))))
      (dotimes (i n)
        (let ((w (+ (aref widths i) (padding i) (padding (1+ i)))))
          (aset widths i (* (ceiling w quantum) quantum))))
      (pcase-dolist (`(,i ,size ,w) (nreverse spans))
        (let ((extra (- (+ w (padding i) (padding (+ i size))) (span-width i size))))
          (when (> extra 0)
            (let ((steps (ceiling extra quantum)))
              (dotimes (k size)
                (cl-incf (aref widths (+ i k))
                         (* quantum (+ (/ steps size) (if (< k (% steps size)) 1 0)))))))))
      (let ((rest boxes))
        (cl-loop for i from 0 to row-count do
                 (when braces (emit-braces i))
                 (while (and rules (= (caar rules) i))
                   (emit i nil (cdr (pop rules)) nil))
                 (when rest
                 (let ((pt (+ stretch (if (and spacing (= (caar spacing) (1+ i)))
                                          (cdr (pop spacing)) 0))))
                   (emit i (pop rest) nil (when (> pt 0) pt))))))
      (cons (+ (cl-reduce #'+ widths) (cl-reduce #'+ slots)) (nreverse lines)))))

(defun prettytex--arrow-box (part measure)
  "Center each label of PART over the same shaft, using MEASURE for widths."
  (pcase-let* ((`(arrow ,head ,above ,below ,scale ,gap) part)
               (face (list (list :height (float scale)) 'fixed-pitch 'prettytex-symbol-face))
               (stroke (propertize "─" 'face face))
               (unit (max 1 (funcall measure stroke)))
               (width (max (if above (funcall measure above) 0)
                           (if below (funcall measure below) 0)))
               (shaft (make-string (max 2 (1+ (ceiling width unit))) ?─))
               ;; Nil means the surrounding runs already supply the gaps.
               (margin (if (equal gap "") " " gap))
               (arrow (propertize (if (equal head "→") (concat margin shaft head margin)
                                    (concat margin head shaft margin)) 'face face))
               (total (funcall measure arrow)))
    ;; Reserve both rows so adjacent atoms always meet the shaft.
    (cons total
          (mapcar (lambda (text)
                    (when text (list (cons (/ (- total (funcall measure text)) 2) text))))
                  (list above arrow below)))))

(defun prettytex--brace-line (width above scale measure &optional name)
  "Draw a horizontal brace or bracket for NAME spanning WIDTH in the current font."
  (let* ((face (list (list :height (float scale)) 'fixed-pitch 'prettytex-symbol-face))
         (unit (max 1 (funcall measure (propertize "─" 'face face))))
         (square (and name (string-suffix-p "bracket" name)))
         ;; A brace needs an odd number of cells for its central tip.
         ;; A NiceMatrix span has fixed boundaries and must round down.
         (span (max 3 (cond ((null name) (/ width unit))
                            (square (round width unit))
                            (t (1+ (* 2 (/ width (* 2 unit))))))))
         (arm (make-string (if square (- span 2) (/ (- span 3) 2)) ?─)))
    (propertize (cond (square (if above (concat "┌" arm "┐") (concat "└" arm "┘")))
                      (above (concat "╭" arm "┴" arm "╮"))
                      (t (concat "╰" arm "┬" arm "╯")))
                'face face)))

(defun prettytex--decorate-box (box above below measure)
  "Center ABOVE and BELOW against BOX without moving its mathematical axis."
  (let* ((width (cl-loop with w = (car box) for s in (append above below)
                         do (setq w (max w (funcall measure s))) finally return w))
         (pad (/ (- width (car box)) 2))
         (middle (cdr (prettytex--box-row (list (cons pad box)))))
         ;; A nested annotation already reserved space on the opposite side.
         ;; Fill those rows first, then extend symmetrically at both ends.
         (top (or (cl-position-if #'identity middle) (throw 'unsupported nil)))
         (end (1+ (cl-position-if #'identity middle :from-end t)))
         (upper (- (length above) top))
         (lower (- (length below) (- (length middle) end)))
         (extra (max 0 upper lower))
         (center (lambda (s) (list (cons (/ (- width (funcall measure s)) 2) s)))))
    (cons width (append (make-list (- extra upper) nil) (mapcar center above)
                        (cl-subseq middle top end)
                        (mapcar center below) (make-list (- extra lower) nil)))))

(defun prettytex--accent-label (name)
  (pcase name
    ((or "hat" "widehat") "ˆ")
    ((or "tilde" "widetilde") "˜")
    ("dot" "˙")
    ("ddot" "¨") ("dddot" "⋯") ("check" "ˇ") ("breve" "˘")
    ("acute" "´") ("grave" "`") ("mathring" "˚")
    ((or "vec" "overrightarrow") "⟶")
    ("overleftarrow" "⟵")
    ("overleftrightarrow" "⟷")
    (_ (cdr (assoc name prettytex--under-arrows)))))

(defun prettytex--accent-line (name width scale measure)
  "Center a mark or extend an arrow over a base of measured WIDTH."
  (when-let* ((label (prettytex--accent-label name)))
    (let ((face (list (list :height (float scale)) 'prettytex-symbol-face)))
      (if (not (string-suffix-p "arrow" name))
          (propertize label 'face face)
        (push 'fixed-pitch (cdr face))
        (let* ((left (if (equal label "⟶") "" "←"))
               (right (if (equal label "⟵") "" "→"))
               (heads (funcall measure (propertize (concat left right) 'face face)))
               (unit (max 1 (funcall measure (propertize "─" 'face face))))
               (count (/ (- width heads) unit)))
          (propertize (if (> count 0) (concat left (make-string count ?─) right) label)
                      'face face))))))

(defun prettytex--compose-accent (inner mark graphical)
  "Keep MARK centered on the glyph in INNER even across a font change."
  (let ((result (concat inner (string mark)))
        (standalone (pcase mark (#x20DB ?⋯) (#x20D7 ?→) (#x20D6 ?←) (#x20E1 ?↔))))
    (set-text-properties 1 2 (text-properties-at 0 inner) result)
    (when (and graphical standalone (char-displayable-p standalone))
      (compose-string result 0 2 (vector (aref inner 0) '(tc . bc) standalone)))
    result))

(defun prettytex--overline (text)
  "Mark the extent of the bar so an outer radical cannot obscure it."
  (add-face-text-property 0 (length text) '(:overline t) nil text)
  (put-text-property 0 (length text) 'prettytex-bar t text)
  text)

(defun prettytex--space-mu (text)
  "Width of a run of identical math spaces in eighteenths of an em."
  (when-let* ((char (and (> (length text) 0) (aref text 0)))
              (width (cdr (assq char '((?  . 3) (?  . 4) (?  . 5) (?  . 9) (?  . 18))))))
    (when (cl-every (lambda (c) (= c char)) text)
      (* width (length text)))))

(defun prettytex--space-unit ()
  "Measure one mu in fixed-pitch spaces for the current operator font.
Emacs cannot reliably nest a stretch space in a display string.  Use
a wide blank so its scaled height stays within the surrounding line."
  (or (when-let* (((display-graphic-p))
                  (operator (font-at 0 nil (propertize "x" 'face 'prettytex-operator-face)))
                  (em (font-get operator :size))
                  (font (font-at 0 nil (propertize " " 'face 'fixed-pitch)))
                  (space (aref (font-get-glyphs font 0 1 " ") 0))
                  ((> em 0)) ((> (aref space 4) 0)))
        (/ em (* 18.0 (aref space 4))))
      (/ 1.0 6)))

(defun prettytex--pass-space-unit ()
  "Share the unscaled spacing unit across formulas in one pass."
  (let ((cache (prettytex--pass-cache)))
    (if cache
        (or (gethash 'space cache) (puthash 'space (prettytex--space-unit) cache))
      (prettytex--space-unit))))

(defun prettytex--operand-rows (box width pad &optional align)
  "Position the lines of BOX within WIDTH, following PAD."
  (let* ((space (- width (car box)))
         (left (+ pad (pcase align (?l 0) (?r space) (_ (/ space 2))))))
    (cdr (prettytex--box-row (list (cons left box))))))

(defun prettytex--ratio-box (upper lower fences align scale measure)
  "Place UPPER and LOWER around the mathematical axis.
FENCES selects a binomial instead of a rule.  Trim unused rows inside
each operand before padding the outer box, even for continued fractions."
  (let* ((face (list (list :height (float scale)) 'fixed-pitch 'prettytex-symbol-face))
         (unit (max 1 (funcall measure (propertize "─" 'face face))))
         (span (max (car upper) (car lower)))
         (bar (unless fences
                (propertize (make-string (max 3 (1+ (ceiling span unit))) ?─) 'face face)))
         (width (if bar (funcall measure bar) span))
         (pad (if fences 0 (max 1 (/ unit 4))))
         (above (cdr upper)) (below (cdr lower))
         (h (max (length above) (length below)))
         (rows (append (make-list (- h (length above)) nil)
                       (prettytex--operand-rows upper width pad align)
                       (list (when bar (list (cons pad bar))))
                       (prettytex--operand-rows lower width pad)
                       (make-list (- h (length below)) nil)))
         (box (cons (+ width (* 2 pad)) rows)))
    (unless (and above below (> (car upper) 0) (> (car lower) 0))
      (throw 'unsupported nil))
    (if (not fences) box
      (prettytex--box-row
       (list (cons 0 (prettytex--fence-box (car fences) (length rows) measure))
             (cons 0 box)
             (cons 0 (prettytex--fence-box (cadr fences) (length rows) measure)))))))

(defun prettytex--row-gaps (row measure)
  "Replace absolute x positions in ROW with gaps between runs."
  (cl-loop with x = 0 for (start . text) in row
           collect (cons (- start x) text)
           do (setq x (+ start (funcall measure text)))))

(defun prettytex--grid-layout (model measure unit &optional absolute axes)
  "Lay out MODEL using MEASURE in character columns or pixels of size UNIT.
With ABSOLUTE, retain offsets from the left edge instead of inter-run gaps.
The value `box' retains the invisible padding required to align terms.
When AXES is a cons, record which visible lines carry equation numbers."
  (cl-labels
      ((visible-rows (box &optional record)
         ;; A one-sided arrow reserves the opposite row only until the
         ;; adjacent boxes have been aligned to its shaft.
         (let* ((rows (cdr box))
                (start (cl-position-if #'identity rows))
                (end (and start (1+ (cl-position-if #'identity rows :from-end t)))))
           (when start
             (when (and axes record)
               (push (- end start) (cdr axes))
               (let ((axis (/ (1- (length rows)) 2)))
                 (cl-loop for i from start below end do (push (= i axis) (car axes)))))
             (cl-subseq rows start end))))
       (sequence-box (parts scale)
         (let (boxes height middles)
           (dolist (part parts)
             (push (cons 0
                         (cond
                          ((stringp part)
                           (list (funcall measure part) (list (cons 0 part))))
                          ((eq (car part) 'middle)
                           (let ((bar (list (funcall measure (cadr part))
                                            (list (cons 0 (cadr part))))))
                             (push bar middles)
                             bar))
                          ((eq (car part) 'arrow)
                           (prettytex--arrow-box part measure))
                          ((eq (car part) 'substack)
                           (pcase-let* ((`(substack ,op ,above ,below) part)
                                        (h (max (length above) (length below)))
                                        (lines (append (make-list (- h (length above)) nil) above
                                                       (list op) below
                                                       (make-list (- h (length below)) nil)))
                                        (width (cl-loop for s in lines when s maximize
                                                        (funcall measure s))))
                             (cons width (mapcar (lambda (s)
                                                   (when s
                                                     (list (cons (/ (- width (funcall measure s)) 2) s))))
                                                 lines))))
                          ((eq (car part) 'annotation)
                           (pcase-let* ((`(annotation ,name ,base ,above ,below ,factor) part)
                                        (box (sequence-box base scale))
                                        (up (not (string-prefix-p "under" name)))
                                        (mark (if (member name prettytex--horizontal-brackets)
                                                  (prettytex--brace-line
                                                   (car box) up factor measure name)
                                                (prettytex--accent-line
                                                 name (car box) factor measure))))
                             (when mark
                               (if up (setq above (append above (list mark)))
                                 (push mark below)))
                             (prettytex--decorate-box box above below measure)))
                          ((eq (car part) 'ratio)
                           (pcase-let* ((`(ratio ,top ,bottom ,fences ,align ,factor) part)
                                        (upper (sequence-box top scale))
                                        (lower (sequence-box bottom scale))
                                        (box (prettytex--ratio-box
                                              (cons (car upper) (visible-rows upper))
                                              (cons (car lower) (visible-rows lower))
                                              fences align factor measure)))
                             (setq height (length (cdr box)))
                             box))
                          ((memq (car part) '(radical fenced))
                           (let* ((inner (sequence-box (nth 1 part) scale))
                                  (box (if (eq (car part) 'radical)
                                           (prettytex--radical-box inner (nth 2 part) (nth 3 part) measure)
                                         (prettytex--surround-box inner (nth 2 part) measure))))
                             (setq height (length (cdr box)))
                             box))
                          ((eq (car part) 'index)
                           ;; An index belongs to the whole expression, at its
                           ;; upper or lower right corner.
                           (let ((text (nth 2 part)) (lines (make-list height nil)))
                             (setf (nth (if (eq (cadr part) ?^) 0 (1- height)) lines)
                                   (list (cons 0 text)))
                             (cons (funcall measure text) lines)))
                          (t (let ((box (if (eq (car part) 'scaled)
                                            (sequence-box (nth 2 part) (* scale (cadr part)))
                                          (table-box part scale))))
                               (setq height (length (cdr box)))
                               box))))
                   boxes))
           (when middles
             (let ((rows (cdr (prettytex--box-row boxes))))
               (dolist (bar middles)
                 (setcdr bar (mapcar (lambda (row) (and row (cadr bar))) rows)))))
           (prettytex--box-row (nreverse boxes))))
       (table-box (table scale)
         (pcase-let* ((`(,style ,rows ,fences) table)
                      (cell-unit (if (= unit 1) 1 (max 1 (round (* unit scale)))))
                      (boxes (mapcar (lambda (row)
                                       (mapcar (lambda (cell) (sequence-box cell scale)) row))
                                     rows))
                      (layout (if (prettytex--array-p style)
                                  (prettytex--array-box style boxes measure cell-unit scale)
                                (let ((columns (prettytex--column-layout
                                                boxes #'car (if (eq style 'matrix) cell-unit (* 2 cell-unit))
                                                (if (eq style 'gather) 'matrix style))))
                                  (cons (car columns)
                                        (cl-loop for row in (cdr columns)
                                                 append (visible-rows
                                                         (prettytex--box-row row)
                                                         (and (eq table (car model)) (null (cdr model))
                                                              (memq style '(nil gather)))))))))
                      (body (cdr layout))
                      ;; Two branches still need the middle of a curly brace.
                      (lines (if (and (length= body 2) (member (car fences) '("{" "{}")))
                                 (list (car body) nil (cadr body)) body))
                      (height (length lines))
                      (box (cons (car layout) lines)))
           (if (not fences) box
             (let* ((single (car fences))
                    (left (if (= height 1) (substring single 0 1) (nth 1 fences)))
                    (right (when (nth 2 fences)
                             (if (= height 1) (substring single 1) (nth 2 fences))))
                    (gap (/ cell-unit 2)))
               (prettytex--box-row
                (list (cons 0 (prettytex--fence-box left height measure))
                      (cons gap box)
                      (cons gap (if right (prettytex--fence-box right height measure)
                                  '(0 nil))))))))))
    (let ((box (sequence-box model 1.0)))
      (if (eq absolute 'box) box
        (cons (car box)
              (cl-loop for row in (visible-rows box (and axes (not (car axes))))
                       collect (if absolute row (prettytex--row-gaps row measure))))))))

(defun prettytex--balance-break (cuts limit continuation)
  "Avoid a short final line among equally good CUTS, latest first.
Each cut holds its used width and unused boxes.  Stop looking ahead
once the last line already fills a third of LIMIT."
  (let* ((cut (cdar cuts)) (rest cut)
         (total (caar cuts)) (width 0))
    (while (and rest (< (* 3 width) limit))
      (pcase-let ((`(,_ ,gap (,size . ,_)) (car rest)))
        (cl-incf total (+ size gap))
        (cl-incf width (+ size (if (eq rest cut) 0 gap))))
      (setq rest (cdr rest)))
    (when (and (null rest) (< (* 3 width) limit))
      (let ((best (abs (- (caar cuts) width continuation))))
        (dolist (candidate (cdr cuts))
          (let* ((first (car candidate)) (tail (cdr candidate))
                 (second (- (+ total continuation) first (cadar tail)))
                 (difference (abs (- first second))))
            (when (and (<= second limit) (< difference best))
              (setq cut tail best difference))))))
    cut))

(cl-defun prettytex--line-break (boxes indent limit continuation)
  "Return the tail of BOXES to carry to the next line, or nil if all fit.
Prefer a relation over a sum, then a product, in the second half of
the line.  Balance the last two lines without changing this priority."
  (let ((used indent) (tail boxes) (rank 0) cuts)
    (while tail
      (pcase-let ((`(,_ ,gap ,box) (car tail)))
        (cl-incf used (+ (if (eq tail boxes) 0 gap) (car box)))
        (when (> used limit)
          (unless cuts (throw 'unsupported nil))
          (cl-return-from prettytex--line-break
            (if (and (cdr cuts) (> rank 0))
                (prettytex--balance-break cuts limit continuation)
              (cdar cuts))))
        (setq tail (cdr tail))
        (when tail
          (let ((score (if (or (= (caar tail) 4) (>= (* 2 used) limit)) (caar tail) 0)))
            (when (> score rank) (setq cuts nil rank score))
            (when (= score rank) (push (cons used tail) cuts))))))
    nil))

(defun prettytex--flow-layout (terms measure unit limit)
  "Fit TERMS into LIMIT pixels.  Return (LAST-AXIS WIDTH . ROWS).
Leave the original layout alone if an indivisible term cannot fit."
  (catch 'unsupported
    (let ((boxes (mapcar (pcase-lambda (`(,priority ,gap ,model))
                           (list priority (if gap (funcall measure gap) 0)
                                 (prettytex--grid-layout model measure unit 'box)))
                         terms))
          (width 0) (count 0) axis rows)
      (while boxes
        (let* ((space (- limit (car (nth 2 (car boxes)))))
               (continuation (min (* 2 unit) (/ limit 5)))
               (indent (if rows (min continuation (max 0 space)) 0))
               (cut (prettytex--line-break boxes indent limit continuation))
               parts)
          (while (not (eq boxes cut))
            (pcase-let ((`(,_ ,gap ,box) (pop boxes)))
              (push (cons (if parts gap indent) box) parts)))
          (let* ((line (prettytex--box-row (nreverse parts)))
                 (body (cdr line))
                 (top (or (cl-position-if #'identity body) (throw 'unsupported nil)))
                 (end (1+ (cl-position-if #'identity body :from-end t))))
            (setq width (max width (car line))
                  axis (+ count (- (/ (1- (length body)) 2) top)))
            (cl-incf count (- end top))
            (cl-loop for row in (cl-subseq body top end)
                     do (push (prettytex--row-gaps row measure) rows)))))
      (when rows (cons axis (cons width (nreverse rows)))))))

(defun prettytex--grid-text (model graphical)
  "Build a terminal representation and retain MODEL for graphical reflow."
  (let* ((axes (list nil))
         (layout (prettytex--grid-layout model #'string-width 1 nil axes))
         (text (mapconcat (lambda (row)
                            (mapconcat (lambda (part)
                                         (concat (make-string (car part) ?\s) (cdr part)))
                                       row ""))
                          (cdr layout) "\n")))
    (when (string-blank-p text) (throw 'unsupported nil))
    ;; Rules and arrows are generated during layout, after the leaf glyph checks.
    (when (and (or graphical (not noninteractive))
               (cl-some (lambda (c) (and (or (<= #x2500 c #x257F) (<= #x239b c #x23ad)
                                              (memq c '(?→ ?← ?ˆ ?˜ ?⟶ ?⟵ ?⟷ ?˙ ?¨ ?⋯ ?ˇ ?˘ ?´ ?˚)))
                                         (not (char-displayable-p c)))) text))
      (throw 'unsupported nil))
    (when (cdr (car axes))
      (put-text-property 0 1 'prettytex-axes (nreverse (car axes)) text)
      (when (and (cddr axes) (cl-some (lambda (h) (> h 1)) (cdr axes)))
        (put-text-property 0 1 'prettytex-row-heights (nreverse (cdr axes)) text)))
    (when graphical (put-text-property 0 1 'prettytex-grid model text))
    text))

(defun prettytex--script-offset (kind depth size offset)
  "Return the Emacs raise factor for a script of KIND at parent DEPTH.
SIZE is the parent scale and OFFSET its raise factor.  Emacs interprets
each raise relative to the font of the glyph being displayed."
  (cond
   ((eq kind ?_) (- offset (* size prettytex-subscript-lower)))
   ;; Keep the first exponent and powers in subscripts at their usual positions.
   ((or (zerop depth) (< offset 0)) (+ offset (* size prettytex-superscript-raise)))
   (t
    ;; In F^{2^m}, carry the baseline of 2 into m's smaller font before
    ;; moving up another step.  Account for the minimum size at deep levels.
    (let ((child (prettytex--script-size (1+ depth))))
      (unless (> child 0) (throw 'unsupported nil))
      (* (+ offset prettytex-superscript-raise) (/ (float size) child))))))

(defun prettytex--script-glyphs (text height)
  "Return glyph characters for a flat script TEXT of uniform HEIGHT.
A static Emacs composition has a single face.  Preserve italic variables
with their mathematical Unicode characters and decline other styling."
  (catch 'unsupported
    (let ((chars (substring-no-properties text))
          (shift (get-text-property 0 'display text)))
      (dotimes (i (length text))
        (let ((face (get-text-property i 'face text)))
          (unless (and (equal (car-safe face) height)
                       (eq (cadr face) 'prettytex-script-face)
                       (memq (nth 2 face) '(prettytex-variable-face prettytex-operator-face
                                            prettytex-number-face prettytex-symbol-face))
                       (null (nthcdr 3 face))
                       (eq (car-safe shift) 'raise)
                       (equal shift (get-text-property i 'display text))
                       (not (get-text-property i 'composition text))
                       (> (aref text i) 32))
            (throw 'unsupported nil))
          (when (eq (nth 2 face) 'prettytex-variable-face)
            (aset chars i (prettytex--styled (aref text i) "symit")))))
      chars)))

(defun prettytex--pair-drop (glyphs split height shift space)
  "Encode SHIFT for the lower row, or return nil to shift the whole pair.
GLYPHS before SPLIT form the lower row.  Translating the composition
also translates the font's minimum descent.  Instead, anchor it on the
text baseline with a blank SPACE covered by the lower row.  Its width
and ascent must not move any of the following glyphs."
  (let* ((pixels (truncate (* height (- shift))))
         (units (ceiling (* 256 pixels) height)))
    (when (and space (<= 1 units 100)
               (<= (aref space 4) (aref (aref glyphs 0) 4))
               (cl-loop for i below split
                        thereis (>= (aref (aref glyphs i) 7) (+ pixels (aref space 7)))))
      (- units))))

(defun prettytex--pair-rules (glyphs split height distance &optional drop)
  "Lay out GLYPHS with the upper row starting at SPLIT.
HEIGHT is the font height in pixels.  DISTANCE is the requested baseline
separation in pixels.  DROP is the offset from `prettytex--pair-drop'."
  (let* ((lower-top 0) (width 0) (x 0) top
         (rules (when drop (list ?\s))))
    (dotimes (i split)
      (let ((glyph (aref glyphs i)))
        (cl-incf width (aref glyph 4))
        (setq lower-top (max lower-top (aref glyph 7)))
        (cond (drop (push (list (if (zerop i) 'Bl 'Br) 'Bl 0 drop) rules))
              ((> i 0) (push '(Br . Bl) rules)))
        (push (aref glyph 2) rules)))
    (setq distance (max distance (+ lower-top (max 1 (round (* height 0.08)))
                                   (cl-loop for i from split below (length glyphs)
                                            maximize (aref (aref glyphs i) 8)))))
    ;; xdisp computes offsets in 1/256 of the font height, truncated
    ;; towards zero.  Re-anchor at the nearest edge or centre to fit
    ;; the limited range supported by encode-composition-rule.
    (catch 'too-far
      (cl-flet ((units (pixels)
                  (let ((n (ceiling (* 256 (abs pixels)) height)))
                    (when (> n 100) (throw 'too-far nil))
                    (if (< pixels 0) (- n) n))))
        (cl-loop for i from split below (length glyphs)
                 for glyph = (aref glyphs i)
                 for ascent = (aref glyph 7)
                 for anchor = (round (* 2 x) width)
                 for dx = (- x (/ (* anchor width) 2))
                 for dy = (if top (- ascent top)
                            (- distance lower-top (aref glyph 8)))
                 do (push (list (aref [tl tc tr] anchor) (if top 'tl 'bl)
                                (units dx) (units dy)) rules)
                 (push (aref glyph 2) rules)
                 (setq top (max (or top 0) ascent)
                       x (+ x (aref glyph 4)) width (max width x)))
        (vconcat (nreverse rules))))))

(cl-defstruct prettytex--run text width height ascent descent shift)

(defun prettytex--nested-run (text)
  "Measure one flat TEXT run in its actual script size."
  (when-let* ((size (car-safe (get-text-property 0 'face text)))
              ((consp size))
              (chars (prettytex--script-glyphs text size))
              ((not (string-match-p "[⁽₍⁾‍]" chars)))
              (face (list size 'prettytex-script-face 'prettytex-symbol-face))
              (font (prettytex--math-font face))
              (family (font-get font :family))
              (info (font-info font))
              ((> (aref info 3) 0))
              ((cl-every #'identity (font-get-glyphs font 0 3 "⁽₍⁾")))
              (glyphs (font-get-glyphs font 0 (length chars) chars))
              ((cl-every (lambda (g) (and g (> (aref g 4) 0))) glyphs))
              (width (cl-loop for g across glyphs sum (aref g 4)))
              ((> width 1)))
    (make-prettytex--run
     :text (propertize chars 'face (cons (list :family (format "%s" family)) face))
     :width width :height (aref info 3)
     :ascent (cl-loop for g across glyphs maximize (aref g 7))
     :descent (cl-loop for g across glyphs maximize (aref g 8))
     :shift (cadr (get-text-property 0 'display text)))))

(defun prettytex--pass-operator (char)
  "Reuse the measured sign of an operator, never its individual limits."
  (let* ((cache (prettytex--pass-cache))
         (key (and cache (cons char prettytex-scale))))
    (or (and cache (gethash key cache))
        (let ((run (prettytex--operator-run char)))
          (when (and run cache) (puthash key run cache))
          run))))

(defun prettytex--operator-run (char)
  "Size CHAR relative to the surrounding font and center its ink on the math axis."
  (let* ((face (list (list :height (float prettytex-scale)) 'prettytex-symbol-face))
         (base (font-at 0 nil (propertize char 'face face))))
    (when-let* ((base)
                (em (font-get base :size))
                (sample (aref (font-get-glyphs base 0 1 char) 0))
                (equals (aref (font-get-glyphs base 0 1 "=") 0))
                (height (+ (aref sample 7) (aref sample 8)))
                ((> height 0))
                (target (if (member char prettytex--integrals) 2.1 1.4))
                (factor (max 1.0 (min 2.3 (/ (* target em) height))))
                (big (propertize char 'face
                                 (list (list :height (* prettytex-scale factor))
                                       'prettytex-symbol-face)))
                (font (font-at 0 nil big))
                (family (font-get font :family))
                (info (font-info font))
                (g (aref (font-get-glyphs font 0 1 char) 0))
                ((and (> (aref g 4) 2) (> (aref info 3) 0)
                      (cl-every #'identity (font-get-glyphs font 0 6 "⁽⁾0,:-")))))
      ;; The operator may have come from a fallback font.  Use that
      ;; same font for the entire composition, including its markers.
      (add-face-text-property 0 1 (list :family (format "%s" family)) nil big)
      (make-prettytex--run
       :text big :width (aref g 4) :height (aref info 3)
       :ascent (aref g 7) :descent (aref g 8)
       :shift (/ (- (- (aref equals 7) (aref equals 8)) (- (aref g 7) (aref g 8)))
                 (* 2.0 (aref info 3)))))))

(defun prettytex--limit-place (run x y advance)
  "Place RUN at X and Y in pixels with horizontal ADVANCE."
  (let* ((s (prettytex--run-text run))
         (text (concat (format "⁾\u200d%d,%d:" x advance) s "⁽")))
    (add-text-properties 0 (length text)
                         (list 'face (get-text-property 0 'face s)
                               'display (list 'raise (/ (float y) (prettytex--run-height run)))
                               'prettytex-limit t)
                         text)
    ;; Do not expose private positioning characters if Emacs split the
    ;; run between two fonts or could not compose the entire string.
    (let ((part (find-composition 0 nil text t)))
      (unless (and (vectorp (nth 2 part)) (= (cadr part) (length text)))
        (throw 'grid nil)))
    text))

(defun prettytex--display-operator (atom tail draw)
  "Lay out a large ATOM and its short limits in a single screen line.
Use DRAW for scripts at their configured size.  Return nil for a grid
when limits need more than one baseline or font."
  (when (eq prettytex--metric-candidate 'check)
    (setq prettytex--metric-candidate 'found))
  (when (eq auto-composition-function #'auto-compose-chars)
    (catch 'grid
      (let ((op (or (prettytex--pass-operator (cadr atom)) (throw 'grid nil)))
            (vertical (prettytex--stack-limits-p atom 0))
            upper lower)
        (unless (eq (caar tail) 'script)
          (throw 'grid (propertize (prettytex--run-text op)
                                   'display (list 'raise (prettytex--run-shift op)))))
        (while (eq (caar tail) 'script)
          (let* ((node (pop tail)) (arg (nth 2 node)))
            (unless (and (<= 1 (length arg) 12)
                         (cl-every (lambda (item) (memq (car item) '(variable literal symbol operator)))
                                   arg))
              (throw 'grid nil))
            (let* ((text (funcall draw arg nil t))
                   (run (and (<= 1 (length text) 12) (prettytex--nested-run text))))
              (unless run (throw 'grid nil))
              (if (= (cadr node) ?^) (setq upper run) (setq lower run)))))
        (let* ((ow (prettytex--run-width op))
               (uw (if upper (prettytex--run-width upper) 0))
               (lw (if lower (prettytex--run-width lower) 0))
               ;; A slanted integral has its lower hook left of its upper
               ;; hook.  Keep long limits within the width of the box.
               (slant (if (and (equal (cadr atom) "∫") (> ow (/ (prettytex--run-height op) 2)))
                          (/ ow 5) 0))
               (width (if vertical (max ow uw lw) (+ ow (max uw (- lw slant)))))
               (lx (if vertical (max 0 (- (/ (- width lw) 2) slant)) (- ow slant)))
               (ux (if vertical (min (- width uw) (+ (/ (- width uw) 2) slant)) ow))
               (y (prettytex--run-y op))
               (top (+ y (prettytex--run-ascent op)))
               (bottom (- y (prettytex--run-descent op)))
               (gap (max 1 (round (* (prettytex--run-height op) 0.06))))
               ;; Paint the sign first.  Emacs requires a positive advance
               ;; for each following limit, even when it overlaps the sign.
               (step (- width (if upper 1 0) (if lower 1 0))))
          (when (> width 999) (throw 'grid nil))
          (prettytex-wide--enable)
          (concat
           (prettytex--limit-place op (if vertical (/ (- width ow) 2) 0) y step)
           (when lower
             (prettytex--limit-place
              lower (- lx step)
              (if vertical (- bottom gap (prettytex--run-ascent lower))
                (+ bottom (prettytex--run-descent lower))) 1))
           (when upper
             (prettytex--limit-place
              upper (- ux (1- width))
              (if vertical (+ top gap (prettytex--run-descent upper))
                (- top (prettytex--run-ascent upper))) 1))))))))

(defun prettytex--nested-row (text split opposite)
  "Measure TEXT up to SPLIT and its optional trailing script.
Split a flat row opposite a nested one at OPPOSITE to align both tails."
  (let* ((cut (or split (min opposite (length text))))
         (head (prettytex--nested-run (substring text 0 cut)))
         (tail (and (< cut (length text)) (prettytex--nested-run (substring text cut)))))
    (when (and head (or tail (= cut (length text)))
               (or (not split) (< (prettytex--run-height tail) (prettytex--run-height head))))
      (cons head tail))))

(defun prettytex--nested-place (run y &optional marker)
  "Raise RUN by Y pixels.  MARKER selects its advance in a shared column."
  (when run
    (let* ((s (prettytex--run-text run))
           (text (if marker (concat (string marker #x200d) s "⁾") s)))
      (add-text-properties 0 (length text)
                           (list 'face (get-text-property 0 'face s)
                                 'display (list 'raise (/ (float y) (prettytex--run-height run)))
                                 'prettytex-pair t 'prettytex-nested t)
                           text)
      text)))

(defun prettytex--nested-column (lower upper low high)
  "Place LOWER and UPPER at LOW and HIGH with the wider run last."
  (cond ((null lower) (prettytex--nested-place upper high))
        ((null upper) (prettytex--nested-place lower low))
        ((<= (prettytex--run-width lower) (prettytex--run-width upper))
         (concat (prettytex--nested-place lower low ?⁽) (prettytex--nested-place upper high ?₍)))
        (t (concat (prettytex--nested-place upper high ?⁽) (prettytex--nested-place lower low ?₍)))))

(defun prettytex--run-y (run)
  "Return the baseline shift of RUN in pixels."
  (round (* (prettytex--run-height run) (prettytex--run-shift run))))

(defun prettytex--nested-cut (text)
  "Return the first change of baseline in TEXT, ignoring equal raise lists."
  (let ((shift (get-text-property 0 'display text)))
    (cl-loop for i from 1 below (length text)
             unless (equal shift (get-text-property i 'display text)) return i)))

(defun prettytex--nested-pair (lower upper)
  "Place LOWER and UPPER together, retaining a smaller trailing script.
Adjust the entire upper row to clear the ink in both columns."
  (when-let* (((eq auto-composition-function #'auto-compose-chars))
              ((and (<= 1 (length lower) 12) (<= 1 (length upper) 12)))
              (cuts (cons (prettytex--nested-cut lower) (prettytex--nested-cut upper)))
              ((or (car cuts) (cdr cuts)))
              (lo (prettytex--nested-row lower (car cuts) (cdr cuts)))
              (hi (prettytex--nested-row upper (cdr cuts) (car cuts))))
    (let* ((base (car lo)) (sub (cdr lo)) (power (car hi)) (sup (cdr hi))
           (h (prettytex--run-height base)) (gap (max 1 (round (* 0.08 h))))
           (low (prettytex--run-y base)) (high (prettytex--run-y power))
           (low2 (and sub (if (< (prettytex--run-shift sub) (prettytex--run-shift base))
                              (- low (round (* h prettytex-subscript-lower)))
                            (prettytex--run-y sub))))
           (high2 (and sup (prettytex--run-y sup)))
           (lift (max 0 (- (+ low (prettytex--run-ascent base) gap
                              (prettytex--run-descent power)) high)
                      (if (and sub sup)
                          (- (+ low2 (prettytex--run-ascent sub) gap
                                (prettytex--run-descent sup)) high2)
                        0))))
      (prettytex-wide--enable)
      (concat (prettytex--nested-column base power low (+ high lift))
              (prettytex--nested-column sub sup low2 (and high2 (+ high2 lift)))))))

(defun prettytex--pair-scripts (first second lower-first)
  "Compose FIRST and SECOND, preserving the original order in the string.
LOWER-FIRST means FIRST is the subscript.  Return nil for separate layout."
  (when (and (<= 1 (length first) 12) (<= 1 (length second) 12))
    (let* ((lower (if lower-first first second)) (upper (if lower-first second first))
           (height (car-safe (get-text-property 0 'face lower)))
           (face (list height 'prettytex-script-face 'prettytex-symbol-face)))
      (when-let* (((consp height))
                  (lo (prettytex--script-glyphs lower height))
                  (hi (prettytex--script-glyphs upper height))
                  (chars (concat lo hi))
                  ;; A text font may supply the leading minus or prime
                  ;; without supplying the mathematical letters after it.
                  (probe (or (string-match-p "[𝐀-𝟿ℎ]" chars)
                             (string-match-p "[^[:ascii:]]" chars) 0))
                  (font (font-at probe nil (propertize chars 'face face)))
                  (family (font-get font :family))
                  (info (font-info font))
                  (pixels (aref info 3))
                  ((> pixels 0))
                  (glyphs (font-get-glyphs font 0 (length chars) chars))
                  ((cl-every (lambda (g) (and g (> (aref g 4) 0))) glyphs))
                  (shift (get-text-property 0 'display lower))
                  (rise (get-text-property 0 'display upper)))
        (let* ((drop (prettytex--pair-drop glyphs (length lo) pixels (cadr shift)
                                          (aref (font-get-glyphs font 0 1 " ") 0)))
               (distance (round (* pixels (- (cadr rise) (cadr shift)))))
               (rules (prettytex--pair-rules glyphs (length lo) pixels distance drop)))
          (when rules
            (let ((s (concat (substring-no-properties first) (substring-no-properties second))))
              (add-text-properties 0 (length s)
                                   (list 'face (cons (list :family (format "%s" family)) face)
                                         'display (unless drop shift) 'prettytex-pair t) s)
              (compose-string s 0 (length s) rules))))))))

(defun prettytex--inline-chars (nodes &optional spaced)
  "Return the single-font glyphs of a short flat operand, or nil."
  (when (<= 1 (length nodes) 6)
    (catch 'unsupported
      (concat
       (mapcar
        (lambda (node)
          (pcase-let ((`(,kind ,s . ,rest) node))
            (unless (and (memq kind '(variable literal symbol gap))
                         (null rest) (length= s 1))
              (throw 'unsupported nil))
            (let ((c (aref s 0)))
              (cond ((eq kind 'variable) (prettytex--styled c "symit"))
                    ((and (eq kind 'gap) spaced (eq c ? )) ?\s)
                    ((prettytex-inline--sign c))
                    ((or (memq c '(?+ ?− ?± ?\( ?\))) (string-match-p "[[:alnum:]]" s)) c)
                    (t (throw 'unsupported nil))))))
        (if spaced (prettytex--space-list nodes nil) nodes))))))

(defun prettytex--inline-advance (glyph em)
  "Measure GLYPH, scaling the automatically inserted binary operator gap."
  (if (= (aref glyph 2) ?\s)
      (round (* (/ 4.0 18) (or em (* 3.6 (aref glyph 4))) prettytex-math-spacing-scale))
    (aref glyph 4)))

(defun prettytex--inline-rule (stroke height above below &optional radical em)
  "Compose a fraction or radical using the metrics of one font.
STROKE is a horizontal extender and HEIGHT the font height.  ABOVE
and BELOW are vectors of measured glyphs.  With RADICAL, place BELOW
on the text baseline and join the bar to the top of RADICAL."
  (catch 'too-far
    (let* ((gap (max 1 (round (* 0.075 height))))
           (unit (aref stroke 4))
           (stem (if radical (aref radical 4) 0))
           (pad (if radical 0 gap))
           (lengths (mapcar (lambda (row) (cl-loop for g across row sum (prettytex--inline-advance g em)))
                            (list above below)))
           (span (max unit (+ (* 2 pad) (apply #'max lengths))))
           (width (+ stem span))
           (rules (when radical (list (aref radical 2)))))
      ;; Require a continuous stroke, and room below the radical's hook.
      (unless (and (> unit 0) (<= (aref stroke 5) 0) (>= (aref stroke 6) unit)
                   (or (not radical)
                       (>= (aref radical 7)
                           (+ (aref stroke 7) (aref stroke 8) gap
                              (cl-loop for g across below maximize (aref g 7))))))
        (throw 'too-far nil))
      (cl-labels
          ((units (pixels)
             (let ((n (ceiling (* 256 (abs pixels)) height)))
               (when (> n 100) (throw 'too-far nil))
               (if (< pixels 0) (- n) n)))
           (place (glyph x from to dy)
             ;; Choose the closest pair of left, centre or right anchors.
             (let (global local delta)
               (dotimes (a 3)
                 (dotimes (b 3)
                   (let ((dx (- (+ x (/ (* b (aref glyph 4)) 2)) (/ (* a width) 2))))
                     (when (or (null delta) (< (abs dx) (abs delta)))
                       (setq global (aref from a) local (aref to b) delta dx)))))
               (push (list global local (units delta) (units dy)) rules)
               (push (aref glyph 2) rules)))
           (row (glyphs size upper)
             ;; First anchor against the bar.  Each later glyph references
             ;; the current outside edge, keeping all baselines identical.
             (let* ((outer (if upper 7 8)) (inner (if upper 8 7))
                    (edge (if upper [tl tc tr] [bl bc br]))
                    (opposite (if upper [bl bc br] [tl tc tr]))
                    (clearance (+ gap (cl-loop for g across glyphs maximize (aref g inner))))
                    (x (+ stem (/ (- span size) 2))) extent)
               (cl-loop for g across glyphs
                        for dy = (if extent (- (aref g outer) extent)
                                   (- clearance (aref g inner)))
                        do (cond ((eq (aref g 2) ?\s))
                                 (radical (place g x [Bl Bc Br] [Bl Bc Br] 0))
                                 (t (place g x edge (if extent edge opposite) (if upper dy (- dy)))))
                        (setq extent (if extent (max extent (aref g outer)) (aref g outer)))
                        (cl-incf x (prettytex--inline-advance g em))))))
        ;; Overlap the last extender rather than overshooting the operand.
        (dotimes (_ (/ span unit))
          (when rules (push (if radical '(tr . tl) '(Br . Bl)) rules))
          (push (aref stroke 2) rules))
        (unless (zerop (% span unit))
          (let ((right (if radical 'tr 'Br)))
            (push (list right right (units (% span unit)) 0) rules)
            (push (aref stroke 2) rules)))
        (unless radical (row above (car lengths) t))
        (row below (cadr lengths) nil)
        (vconcat (nreverse rules))))))

(defun prettytex--inline-flat-rules (font height top bottom sign)
  "Measure the two simple rows TOP and BOTTOM or the radical SIGN."
  (let* ((chars (concat "⎯" sign top bottom))
         (split (+ 1 (length sign) (length top)))
         (glyphs (font-get-glyphs font 0 (length chars) chars)))
    (when (cl-every (lambda (g) (and g (> (aref g 4) 0))) glyphs)
      (let* ((stroke (aref glyphs 0)) (gap (max 1 (round (* 0.075 height))))
             (above (if sign [] (substring glyphs 1 split)))
             (below (substring glyphs split))
             (radical (and sign (aref glyphs 1)))
             (rules (or (prettytex--inline-rule stroke height above below
                                                radical (font-get font :size))
                        ;; A wide radicand can exceed the native offset
                        ;; limit.  Try shorter automatic spaces before
                        ;; falling back to an overline.
                        (when (and radical (string-search " " bottom))
                          (let ((prettytex-math-spacing-scale
                                 (* 0.75 prettytex-math-spacing-scale)))
                            (prettytex--inline-rule stroke height above below radical))))))
        (when rules
          (cons rules
                (unless sign
                  (cl-flet ((extent (row)
                              (+ gap (cl-loop for g across row maximize (aref g 7))
                                 (cl-loop for g across row maximize (aref g 8)))))
                    (cons (+ (aref stroke 7) (extent above))
                          (- (+ (aref stroke 8) (extent below))))))))))))

(defun prettytex--inline-stack (text upper lower &optional sign)
  "Fit a horizontal fraction or a simple radical into TEXT on one line.
UPPER and LOWER are parsed operands.  SIGN is a single radical glyph.
Return nil to keep the original rendering if the font cannot fit it."
  (let* ((compound (and (not sign)
                        (or (assq 'script upper) (assq 'script lower)
                            (assq 'fraction upper) (assq 'fraction lower))))
         (top (unless (or compound sign) (prettytex--inline-chars upper)))
         (bottom (unless compound (prettytex--inline-chars lower sign))))
    (when (or compound (and (or sign top) bottom))
      (when (eq prettytex--metric-candidate 'check)
        (setq prettytex--metric-candidate 'found))
      (let* ((scale (* prettytex-scale (if sign 1.0 (prettytex--script-size 1))))
             (face (append (list (list :height (float scale)))
                           (unless sign '(prettytex-script-face)) '(prettytex-symbol-face))))
        ;; A code font may have the extender but lack mathematical italics.
        (when-let* ((font (prettytex--math-font face))
                    (family (font-get font :family))
                    (info (font-info font))
                    ((> (aref info 3) 0))
                    (layout (if compound
                                (prettytex-inline--ratio upper lower font (aref info 3))
                              (prettytex--inline-flat-rules font (aref info 3) top bottom sign))))
          (let ((s (substring-no-properties text)))
            (add-text-properties 0 (length s)
                                 (list 'face (cons (list :family (format "%s" family)) face)
                                       'prettytex-inline-stack (if sign 'root 'fraction)
                                       'prettytex-inline-bounds (cdr layout)) s)
            ;; Keep one property interval.  Concatenating a composition with
            ;; internal property changes can split it into invalid pieces.
            ;; Its own stroke leaves the row overline free for an outer root.
            (compose-string s 0 (length s) (car layout))))))))

(defun prettytex--render (tree &optional graphical context)
  "Render TREE with raised scripts when GRAPHICAL.
CONTEXT is t inside paragraphs or `display' for standalone mathematics.
Use `wrap' for the term models of an overwide standalone formula.
With nil, preserve the native structure of TREE."
  (catch 'unsupported
    (let ((remaining 8192) (prettytex--layout-budget 16384) in-fraction space-unit
          (math-signs (and graphical (display-graphic-p)))
          (inline (eq context t))
          (inline-bars (and graphical (eq context t) prettytex-inline-stacks
                            (display-graphic-p)))
          (display (and (eq context 'display) prettytex-display-stacks))
          (prettytex--measure-display
           (and graphical prettytex-display-stacks (memq context '(display wrap))
                (display-graphic-p)))
          (prettytex-math-spacing (if (eq prettytex-math-spacing 'auto)
                                      (if graphical 'tex 'compact)
                                    prettytex-math-spacing)))
     (when (and display (not (eq (caar tree) 'grid-expression))
                (prettytex--needs-stack-p tree 0))
       (setq tree (list (list 'grid-expression nil tree))))
     (cl-labels
        ((wide (name nodes &optional text)
           (when (and graphical prettytex-wide-accents (display-graphic-p)
                      (assoc name prettytex-wide--marks)
                      (cl-every (lambda (item)
                                  (memq (car item) '(variable literal symbol alphabet)))
                                nodes))
             (when (eq prettytex--metric-candidate 'check)
               (setq prettytex--metric-candidate 'found))
             (prettytex-wide--render name (or text (draw nodes 0 0.0 nil)) prettytex-scale)))
         (enclose (spec text depth offset)
           (or (and inline-bars (zerop depth)
                    (prettytex-inline--enclose spec text prettytex-scale))
               (concat (draw (list (list 'literal (substring (car spec) 0 1))) depth offset nil)
                       text
                       (draw (list (list 'literal (substring (car spec) 1))) depth offset nil))))
         (wrap (text depth offset)
           (enclose (assoc "()" prettytex--display-fences) text depth offset))
         (term (nodes depth offset)
           (let ((text (draw nodes depth offset nil (and (length= nodes 1) (eq (caar nodes) 'fraction)))))
             (if (prettytex--fraction-atomic-p nodes text) text
               (wrap text depth offset))))
         (radical (degree depth offset previous)
           (let ((glyph (pcase degree
                          ('((literal "3")) "∛")
                          ('((literal "4")) "∜")
                          ('((variable "n"))
                           (when (and (not graphical)
                                      (prettytex--fraction-boundary-p previous t))
                             "ⁿ√")))))
             (cond
              ((and glyph (or (and noninteractive (not graphical))
                              (cl-every #'char-displayable-p glyph)))
               (draw (list (list 'symbol glyph)) depth offset nil))
              ((null degree) (draw '((symbol "√")) depth offset nil))
              (t
               (let ((index (if graphical (draw (list (list 'script ?^ degree)) depth offset nil)
                              (draw degree depth offset nil t))))
                 (prettytex--require-visible index)
                 (if graphical
                     ;; Separate the raised degree from a preceding coefficient.
                     (concat (unless (prettytex--fraction-boundary-p previous t)
                               (draw '((literal " ")) depth offset nil))
                             index (draw '((symbol "√")) depth offset nil))
                   (concat (draw '((symbol "√") (literal "[")) depth offset nil)
                           index (draw '((literal "]")) depth offset nil))))))))
         (script (node depth size offset alphabet)
           (draw (nth 2 node) (1+ depth)
                 (prettytex--script-offset (cadr node) depth size offset) alphabet t))
         (draw (nodes depth offset alphabet &optional independent spaced aligned)
           (let* ((nodes (if (and inline-bars (zerop depth) (not in-fraction)
                                  (eq prettytex-fraction-style 'compact)
                                  (cdr nodes) (assq 'fraction nodes))
                             (prettytex--group-fences nodes 'inline)
                           nodes))
                  (nodes (if (and (not spaced) (or aligned (cdr nodes)))
                             (prettytex--space-list nodes (> depth 0) aligned)
                           nodes))
                  (tail nodes) previous consumed fence-top skip-primes
                  (size (prettytex--script-size depth)))
             (mapconcat
              (lambda (node)
                (unless (memq (car node) '(gap tight))
                  (when (< (cl-decf remaining) 0) (throw 'unsupported nil)))
                (let ((kind (car node)) (value (cadr node)) (children (nth 2 node))
                      (before previous) (previous-top fence-top))
                  (setq tail (cdr tail) fence-top nil)
                  (unless (memq kind '(gap tight)) (setq previous node))
                  (pcase kind
                    ((and 'literal (guard skip-primes))
                     (when (zerop (cl-decf skip-primes)) (setq skip-primes nil))
                     "")
                    ('tight "")
                    ('fenced
                     (let ((s (enclose value (draw children depth offset alphabet t) depth offset)))
                       (setq fence-top (car (get-text-property 0 'prettytex-inline-bounds s)))
                       s))
                    ('mathop (draw children depth offset alphabet))
                    ('style
                     (let ((s (draw children depth offset alphabet)))
                       (when (string-blank-p s) (throw 'unsupported nil))
                       (when (equal value "textsc")
                         (dotimes (i (length s))
                           (unless (eq (aref s i) (upcase (aref s i)))
                             (aset s i (upcase (aref s i)))
                             (add-face-text-property i (1+ i) '(:height 0.8) nil s))))
                       (add-face-text-property 0 (length s) (prettytex--style-face value) nil s)
                       (if (and (not graphical) (equal value "boxed")) (concat "⟦" s "⟧") s)))
                    ('group (draw children depth offset alphabet))
                    ('marked
                     (let ((text (draw children depth offset alphabet t))
                           (start (draw (list (list 'operator (concat value "⟦") 'text)) depth offset nil))
                           (end (draw '((operator "⟧" text)) depth offset nil)))
                       (prettytex--require-visible text)
                       (add-face-text-property 0 (length start) 'shadow nil start)
                       (add-face-text-property 0 (length end) 'shadow nil end)
                       (concat start text end)))
                    ('alert
                     (let ((text (draw children depth offset alphabet)))
                       (add-face-text-property 0 (length text) 'prettytex-alert-face nil text)
                       text))
                    ('scale
                     (let ((prettytex-scale (* value prettytex-scale)))
                       (draw children depth offset alphabet (and independent (not (cdr nodes))))))
                    ('grid-expression
                     (prettytex--grid-text
                      (prettytex--grid-model children
                       (lambda (seq &optional adjacent label spaced)
                         (draw seq (if label (1+ depth) depth) offset nil (not adjacent) spaced))
                       (and inline (not value)) display #'wide)
                      graphical))
                    ('grid
                     (let ((fences (assoc value prettytex--grid-fences)))
                       (unless (and (> depth 0) fences (nth 3 fences)
                                    (null (nth 3 node)) (null alphabet))
                         (throw 'unsupported nil))
                       (prettytex--compact-grid
                        children fences (lambda (cell) (draw cell depth offset nil t)))))
                    ('rows
                     (prettytex--join-rows
                      (mapcar (lambda (row)
                                (cl-loop for cell in row for i from 0
                                         collect (draw cell depth offset nil (not value)
                                                       nil (and value (cl-oddp i)))))
                              children)
                      value graphical))
                    ('substack
                     (mapconcat (lambda (row) (draw row depth offset alphabet t))
                                children (draw '((literal "; ")) depth offset nil)))
                    ('annotation
                     (let* ((above (nth 3 node))
                            (below (nth 4 node))
                            (accent (prettytex--accent-label value))
                            (base (draw children depth offset alphabet t)))
                       (cond
                        ((and (equal value "stackrel") (equal base "=")
                              (equal above '((literal "?"))))
                         (draw '((symbol "≟")) depth offset nil))
                        ;; In a linear context such as a fraction or script,
                        ;; never move a horizontal bracket beside its base.
                        ((prettytex--vertical-annotation-p value)
                         (throw 'unsupported nil))
                        (accent
                         (or (and (zerop depth) (null alphabet) (wide value children base))
                             (concat (draw (list (list 'symbol accent)) depth offset nil)
                                     (wrap base depth offset))))
                        (t
                         (concat (if (cdr children) (wrap base depth offset) base)
                                 (when above (draw (list (list 'script ?^ above)) depth offset nil))
                                 (when below (draw (list (list 'script ?_ below)) depth offset nil)))))))
                    ('arrow
                     ;; Inside a paragraph or a script, keep the arrow on one line.
                     (let ((gap (and (eq prettytex-math-spacing 'compact) prettytex-relation-space))
                           (prettytex-relation-space ""))
                       (concat gap
                               (draw (list (list 'symbol (if (equal value "→") "⟶" "⟵")))
                                     depth offset nil)
                               (when children (draw (list (list 'script ?^ children)) depth offset nil))
                               (when (nth 3 node)
                                 (draw (list (list 'script ?_ (nth 3 node))) depth offset nil))
                               gap)))
                    ('sample
                     ;; Keep the two glyphs together.  Only the dollar is
                     ;; raised, and the relation spacing surrounds the pair.
                     (let ((gap (and (eq prettytex-math-spacing 'compact) prettytex-relation-space))
                           (prettytex-relation-space ""))
                       (concat gap
                               (draw (if graphical
                                         '((symbol "←") (script ?^ ((literal "$"))))
                                       (list (list 'symbol value)))
                                     depth offset alphabet)
                               gap)))
                    ('root
                     (let* ((degree (nth 3 node))
                            (sign (radical degree depth offset before))
                            (base (draw children depth offset alphabet t)))
                       (prettytex--require-visible base)
                       (or (and inline-bars (zerop depth) (null alphabet) (length= sign 1)
                                (prettytex--inline-stack (concat sign base) nil children sign))
                           (concat sign
                                   (cond
                                    ;; Only one row overline is available.
                                    ((and graphical
                                          (not (text-property-not-all
                                                0 (length base) 'prettytex-bar nil base)))
                                     (prettytex--overline base))
                                    ((and degree (not graphical) (length= base 1)
                                          (string-match-p (rx alnum) base)) base)
                                    (t (wrap base depth offset)))))))
                    ('fraction
                     (unless (and prettytex-fraction-style (null alphabet))
                       (throw 'unsupported nil))
                     (let* ((outer in-fraction)
                            (lower (nth 3 node))
                            (compact (and graphical (not outer) (zerop depth)
                                          (eq prettytex-fraction-style 'compact)
                                          (prettytex--compact-term-p children)
                                          (prettytex--compact-term-p lower)))
                            (ratio (progn
                                     (setq in-fraction t)
                                     (if compact
                                         (concat (draw children 1 0.32 nil)
                                                 (draw '((symbol "⁄")) 0 0 nil)
                                                 (draw lower 1 -0.16 nil))
                                       (concat (term children depth offset)
                                               (draw '((literal "/")) depth offset nil)
                                               (term lower depth offset))))))
                       (setq in-fraction outer)
                       (when (and inline-bars (zerop depth)
                                  (eq prettytex-fraction-style 'compact)
                                  (not (equal value "sfrac")))
                         (setq ratio (or (prettytex--inline-stack ratio children lower) ratio)))
                       ;; A following power or adjacent factor must not look
                       ;; like part of the denominator or a mixed number.
                       (if (and (or independent
                                    (and outer (prettytex--inline-fraction-p ratio)))
                                (prettytex--fraction-boundary-p before t)
                                (prettytex--fraction-boundary-p
                                 (if (memq (caar tail) '(gap tight)) (cadr tail) (car tail)) nil))
                           ratio
                         (let ((s (wrap ratio depth offset)))
                           (setq fence-top (car (get-text-property 0 'prettytex-inline-bounds s)))
                           s))))
                    ('binomial
                     ;; Use an explicit function name.  Protect commas inside
                     ;; either argument from becoming extra argument separators.
                     (let ((args (mapcar (lambda (nodes)
                                           (let ((s (draw nodes depth offset alphabet)))
                                             (if (string-search "," s)
                                                 (concat "(" s ")") s)))
                                         (list children (nth 3 node)))))
                       (concat (draw '((operator "binom") (literal "(")) depth offset nil)
                               (car args) (draw '((literal ", ")) depth offset nil)
                               (cadr args) (draw '((literal ")")) depth offset nil))))
                    ('accent
                     (let ((inner (draw children depth offset alphabet))
                           (mark (cdr (assoc value prettytex--accents))))
                       (cond
                        ((and graphical (equal value "underline"))
                         (add-face-text-property 0 (length inner) '(:underline t) nil inner)
                         inner)
                        ((and graphical (or (equal value "overline")
                                            (and (equal value "bar") (> (length inner) 1))))
                         (if (text-property-not-all 0 (length inner) 'prettytex-bar nil inner)
                             (concat (draw '((symbol "¯")) depth offset nil) (wrap inner depth offset))
                           (or (when (display-graphic-p)
                                 (when (eq prettytex--metric-candidate 'check)
                                   (setq prettytex--metric-candidate 'found))
                                 (prettytex-inline--overline inner))
                               (prettytex--overline inner))))
                        ((and (= (length inner) 1)
                              (or (and noninteractive (not graphical)) (char-displayable-p mark)))
                         (prettytex--compose-accent inner mark graphical))
                        (t (concat (draw (list (list 'symbol
                                                     (or (prettytex--accent-label value)
                                                         (if (equal value "underline") "_" "¯"))))
                                         depth offset nil)
                                   (wrap inner depth offset))))))
                    ('alphabet
                     (cond
                      ((equal value "mathnormal") (draw children depth offset nil))
                      ((and (member alphabet '("boldsymbol" "symbfit" "mathbf"))
                            (member value '("mathrm" "symup" "mathsf" "mathtt")))
                       (let ((s (draw children depth offset value)))
                         (add-face-text-property 0 (length s) 'bold nil s)
                         s))
                      ((not (equal value "mathscr"))
                       (draw children depth offset value))
                      (t
                       (let* ((inner (draw children depth offset "mathrm"))
                              (family prettytex-mathscr-font)
                              (entity (and graphical family
                                           (find-font (font-spec :family family))))
                              (font (and entity (open-font entity 18))))
                         (unless (and font (string-match-p "\\`[A-Za-z]+\\'" inner)
                                      (cl-every (lambda (c) (font-has-char-p font c)) inner))
                           (throw 'unsupported nil))
                         (add-face-text-property 0 (length inner)
                                                 (list :family family :slant 'normal) nil inner)
                         inner))))
                    ('script
                     (if consumed (progn (setq consumed nil) "")
                       (let ((inner (script node depth size offset alphabet)))
                         (cond
                          ((not graphical) (concat (string value) "{" inner "}"))
                          ((and prettytex-paired-scripts (zerop depth)
                                (eq (caar tail) 'script) (not (eq value (cadar tail)))
                                (display-graphic-p))
                           (when (eq prettytex--metric-candidate 'check)
                             (setq prettytex--metric-candidate 'found))
                           (let ((other (script (car tail) depth size offset alphabet)))
                             (setq consumed t)
                             (or (prettytex--pair-scripts inner other (eq value ?_))
                                 (when (or (assq 'script children)
                                           (assq 'script (nth 2 (car tail))))
                                   (if (eq value ?_)
                                       (prettytex--nested-pair inner other)
                                     (prettytex--nested-pair other inner)))
                                 (concat inner other))))
                          ((and previous-top (eq value ?^))
                           (prettytex-inline--raise-power inner previous-top))
                          (t inner)))))
                    (_
                     (let* ((roman (member alphabet '("mathrm" "symup")))
                            (italic (equal alphabet "mathit"))
                            ;; Preserve punctuation in text, names and tables.
                            (sign (and math-signs (eq kind 'literal) (length= value 1)
                                       (prettytex-inline--sign (aref value 0))))
                            ;; A pair of separate prime glyphs can occupy two
                            ;; full columns in a monospaced math face.
                            (primes (when (and (eq sign ?′) (equal (car tail) '(literal "'")))
                                      (cond ((and (equal (cadr tail) '(literal "'"))
                                                  (char-displayable-p ?‴))
                                             (setq skip-primes 2) "‴")
                                            ((char-displayable-p ?″)
                                             (setq skip-primes 1) "″"))))
                            ;; Avoid highlighting by nobreak-char-display in formulas.
                            (mu (and graphical (prettytex--space-mu value)))
                            (auto (and (eq kind 'gap) (eq prettytex-math-spacing 'tex)
                                       (not (eq children 'custom))))
                            (gap (when mu
                                   (unless space-unit
                                     (setq space-unit (prettytex--pass-space-unit))
                                     (when (eq prettytex--metric-candidate 'check)
                                       (setq prettytex--metric-candidate 'found)))
                                   (* mu space-unit (if auto prettytex-math-spacing-scale 1))))
                            ;; Use one blank per third of an em.  Splitting a
                            ;; 5mu gap in two would round its width twice.
                            (text (cond (gap (make-string (ceiling mu 6) ?\s))
                                        (primes (copy-sequence primes))
                                        ((and sign (char-displayable-p sign)) (string sign))
                                        ((and alphabet (not roman) (not italic))
                                         (concat (mapcar (lambda (c)
                                                           (prettytex--styled c alphabet))
                                                         value)))
                                        (t (copy-sequence value))))
                            (face (cond (gap 'fixed-pitch)
                                        ((and math-signs (eq kind 'literal)
                                              (or sign (member text '("+" "=" "<" ">"))))
                                         'prettytex-symbol-face)
                                        ((eq kind 'table-text) 'prettytex-table-face)
                                        ((and alphabet (not roman) (not italic))
                                         'prettytex-symbol-face)
                                        ((string-match-p "^[0-9]$" text)
                                         'prettytex-number-face)
                                        (roman 'prettytex-operator-face)
                                        ((and (or italic (not alphabet)) (eq kind 'variable))
                                         'prettytex-variable-face)
                                        ((eq kind 'symbol) 'prettytex-symbol-face)
                                        (t 'prettytex-operator-face))))
                       (when (and (or graphical (not noninteractive))
                                  (not (cl-every #'char-displayable-p text)))
                         (throw 'unsupported nil))
                       (when (and (eq prettytex-math-spacing 'compact)
                                  (not (string-empty-p prettytex-relation-space))
                                  (member text prettytex--spaced-relations))
                         (setq text (concat prettytex-relation-space text
                                            prettytex-relation-space)))
                       (when graphical
                         (setq face (list (list :height (float (* size prettytex-scale
                                                                  (if gap (/ gap (length text)) 1))))
                                          face))
                         (when (> depth 0)
                           (push 'prettytex-script-face (cdr face))
                           (put-text-property 0 (length text) 'display (list 'raise offset) text)))
                       (when (and (eq kind 'symbol) (eq children 'bold))
                         (setq face (cons 'bold (ensure-list face))))
                       (propertize text 'face face))))))
              nodes ""))))
      (when tree
        (if (eq context 'wrap)
            (prettytex--grid-model
             (if (eq (caar tree) 'grid-expression) (nth 2 (car tree)) tree)
             (lambda (seq &optional adjacent label spaced)
               (draw seq (if label 1 0) 0.0 nil (not adjacent) spaced))
             nil 'wrap #'wide)
          (draw tree 0 0.0 nil t)))))))

(provide 'prettytex-render)
;;; prettytex-render.el ends here
