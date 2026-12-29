;;; prettytex-inline.el --- Measured mathematical compositions -*- lexical-binding: t; -*-

;;; Commentary:
;; One static Emacs composition uses one font.  Measure the ink of each
;; glyph before placing it in a fraction, accent or matrix column.
;; If no exact composition exists, keep the ordinary layout.

;;; Code:
(require 'cl-lib)
(declare-function prettytex--inline-chars "prettytex-render" (nodes &optional spaced))
(declare-function prettytex--space-list "prettytex-render" (nodes script &optional aligned))
(defvar prettytex-math-spacing-scale)
(defvar prettytex-paired-scripts)
(defvar prettytex-subscript-lower)
(defvar prettytex-superscript-raise)

(defvar prettytex--pass-metrics nil
  "Temporary metrics for one fontification or refit pass in one buffer.
The car identifies the buffer.  Allocate the table only on first use.")

(defun prettytex--pass-cache ()
  (when (eq (car prettytex--pass-metrics) (current-buffer))
    (or (cdr prettytex--pass-metrics)
        (setcdr prettytex--pass-metrics (make-hash-table :test #'equal)))))

(defun prettytex--math-font (face)
  "Resolve the math italic probe for FACE once per pass.
The full face includes the current size and any nested scaling."
  (let ((cache (prettytex--pass-cache)))
    (or (and cache (gethash face cache))
        (let ((font (font-at 0 nil (propertize "𝑥" 'face face))))
          (when (and font cache) (puthash face font cache))
          font))))

;; Each entry is (GLYPH X Y).  Y is measured upwards from the baseline.
;; TOP and BOTTOM are signed coordinates of the ink, not line heights.
(cl-defstruct (prettytex-inline--box (:constructor prettytex-inline--make))
  width top bottom entries)

(defun prettytex-inline--box (width entries)
  (prettytex-inline--make
   :width width :entries entries
   :top (cl-loop for (g _ y) in entries maximize (+ y (aref g 7)))
   :bottom (cl-loop for (g _ y) in entries minimize (- y (aref g 8)))))

(defun prettytex-inline--move (box dx dy)
  (cl-loop for (g x y) in (prettytex-inline--box-entries box)
           collect (list g (+ x dx) (+ y dy))))

(defun prettytex-inline--run (font chars &optional small)
  "Measure CHARS in FONT, preferring small figures for script digits."
  (unless (and chars (> (length chars) 0)) (throw 'no-fit nil))
  (let* ((digits (and small (string-match-p "\\`[0-9]+\\'" chars)))
         (text (if digits
                   (concat (mapcar (lambda (c) (aref "⁰¹²³⁴⁵⁶⁷⁸⁹" (- c ?0))) chars))
                 chars))
         (glyphs (font-get-glyphs font 0 (length text) text))
         (x 0) entries)
    (cl-loop for g across glyphs do
             (unless (and g (> (aref g 4) 0)) (throw 'no-fit nil))
             (push (list g x 0) entries)
             (cl-incf x (aref g 4)))
    (prettytex-inline--box x (nreverse entries))))

(defun prettytex-inline--operand (nodes font height &optional stroke depth display)
  "Place an operand with its scripts and any inner fractions.
STROKE is the extender shared by all bars.  DEPTH counts enclosing bars.
DISPLAY enables ordinary binary operator spacing in full-size operands."
  (unless (<= 1 (length nodes) 12) (throw 'no-fit nil))
  (when display (setq nodes (prettytex--space-list nodes nil)))
  (let ((x 0) entries previous)
    (while nodes
      (when (and display (eq (caar nodes) 'gap))
        (unless (and (equal (pop nodes) '(gap " ")) nodes) (throw 'no-fit nil))
        (cl-incf x (round (* (/ 4.0 18) (font-get font :size) prettytex-math-spacing-scale))))
      (let* ((atom (pop nodes))
             (base
              (if (eq (car atom) 'fraction)
                  (progn
                    ;; Keep the linear renderer's grouping near a factor,
                    ;; a power, or an explicitly slanted fraction.
                    (unless (and stroke (< depth 3) (not (equal (cadr atom) "sfrac"))
                                 (not (nth 4 atom))
                                 (or (not previous) (member (cadr previous) '("+" "-" "±" "(")))
                                 (or (not nodes) (member (cadar nodes) '("+" "-" "±" ")"))))
                      (throw 'no-fit nil))
                    (prettytex-inline--fraction
                     (prettytex-inline--operand (nth 2 atom) font height stroke (1+ depth))
                     (prettytex-inline--operand (nth 3 atom) font height stroke (1+ depth))
                     stroke height t))
                (prettytex-inline--run font (prettytex--inline-chars (list atom)))))
             lo hi)
        (setq previous atom)
        (setq entries (nconc entries (prettytex-inline--move base x 0)))
        (cl-incf x (prettytex-inline--box-width base))
        (while (eq (caar nodes) 'script)
          (let* ((node (pop nodes))
                 (text (prettytex--inline-chars (nth 2 node))))
            ;; At full size only small figures have a distinct script size.
            (unless (and text (<= (length text) 3)
                         (or (not display) (string-match-p (rx bos (+ (in "0-9")) eos) text)))
              (throw 'no-fit nil))
            (if (eq (cadr node) ?_)
                (if lo (throw 'no-fit nil) (setq lo text))
              (if hi (throw 'no-fit nil) (setq hi text)))))
        (when (or lo hi)
          (when (and lo hi (not prettytex-paired-scripts)) (throw 'no-fit nil))
          (let ((drop (max 1 (round (* height prettytex-subscript-lower))))
                (rise (max 1 (round (* height prettytex-superscript-raise))))
                (width 0))
            (when lo
              (let* ((box (prettytex-inline--run font lo t))
                     ;; A descender (j, y) must not cancel the baseline
                     ;; shift.  Small figures already sit above the line.
                     (dy (- (- drop) (max 0 (prettytex-inline--box-bottom box)))))
                (setq width (prettytex-inline--box-width box)
                      rise (max rise (+ dy (prettytex-inline--box-top box)
                                        (max 1 (round (* height 0.08)))))
                      entries (nconc entries (prettytex-inline--move box x dy)))))
            (when hi
              (let* ((box (prettytex-inline--run font hi t))
                     (dy (- rise (prettytex-inline--box-bottom box))))
                (setq width (max width (prettytex-inline--box-width box))
                      entries (nconc entries (prettytex-inline--move box x dy)))))
            (cl-incf x width)))
        (when (> x (* 4 height)) (throw 'no-fit nil))))
    (prettytex-inline--box x entries)))

(defun prettytex-inline--bar (stroke left right y)
  "Overlap adjacent segments by one pixel to avoid seams at high zoom."
  (let* ((unit (aref stroke 4)) (last (- right unit)))
    (nconc (cl-loop for x from left below last by (max 1 (1- unit))
                    collect (list stroke x y))
           (list (list stroke last y)))))

(defun prettytex-inline--fraction (above below stroke height &optional inner display)
  "Center ABOVE and BELOW around a bar made of overlapping STROKE glyphs.
Leave more clearance in DISPLAY than in a paragraph or an INNER fraction."
  (let* ((gap (max 1 (round (* height (if display 0.135 0.075)))))
         (unit (aref stroke 4))
         ;; A fraction over another fraction needs a visibly longer
         ;; principal bar even when all four operands are single digits.
         (pad (cond (inner (max 1 (/ gap 2)))
                    ((and (cl-find stroke (prettytex-inline--box-entries above) :key #'car)
                          (cl-find stroke (prettytex-inline--box-entries below) :key #'car))
                     (* 2 gap))
                    (t gap)))
         (width (max unit (+ (* 2 pad) (max (prettytex-inline--box-width above)
                                           (prettytex-inline--box-width below)))))
         (top (- (+ (aref stroke 7) gap) (prettytex-inline--box-bottom above)))
         (bottom (- (+ (aref stroke 8) gap (prettytex-inline--box-top below)))))
    (unless (and (> unit 0) (<= (aref stroke 5) 0) (>= (aref stroke 6) unit))
      (throw 'no-fit nil))
    (prettytex-inline--box
     width
     (nconc (if display (prettytex-inline--bar stroke 0 width 0)
              (cl-loop for x from 0 below width by unit
                       collect (list stroke (min x (- width unit)) 0)))
            ;; Grow outwards from the bar so a tall script can serve as
            ;; the reference for the next glyph, even in the denominator.
            (cl-stable-sort
             (prettytex-inline--move above (/ (- width (prettytex-inline--box-width above)) 2) top)
             #'< :key (lambda (p) (- (nth 2 p) (aref (car p) 8))))
            (cl-stable-sort
             (prettytex-inline--move below (/ (- width (prettytex-inline--box-width below)) 2) bottom)
             #'> :key (lambda (p) (+ (nth 2 p) (aref (car p) 7))))))))

(defun prettytex-inline--radical (base font stroke height)
  "Cover the ink of BASE using a radical foot, vertical extender and bar."
  (let* ((pieces (font-get-glyphs font 0 2 "⎷⏐"))
         (foot (aref pieces 0)) (stem (aref pieces 1))
         (gap (max 2 (round (* height 0.1))))
         (bottom (- (prettytex-inline--box-bottom base) gap))
         (unit (aref stroke 4)))
    (unless (and foot stem (> unit 0) (<= (aref stroke 5) 0) (>= (aref stroke 6) unit))
      (throw 'no-fit nil))
    (let* ((x (1- (aref foot 6)))
           (left (+ x gap 1))
           (width (max (+ x unit) (+ left (prettytex-inline--box-width base) gap)))
           (y (+ bottom (aref foot 8)))
           (joint (+ y (aref foot 7)))
           (top (max joint (+ gap (prettytex-inline--box-top base))))
           (step (1- (+ (aref stem 7) (aref stem 8))))
           (dx (- x (/ (+ (aref stem 5) (aref stem 6)) 2)))
           (entries (list (list foot 0 y))))
      (unless (and (> step 1) (>= dx 0)) (throw 'no-fit nil))
      (when (> top joint)
        ;; Overlap by one pixel at both ends of each extender.
        (cl-loop for edge downfrom (1+ top) above joint by step
                 do (push (list stem dx (- edge (aref stem 7))) entries)))
      (prettytex-inline--box
       width (nconc entries (prettytex-inline--bar stroke x width (+ top (aref stroke 8)))
                    (prettytex-inline--move base left 0))))))

(defun prettytex-inline--display-box (node font height stroke)
  "Measure one centered display fraction, optionally combined with a root."
  (cl-labels
      ((flat (nodes)
         ;; Parenthesized operands need the ordinary delimiter checks.
         (when (cl-some (lambda (item) (member (cadr item) '("(" ")"))) nodes)
           (throw 'no-fit nil))
         (prettytex-inline--operand nodes font height nil nil t))
       (root (item base)
         (when (nth 3 item) (throw 'no-fit nil))
         (prettytex-inline--radical base font stroke height))
       (term (nodes)
         (if (and (length= nodes 1) (eq (caar nodes) 'root))
             (root (car nodes) (flat (nth 2 (car nodes))))
           (flat nodes)))
       (ratio (item)
         (unless (and (eq (car item) 'fraction) (member (cadr item) '("frac" "dfrac"))
                      (null (nth 4 item)))
           (throw 'no-fit nil))
         (prettytex-inline--fraction (term (nth 2 item)) (term (nth 3 item)) stroke height nil t)))
    (if (eq (car node) 'root)
        (let ((body (nth 2 node)))
          (unless (length= body 1) (throw 'no-fit nil))
          (root node (ratio (car body))))
      (ratio node))))

(defun prettytex-inline--anchor (target global local height)
  "Find reference points that place TARGET exactly on one axis.
Emacs truncates offsets in units of 1/256 of the font height."
  (let (a b delta)
    (dotimes (i (length global))
      (dotimes (j (length local))
        (let ((d (- (+ target (aref local j)) (aref global i))))
          (when (or (null delta) (< (abs d) (abs delta)))
            (setq a i b j delta d)))))
    (let ((units (ceiling (* 256 (abs delta)) height)))
      (unless (and (<= units 100) (= (/ (* units height) 256) (abs delta)))
        (throw 'no-fit nil))
      (list a b (if (< delta 0) (- units) units)))))

(defun prettytex-inline--rules (box height)
  "Encode BOX in native composition rules, starting at its bar."
  (let* ((entries (prettytex-inline--box-entries box))
         (first (caar entries))
         (width (aref first 4)) (top (aref first 7)) (bottom (- (aref first 8)))
         (rules (list (aref first 2))))
    (dolist (entry (cdr entries))
      (pcase-let* ((`(,g ,x ,y) entry)
                   (w (aref g 4)) (d (aref g 8)) (h (+ (aref g 7) d))
                   (`(,gx ,lx ,dx)
                    (prettytex-inline--anchor x (vector 0 (/ width 2) width)
                                              (vector 0 (/ w 2) w) height))
                   (`(,gy ,ly ,dy)
                    (prettytex-inline--anchor
                     (- y d) (vector top 0 bottom (/ (+ top bottom) 2))
                     (vector h d 0 (/ h 2)) height)))
        ;; Reference codes are row-major (top, baseline, bottom, centre).
        (push (list (+ gx (* 3 gy)) (+ lx (* 3 ly)) dx dy) rules)
        (push (aref g 2) rules)
        (setq width (max width (+ x w))
              top (max top (+ y (aref g 7)))
              bottom (min bottom (- y d)))))
    (vconcat (nreverse rules))))

(defun prettytex-inline--display-ratio (node scale)
  "Fit NODE on one baseline at full size, or return nil for grid layout."
  (catch 'no-fit
    (let ((face (list (list :height (float scale)) 'prettytex-symbol-face)))
      (when-let* ((font (prettytex--math-font face))
                  (family (font-get font :family))
                  (info (font-info font))
                  (height (aref info 3)) ((>= height 4))
                  (stroke (aref (font-get-glyphs font 0 1 "⎯") 0))
                  (box (prettytex-inline--display-box node font height stroke))
                  (entries (prettytex-inline--box-entries box))
                  ((<= (length entries) 64))
                  (space (aref (font-get-glyphs font 0 1 " ") 0)))
        ;; Grow from the baseline outwards, then from left to right.
        ;; A radical foot below the line can exceed the 100/256 offset
        ;; limit if only the fraction bar is available as an anchor.
        (let ((step (/ height 3)))
          (setf (prettytex-inline--box-entries box)
                (append (list (list space 0 0))
                        (when (< (prettytex-inline--box-bottom box) (- step))
                          (list (list space 0 (- step))))
                        (when (> (prettytex-inline--box-top box) step)
                          (list (list space 0 step)))
                        (cl-stable-sort entries #'< :key #'cadr))))
        (let ((s (propertize (if (eq (car node) 'root) "√" "⁄")
                             'face (cons (list :family (format "%s" family)) face)
                             'prettytex-display-ratio t
                             'prettytex-inline-bounds (cons (prettytex-inline--box-top box)
                                                           (prettytex-inline--box-bottom box)))))
          (compose-string s 0 1 (prettytex-inline--rules box height)))))))

(defun prettytex-inline--overline (text)
  "Attach a bar to the ink of a short uniform TEXT, including a shifted script."
  (catch 'no-fit
    (when-let* (((<= 1 (length text) 12))
                ((string-match-p (rx bos (+ alnum) eos) text))
                ((not (text-property-not-all 0 (length text) 'composition nil text)))
                ((cl-loop for i from 1 below (length text)
                          always (and (equal (get-text-property i 'face text)
                                             (get-text-property 0 'face text))
                                      (equal (get-text-property i 'display text)
                                             (get-text-property 0 'display text)))))
                (font (font-at 0 nil text))
                (info (font-info font))
                (height (aref info 3))
                ((> height 0))
                (base (prettytex-inline--run font text))
                (width (prettytex-inline--box-width base))
                (bar (cl-find-if (lambda (g) (and g (<= 2 (aref g 4) (+ width 3))))
                                 (font-get-glyphs font 0 2 "‾¯")))
                (advance (aref bar 4))
                (span (- (aref bar 6) (aref bar 5)))
                ((> span 1)))
      (let* ((gap (max 1 (round (* 0.075 height))))
             (top (+ (prettytex-inline--box-top base) gap))
             (last (max 0 (- width advance)))
             (step (min (1- span) advance))
             (segments (cl-loop for x from 0 below last by step collect x))
             (entries (mapcar (lambda (x) (list bar x (+ top (aref bar 8))))
                              (append segments (list last))))
             (box (prettytex-inline--box width (append (prettytex-inline--box-entries base)
                                                       entries))))
        ;; Distinct but equal raise lists interrupt a multi-letter composition.
        (set-text-properties 0 (length text) (text-properties-at 0 text) text)
        (compose-string text 0 (length text) (prettytex-inline--rules box height))
        (put-text-property 0 (length text) 'prettytex-bar t text)
        text))))

(defun prettytex-inline--ratio (upper lower font height)
  "Return (RULES TOP . BOTTOM) for a ratio, or nil for a linear fallback."
  (catch 'no-fit
    (let ((stroke (aref (font-get-glyphs font 0 1 "⎯") 0)))
      (when stroke
        (let ((box (prettytex-inline--fraction
                    (prettytex-inline--operand upper font height stroke 1)
                    (prettytex-inline--operand lower font height stroke 1)
                    stroke height)))
          (when (and (<= (length (prettytex-inline--box-entries box)) 64)
                     (<= (- (prettytex-inline--box-top box) (prettytex-inline--box-bottom box))
                         (* 4 height)))
            (cons (prettytex-inline--rules box height)
                  (cons (prettytex-inline--box-top box) (prettytex-inline--box-bottom box)))))))))

(defun prettytex-inline--bounds (text)
  "Return the highest and lowest measured edges of TEXT."
  (let ((pos 0) top bottom)
    (while (< pos (length text))
      (when-let* ((bounds (get-text-property pos 'prettytex-inline-bounds text)))
        (setq top (max (or top 0) (car bounds))
              bottom (min (or bottom 0) (cdr bounds))))
      (setq pos (next-single-property-change pos 'prettytex-inline-bounds text (length text))))
    (when top (cons top bottom))))

(defun prettytex-inline--side (char pieces face bounds)
  "Fit the top and bottom of PIECES around BOUNDS for delimiter CHAR.
Keep a blank at the text baseline.  Additional blank anchors let the
joint move towards the numerator or denominator of an asymmetric ratio."
  (let* ((brace (length= pieces 4))
         (chars (string ?\s (aref pieces 0) (aref pieces (min 2 (1- (length pieces))))))
         (chars (if brace (concat chars (substring pieces 3)) chars))
         (span (- (car bounds) (cdr bounds))))
    (cl-labels
        ((measure (style)
           (when-let* ((font (prettytex--math-font style))
                       (family (font-get font :family))
                       (info (font-info font))
                       (glyphs (font-get-glyphs font 0 (length chars) chars))
                       ((cl-every (lambda (g) (and g (> (aref g 4) 0))) glyphs)))
             (list (format "%s" family) (aref info 3) glyphs)))
         (height (g) (+ (aref g 7) (aref g 8))))
      (when-let* ((probe (measure face))
                  (sample (nth 2 probe))
                  (unit (+ (height (aref sample 1)) (height (aref sample 2))
                           (if brace (height (aref sample 3)) 0)))
                  ((> unit 0))
                  (factor (/ (+ span (if brace 6.0 3.0)) unit))
                  (style (cons (list :height factor) face))
                  (actual (measure style))
                  (h (nth 1 actual))
                  (glyphs (nth 2 actual))
                  (space (aref glyphs 0)) (upper (aref glyphs 1)) (lower (aref glyphs 2))
                  (width (aref upper 4))
                  ((and (>= h 4) (= width (aref lower 4)) (>= width (aref space 4))
                        (>= (+ (height upper) (height lower) (if brace (height (aref glyphs 3)) 0)) span))))
        (let* ((middle (and brace (aref glyphs 3)))
               (y1 (- (car bounds) (aref upper 7)))
               (y2 (+ (cdr bounds) (aref lower 8)))
               (seam (- (car bounds) (height upper)))
               (step (max 1 (/ h 3)))
               (entries (list (list space 0 0))))
          (if middle
              (push (list middle 0 (- (/ (+ (car bounds) (cdr bounds)) 2)
                                      (/ (- (aref middle 7) (aref middle 8)) 2))) entries)
            (cl-loop for distance from step below (abs seam) by step
                     do (push (list space 0 (if (< seam 0) (- distance) distance)) entries)))
          (push (list upper 0 y1) entries)
          (push (list lower 0 y2) entries)
          (let ((rules (prettytex-inline--rules (prettytex-inline--box width (nreverse entries)) h))
                (s (propertize (string char) 'face (cons (list :family (car actual)) style)
                               'prettytex-inline-bounds bounds 'prettytex-inline-fence t)))
            (compose-string s 0 1 rules)))))))

(defun prettytex-inline--sign (char)
  "Return the mathematical glyph for ASCII CHAR, if it has one."
  (pcase char (?- ?−) (?* ?∗) (?' ?′)))

(defun prettytex-inline--matrix-cell (nodes font height)
  "Measure simple matrix NODES in FONT, keeping the script baseline."
  (when nodes
    (unless (<= (length nodes) 12) (throw 'no-fit nil))
    (cond
     ((not (assq 'script nodes))
      (prettytex-inline--run
       font (mapconcat
             (lambda (node)
               (pcase (car node)
                 ('variable (or (prettytex--inline-chars (list node)) (throw 'no-fit nil)))
                 ((or 'literal 'symbol 'gap)
                  (unless (and (length= (cadr node) 1) (not (nth 2 node)))
                    (throw 'no-fit nil))
                  (let ((sign (prettytex-inline--sign (aref (cadr node) 0))))
                    (if sign (string sign) (cadr node))))
                 (_ (throw 'no-fit nil))))
             nodes "")))
     ;; A comma or full stop after a power stays at the cell baseline.
     ((member (car (last nodes)) '((literal ",") (literal ".") (literal ";")))
      (let* ((body (prettytex-inline--operand (butlast nodes) font height))
             (mark (prettytex-inline--run font (cadar (last nodes))))
             (w (prettytex-inline--box-width body)))
        (prettytex-inline--box (+ w (prettytex-inline--box-width mark))
                               (append (prettytex-inline--box-entries body)
                                       (prettytex-inline--move mark w 0)))))
     (t (prettytex-inline--operand nodes font height)))))

(defun prettytex-inline--matrix-column (cells align pitch face space height)
  "Stack CELLS at PITCH pixels on a shared axis in FACE."
  (let* ((width (cl-loop for cell in cells when cell
                         maximize (prettytex-inline--box-width cell)))
         (mid (/ (1- (length cells)) 2.0))
         (entries (list (list space 0 0))))
    (unless width (throw 'no-fit nil))
    ;; Build from the axis outwards.  Blank anchors keep the vertical
    ;; distances within Emacs's 100/256 font-height offset limit.
    (dolist (i (sort (number-sequence 0 (1- (length cells)))
                     (lambda (a b) (< (abs (- mid a)) (abs (- mid b))))))
      (when-let* ((cell (nth i cells)))
        (let* ((extra (- width (prettytex-inline--box-width cell)))
               (x (pcase align ('right extra) ('center (/ extra 2)) (_ 0)))
               (y (round (* (- mid i) pitch)))
               (step (max 1 (/ height 3))))
          (setq entries
                (nconc entries
                       (cl-loop for d from step below (abs y) by step
                                collect (list space 0 (if (< y 0) (- d) d)))
                       ;; A gap contributes width only.  Keep it at the
                       ;; baseline even when the row is too far from the
                       ;; preceding glyph's top for a vertical offset.
                       (cl-loop for (g dx dy) in (prettytex-inline--box-entries cell)
                                collect (list g (+ x dx)
                                              (if (= (aref g 7) (aref g 8) 0)
                                                  0 (+ y dy)))))))))
    (when (> (length entries) 64) (throw 'no-fit nil))
    (let* ((box (prettytex-inline--box width entries))
           (s (propertize (mapconcat (lambda (cell)
                                       (when cell
                                         (concat (mapcar (lambda (item) (aref (car item) 2))
                                                         (prettytex-inline--box-entries cell)))))
                                     cells " ")
                          'face face 'prettytex-matrix t)))
      (compose-string s 0 (length s) (prettytex-inline--rules box height)))))

(defun prettytex-inline--matrix (rows style fences scale)
  "Compose short ROWS column by column, or return nil for ordinary grid layout."
  (catch 'no-fit
    (when-let* (((<= 2 (length rows) 4))
                (n (length (car rows)))
                ((and (<= 1 n 6) (cl-every (lambda (r) (length= r n)) rows)))
                (face (list (list :height (float scale)) 'prettytex-symbol-face))
                (font (prettytex--math-font face))
                (family (font-get font :family))
                (info (font-info font))
                (height (aref info 3))
                ((>= height 4))
                (space (aref (font-get-glyphs font 0 1 " ") 0))
                (equals (aref (font-get-glyphs font 0 1 "=") 0)))
      (let* ((face (cons (list :family (format "%s" family)) face))
             (cells (mapcar (lambda (row)
                              (mapcar (lambda (cell)
                                        (prettytex-inline--matrix-cell cell font height))
                                      row)) rows))
             (em (font-get font :size))
             (axis (/ (- (aref equals 7) (aref equals 8)) 2))
             (boxes (cl-loop for row in cells append (remq nil row)))
             (top (or (cl-loop for box in boxes maximize (prettytex-inline--box-top box))
                      (throw 'no-fit nil)))
             (bottom (cl-loop for box in boxes minimize (prettytex-inline--box-bottom box)))
             (gap (max 1 (round (* em 0.18))))
             (pitch (max (round (* em 1.15)) (+ (- top bottom) gap)))
             (half (+ (ceiling (* (1- (length rows)) pitch) 2)
                      (max (/ pitch 2) (+ (/ gap 2) (max (- top axis) (- axis bottom))))))
             (bounds (cons (+ axis half) (- axis half)))
             (pair (car fences))
             (parts nil))
        (cl-loop for col from 0 below n do
                 (when (> col 0)
                   (push (propertize (cond ((eq style 'matrix) "  ")
                                           ((eq style 'cases) "    ")
                                           ((cl-oddp col) "") (t "    "))
                                     'face face) parts))
                 (push (prettytex-inline--matrix-column
                        (mapcar (lambda (row) (nth col row)) cells)
                        (cond ((eq style 'matrix) 'center)
                              ((and (null style) (cl-evenp col)) 'right))
                        pitch face space height) parts))
        (let ((left (prettytex-inline--side (aref pair 0) (nth 1 fences) face bounds))
              (right (when (nth 2 fences)
                       (prettytex-inline--side (aref pair 1) (nth 2 fences) face bounds))))
          (when (and left (or right (not (nth 2 fences))))
            (concat left (apply #'concat (nreverse parts)) right)))))))

(defun prettytex-inline--enclose (spec text scale)
  "Return TEXT between two matching measured sides of SPEC, or nil."
  (when-let* ((bounds (prettytex-inline--bounds text))
              (pair (car spec))
              ((member pair '("()" "[]" "||" "‖‖"))))
    (catch 'no-fit
      (let ((face (list (list :height (float scale)) 'prettytex-symbol-face))
            (edges (cons (+ 2 (car bounds)) (- (cdr bounds) 2))))
        (when-let* ((left (prettytex-inline--side (aref pair 0) (nth 1 spec) face edges))
                    (right (prettytex-inline--side (aref pair 1) (nth 2 spec) face edges)))
          (concat left text right))))))

(defun prettytex-inline--raise-power (text top)
  "Align a simple power TEXT with the upper end TOP of a tall fence."
  (when-let* ((top) ((> (length text) 0))
              (display (get-text-property 0 'display text))
              ((eq (car-safe display) 'raise))
              ;; Each atom of 1/2 has a separately allocated raise spec.
              ((cl-loop for i from 1 below (length text)
                        always (equal display (get-text-property i 'display text))))
              (font (font-at 0 nil text))
              (info (font-info font))
              ((> (aref info 3) 0)))
    (let ((rise (/ (- top (* 0.8 (aref info 8))) (aref info 3))))
      (when (> rise (cadr display))
        (put-text-property 0 (length text) 'display (list 'raise rise) text))))
  text)

(provide 'prettytex-inline)
;;; prettytex-inline.el ends here
