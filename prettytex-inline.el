;;; prettytex-inline.el --- Inline fractions with measured operands -*- lexical-binding: t; -*-

;;; Commentary:
;; One static Emacs composition uses one font.  Place each glyph relative
;; to the enclosing fraction bar.  If no exact composition exists, retain
;; the ordinary slash and the separately styled operands.

;;; Code:
(require 'cl-lib)
(declare-function prettytex--inline-chars "prettytex-render" (nodes &optional spaced))
(defvar prettytex-paired-scripts)
(defvar prettytex-subscript-lower)
(defvar prettytex-superscript-raise)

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

(defun prettytex-inline--operand (nodes font height &optional stroke depth)
  "Place an operand with its scripts and any inner fractions.
STROKE is the extender shared by all bars.  DEPTH counts enclosing bars."
  (unless (<= 1 (length nodes) 12) (throw 'no-fit nil))
  (let ((x 0) entries previous)
    (while nodes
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
            (unless (and text (<= (length text) 3)) (throw 'no-fit nil))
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

(defun prettytex-inline--fraction (above below stroke height &optional inner)
  "Center ABOVE and BELOW around a bar made of overlapping STROKE glyphs."
  (let* ((gap (max 1 (round (* height 0.075))))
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
     (nconc (cl-loop for x from 0 below width by unit
                     collect (list stroke (min x (- width unit)) 0))
            ;; Grow outwards from the bar so a tall script can serve as
            ;; the reference for the next glyph, even in the denominator.
            (cl-stable-sort
             (prettytex-inline--move above (/ (- width (prettytex-inline--box-width above)) 2) top)
             #'< :key (lambda (p) (- (nth 2 p) (aref (car p) 8))))
            (cl-stable-sort
             (prettytex-inline--move below (/ (- width (prettytex-inline--box-width below)) 2) bottom)
             #'> :key (lambda (p) (+ (nth 2 p) (aref (car p) 7))))))))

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

(defun prettytex-inline--ratio (upper lower font height)
  "Measure a scripted or nested ratio, returning nil for a linear fallback."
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
            (prettytex-inline--rules box height)))))))

(provide 'prettytex-inline)
;;; prettytex-inline.el ends here
