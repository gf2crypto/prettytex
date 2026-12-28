;;; prettytex-table.el --- Lay out paragraph and numeric table cells -*- lexical-binding: t; -*-

;;; Commentary:
;; Work on freshly measured boxes only.  The same cached model can be
;; rendered in a terminal, at a different zoom, or in a narrower window.

;;; Code:
(require 'prettytex-parser)

(defvar prettytex--table-limit nil
  "Available line width in the units of the current grid measurement.")

(defun prettytex--table-size (length unit limit)
  (if (consp length) (round (* (cdr length) limit))
    (round (* length unit))))

(defun prettytex--table-single-text (box)
  "Return the text of a simple box, leaving nested grids intact."
  (when (and (length= (cdr box) 1) (length= (cadr box) 1))
    (cdar (cadr box))))

(defun prettytex--table-wrap (box width measure)
  "Break BOX at text spaces only.  Keep math, ties and long words intact."
  (when-let* (((> (car box) width))
              (text (prettytex--table-single-text box)))
    (let ((from 0) (scan 0) (widest 0) last lines)
      (cl-labels
          ((emit (to)
             (let ((line (substring text from to)))
               (setq widest (max widest (funcall measure line)))
               (push (list (cons 0 line)) lines)
               (setq from (1+ to)))))
        (while (setq scan (string-search " " text scan))
          (when (memq 'prettytex-table-face
                      (flatten-tree (get-text-property scan 'face text)))
            (when (and last (> (funcall measure (substring text from scan)) width))
              (emit last))
            (setq last scan))
          (cl-incf scan))
        (when (and last (> (funcall measure (substring text from)) width)) (emit last))
        (emit (length text)))
      (setcar box widest)
      (setcdr box (nreverse lines)))))

(defun prettytex--table-decimals (boxes i measure)
  "Reserve the largest fractional part to the right of each decimal point."
  (let ((tail 0) numbers)
    (dolist (row boxes)
      (when-let* ((box (nth i row))
                  (text (prettytex--table-single-text box))
                  ((string-match (rx bos (? (any "+-−")) (+ digit)
                                     (group (? (any ".,") (+ digit))) eos) text)))
        (let ((width (funcall measure (match-string 1 text))))
          (setq tail (max tail width))
          (push (cons box width) numbers))))
    (dolist (pair numbers) (cl-incf (caar pair) (- tail (cdr pair))))))

(defun prettytex--table-center-spans (boxes spans)
  "Place each natural-width heading at the midpoint of the covered rows."
  (let* ((rows (vconcat boxes))
         (heights (vconcat (mapcar (lambda (row)
                                     (cl-loop for box in row maximize (length (cdr box))))
                                   boxes))))
    (pcase-dolist (`(,r ,col ,count) spans)
      (let* ((cell (nthcdr col (aref rows r)))
             (box (car cell))
             (height (cl-loop for j from r below (+ r count) sum (aref heights j)))
             (offset (/ (1- height) 2)))
        (when (length= (cdr box) 1)
          (setcar cell (list 0 nil))
          (while (>= offset (aref heights r))
            (cl-decf offset (aref heights r))
            (cl-incf r))
          (let ((lines (make-list (aref heights r) nil)))
            (setf (nth offset lines) (cadr box)
                  (nth col (aref rows r)) (cons (car box) lines))))))))

(defun prettytex--table-columns (spec boxes widths unit measure overhead)
  "Reserve fixed widths, then share remaining space between X columns."
  (let* ((columns (prettytex--array-columns spec))
         (n (length columns))
         (target (prettytex--array-table-width spec))
         (limit (or prettytex--table-limit (* 76 unit)))
         (available (- (if target (min limit (prettytex--table-size target unit limit)) limit)
                       overhead))
         (overrides (prettytex--array-overrides spec))
         (spans (prettytex--array-row-spans spec))
         (flex 0) paragraphs)
    (dotimes (i n)
      (let ((length (get-text-property i 'prettytex-width columns)))
        (when (get-text-property i 'prettytex-decimal columns)
          (prettytex--table-decimals boxes i measure)
          (dolist (row boxes)
            (aset widths i (max (aref widths i) (car (nth i row))))))
        (when length
          (push i paragraphs)
          (if (eq length 'flex)
              (progn (cl-incf flex) (aset widths i 0))
            (aset widths i (max unit (prettytex--table-size length unit limit)))))
        (cl-decf available (aref widths i))))
    (dolist (i paragraphs)
      (let ((width (if (zerop (aref widths i)) (max unit (/ available flex)) (aref widths i))))
        (aset widths i width)
        (cl-loop for row in boxes for r from 0
                 for local = (and overrides (gethash r overrides))
                 for box = (nth i row)
                 unless (and local (> (aref (prettytex--array-row-sizes local) i) 1))
                 do (unless (cl-find-if (lambda (s) (and (= r (car s)) (= i (cadr s)))) spans)
                      (prettytex--table-wrap box width measure))
                 (aset widths i (max (aref widths i) (car box))))))
    (when spans (prettytex--table-center-spans boxes spans))))

(provide 'prettytex-table)
;;; prettytex-table.el ends here
