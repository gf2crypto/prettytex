;;; prettytex-wide.el --- Wide mathematical accents in one line -*- lexical-binding: t; -*-

;;; Commentary:
;; Wide hats and tildes are alternate glyphs, not Unicode characters.
;; Read only the horizontal variants of the selected local OpenType font.
;; Use the native Emacs glyph-string interface for both variants and arrows.

;;; Code:
(require 'cl-lib)
(require 'composite)
(require 'prettytex-inline)
(require 'subr-x)
(declare-function prettytex--styled "prettytex-render" (char alphabet))

(defconst prettytex-wide--marks
  '(("widehat" . ?ˆ) ("widetilde" . ?˜) ("overrightarrow" . ?⟶)
    ("overleftarrow" . ?⟵) ("overleftrightarrow" . ?⟷)))

(defvar prettytex-wide--fonts (make-hash-table :test #'equal))
(defvar-local prettytex-wide--table nil)
(defvar-local prettytex-wide--was-local nil)

(defun prettytex-wide--file (font)
  "Find a local file for FONT, including NS fonts without a filename."
  (let ((file (aref (font-info font) 12)))
    (cond
     ((and (stringp file) (file-name-absolute-p file) (not (file-remote-p file))) file)
     ((eq system-type 'darwin)
      (let ((name (replace-regexp-in-string " " "" (format "%s" (font-get font :family)))))
        (when (string-match-p (rx bos (+ (in "a-zA-Z0-9_-")) eos) name)
          (locate-file name '("~/Library/Fonts/" "/Library/Fonts/"
                              "/System/Library/Fonts/Supplemental/" "/System/Library/Fonts/")
                       '(".otf" "-Regular.otf" ".ttf" "-Regular.ttf"))))))))

(defun prettytex-wide--read-variants (data ids)
  "Read horizontal variants for glyph IDS from an unibyte SFNT string DATA.
Return pairs of glyph code and advance in ems.  Reject invalid offsets,
collections and variants without an independent horizontal advance."
  (catch 'invalid
    (cl-labels
        ((check (ok) (unless ok (throw 'invalid nil)))
         (u16 (i)
           (check (<= 0 i (- (length data) 2)))
           (+ (ash (aref data i) 8) (aref data (1+ i))))
         (u32 (i) (+ (ash (u16 i) 16) (u16 (+ i 2))))
         (table (tag)
           (or (cl-loop for i from 12 by 16 repeat (u16 4)
                        when (equal (substring data i (+ i 4)) tag)
                        return (u32 (+ i 8)))
               (throw 'invalid nil)))
         (coverage (offset id)
           (let ((count (u16 (+ offset 2))))
             (check (< count 4096))
             (pcase (u16 offset)
               (1 (cl-loop for i below count
                           when (= id (u16 (+ offset 4 (* 2 i)))) return i))
               (2 (cl-loop for p from (+ offset 4) by 6 repeat count
                           when (<= (u16 p) id (u16 (+ p 2)))
                           return (+ (u16 (+ p 4)) (- id (u16 p)))))))))
      (check (and (memql (u32 0) '(#x4f54544f #x00010000)) (<= (u16 4) 256)
                  (<= (+ 12 (* 16 (u16 4))) (length data))))
      (let* ((em (u16 (+ (table "head") 18)))
             (limit (u16 (+ (table "maxp") 4)))
             (metrics (table "hmtx"))
             (n (u16 (+ (table "hhea") 34)))
             (math (table "MATH"))
             (variants (+ math (u16 (+ math 8))))
             (cover (+ variants (u16 (+ variants 4))))
             (vertical (u16 (+ variants 6)))
             (horizontal (u16 (+ variants 8))))
        (check (and (<= 16 em 16384) (<= 1 n limit) (= (u16 math) 1)
                    (> variants math) (> cover variants)))
        (mapcar
         (lambda (id)
           (when-let* ((index (coverage cover id)) ((< index horizontal))
                       (offset (u16 (+ variants 10 (* 2 (+ vertical index)))))
                       (start (+ variants offset)) (count (u16 (+ start 2))))
             (check (and (> offset 0) (<= count 128)))
             (cl-loop for p from (+ start 4) by 4 repeat count
                      for code = (u16 p) for width = (u16 (+ p 2))
                      when (and (< 0 code n) (/= id code) (< 0 width (* 8 em))
                                (<= (abs (- width (u16 (+ metrics (* 4 code))))) (/ em 10)))
                      collect (cons code (/ (float width) em)))))
         ids)))))

(defun prettytex-wide--key (font)
  "Match font instances opened separately for the probe and for display."
  (let ((marks (font-get-glyphs font 0 2 "\u0302\u0303")))
    (and (cl-every #'identity marks)
         (list (font-get font :family) (font-get font :weight) (font-get font :slant)
               (aref (aref marks 0) 3) (aref (aref marks 1) 3)))))

(defun prettytex-wide--prepare (font)
  "Cache the two lists of alternate glyphs before redisplay."
  (when-let* ((key (prettytex-wide--key font))
              ((eq (gethash key prettytex-wide--fonts 'new) 'new)))
    (puthash
     key
     (ignore-errors
       (when-let* ((file (prettytex-wide--file font))
                   ((file-regular-p file))
                   ((<= (file-attribute-size (file-attributes file)) (* 16 1024 1024))))
         (with-temp-buffer
           (set-buffer-multibyte nil)
           (insert-file-contents-literally file)
           (prettytex-wide--read-variants (buffer-string) (nthcdr 3 key)))))
     prettytex-wide--fonts)))

(defun prettytex-wide--variant (font mark width)
  "Choose the closest available variant of MARK to WIDTH in pixels."
  (let* ((variants (nth (if (= mark ?ˆ) 0 1)
                        (gethash (prettytex-wide--key font) prettytex-wide--fonts)))
         (em (font-get font :size))
         (sample (aref (font-get-glyphs font 0 1 (string mark)) 0))
         best error)
    (dolist (item variants)
      (let* ((advance (round (* em (cdr item))))
             (diff (abs (- width advance))))
        (when (and sample (or (null error) (< diff error)))
          ;; The MATH record gives horizontal advance, not ink height.
          ;; Reserve headroom above the ordinary mark for the wider peak.
          (setq best (vector 0 0 mark (car item) advance 0 advance
                             (+ (aref sample 7) (ceiling (* 0.15 em))) (aref sample 8) nil)
                error diff))))
    (when (and best (<= error (* 0.3 width))) (list (cons 0 best)))))

(defun prettytex-wide--arrow (font mark width)
  "Return (X . GLYPH) entries for a continuous arrow above WIDTH."
  (let* ((arrows (font-get-glyphs font 0 4 "←→↔⎯"))
         (left (unless (= mark ?⟶) (aref arrows 0)))
         (right (unless (= mark ?⟵) (aref arrows 1)))
         (bar (aref arrows 3)))
    (when (cl-every #'identity arrows)
      (let* ((unit (aref bar 4))
             (lw (if left (aref left 4) 0))
             (rw (if right (aref right 4) 0))
             (span (max width lw rw)) entries)
        (when (and (> unit 0) (<= unit span) (<= (aref bar 5) 0)
                   (>= (aref bar 6) unit))
          (if (and left right (< span (* 0.65 (+ lw rw))))
              (list (cons 0 (aref arrows 2)))
            (when left (push (cons 0 left) entries))
            ;; Overlap the stem with both heads, including an exact
            ;; multiple of the extender's advance.
            (when (> span (+ lw rw))
              (cl-loop for x from (max 0 (- lw 2)) below (+ (- span rw) (if right 2 0))
                       by (max 1 (1- unit))
                       do (push (cons (min x (- span unit)) bar) entries)))
            (when right (push (cons (- span rw) right) entries))
            (nreverse entries)))))))

(defun prettytex-wide--layout (font mark body)
  "Return positioned glyphs for BODY with MARK above its ink."
  (let ((letters (font-get-glyphs font 0 (length body) body)))
    (when (cl-every (lambda (g) (and g (> (aref g 4) 0))) letters)
      (let* ((width (cl-loop for g across letters sum (aref g 4)))
             (top (cl-loop for g across letters maximize (aref g 7)))
             (gap (max 1 (round (* 0.09 (font-get font :size)))))
             (accents (if (memq mark '(?ˆ ?˜))
                          (prettytex-wide--variant font mark width)
                        (prettytex-wide--arrow font mark width))))
        (when accents
          (let* ((span (cl-loop for (x . g) in accents maximize (+ x (aref g 4))))
                 (line (max width span))
                 (dx (/ (- line span) 2))
                 (x (/ (- line width) 2))
                 (dy (+ top gap (cl-loop for (_ . g) in accents maximize (aref g 8))))
                 entries)
            (cl-loop for g across letters do
                     (push (cons x g) entries)
                     (cl-incf x (aref g 4)))
            (list line (nreverse entries) accents dx dy)))))))

(defun prettytex-wide--shape (gs &rest _)
  "Shape a private PrettyTeX display sequence using Emacs glyph-string GS."
  (let* ((header (aref gs 0)) (font (aref header 0))
         (end (- (length header) 2))
         (layout (prettytex-wide--layout font (aref header 1) (substring header 4 (1+ end)))))
    (when layout
      (pcase-let ((`(,width ,letters ,accents ,dx ,dy) layout) (glyphs nil))
        (cl-flet ((place (entry x y)
                    (let ((g (copy-sequence (cdr entry))))
                      (aset g 0 0)
                      (aset g 1 end)
                      (aset g 9 (vector (+ x (car entry)) y 0))
                      (push g glyphs))))
          (dolist (entry letters) (place entry 0 0))
          (dolist (entry accents) (place entry dx (- dy)))
          (aset (aref (car glyphs) 9) 2 width)
          (vconcat (list header nil) (nreverse glyphs)))))))

(defun prettytex-wide--glyph-run (header start x advance)
  "Place HEADER's glyphs from START at X, advancing ADVANCE pixels.
Exclude the closing marker.  With nil ADVANCE, use the right edge."
  (let* ((end (- (length header) 2))
         (chars (substring header start (1+ end)))
         (glyphs (font-get-glyphs (aref header 0) 0 (length chars) chars)))
    (when (and (> (length glyphs) 0) (cl-every #'identity glyphs))
      (cl-loop for g across glyphs do
               (aset g 0 0) (aset g 1 end)
               (aset g 9 (vector x 0 0))
               (cl-incf x (aref g 4)))
      (aset (aref (aref glyphs (1- (length glyphs))) 9) 2 (or advance x))
      (vconcat (list header nil) glyphs))))

(defun prettytex-wide--script-run (gs &rest _)
  "Shape one of two overlapping script runs in glyph string GS.
Emacs needs a positive advance.  The shorter run takes one pixel,
then the longer run starts one pixel back and sets the column width.
Shape both as units so redisplay cannot erase part of the first."
  (let* ((header (aref gs 0)) (first (= (aref header 1) ?⁽)))
    (prettytex-wide--glyph-run header 3 (if first 0 -1) (and first 1))))

(defconst prettytex-wide--limit-pattern
  (rx "⁾\u200d" (group (? "-") (repeat 1 3 digit)) "," (group (repeat 1 3 digit))
      ":" (repeat 1 12 (not (in "⁽\n"))) "⁽"))

(defun prettytex-wide--limit-run (gs &rest _)
  "Read the origin and advance of one run of a display operator.
Emacs caches glyph strings by their characters and font, so include
the horizontal metrics in the private display sequence."
  (let* ((header (aref gs 0)) (text (concat (substring header 1))))
    (save-match-data
      (when (string-match prettytex-wide--limit-pattern text)
        (prettytex-wide--glyph-run header (+ 2 (match-end 2))
                                   (string-to-number (match-string 1 text))
                                   (string-to-number (match-string 2 text)))))))

(defun prettytex-wide--enable ()
  "Add narrowly matched rules to a child of the buffer's composition table."
  (unless (eq composition-function-table prettytex-wide--table)
    (let ((table (make-char-table nil)))
      (set-char-table-parent table composition-function-table)
      (aset table ?⁾ (cons (vector prettytex-wide--limit-pattern 0 #'prettytex-wide--limit-run)
                           (aref composition-function-table ?⁾)))
      (dolist (marker '(?⁽ ?₍))
        (aset table marker (cons (vector (concat (string marker #x200d) "[^⁾\n]\\{1,12\\}⁾")
                                         0 #'prettytex-wide--script-run)
                                 (aref composition-function-table marker))))
      (dolist (pair prettytex-wide--marks)
        (let* ((mark (cdr pair))
               (pattern (concat (string mark #x200d) "([^()\n]\\{2,12\\})")))
          (aset table mark (cons (vector pattern 0 #'prettytex-wide--shape)
                                 (aref composition-function-table mark)))))
      (setq prettytex-wide--was-local (local-variable-p 'composition-function-table)
            prettytex-wide--table table)
      (setq-local composition-function-table table))))

(defun prettytex-wide--disable ()
  "Restore the buffer's previous composition table if still in use."
  (when (and prettytex-wide--table (eq composition-function-table prettytex-wide--table))
    (if prettytex-wide--was-local
        (setq-local composition-function-table (char-table-parent prettytex-wide--table))
      (kill-local-variable 'composition-function-table)))
  (setq prettytex-wide--table nil prettytex-wide--was-local nil))

(defun prettytex-wide--render (name base scale)
  "Compose NAME above the flat rendered string BASE at SCALE, or return nil."
  (when-let* ((mark (cdr (assoc name prettytex-wide--marks)))
              ((<= 2 (length base) 12))
              ((eq auto-composition-function #'auto-compose-chars))
              ((not (text-property-not-all 0 (length base) 'display nil base)))
              ((not (text-property-not-all 0 (length base) 'composition nil base))))
    (catch 'unsupported
      (let ((body (substring-no-properties base)))
        (dotimes (i (length body))
          (let ((face (get-text-property i 'face base)))
            (unless (and (consp face) (length= face 2)
                         (or (memq (cadr face) '(prettytex-variable-face prettytex-symbol-face
                                                 prettytex-operator-face prettytex-number-face))
                             (and (eq (cadr face) 'fixed-pitch) (eq (aref body i) ?\s)))
                         (not (memq (aref body i) '(?\( ?\) ?\n))))
              (throw 'unsupported nil))
            (when (eq (cadr face) 'prettytex-variable-face)
              (aset body i (prettytex--styled (aref base i) "symit")))))
        (let* ((face (list (list :height (float scale)) 'prettytex-symbol-face))
               (font (prettytex--math-font face)))
          (when font
            (when (memq mark '(?ˆ ?˜)) (prettytex-wide--prepare font))
            (when (prettytex-wide--layout font mark body)
              (prettytex-wide--enable)
              (propertize (concat (string mark #x200d ?\() body ")")
                          'face (cons (list :family (format "%s" (font-get font :family))) face)
                          'prettytex-wide name))))))))

(provide 'prettytex-wide)
;;; prettytex-wide.el ends here
