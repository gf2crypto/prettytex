;;; prettytex-core.el --- Shared math display and editing -*- lexical-binding: t; -*-

;;; Commentary:
;; One buffer has one active adapter.  The adapter recognizes complete
;; fragments, the core owns display, editing, invalidation and scheduling.

;;; Code:
(require 'jit-lock)
(require 'prettytex-render)
(require 'prettytex-edit)
(require 'prettytex-tex)
(require 'prettytex-algorithm)

(cl-defstruct prettytex-fragment
  "One complete fragment in the current buffer, with exclusive END.
SOURCE includes delimiters, BODY is the parser input or nil for preview
only.  CONTEXT identifies the notation in effect at BEG."
  beg end kind source body context)

(cl-defstruct prettytex-adapter
  "Buffer syntax and optional services used by the math engine.
REGEXP locates candidates.  REWIND may move point to an earlier opening
delimiter at a JIT boundary.  FRAGMENT takes a candidate position at point
and returns a `prettytex-fragment' or nil.  OFFER receives a fragment for
Hybrid and marks pending images with PREVIEW-PROPERTY.  DISCARD releases
a preview whose syntax was invalidated by an edit in its vicinity.
CLEAR accepts an optional flag to retain unchanged drawings.  MOVE and
RESIZE maintain previews.  RESCAN queues a new notation scan after a
change to registered rules.  CHANGE-REGION receives
line bounds and edit bounds and can return wider syntax boundaries
or 'local when only displays touching the edit can be affected.
CONFLICT checks for incompatible display properties on BEG through END."
  regexp rewind fragment offer preview-property clear move resize rescan
  change-region conflict discard)

(defvar-local prettytex--adapter nil)
(defvar-local prettytex--environment-shown-hook nil
  "Functions called with the math overlay of a rendered environment.")
(defvar-local prettytex--inline-shown-hook nil
  "Functions called with the overlay of an inline formula.")
(defvar-local prettytex-display 'pretty)
(defvar-local prettytex--cache nil)
(defvar-local prettytex--current nil)
(defvar-local prettytex--rows-seen nil
  "Non-nil once a row layout has been installed since the last refresh.")
(defvar-local prettytex--prose-end nil
  "End of one local edit awaiting the current command's display pass.")
(defvar-local prettytex--edit-space nil)
(defvar-local prettytex--cell-edit nil
  "Two covers (LEFT RIGHT LENGTH) or source bounds on grid markup.
Row edits append the symbol `row' and the original row terminator.
LENGTH is the original source length used by click targets.")
(defvar-local prettytex--idle-timer nil)
(defvar-local prettytex--idle-overlay nil)
(defvar-local prettytex--pending nil)
(defvar-local prettytex--pending-tail nil
  "Last list cell of the pending ranges, for forward bulk edits.")
(defvar-local prettytex--resume-timer nil)
(defvar-local prettytex--scroll-timer nil)

(defconst prettytex--prose-token (rx (or (seq "--" (* "-")) "~"))
  "Match whole runs so a longer rule cannot turn into several dashes.")

(defconst prettytex--noindent-help "Абзац без отступа (\\noindent)")
(defconst prettytex--noindent-mark
  (propertize "⇤\u202f" 'face 'shadow 'help-echo prettytex--noindent-help)
  "Left margin marker followed by a narrow nonbreaking space.")

(defun prettytex--noindent-end ()
  "Return the end of a leading \\noindent at point, including its spacing.
Consume at most one newline, so a separate paragraph stays separate."
  (let ((case-fold-search nil))
    (when (looking-at-p (rx "\\noindent" (or eol (not (in "a-zA-Z@")))))
      (save-excursion
        (forward-char (length "\\noindent"))
        (skip-chars-forward " \t")
        (when (looking-at-p "{}")
          (forward-char 2)
          (skip-chars-forward " \t"))
        (when (eq (char-after) ?\n) (forward-char))
        (point)))))

(defun prettytex--prose-symbol (beg end)
  "Translate a prose token at BEG..END after the adapter checks its context."
  (pcase (- end beg)
    (1 "\u00a0")
    (2 "–")
    (3 "—")))

(defcustom prettytex-time-budget 0.008
  "Seconds per rendering pass, checked between fragments.  Nil is unlimited."
  :group 'prettytex :type '(choice (const nil) number))
(defcustom prettytex-skip-hidden t
  "Skip invisible fragments before asking the adapter to parse them."
  :group 'prettytex :type 'boolean)
(defcustom prettytex-center-display t
  "Center display equations rendered as text on their own lines."
  :group 'prettytex :type 'boolean)
(defcustom prettytex-idle-delay 1.0
  "Seconds of inactivity before showing the formula at point.
The next command sees the source at the original position.  Set this
to nil to keep the source visible until point leaves the formula."
  :group 'prettytex :type '(choice (const :tag "Until point leaves" nil)
                                  (number :tag "Seconds")))

(defun prettytex--parse-cached (body &optional pos)
  (let ((tree (prettytex--parse-stored body pos)))
    (if (eq (caar tree) 'pseudocode)
        (prettytex--algorithm-grid tree (or pos (point)))
      tree)))

(defvar prettytex--cache-additions 0)
(defvar prettytex--cache-timer nil)
(defconst prettytex--background-cache-limit 4096
  "Keep two full parse caches' worth of entries outside visible windows.")

(defun prettytex--trim-caches ()
  "Release old background parse tables without clearing display overlays.
Visit buffers in recent-use order.  Never parse text or initiate GC."
  (setq prettytex--cache-timer nil)
  (let ((remaining prettytex--background-cache-limit))
    (dolist (buffer (buffer-list))
      (when-let* (((buffer-local-value 'prettytex--adapter buffer))
                  (cache (buffer-local-value 'prettytex--cache buffer))
                  (count (hash-table-count cache))
                  ((> count 0)) ((not (get-buffer-window buffer t))))
        (if (<= count remaining)
            (cl-decf remaining count)
          ;; Replacing the table releases the enlarged bucket vector too.
          (with-current-buffer buffer
            (setq prettytex--cache (make-hash-table :test #'equal))))))))

(defun prettytex--note-cache-entry ()
  "Schedule at most one idle sweep across a burst of new expressions."
  (when (>= (cl-incf prettytex--cache-additions) 256)
    (setq prettytex--cache-additions 0)
    (unless (or noninteractive prettytex--cache-timer)
      (setq prettytex--cache-timer (run-with-idle-timer 5 nil #'prettytex--trim-caches)))))

(defun prettytex--parse-stored (body pos)
  ;; Record failed lookups too.  A newly defined macro can unblock them.
  (let* ((env (prettytex--environment-at (or pos (point))))
         (key (if env (cons (nth 3 env) body) body)))
    (car (or (gethash key prettytex--cache)
             (let ((prettytex--record-names (list nil))
                   (prettytex--auto-rules (if env (car env) prettytex--auto-rules)))
               (when (>= (hash-table-count prettytex--cache) 2048)
                 (clrhash prettytex--cache))
               (setcar prettytex--record-names
                       (if (string-match-p prettytex--algorithm-opener body)
                           (prettytex--parse-algorithm body)
                         (prettytex--parse body)))
               (prettytex--note-cache-entry)
               (puthash key prettytex--record-names prettytex--cache))))))

(defun prettytex--update-notation (old rules files-changed)
  "Invalidate only cached trees that depend on changed names."
  (let ((changes (make-hash-table :test #'equal)))
    (unless (or prettytex-preamble-profile prettytex--manual-default)
      (dolist (table (delq nil (list old rules)))
        (maphash (lambda (name _)
                   (unless (equal (and old (gethash name old)) (gethash name rules))
                     (puthash name t changes)))
                 table)))
    (when (> (hash-table-count changes) 0)
      (maphash (lambda (body entry)
                 (when (cl-some (lambda (name) (gethash name changes)) (cdr entry))
                   (remhash body prettytex--cache)))
               prettytex--cache))
    ;; The first asynchronous Org scan can merely register paths to watch
    ;; (even a missing article.cls).  Keep an active edit and its neighbors
    ;; intact in Pretty.  Hybrid previews still depend on the input files.
    (when (or (> (hash-table-count changes) 0)
              (and files-changed (or old (not (eq prettytex-display 'pretty)))))
      (prettytex--refresh))))

(defun prettytex--center-space (half)
  (propertize " " 'face 'default 'display (list 'space :align-to (list '- 'center (list half)))))

(defun prettytex--math-width ()
  "Return the pixel budget shared by all windows showing this buffer."
  ;; With visual-line-mode an oversized display can stall Emacs 30 redisplay.
  ;; Body width includes line numbers.  Leave room for continuation glyphs.
  (cl-loop for win in (get-buffer-window-list nil nil t)
           when (display-graphic-p (window-frame win))
           minimize (with-selected-window win
                      (max 1 (- (window-body-width win t)
                                (line-number-display-width t)
                                (* 2 (frame-char-width)))))))

(defcustom prettytex-wrap-display t
  "Break long standalone formulas before top-level binary operators and relations.
Use the narrowest graphical window showing this buffer.  Leave explicit
alignment rows, paragraph math and indivisible terms alone."
  :group 'prettytex :type 'boolean)

(defvar-local prettytex--flow-overlays nil)
(defvar-local prettytex--flow-width nil)

(defun prettytex--remember-flow (ov tree text)
  "Keep the original display and its parse tree for width changes."
  (let* ((nodes (if (eq (caar tree) 'grid-expression) (nth 2 (car tree)) tree))
         (spec (and (eq (caar nodes) 'grid) (nth 3 (car nodes))))
         (table (and spec (prettytex--array-cell-starts spec)
                     (text-property-not-all 0 (length (prettytex--array-columns spec))
                                            'prettytex-width nil (prettytex--array-columns spec)))))
    (when (or table (and prettytex-wrap-display (cdr nodes) (not (assq 'rows nodes))))
      (unless prettytex--flow-overlays
        (setq prettytex--flow-overlays (make-hash-table :test #'eq :weakness 'key))
        (add-hook 'window-size-change-functions #'prettytex--resize-math 95 t)
        (add-hook 'window-buffer-change-functions #'prettytex--resize-math 95 t)
        (add-hook 'window-configuration-change-hook #'prettytex--resize-math 95 t))
      (puthash ov t prettytex--flow-overlays)
      (if table (overlay-put ov 'prettytex-table-flow t)
        (overlay-put ov 'prettytex-flow-tree tree))
      (overlay-put ov 'prettytex-natural text))))

(defun prettytex--resize-math (&optional window)
  "Reflow affected overlays only.  Never parse the buffer on a resize."
  (with-current-buffer (if window (window-buffer window) (current-buffer))
    (when prettytex--flow-overlays
      (when-let* ((width (prettytex--math-width))
                  ((not (equal width prettytex--flow-width)))
                  (prettytex--pass-metrics (list (current-buffer))))
        (setq prettytex--flow-width width)
        (maphash
         (lambda (ov _)
           (cond ((not (overlay-buffer ov)) (remhash ov prettytex--flow-overlays))
                 ((or (overlay-get ov 'prettytex-table-flow)
                      (overlay-get ov 'prettytex-wrapped) (overlay-get ov 'prettytex-shift)
                      (> (or (overlay-get ov 'prettytex-natural-width) 0) width))
                  (prettytex--center ov width))))
         prettytex--flow-overlays)))))

(defun prettytex--flow-layout-for (ov width limit measure)
  "Produce a new layout only when OV does not fit its pixel budget."
  (when-let* ((tree (overlay-get ov 'prettytex-flow-tree)))
    (let* ((tag (overlay-get ov 'prettytex-equation-tag))
           (reserve (if tag (+ (frame-char-width) (funcall measure (substring tag 1))) 0))
           (flow (when (and limit (> (+ width reserve) limit))
                   (let ((terms (or (overlay-get ov 'prettytex-terms)
                                    (with-current-buffer (overlay-buffer ov)
                                      (prettytex--render tree t 'wrap)))))
                     (when terms
                       (overlay-put ov 'prettytex-terms terms)
                       (prettytex--flow-layout
                        terms measure
                        (max 1 (funcall measure (propertize "0" 'face 'prettytex-number-face)))
                        (- limit reserve))))))
           (actual (or (cadr flow) width)))
      ;; Center when possible, shifting left only to clear a number.
      (overlay-put ov 'prettytex-natural-width (+ width (* 2 reserve)))
      (overlay-put ov 'prettytex-shift
                   (when (and tag limit (> (+ actual (* 2 reserve)) limit))
                     (max 0 (- (+ actual reserve) (/ (+ limit actual) 2)))))
      flow)))

(defun prettytex--formula-space (ov width)
  (prettytex--center-space (+ (/ width 2) (or (overlay-get ov 'prettytex-shift) 0))))

(defconst prettytex--math-base-face (list (list :font (font-spec)) 'default)
  "Use the remapped default attributes without a concrete source font.
Changing slant or size on a realized font makes Emacs copy its font
specification for each run on every redisplay.  An empty specification
lets glyph faces select fonts from the current attributes instead.")

(defun prettytex--row-faces (text)
  "Prepare ordinary glyphs on a newly assembled row string for redisplay.
An overlay's before-string does not inherit its base face.  Supply the
same empty font specification as for inline math on the individual runs.
Keep measured compositions, explicit fonts and equation tags intact."
  (let ((i 0) (end (length text)) (faces (make-hash-table :test #'equal)))
    (while (< i end)
      (let* ((next (next-single-property-change i 'face text end))
             (face (get-text-property i 'face text))
             (name (pcase face
                     (`((:height ,_) ,base) base)
                     (`((:height ,_) prettytex-script-face ,base) base))))
        (when (and (memq name '(prettytex-variable-face prettytex-operator-face
                                prettytex-number-face prettytex-symbol-face))
                   (not (text-property-not-all i next 'composition nil text)))
          (put-text-property i next 'face
                             (or (gethash face faces)
                                 (puthash face (append face (list (car prettytex--math-base-face)))
                                          faces))
                             text))
        (setq i next))))
  text)

(defun prettytex--layout-rows (ov lines center measure limit &optional flow)
  "Align LINES in pixels, keeping OV a single editing target."
  (let* ((grid (and lines (get-text-property 0 'prettytex-grid (car lines))))
         (table (and (prettytex--array-p (car-safe (car grid)))
                     (prettytex--array-cell-starts (caar grid))))
         (cells (mapcar (lambda (line) (get-text-property 0 'prettytex-cells line))
                        lines))
         (prettytex--table-limit (and table limit))
         (layout (cond
                  (grid (prettytex--grid-layout
                         grid measure (funcall measure (propertize "0" 'face 'prettytex-number-face))
                         table))
                  ((car cells)
                   (prettytex--column-layout
                    cells measure (funcall measure (propertize "000" 'face 'prettytex-number-face))))))
         (flow (or flow (and layout (prettytex--flow-layout-for ov (car layout) limit measure))))
         (layout (or (cdr flow) layout))
         (rows (cdr layout))
         (suffixes (overlay-get ov 'prettytex-row-suffixes))
         (spacing 0)
         parts)
    (overlay-put ov 'prettytex-wrapped (and flow t))
    (when table (setq lines rows))
    (when flow
      (setq lines rows suffixes nil)
      (when-let* ((tag (overlay-get ov 'prettytex-equation-tag)))
        (if (= (car flow) (1- (length rows)))
            (overlay-put ov 'after-string tag)
          (overlay-put ov 'after-string nil)
          (setq suffixes (append (make-list (car flow) nil) (list tag))))))
    ;; Emacs ignores replacing display specs inside a replacement string.
    ;; Keep all spacers in the before-string, including those on the last row.
    (dolist (line lines)
      (let ((row (if layout (pop rows) (list (cons 0 line)))))
        (when parts
          (when-let* ((suffix (pop suffixes))) (push suffix parts))
          (push (if grid (propertize "\n" 'line-spacing spacing 'face 'default) "\n") parts)
          (setq spacing 0))
        (when (and center (not table))
          (let ((width (if layout (car layout) (funcall measure line))))
            (push (prettytex--formula-space ov width) parts)))
        (dolist (cell row)
          (when-let* ((pt (get-text-property 0 'prettytex-row-space (cdr cell))))
            ;; Scale a TeX point interval with the surrounding font.
            (setq spacing (max spacing (/ pt 12.0))))
          (cond
           (table
            ;; Anchor each cell independently.  Font substitution in a
            ;; preceding label should not move the remaining columns.
            (let* ((x (- (car cell) (if center (/ (car layout) 2) 0)))
                   (target (if center (list (if (< x 0) '- '+) 'center (list (abs x)))
                             (list x))))
              (when (or center (> x 0))
                (push (propertize " " 'face 'default 'display (list 'space :align-to target)) parts))))
           ((> (car cell) 0)
            (push (propertize " " 'face 'default 'display (list 'space :width (list (car cell)))) parts)))
          (push (cdr cell) parts))))
    (overlay-put ov 'display (pop parts))
    (let ((prefix (apply #'concat (car (overlay-get ov 'prettytex-breaks)) (nreverse parts))))
      (when (string-search "\n" prefix)
        (with-current-buffer (overlay-buffer ov) (setq prettytex--rows-seen t))
        (unless (or table (overlay-get ov 'prettytex-pseudocode))
          (prettytex--row-faces prefix)))
      (overlay-put ov 'before-string prefix))))

(defun prettytex--strut (height above)
  "Reserve HEIGHT pixels above or below the baseline without adding width."
  (propertize " " 'face 'default
              'display (list 'space :width '(0) :height (list height)
                             :ascent (if above 100 '(0)))))

(defun prettytex--pad-equation (ov source)
  "In the measuring buffer, center OV vertically in the space of SOURCE.
Use the first ascent and last descent, leaving the space between rows alone."
  (cl-labels ((height (&rest parts)
                (erase-buffer)
                (apply #'insert parts)
                (cdr (buffer-text-pixel-size nil nil t))))
    (let* ((prefix (or (overlay-get ov 'before-string) ""))
           (tail (concat (overlay-get ov 'display) (overlay-get ov 'after-string)))
           (full (height source))
           (natural (height prefix tail))
           ;; A matrix can occupy six source lines even with only two
           ;; rows.  Reserve the whole difference if the source fits.
           ;; Never turn a very long input into a screenful of padding.
           (room (window-body-height (get-buffer-window (overlay-buffer ov) 'visible) t))
           (extra (if (< full room) (- full natural)
                    (min (- full natural) (* 2 (height "M"))))))
      (when (> extra 0)
        ;; An oversized strut replaces just one extreme of the line.
        ;; Its contribution to total height reveals the original extreme.
        (let* ((sum (+ full natural))
               (top (- sum (height (prettytex--strut full t) prefix tail)))
               (bottom (- sum (height prefix (prettytex--strut full nil) tail)))
               (above (/ extra 2)))
          (overlay-put ov 'before-string
                       (concat (prettytex--strut (+ top above) t) prefix
                               (prettytex--strut (+ bottom (- extra above)) nil))))))))

(defun prettytex--equation-source (ov)
  "Return a short reference string for the vertical extent of OV."
  (when (and (display-graphic-p)
             (overlay-get ov 'prettytex-standalone)
             (not (or (overlay-get ov 'prettytex-table-flow)
                      (overlay-get ov 'prettytex-pseudocode))))
    (let ((beg (overlay-start ov)) (end (overlay-end ov))
          (spec (overlay-get ov 'prettytex-row-spec)))
      (when (and (<= (point-min) beg end (point-max)) (<= (- end beg) 4096))
        (let ((source (and (save-excursion (goto-char beg) (search-forward "\n" end t))
                           (buffer-substring-no-properties beg end))))
          ;; Measured branches share one line.  Reserve enough height to
          ;; separate them on entry, including the middle of a two-way brace.
          (if (and (equal (car spec) "cases") (length= (overlay-get ov 'prettytex-lines) 1)
                   (< (1+ (cl-count ?\n source)) (max 3 (cdr spec))))
              (mapconcat #'identity (make-list (max 3 (cdr spec)) "M") "\n")
            source))))))

(defun prettytex--center (ov &optional width)
  "Align OV relative to each window, reusing its original unwrapped display."
  (let ((faces face-remapping-alist)
        (source (prettytex--equation-source ov))
        (spacing line-spacing)
        (composition-table composition-function-table)
        (center prettytex-center-display)
        (limit (and (or (overlay-get ov 'prettytex-table-flow)
                        (and prettytex-wrap-display (overlay-get ov 'prettytex-flow-tree)))
                    (or width (prettytex--math-width)))))
    (when-let* ((tag (overlay-get ov 'prettytex-equation-tag)))
      (overlay-put ov 'after-string
                   (unless (memq tag (overlay-get ov 'prettytex-row-suffixes)) tag)))
    (with-temp-buffer
      (setq-local face-remapping-alist faces
                  composition-function-table composition-table
                  line-spacing spacing
                  display-line-numbers nil line-prefix nil wrap-prefix nil)
      ;; The grid reuses each run when converting cell offsets to spacers.
      ;; Cache by identity so equal text with different faces stays distinct.
      (let ((widths (when (overlay-get ov 'prettytex-lines)
                      (make-hash-table :test #'eq))))
        (cl-flet ((measure (text)
                    (or (and widths (gethash text widths))
                        (progn
                          (erase-buffer)
                          (insert text)
                          (let ((width (car (buffer-text-pixel-size nil nil t))))
                            (when widths (puthash text width widths))
                            width)))))
          (if-let* ((lines (overlay-get ov 'prettytex-lines)))
              (prettytex--layout-rows ov lines center #'measure limit)
            (let* ((natural (or (overlay-get ov 'prettytex-natural) (overlay-get ov 'display)))
                   (size (measure natural))
                   (flow (prettytex--flow-layout-for ov size limit #'measure)))
              (if flow
                  (prettytex--layout-rows ov nil center #'measure limit flow)
                (overlay-put ov 'prettytex-wrapped nil)
                (overlay-put ov 'display natural)
                (overlay-put ov 'before-string (when center (prettytex--formula-space ov size))))))))
      (when source
        (prettytex--pad-equation ov source))
      (when-let* (((overlay-get ov 'prettytex-row-spec))
                  (prefix (overlay-get ov 'before-string)))
        (put-text-property 0 (length prefix) 'keymap prettytex-edit--map prefix)))))

(defun prettytex--refit-numbers (ov text)
  "Keep equation numbers on their axes when TEXT changes row count.
A different font may require several rows for a formerly composed fraction."
  (when-let* ((old (car (overlay-get ov 'prettytex-lines)))
              ((not (overlay-get ov 'prettytex-breaks)))
              ((or (overlay-get ov 'prettytex-row-suffixes)
                   (overlay-get ov 'prettytex-equation-tag)
                   (overlay-get ov 'after-string)))
              (before (get-text-property 0 'prettytex-axes old))
              (after (get-text-property 0 'prettytex-axes text))
              ((not (equal before after)))
              ((= (cl-count t before) (cl-count t after))))
    (let* ((tag (overlay-get ov 'prettytex-equation-tag))
           (labels (if tag (list tag)
                     (cl-loop for axis in before
                              for suffix in (append (overlay-get ov 'prettytex-row-suffixes)
                                                    (list (overlay-get ov 'after-string)))
                              when axis collect suffix)))
           (rows (mapcar (lambda (axis) (and axis (pop labels))) after)))
      (overlay-put ov 'prettytex-row-suffixes (butlast rows))
      (overlay-put ov 'after-string (car (last rows))))))

(defun prettytex--render-for-display (tree graphical standalone)
  "Render TREE and drop redundant unit scales on inline glyphs.
Layout needs explicit heights for measuring and composing scripts.
Once complete, leave ordinary glyphs to their named faces so Emacs
need not merge relative height attributes on every redisplay."
  (let ((text (prettytex--render tree graphical (if standalone 'display t))))
    (when (and text graphical (not standalone))
      (let ((i 0) (end (length text)))
        (while (< i end)
          (let ((face (get-text-property i 'face text))
                (next (next-single-property-change i 'face text end)))
            (when (and (equal (car-safe face) '(:height 1.0))
                       (consp (cdr face)) (null (cddr face))
                       (memq (cadr face) '(prettytex-variable-face prettytex-operator-face
                                           prettytex-number-face prettytex-symbol-face)))
              (put-text-property i next 'face (cdr face) text))
            (setq i next)))))
    text))

(defun prettytex--refit-math (ov tree)
  "Recalculate glyph positions in OV from TREE after a font change."
  (when-let* ((text (prettytex--render-for-display tree t (overlay-get ov 'prettytex-standalone))))
    (overlay-put ov 'display text)
    (when (overlay-get ov 'prettytex-row-spec)
      (overlay-put ov 'prettytex-row-heights (get-text-property 0 'prettytex-row-heights text)))
    (when (overlay-get ov 'prettytex-lines)
      (prettytex--refit-numbers ov text)
      (overlay-put ov 'prettytex-lines (split-string text "\n")))
    (when (overlay-get ov 'prettytex-natural)
      (overlay-put ov 'prettytex-natural text)
      (overlay-put ov 'prettytex-terms nil))))

(defun prettytex--recenter ()
  "Refresh text alignment and image sizes after a buffer zoom."
  ;; A row cover contains pixel offsets from the old type size.
  (prettytex--expose-row)
  (when-let* ((win (get-buffer-window nil t))
              ((eq prettytex-display 'hybrid))
              (resize (prettytex-adapter-resize prettytex--adapter)))
    (funcall resize win))
  (save-restriction
    (widen)
    (let ((prettytex--pass-metrics (list (current-buffer))))
      (dolist (ov (overlays-in (point-min) (point-max)))
        (when (overlay-get ov 'prettytex-math)
          (when-let* ((tree (overlay-get ov 'prettytex-metric-tree))
                      ((display-graphic-p)))
            (prettytex--refit-math ov tree))
          (if-let* ((fit (overlay-get ov 'prettytex-fit)))
              (funcall fit ov)
            (when (or (overlay-get ov 'before-string) (overlay-get ov 'prettytex-flow-tree)
                      (overlay-get ov 'prettytex-lines)
                      (overlay-get ov 'prettytex-table-flow))
              (prettytex--center ov))))))))

(defun prettytex--standalone-p (fragment)
  "Whether FRAGMENT is a display formula on its own lines."
  (and (memq (prettytex-fragment-kind fragment) '(display environment))
       (save-excursion
         (goto-char (prettytex-fragment-beg fragment))
         (skip-chars-backward " \t")
         (and (bolp)
              (progn (goto-char (prettytex-fragment-end fragment))
                     (looking-at-p "[ \t]*$"))))))

(defun prettytex--inline-breaks (beg end)
  "Visual breaks separating a stacked formula at BEG..END from nearby prose."
  (save-excursion
    (goto-char beg)
    (skip-chars-backward " \t")
    (cons (unless (bolp) "\n")
          (progn (goto-char end) (unless (looking-at-p "[ \t]*$") "\n")))))

(defun prettytex--offer (fragment)
  (when-let* (((eq prettytex-display 'hybrid))
              (offer (prettytex-adapter-offer prettytex--adapter)))
    (funcall offer fragment)))

(defun prettytex--show (fragment &optional local-only)
  "Return the math overlay for FRAGMENT, leaving foreign overlays alone.
Unless LOCAL-ONLY, offer unsupported syntax to the preview adapter."
  (let ((beg (prettytex-fragment-beg fragment))
        (end (prettytex-fragment-end fragment))
        (prettytex--metric-candidate 'check)
        (standalone (prettytex--standalone-p fragment)))
    (unless (or (invisible-p beg)
                (when-let* ((conflict (prettytex-adapter-conflict prettytex--adapter)))
                  (funcall conflict beg end))
                (cl-some (lambda (ov) (overlay-get ov 'display))
                         (overlays-in beg end)))
      (if-let* ((body (prettytex-fragment-body fragment))
                (tree (prettytex--parse-cached body beg))
                (text (prettytex--render-for-display tree (display-graphic-p) standalone))
                ((not (string-empty-p text))))
          (let ((ov (make-overlay beg end nil t nil))
                (vertical (and (eq (caar tree) 'grid-expression) (cadar tree))))
            (overlay-put ov 'prettytex-math t)
            (when (eq (caar tree) 'grid-expression)
              (let ((spec (nth 3 (car (nth 2 (car tree))))))
                (when (and (prettytex--array-p spec) (prettytex--array-cell-ends spec))
                  (overlay-put ov 'prettytex-cell-ends (prettytex--array-cell-ends spec)))))
            (when (eq prettytex--metric-candidate 'found)
              (overlay-put ov 'prettytex-metric-tree tree))
            (overlay-put ov 'prettytex-source-length (- end beg))
            (overlay-put ov 'prettytex-standalone standalone)
            (when-let* ((standalone) (spec (prettytex-edit--row-spec body tree)))
              (overlay-put ov 'prettytex-row-spec spec)
              (overlay-put ov 'prettytex-row-heights (get-text-property 0 'prettytex-row-heights text))
              (overlay-put ov 'keymap prettytex-edit--map))
            (when (string-match prettytex--algorithm-opener body)
              (overlay-put ov 'prettytex-pseudocode t)
              (unless (equal (match-string 1 body) "pchstack")
                (overlay-put ov 'prettytex-algorithm t)))
            (overlay-put ov 'evaporate t)
            ;; Delimiters can have a different font and line height in each
            ;; major mode.  The visible formula starts from the body face.
            (overlay-put ov 'face
                         (if (and (eq (prettytex-fragment-kind fragment) 'inline)
                                  (display-graphic-p)
                                  ;; Compositions are fitted to one concrete font.
                                  (not (text-property-not-all 0 (length text) 'composition nil text)))
                             prettytex--math-base-face
                           'default))
            (overlay-put ov 'display text)
            (when (and (eq (prettytex-fragment-kind fragment) 'inline)
                       (string-search "{" body))
              (overlay-put ov 'keymap prettytex-edit--map))
            (when (eq vertical 'prefix-label)
              (overlay-put ov 'help-echo
                           "LaTeX expects the expression before the label, e.g. \\underbrace{x}_{n}"))
            ;; An inline brace needs its own rows.  Do not attach preceding
            ;; prose to the first row or following prose to the label.
            (when (and vertical (not standalone))
              (let ((breaks (prettytex--inline-breaks beg end)))
                (overlay-put ov 'prettytex-breaks breaks)
                (overlay-put ov 'before-string (car breaks))
                (overlay-put ov 'after-string (cdr breaks))))
            (when (and (display-graphic-p) (or standalone vertical))
              (when (or (memq (caar tree) '(rows grid-expression))
                        (get-text-property 0 'prettytex-grid text))
                (overlay-put ov 'prettytex-lines (split-string text "\n")))
              (when standalone (prettytex--remember-flow ov tree text))
              (when (or prettytex-center-display (overlay-get ov 'prettytex-lines)
                        (overlay-get ov 'prettytex-flow-tree)
                        (and standalone (string-search "\n" body)))
                (prettytex--center ov)))
            (when (eq (prettytex-fragment-kind fragment) 'environment)
              (run-hook-with-args 'prettytex--environment-shown-hook ov))
            (when (eq (prettytex-fragment-kind fragment) 'inline)
              (run-hook-with-args 'prettytex--inline-shown-hook ov))
            (and (overlay-buffer ov) ov))
        (unless local-only (prettytex--offer fragment))
        nil))))

(defun prettytex--schedule ()
  (when (and prettytex--pending (not prettytex--resume-timer))
    (setq prettytex--resume-timer
          (run-at-time 0.01 nil #'prettytex--resume (current-buffer)))))

(defun prettytex--queue-region (beg end)
  "Recheck math in BEG..END independently of the JIT fontified flag."
  (when (< beg end)
    ;; Forward replacements and JIT both visit lines in buffer order.
    ;; Keep a continuation before later edits without sorting the queue.
    (let ((first (car prettytex--pending))
          (last (car prettytex--pending-tail)))
      (unless (or (and first (<= (car first) beg end (cdr first)))
                  (and last (<= (car last) beg end (cdr last))))
        (let ((cell (list (cons (copy-marker beg) (copy-marker end t)))))
          (cond ((null first) (setq prettytex--pending cell prettytex--pending-tail cell))
                ((and last (>= beg (cdr last)))
                 (setcdr prettytex--pending-tail cell)
                 (setq prettytex--pending-tail cell))
                (t (setcdr cell prettytex--pending) (setq prettytex--pending cell))))))
    (prettytex--schedule)))

(defun prettytex--pop-range ()
  (prog1 (pop prettytex--pending)
    (unless prettytex--pending (setq prettytex--pending-tail nil))))

(defun prettytex--resume (buffer)
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (setq prettytex--resume-timer nil)
      (when (and prettytex--adapter prettytex--pending (not (input-pending-p)))
        (let* ((range (prettytex--pop-range))
               (beg (max (point-min) (car range)))
               (end (min (point-max) (cdr range))))
          (when (< beg end)
            (if (or noninteractive
                    (cl-some (lambda (w) (and (< beg (window-end w t))
                                               (< (window-start w) end)))
                             (get-buffer-window-list nil nil 'visible)))
                (prettytex--fontify beg end t)
              (jit-lock-refontify beg end)))))
      (prettytex--schedule))))

(defun prettytex--discard-display (ov)
  (if (overlay-get ov 'prettytex-math)
      (delete-overlay ov)
    (funcall (prettytex-adapter-discard prettytex--adapter) ov)))

(defun prettytex--matching-fragment (beg end)
  "Return the fragment at BEG if it still ends at END."
  (save-excursion
    (goto-char beg)
    (when-let* ((frag (funcall (prettytex-adapter-fragment prettytex--adapter) beg))
                ((= end (prettytex-fragment-end frag))))
      frag)))

(defun prettytex--existing-display (beg preview)
  "Return the display at BEG if its syntax still matches.
Recheck context in the normal time-limited pass, without taking down
the display while waiting for that pass or rerendering unchanged math."
  (when-let* ((ov (or (cdr (get-char-property-and-overlay beg 'prettytex-math))
                      (and preview (cdr (get-char-property-and-overlay beg preview))))))
    (let ((start (overlay-start ov)) (end (overlay-end ov)))
      (cond
       ((or (not (overlay-get ov 'prettytex-recheck))
            (< start (point-min)) (> end (point-max))) ov)
       ((when-let* ((frag (prettytex--matching-fragment start end)))
          (or (not (overlay-get ov 'prettytex-math))
              (and (eq (overlay-get ov 'prettytex-standalone) (prettytex--standalone-p frag))
                   (or (not (overlay-get ov 'prettytex-breaks))
                       (equal (overlay-get ov 'prettytex-breaks)
                              (prettytex--inline-breaks start end))))))
        (overlay-put ov 'prettytex-recheck nil)
        ov)
       ;; An older queued pass can run while the user is typing a
       ;; backslash just before a closing dollar.  Wait for the pair
       ;; to stabilize before interpreting later dollars.
       ((and prettytex--current (<= (point-min) (car prettytex--current))
             (<= (cdr prettytex--current) start)
             (not (prettytex--matching-fragment (car prettytex--current)
                                                (cdr prettytex--current)))) ov)
       (t (prettytex--discard-display ov) nil)))))

(defun prettytex--idle-display ()
  "Render only the formula at point, without starting a preview job."
  (prettytex--clear-cell-edit)
  (prettytex-edit--clear)
  (if-let* ((bounds prettytex--current)
            ((<= (point-min) (car bounds) (point)))
            ((< (point) (cdr bounds)))
            ((<= (cdr bounds) (point-max)))
            (frag (prettytex--matching-fragment (car bounds) (cdr bounds))))
      (prettytex--show frag t)
    (when-let* (((eq prettytex-display 'hybrid))
                (ov (cdr (get-char-property-and-overlay (point) 'prettytex-preview)))
                ((not (overlay-get ov 'prettytex-tikz)))
                ((eq (overlay-get ov 'prettytex-preview) 'ready))
                (image (overlay-get ov 'prettytex-image)))
      (overlay-put ov 'display image)
      ov)))

(defun prettytex--show-at-rest (buffer)
  "Show the complete formula under point in BUFFER without moving point."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (setq prettytex--idle-timer nil)
      (when (and prettytex--adapter prettytex-idle-delay
                 (not (bound-and-true-p multiple-cursors-mode))
                 (memq prettytex-display '(pretty hybrid))
                 (eq (window-buffer) buffer)
                 (not (or (use-region-p) (bound-and-true-p isearch-mode)
                          (invisible-p (point)) prettytex--idle-overlay)))
        (save-excursion
          (save-match-data
            (let ((column (prettytex-edit--cursor-column)))
              (when (setq prettytex--idle-overlay (prettytex--idle-display))
                (prettytex-edit--anchor prettytex--idle-overlay column)
                (prettytex--clear-edit-space)))))))))

(defun prettytex--cancel-idle ()
  (when prettytex--idle-timer
    (cancel-timer prettytex--idle-timer)
    (setq prettytex--idle-timer nil)))

(defun prettytex--schedule-idle ()
  "Schedule at most one idle display for the selected buffer."
  (when (and prettytex-idle-delay (not prettytex--idle-timer)
             (not prettytex--idle-overlay) (eq (window-buffer) (current-buffer)))
    ;; JIT can discover the formula after Emacs has already gone idle.
    (let ((idle (current-idle-time)))
      (setq prettytex--idle-timer
            (run-with-idle-timer
             (if idle (max prettytex-idle-delay (+ (float-time idle) 0.01))
               prettytex-idle-delay)
             nil #'prettytex--show-at-rest (current-buffer))))))

(defun prettytex--clear-cell-edit ()
  (when (consp prettytex--cell-edit)
    (delete-overlay (car prettytex--cell-edit))
    (delete-overlay (cadr prettytex--cell-edit)))
  (setq prettytex--cell-edit nil))

(defun prettytex--cell-display-parts (text offset)
  "Split TEXT around the runs of the cell at source OFFSET.
A step number and its body share a target.  Keep intervening rows
and other cells intact when a paragraph wraps onto several lines."
  (when-let* ((start (text-property-any 0 (length text) 'prettytex-cell offset text)))
    (let ((pos start) (tail start) parts)
      (while pos
        (when (< tail pos)
          (let ((gap (substring text tail pos)))
            (when (or (string-search "\n" gap)
                      (text-property-not-all 0 (length gap) 'prettytex-cell nil gap))
              (push gap parts))))
        (setq tail (next-single-property-change pos 'prettytex-cell text (length text))
              pos (text-property-any tail (length text) 'prettytex-cell offset text)))
      (push (substring text tail) parts)
      (cons (substring text 0 start) (apply #'concat (nreverse parts))))))

(defun prettytex--cell-cover (start end text right)
  ;; Insertion at either edge of the editable range belongs to its source.
  ;; Align-to spacers work in a before-string, not in replacement text.
  (let ((part (make-overlay start end nil right nil)))
    (overlay-put part 'prettytex-cell-part (- end start))
    (overlay-put part 'before-string text)
    (overlay-put part 'display "")
    part))

(defun prettytex--cell-at (ends position)
  "Return the nearest cell start enclosing relative POSITION."
  (let (offset)
    (maphash (lambda (start finish)
               (when (and (< start finish) (<= start position finish)
                          (or (null offset) (> start offset)))
                 (setq offset start)))
             ends)
    offset))

(defun prettytex--reveal-cell (ov)
  "Replace OV by two covers, leaving only the cell at point editable."
  (when-let* ((ends (overlay-get ov 'prettytex-cell-ends)))
    (let ((beg (overlay-start ov)) (end (overlay-end ov)))
      (setq prettytex--cell-edit ends)
      (when-let* ((offset (prettytex--cell-at ends (- (point) beg)))
                  (stop (+ beg (gethash offset ends)))
                  ((<= (point-min) beg (point) stop end (point-max)))
                  ((not (or (use-region-p) (bound-and-true-p isearch-mode))))
                  (text (concat (overlay-get ov 'before-string) (overlay-get ov 'display)
                                (overlay-get ov 'after-string)))
                  (parts (prettytex--cell-display-parts text offset)))
        (setq stop (max (point) (save-excursion
                                  (goto-char stop)
                                  (skip-chars-backward " \t\r\n" (+ beg offset))
                                  (point))))
        (delete-overlay ov)
        (setq prettytex--cell-edit
              (list (prettytex--cell-cover beg (+ beg offset) (car parts) nil)
                    (prettytex--cell-cover stop end (cdr parts) t)
                    (- end beg)))))))

(defun prettytex--row-source-p ()
  "Whether the whole source is needed for an operation across rows."
  (or (use-region-p) (bound-and-true-p isearch-mode)
      (bound-and-true-p multiple-cursors-mode)))

(defun prettytex--editing-row-p ()
  (and (consp prettytex--cell-edit) (eq (nth 3 prettytex--cell-edit) 'row)))

(defun prettytex--expose-row ()
  "Reveal all rows until ordinary movement resumes."
  (when (prettytex--editing-row-p)
    (prettytex--clear-edit-space)
    (setq prettytex--cell-edit 'rows)))

(defun prettytex--reveal-row (ov)
  "Keep formatted neighbors around a single editable source row in OV."
  (when-let* ((spec (overlay-get ov 'prettytex-row-spec))
              ((not (overlay-get ov 'prettytex-wrapped)))
              (beg (overlay-start ov)) (end (overlay-end ov))
              ((<= (point-min) beg (point) end (point-max)))
              (ends (prettytex-edit--row-bounds beg end spec)))
    ;; Entering the opener first should still let the next movement
    ;; reveal a row.  The same applies after deactivating a selection.
    (setq prettytex--cell-edit ends)
    (when-let* (((not (prettytex--row-source-p)))
                (offset (prettytex--cell-at ends (- (point) beg)))
                (stop (+ beg (gethash offset ends))))
      (when-let* (((equal (car spec) "cases"))
                  ((length= (overlay-get ov 'prettytex-lines) 1))
                  (tree (overlay-get ov 'prettytex-metric-tree)))
        ;; A measured column is one composition, indivisible at a row break.
        (let ((prettytex--separate-cases t))
          (prettytex--refit-math ov tree)
          (prettytex--center ov)))
      (let* ((index (cl-count-if (lambda (k) (< k offset)) (hash-table-keys ends)))
             (text (concat (overlay-get ov 'before-string) (overlay-get ov 'display)
                           (overlay-get ov 'after-string)))
             (heights (overlay-get ov 'prettytex-row-heights))
             (parts (prettytex-edit--row-parts text spec index heights))
             (trailer (prettytex-edit--row-end (+ beg offset) stop)))
        (if (or (not parts) (eq trailer 'changed)) (setq prettytex--cell-edit nil)
          (let ((left (prettytex--cell-cover beg (+ beg offset) (car parts) nil))
                (right (prettytex--cell-cover stop end (cdr parts) t))
                (count (1+ (cl-count ?\n text))))
            (dolist (part (list left right))
              (overlay-put part 'prettytex-row-spec spec)
              (overlay-put part 'prettytex-row-side (if (eq part left) 'left 'right))
              (overlay-put part 'prettytex-row-count count)
              (overlay-put part 'prettytex-row-heights heights)
              (let ((s (overlay-get part 'before-string)))
                (put-text-property 0 (length s) 'keymap prettytex-edit--map s)))
            (when (or (overlay-get ov 'after-string) (overlay-get ov 'prettytex-row-suffixes))
              (overlay-put left 'prettytex-row-numbered t))
            (delete-overlay ov)
            (setq prettytex--cell-edit (list left right (- end beg) 'row trailer))))))))

(defun prettytex--cell-contains-p (start end)
  (and (consp prettytex--cell-edit)
       (<= (overlay-end (car prettytex--cell-edit)) start end
           (overlay-start (cadr prettytex--cell-edit)))
       ;; A deletion across an edge can leave both ends at point.
       (cl-loop for part in (list (car prettytex--cell-edit) (cadr prettytex--cell-edit))
                always (= (- (overlay-end part) (overlay-start part))
                          (overlay-get part 'prettytex-cell-part)))))

(defun prettytex--move-cell (&optional during-jit)
  "Refresh on a change of cell or row.  Avoid window measurement DURING-JIT."
  (when (prettytex--row-source-p) (prettytex--expose-row))
  (unless (or (and (eq prettytex--cell-edit 'rows) (prettytex--row-source-p))
              (and (not (use-region-p)) (not (bound-and-true-p isearch-mode))
                   (prettytex--cell-contains-p (point) (point)))
              (and (hash-table-p prettytex--cell-edit) prettytex--current
                   (or (prettytex--row-source-p)
                       (not (prettytex--cell-at prettytex--cell-edit (- (point) (car prettytex--current)))))))
    (prettytex--clear-edit-space)
    (when-let* ((bounds prettytex--current)
                ((<= (point-min) (car bounds) (point)))
                ((< (point) (cdr bounds)))
                ((<= (cdr bounds) (point-max)))
                (fragment (prettytex--matching-fragment (car bounds) (cdr bounds)))
                (ov (prettytex--show fragment t)))
      (if (overlay-get ov 'prettytex-row-spec)
          (if during-jit (prettytex--open-source ov) (prettytex--reveal-source ov))
        (unless (prettytex--reveal-cell ov) (delete-overlay ov))))))

(defun prettytex--clear-edit-space ()
  "Remove the temporary presentation belonging to the open fragment."
  (prettytex--clear-cell-edit)
  (prettytex-edit--clear)
  (mapc #'delete-overlay prettytex--edit-space)
  (setq prettytex--edit-space nil))

(defun prettytex--edit-lines (ov)
  "Return the local range to measure for OV, ending on its last newline."
  (let ((beg (overlay-start ov)) (end (overlay-end ov)))
    (when (and (display-graphic-p)
               (eq (current-buffer) (window-buffer))
               (<= (point-min) beg end (point-max)) (<= (- end beg) 4096))
      (save-excursion
        (goto-char beg)
        (let ((start (line-beginning-position))
              (stop (progn (goto-char end) (line-end-position))))
          (when (and (< stop (point-max)) (<= (- stop start) 4096))
            (cons start stop)))))))

(defun prettytex--reveal (ov)
  "Reveal OV, retaining its height in each window showing the fragment.
Measure the local lines on entry, never during typing or JIT fontification."
  (prettytex--clear-edit-space)
  (unless (prettytex--reveal-cell ov)
    (prettytex--reveal-source ov)))

(defun prettytex--open-source (ov)
  (unless (prettytex--reveal-row ov)
    (let ((beg (overlay-start ov)) (end (overlay-end ov)))
      (delete-overlay ov)
      (unless prettytex--cell-edit (prettytex-edit--enter beg end)))))

(defun prettytex--reveal-source (ov)
  (if-let* ((lines (prettytex--edit-lines ov)))
      (save-excursion
        (save-match-data
          (let ((stop (cdr lines)) heights)
            (cl-flet ((height (win)
                        (cdr (window-text-pixel-size win (car lines) (1+ stop)
                                                     nil (window-body-height win t) nil t))))
              ;; The source is shared, so measure all views before revealing it.
              (unwind-protect
                  (dolist (win (get-buffer-window-list nil nil 'visible))
                    (when (and (display-graphic-p (window-frame win))
                               (<= (window-start win) (overlay-start ov)
                                   (overlay-end ov) (or (window-end win) 0))
                               (not (get-char-property stop 'line-spacing win))
                               (not (get-char-property stop 'line-height win)))
                      (let ((old (height win)))
                        (when (< old (window-body-height win t))
                          (push (cons win old) heights)))))
                (prettytex--open-source ov))
              (pcase-dolist (`(,win . ,old) heights)
                (let ((delta (- old (height win))))
                  (when (> delta 0)
                    (let ((space (make-overlay stop (1+ stop) nil t nil)))
                      (push space prettytex--edit-space)
                      (overlay-put space 'window win)
                      (overlay-put space 'evaporate t)
                      (overlay-put space 'line-spacing delta)
                      ;; A property replaces the buffer's relative spacing.
                      (when line-spacing
                        (overlay-put space 'line-spacing
                                     (max 0 (+ delta (- old (height win))))))
                      ;; An overlay string can supply the last visible
                      ;; newline.  In a single view compensate on the
                      ;; editable row itself if the source newline is ignored.
                      (when (and (prettytex--editing-row-p) (length= heights 1))
                        (let ((suffix (overlay-get (cadr prettytex--cell-edit) 'before-string))
                              (missing (- old (height win))))
                          (when (and (> missing 0) (string-prefix-p "\n" suffix))
                            (put-text-property 0 1 'line-spacing missing suffix))))
                      ;; A truncated row never displays its newline.  In
                      ;; that case reserve descent at the visible start.
                      (when (and truncate-lines (< (height win) old)
                                 (= (car lines) (progn (goto-char stop)
                                                       (line-beginning-position))))
                        (overlay-put space 'line-spacing nil)
                        (move-overlay space (car lines) stop)
                        (overlay-put space 'before-string (prettytex--strut old nil))
                        (let ((depth (- (* 2 old) (height win))))
                          (overlay-put space 'before-string
                                       (prettytex--strut (max 1 depth) nil))))))))))))
    (prettytex--open-source ov)))

(defun prettytex--resume-editing (&optional discard)
  "Expose source before the command operates on the original point.
DISCARD skips measurement during cleanup or a programmatic edit."
  (when-let* ((ov prettytex--idle-overlay)
              ;; Switching views does not require the source.  Programmatic
              ;; changes and cleanup must always discard the idle overlay.
              ((or discard (not (memq this-command
                                      '(other-window other-frame mouse-select-window
                                        windmove-left windmove-right windmove-up windmove-down))))))
    (setq prettytex--idle-overlay nil)
    (when (overlay-buffer ov)
      (if (overlay-get ov 'prettytex-math)
          (if discard (delete-overlay ov) (prettytex--reveal ov))
        (overlay-put ov 'display nil)))))

(defun prettytex--fontify (start end &optional continuing)
  "Process lines from START to END, or resume at START if CONTINUING."
  ;; AUCTeX's rewind would otherwise parse the whole table before the
  ;; normal current-fragment check.  These cells already have a display.
  (when (and prettytex--adapter (memq prettytex-display '(pretty hybrid))
             (not (and (consp prettytex--cell-edit) prettytex--current
                       (<= (car prettytex--current) start end (cdr prettytex--current))
                       (<= (car prettytex--current) (point))
                       (< (point) (cdr prettytex--current)))))
    (let ((cursor (point))
          (prettytex--pass-metrics (list (current-buffer)))
          (preview (prettytex-adapter-preview-property prettytex--adapter))
          (deadline (and prettytex-time-budget
                         (+ (float-time) prettytex-time-budget))))
      (save-match-data
        (save-excursion
          (goto-char end)
          (setq end (line-end-position))
          (goto-char start)
          (unless continuing
            (beginning-of-line)
            ;; A JIT chunk or a newly exposed window can start in a formula
            ;; whose opening delimiter is on the preceding line.
            (unless (or (bobp) (and prettytex-skip-hidden (invisible-p (point))))
              (when-let* ((rewind (prettytex-adapter-rewind prettytex--adapter)))
                (funcall rewind))))
          ;; An ordinary JIT pass usually gets here first.  Retire the
          ;; covered request now and queue only the unfinished tail below.
          (while (and prettytex--pending
                      (<= (point) (caar prettytex--pending) (cdar prettytex--pending) end))
            (prettytex--pop-range))
          ;; A complete formula may also extend past the requested end.
          (while (and (< (point) end)
                      (re-search-forward (prettytex-adapter-regexp prettytex--adapter) end t))
            (let* ((beg (match-beginning 0))
                   (resume (point))
                   (hidden (and prettytex-skip-hidden (invisible-p beg)))
                   (existing (unless hidden (prettytex--existing-display beg preview)))
                   ;; A revealed fragment has no overlay to update.  Recheck
                   ;; its context on exit, not for each letter typed.
                   (fragment (unless (or existing hidden
                                         (and prettytex--current
                                              (<= (car prettytex--current) beg)
                                              (< beg (cdr prettytex--current))
                                              (<= (car prettytex--current) cursor)
                                              (< cursor (cdr prettytex--current))))
                               (save-excursion
                                 (goto-char beg)
                                 (funcall (prettytex-adapter-fragment prettytex--adapter) beg)))))
              (cond
               ;; A collapsed section may contain thousands of delimiters.
               ;; Include overlays as well as text properties in the boundary.
               (hidden (goto-char (max resume (next-single-char-property-change
                                               beg 'invisible nil end))))
               (existing (goto-char (min (point-max) (overlay-end existing))))
               ((null fragment) (goto-char resume))
               ;; A non-math environment may contain inline math in Pretty.
               ((null (prettytex-fragment-body fragment))
                (prettytex--offer fragment)
                (goto-char resume))
               (t
                (let ((finish (prettytex-fragment-end fragment)))
                  ;; A newly paired delimiter can enclose an old display,
                  ;; for example when changing $x$ to $$x$$.
                  (dolist (ov (overlays-in beg finish))
                    (when (overlay-get ov 'prettytex-recheck)
                      (prettytex--discard-display ov)))
                  (if (and (<= beg cursor) (< cursor finish))
                      (progn
                        (setq prettytex--current (cons beg finish))
                        (when (let ((body (prettytex-fragment-body fragment)))
                                (or (and (eq (prettytex-fragment-kind fragment) 'environment)
                                         (or (string-match-p prettytex--table-opener body)
                                             (string-match-p prettytex--algorithm-opener body)))
                                    (and (memq (prettytex-fragment-kind fragment) '(environment display))
                                         (string-match-p prettytex-edit--row-opener body))))
                          (save-excursion
                            (goto-char cursor)
                            (prettytex--move-cell t)))
                        (prettytex--schedule-idle))
                    (prettytex--show fragment))
                  (goto-char finish))))
              (when (and deadline (< (point) end) (> (float-time) deadline))
                (prettytex--queue-region (point) end)
                (goto-char end))))))))
  nil)

(defun prettytex--check-visible (buffer)
  "Catch missing overlays on lines JIT already marked fontified in BUFFER."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (setq prettytex--scroll-timer nil)
      (when (and prettytex--adapter (memq prettytex-display '(pretty hybrid)))
        (let (ranges merged)
          (dolist (win (get-buffer-window-list nil nil 'visible))
            (when-let* ((limit (window-end win t))
                        (beg (max (point-min) (window-start win)))
                        (end (min (point-max) limit))
                        ((< beg end)))
              (push (cons beg end) ranges)))
          ;; Overlapping windows share math overlays.  Disjoint windows
          ;; must never cause a scan of the intervening sections.
          (dolist (range (sort ranges (lambda (a b) (< (car a) (car b)))))
            (if (and merged (<= (car range) (cdar merged)))
                (setcdr (car merged) (max (cdr range) (cdar merged)))
              (push range merged)))
          (dolist (range (nreverse merged))
            (prettytex--fontify (car range) (1- (cdr range)))))))))

(defun prettytex--scroll (&rest _)
  "Coalesce scroll events without parsing during redisplay."
  (when (and (memq prettytex-display '(pretty hybrid))
             (not prettytex--scroll-timer))
    (setq prettytex--scroll-timer
          (run-with-idle-timer 0.1 nil #'prettytex--check-visible (current-buffer)))))

(defun prettytex--move ()
  "Reveal the fragment at point and restore the one just left."
  (when prettytex-edit--exposed (prettytex-edit--restore))
  ;; A post-command hook can also run without an intervening command.
  (when (and prettytex--idle-overlay
             (not (memq prettytex--idle-overlay (overlays-at (point)))))
    (setq prettytex--idle-overlay nil))
  (when-let* (((eq prettytex-display 'hybrid))
              ((not prettytex--idle-overlay))
              (move (prettytex-adapter-move prettytex--adapter)))
    (funcall move))
  (when (memq prettytex-display '(pretty hybrid))
    (let ((old prettytex--current))
      (when (and old (not (and (<= (car old) (point)) (< (point) (cdr old)))))
        (prettytex--clear-edit-space)
        (setq prettytex--current nil)
        (when (<= (point-min) (car old) (point-max))
          (save-match-data
            (if-let* ((frag (prettytex--matching-fragment (car old) (cdr old))))
                (prettytex--show frag)
              (prettytex--invalidate-edit (car old) (min (point-max) (cdr old))))))))
    (when prettytex--cell-edit (prettytex--move-cell))
    (when prettytex-edit--active (prettytex-edit--move))
    (dolist (ov (overlays-at (point)))
      (when (and (overlay-get ov 'prettytex-math) (not (eq ov prettytex--idle-overlay)))
        (setq prettytex--current (cons (overlay-start ov) (overlay-end ov)))
        (prettytex--reveal ov)))
    (cond ((bound-and-true-p isearch-mode) (prettytex-edit--search))
          ((use-region-p)
           (prettytex-edit--expose (region-beginning) (region-end))))
    (if (or prettytex--current
            (and (eq prettytex-display 'hybrid)
                 (eq (get-char-property (point) 'prettytex-preview) 'ready)))
        (prettytex--schedule-idle)
      (prettytex--cancel-idle))))

;;;###autoload
(defun prettytex-edit-table-cell (&optional event)
  "Reveal the table cell or algorithm step clicked in EVENT.
From the keyboard, ask for a row and, for tables or parallel procedures,
a column starting at one.  Headers count as rows.
For a spanning cell, enter the first column of its span."
  (interactive (list (when (mouse-event-p last-input-event) last-input-event)))
  (when event (mouse-set-point event))
  (let* ((ov (cl-find-if (lambda (item) (overlay-get item 'prettytex-math))
                         (overlays-at (point))))
         (bounds (if ov (cons (overlay-start ov) (overlay-end ov)) prettytex--current))
         (beg (car bounds)) (end (cdr bounds))
         (body (and beg (<= (point-min) beg (point)) (< (point) end) (<= end (point-max))
                    (buffer-substring-no-properties beg end)))
         (tree (and body (or (string-match-p prettytex--table-opener body)
                             (string-match-p prettytex--algorithm-opener body))
                    (prettytex--parse-cached body beg)))
         (spec (nth 3 (car (nth 2 (car tree)))))
         (cells (and (prettytex--array-p spec) (prettytex--array-cell-starts spec))))
    (unless cells (user-error "No supported table or algorithm at point"))
    (let ((offset
           (if event
               (when-let* ((hit (posn-string (event-start event))))
                 (get-text-property (cdr hit) 'prettytex-cell (car hit)))
             (let* ((row (1- (read-number "Row: ")))
                    (column (if (and (string-match prettytex--algorithm-opener body)
                                     (not (equal (match-string 1 body) "pchstack")))
                                1 (1- (read-number "Column: ")))))
               (gethash (cons row column) cells)))))
      (unless offset (user-error "No cell starts here"))
      (when (and event (consp prettytex--cell-edit)
                 (> (+ beg offset) (overlay-end (car prettytex--cell-edit))))
        (cl-incf offset (- end beg (nth 2 prettytex--cell-edit))))
      (goto-char (+ beg offset))
      (prettytex--move))))

(defun prettytex--invalidate-edit (beg end)
  "Invalidate changed source in BEG..END, retaining neighboring displays.
Return non-nil for a local edit that touched no math or preview."
  (save-excursion
    (let* ((from (save-excursion (goto-char beg) (line-beginning-position)))
           (to (save-excursion (goto-char end) (line-end-position)))
           (extend (prettytex-adapter-change-region prettytex--adapter))
           (range (and extend (save-excursion
                                (save-match-data (funcall extend from to beg end)))))
           (local (eq range 'local))
           affected)
      (cond (local
             ;; Include both edges of a deletion.  Do not clear any
             ;; pending validation left by a previous delimiter edit.
             (setq from (max from (1- beg)) to (min to (1+ end)) range nil))
            (range (setq from (car range) to (cdr range))))
      ;; Removing only the intersecting part can split a display overlay
      ;; when a delimiter occupies a separate line.
      (let ((preview (prettytex-adapter-preview-property prettytex--adapter))
            (discard (prettytex-adapter-discard prettytex--adapter)))
        (dolist (ov (overlays-in from to))
          (when (or (overlay-get ov 'prettytex-math)
                    (and preview discard (overlay-get ov preview)))
            (setq affected t
                  from (min from (overlay-start ov))
                  to (max to (overlay-end ov)))
            ;; The syntax range can be a whole paragraph.  Only the
            ;; actual edit invalidates the displayed source immediately.
            ;; A deletion at either edge can shorten an overlay without
            ;; overlapping the remaining text.
            (let ((a (overlay-start ov)) (b (overlay-end ov)))
              (if (or (and (< a end) (< beg b))
                      (and (overlay-get ov 'prettytex-math)
                           (/= (- b a) (overlay-get ov 'prettytex-source-length))))
                  (prettytex--discard-display ov)
                (overlay-put ov 'prettytex-recheck t))))))
      (jit-lock-refontify from to)
      ;; A delayed jit-lock-force-redisplay can mark the line fontified
      ;; without running our matcher.  Keep the invalidated range until
      ;; math has had a chance to run, even if ordinary font lock skips it.
      (when (or affected range) (prettytex--queue-region from to))
      (and local (not affected)))))

(defun prettytex--can-fontify-edit-p ()
  "Whether the selected buffer should run JIT before redisplay."
  (and jit-lock-mode (not jit-lock-defer-time) (not memory-full)
       (memq this-command '(self-insert-command org-self-insert-command
                            delete-backward-char backward-delete-char-untabify delete-char))
       (not (or (bound-and-true-p multiple-cursors-mode) (use-region-p)
                (bound-and-true-p isearch-mode)))
       (eq (current-buffer) (window-buffer)) (display-graphic-p)))

(defun prettytex--displayed-rows-p (ov)
  "Whether OV still shows multiple rows in the accessible buffer."
  (and (or (cdr (overlay-get ov 'prettytex-lines)) (overlay-get ov 'prettytex-wrapped))
       (overlay-get ov 'before-string)
       (<= (point-min) (overlay-start ov))
       (not (invisible-p (overlay-start ov)))))

(defun prettytex--fontify-near-rows ()
  "Finish a small prose edit before drawing nearby multiline math.
Use the previous window bounds without forcing a redisplay.  Inspect
at most 4096 characters on each side even when the window is stale."
  (when-let* ((end prettytex--prose-end))
    (setq prettytex--prose-end nil)
    (when-let* (((= end (point)))
                ((not prettytex--current))
                ((prettytex--can-fontify-edit-p))
                (stop (window-end))
                ((<= (window-start) end stop))
                (line (line-beginning-position))
                ((<= (- end line) 1024))
                (from (max line (- end 2)))
                (to (min (line-end-position) (1+ end)))
                ((text-property-any from to 'fontified nil))
                ((not (text-property-not-all line from 'fontified t)))
                ((cl-some #'prettytex--displayed-rows-p
                          (overlays-in (max (point-min) (window-start) (- end 4096))
                                       (min (point-max) stop (+ end 4096)))))
                ((not (input-pending-p))))
      (jit-lock-fontify-now line to))))

(defun prettytex--change (beg end old-length)
  (setq prettytex--prose-end nil)
  (when (memq prettytex-display '(pretty hybrid))
    (when prettytex-edit--exposed (prettytex-edit--restore))
    ;; Programmatic edits need not go through the command loop.
    (prettytex--resume-editing t)
    (let ((old prettytex--current))
      (if (and old (< (car old) beg) (< (+ beg old-length) (cdr old)))
          ;; The fragment is already open for editing.  Keep it open
          ;; and let `prettytex--move' check its new bounds on exit.
          (progn
            (when prettytex-edit--active (prettytex-edit--changed beg end))
            (when (and prettytex--cell-edit
                       (or (not (prettytex--cell-contains-p beg end))
                           (and (prettytex--editing-row-p)
                                (not (equal (nth 4 prettytex--cell-edit)
                                            (prettytex-edit--row-end
                                             (overlay-end (car prettytex--cell-edit))
                                             (overlay-start (cadr prettytex--cell-edit))))))))
              (prettytex--clear-edit-space))
            (setq prettytex--current (cons (car old) (+ (cdr old) (- end beg old-length)))))
        (prettytex--clear-edit-space)
        (setq prettytex--current nil)
        ;; A paste, replacement or secondary cursor can edit another
        ;; paragraph before post-command has restored the open formula.
        (when (and old (or (<= (+ beg old-length) (car old))
                           (>= beg (cdr old))))
          (let* ((shift (if (>= beg (cdr old)) 0 (- end beg old-length)))
                 (a (max (point-min) (+ (car old) shift)))
                 (b (min (point-max) (+ (cdr old) shift))))
            (when (< a b)
              (jit-lock-refontify a b)
              (prettytex--queue-region a b))))
        (when (and (prettytex--invalidate-edit beg end) prettytex--rows-seen
                   (= (+ old-length (- end beg)) 1))
          (setq prettytex--prose-end end))))))

(defun prettytex--clear (&optional keep-previews)
  (prettytex-edit--restore)
  (prettytex--cancel-idle)
  (prettytex--resume-editing t)
  (prettytex--clear-edit-space)
  (when-let* (((not keep-previews))
              (clear (prettytex-adapter-clear prettytex--adapter)))
    (funcall clear))
  (when prettytex--scroll-timer (cancel-timer prettytex--scroll-timer))
  (setq prettytex--scroll-timer nil)
  (when prettytex--resume-timer (cancel-timer prettytex--resume-timer))
  (setq prettytex--pending nil prettytex--pending-tail nil prettytex--resume-timer nil)
  (setq prettytex--current nil prettytex--prose-end nil prettytex--rows-seen nil)
  (when prettytex--flow-overlays (clrhash prettytex--flow-overlays))
  (save-restriction
    (widen)
    (remove-overlays (point-min) (point-max) 'prettytex-math t)))

(defvar-local prettytex--before-refresh-hook nil)

(defun prettytex--refresh (&optional keep-previews)
  "Refresh visible math first.  KEEP-PREVIEWS retains compatible preview jobs."
  (prettytex--clear keep-previews)
  (run-hooks 'prettytex--before-refresh-hook)
  (when (memq prettytex-display '(pretty hybrid))
    (jit-lock-refontify)
    ;; Resolve an actual glyph before char-displayable-p looks up fallback
    ;; fonts.  On macOS querying the font name alone can leave faces unrealized.
    (when (and (not noninteractive) (display-graphic-p)) (face-font 'default nil ?0))
    ;; Redisplay may reuse fontified text.  Do not depend on a new JIT
    ;; request for each line after tearing down the display overlays.
    (let ((windows (get-buffer-window-list nil nil 'visible)))
      (if (not windows)
          (prettytex--fontify (point) (point))
        (dolist (win windows)
          (let* ((start (min (point-max) (max (point-min) (window-start win))))
                 ;; A window not yet displayed can report the buffer end.
                 (end (min (or (window-end win) (point-max))
                           (save-excursion
                             (goto-char start)
                             (forward-line (window-body-height win))
                             (point)))))
            (when (< start end)
              (prettytex--fontify start end))
            (when-let* ((keep-previews)
                        (resize (prettytex-adapter-resize prettytex--adapter))
                        ((memq resize window-size-change-functions)))
              (funcall resize win))))))))

(defun prettytex--reset-notation ()
  (when prettytex--adapter
    (clrhash prettytex--cache)
    (prettytex--refresh)))

;;;###autoload
(defun prettytex-set-math-spacing (style)
  "Set math spacing in this buffer.  Use `default' to follow the global style."
  (interactive
   (list (intern (completing-read "Math spacing: " '("tex" "compact" "auto" "default")
                                 nil t nil nil "default"))))
  (pcase style
    ('default (kill-local-variable 'prettytex-math-spacing))
    ((or 'auto 'tex 'compact) (setq-local prettytex-math-spacing style))
    (_ (user-error "Unknown math spacing style")))
  (when prettytex--adapter (prettytex--refresh t)))

;;;###autoload
(defun prettytex-set-fraction-style (style)
  "Set STYLE locally.  Use `default' to follow the global setting.
Nil selects source in Pretty and LaTeX in Hybrid."
  (interactive
   (list (pcase (completing-read "Fractions: "
                                 '("compact" "linear" "latex" "default") nil t nil nil "default")
           ("compact" 'compact) ("linear" 'linear) ("default" 'default) ("latex" nil))))
  (pcase style
    ('default (kill-local-variable 'prettytex-fraction-style))
    ((or 'compact 'linear 'nil) (setq-local prettytex-fraction-style style))
    (_ (user-error "Unknown fraction style")))
  (when prettytex--adapter (prettytex--refresh)))

(defun prettytex--rules-changed (profile)
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (when (and prettytex--adapter
                 (or (null profile) (eq profile prettytex-preamble-profile)
                     (not prettytex-preamble-profile)))
        (when-let* ((rescan (prettytex-adapter-rescan prettytex--adapter)))
          (funcall rescan))
        (prettytex--reset-notation)))))

(defvar-local prettytex--handlers nil)

(defun prettytex--handlers-active-p (group)
  (cl-some (lambda (buf) (memq group (buffer-local-value 'prettytex--handlers buf)))
           (buffer-list)))

(defun prettytex--release-handlers (group)
  "Remove GROUP's global hooks and advice when its last buffer detaches."
  (when (memq group prettytex--handlers)
    (setq prettytex--handlers (delq group prettytex--handlers))
    (unless prettytex--handlers
      (remove-hook 'kill-buffer-hook #'prettytex--release-all t)
      (remove-hook 'change-major-mode-hook #'prettytex--release-all t))
    (unless (prettytex--handlers-active-p group)
      (pcase-dolist (`(,target ,fn ,where) (symbol-value group))
        (if where (advice-remove target fn) (remove-hook target fn))))))

(defun prettytex--release-all ()
  (mapc #'prettytex--release-handlers prettytex--handlers))

(defun prettytex--use-handlers (group)
  "Subscribe this buffer to GROUP, a symbol naming (TARGET FN [WHERE]) entries.
WHERE denotes advice.  Both add-hook and advice-add deduplicate named
functions, including advice pending on an unloaded AUCTeX library."
  (unless (memq group prettytex--handlers)
    (push group prettytex--handlers)
    (add-hook 'kill-buffer-hook #'prettytex--release-all nil t)
    (add-hook 'change-major-mode-hook #'prettytex--release-all nil t)
    (pcase-dolist (`(,target ,fn ,where) (symbol-value group))
      (if where (advice-add target where fn) (add-hook target fn)))))

(defun prettytex--fill-source (fn beg end &rest args)
  "Let FN measure the original math in BEG..END when filling a paragraph."
  (if (not (and prettytex--adapter (memq prettytex-display '(pretty hybrid))))
      (apply fn beg end args)
    (prettytex--resume-editing t)
    (prettytex-edit--uncover)
    (prettytex--clear-cell-edit)
    (let ((prettytex-edit--exposed nil))
      (prettytex-edit--expose beg end)
      (unwind-protect
          ;; Changes during fill must not restore the surrounding overlays.
          (let ((prettytex-edit--exposed nil)) (apply fn beg end args))
        (prettytex-edit--restore)))))

(defconst prettytex--core-handlers
  '((prettytex--rules-changed-hook prettytex--rules-changed)
    (fill-region-as-paragraph prettytex--fill-source :around)))

(defun prettytex-core-stop ()
  "Detach the current adapter and discard only this buffer's display state."
  (when prettytex--adapter
    (prettytex-wide--disable)
    (prettytex-edit--setup nil)
    (prettytex--release-handlers 'prettytex--core-handlers)
    (when (and prettytex--cache-timer
               (not (prettytex--handlers-active-p 'prettytex--core-handlers)))
      (cancel-timer prettytex--cache-timer)
      (setq prettytex--cache-timer nil))
    (remove-hook 'text-scale-mode-hook #'prettytex--recenter t)
    (remove-hook 'window-size-change-functions #'prettytex--resize-math t)
    (remove-hook 'window-buffer-change-functions #'prettytex--resize-math t)
    (remove-hook 'window-configuration-change-hook #'prettytex--resize-math t)
    (setq prettytex--flow-overlays nil prettytex--flow-width nil)
    (remove-hook 'window-scroll-functions #'prettytex--scroll t)
    (remove-hook 'prettytex--profile-changed-hook #'prettytex--reset-notation t)
    (remove-hook 'pre-command-hook #'prettytex--resume-editing t)
    (remove-hook 'post-command-hook #'prettytex--move t)
    (remove-hook 'post-command-hook #'prettytex--fontify-near-rows t)
    (remove-hook 'after-change-functions #'prettytex--change t)
    (remove-hook 'change-major-mode-hook #'prettytex-core-stop t)
    (remove-hook 'kill-buffer-hook #'prettytex-core-stop t)
    (jit-lock-unregister #'prettytex--fontify)
    (prettytex--clear)
    (setq prettytex--cache nil prettytex--adapter nil)))

(defvar prettytex--ns-frame-fonts (make-hash-table :test #'eq :weakness 'key)
  "Frame fonts seen before the initial glyph lookup on macOS.")

(defun prettytex-core-start (adapter)
  "Attach ADAPTER to the current buffer before the first rendering pass."
  (when prettytex--adapter (error "PrettyTeX adapter already active"))
  ;; In Emacs 30 NS a fallback lookup for 𝔽 can crash in face_for_char
  ;; before the first redisplay after setting the frame font.  Do this
  ;; before registering our fontifier, once per frame font change.
  (when (eq window-system 'ns)
    (let* ((frame (selected-frame))
           (font (frame-parameter frame 'font)))
      (unless (equal font (gethash frame prettytex--ns-frame-fonts 'unseen))
        (puthash frame font prettytex--ns-frame-fonts)
        (redisplay t))))
  (setq prettytex--adapter adapter
        prettytex--cache (make-hash-table :test #'equal))
  (prettytex--use-handlers 'prettytex--core-handlers)
  (prettytex-edit--setup t)
  (add-hook 'text-scale-mode-hook #'prettytex--recenter nil t)
  (add-hook 'window-scroll-functions #'prettytex--scroll nil t)
  (add-hook 'prettytex--profile-changed-hook #'prettytex--reset-notation nil t)
  (add-hook 'pre-command-hook #'prettytex--resume-editing -90 t)
  (add-hook 'post-command-hook #'prettytex--move nil t)
  (add-hook 'post-command-hook #'prettytex--fontify-near-rows 96 t)
  (add-hook 'after-change-functions #'prettytex--change nil t)
  (add-hook 'change-major-mode-hook #'prettytex-core-stop nil t)
  (add-hook 'kill-buffer-hook #'prettytex-core-stop nil t)
  (jit-lock-register #'prettytex--fontify)
  (prettytex--refresh))

(provide 'prettytex-core)
;;; prettytex-core.el ends here
