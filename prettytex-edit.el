;;; prettytex-edit.el --- Edit one mathematical argument -*- lexical-binding: t; -*-

;;; Code:
(require 'prettytex-render)
(defvar prettytex--current)

(cl-defstruct prettytex-edit--state tree slots tick left right)
(defvar-local prettytex-edit--active nil)

(defun prettytex-edit--uncover ()
  "Remove both sides together, even after deletion of a delimiter."
  (when-let* ((state prettytex-edit--active)
              (left (prettytex-edit--state-left state)))
    (delete-overlay left)
    (delete-overlay (prettytex-edit--state-right state))
    (setf (prettytex-edit--state-left state) nil
          (prettytex-edit--state-right state) nil)))

(defun prettytex-edit--clear ()
  (prettytex-edit--uncover)
  (setq prettytex-edit--active nil))

(defun prettytex-edit--plan (beg end)
  "Index explicit arguments of top-level scripts and fractions at BEG..END.
Keep offsets only for the open expression, never for macro expansions."
  (when (and (<= (point-min) beg end (point-max))
             (<= 5 (- end beg) 1024))
    (save-match-data
      (save-excursion
        (goto-char beg)
        (let* ((case-fold-search nil)
               (n (cond ((looking-at-p (rx "\\(")) 2)
                        ((and (eq (char-after) ?$) (not (eq (char-after (1+ beg)) ?$))) 1)))
               (start (and n (+ beg n))))
          (when (and start (<= end (line-end-position))
                     (re-search-forward (rx (or (any "^_") (seq "\\" (? (any "dtcs")) "frac"))
                                            (* blank) "{") end t))
            (let* ((body (buffer-substring-no-properties start (- end n)))
                   (env (prettytex--environment-at beg))
                   (prettytex--auto-rules (if env (car env) prettytex--auto-rules))
                   spans slots
                   (prettytex--argument-observer
                    (lambda (children a b)
                      (push (list children (+ start a) (+ start b)) spans)))
                   (tree (prettytex--parse body)))
              (dolist (node tree)
                (dolist (index (pcase (car node) ('fraction '(2 3)) ('script '(2))))
                  (when-let* ((children (nth index node))
                              (span (assq children spans)))
                    (let ((a (cadr span)) (b (caddr span)))
                      (when (eq (car node) 'script)
                        (goto-char a)
                        (skip-chars-backward " \t" start)
                        (setq a (and (eq (char-before) (cadr node)) (1- (point)))))
                      (when a (push (list a b node index) slots))))))
              (when slots
                (make-prettytex-edit--state :tree tree :slots slots
                                            :tick (buffer-chars-modified-tick))))))))))

(defun prettytex-edit--sides (tree slot)
  "Lay out TREE with a unique, temporary gap at SLOT.
The renderer retains its normal grouping rules.  No marker enters the buffer."
  (let* ((target (nth 2 slot))
         (hole (list 'literal (propertize "x" 'prettytex-edit-hole t)))
         (replacement (if (eq (car target) 'script) hole
                        (let ((copy (copy-sequence target)))
                          (setf (nth (nth 3 slot) copy) (list hole))
                          copy)))
         (prettytex-fraction-style 'linear)
         (prettytex-paired-scripts nil)
         (text (prettytex--render (mapcar (lambda (x) (if (eq x target) replacement x))
                                          tree)
                                  (display-graphic-p) t))
         (at (and text (text-property-any 0 (length text) 'prettytex-edit-hole t text))))
    (when (and at (not (string-search "\n" text))
               (not (text-property-any (1+ at) (length text) 'prettytex-edit-hole t text)))
      (cons (substring text 0 at) (substring text (1+ at))))))

(defun prettytex-edit--side (beg end text)
  (let ((ov (make-overlay beg end nil t nil)))
    (overlay-put ov 'prettytex-edit-side (- end beg))
    (overlay-put ov 'face (if (display-graphic-p) (prettytex--prepare-glyphs text) 'default))
    (overlay-put ov 'display text)
    ov))

(defun prettytex-edit--inside (state beg end)
  (when-let* ((left (prettytex-edit--state-left state))
              (right (prettytex-edit--state-right state)))
    (and (<= (overlay-end left) beg end (overlay-start right))
         (= (- (overlay-end left) (overlay-start left)) (overlay-get left 'prettytex-edit-side))
         (= (- (overlay-end right) (overlay-start right)) (overlay-get right 'prettytex-edit-side)))))

(defun prettytex-edit--changed (beg end)
  "Never let a change to the surrounding source remain hidden."
  (when-let* ((state prettytex-edit--active))
    (unless (and (prettytex-edit--inside state beg end)
                 (< (overlay-end (prettytex-edit--state-left state)) beg)
                 (< end (overlay-start (prettytex-edit--state-right state)))
                 (save-excursion (goto-char beg) (not (re-search-forward (rx (any "{}$\n")) end t))))
      (prettytex-edit--clear))))

(defun prettytex-edit--move ()
  "Reuse the two display strings for the whole stay in one argument."
  (when-let* ((state prettytex-edit--active) (bounds prettytex--current))
    (cond
     ((or (use-region-p) (bound-and-true-p isearch-mode)
          (bound-and-true-p multiple-cursors-mode)
          (not (<= (point-min) (car bounds) (point) (1- (cdr bounds)) (point-max))))
      (prettytex-edit--uncover))
     ((and (prettytex-edit--inside state (point) (point))
           (< (point) (overlay-start (prettytex-edit--state-right state)))))
     (t
      (prettytex-edit--uncover)
      (unless (= (buffer-chars-modified-tick) (prettytex-edit--state-tick state))
        (setq state (prettytex-edit--plan (car bounds) (cdr bounds))
              prettytex-edit--active state))
      (when-let* ((state)
                  (slot (cl-find-if (lambda (s) (<= (car s) (point) (1- (cadr s))))
                                    (prettytex-edit--state-slots state)))
                  (sides (prettytex-edit--sides (prettytex-edit--state-tree state) slot)))
        (setf (prettytex-edit--state-left state)
              (prettytex-edit--side (car bounds) (car slot) (car sides))
              (prettytex-edit--state-right state)
              (prettytex-edit--side (cadr slot) (cdr bounds) (cdr sides))))))))

(defun prettytex-edit--enter (beg end)
  (setq prettytex-edit--active (prettytex-edit--plan beg end))
  (when prettytex-edit--active (prettytex-edit--move)))

(defconst prettytex-edit--row-opener
  (rx "\\begin{" (group (or "align" "align*" "aligned" "cases")) "}"))

(defun prettytex-edit--row-spec (body tree)
  "Identify a single supported alignment and its parsed row count."
  (when (string-match prettytex-edit--row-opener body)
    (let* ((name (match-string 1 body))
           (nodes (if (eq (caar tree) 'grid-expression) (nth 2 (car tree)) tree))
           (node (if (equal name "cases")
                     (cl-find-if (lambda (item) (and (eq (car item) 'grid)
                                                     (equal (cadr item) name))) nodes)
                   (assq 'rows nodes)))
           (count (length (nth 2 node))))
      (when (and (> count 1)
                 (not (cl-some (lambda (item)
                                 (and (not (eq item node)) (memq (car item) '(rows grid))))
                               nodes)))
        (cons name count)))))

(defun prettytex-edit--row-bounds (beg end spec)
  "Map original source rows to offsets from BEG, before whitespace folding.
Keep indentation and the row terminator editable.  Require agreement with
the parsed row count and decline nested environments."
  (save-excursion
    (save-match-data
      (goto-char beg)
      (let ((case-fold-search nil) (ends (make-hash-table :test #'eql))
            (close (concat "\\end{" (car spec) "}")) done)
        (when (search-forward (concat "\\begin{" (car spec) "}") end t)
          (catch 'ambiguous
            (while (not done)
              (when (looking-at "[ \t]*\n") (goto-char (match-end 0)))
              (let ((start (point)))
                (unless (re-search-forward
                         (rx "\\" (or "\\" (seq (or "begin" "end" "substack") "{"))) end t)
                  (throw 'ambiguous nil))
                (let* ((boundary (match-beginning 0))
                       (stop (cond
                              ((eq (char-before) ?\\)
                               (when (and (equal (car spec) "cases")
                                          (looking-at (rx (* blank) "[" (+ digit) (or "pt" "mm") "]")))
                                 (goto-char (match-end 0)))
                               (point))
                              ((progn (goto-char boundary) (looking-at-p (regexp-quote close)))
                               (setq done t)
                               (skip-chars-backward " \t\r\n" start)
                               (point))
                              (t (throw 'ambiguous nil)))))
                  (when (< start stop)
                    (when (save-excursion (goto-char start) (search-forward "\n" stop t))
                      (throw 'ambiguous nil))
                    (puthash (- start beg) (- stop beg) ends)))))
            (when (= (hash-table-count ends) (cdr spec)) ends)))))))

(defun prettytex-edit--row-end (start stop)
  "Recognize the original terminator or a structural edit in START..STOP."
  (if (or (not (<= (point-min) start stop (point-max))) (> (- stop start) 4096)) 'changed
    (save-match-data
      (save-excursion
        (goto-char start)
        (let ((case-fold-search nil))
          (when (re-search-forward
                 (rx (or "\n" "%" "\\begin{" "\\end{"
                         (group "\\\\" (? (* blank) "[" (+ digit) (or "pt" "mm") "]"))))
                 stop t)
            (if (and (match-beginning 1) (= (point) stop))
                (match-string-no-properties 1)
              'changed)))))))

(defun prettytex-edit--row-prefix (line)
  "Keep centering and height struts at the start of LINE."
  (let ((i 0))
    (while (and (< i (length line))
                (let ((space (get-text-property i 'display line)))
                  (and (eq (car-safe space) 'space)
                       (or (plist-get (cdr space) :align-to)
                           (equal (plist-get (cdr space) :width) '(0))))))
      (cl-incf i))
    (substring line 0 i)))

(defun prettytex-edit--row-parts (text spec index heights)
  "Split TEXT around logical row INDEX, retaining its neighboring rows.
HEIGHTS records how many display lines belong to each aligned row.
Two branches can use a third line solely for the middle of the brace."
  (let* ((cases (equal (car spec) "cases"))
         (count (cdr spec))
         (n (1+ (cl-count ?\n text)))
         (middle (and cases (= count 2) (= n 3)))
         (row (cond (heights (apply #'+ (seq-take heights index)))
                    ((and middle (= index 1)) 2)
                    (t index)))
         (height (or (nth index heights) 1)))
    (when (if heights
              (and (length= heights count) (= n (apply #'+ heights)))
            (or middle (= n count)))
      (let ((start 0))
        (dotimes (_ row) (setq start (1+ (string-search "\n" text start))))
        (let* ((end (or (string-search "\n" text start) (length text)))
               (line (substring text start end))
               (brace (and cases (string-match "[⎧⎪⎨⎩]" line)))
               (prefix (if brace (substring line 0 (1+ brace))
                         (prettytex-edit--row-prefix line)))
               (above (/ (1- height) 2)))
          (dotimes (_ (1- height))
            (setq end (or (string-search "\n" text (1+ end)) (length text))))
          (when (or (not cases) brace)
            (cons (concat (substring text 0 start) prefix (make-string above ?\n))
                  (concat (make-string (- height above 1) ?\n) (substring text end)))))))))

(defun prettytex-edit--cursor-column ()
  "Measure the distance from the formula to point before the idle display."
  (when-let* ((bounds prettytex--current)
              ((display-graphic-p))
              ((eq (window-buffer) (current-buffer)))
              ((<= (max (point-min) (line-beginning-position) (window-start))
                   (car bounds) (point) (1- (cdr bounds)) (line-end-position)))
              ((<= (- (cdr bounds) (car bounds)) 1024))
              ((save-excursion
                 (goto-char (car bounds))
                 (looking-at-p (rx (or "\\(" (seq "$" (not "$"))))))))
    (if (= (point) (car bounds)) 0
      (car (window-text-pixel-size nil (car bounds) (point) t nil nil t)))))

(defun prettytex-edit--anchor (ov column)
  "Keep the idle cursor at the nearest available glyph to COLUMN.
Do not split a composition or change the actual buffer position."
  (when-let* ((column)
              ((overlay-get ov 'prettytex-math))
              (text (overlay-get ov 'display))
              ((and (stringp text) (< 1 (length text) 1025)
                    (not (string-search "\n" text))
                    (not (text-property-not-all 0 (length text) 'composition nil text))))
              (limit (length text)))
    (let ((lo 0) (hi limit) (left 0) (right nil))
      (while (> (- hi lo) 1)
        (let* ((mid (/ (+ lo hi) 2))
               (width (string-pixel-width (substring text 0 mid))))
          (if (<= width column)
              (setq lo mid left width)
            (setq hi mid right width))))
      (let ((index (if (and right (< (- right column) (- column left))) hi lo))
            (copy (copy-sequence text)))
        (put-text-property index (1+ index) 'cursor (- (point) (overlay-start ov)) copy)
        (overlay-put ov 'display copy)))))

(defvar-local prettytex-edit--exposed nil
  "Original overlay strings suppressed while selecting source.")

(defun prettytex-edit--restore ()
  (dolist (entry prettytex-edit--exposed)
    (let ((ov (car entry)))
      (when (overlay-buffer ov)
        (overlay-put ov 'display (nth 1 entry))
        (overlay-put ov 'before-string (nth 2 entry))
        (overlay-put ov 'after-string (nth 3 entry)))))
  (setq prettytex-edit--exposed nil))

(declare-function prettytex--expose-row "prettytex-core" ())

(defun prettytex-edit--expose (beg end)
  "Make original math in BEG..END visible without changing the selection."
  (prettytex--expose-row)
  (dolist (ov (overlays-in beg end))
    (when (and (overlay-get ov 'prettytex-math) (overlay-get ov 'display))
      (push (list ov (overlay-get ov 'display)
                  (overlay-get ov 'before-string) (overlay-get ov 'after-string))
            prettytex-edit--exposed)
      (overlay-put ov 'display nil)
      (overlay-put ov 'before-string nil)
      (overlay-put ov 'after-string nil))))

(defun prettytex-edit--click-position (ov text index)
  "Map an unambiguous argument in TEXT at INDEX to its source in OV."
  (when-let* (((stringp text)) ((<= 0 index (1- (length text))))
              ((not (get-text-property index 'composition text)))
              (state (prettytex-edit--plan (overlay-start ov) (overlay-end ov))))
    (let (hits)
      (dolist (slot (prettytex-edit--state-slots state))
        (when-let* ((nodes (nth (nth 3 slot) (nth 2 slot)))
                    (value (prettytex--render nodes (display-graphic-p) t))
                    ((not (string-empty-p value)))
                    (start (string-search value text))
                    ((<= start index (1- (+ start (length value)))))
                    ((not (string-search value text (1+ start)))))
          (save-excursion
            (goto-char (car slot))
            (when (search-forward "{" (cadr slot) t)
              (let ((raw (buffer-substring-no-properties (point) (1- (cadr slot)))))
                (push (+ (point) (if (equal raw value) (- index start) 0)) hits))))))
      (when (length= hits 1) (car hits)))))

(defun prettytex-edit--row-click (ov text index)
  "Return the beginning of a row clicked in OV, including either cover."
  (when-let* ((spec (overlay-get ov 'prettytex-row-spec))
              ((not (overlay-get ov 'prettytex-wrapped)))
              (side (or (overlay-get ov 'prettytex-row-side) 'whole))
              (start (if (eq side 'whole) (overlay-start ov) (car prettytex--current)))
              (end (if (eq side 'whole) (overlay-end ov) (cdr prettytex--current)))
              ((<= (point-min) start end (point-max)))
              (ends (prettytex-edit--row-bounds start end spec)))
    (let* ((prefix (overlay-get ov 'before-string))
           (heights (overlay-get ov 'prettytex-row-heights))
           (count (cdr spec))
           (n (or (overlay-get ov 'prettytex-row-count)
                  (1+ (+ (cl-count ?\n prefix) (cl-count ?\n (overlay-get ov 'display))))))
           (line (cond ((eq side 'right) (- n 1 (cl-count ?\n text :start index)))
                       ((eq prefix text) (cl-count ?\n text :end index))
                       (t (+ (cl-count ?\n prefix) (cl-count ?\n text :end index)))))
           (row (cond (heights
                       (cl-loop for h in heights for i from 0
                                when (< line h) return i else do (cl-decf line h)))
                      ((= n count) line)
                      ((and (= count 2) (= n 3) (equal (car spec) "cases"))
                       (pcase line (0 0) (2 1))))))
      (when (and row (<= 0 row) (< row count))
        (let ((offset (nth row (sort (hash-table-keys ends) #'<))))
          (save-excursion
            (goto-char (+ start offset))
            (skip-chars-forward " \t" (+ start (gethash offset ends)))
            (point)))))))

(declare-function prettytex--move "prettytex-core" ())
(defun prettytex-edit-click (event)
  "Start editing a visible argument or alignment row clicked with EVENT."
  (interactive "e")
  (let* ((pos (event-start event))
         (hit (posn-string pos)))
    (mouse-set-point event)
    (when (and hit (bound-and-true-p prettytex--adapter))
      (let* ((text (car hit))
             (ov (cl-find-if (lambda (item)
                               (or (and (overlay-get item 'prettytex-math)
                                        (eq text (overlay-get item 'display)))
                                   (and (overlay-get item 'prettytex-row-spec)
                                        (eq text (overlay-get item 'before-string)))))
                             (overlays-in (max (point-min) (1- (point)))
                                          (min (point-max) (1+ (point))))))
             (dest (and ov (if (overlay-get ov 'prettytex-row-spec)
                               (prettytex-edit--row-click ov text (cdr hit))
                             (prettytex-edit--click-position ov text (cdr hit))))))
        (when dest (goto-char dest))
        (prettytex--move)))))

(defconst prettytex-edit--map
  (let ((map (make-sparse-keymap)))
    (define-key map [mouse-1] #'prettytex-edit-click)
    map))

(defvar isearch-other-end)
(defvar isearch-success)
(declare-function mc/all-fake-cursors "multiple-cursors-core" (&optional start end))
(declare-function prettytex--resume-editing "prettytex-core" (&optional discard))

(defun prettytex-edit--search ()
  "Reveal an isearch hit, including a match ending at a math boundary."
  (prettytex-edit--restore)
  (when (and (bound-and-true-p isearch-mode) isearch-success isearch-other-end)
    (prettytex--resume-editing t)
    (prettytex-edit--uncover)
    (prettytex-edit--expose (min (point) isearch-other-end)
                            (max (point) isearch-other-end))))

(defun prettytex-edit--replace ()
  "Temporarily expose the source offered by query-replace."
  (when (match-beginning 0)
    (save-match-data
      (let ((beg (match-beginning 0)) (end (match-end 0)))
        (prettytex--resume-editing t)
        (prettytex-edit--uncover)
        (prettytex-edit--restore)
        (prettytex-edit--expose beg end)))))

(defun prettytex-edit--cursors ()
  "Show source under secondary cursors after their commands have run."
  (when (and (bound-and-true-p multiple-cursors-mode)
             (not (bound-and-true-p mc--executing-command-for-fake-cursor))
             (fboundp 'mc/all-fake-cursors))
    (prettytex-edit--uncover)
    (dolist (cursor (mc/all-fake-cursors))
      (let ((region (overlay-get cursor 'region-overlay)))
        (when (and (overlayp region) (overlay-buffer region))
          (prettytex-edit--expose (overlay-start region) (overlay-end region))))
      (prettytex-edit--expose (overlay-start cursor) (overlay-end cursor)))))

(defconst prettytex-edit--hooks
  '((isearch-update-post-hook prettytex-edit--search)
    (isearch-mode-end-hook prettytex-edit--restore)
    (replace-update-post-hook prettytex-edit--replace)
    (multiple-cursors-mode-enabled-hook prettytex-edit--cursors)
    (multiple-cursors-mode-disabled-hook prettytex-edit--restore)
    (post-command-hook prettytex-edit--cursors 95)))

(defun prettytex-edit--setup (enable)
  (pcase-dolist (`(,hook ,fn . ,depth) prettytex-edit--hooks)
    (if enable (add-hook hook fn (car depth) t) (remove-hook hook fn t))))

(provide 'prettytex-edit)
;;; prettytex-edit.el ends here
