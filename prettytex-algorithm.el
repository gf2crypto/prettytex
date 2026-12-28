;;; prettytex-algorithm.el --- Literal algorithm2e and cryptocode blocks -*- lexical-binding: t; -*-

;;; Commentary:
;; Keep source offsets and labels in the parse tree.  Resolve build numbers
;; only when displaying it.  A row is (OFFSET DEPTH KEYWORD CONTENT LABEL).
;; Reject an incomplete block as a whole, including every parallel procedure.

;;; Code:
(require 'prettytex-parser)
(require 'prettytex-tex)

(defvar-local prettytex--algorithm-number-function nil
  "Optional reader of a label KEY at POS with the expected counter TYPE.")

(defconst prettytex--algorithm-opener
  (rx bos (* blank) "\\begin{" (group (or "algorithm" "algorithm*" "pchstack")) "}"))

(defconst prettytex--algorithm-words
  '(("caption" "Algorithm" "Алгоритм") ("KwData" "Data" "Вход")
    ("KwIn" "Input" "Вход") ("KwInput" "Input" "Вход")
    ("KwOut" "Output" "Выход") ("KwOutput" "Output" "Выход")
    ("KwResult" "Result" "Результат") ("Return" "return" "вернуть")
    ("For" "for" "для") ("ForEach" "foreach" "для каждого")
    ("While" "while" "пока") ("If" "if" "если") ("Else" "else" "иначе")
    ("then" "then" "то") ("do" "do" "выполнить") ("KwTo" "to" "до")))

(defun prettytex--algorithm-word (key)
  (let ((ru (prettytex--russian-labels-p)))
    (list 'style "textbf"
          (list (list 'table-text (nth (if ru 2 1) (assoc key prettytex--algorithm-words)))))))

(defun prettytex--algorithm-text (text origin &optional math)
  "Read one line using ORIGIN's notation and the ordinary formula parser."
  (with-current-buffer origin
    (let ((case-fold-search nil)
          (text (string-trim (subst-char-in-string ?\n ?\s text))))
      (or (prettytex--parse-sequence text nil nil (not math)) (throw 'unsupported nil)))))

(defun prettytex--algorithm-space ()
  (skip-chars-forward " \t\r\n"))

(defun prettytex--algorithm-group ()
  (or (prettytex--tex-group) (throw 'unsupported nil)))

(defun prettytex--algorithm-label (pattern)
  (prettytex--algorithm-space)
  (when (looking-at pattern)
    (prog1 (cons (match-string-no-properties 1) (1- (point)))
      (goto-char (match-end 0)))))

(defun prettytex--algorithm-steps (origin close)
  "Read an algorithm2e body up to CLOSE in the temporary source buffer."
  (let (rows caption)
    (cl-labels
        ((fail () (throw 'unsupported nil))
         (text (s) (prettytex--algorithm-text s origin))
         (block (depth)
           (prettytex--algorithm-space)
           (unless (and (< depth 12) (eq (char-after) ?{)) (fail))
           (forward-char)
           (let ((before rows))
             (sequence (1+ depth))
             (when (or (eq before rows) (not (eq (char-after) ?}))) (fail)))
           (forward-char))
         (sequence (depth)
           (prettytex--algorithm-space)
           (while (and (not (eobp)) (not (eq (char-after) ?})) (not (looking-at-p close)))
             (let* ((start (1- (point)))
                    (key (when (looking-at (rx "\\" (group (+ alpha))))
                           (match-string-no-properties 1))))
               (cond
                ((member key '("caption" "KwData" "KwInput" "KwOutput" "KwResult" "KwIn" "KwOut"))
                 (when (> depth 0) (fail))
                 (goto-char (match-end 0))
                 (if (equal key "caption")
                     (progn
                       (when caption (fail))
                       (setq caption t)
                       (push (list start 0 key (text (prettytex--algorithm-group))
                                   (prettytex--algorithm-label prettytex-tex-label-regexp)) rows))
                   (let* ((body (prettytex--algorithm-group))
                          (base (- (point) (length body) 2)))
                     (dolist (line (split-string body (rx "\\\\")))
                       (let ((offset (+ base (- (length line) (length (string-trim-left line))))))
                         (push (list (if key start offset) (if key 0 1) key (text line)) rows))
                       (setq key nil)
                       (cl-incf base (+ (length line) 2))))))
                ((member key '("If" "eIf" "For" "ForEach" "While"))
                 (goto-char (match-end 0))
                 (let* ((condition (prettytex--algorithm-group))
                        (range (and (equal key "For")
                                    (split-string condition (rx "\\KwTo" (+ space))))))
                   (push (list start depth (if (equal key "eIf") "If" key)
                               (if (length= range 2)
                                   (list (text (car range)) (text (cadr range)))
                                 (list (text condition)))) rows))
                 (block depth)
                 (when (equal key "eIf")
                   (prettytex--algorithm-space)
                   (push (list (1- (point)) depth "Else" nil) rows)
                   (block depth)))
                (t
                 ;; One statement per source line.  In particular, never
                 ;; interpret a math spacing command as a step boundary.
                 (if (member key '("KwRet" "Return"))
                     (progn (goto-char (match-end 0)) (setq key "Return"))
                   (setq key nil))
                 (let ((beg (point)))
                   (unless (re-search-forward
                            (rx "\\;" (* blank) (or eol (literal "}"))) (line-end-position) t)
                     (fail))
                   (let ((end (match-beginning 0)) label)
                     (goto-char beg)
                     (when (re-search-forward prettytex-tex-line-label-regexp end t)
                       (setq label (cons (match-string-no-properties 1) (1- (match-beginning 0))))
                       (skip-chars-forward " \t" end)
                       (unless (= (point) end) (fail)))
                     (push (list start depth key
                                 (text (buffer-substring-no-properties
                                        beg (if label (1+ (cdr label)) end))) label) rows)
                     (goto-char (+ end 2)))))))
             (prettytex--algorithm-space))))
      (sequence 0)
      (unless rows (fail))
      (nreverse rows))))

(defun prettytex--procedure-column (origin)
  "Read a literal procedure with math rows separated by double backslashes."
  (let* ((start (1- (point)))
         (title (progn (forward-char (length "\\procedure")) (prettytex--algorithm-group)))
         (content (prettytex--algorithm-group))
         (base (- (point) (length content) 2))
         (rows (list (list start 0 "title" (prettytex--algorithm-text title origin)))))
    (dolist (line (split-string content (rx "\\\\")))
      (let* ((trimmed (string-trim-left line))
             (offset (+ base (- (length line) (length trimmed))))
             (depth 0) key)
        (while (string-match (rx bos "\\pcind" (+ space)) trimmed)
          (cl-incf depth)
          (setq trimmed (substring trimmed (match-end 0))))
        (cond
         ((string-match (rx bos "\\pcreturn" (+ space)) trimmed)
          (setq key "Return" trimmed (substring trimmed (match-end 0))))
         ((string-match (rx bos "\\pcif" (+ space)) trimmed)
          (setq key "pcif" trimmed (substring trimmed (match-end 0)))))
        (let ((parts (and (equal key "pcif")
                          (split-string trimmed (rx "\\pcthen" (+ space))))))
          (when (> (length parts) 2) (throw 'unsupported nil))
          (when (cdr parts)
            (if (string-match (rx bos "\\pcreturn" (+ space)) (cadr parts))
                (setcar (cdr parts) (substring (cadr parts) (match-end 0)))
              (setq key "pcif-then")))
          (push (list offset depth key
                      (if parts
                          (mapcar (lambda (s) (prettytex--algorithm-text s origin t)) parts)
                        (prettytex--algorithm-text trimmed origin t))) rows))
        (cl-incf base (+ (length line) 2))))
    (nreverse rows)))

(defun prettytex--parse-algorithm (body)
  "Return a bounded pseudocode tree for BODY or nil for source/preview."
  (catch 'unsupported
    (let ((origin (current-buffer)) (prettytex--budget (list 8192)))
      (with-temp-buffer
        (insert body)
        (goto-char 1)
        (let ((case-fold-search nil))
          (unless (and (<= (length body) 4096) (looking-at prettytex--algorithm-opener))
            (throw 'unsupported nil))
          (let* ((name (match-string 1))
                 (stack (equal name "pchstack"))
                 (close (regexp-quote (concat "\\end{" name "}")))
                 columns)
            (goto-char (match-end 0))
            (prettytex--algorithm-space)
            (when (eq (char-after) ?\[)
              (let ((options (prettytex--tex-group t)))
                (unless (and options (if stack (equal options "center")
                                       (string-match-p (rx bos (+ (in "!htbpH")) eos) options)))
                  (throw 'unsupported nil))))
            (prettytex--algorithm-space)
            (if stack
                (progn
                  (while (looking-at-p (rx "\\procedure" (* space) "{"))
                    (when (>= (length columns) 3) (throw 'unsupported nil))
                    (push (prettytex--procedure-column origin) columns)
                    (prettytex--algorithm-space)
                    (when (looking-at (rx "\\pchspace" (+ space)))
                      (goto-char (match-end 0))
                      (unless (looking-at-p (rx "\\procedure")) (throw 'unsupported nil))))
                  (setq columns (nreverse columns)))
              (setq columns (list (prettytex--algorithm-steps origin close))))
            (when (and columns (looking-at (concat close "[ \t\r\n]*\\'")))
              (list (list 'pseudocode name columns)))))))))

(defun prettytex--algorithm-row (row number)
  (pcase-let ((`(,_ ,depth ,key ,body . ,_) row))
    (append
     (when (> depth 0) (list (list 'table-text (apply #'concat (make-list depth "│  ")))))
     (cond
      ((null key) body)
      ((equal key "title") (list (list 'style "textbf" body)))
      ((member key '("pcif" "pcif-then"))
       (append (list (prettytex--algorithm-word "If") '(table-text " ")) (car body)
               (when (cdr body)
                 (append (list '(table-text " ") (prettytex--algorithm-word "then")
                               '(table-text " "))
                         (when (equal key "pcif")
                           (list (prettytex--algorithm-word "Return") '(table-text " ")))
                         (cadr body)))))
      ((equal key "Else") (list (prettytex--algorithm-word key)))
      ((member key '("If" "For" "ForEach" "While"))
       (append (list (prettytex--algorithm-word key) '(table-text " ")) (car body)
               (when (cdr body)
                 (append (list '(table-text " ") (prettytex--algorithm-word "KwTo")
                               '(table-text " ")) (cadr body)))
               (list '(table-text " ")
                     (prettytex--algorithm-word (if (equal key "If") "then" "do")))))
      (t (append (list (prettytex--algorithm-word key))
                 (when (and number (equal key "caption"))
                   (list (list 'table-text (concat " " number))))
                 (list (list 'table-text (if (equal key "Return") " " ": "))) body))))))

(defun prettytex--algorithm-grid (tree beg)
  "Resolve TREE's labels relative to BEG and align procedures side by side."
  (let* ((name (cadar tree)) (columns (nth 2 (car tree)))
         (stack (equal name "pchstack"))
         (spec (prettytex--array-spec (if stack (make-string (length columns) ?l) "rl")))
         (starts (make-hash-table :test #'equal))
         (index 0) rows)
    (while (cl-some #'identity columns)
      (let ((col 0) cells)
        (dolist (column columns)
          (let* ((row (car column)) (label (nth 4 row))
                 (caption (equal (nth 2 row) "caption"))
                 (number (when (and label prettytex--algorithm-number-function)
                           (funcall prettytex--algorithm-number-function
                                    (car label) (+ beg (cdr label))
                                    (if caption "algocf" "AlgoLine")))))
            (unless stack
              (when (and number (not caption)) (puthash (cons index col) (car row) starts))
              (push (and number (not caption) (list (list 'table-text number))) cells)
              (cl-incf col))
            (when row (puthash (cons index col) (car row) starts))
            (push (and row (prettytex--algorithm-row row number)) cells)
            (cl-incf col)))
        (push (nreverse cells) rows))
      (setq columns (mapcar #'cdr columns))
      (cl-incf index))
    (setf (prettytex--array-cell-starts spec) starts)
    (list (list 'grid-expression nil (list (list 'grid name (nreverse rows) spec))))))

(provide 'prettytex-algorithm)
;;; prettytex-algorithm.el ends here
