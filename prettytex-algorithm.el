;;; prettytex-algorithm.el --- Literal algorithm2e and cryptocode blocks -*- lexical-binding: t; -*-

;;; Commentary:
;; Keep source offsets and labels in the parse tree.  Resolve build numbers
;; only when displaying it.  A row is (OFFSET DEPTH KEYWORD CONTENT LABEL LINE).
;; LINE is a procedure-local counter.  LABEL is resolved against the build.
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
    ("ForAll" "forall" "для всех") ("ElseIf" "else if" "иначе если")
    ("pcendif" "endif" "конец условия") ("pcfi" "fi" "конец условия")
    ("pcendwhile" "endwhile" "конец цикла") ("pcendfor" "endfor" "конец цикла")
    ("pcendforeach" "endforeach" "конец цикла")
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

(defun prettytex--algorithm-comment (body origin &optional block)
  "Keep the comment delimiters and parse inline math in BODY."
  (list 'style "textit"
        (append (list (list 'table-text (if block "/* " "// ")))
                (prettytex--algorithm-text body origin)
                (when block '((table-text " */"))))))

(defun prettytex--algorithm-space ()
  (skip-chars-forward " \t\r\n"))

(defun prettytex--algorithm-group ()
  (or (prettytex--tex-group) (throw 'unsupported nil)))

(defun prettytex--algorithm-label (pattern)
  (prettytex--algorithm-space)
  (when (looking-at pattern)
    (prog1 (cons (match-string-no-properties 1) (1- (point)))
      (goto-char (match-end 0)))))

(defun prettytex--algorithm-steps (origin close ends)
  "Read an algorithm2e body up to CLOSE, recording step boundaries in ENDS."
  (let (rows caption)
    (cl-labels
        ((fail () (throw 'unsupported nil))
         (text (s) (prettytex--algorithm-text s origin))
         (step (row)
           (puthash (car row) (1- (point)) ends)
           (push row rows))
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
                       (step (list start 0 key (text (prettytex--algorithm-group))
                                   (prettytex--algorithm-label prettytex-tex-label-regexp))))
                   (let* ((body (prettytex--algorithm-group))
                          (base (- (point) (length body) 2)))
                     (dolist (line (split-string body (rx "\\\\")))
                       (let ((offset (+ base (- (length line) (length (string-trim-left line))))))
                         (puthash (if key start offset) (+ base (length line)) ends)
                         (push (list (if key start offset) (if key 0 1) key (text line)) rows))
                       (setq key nil)
                       (cl-incf base (+ (length line) 2))))))
                ((member key '("tcp" "tcc"))
                 (goto-char (match-end 0))
                 (step (list start depth "comment"
                             (list (prettytex--algorithm-comment
                                    (prettytex--algorithm-group) origin (equal key "tcc"))))))
                ((equal key "uIf")
                 (goto-char (match-end 0))
                 (step (list start depth "If" (list (text (prettytex--algorithm-group)))))
                 (block depth)
                 (prettytex--algorithm-space)
                 (while (looking-at (rx "\\uElseIf" (* space) "{"))
                   (step (list (1- (point)) depth "ElseIf"
                               (progn (goto-char (1- (match-end 0)))
                                      (list (text (prettytex--algorithm-group))))))
                   (block depth)
                   (prettytex--algorithm-space))
                 (unless (looking-at (rx "\\" (group (or "ElseIf" "Else")) (* space) "{")) (fail))
                 (let ((last (match-string 1)) (pos (1- (point))))
                   (goto-char (1- (match-end 0)))
                   (step (list pos depth last
                               (when (equal last "ElseIf") (list (text (prettytex--algorithm-group)))))))
                 (block depth))
                ((member key '("If" "eIf" "For" "ForEach" "ForAll" "While"))
                 (goto-char (match-end 0))
                 (let* ((condition (prettytex--algorithm-group))
                        (range (and (equal key "For")
                                    (split-string condition (rx "\\KwTo" (+ space))))))
                   (step (list start depth (if (equal key "eIf") "If" key)
                               (if (length= range 2)
                                   (list (text (car range)) (text (cadr range)))
                                 (list (text condition))))))
                 (block depth)
                 (when (equal key "eIf")
                   (prettytex--algorithm-space)
                   (puthash (1- (point)) (point) ends)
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
                            (rx (or (seq "\\;" (* blank) (or eol "}"))
                                    (seq (group (or "\\tcp" "\\tcc")) "*")))
                            (line-end-position) t)
                     (fail))
                   (let ((end (match-beginning 0)) (kind (match-string 1))
                         (resume (match-end 0)) label comment)
                     (when kind
                       (setq comment (prettytex--algorithm-comment
                                      (prettytex--algorithm-group) origin (equal kind "\\tcc")))
                       (unless (looking-at-p (rx (* blank) (or eol "}"))) (fail))
                       (setq resume (point)))
                     (goto-char beg)
                     (when (re-search-forward prettytex-tex-line-label-regexp end t)
                       (setq label (cons (match-string-no-properties 1) (1- (match-beginning 0))))
                       (skip-chars-forward " \t" end)
                       (unless (= (point) end) (fail)))
                     (goto-char (if kind resume (+ end 2)))
                     (step (list start depth key
                                 (append (text (buffer-substring-no-properties
                                                beg (if label (1+ (cdr label)) end)))
                                         (when comment (list '(table-text "  ") comment)))
                                 label)))))))
             (prettytex--algorithm-space))))
      (sequence 0)
      (unless rows (fail))
      (nreverse rows))))

(defun prettytex--procedure-options ()
  "Read only literal cryptocode line and indentation options."
  (prettytex--algorithm-space)
  (when (eq (char-after) ?\[)
    (let ((options (or (prettytex--tex-group t) (throw 'unsupported nil))) keys)
      (dolist (item (split-string options "," nil "[ \t\n]+"))
        (unless (string-match (rx bos (or (group "linenumbering" (? "=" (or "on" "off")))
                                          (group "lnstart=" (repeat 1 6 digit))
                                          (group "space=auto")) eos) item)
          (throw 'unsupported nil))
        (let ((key (car (split-string item "="))))
          (when (assoc key keys) (throw 'unsupported nil))
          (push (cons key item) keys)))
      keys)))

(defconst prettytex--procedure-blocks
  '(("pcif" "If" "then" "pcendif" "pcfi")
    ("pcfor" "For" "do" "pcendfor")
    ("pcforeach" "ForEach" "do" "pcendforeach")
    ("pcwhile" "While" "do" "pcendwhile")))

(defun prettytex--procedure-column (origin ends)
  "Read one procedure, keeping its counters and block stack local."
  (let* ((start (1- (point)))
         (options (progn (forward-char (length "\\procedure")) (prettytex--procedure-options)))
         (numbered (member (cdr (assoc "linenumbering" options)) '("linenumbering" "linenumbering=on")))
         (counter (string-to-number (substring (or (cdr (assoc "lnstart" options)) "lnstart=0") 8)))
         (auto (assoc "space" options))
         (title (prettytex--algorithm-group))
         (content (progn (puthash start (1- (point)) ends) (prettytex--algorithm-group)))
         (base (- (point) (length content) 2))
         (rows (list (list start 0 "title" (prettytex--algorithm-text title origin))))
         blocks)
    (dolist (line (split-string content (rx "\\\\")))
      (let* ((trimmed (string-trim-left line))
             (offset (+ base (- (length line) (length trimmed))))
             (depth 0) comment words)
        (setq trimmed (string-trim-right trimmed))
        (while (string-match (rx bos "\\pcind" (+ space)) trimmed)
          (cl-incf depth)
          (setq trimmed (substring trimmed (match-end 0))))
        (when (string-match (rx "\\pccomment" (* blank) "{" (group (+ (not (in "{}")))) "}" eos) trimmed)
          (let ((body (match-string 1 trimmed)))
            (setq trimmed (string-trim-right (substring trimmed 0 (match-beginning 0)))
                  comment (prettytex--algorithm-comment body origin))))
        (let* ((cmd (and (string-match (rx bos "\\" (group (+ alpha)) (or (+ space) eos)) trimmed)
                         (match-string 1 trimmed)))
               (rest (and cmd (substring trimmed (match-end 0))))
               (open (assoc cmd prettytex--procedure-blocks))
               (branch (member cmd '("pcelse" "pcelseif")))
               (close (member cmd '("pcendif" "pcfi" "pcendfor" "pcendforeach" "pcendwhile"))))
          (when branch
            (unless (equal (caar blocks) "pcif") (throw 'unsupported nil))
            (when (equal cmd "pcelse")
              (setcar blocks (cons "pcelse" (cdar blocks)))))
          (when close
            (unless (and (string-empty-p rest) (member cmd (nthcdr 3 (pop blocks))))
              (throw 'unsupported nil)))
          (when auto (cl-incf depth (- (length blocks) (if branch 1 0))))
          (when (> depth 12) (throw 'unsupported nil))
          (cond
           ((or open (equal cmd "pcelseif"))
            (let* ((key (if open (nth 1 open) "ElseIf"))
                   (word (if open (nth 2 open) "then"))
                   (sep (concat "\\pc" word))
                   (parts (split-string rest (rx (literal sep) (or (+ space) eos)))))
              (when (> (length parts) 2) (throw 'unsupported nil))
              (setq words (append (list (list 'keyword key) '(table-text " "))
                                  (prettytex--algorithm-text (car parts) origin t)
                                  (when (cdr parts) (list '(table-text " ") (list 'keyword word))))
                    trimmed (or (cadr parts) ""))
              (when (and open (string-empty-p trimmed))
                (when (>= (length blocks) 12) (throw 'unsupported nil))
                (push open blocks))))
           (close (setq words (list (list 'keyword cmd)) trimmed ""))
           ((equal cmd "pcelse") (setq words '((keyword "Else")) trimmed rest)))
          (when (string-match (rx bos "\\pcreturn" (+ space)) trimmed)
            (setq trimmed (substring trimmed (match-end 0))
                  words (append words (when words '((table-text " "))) '((keyword "Return"))))
            (when (string-empty-p trimmed) (throw 'unsupported nil)))
          (unless (string-empty-p trimmed)
            (setq words (append words (when words '((table-text " ")))
                                (prettytex--algorithm-text trimmed origin t))))
          (when comment (setq words (append words (when words '((table-text "  "))) (list comment))))
          (unless words (throw 'unsupported nil))
          (puthash offset (+ base (length line)) ends)
          (push (list offset depth "procedure" words nil (when numbered (cl-incf counter))) rows))
        (cl-incf base (+ (length line) 2))))
    ;; A plain single-line pcif without a block terminator is also in use.
    (when (and blocks (or auto (cl-some (lambda (item) (not (equal (car item) "pcif"))) blocks)))
      (throw 'unsupported nil))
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
                 (ends (make-hash-table :test #'eql)) columns)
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
                  (while (looking-at-p (rx "\\procedure" (* space) (in "[{")))
                    (when (>= (length columns) 3) (throw 'unsupported nil))
                    (push (prettytex--procedure-column origin ends) columns)
                    (prettytex--algorithm-space)
                    (when (looking-at (rx "\\pchspace" (+ space)))
                      (goto-char (match-end 0))
                      (unless (looking-at-p (rx "\\procedure")) (throw 'unsupported nil))))
                  (setq columns (nreverse columns)))
              (setq columns (list (prettytex--algorithm-steps origin close ends))))
            (when (and columns (looking-at (concat close "[ \t\r\n]*\\'")))
              (list (list 'pseudocode name columns ends)))))))))

(defun prettytex--algorithm-row (row number)
  (pcase-let ((`(,_ ,depth ,key ,body . ,_) row))
    (append
     (when (nth 5 row) (list (list 'table-text (format "%d: " (nth 5 row)))))
     (when (> depth 0) (list (list 'table-text (apply #'concat (make-list depth "│  ")))))
     (cond
      ((or (null key) (equal key "comment")) body)
      ((equal key "title") (list (list 'style "textbf" body)))
      ((equal key "procedure")
       (mapcar (lambda (node)
                 (if (eq (car node) 'keyword) (prettytex--algorithm-word (cadr node)) node))
               body))
      ((equal key "Else") (list (prettytex--algorithm-word key)))
      ((member key '("If" "ElseIf" "For" "ForEach" "ForAll" "While"))
       (append (list (prettytex--algorithm-word key) '(table-text " ")) (car body)
               (when (cdr body)
                 (append (list '(table-text " ") (prettytex--algorithm-word "KwTo")
                               '(table-text " ")) (cadr body)))
               (list '(table-text " ")
                     (prettytex--algorithm-word (if (member key '("If" "ElseIf")) "then" "do")))))
      (t (append (list (prettytex--algorithm-word key))
                 (when (and number (equal key "caption"))
                   (list (list 'table-text (concat " " number))))
                 (list (list 'table-text (if (equal key "Return") " " ": "))) body))))))

(defun prettytex--algorithm-numbers (rows beg)
  "Fill a gap only between two consistent, current AlgoLine records.
A missing label or a non-step row interrupts the run.  Never write
inferred numbers to the reference table or the cached parse tree."
  (let ((numbers (make-vector (length rows) nil)) previous)
    (when prettytex--algorithm-number-function
      (cl-loop for row in rows for i from 0
               for label = (nth 4 row) for key = (nth 2 row)
               for caption = (equal key "caption")
               for number = (and label (funcall prettytex--algorithm-number-function
                                                (car label) (+ beg (cdr label))
                                                (if caption "algocf" "AlgoLine")))
               do
               (aset numbers i number)
               (cond
                ((and number (not caption) (string-match-p (rx bos (in "1-9") (* digit) eos) number))
                 (when (and previous
                            (= (- (string-to-number number) (string-to-number (aref numbers previous)))
                               (- i previous)))
                   (cl-loop for j from (1+ previous) below i do
                            (aset numbers j (number-to-string (- (string-to-number number) (- i j))))))
                 (setq previous i))
                ((or label (and key (string-prefix-p "Kw" key))
                     (member key '("caption" "Else" "ElseIf" "comment")))
                 (setq previous nil)))))
    numbers))

(defun prettytex--algorithm-grid (tree beg)
  "Resolve TREE's labels relative to BEG and align procedures side by side."
  (let* ((name (cadar tree)) (columns (nth 2 (car tree)))
         (stack (equal name "pchstack"))
         (numbers (unless stack (prettytex--algorithm-numbers (car columns) beg)))
         (spec (prettytex--array-spec (if stack (make-string (length columns) ?l) "rl")))
         (starts (make-hash-table :test #'equal))
         (index 0) rows)
    (while (cl-some #'identity columns)
      (let ((col 0) cells)
        (dolist (column columns)
          (let* ((row (car column))
                 (caption (equal (nth 2 row) "caption"))
                 (number (and numbers (aref numbers index))))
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
    (setf (prettytex--array-cell-starts spec) starts
          (prettytex--array-cell-ends spec) (nth 3 (car tree)))
    (list (list 'grid-expression nil (list (list 'grid name (nreverse rows) spec))))))

(provide 'prettytex-algorithm)
;;; prettytex-algorithm.el ends here
