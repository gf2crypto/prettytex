;;; prettytex-tex.el --- Static TeX declarations and dependencies -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'subr-x)

(defconst prettytex-tex-declaration-regexp
  (rx "\\" (group (or "newcommand" "renewcommand" "providecommand" "DeclareMathOperator"
                      "def" "DeclareRobustCommand" "NewDocumentCommand"))
      (? "*") (* blank) (? "{") (* blank) "\\" (group (+ (in "a-zA-Z@")))))

(defun prettytex--tex-group (&optional bracket)
  "Read a balanced brace or BRACKET group at point, including nested braces."
  (skip-chars-forward " \t\n\r")
  (when (eq (char-after) (if bracket ?\[ ?{))
    (forward-char)
    (let ((start (point)) (depth 0))
      (catch 'done
        (while (re-search-forward (rx (or "\\" "{" "}" "]")) nil t)
          (pcase (char-before)
            (?\\ (unless (eobp) (forward-char)))
            (?{ (cl-incf depth))
            (?} (when (< (cl-decf depth) 0)
                  (throw 'done (unless bracket (buffer-substring-no-properties start (1- (point)))))))
            (?\] (when (and bracket (zerop depth))
                   (throw 'done (buffer-substring-no-properties start (1- (point))))))))
        nil))))

(defun prettytex--tex-rule (kind)
  "Read the arguments and replacement of a declaration of KIND."
  (skip-chars-forward " \t\n\r")
  (let ((arity 0) default body)
    (pcase kind
      ("def"
       (while (looking-at (format "#%d" (1+ arity)))
         (cl-incf arity) (goto-char (match-end 0))))
      ("NewDocumentCommand"
       (let ((spec (prettytex--tex-group)))
         (unless (and spec (string-match-p (rx string-start (* (any "m \t")) string-end) spec))
           (throw 'invalid nil))
         (setq arity (cl-count ?m spec))))
      ("DeclareMathOperator")
      (_ (when-let* ((n (prettytex--tex-group t)))
           (unless (string-match-p (rx string-start digit string-end) n)
             (throw 'invalid nil))
           (setq arity (string-to-number n)
                 default (prettytex--tex-group t)))))
    (setq body (prettytex--tex-group))
    (unless (and body (not (string-blank-p body)) (<= arity 9)
                 (or (not default) (and (> arity 0) (not (string-empty-p default))))
                 (<= (length body) 4096))
      (throw 'invalid nil))
    (when (equal kind "DeclareMathOperator")
      (setq body (concat "\\operatorname{" body "}")))
    (list 'macro arity body default)))

(defun prettytex--tex-mask-literals ()
  "Blank comments and code without moving subsequent source positions."
  (goto-char 1)
  (while (re-search-forward
          (rx (or "%" (seq "\\" (or (seq "begin" (* blank) "{"
                                         (group (or "verbatim" "Verbatim" "lstlisting" "minted"
                                                    "comment" "filecontents" "alltt" "code")
                                                (? "*")) "}")
                                    (seq (group "verb" (? "*")) (not (in "a-zA-Z\n")))
                                    nonl)))) nil t)
    (let ((beg (match-beginning 0)))
      (cond
       ((match-string 1)
        (unless (search-forward (concat "\\end{" (match-string 1) "}") nil t)
          (goto-char (point-max))))
       ((match-string 2)
        (unless (search-forward (string (char-before)) (line-end-position) t)
          (end-of-line)))
       ((eq (char-after beg) ?%) (end-of-line))
       (t (setq beg nil)))
      (when beg
        (let ((n (- (point) beg)))
          (delete-region beg (point))
          (insert (make-string n ?\s)))))))

(defun prettytex-tex-events (source &optional located)
  "Extract ordered declarations and literal dependencies from SOURCE.
With LOCATED, prefix events with their position and include scope markers.
Never interpret code in SOURCE."
  (with-temp-buffer
    (insert source)
    (let ((case-fold-search nil) (conditional 0) events)
      (prettytex--tex-mask-literals)
      (goto-char 1)
      (while (re-search-forward (rx (or "{" "}" (seq "\\" (group (or (+ (in "a-zA-Z@")) nonl))))) nil t)
        (let ((kind (match-string 1)) (pos (match-beginning 0)))
          (cond
           ((null kind)
            (cond
             ((eq (char-before) ?}) (when located (push (list pos 'leave "group") events)))
             ((and located (looking-at-p
                            (rx (* space) "\\" (or "def" "newcommand" "renewcommand" "providecommand"
                                                    "input" "begingroup" "DeclareMathOperator"))))
              (push (list pos 'enter "group") events))
             (t (backward-char) (prettytex--tex-group))))
           ((string-prefix-p "if" kind) (cl-incf conditional))
           ((equal kind "fi") (setq conditional (max 0 (1- conditional))))
           ((> conditional 0))
           ((and located (member kind '("begingroup" "endgroup" "bgroup" "egroup")))
            (push (list pos (if (string-prefix-p "b" kind) 'enter 'leave) "group") events))
           ((and located (member kind '("begin" "end")))
            (when-let* ((env (prettytex--tex-group)))
              (if (and (equal env "document") (equal kind "end"))
                  (goto-char (point-max))
                (push (list pos (if (equal kind "begin") 'enter 'leave) env) events))))
           ((equal kind "SetKwFunction")
            ;; algorithm2e defines a function name with an optional call
            ;; argument.  Keep only literal names, never TeX in the label.
            (let ((key (prettytex--tex-group))
                  (label (prettytex--tex-group)))
              (when (and key label
                         (string-match-p (rx string-start (+ (in "a-zA-Z")) string-end) key)
                         (string-match-p (rx string-start alpha (* (or alnum "-")) string-end) label))
                (push (list pos 'rule key (list 'function-name label) nil) events))))
           ((member kind '("input" "include" "usepackage" "RequirePackage"
                           "documentclass" "LoadClass" "LoadClassWithOptions"))
            (prettytex--tex-group t)
            (if-let* ((files (or (prettytex--tex-group)
                                   (and (equal kind "input")
                                        (looking-at (rx (+ (in "a-zA-Z0-9_./-")) (or space buffer-end)))
                                        (string-trim (match-string 0))))))
              (let ((ext (cond ((member kind '("input" "include")) "tex")
                               ((member kind '("usepackage" "RequirePackage")) "sty")
                               (t "cls"))))
                (dolist (file (split-string files "," t "[ \t\n]+"))
                  (push (list pos 'file file ext) events)))
              (when located (push (list pos 'dynamic kind) events))))
           ((member kind '("newcommand" "renewcommand" "providecommand" "def"
                           "DeclareMathOperator" "DeclareRobustCommand" "NewDocumentCommand"))
            (skip-chars-forward "* \t\n\r")
            (let ((name (if (eq (char-after) ?{)
                            (prettytex--tex-group)
                          (when (looking-at (rx "\\" (+ (in "a-zA-Z@"))))
                            (goto-char (match-end 0)) (match-string 0)))))
              (when (and name (string-match (rx string-start "\\" (group (+ (in "a-zA-Z")))
                                                string-end) (string-trim name)))
                (let* ((key (match-string 1 (string-trim name)))
                       (rule (catch 'invalid (prettytex--tex-rule kind))))
                  (unless (eq (char-after) ?*)
                    (push (list pos 'rule key (or rule '(unsupported))
                                (equal kind "providecommand")) events)))))))))
      (setq events (nreverse events))
      (if located events (mapcar #'cdr events)))))

(provide 'prettytex-tex)
;;; prettytex-tex.el ends here
