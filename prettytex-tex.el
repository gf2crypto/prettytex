;;; prettytex-tex.el --- Static TeX declarations and dependencies -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'subr-x)

(defvar prettytex-class-labels nil
  "Class defaults as (CLASS :language LANG :titles ((ENV . TITLE) ...)).")
(defvar-local prettytex--build-presentation nil
  "Literal class, language and title language in the selected build.")

(defun prettytex--class-labels ()
  "Prefer the declared class, then its literal bases in loading order."
  (cl-loop for name in (cons (plist-get prettytex--build-presentation :class)
                              (plist-get prettytex--build-presentation :base-classes))
           thereis (cdr (assoc name prettytex-class-labels))))

(defun prettytex--build-language ()
  "Use a literal language before a class default or the title script."
  (or (plist-get prettytex--build-presentation :language)
      (plist-get (prettytex--class-labels) :language)
      (plist-get prettytex--build-presentation :title)))

(defvar prettytex-block-language)
(defvar prettytex-org--labels-ru)

(defun prettytex--russian-labels-p ()
  "Use the same language for environments, floats and algorithms."
  (pcase (or (bound-and-true-p prettytex-block-language) 'auto)
    ('ru t)
    ('auto (if (derived-mode-p 'org-mode)
               (bound-and-true-p prettytex-org--labels-ru)
             (eq (prettytex--build-language) 'ru)))))

(defun prettytex--tex-language (options)
  "Read simple Babel options, preferring main= to the last language."
  (let (main last)
    (dolist (item (split-string (or options "") "," t "[ \t\n]+"))
      (when (string-match (rx bos (group (? "main" (* blank) "=" (* blank)))
                              (group (or "russian" "english" "american" "british")) eos) item)
        (setq last (if (equal (match-string 2 item) "russian") 'ru 'en))
        (unless (string-empty-p (match-string 1 item)) (setq main last))))
    (or main last)))

(defconst prettytex-tex-label-regexp
  (rx "\\label" (* (any " \t\r\n")) "{" (group (+ (or alnum (any ":._/'-")))) "}")
  "A literal label whose key is captured in group 1.")

(defconst prettytex--section-commands
  '("part" "chapter" "section" "subsection" "subsubsection" "paragraph" "subparagraph"))

(defun prettytex--toc-key (level title)
  "Key for a literal TITLE at LEVEL, disjoint from all label strings."
  (when (and (member level prettytex--section-commands) title
             (not (string-match-p (rx (any "\\{}$%#")) title)))
    (let ((text (string-join (split-string title "[ \t\r\n]+" t) " ")))
      (unless (string-empty-p text) (list 'toc level text)))))

(defconst prettytex-tex-line-label-regexp
  (rx "\\nllabel" (* blank) "{" (group (+ (or alnum (any ":._/'-")))) "}")
  "A literal algorithm2e line label with the same capture as a label.")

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

(defun prettytex--tex-environment-name ()
  "Read a literal environment name without consuming later commands.
While the closing brace is missing, resume scanning after the opener."
  (skip-chars-forward " \t\n\r")
  (when (eq (char-after) ?{)
    (forward-char)
    (when (looking-at (rx (group (* (not (any "{}\\%\n")))) "}"))
      (goto-char (match-end 0))
      (match-string-no-properties 1))))

(defconst prettytex--tex-repeat-at-break
  (rx bos (* space) "#1" (* space) "\\nobreak" (* space)
      "\\discretionary" (* space) "{" (* space) "}" (* space)
      "{" (* space) "\\hbox" (* space) "{" (* space) "\\(" (* space)
      (? "\\mathsurround" (* space) (? "=" (* space)) "0pt" (* space))
      "#1" (* space) "\\)" (* space) "}" (* space) "}" (* space)
      "{" (* space) "}" (* space) eos)
  "One argument repeated only at the start of a broken TeX line.")

(defun prettytex--tex-rule (kind &optional starred)
  "Read the arguments and replacement of a declaration of KIND.
STARRED distinguishes operators that take limits in display style."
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
    (cond
     ((equal kind "DeclareMathOperator")
      (setq body (concat "\\operatorname" (when starred "*") "{" body "}")))
     ;; Emacs draws the unbroken alternative.  Never drop arbitrary
     ;; discretionary material or interpret the contents of a box.
     ((and (= arity 1) (not default) (string-match-p prettytex--tex-repeat-at-break body))
      (setq body "#1")))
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
                                    ;; Consume escaped backslashes and percent
                                    ;; signs, not every ordinary control word.
                                    (any "\\%"))))) nil t)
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

(defun prettytex--tex-title (text)
  "Accept literal titles and the literal key of a translation request."
  (when text
    (let ((title (string-trim text)))
      (when (string-match (rx string-start "\\translate{" (group (+ alpha)) "}" string-end) title)
        (setq title (match-string 1 title)))
      (when (string-match-p (rx string-start (+ (or alnum space (any "-.,:’'"))) string-end) title)
        title))))

(defun prettytex--tex-heading (text)
  "Distinguish a translator key in TEXT from a literal environment name."
  (when-let* ((title (prettytex--tex-title text)))
    (if (string-prefix-p "\\translate{" (string-trim text))
        (list :title title :translate t)
      (list :title title))))

(defun prettytex--theorem-options (options)
  "Extract simple key/value pairs from a thmtools declaration."
  (let ((props (list :numbered t)) heading)
    (dolist (part (split-string (or options "") "," t "[ \t\n]+"))
      (when (string-match (rx string-start (group (+ alpha)) (* space) "=" (* space)
                              (group (+ (or nonl "\n"))) string-end) part)
        (let ((key (match-string 1 part)) (value (match-string 2 part)))
          (when (string-match (rx string-start "{" (group (* nonl)) "}" string-end) value)
            (setq value (match-string 1 value)))
          (pcase key
            ((or "name" "title") (setq heading (prettytex--tex-heading value)))
            ("numbered" (setq props (plist-put props :numbered
                                              (not (member value '("no" "false"))))))
            ("style" (setq props (plist-put props :style value)))
            ((or "numberwithin" "parent" "within") (setq props (plist-put props :within value)))
            ((or "numberlike" "sibling" "sharenumber")
             (setq props (plist-put props :sibling value)))))))
    (append heading props)))

(defun prettytex--environment-body (spec open close)
  "Recognize a simple wrapper or a literal heading, never execute either body."
  (when (and open close spec)
    (let ((open (string-trim open)) (close (string-trim close)))
      (cond
       ((and (string-match (rx string-start "\\begin{" (group (+ (or alpha "*"))) "}"
                               (group (? "[#1]")) string-end) open)
             (equal close (concat "\\end{" (match-string 1 open) "}"))
             (equal (not (equal (match-string 2 open) "")) (and (plist-get spec :argument) t)))
        (append (list :wrap (match-string 1 open)) spec))
       ((and (not (plist-get spec :argument)) (string-empty-p close)
             (string-match (rx string-start (? "\\noindent" (* space))
                               "\\" (group (or "textbf" "textit" "emph")) "{"
                               (group (+ (not (any "{}")))) "}" (? "\\quad") string-end) open))
        (let ((style (match-string 1 open)))
          (when-let* ((title (prettytex--tex-title (match-string 2 open))))
            (list :title (string-remove-suffix "." title) :style style
                  :numbered nil :argument nil))))))))

(defun prettytex--tex-environment (kind)
  "Consume a declaration, returning (NAME . PROPS) or a blocked binding."
  (let* ((star (eq (char-after) ?*))
         (_ (when star (forward-char)))
         (options (when (equal kind "declaretheorem") (prettytex--tex-group t)))
         (name (prettytex--tex-group))
         (props
          (pcase kind
            ("newtheorem"
             (let* ((sibling (prettytex--tex-group t))
                    (heading (prettytex--tex-heading (prettytex--tex-group)))
                    (within (prettytex--tex-group t)))
               (when heading
                 (append heading (list :numbered (not star) :sibling sibling :within within
                                       :argument 'optional)))))
            ("declaretheorem"
             (let ((parsed (prettytex--theorem-options (or options (prettytex--tex-group t)))))
               (when (plist-get parsed :title)
                 (append parsed '(:argument optional)))))
            (_
             (let* ((modern (string-match-p "Document" kind))
                    (count (unless modern (prettytex--tex-group t)))
                    (default (when count (prettytex--tex-group t)))
                    (sig (if modern (prettytex--tex-group)
                           (cond ((null count) "") ((equal count "0") "")
                                 ((equal count "1") (if default "o" "m")))))
                    (spec (pcase (and sig (string-trim sig))
                            ("" '(:argument nil))
                            ("m" '(:argument required))
                            ("o" (list :argument 'optional :default default))
                            ((and (pred stringp) (rx string-start "O{" (group (* (not (any "{}"))))
                                                    "}" string-end))
                             (list :argument 'optional :default (match-string 1 (string-trim sig)))))))
               (let ((open (prettytex--tex-group)) (close (prettytex--tex-group)))
                 (or (prettytex--environment-body spec open close)
                     ;; Keep the signature for template-specific readers.
                     ;; Unknown environments remain opaque by default.
                     (and modern sig open close (< (length sig) 128)
                          (list :unsupported t :signature
                                (replace-regexp-in-string
                                 (rx "}" (+ space) "O{") "}O{" (string-trim sig)))))))))))
    (when (and name (string-match-p (rx string-start (+ (or alpha "*" digit "@" "-")) string-end) name))
      (cons name (or props '(:unsupported t))))))

(defconst prettytex--tex-input-commands
  '("PaperFront" "PaperTitle" "PaperBack" "PaperSetup")
  "Literal control words a build adapter may map to inputs.
These names alone never cause a file lookup or TeX evaluation.")

(defconst prettytex--tex-input-forms
  '("input" "include" "usepackage" "RequirePackage"
    "documentclass" "LoadClass" "LoadClassWithOptions"))
(defconst prettytex--tex-environment-forms
  '("newtheorem" "declaretheorem" "newenvironment" "renewenvironment"
    "NewDocumentEnvironment" "RenewDocumentEnvironment" "DeclareDocumentEnvironment"))
(defconst prettytex--tex-macro-forms
  '("newcommand" "renewcommand" "providecommand" "def"
    "DeclareMathOperator" "DeclareRobustCommand" "NewDocumentCommand"))
(defconst prettytex--tex-event-candidate
  (rx (or "{" "}"
          (seq "\\" (group
                     (or (any "\\{}") (seq "if" (* (in "a-zA-Z@")))
                         ;; Put prefixes and longer names in the same trie:
                         ;; begin must not consume the start of begingroup.
                         (regexp
                          (regexp-opt
                           (append '("fi" "let" "begin" "end" "begingroup" "endgroup" "IfFileExists"
                                     "bgroup" "egroup" "SetKwFunction" "label" "nllabel"
                                     "graphicspath" "DeclareGraphicsExtensions"
                                     "title" "setmainlanguage" "setdefaultlanguage")
                                   prettytex--section-commands
                                   prettytex--tex-input-commands
                                   prettytex--tex-input-forms prettytex--tex-environment-forms
                                   prettytex--tex-macro-forms))))))))
  "Find possible declarations without allocating the names of math commands.")

(defun prettytex-tex-events (source &optional located)
  "Extract ordered declarations and literal dependencies from SOURCE.
With LOCATED, prefix events with their position and include scope markers.
Never interpret code in SOURCE."
  (with-temp-buffer
    (insert source)
    (let ((case-fold-search nil) (conditional 0) algorithm body events)
      (prettytex--tex-mask-literals)
      (goto-char 1)
      (while (re-search-forward prettytex--tex-event-candidate nil t)
        (let ((kind (match-string 1)) (pos (match-beginning 0)))
          (cond
           ((null kind)
            (cond
             ((eq (char-before) ?}) (when located (push (list pos 'leave "group") events)))
             ;; Flat arguments such as subscripts need no string or recursion.
             ((looking-at (rx (* (not (any "\\{}"))) "}")) (goto-char (match-end 0)))
             ;; A line label may be nested inside a loop or conditional body.
             (algorithm (push (list pos 'enter "group") events))
             ((and located (looking-at-p
                            (rx (* space) "\\" (or "def" "let" "newcommand" "renewcommand" "providecommand"
                                                    "input" "begingroup" "DeclareMathOperator" "newtheorem"
                                                    "newenvironment" "renewenvironment" "declaretheorem"
                                                    "graphicspath" "DeclareGraphicsExtensions"))))
              (push (list pos 'enter "group") events))
             (t (backward-char) (prettytex--tex-group))))
           ;; The mathematical relation \iff does not start a conditional.
           ((equal kind "iff"))
           ((string-prefix-p "if" kind) (cl-incf conditional))
           ;; A candidate may be just the prefix of a longer control word.
           ((looking-at-p (rx (in "a-zA-Z@"))))
           ((equal kind "fi") (setq conditional (max 0 (1- conditional))))
           ((> conditional 0))
           ((equal kind "let")
            (when (looking-at (rx (* space) "\\" (group (+ (in "a-zA-Z")))
                                  (* space) (? "=" (* space))
                                  "\\" (group (+ (in "a-zA-Z"))) (or eos (not (in "a-zA-Z@")))))
              (push (list pos 'alias (match-string 1) (match-string 2)) events)
              (goto-char (match-end 2))))
           ((and located (not body) (member kind '("title" "setmainlanguage" "setdefaultlanguage")))
            (prettytex--tex-group t)
            (when-let* ((value (prettytex--tex-group)))
              (if (equal kind "title")
                  (when (string-match-p "[А-Яа-яЁё]" value)
                    (push (list pos 'presentation :title 'ru) events))
                (when-let* ((lang (prettytex--tex-language value)))
                  (push (list pos 'presentation :language lang) events)))))
           ((and located (member kind '("graphicspath" "DeclareGraphicsExtensions")))
            (push (list pos 'graphics kind (prettytex--tex-group)) events))
           ((and located (member kind prettytex--section-commands))
            ;; The optional title is the one written to the table of contents.
            ;; Do not consume a malformed argument or a starred command.
            (save-excursion
              (let* ((short (prettytex--tex-group t))
                     (full (prettytex--tex-group))
                     (key (and full (prettytex--toc-key kind (or short full)))))
                (when key (push (list pos 'label key) events)))))
           ((and located (or (equal kind "label") (and algorithm (equal kind "nllabel"))))
            (when (save-excursion
                    (goto-char pos)
                    (looking-at (if (equal kind "label") prettytex-tex-label-regexp
                                  prettytex-tex-line-label-regexp)))
              (push (list pos 'label (match-string-no-properties 1)) events)
              (goto-char (match-end 0))))
           ((and located (member kind '("begingroup" "endgroup" "bgroup" "egroup")))
            (push (list pos (if (string-prefix-p "b" kind) 'enter 'leave) "group") events))
           ((and located (member kind '("begin" "end")))
            (when-let* ((env (prettytex--tex-environment-name)))
              (when (equal env "document") (setq body t))
              (when (member env '("algorithm" "algorithm*"))
                (setq algorithm (equal kind "begin")))
              (if (and (equal env "document") (equal kind "end"))
                  (goto-char (point-max))
                (push (list pos (if (equal kind "begin") 'enter 'leave) env) events))))
           ((member kind prettytex--tex-environment-forms)
            (when-let* ((entry (prettytex--tex-environment kind)))
              (when located (push (list pos 'environment (car entry) (cdr entry)) events))))
           ((equal kind "SetKwFunction")
            ;; algorithm2e defines a function name with an optional call
            ;; argument.  Keep only literal names, never TeX in the label.
            (let ((key (prettytex--tex-group))
                  (label (prettytex--tex-group)))
              (when (and key label
                         (string-match-p (rx string-start (+ (in "a-zA-Z")) string-end) key)
                         (string-match-p (rx string-start alpha (* (or alnum "-")) string-end) label))
                (push (list pos 'rule key (list 'function-name label) nil) events))))
           ((and located (member kind prettytex--tex-input-commands))
            (push (list pos 'input-command (concat "\\" kind)) events))
           ;; Only the literal, self-guarded input with an empty else
           ;; branch has the semantics of an optional dependency.
           ((and located (equal kind "IfFileExists")
                 (looking-at (rx (* space) "{" (group (+ (in "a-zA-Z0-9_./-")) ".tex") "}"
                                 (* space) "{" (* space) "\\input" (* space) "{"
                                 (backref 1) "}" (* space) "}" (* space) "{" (* space) "}")))
            (push (list pos 'optional-input (match-string-no-properties 1)) events)
            (goto-char (match-end 0)))
           ((member kind prettytex--tex-input-forms)
            ;; In \expandafter\LoadClass\expandafter[\opts]{base}, only
            ;; the options expand.  Read the literal name, never the macro.
            (when (and (equal kind "LoadClass")
                       (looking-at (rx "\\expandafter" (* space) (group "["))))
              (goto-char (match-beginning 1)))
            (if-let* ((options (or (prettytex--tex-group t) ""))
                      (files (or (prettytex--tex-group)
                                   (and (equal kind "input")
                                        (looking-at (rx (+ (in "a-zA-Z0-9_./-")) (or space buffer-end)))
                                        (string-trim (match-string 0))))))
              (let ((ext (cond ((member kind '("input" "include")) "tex")
                               ((member kind '("usepackage" "RequirePackage")) "sty")
                               (t "cls"))))
                (dolist (file (split-string files "," t "[ \t\n]+"))
                  (when (and located (not body) (equal kind "documentclass")
                             (string-match-p (rx bos (+ (or alnum (any "._/-"))) eos) file))
                    (push (list pos 'presentation :class file) events))
                  (when (and located (not body) (equal file "beamer")
                             (member kind '("LoadClass" "LoadClassWithOptions")))
                    (push (list pos 'presentation :beamer t) events))
                  (when (and located (not body) (equal file "babel") (equal ext "sty"))
                    (when-let* ((lang (prettytex--tex-language options)))
                      (push (list pos 'presentation :language lang) events)))
                  (if (and located (not body) (equal kind "LoadClass")
                           (string-match-p (rx bos "\\" (+ (in "a-zA-Z@")) eos) file))
                      (push (list pos 'dynamic-parent file) events)
                    (push (list pos 'file file ext) events))))
              (when located (push (list pos 'dynamic kind) events))))
           ((member kind prettytex--tex-macro-forms)
            (skip-chars-forward " \t\n\r")
            (let* ((starred (when (eq (char-after) ?*)
                              (forward-char)
                              (skip-chars-forward " \t\n\r")
                              t))
                   (name (if (eq (char-after) ?{)
                             (prettytex--tex-group)
                           (when (looking-at (rx "\\" (+ (in "a-zA-Z@"))))
                             (goto-char (match-end 0)) (match-string 0)))))
              (when (and name (string-match (rx string-start "\\" (group (+ (in "a-zA-Z")))
                                                string-end) (string-trim name)))
                (let* ((key (match-string 1 (string-trim name)))
                       (rule (catch 'invalid (prettytex--tex-rule kind starred))))
                  (unless (eq (char-after) ?*)
                    (push (list pos 'rule key (or rule '(unsupported))
                                (equal kind "providecommand")) events)))))))))
      (setq events (nreverse events))
      (if located events (mapcar #'cdr events)))))

(provide 'prettytex-tex)
;;; prettytex-tex.el ends here
