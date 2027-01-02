;;; structure-test.el --- Check reversible LaTeX structure -*- lexical-binding: t; -*-

(require 'typography-integration-test)
(require 'prettytex-latex-appearance)
(defvar LaTeX-mode-hook)
(defvar prettytex-org-appearance-features)
(defvar reftex-mode)
(defvar reftex-label-alist)

(defun prettytex-test-markers (&optional kind)
  (sort (cl-remove-if-not
         (lambda (ov) (and (overlay-get ov 'prettytex-structure)
                           (or (not kind) (equal (overlay-get ov 'prettytex-structure) kind))))
         (overlays-in (point-min) (point-max)))
        (lambda (a b) (< (overlay-start a) (overlay-start b)))))

(defun prettytex-test-markup (kind)
  "Read the visible part of each command of KIND in source order."
  (jit-lock-fontify-now)
  (mapcar
   (lambda (owner)
     (let ((pos (overlay-start owner)) pieces)
       (while (< pos (overlay-end owner))
         (let ((part (cl-find-if (lambda (ov) (and (overlay-get ov 'prettytex-appearance)
                                                   (stringp (overlay-get ov 'display))))
                                 (overlays-at pos))))
           (if part
               (progn (push (overlay-get part 'display) pieces)
                      (setq pos (overlay-end part)))
             (push (string (char-after pos)) pieces)
             (setq pos (1+ pos)))))
       (apply #'concat (nreverse pieces))))
   (prettytex-test-markers kind)))

(ert-deftest prettytex-structure-declarations ()
  (let* ((data (concat "\\newtheorem*{claim}{Claim}\n"
                       "\\newtheorem{lem}[thm]{Lemma}\n"
                       "\\newtheorem{defn}{Definition}[section]\n"
                       "\\declaretheorem[style=plain, numberwithin=section,\n name=\\translate{Theorem}]{thm}\n"
                       "\\declaretheorem[numbered=no, name={Special result}]{result*}\n"
                       "\\newenvironment{demo}{\\begin{proof}}{\\end{proof}}\n"
                       "\\renewenvironment{demo}{\\textbf{Test.}}{}\n"
                       "\\NewDocumentEnvironment{claimof}{O{Code}}{\\begin{claim}[#1]}{\\end{claim}}\n"
                       "\\newenvironment{mystery}{\\iftrue\\input{x}\\fi}{}\n"
                       "% \\newtheorem{fake}{False}\n"))
         (events (mapcar #'cdr (prettytex-tex-events data t)))
         (props (lambda (key) (caddr (cl-find key events :key #'cadr :test #'equal)))))
    (should (length= events 9))
    (should (cl-every (lambda (ev) (eq (car ev) 'environment)) events))
    (should-not (plist-get (funcall props "claim") :numbered))
    (should (equal "thm" (plist-get (funcall props "lem") :sibling)))
    (should (equal "section" (plist-get (funcall props "defn") :within)))
    (should (equal "Theorem" (plist-get (funcall props "thm") :title)))
    (should (equal "plain" (plist-get (funcall props "thm") :style)))
    (should-not (plist-get (funcall props "result*") :numbered))
    (should (equal "Code" (plist-get (funcall props "claimof") :default)))
    (should (plist-get (funcall props "mystery") :unsupported))))

(ert-deftest prettytex-structure-prose-punctuation ()
  (prettytex-test-latex
      (concat "\\documentclass{article}\n\\title{A--B}\n\\begin{document}\n"
              "Текст -- пример, слово---слово, по-прежнему, рис.~2, 1--3. \\emph{текст~текст}.\n"
              "Ключ~\\ref{a--b}, \\cite{a---b}, \\input{some--file}.\n"
              "\\verb|x--y~z| \\texttt{a--b} $x--y~z$ \\~x ---- % a--b~c\n"
              "\\begin{verbatim}\nx---y~z\n\\end{verbatim}\n\\end{document}")
    (set-buffer-modified-p nil)
    (let ((source (buffer-string)) (tick (buffer-chars-modified-tick)))
      (prettytex-latex-appearance-mode 1)
      (dotimes (_ 2)
        (prettytex--structure-fontify 1 (point-max))
        (should (equal (prettytex-test-markup 'punctuation)
                       '("–" "—" "\u00a0" "–" "\u00a0" "\u00a0"))))
      (search-forward "Текст --")
      (backward-char)
      (prettytex--structure-move)
      (should-not (get-char-property (point) 'display))
      (goto-char 1)
      (prettytex--structure-move)
      (prettytex-set-display 'source)
      (should-not (prettytex-test-markers 'punctuation))
      (should (= tick (buffer-chars-modified-tick)))
      (should-not (buffer-modified-p))
      (should (equal source (buffer-string))))))

(ert-deftest prettytex-structure-prose-in-parentheses-and-citation-notes ()
  (prettytex-test-latex
      (concat "See (Fig.~\\ref{fig:x}, \\emph{(pp.~2--3)}).\n"
              "(See~\\cite[\\S~2, p.~5]{book}) and \\autocite[cf.][p.~6]{other}.\n"
              "\\texttt{(a~b)} \\input{(a~b)} \\ref{a~b} \\cite{a~b}\n"
              "\\unknown[(a~b)]{x} $(a~b)$ \\verb|(a~b)| % (a~b)\n")
    (prettytex-latex-appearance-mode 1)
    (should (equal (prettytex-test-markup 'punctuation)
                   '("\u00a0" "\u00a0" "–" "\u00a0" "\u00a0" "\u00a0" "\u00a0")))
    (search-forward "Fig.")
    (prettytex--structure-move)
    (should-not (get-char-property (point) 'display))
    (forward-char)
    (prettytex--structure-move)
    (should (equal (get-char-property (1- (point)) 'display) "\u00a0"))))

(ert-deftest prettytex-structure-word-edit-local ()
  (prettytex-test-latex
      "Text here -- p.~2 and \\(a+b\\) with $x_{ij}$ at the end.\n"
    (prettytex-latex-appearance-mode 1)
    (jit-lock-fontify-now)
    (let ((original (buffer-string))
          (marks (prettytex-test-markers 'punctuation)))
      (should (length= marks 2))
      (dolist (site '("Text" "\\(a" "x_{i"))
        (search-forward site)
        (prettytex--move)
        (prettytex--structure-move)
        (unless (equal site "Text") (should prettytex--current))
        (let ((start (point)) ranges)
          (cl-letf (((symbol-function 'jit-lock-refontify)
                     (lambda (a b) (push (cons a b) ranges))))
            (insert " ещё")
            (delete-char -4))
          (unless prettytex--current (should ranges))
          (dolist (range ranges)
            (should (<= (1- start) (car range) (cdr range) (+ start 5))))
          (should (equal marks (prettytex-test-markers 'punctuation)))))
      (goto-char 1)
      (prettytex--move)
      (jit-lock-fontify-now)
      (should (equal original (buffer-string)))
      (should (equal (prettytex-test-markup 'punctuation) '("–" "\u00a0")))
      (should (length= (prettytex-test-math) 2)))))

(ert-deftest prettytex-structure-word-edit-syntax ()
  (prettytex-test-latex "Text here -- p.~2 and $x$.\n"
    (prettytex-latex-appearance-mode 1)
    (should (equal (prettytex-test-markup 'punctuation) '("–" "\u00a0")))
    (search-forward "Text")
    (insert "%")
    (should-not (prettytex-test-markup 'punctuation))
    (should-not (prettytex-test-math))
    (delete-char -1)
    (should (equal (prettytex-test-markup 'punctuation) '("–" "\u00a0")))
    (should (length= (prettytex-test-math) 1))
    (search-forward "--")
    (insert "-")
    (forward-char)
    (prettytex--structure-move)
    (should (equal (prettytex-test-markup 'punctuation) '("—" "\u00a0")))
    (backward-char 2)
    (with-syntax-table (copy-syntax-table (syntax-table))
      (modify-syntax-entry ?- "w")
      (insert "x"))
    (should (equal (prettytex-test-markup 'punctuation) '("–" "\u00a0")))))

(ert-deftest prettytex-structure-word-edit-index ()
  (prettytex-test-latex "Text -- \\(\\alpha_{i}\\) and $F^{2^m}$ then $x_{\\beta}$.\n"
    (prettytex-latex-appearance-mode 1)
    (jit-lock-fontify-now)
    (let ((source (buffer-string))
          (dash (car (prettytex-test-markers 'punctuation))))
      (should dash)
      (dolist (site '("alpha_{" "F^{" "2^"))
        (search-forward site)
        (prettytex--move)
        (should (prettytex-latex--argument-edit-p (point) (point)))
        (insert "3")
        (should (prettytex-latex--argument-edit-p (1- (point)) (point)))
        (should (overlay-buffer dash))
        (delete-char -1)
        (should (overlay-buffer dash)))
      (search-forward "beta")
      (prettytex--move)
      (should prettytex-edit--active)
      (should-not (prettytex-latex--argument-edit-p (point) (point)))
      (delete-char 1)
      (should-not prettytex-edit--active)
      (insert "}")
      (goto-char 1)
      (prettytex--move)
      (jit-lock-fontify-now)
      (should (equal source (buffer-string)))
      (should (length= (prettytex-test-math) 3)))))

(ert-deftest prettytex-structure-word-edit-index-window ()
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (prettytex-test-latex "Text $F^{2^m}$ then $y$.\n"
      (switch-to-buffer (current-buffer))
      (setq-local prettytex-idle-delay nil)
      (font-lock-mode 1)
      (prettytex-latex-appearance-mode 1)
      (jit-lock-fontify-now)
      (search-forward "2^")
      (prettytex--move)
      (let ((start (point)) (this-command 'self-insert-command)
            (jit-lock-defer-time nil) (busy t) calls)
        (should (memq #'prettytex-latex--fontify-argument post-command-hook))
        (add-hook 'jit-lock-functions
                  (lambda (a b) (push (cons a b) calls) nil) 95 t)
        (cl-letf (((symbol-function 'input-pending-p) (lambda (&rest _) busy)))
          ;; Installing an override of a native primitive can itself
          ;; run redisplay.  Start the edit once the override is ready.
          (insert "3")
          (should-not calls)
          (prettytex-latex--fontify-argument)
          (setq busy nil)
          (let ((jit-lock-defer-time 0.1)) (prettytex-latex--fontify-argument))
          (should-not calls)
          (prettytex-latex--fontify-argument)
          (should (equal calls (list (cons start (1+ start)))))
          (should (get-text-property start 'fontified))
          (prettytex-latex--fontify-argument)
          (should (length= calls 1))
          (setq this-command 'delete-backward-char)
          (delete-char -1)
          (prettytex-latex--fontify-argument)
          (should (length= calls 2))
          (should (= (point) start))
          (should (equal (buffer-string) "Text $F^{2^m}$ then $y$.\n")))
        (prettytex-latex-mode -1)
        (should-not (memq #'prettytex-latex--fontify-argument post-command-hook))))))

(ert-deftest prettytex-structure-noindent ()
  (prettytex-test-latex
      (concat "\\documentclass{article}\n\\noindent Preamble\n\\begin{document}\n"
              "\\noindent\\textbf{Title.} Text $x$.\n  \\noindent   Body\n"
              "\\noindent{}Word\n\\noindent\nNext\n\n"
              "% \\noindent Comment\n\\noindentation\n\\\\noindent\n"
              "\\begin{verbatim}\n\\noindent Code\n\\end{verbatim}\n"
              "\\newcommand{\\foo}{\n\\noindent Definition}\n"
              "\\[\n\\noindent x\n\\]\n\\end{document}")
    (prettytex-latex-appearance-mode 1)
    (jit-lock-fontify-now)
    (let* ((source (buffer-string))
           (markers (prettytex-test-markers "noindent"))
           (first (car markers)))
      (should (equal (mapcar (lambda (ov) (buffer-substring-no-properties
                                           (overlay-start ov) (overlay-end ov))) markers)
                     '("\\noindent" "  \\noindent   " "\\noindent{}" "\\noindent\n")))
      (should (equal (prettytex-test-markup "textbf") '("Title.")))
      (goto-char (1+ (overlay-start first)))
      (prettytex--structure-move)
      (should-not (get-char-property (point) 'display))
      (search-forward "Tit")
      (prettytex--structure-move)
      (should (equal (get-char-property (overlay-start first) 'display) "⇤\u202f"))
      (should (equal (overlay-get first 'help-echo) prettytex--noindent-help))
      (should (equal (prettytex-test-markup "textbf") '("\\textbf{Title.}")))
      (insert "x")
      (should (overlay-buffer first))
      (delete-char -1)
      (goto-char (overlay-end first))
      (insert "ed")
      (jit-lock-fontify-now)
      (should-not (get-char-property (line-beginning-position) 'display))
      (delete-char -2)
      (goto-char 1)
      (prettytex--structure-move)
      (should (equal (prettytex-test-markup "noindent") (make-list 4 "⇤\u202f")))
      (prettytex-set-display 'source)
      (should-not (prettytex-test-markers "noindent"))
      (setq-local prettytex-latex-appearance-features '(headings))
      (prettytex-set-display 'pretty)
      (should-not (prettytex-test-markup "noindent"))
      (should (equal source (buffer-string))))))

(ert-deftest prettytex-structure-nested-edit ()
  (dolist (fold '(nil t))
    (prettytex-test-latex
        (concat "Start.\n\\section[Short]{Long title}\n"
                "A \\textbf{outer \\emph{inner} and $x_1$} tail.\n"
                "{\\Large Big} and \\textsc{Title}. \\underline{line}\n")
      (require 'tex-fold)
      (when fold (TeX-fold-mode 1))
      (buffer-enable-undo)
      (set-buffer-modified-p nil)
      (let ((source (buffer-string)) (history buffer-undo-list))
        (prettytex-latex-appearance-mode 1)
        (should (equal (prettytex-test-markup "section") '("Long title")))
        (should (equal (prettytex-test-markup "textbf") '("outer inner and $x_1$")))
        (should (equal (prettytex-test-markup 'size) '("Big")))
        (should (equal (prettytex-test-markup "textsc") '("TITLE")))
        (should (equal (prettytex-test-markup "underline") '("line")))
        (should (length= (prettytex-test-math) 1))
        (should (eq history buffer-undo-list))
        (should-not (buffer-modified-p))
        (search-forward "inner")
        (backward-char)
        (prettytex--structure-move)
        (should (equal (prettytex-test-markup "textbf") '("outer \\emph{inner} and $x_1$")))
        (insert "Z")
        (undo-boundary)
        (goto-char 1)
        (prettytex--structure-move)
        (should (equal (prettytex-test-markup "emph") '("inneZr")))
        (undo-only)
        (goto-char 1)
        (prettytex--structure-move)
        (should (equal source (buffer-string)))
        (should (equal (prettytex-test-markup "emph") '("inner")))
        (prettytex-set-display 'source)
        (should-not (prettytex-test-markers))
        (prettytex-set-display 'pretty)
        (should (equal (prettytex-test-markup "section") '("Long title")))
        (prettytex-latex-mode -1)
        (should-not prettytex-latex-appearance-mode)
        (should-not (cl-some (lambda (ov) (overlay-get ov 'prettytex-appearance))
                             (overlays-in 1 (point-max))))
        (should (eq (and TeX-fold-mode t) fold))
        (should (equal source (buffer-string)))))))

(ert-deftest prettytex-structure-environment-and-proof ()
  (prettytex-test-latex
      (concat "\\documentclass{article}\n\\newtheorem{thm}{Theorem}\n"
              "\\declaretheorem[name=Remark,numbered=no]{remark*}\n"
              "\\NewDocumentEnvironment{demo}{m}{\\begin{thm}[#1]}{\\end{thm}}\n"
              "\\begin{document}\n\\begin{thm}[Singleton bound] Text.\\end{thm}\n"
              "\\begin{remark*}A\\end{remark*}\n\\begin{demo}{Codes}B\\end{demo}\n"
              "\\begin{proof}\nLine.\n\nLast.\n\\end{proof}\n"
              "\\begin{proof}A\\qedhere\\end{proof}\n\\begin{proof}B\\qed\\end{proof}\n"
              "\\begin{proof}C□\\end{proof}\n\\begin{proof}% \\qedhere\nD\\end{proof}\n"
              "\\begin{unknown}X\\end{unknown}\n\\end{document}")
    (prettytex-latex-appearance-mode 1)
    (should (equal (prettytex-test-markup "thm") '("Theorem (Singleton bound)." "")))
    (should (equal (prettytex-test-markup "remark*") '("Remark." "")))
    (should (equal (prettytex-test-markup "demo") '("Theorem (Codes)." "")))
    (should-not (prettytex-test-markup "unknown"))
    (should (equal (prettytex-test-markup "proof")
                   '("Proof." "□" "Proof." "" "Proof." "" "Proof." "" "Proof." "□")))
    (search-forward "Last.")
    (insert "\\qedhere")
    (should (equal (cadr (prettytex-test-markup "proof")) ""))
    (delete-char -8)
    (should (equal (cadr (prettytex-test-markup "proof")) "□"))))

(ert-deftest prettytex-structure-vertical-motion ()
  (save-window-excursion
    (prettytex-test-latex
        (concat "Start.\n\\begin{theorem}\nA sufficiently long line.\n"
                "\\end{theorem}\nAnother long line.\n"
                "  \\begin{proof}\nText.\n  \\end{proof}  \nLast.\n")
      (switch-to-buffer (current-buffer))
      (prettytex-latex-appearance-mode 1)
      (jit-lock-fontify-now)
      (search-forward "long line.")
      (redisplay t)
      (execute-kbd-macro [down])
      (should (= (line-number-at-pos) 4))
      ;; Inspect display before any further fontification or cursor motion.
      (should-not (get-char-property (line-beginning-position) 'display))
      (let ((end (line-beginning-position)))
        (execute-kbd-macro [down])
        (should (equal (get-char-property end 'display) ""))
        (execute-kbd-macro [up])
        (should-not (get-char-property end 'display))
        (goto-char end)
        (forward-line 2)
        (prettytex--structure-move)
        (should (equal (get-char-property end 'display) ""))
        (should-not (get-char-property (+ 2 (point)) 'display))
        (forward-line 2)
        (end-of-line)
        (prettytex--structure-move)
        (should-not (get-char-property (+ 2 (line-beginning-position)) 'display))
        (forward-line)
        (prettytex--structure-move)
        (should (equal (prettytex-test-markup "proof") '("Proof." "□")))))))

(ert-deftest prettytex-structure-metadata ()
  (prettytex-test-latex
      (concat "\\documentclass{article}\n% \\date{comment}\n"
              "\\newcommand{\\withtitle}{\\title{definition}}\n"
              "\\AtBeginDocument{\\date{nested}}\n\\verb|\\title{literal}|\n"
              "\\title[Short]{Long {title} $x$}\n\\date{}\n"
              "\\begin{document}\n\\date{17 декабря}\n"
              "\\begin{verbatim}\n\\title{code}\n\\end{verbatim}\n"
              "\\end{document}\n\\date{ignored}\n")
    (buffer-enable-undo)
    (set-buffer-modified-p nil)
    (let ((source (buffer-string)))
      (prettytex-latex-appearance-mode 1)
      (should (equal (prettytex-test-markup "title") '("Long {title} $x$")))
      (should (equal (prettytex-test-markup "date") '("" "17 декабря")))
      (should-not (prettytex-test-math))
      (search-forward "\\date{}")
      (prettytex--structure-move)
      (should (equal (prettytex-test-markup "date") '("\\date{}" "17 декабря")))
      (backward-char)
      (insert "2026")
      (undo-boundary)
      (goto-char 1)
      (prettytex--structure-move)
      (should (equal (prettytex-test-markup "date") '("2026" "17 декабря")))
      (undo-only 1)
      (goto-char 1)
      (search-forward "$x$}")
      (prettytex--structure-move)
      (should (equal (prettytex-test-markup "title") '("\\title[Short]{Long {title} $x$}")))
      (prettytex-set-display 'source)
      (should-not (prettytex-test-markers))
      (setq-local prettytex-latex-appearance-features '(headings text))
      (prettytex-set-display 'pretty)
      (should-not (prettytex-test-markup "title"))
      (should-not (prettytex-test-markup "date"))
      (should (equal source (buffer-string)))
      (should-not (buffer-modified-p)))))

(defun prettytex-test-fold-keys (start body)
  "Check real key dispatch on the header at START and in the BODY."
  (goto-char start)
  (should (eq (key-binding (kbd "TAB")) #'prettytex-toggle-preamble))
  (redisplay t)
  (let ((height (when (display-graphic-p)
                  (cdr (window-text-pixel-size nil start body)))))
    (execute-kbd-macro (kbd "TAB"))
    (when height
      (redisplay t)
      (should (< height (cdr (window-text-pixel-size nil start body))))))
  (should prettytex--fold-open)
  (should (string-prefix-p "▾ LaTeX * " (get-char-property start 'before-string)))
  (execute-kbd-macro [tab])
  (should-not prettytex--fold-open)
  (goto-char body)
  (should-not (eq (key-binding (kbd "TAB")) #'prettytex-toggle-preamble))
  (goto-char 1)
  (execute-kbd-macro (concat "\C-s" "amsmath" "\r"))
  (should prettytex--fold-open)
  (should-not (get-char-property (1- (point)) 'display))
  (prettytex-toggle-preamble)
  (should (= (point) start))
  (goto-char body)
  (prettytex-set-display 'source)
  (should-not prettytex--fold-overlays)
  (should-not (get-char-property start 'display))
  (should-not (get-char-property start 'before-string))
  (prettytex-set-display 'pretty)
  (jit-lock-fontify-now)
  (should prettytex--fold-overlays))

(ert-deftest prettytex-structure-preamble-latex ()
  (save-window-excursion
    (prettytex-test-latex
        (concat "\\documentclass[12pt]{article}\n"
                "\\newcommand{\\fake}{\\author{Not an author}}\n"
                "% \\begin{document}\n\\usepackage{amsmath}\n"
                "\\title{НАЗВАНИЕ}\n\\author[Short]{Анна Петрова}\n"
                "\\date{12 сентября 2021}\n\\usepackage{amssymb}\n"
                "\\begin{document}\nBody.\n\\end{document}\n")
      (switch-to-buffer (current-buffer))
      (buffer-enable-undo)
      (set-buffer-modified-p nil)
      (let ((source (buffer-string)) (undo buffer-undo-list)
            (body (search-forward "Body.")))
        (prettytex-latex-appearance-mode 1)
        (should (equal (get-char-property 1 'display) "> LaTeX * article * 8 строк"))
        (should (equal (prettytex-test-markup "title") '("НАЗВАНИЕ")))
        (should (equal (prettytex-test-markup "author") '("Анна Петрова")))
        (should (equal (prettytex-test-markup "date") '("12 сентября 2021")))
        (should (equal (get-char-property (search-backward "amssymb") 'display) ""))
        (prettytex-test-fold-keys 1 body)
        (should (eq undo buffer-undo-list))
        (should-not (buffer-modified-p))
        (search-backward "Петрова")
        (prettytex--structure-move)
        (should (equal (prettytex-test-markup "author") '("\\author[Short]{Анна Петрова}")))
        (insert "И.")
        (undo-boundary)
        (goto-char (point-max))
        (prettytex--structure-move)
        (should (equal (prettytex-test-markup "author") '("Анна И.Петрова")))
        (should-not prettytex--fold-open)
        (undo-only 1)
        (goto-char 1)
        (prettytex-toggle-preamble)
        (search-forward "article")
        (insert "x")
        (jit-lock-fontify-now)
        (should (string-match-p "articlex" (get-char-property 1 'before-string)))
        (undo-only 1)
        (prettytex-disable)
        (should (equal source (buffer-string)))
        (should-not prettytex--fold-overlays)
        (should-not (memq #'prettytex--fold-search isearch-update-post-hook))))))

(ert-deftest prettytex-structure-preamble-org ()
  (require 'prettytex-org-appearance)
  (require 'ox-latex)
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (insert "#+TITLE: НАЗВАНИЕ\n#+AUTHOR: Анна Петрова\n#+DATE: 12 сентября 2021\n"
              "#+LATEX_CLASS: article\n#+LATEX_HEADER: \\usepackage{amsmath}\n"
              "\n* Body\n:PROPERTIES:\n:CUSTOM_ID: body\n:END:\n"
              "#+begin_src text\n#+LATEX_HEADER: example\n#+end_src\n")
      (org-mode)
      (let* ((org-export-use-babel nil)
             (org-export-time-stamp-file nil)
             (org-latex-prefer-user-labels t)
             (source (buffer-string))
             (export (org-export-as 'latex))
             (body (search-backward "Body")))
        (prettytex-org-mode 1)
        (prettytex-org-appearance-mode 1)
        (jit-lock-fontify-now)
        (should (equal (get-char-property 1 'before-string) "> LaTeX * article * 5 строк\n"))
        (should-not (get-char-property (search-forward "example") 'display))
        (should (equal (get-char-property (search-backward "#+AUTHOR") 'display) ""))
        (prettytex-test-fold-keys 1 body)
        (should (equal export (org-export-as 'latex)))
        (prettytex-disable)
        (should-not prettytex--fold-overlays)
        (should (equal source (buffer-string)))))))

(ert-deftest prettytex-structure-preamble-open-source ()
  (save-window-excursion
    (prettytex-test-latex
        (concat "% Generated\n\\documentclass[14pt]{article}\n\\usepackage{tikz}\n"
                "\\author{Иван}\n\\date{\\today}\n\\title{Заголовок}\n"
                "\\hypersetup{\n pdflang={English}}\n\\begin{document}\nBody\n\\end{document}")
      (switch-to-buffer (current-buffer))
      (prettytex-latex-appearance-mode 1)
      (let ((text (buffer-string)))
        (goto-char (car prettytex--fold-region))
        (execute-kbd-macro (kbd "TAB"))
        (search-forward "pdflang")
        (jit-lock-fontify-now)
        (should-not (prettytex-test-markers "author"))
        (should-not (prettytex-test-markers "date"))
        (should-not (prettytex-test-markers "title"))
        (execute-kbd-macro [tab])
        (should-not prettytex--fold-open)
        (should (= (point) (car prettytex--fold-region)))
        (should (equal (prettytex-test-markup "author") '("Иван")))
        (should (equal (prettytex-test-markup "title") '("Заголовок")))
        (should (equal text (buffer-string)))))))

(ert-deftest prettytex-structure-preamble-org-modern ()
  (skip-unless (require 'org-modern nil t))
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (insert "#+STARTUP: overview\n#+TITLE: Статья\n#+AUTHOR: Иван\n"
              "#+LATEX_HEADER: \\usepackage{tikz}\n#+SELECT_TAGS: export\n"
              "#+LATEX_HEADER: \\usetikzlibrary{babel}\n\n* Body\n")
      (org-mode)
      (org-modern-mode 1)
      (setq-local prettytex-org-appearance-features prettytex--org-full-features)
      (prettytex-org-appearance-mode 1)
      (goto-char 1)
      (font-lock-ensure)
      (jit-lock-fontify-now)
      (should-not (invisible-p 1))
      (execute-kbd-macro (kbd "TAB"))
      (jit-lock-fontify-now)
      (dotimes (_ 6)
        (should-not (invisible-p (point)))
        (should-not (get-char-property (point) 'display))
        (should (eq (key-binding (kbd "TAB")) #'prettytex-toggle-preamble))
        (forward-line))
      (search-backward "library")
      (execute-kbd-macro (kbd "TAB"))
      (should-not prettytex--fold-open)
      (should (= (point) 1))
      (should (equal (get-char-property 1 'display) "> LaTeX * article * 6 строк"))
      (search-forward "Body")
      (should-not (eq (key-binding (kbd "TAB")) #'prettytex-toggle-preamble))
      (prettytex-org-appearance-mode -1)
      (should-not prettytex--fold-overlays))))

(defun prettytex-test-edit-open-preamble ()
  "Check the display between successive edits, before JIT catches up."
  (goto-char 1)
  (prettytex-toggle-preamble)
  (search-forward "amsmath")
  (jit-lock-fontify-now)
  (let ((header (get-char-property 1 'before-string)))
    (should (string-prefix-p "▾ LaTeX" header))
    (dolist (letter '(?x ?y))
      (insert letter)
      (should (equal header (get-char-property 1 'before-string)))
      (should (equal "│ " (get-char-property (point) 'line-prefix)))
      (should (eq (key-binding (kbd "TAB")) #'prettytex-toggle-preamble))
      (should-not (get-char-property (1- (point)) 'display)))
    (delete-char -2)
    (should (equal header (get-char-property 1 'before-string)))
    (jit-lock-fontify-now)
    (should (equal header (get-char-property 1 'before-string)))
    (prettytex-toggle-preamble)
    (should-not prettytex--fold-open)
    (should (string-prefix-p "> LaTeX" (get-char-property 1 'display)))))

(ert-deftest prettytex-structure-preamble-typing-latex ()
  (prettytex-test-latex
      "\\documentclass{article}\n\\usepackage{amsmath}\n\\begin{document}\nBody\n\\end{document}"
    (prettytex-latex-appearance-mode 1)
    (prettytex-test-edit-open-preamble)))

(ert-deftest prettytex-structure-preamble-typing-org ()
  (require 'prettytex-org-appearance)
  (with-temp-buffer
    (insert "#+LATEX_CLASS: article\n#+LATEX_HEADER: \\usepackage{amsmath}\n\nBody\n")
    (org-mode)
    (when (require 'org-modern nil t) (org-modern-mode 1))
    (prettytex-org-appearance-mode 1)
    (prettytex-test-edit-open-preamble)))

(ert-deftest prettytex-structure-edit-environment-delimiters ()
  (prettytex-test-latex
      (concat "\\documentclass{article}\n\\begin{document}\n"
              "\\section{First}\nAbove $a$.\n\n"
              "\\begin{theorem}\nBody $x$.\n\\end{theorem}\n\n"
              "\\section{Last}\nBelow $b$.\n\\begin{proof}Done.\\end{proof}\n\\end{document}")
    (prettytex-latex-appearance-mode 1)
    (jit-lock-fontify-now)
    (let ((neighbors (append (prettytex-test-markers "section")
                             (prettytex-test-markers "proof")
                             (cl-remove-if-not (lambda (ov) (overlay-get ov 'prettytex-math))
                                               (overlays-in 1 (point-max)))))
          (env prettytex--environments))
      (should (length= neighbors 7))
      (dolist (command '("\\begin{theorem" "\\end{theorem"))
        (goto-char 1)
        (search-forward command)
        (prettytex--structure-move)
        (dolist (repair '(nil t))
          (if repair (insert "}") (delete-char 1))
          (should prettytex--master-timer)
          ;; Run the queued rebuild, even if JIT already repaired the line.
          (jit-lock-fontify-now)
          (timer-event-handler prettytex--master-timer)
          (should-not prettytex--master-timer)
          (should (cl-every #'overlay-buffer neighbors))
          (should (eq env prettytex--environments))
          (save-excursion
            (goto-char 1)
            (prettytex--structure-move)
            (should (equal (prettytex-test-markup "theorem")
                           (when repair '("Theorem." ""))))))))))

(ert-deftest prettytex-structure-environment-edit-with-aux ()
  (prettytex-test-project
    (prettytex-test--write "main.tex"
      (concat "\\documentclass{article}\n\\begin{document}\n\\section{First}\n"
              "\\begin{theorem}\\label{x}Body.\\end{theorem}\n"
              "\\begin{proof}\nDone.\n\\end{proof}\n\nBelow $b$. See \\ref{x}.\n\\end{document}"))
    (prettytex-test--write "main.aux" "\\newlabel{x}{{4}{1}}\n")
    (with-current-buffer (prettytex-test--open "main.tex")
      (prettytex-latex-appearance-mode 1)
      (should (equal (prettytex-test-markup 'ref) '("4")))
      (let ((heading (car (prettytex-test-markers "section")))
            (math (cdr (get-char-property-and-overlay
                        (save-excursion (search-forward "$b")) 'prettytex-math))))
        (search-forward "\\begin{pro")
        (insert "x")
        (should-not (overlay-get math 'prettytex-recheck))
        (timer-event-handler prettytex--master-timer)
        (should-not (prettytex-test-markup 'ref))
        (should (equal (car (prettytex-test-markup "theorem")) "Theorem."))
        (delete-char -1)
        (timer-event-handler prettytex--master-timer)
        (should (equal (prettytex-test-markup 'ref) '("↺4")))
        (should (equal (car (prettytex-test-markup "theorem")) "Theorem ↺4."))
        (should (overlay-buffer heading))
        (should (overlay-buffer math))))))

(ert-deftest prettytex-structure-rename-list ()
  (prettytex-test-latex "\\begin{itemize}\n\\item one\n\\end{itemize}\n\nLast $x$."
    (prettytex-latex-appearance-mode 1)
    (should (equal (prettytex-test-markup "item") '("•")))
    (let ((math (cdr (get-char-property-and-overlay
                      (save-excursion (search-forward "$x")) 'prettytex-math))))
      (dotimes (_ 2)
        (search-forward "itemize")
        (replace-match "enumerate" t t)
        (timer-event-handler prettytex--master-timer))
      (should (equal (prettytex-test-markup "item") '("‣")))
      (should (overlay-buffer math)))))

(ert-deftest prettytex-structure-list-typing ()
  (prettytex-test-latex
      "\\begin{itemize}\n\\item one\n\\item[Title] two\n\\end{itemize}\n"
    (prettytex-latex-appearance-mode 1)
    (jit-lock-fontify-now)
    (dolist (word '("one" "two"))
      (search-forward word)
      (let* ((start (line-beginning-position))
             (marker (get-char-property start 'display)))
        (should (equal marker (if (equal word "one") "•" "")))
        (insert "x")
        (should (equal marker (get-char-property start 'display)))
        (delete-char -1)
        (should (equal marker (get-char-property start 'display)))
        (jit-lock-fontify-now)
        (should (equal marker (get-char-property start 'display)))))
    (goto-char 1)
    (search-forward "\\item ")
    (insert "[New]")
    (should (equal (prettytex-test-markup "item") '("New" "Title")))
    (delete-char -5)
    (should (equal (prettytex-test-markup "item") '("•" "Title")))
    (search-backward "item")
    (delete-char 1)
    (should (equal (prettytex-test-markup "item") '("Title")))))

(ert-deftest prettytex-structure-preamble-absent ()
  (dolist (text '("Chapter.\n\\title{Title}\nText.\n"
                  "\\documentclass{article}\n% \\begin{document}\nNo body yet.\n"))
    (prettytex-test-latex text
      (prettytex-latex-appearance-mode 1)
      (should-not prettytex--fold-overlays)
      (should-error (prettytex-toggle-preamble) :type 'user-error))))

(ert-deftest prettytex-structure-preamble-setup-class ()
  (require 'prettytex-org-appearance)
  (prettytex-test-project
    (prettytex-test--write "main.org" "#+SETUPFILE: base.setup\n\nText.\n")
    (prettytex-test--write "base.setup" "#+LATEX_CLASS: report\n")
    (with-current-buffer (prettytex-test--open "main.org" 'org)
      (prettytex-org-appearance-mode 1)
      (prettytex-refresh-preamble)
      (should (equal (get-char-property 1 'display) "> LaTeX * report * 1 строка"))
      (prettytex-test--write "base.setup" "#+LATEX_CLASS: book\n")
      (prettytex-refresh-preamble)
      (should (equal (get-char-property 1 'display) "> LaTeX * book * 1 строка"))
      (prettytex-disable))))

(ert-deftest prettytex-structure-commands-and-protection ()
  (let ((prettytex-text-command-rules nil))
    (prettytex-register-text-command "\\keyword" :face 'bold :prefix "«" :suffix "»")
    (prettytex-test-latex
        (concat "\\documentclass{article}\\newcommand{\\foo}{\\textit{preamble}}\n"
                "\\begin{document}\n% \\textit{comment}\n\\verb|\\textit{literal}|\n"
                "\\begin{verbatim}\n\\textit{verbatim}\n\\end{verbatim}\n"
                "\\newcommand{\\foo}{\\textit{definition}}\n$\\textit{math}$\n"
                "\\keyword{Word}\\footnote{Details} \\caption[Short]{Long}\n"
                "\\begin{itemize}\n\\item one\n\\item[Title] two\n\\end{itemize}\n"
                "\\textit{ok} \\textit{incomplete\n\\end{document}")
      (prettytex-latex-appearance-mode 1)
      (should (equal (prettytex-test-markup "keyword") '("«Word»")))
      (should (equal (prettytex-test-markup "caption") '("Caption. Long")))
      (should (equal (prettytex-test-markup "footnote") '("〔Details〕")))
      (should (equal (prettytex-test-markup "textit") '("ok")))
      (should (equal (prettytex-test-markup "item") '("•" "Title")))
      (should (length= (prettytex-test-markers 'comments) 1)))))

(ert-deftest prettytex-structure-build-selection ()
  (prettytex-test-project
    (let ((prettytex-environment-rules nil))
      (dolist (pair '(("a" "Theorem") ("b" "Lemma")))
        (prettytex-test--write (concat (car pair) ".tex")
                               (concat "\\documentclass{" (car pair) "}\n\\begin{document}\n"
                                       "\\input{part}\n\\end{document}"))
        (prettytex-test--write (concat (car pair) ".cls") (concat "\\RequirePackage{" (car pair) "}"))
        (prettytex-test--write (concat (car pair) ".sty")
                               (concat "\\newtheorem{thm}{" (cadr pair) "}")))
      (prettytex-test--write "part.tex" "A \\begin{thm}B\\end{thm}.")
      (with-current-buffer (prettytex-test--open "part.tex")
        (prettytex-latex-appearance-mode 1)
        (should-not (prettytex-test-markup "thm"))
        (prettytex-select-master "a")
        (should (equal (prettytex-test-markup "thm") '("Theorem." "")))
        (prettytex-select-master "b")
        (should (equal (prettytex-test-markup "thm") '("Lemma." "")))
        (prettytex-register-environment "thm" :role 'theorem :title "Теорема" :end-display "◇")
        (should (equal (prettytex-test-markup "thm") '("Теорема." "◇")))))))

(ert-deftest prettytex-structure-number-sources ()
  (prettytex-test-project
    (dolist (name '("a" "b"))
      (prettytex-test--write (concat name ".tex")
                             "\\documentclass{article}\n\\begin{document}\n\\input{part}\n\\end{document}"))
    (prettytex-test--write "part.tex"
                           "See \\ref{thm:x}, \\eqref{eq}, \\autoref{thm:x}, \\cref{eq}, \\cite{k}.")
    (prettytex-test--write "chapter.aux"
                           (concat "\\newlabel{thm:x}{{2}{1}{}{theorem.2}{}}\n"
                                   "\\newlabel{eq}{{3.4}{1}}\n\\newlabel{eq@cref}{{[equation][4][3]3.4}{}}\n"
                                   "\\bibcite{k}{9}\n"))
    (prettytex-test--write "a.aux" "\\relax\n\\@input{chapter.aux}\n")
    (prettytex-test--write "b.aux" "\\newlabel{thm:x}{{7}{2}}\n")
    (with-current-buffer (prettytex-test--open "part.tex")
      (prettytex-latex-appearance-mode 1)
      (cl-letf (((symbol-function 'start-process) (lambda (&rest _) (ert-fail "No TeX")))
                ((symbol-function 'make-process) (lambda (&rest _) (ert-fail "No TeX"))))
        (should-not (prettytex-test-markup 'ref))
        (prettytex-select-master "a")
        (should (equal (prettytex-test-markup 'ref) '("2")))
        (should (equal (prettytex-test-markup 'eqref) '("(3.4)")))
        (should (equal (prettytex-test-markup 'autoref) '("Theorem 2")))
        (should (equal (prettytex-test-markup 'cref) '("eq. (3.4)")))
        (should (equal (prettytex-test-markup 'cite) '("[9]")))
        (prettytex-select-master "b")
        (should (equal (prettytex-test-markup 'ref) '("7")))
        (should-not (prettytex-test-markup 'cite))
        (set-file-times "b.aux" (time-subtract (current-time) 80))
        (prettytex--check-files (current-buffer))
        (should-not (prettytex-test-markup 'ref))
        (prettytex-select-master "a")
        (should (equal (prettytex-test-markup 'ref) '("2")))
        (delete-file "chapter.aux")
        (prettytex--check-files (current-buffer))
        (should-not (prettytex-test-markup 'ref))
        (should (string-search "\\ref{thm:x}" (buffer-string)))))))

(ert-deftest prettytex-structure-aux-subdirectories ()
  (prettytex-test-project
    (prettytex-test--write "main.tex"
      "\\documentclass{article}\\begin{document}\\input{chapters/part}\\end{document}")
    (prettytex-test--write "chapters/part.tex" "See \\ref{x} and \\cite{k}.")
    (prettytex-test--write "refs.bib" "entry")
    (prettytex-test--write "out/pdf/main-other.aux" "\\newlabel{x}{{99}{1}}\n")
    (with-current-buffer (prettytex-test--open "chapters/part.tex")
      (prettytex-select-master "../main")
      (prettytex-latex-appearance-mode 1)
      (should-not (prettytex-test-markup 'ref))
      (prettytex-test--write "out/pdf/main.bbl" "entry")
      (prettytex-test--write "out/pdf/chapters/part.aux" "\\newlabel{x}{{4}{1}}\n")
      (prettytex-test--write "out/pdf/main.aux"
        "\\@input{chapters/part.aux}\n\\bibdata{refs}\n\\bibcite{k}{2}\n")
      (prettytex--check-files (current-buffer))
      (should (equal (prettytex-test-markup 'ref) '("4")))
      (should (equal (prettytex-test-markup 'cite) '("[2]")))
      (should (string-search "out/pdf/main.aux" (prettytex--describe-presentation)))
      (prettytex-test--write "out/proof/main.aux" "\\newlabel{x}{{6}{1}}\n")
      (prettytex--check-files (current-buffer))
      (should-not (prettytex-test-markup 'ref))
      (should (string-search "ambiguous AUX" (prettytex--describe-presentation)))
      (prettytex-select-aux-file "out/proof/main.aux")
      (should (equal (prettytex-test-markup 'ref) '("6")))
      (prettytex-select-aux-file nil)
      (should-not (prettytex-test-markup 'ref))
      (prettytex-test--write "main.aux" "\\newlabel{x}{{7}{1}}\n")
      (prettytex--check-files (current-buffer))
      (should (equal (prettytex-test-markup 'ref) '("7")))
      (setq-local TeX-output-dir "out/pdf")
      (prettytex--master-check-choice)
      (should (equal (prettytex-test-markup 'ref) '("4")))
      (delete-file (expand-file-name "out/pdf/main.aux" prettytex-test--root))
      (prettytex--check-files (current-buffer))
      (should-not (prettytex-test-markup 'ref)))))

(ert-deftest prettytex-structure-aux-jobs ()
  (prettytex-test-project
    (prettytex-test--write "main.tex"
      "\\documentclass{article}\\begin{document}\\label{x} See \\ref{x}.\\end{document}")
    (prettytex-test--write ".latexmkrc" "$aux_dir = 'build/default'; # plain\n")
    (prettytex-test--write "main.aux" "\\newlabel{x}{{99}{1}}\n")
    (with-current-buffer (prettytex-test--open "main.tex")
      (prettytex-latex-appearance-mode 1)
      (should (string-search "build/default/main.aux" (prettytex--describe-presentation)))
      (should-not (prettytex-test-markup 'ref))
      (prettytex-test--write "build/default/main.aux" "\\newlabel{x}{{1}{1}}\n")
      (prettytex--check-files (current-buffer))
      (should (equal (prettytex-test-markup 'ref) '("1")))
      (prettytex-test--write "build/print/main-print.aux" "\\newlabel{x}{{5}{1}}\n")
      (prettytex-test--write "build/print/main-print.log" "! Error\n")
      (prettytex-select-aux-file "build/print/main-print.aux")
      (should-not (prettytex-test-markup 'ref))
      (prettytex-test--write "build/print/main-print.log" "Output written on main-print.pdf\n")
      (prettytex--check-files (current-buffer))
      (should (equal (prettytex-test-markup 'ref) '("5")))
      (prettytex-select-aux-file nil)
      (should (equal (prettytex-test-markup 'ref) '("1")))
      (prettytex-test--write ".latexmkrc" "$aux_dir = \"build/proof\";\n")
      (prettytex--check-files (current-buffer))
      (should-not (prettytex-test-markup 'ref))
      (should (string-search "build/proof/main.aux" (prettytex--describe-presentation))))))

(ert-deftest prettytex-structure-aux-dynamic-template ()
  (prettytex-test-project
    (prettytex-test--write "main.tex"
      (concat "\\input{styles/\\Variant/setup.tex}\n"
              "\\begin{document}\\label{x} See \\ref{x}.\\end{document}\n"))
    (prettytex-test--write "styles/draft/setup.tex" "\\documentclass{article}\n")
    (prettytex-test--write "build/main.aux" "\\newlabel{x}{{3}{1}}\n")
    (let ((records (concat "PWD " (directory-file-name default-directory)
                           "\nINPUT ./main.tex\nINPUT styles/draft/setup.tex\n")))
      (with-current-buffer (prettytex-test--open "main.tex")
        (prettytex-latex-appearance-mode 1)
        (should-not (prettytex-test-markup 'ref))
        (prettytex-test--write "build/main.fls" (concat records "OUTPUT build/other.aux\n"))
        (prettytex--check-files (current-buffer))
        (should-not (prettytex-test-markup 'ref))
        (prettytex-test--write "build/main.fls" (concat records "OUTPUT build/main.aux\n"))
        (prettytex--check-files (current-buffer))
        (should (equal (prettytex-test-markup 'ref) '("3")))
        (prettytex-test--write "styles/draft/setup.tex" "% changed\n")
        (prettytex--check-files (current-buffer))
        (should (equal (prettytex-test-markup 'ref) '("↺3")))
        (delete-file "build/main.fls")
        (prettytex--check-files (current-buffer))
        (should-not (prettytex-test-markup 'ref))))))

(ert-deftest prettytex-structure-fold-and-outline ()
  (prettytex-test-latex
      (concat "Start.\n\\section{First}\n\\textbf{Keep} this.\n"
              "\\subsection*{Next}\n\\footnote{Note}\n\\section{Last}\nDone.\n")
    (require 'tex-fold)
    (require 'reftex)
    (outline-minor-mode 1)
    (TeX-fold-mode 1)
    (let ((text (buffer-string))
          (level (save-excursion (search-forward "Next") (LaTeX-current-section))))
      (prettytex-latex-appearance-mode 1)
      (should (equal (prettytex-test-markup "section") '("First" "Last")))
      (should (equal (prettytex-test-markup "subsection") '("Next")))
      (goto-char 1)
      (outline-next-heading)
      (should (looking-at-p (regexp-quote "\\section{First}")))
      (outline-hide-subtree)
      (should (invisible-p (save-excursion (search-forward "Keep"))))
      (outline-show-subtree)
      (search-forward "Next")
      (should (= level (LaTeX-current-section)))
      (goto-char 1)
      (TeX-fold-region 1 (point-max))
      (let* ((pos (save-excursion (search-forward "Keep") (1- (point))))
             (fold (seq-find (lambda (ov) (eq (overlay-get ov 'category) 'TeX-fold))
                             (overlays-at pos))))
        (should fold)
        (should-not (prettytex-test-markup "textbf"))
        (TeX-fold-clearout-buffer)
        (should (equal (prettytex-test-markup "textbf") '("Keep")))
        (TeX-fold-region 1 (point-max))
        (prettytex-latex-mode -1)
        (should (eq (get-char-property pos 'category) 'TeX-fold))
        (should (and outline-minor-mode TeX-fold-mode))
        (should (equal text (buffer-string)))))))

(ert-deftest prettytex-structure-references-stale-or-ambiguous ()
  (prettytex-test-project
    (prettytex-test--write "main.tex"
                           "\\documentclass{article}\n\\begin{document}\nA \\ref{x} B.\n\\end{document}")
    (prettytex-test--write "main.aux" "\\newlabel{x}{{1}{1}}\n\\newlabel{x}{{2}{2}}\n")
    (with-current-buffer (prettytex-test--open "main.tex")
      (prettytex-latex-appearance-mode 1)
      (should-not (prettytex-test-markup 'ref))
      (prettytex-test--write "main.aux" "\\newlabel{x}{{5}{1}}\n")
      (prettytex--check-files (current-buffer))
      (should (equal (prettytex-test-markup 'ref) '("5")))
      (goto-char (point-max))
      (insert "\n")
      (should-not (prettytex-test-markup 'ref)))))

(ert-deftest prettytex-structure-window ()
  (save-window-excursion
    (prettytex-test-latex
        (concat "Heading.\n\\section{Codes}\nA \\textbf{word}.\n"
                "\\begin{proof}Proof text.\\end{proof}\n")
      (switch-to-buffer (current-buffer))
      (prettytex-latex-appearance-mode 1)
      (prettytex-select-font-preset 'latex)
      (goto-char 1)
      (jit-lock-fontify-now)
      (redisplay t)
      (should (equal (prettytex-test-markup "textbf") '("word")))
      (let* ((ov (car (prettytex-test-markers "textbf")))
             (short (when (display-graphic-p) (prettytex-test-formula-size ov))))
        (search-forward "word")
        (prettytex--structure-move)
        (redisplay t)
        (should (equal (prettytex-test-markup "textbf") '("\\textbf{word}")))
        (when short
          (let ((long (prettytex-test-formula-size ov)))
            (message "Text command width, pretty %S source %S" short long)
            (should (< (car short) (car long)))))
        (goto-char 1)
        (prettytex--structure-move)
        (should (equal (prettytex-test-markup "textbf") '("word"))))
      (prettytex-reset-typography)
      (prettytex-latex-mode -1))))

(ert-deftest prettytex-structure-shared-manual-rule ()
  (require 'prettytex-org-appearance)
  (let ((prettytex-environment-rules nil))
    (with-temp-buffer
      (org-mode)
      (insert "Text.\n#+begin_demo\nBody.\n#+end_demo\n\n"
              "#+begin_demo\nExplicit □\n#+end_demo\n")
      (goto-char 1)
      (let ((text (buffer-string)))
        (prettytex-org-appearance-mode 1)
        (jit-lock-fontify-now)
        (prettytex-register-environment "demo" :role 'proof :title "Проверка" :end-display "□")
        (jit-lock-fontify-now)
        (let ((labels (mapcar (lambda (ov) (overlay-get ov 'prettytex-org-label))
                              (overlays-in 1 (point-max)))))
          (should (= (cl-count "Проверка." labels :test #'equal) 2))
          (should (= (cl-count "□" labels :test #'equal) 1)))
        (prettytex-org-appearance-mode -1)
        (should (equal text (buffer-string)))))
    (prettytex-test-latex "A \\begin{demo}Body\\end{demo}."
      (prettytex-latex-appearance-mode 1)
      (should (equal (prettytex-test-markup "demo") '("Проверка." "□"))))))

(ert-deftest prettytex-structure-macro-scope ()
  (prettytex-test-latex
      (concat "Here.\n\\newtheorem{claim}{Claim}\n"
              "\\begin{claim}A\\end{claim}\n"
              "\\renewenvironment{claim}{\\unknown}{\\unknown}\n"
              "\\begin{claim}B\\end{claim}\n"
              "\\begin{theorem}X\\end{lemma}\n"
              "\\texttt{code} \\textsl{term} \\textsf{sans} \\textrm{roman}\n")
    (prettytex-latex-appearance-mode 1)
    (should (equal (prettytex-test-markup "claim") '("Claim." "")))
    (should-not (prettytex-test-markers "theorem"))
    (dolist (name '("texttt" "textsl" "textsf" "textrm"))
      (should (length= (prettytex-test-markers name) 1)))))

(ert-deftest prettytex-citation-notes-and-groups ()
  (prettytex-test-project
    (prettytex-test--write "main.tex"
      (concat "\\documentclass{article}\n\\begin{document}\n"
              "See~\\cite[с.~5--7]{a,b}, \\autocite[см.][\\S~2]{b}.\n"
              "\\parencite[][p. 8]{a} \\Citep[see also][]{b,a} \\citealp*{a}.\n"
              "\\cites[see][p. 3]{a}[p. 4]{b}.\n"
              "\\Autocites(cf.)(here)[ch.~4]{a}\n [p.~5]{b}.\n"
              "\\parencites(last){b}[{[x]}]{a} \\footcite[note]{a}.\n"
              "\\cite[Theorem\n  3]{a} \\citenum{b}.\n\\end{document}"))
    (prettytex-test--write "main.aux" "\\bibcite{a}{2}\n\\bibcite{b}{9}\n")
    (with-current-buffer (prettytex-test--open "main.tex")
      (let ((source (buffer-string)) (tick (buffer-chars-modified-tick)))
        (prettytex-latex-appearance-mode 1)
        (should (equal (prettytex-test-markup 'cite)
                       '("[2, 9, с. 5–7]" "[см. 9, § 2]" "[2, p. 8]" "[see also 9, 2]" "2"
                         "[see 2, p. 3; 9, p. 4]" "[cf. 2, ch. 4; 9, p. 5, here]"
                         "[9; 2, [x], last]" "〔2, note〕" "[2, Theorem 3]" "9")))
        (should (equal (get-char-property (1- (search-forward "See~")) 'display) " "))
        (let ((owner (nth 6 (prettytex-test-markers 'cite))))
          (should (equal (overlay-get owner 'help-echo) "a; b"))
          (search-forward "p.~5")
          (prettytex--structure-move)
          (should-not (get-char-property (overlay-start owner) 'display))
          (goto-char 1)
          (prettytex--structure-move)
          (should (equal (nth 6 (prettytex-test-markup 'cite))
                         "[cf. 2, ch. 4; 9, p. 5, here]")))
        (prettytex-set-display 'source)
        (should-not (prettytex-test-markers 'cite))
        (should (equal (buffer-string) source))
        (should (= (buffer-chars-modified-tick) tick))))))

(ert-deftest prettytex-citation-keep-uncertain-source ()
  (prettytex-test-project
    (prettytex-test--write "main.tex"
      (concat "\\documentclass{article}\n\\cite{a}\n\\begin{document}\n"
              "% \\autocite{a}\n\\verb|\\cite{a}| $\\cite{a}$\n"
              "\\nocite{a} \\fullcite{a} \\textcite{a} \\citeauthor{a}\n"
              "\\cites{a}" (make-string 4100 ?\s) "{x}\n"
              "\\cite[\\unknown{x}]{a} \\cite{x,a} \\cite{a,} \\cite{a,,a}\n"
              "\\cites{a}[missing]{x} \\cites{a}[incomplete] \\cite{dup}\n"
              "\\cite[see][here][extra]{a} \\cite{\\dynamic} \\supercite[p. 3]{a}\n"
              "\\autocite[unfinished{a}\n\n\\cite{a}.\n\\end{document}"))
    (prettytex-test--write "main.aux"
      "\\bibcite{a}{4}\n\\bibcite{dup}{2}\n\\bibcite{dup}{3}\n")
    (with-current-buffer (prettytex-test--open "main.tex")
      (prettytex-latex-appearance-mode 1)
      (should (equal (prettytex-test-markup 'cite) '("[4]")))
      (insert "% edit\n")
      (should (equal (prettytex-test-markup 'cite)
                     '("[@x, ↺4]" "[↺4; @x, missing]" "[↺4]"))))))

(defun prettytex-test-link-help (pos)
  (let ((pair (get-char-property-and-overlay pos 'help-echo)))
    (should (functionp (car pair)))
    (funcall (car pair) (selected-window) (cdr pair) pos)))

(ert-deftest prettytex-link-citations ()
  (prettytex-test-project
    (prettytex-test--write "main.tex"
      (concat "\\documentclass{article}\n\\begin{document}\n"
              "See \\autocites[see][p. 7]{a, B}[ch. 4]{a}.\n\\end{document}"))
    (prettytex-test--write "refs.bib"
      (concat "@article{a, author={Ann Lee}, title={{First} paper}, journal={Annals}, year=2025}\n"
              "@book{B, editor={Li Wu}, title={Second work}, date={2021}}\n"))
    (prettytex-test--write "main.bbl" "")
    (prettytex-test--write "main.aux" "\\bibdata{refs}\n\\bibcite{a}{2}\n\\bibcite{B}{7}\n")
    (with-current-buffer (prettytex-test--open "main.tex")
      (prettytex-latex-appearance-mode 1)
      (should (equal (prettytex-test-markup 'cite) '("[see 2, 7, p. 7; 2, ch. 4]")))
      (should-not prettytex--bib-cache)
      (let* ((source (current-buffer))
             (tick (buffer-chars-modified-tick))
             (note (1- (search-forward "p. 7")))
             (a (1- (search-forward "{a")))
             (b (1- (search-forward "B")))
             (repeat (1- (search-forward "{a"))))
        (goto-char 1)
        (should-not (get-char-property note 'prettytex-cite-key))
        (should (equal (get-char-property b 'prettytex-cite-key) "B"))
        (should (equal (prettytex-test-link-help a) "Ann Lee\nFirst paper\nAnnals, 2025\na"))
        (should (equal (prettytex-test-link-help b) "Li Wu\nSecond work\n2021\nB"))
        (should (equal (prettytex-test-link-help a) (prettytex-test-link-help repeat)))
        (should-not (get-file-buffer (expand-file-name "refs.bib")))
        (should (= (point) 1))
        (goto-char b)
        (prettytex--structure-move)
        (should (eq (key-binding (kbd "M-.")) #'prettytex-open-citation))
        (should-not (lookup-key (get-char-property b 'keymap) [mouse-1]))
        (should-not (get-char-property a 'display))
        (save-window-excursion
          (switch-to-buffer source)
          (cl-letf (((symbol-function 'prettytex--citation-pdfs)
                     (lambda (key) (should (equal key "B")) nil)))
            (prettytex-open-citation))
          (push (current-buffer) prettytex-test--buffers)
          (should (looking-at "@book{B"))
          (search-forward "Second work")
          (replace-match "Revised work")
          (xref-go-back)
          (should (eq source (current-buffer))))
        (goto-char 1)
        (prettytex--structure-move)
        (should (string-search "Revised work" (prettytex-test-link-help b)))
        (should (= (buffer-chars-modified-tick) tick))))))

(defvar citar-bibliography)
(defvar citar-library-paths)
(defvar citar-file-open-functions)

(ert-deftest prettytex-link-citar-pdf ()
  (skip-unless (require 'citar nil t))
  (prettytex-test-project
    (prettytex-test--write "main.tex"
      "\\documentclass{article}\n\\begin{document}\nSee \\cite{aa,bb}.\n\\end{document}")
    (prettytex-test--write "refs.bib" "@book{aa, title={First}}\n@book{bb, title={Second}}\n")
    (prettytex-test--write "main.bbl" "")
    (prettytex-test--write "main.aux" "\\bibdata{refs}\n\\bibcite{aa}{2}\n\\bibcite{bb}{12}\n")
    (prettytex-test--write "library/bb.pdf" "%PDF-1.4\n")
    (prettytex-test--write "library/bb.txt" "Notes")
    (prettytex-test--write "library/extra.pdf" "%PDF-1.4\n")
    (prettytex-test--write "personal.bib" "@book{aa, title={First}, file={extra.pdf}}\n")
    (prettytex-test--write "unrelated.bib" "@book{aa, title={Other}, file={extra.pdf}}\n")
    (save-window-excursion
      (switch-to-buffer (prettytex-test--open "main.tex"))
      (let* ((citar-bibliography nil)
             (citar-library-paths (list (expand-file-name "library")))
             (opened nil)
             (citar-file-open-functions (list (cons t (lambda (path) (setq opened path))))))
        (prettytex-latex-appearance-mode 1)
        (should (equal (prettytex-test-markup 'cite) '("[2, 12]")))
        (let* ((pos (save-excursion (- (search-forward "bb") 2)))
               (text (get-char-property pos 'display))
               (map (get-text-property 0 'keymap text))
               (help (get-text-property 0 'help-echo text)))
          (should (equal text "12"))
          (should (equal (funcall help (selected-window) text 1) "Second\nbb"))
          (should (eq (lookup-key map [mouse-1]) #'prettytex-open-citation))
          (should-not (prettytex--citation-pdfs "aa"))
          (let ((citar-bibliography (list (expand-file-name "personal.bib"))))
            (should (equal (prettytex--citation-pdfs "aa")
                           (list (expand-file-name "library/extra.pdf")))))
          (let ((citar-bibliography (list (expand-file-name "unrelated.bib"))))
            (should-not (prettytex--citation-pdfs "aa")))
          (goto-char pos)
          (call-interactively (lookup-key map [mouse-1]))
          (should (equal opened (expand-file-name "library/bb.pdf")))
          (should-not citar-bibliography))))))

(ert-deftest prettytex-link-statement-in-sibling ()
  (prettytex-test-project
    (prettytex-test--write "main.tex"
      (concat "\\documentclass{article}\n\\newtheorem{thm}{Теорема}\n"
              "\\newcommand{\\sym}{\\alpha}\n\\begin{document}\n\\input{results}\n"
              "\\renewcommand{\\sym}{\\beta}\n\\input{proofs}\n\\end{document}\n"))
    (prettytex-test--write "results.tex"
      (concat "\\begin{thm}[Граница]% note\n\\label{thm:a}\n"
              "Пусть $\\sym$ и \\(\\gamma\\). % hidden \\end{thm}\n"
              "Тогда $\\unknown{v}$.\\end{thm}\nOutside.\n"))
    (prettytex-test--write "proofs.tex" "See \\ref{thm:a}.\n")
    (prettytex-test--write "main.aux" "\\newlabel{thm:a}{{3.2}{5}{Граница}{thm.3.2}{}}\n")
    (with-current-buffer (prettytex-test--open "proofs.tex")
      (prettytex-latex-appearance-mode 1)
      (should (equal (prettytex-test-markup 'ref) '("3.2")))
      (let* ((pos (1- (search-forward "thm:a")))
             (help (prettytex-test-link-help pos)))
        (should (string-search "Теорема 3.2" help))
        (should (string-search "Пусть α и γ." help))
        (should (string-search "$\\unknown{v}$" help))
        (should-not (string-match-p "hidden\\|Outside" help))
        (should-not (get-file-buffer (expand-file-name "results.tex")))
        (prettytex-test--write "results.tex" "Now stale.\n")
        (should-not (string-search "Пусть" (prettytex-test-link-help pos)))))))

(ert-deftest prettytex-link-statements-in-list ()
  (prettytex-test-project
    (prettytex-test--write "main.tex"
      (concat "\\documentclass{article}\n\\begin{document}\n"
              "\\begin{lemma}\\label{a}One.\\end{lemma}\n"
              "\\begin{lemma}\\label{b}Two.\\end{lemma}\n"
              "See \\cref{a,b}.\n\\end{document}\n"))
    (prettytex-test--write "main.aux"
      (concat "\\newlabel{a}{{1}{1}}\n\\newlabel{b}{{2}{2}}\n"
              "\\newlabel{a@cref}{{[lemma][1][]1}{[1]}}\n"
              "\\newlabel{b@cref}{{[lemma][2][]2}{[1]}}\n"))
    (with-current-buffer (prettytex-test--open "main.tex")
      (prettytex-latex-appearance-mode 1)
      (should (prettytex-test-markup 'cref))
      (let ((pos (1- (search-forward "cref{a"))))
        (should (string-search "One." (prettytex-test-link-help pos)))
        (should (string-search "Two." (prettytex-test-link-help (+ 2 pos)))))
      (goto-char 1)
      (search-forward "One")
      (replace-match "Changed")
      (goto-char 1)
      (should (prettytex-test-markup 'cref))
      (let ((help (prettytex-test-link-help (1- (search-forward "cref{a")))))
        (should (string-search "Changed." help))
        (should (string-search "↺" help))))))

(ert-deftest prettytex-citation-edit-save-and-rebuild ()
  (prettytex-test-project
    (prettytex-test--write "main.tex"
      (concat "\\documentclass{article}\n\\begin{document}\nIntro.\n"
              "See~\\cite[с.~15]{book}.\nMore.\n\\end{document}\n"))
    (prettytex-test--write "main.aux" "\\bibcite{book}{7}\n")
    (with-current-buffer (prettytex-test--open "main.tex")
      (prettytex-latex-appearance-mode 1)
      (should (equal (prettytex-test-markup 'cite) '("[7, с. 15]")))
      (search-forward "Intro")
      (insert "!")
      (should (equal (prettytex-test-markup 'cite) '("[↺7, с. 15]")))
      (let* ((owner (car (prettytex-test-markers 'cite)))
             (value (car (prettytex-test-markup 'cite))))
        (should (string-search "↺" (overlay-get owner 'help-echo)))
        (should (memq 'prettytex-previous-number-face (get-text-property 1 'face value)))
        (insert " more")
        (should (overlay-buffer owner))
        (search-forward "15")
        (prettytex--structure-move)
        (should-not (get-char-property (overlay-start owner) 'display))
        (delete-char -1)
        (insert "6"))
      (search-forward "More.")
      (insert " \\autocite[см.][гл.~3]{book,new} \\cites[p. 2]{new}[ch. 4]{book}.")
      (goto-char 1)
      (prettytex--structure-move)
      (let ((previous '("[↺7, с. 16]" "[см. ↺7, @new, гл. 3]" "[@new, p. 2; ↺7, ch. 4]"))
            (make-backup-files nil))
        (should (equal (prettytex-test-markup 'cite) previous))
        (save-buffer)
        (prettytex--check-files (current-buffer))
        (should (equal (prettytex-test-markup 'cite) previous))
        (prettytex-test--write "main.aux" "\\bibcite{book}{8}\n\\bibcite{new}{9}\n")
        (prettytex--check-files (current-buffer))
        (should (equal (prettytex-test-markup 'cite)
                       '("[8, с. 16]" "[см. 8, 9, гл. 3]" "[9, p. 2; 8, ch. 4]")))
        (should-not (buffer-modified-p))))))

(ert-deftest prettytex-citation-previous-disabled ()
  (prettytex-test-project
    (prettytex-test--write "main.tex"
      "\\documentclass{article}\n\\begin{document}\nText. \\cite{old}\\end{document}")
    (prettytex-test--write "main.aux" "\\bibcite{old}{1}\n")
    (with-current-buffer (prettytex-test--open "main.tex")
      (let ((prettytex-show-previous-numbers nil))
        (prettytex-latex-appearance-mode 1)
        (should (equal (prettytex-test-markup 'cite) '("[1]")))
        (search-forward "Text.")
        (undo-boundary)
        (insert " \\cite{new}")
        (undo-boundary)
        (should-not (prettytex-test-markup 'cite))
        (undo-only 1)
        (run-hooks 'post-command-hook)
        (should (equal (prettytex-test-markup 'cite) '("[1]")))))))

(ert-deftest prettytex-reference-warnings-are-local ()
  (prettytex-test-project
    (prettytex-test--write "main.tex"
      (concat "\\documentclass{article}\n\\newtheorem{lemma}{Lemma}\n\\begin{document}\n"
              "\\begin{lemma}\\label{ok}A.\\end{lemma}\n"
              "\\begin{lemma}\\label{dup}B.\\end{lemma}\n"
              "\\begin{lemma}\\label{dup}C.\\end{lemma}\n"
              "\\ref{ok} \\ref{dup} \\ref{missing} \\cite{ok} \\cite{dup}.\n\\end{document}\n"))
    (prettytex-test--write "main.aux"
      (concat "\\newlabel{ok}{{9.2}{55}{}{lemma.9.2}{}}\n"
              "\\newlabel{dup}{{9.4}{60}}\n\\newlabel{dup}{{9.9}{68}}\n"
              "\\newlabel{missing}{{42}{81}}\n\\bibcite{ok}{3}\n\\bibcite{dup}{4}\n"))
    (prettytex-test--write "main.log"
      (concat "LaTeX Warning: Label `dup' multiply defined.\n"
              "LaTeX Warning: Reference `missing' on page 2 undefined on input line 8.\n"
              "LaTeX Warning: There were undefined references.\n"
              "LaTeX Warning: There were multiply-defined labels.\nOutput written on main.pdf\n"))
    (with-current-buffer (prettytex-test--open "main.tex")
      (prettytex-latex-appearance-mode 1)
      (let ((prettytex-show-previous-numbers nil))
        (should-not prettytex--reference-previous)
        (should (equal (prettytex-test-markup "lemma")
                       '("Lemma 9.2." "" "Lemma." "" "Lemma." "")))
        (should (equal (prettytex-test-markup 'ref) '("9.2")))
        (should (equal (prettytex-test-markup 'cite) '("[3]" "[4]")))
        (should-not (string-search "↺" (overlay-get (car (prettytex-test-markers 'cite)) 'help-echo)))))))

(ert-deftest prettytex-reference-latexmk-saved-input ()
  (prettytex-test-project
    (let* ((body (concat "\\documentclass{article}\n\\begin{document}\n"
                         "Текст. \\label{x} \\ref{x} \\cite{k}\n\\end{document}\n"))
           (aux "\\newlabel{x}{{4}{1}}\n\\bibcite{k}{9}\n")
           (data (format (concat "# Fdb version 4\n"
                                 "[\"pdflatex\"] 1.2 \"main.tex\" \"out/main.pdf\" \"main\" 3.4 0\n"
                                 "  \"out/main.aux\" 2.5 %d %s \"pdflatex\"\n"
                                 "  \"main.tex\" 1.0 %d %s \"\"\n"
                                 "  (generated)\n  \"out/main.aux\"\n")
                         (string-bytes aux) (md5 aux) (string-bytes body) (md5 body nil nil 'utf-8)))
           (make-backup-files nil))
      (prettytex-test--write "main.tex" body)
      (prettytex-test--write "out/main.aux" aux)
      (prettytex-test--write "out/main.fdb_latexmk" data)
      (set-file-times "out/main.aux" (time-subtract (current-time) 60))
      (with-current-buffer (prettytex-test--open "main.tex")
        (prettytex-latex-appearance-mode 1)
        (should (equal (prettytex-test-markup 'ref) '("4")))
        (should (equal (prettytex-test-markup 'cite) '("[9]")))
        (goto-char 1)
        (search-forward "Текст")
        (delete-char -1)
        (insert "ы")
        (should (equal (prettytex-test-markup 'cite) '("[↺9]")))
        (save-buffer)
        (should (equal (prettytex-test-markup 'ref) '("↺4")))
        ;; Same file size, different bytes.  Restore the original and save
        ;; without rerunning TeX or altering the output files.
        (delete-char -1)
        (insert "т")
        (save-buffer)
        (should (equal (prettytex-test-markup 'cite) '("[9]")))
        (dolist (bad (list (string-replace "main.tex" "other.tex" data)
                           (string-replace (md5 aux) (md5 "unrelated") data)
                           (string-replace "(generated)\n  \"out/main.aux\""
                                           "(generated)\n  \"out/other.aux\"" data)
                           (string-replace "3.4 0" "3.4 1" data)
                           "# Fdb version 4\n"))
          (prettytex-test--write "out/main.fdb_latexmk" bad)
          (prettytex--check-files (current-buffer))
          (should (equal (prettytex-test-markup 'cite) '("[↺9]")))
          (prettytex-test--write "out/main.fdb_latexmk" data)
          (prettytex--check-files (current-buffer))
          (should (equal (prettytex-test-markup 'cite) '("[9]"))))))))

(ert-deftest prettytex-citation-partial-build ()
  (prettytex-test-project
    (prettytex-test--write "main.tex"
      (concat "\\documentclass{article}\n\\begin{document}\n"
              "\\label{x}\\label{y}See \\ref{x}, \\ref{y} and \\cite{a,b}.\n\\end{document}"))
    (prettytex-test--write "main.aux"
      "\\newlabel{x}{{4}{1}}\n\\newlabel{y}{{5}{1}}\n\\bibcite{a}{2}\n\\bibcite{b}{3}\n")
    (prettytex-test--write "main.log" "Output written on main.pdf\n")
    (with-current-buffer (prettytex-test--open "main.tex")
      (prettytex-latex-appearance-mode 1)
      (should (equal (prettytex-test-markup 'cite) '("[2, 3]")))
      (prettytex-test--write "main.aux"
        "\\newlabel{x}{{99}{1}}\n\\newlabel{y}{{6}{1}}\n\\bibcite{a}{7}\n\\bibcite{b}{88}\n")
      (prettytex-test--write "main.log"
        (concat "LaTeX Warning: Label 'x' multiply defined.\n"
                "LaTeX Warning: Citation 'b' on page 2 undefined on input line 3.\n"
                "LaTeX Warning: There were undefined references.\nOutput written on main.pdf\n"))
      (prettytex--check-files (current-buffer))
      (should (equal (prettytex-test-markup 'ref) '("↺4" "6")))
      (let ((prettytex-show-previous-numbers nil))
        (should (equal (prettytex--reference-text 'ref "y") "6"))
        (should-not (prettytex--reference-text 'ref "x")))
      (should (equal (prettytex-test-markup 'cite) '("[↺7, @b]")))
      (prettytex-test--write "main.log" "! Fatal error\n")
      (prettytex--check-files (current-buffer))
      (should (equal (prettytex-test-markup 'ref) '("↺4" "↺5")))
      (should (equal (prettytex-test-markup 'cite) '("[↺2, ↺3]"))))))

(ert-deftest prettytex-citation-natbib ()
  (prettytex-test-project
    (prettytex-test--write "main.tex"
      (concat "\\documentclass{article}\\begin{document}\n"
              "\\citep[see][p. 2]{a} \\citet{a} \\citeauthor*{a} \\citeyearpar{a}\n"
              "\\textcite[3]{a} \\citeauthor{b} \\citeyear{b} \\cite{b}\\end{document}"))
    (prettytex-test--write "main.aux"
      (concat "\\bibcite{a}{{7}{2021a}{{Bell et~al.}}{{Bell and Smith}}}\n"
              "\\bibcite{b}{{3}{2022}{{\\unknown{Bell}}}{{}}}\n"))
    (with-current-buffer (prettytex-test--open "main.tex")
      (prettytex-latex-appearance-mode 1)
      (should (equal (prettytex-test-markup 'cite)
                     '("[see 7, p. 2]" "Bell et al. [7]" "Bell and Smith"
                       "(2021a)" "Bell et al. [7, 3]" "2022" "[3]")))
      (insert "% edit\n")
      (should (equal (prettytex-test-markup 'cite)
                     '("[see ↺7, p. 2]" "Bell et al. [↺7]" "↺Bell and Smith"
                       "(↺2021a)" "Bell et al. [↺7, 3]" "↺2022" "[↺3]"))))))

(ert-deftest prettytex-citation-biblatex ()
  (prettytex-test-project
    (prettytex-test--write "main.tex"
      (concat "\\documentclass{article}\\begin{document}\n"
              "\\autocite[см.][с. 2]{a} \\cite{b} \\ref{x}\\label{x}\\end{document}"))
    (prettytex-test--write "refs.bib" "@book{a,title={Title}}")
    (prettytex-test--write "main.bbl" "\\entry{a}{book}{}")
    (prettytex-test--write "main.bcf"
      "<bcf:datasource type=\"file\" datatype=\"bibtex\" glob=\"false\">refs.bib</bcf:datasource>")
    (let ((aux (concat "\\newlabel{x}{{4}{1}}\n\\abx@aux@refcontext{none/global}\n"
                       "\\abx@aux@cite{0}{b}\n\\abx@aux@number{13}{a}{0}{none/global}{8}\n")))
      (prettytex-test--write "main.aux" aux)
      (with-current-buffer (prettytex-test--open "main.tex")
        (prettytex-latex-appearance-mode 1)
        (should (equal (prettytex-test-markup 'cite) '("[см. 8, с. 2]")))
        (dolist (extra '("\\abx@aux@number{14}{a}{1}{none/global}{1}\n"
                         "\\abx@aux@refcontext{other}\n"))
          (prettytex-test--write "main.aux" (concat aux extra))
          (prettytex--check-files (current-buffer))
          (should-not (prettytex-test-markup 'cite))
          (should (equal (prettytex-test-markup 'ref) '("4"))))
        (prettytex-test--write "main.aux" aux)
        (prettytex--check-files (current-buffer))
        (should (prettytex-test-markup 'cite))
        (prettytex-test--write "main.log"
          "Package biblatex Warning: Please (re)run Biber on the file:\nOutput written on main.pdf\n")
        (prettytex--check-files (current-buffer))
        (should-not (prettytex-test-markup 'cite))
        (should (equal (prettytex-test-markup 'ref) '("4")))
        (prettytex-test--write "main.log" "Output written on main.pdf\n")
        (prettytex--check-files (current-buffer))
        (should (prettytex-test-markup 'cite))
        (set-file-times "refs.bib" (time-add (current-time) 5))
        (prettytex--check-files (current-buffer))
        (should (equal (prettytex-test-markup 'cite) '("[см. ↺8, с. 2]" "[@b]")))
        (should (equal (prettytex-test-markup 'ref) '("4")))))))

(ert-deftest prettytex-structure-bibliography-versions ()
  (prettytex-test-project
    (prettytex-test--write "main.tex"
                           "\\documentclass{article}\n\\begin{document}\nA \\ref{thm:x} \\cite{book}.\n\\end{document}")
    (prettytex-test--write "books.bib" "@book{book,title={A}}")
    (prettytex-test--write "main.bbl" "\\bibitem{book} Book")
    (prettytex-test--write "main.aux"
                           "\\newlabel{thm:x}{{4}{1}}\n\\bibcite{book}{2}\n\\bibdata{books}\n")
    (with-current-buffer (prettytex-test--open "main.tex")
      (require 'reftex)
      (let ((reftex-mode t) (reftex-label-alist '(("theorem" ?h "thm:"))))
        (prettytex-latex-appearance-mode 1)
        (should (equal (prettytex-test-markup 'cite) '("[2]")))
        (should (equal (overlay-get (car (prettytex-test-markers 'ref)) 'help-echo)
                       "thm:x (theorem)"))
        (set-file-times "books.bib" (time-add (current-time) 5))
        (prettytex--check-files (current-buffer))
        (should (equal (prettytex-test-markup 'cite) '("[↺2]")))
        (should (equal (prettytex-test-markup 'ref) '("4")))
        (delete-file "main.bbl")
        (prettytex--check-files (current-buffer))
        (should-not (prettytex-test-markup 'cite))
        (should (equal (prettytex-test-markup 'ref) '("4")))))))

(ert-deftest prettytex-dependency-idle-edit ()
  "Recheck the latest unsaved definition only where it is displayed."
  (save-window-excursion
    (prettytex-test-project
      (prettytex-test--write "main.tex"
        "\\documentclass{article}\\begin{document}\\input{left}\\input{right}\\end{document}")
      (prettytex-test--write "left.tex" "\\newcommand{\\foo}{A}\nText.\n")
      (prettytex-test--write "right.tex" "Value $\\foo$.\n")
      (let ((left (prettytex-test--open "left.tex"))
            (right (prettytex-test--open "right.tex")))
        (delete-other-windows)
        (switch-to-buffer left)
        (should (equal (prettytex-test--strings right) '("A")))
        (goto-char 1)
        (search-forward "{A")
        (delete-char -1)
        (let ((timer (buffer-local-value 'prettytex--watch-timer right)))
          (should (memq timer timer-idle-list))
          (insert "B")
          (should (eq timer (buffer-local-value 'prettytex--watch-timer right)))
          (should (memq prettytex--master-timer timer-idle-list))
          (timer-event-handler timer))
        (with-current-buffer right
          (should-not prettytex--watch-timer)
          (should (prettytex--versions-changed-p prettytex--watched-files)))
        ;; The window hook can run while the other window is selected.
        (let ((window (split-window-right)))
          (set-window-buffer window right)
          (prettytex--schedule-check window)
          (timer-event-handler (buffer-local-value 'prettytex--watch-timer right))
          (should (equal (prettytex-test--strings right) '("B")))
          (delete-char -1)
          (insert "C")
          (timer-event-handler (buffer-local-value 'prettytex--watch-timer right))
          (should (equal (prettytex-test--strings right) '("C")))
          ;; A build notification must not get lost behind an idle check.
          (insert "D")
          (with-current-buffer right
            (should prettytex--watch-edit-only)
            (prettytex--schedule-check)
            (should-not prettytex--watch-edit-only)
            (should-not (memq prettytex--watch-timer timer-idle-list))
            (timer-event-handler prettytex--watch-timer)
            (should-not (prettytex--versions-changed-p prettytex--watched-files))))))))

(ert-deftest prettytex-section-update-keeps-build ()
  (prettytex-test-project
    (prettytex-test--write "main.tex"
      "\\documentclass{article}\\begin{document}\\input{left}\\input{right}\\end{document}")
    (prettytex-test--write "left.tex" "\\section{Start}\nText.\\label{first}\n")
    (prettytex-test--write "right.tex" "See \\ref{first}. $a+b$.\n")
    (prettytex-test--write "main.aux" "\\newlabel{first}{{7}{1}}\n")
    (let ((left (prettytex-test--open "left.tex"))
          (right (prettytex-test--open "right.tex")))
      (with-current-buffer right
        (prettytex-latex-appearance-mode 1)
        (should (equal (prettytex-test-markup 'ref) '("7")))
        (let ((old (cdr (gethash "first" prettytex--master-labels))))
          (cl-letf (((symbol-function 'prettytex--master-resolve)
                     (lambda (&rest _) (ert-fail "Unexpected graph traversal")))
                    ((symbol-function 'prettytex--aux-load)
                     (lambda (&rest _) (ert-fail "Unexpected AUX read"))))
            (dotimes (i 2)
              (with-current-buffer left
                (goto-char 1)
                (insert " ")
                (should-not prettytex--master-timer))
              (prettytex--check-files right)
              (should-not (prettytex--versions-changed-p prettytex--watched-files))
              (should (= (cdr (gethash "first" prettytex--master-labels)) (+ old i 1)))
              (should (equal (prettytex-test-markup 'ref) '("↺7"))))))
        ;; Do not skip a concurrent AUX change or a renamed heading.
        (with-current-buffer left (insert " "))
        (prettytex-test--write "main.aux" "\\newlabel{first}{{8}{2}}\n")
        (prettytex--check-files right)
        (should (equal (prettytex-test-markup 'ref) '("↺8")))
        (with-current-buffer left
          (search-forward "Start") (insert "Here")
          (should prettytex--master-timer))
        (prettytex--check-files right)
        (should (gethash (prettytex--toc-key "section" "StartHere") prettytex--master-labels))
        (with-current-buffer left
          (goto-char (point-max))
          (insert "\\label{first}\n"))
        (prettytex--check-files right)
        (should-not (prettytex-test-markup 'ref))))))

(ert-deftest prettytex-math-in-neighboring-section ()
  (dolist (structure '(nil t))
    (prettytex-test-project
      (prettytex-test--write "main.tex"
        "\\documentclass{article}\n\\begin{document}\n\\input{left}\n\\input{right}\n\\end{document}\n")
      (prettytex-test--write "left.tex" "\\newcommand{\\foo}{Q}\nText $a+b$.\n\\label{first}\n")
      (prettytex-test--write "right.tex" "See \\ref{first}. $\\foo$ and $b$.\n")
      (prettytex-test--write "main.aux" "\\newlabel{first}{{7}{1}}\n")
      (let ((left (prettytex-test--open "left.tex"))
            (right (prettytex-test--open "right.tex"))
            (make-backup-files nil))
        (with-current-buffer right
          (when structure (prettytex-latex-appearance-mode 1))
          (should (equal (prettytex-test--strings right) '("Q" "b")))
          (when structure (should (equal (prettytex-test-markup 'ref) '("7"))))
          (let ((formulas (cl-remove-if-not (lambda (ov) (overlay-get ov 'prettytex-math))
                                             (overlays-in (point-min) (point-max))))
                (env prettytex--environments))
            (should (length= formulas 2))
            (with-current-buffer left (goto-char 1) (search-forward "Text"))
            (dolist (edit '(insert delete math save))
              (with-current-buffer left
                (pcase edit
                  ('insert (insert " here"))
                  ('delete (delete-char -1))
                  ('math (search-forward "$a") (insert "+c"))
                  ('save (save-buffer))))
              (should prettytex--watch-timer)
              (prettytex--check-files right)
              (should-not (prettytex--versions-changed-p prettytex--watched-files))
              (should (cl-every (lambda (ov) (eq (overlay-buffer ov) right)) formulas))
              (should (eq env prettytex--environments))
              (when structure
                (should (equal (prettytex-test-markup 'ref) '("↺7")))
                (should (equal (cdr (gethash "first" prettytex--master-labels))
                               (with-current-buffer left
                                 (save-excursion
                                   (goto-char 1)
                                   (search-forward "\\label")
                                   (match-beginning 0))))))
              (should (equal (prettytex-test--strings right) '("Q" "b"))))
            (when structure
              (with-current-buffer left (goto-char (point-max)) (insert "\\label{first}\n"))
              (prettytex--check-files right)
              (should-not (prettytex-test-markup 'ref))))
          ;; An unsaved definition in the first section still takes effect.
          (with-current-buffer left
            (goto-char 1) (search-forward "{Q}") (replace-match "{R}" t t))
          (prettytex--check-files right)
          (should (equal (prettytex-test--strings right) '("R" "b"))))))))

(ert-deftest prettytex-math-in-neighboring-window ()
  "A formula at rest in an inactive window must not revert to source."
  (save-window-excursion
    (prettytex-test-project
      (prettytex-test--write "main.tex"
        "\\documentclass{article}\n\\begin{document}\n\\input{left}\\input{right}\n\\end{document}")
      (prettytex-test--write "left.tex" "Text $a$.\n")
      (prettytex-test--write "right.tex" "Also $b$.\n")
      (let ((left (prettytex-test--open "left.tex"))
            (right (prettytex-test--open "right.tex"))
            (prettytex-idle-delay 1))
        (delete-other-windows)
        (switch-to-buffer left)
        (with-selected-window (split-window-right)
          (switch-to-buffer right)
          (goto-char 1)
          (jit-lock-fontify-now)
          (search-forward "$b")
          (prettytex--move)
          (prettytex--cancel-idle)
          (prettytex--show-at-rest right))
        (let ((idle (buffer-local-value 'prettytex--idle-overlay right)))
          (should (overlayp idle))
          (insert "More ")
          (prettytex--check-files right)
          (should (eq right (overlay-buffer idle)))
          (should (eq idle (buffer-local-value 'prettytex--idle-overlay right)))
          (should (equal (overlay-get idle 'display) "b")))))))

(ert-deftest prettytex-structure-output-refresh-keeps-math ()
  (prettytex-test-project
    (prettytex-test--write "macros.tex" "\\newcommand{\\field}{A}\n")
    (prettytex-test--write "main.tex"
                           "\\documentclass{article}\n\\input{macros}\n\\begin{document}\nSee \\ref{x} and $\\field$.\n\\end{document}")
    (prettytex-test--write "main.aux" "\\newlabel{x}{{1}{1}}\n")
    (with-current-buffer (prettytex-test--open "main.tex")
      (jit-lock-fontify-now)
      (should (equal (prettytex-test-math) '("A")))
      (cl-letf (((symbol-function 'prettytex--parse)
                 (lambda (&rest _) (ert-fail "Unexpected math parse for unchanged input"))))
        (prettytex-latex-appearance-mode 1)
        (should (equal (prettytex-test-markup 'ref) '("1")))
        (prettytex-test--write "main.aux" "\\newlabel{x}{{12}{1}}\n")
        (prettytex--check-files (current-buffer))
        (should (equal (prettytex-test-markup 'ref) '("12")))
        (prettytex-latex-appearance-mode -1)
        (jit-lock-fontify-now)
        (should-not (prettytex-test-markers))
        (should (equal (prettytex-test-math) '("A")))
        (prettytex-latex-appearance-mode 1))
      ;; Input changes still replace the notation snapshot.
      (prettytex-test--write "macros.tex" "\\renewcommand{\\field}{B}\n")
      (prettytex--check-files (current-buffer))
      (jit-lock-fontify-now)
      (should (equal (prettytex-test-math) '("B"))))))

(defun prettytex-test-equation-tags ()
  "Read numbers attached to existing formula overlays in source order."
  (jit-lock-fontify-now)
  (delq nil
        (mapcar (lambda (ov)
                  (when (overlay-get ov 'prettytex-math)
                    (when-let* ((tag (overlay-get ov 'after-string)))
                      (string-trim (substring-no-properties tag)))))
                (sort (overlays-in 1 (point-max))
                      (lambda (a b) (< (overlay-start a) (overlay-start b)))))))

(ert-deftest prettytex-structure-section-numbers ()
  (with-temp-buffer
    (insert "$\\partial x$")
    (should-not (prettytex--master-directive-p 1 (point-max))))
  (prettytex-test-project
    (prettytex-test--write "main.tex"
      (concat "\\documentclass{article}\n\\begin{document}\n"
              "\\section{Overview}\\label{sec:overview}\n"
              "$a\\iff b$.\n\\ifdraft\\section{Details}\\fi\n"
              "\\subsection[Short]{Long title}\n\\section{Details}\n"
              "\\subsubsection{Last}\n\\label{sec:last}\n"
              "\\section*{Overview}\nSee \\ref{sec:overview}.\n\\end{document}\n"))
    (prettytex-test--write "main.aux"
      (concat "\\newlabel{sec:overview}{{3}{6}{Overview}{section.3}{}}\n"
              "\\@writefile{toc}{\\contentsline {subsection}{\\numberline {3.1}Short}{7}"
              "{subsection.3.1}\\protected@file@percent }\n"
              "\\@writefile{toc}{\\contentsline{section}{\\numberline{4}Details}{8}}\n"
              "\\newlabel{sec:last}{{4.1.1}{8}{}{subsubsection.4.1.1}{}}\n"))
    (with-current-buffer (prettytex-test--open "main.tex")
      (let ((text (buffer-string)) (undo buffer-undo-list))
        (prettytex-latex-appearance-mode 1)
        (should (equal (prettytex-test-markup "section")
                       '("3 Overview" "Details" "4 Details" "Overview")))
        (should (equal (prettytex-test-markup "subsection") '("3.1 Long title")))
        (should (equal (prettytex-test-markup "subsubsection") '("4.1.1 Last")))
        (should (equal (prettytex-test-markup 'label) '(" ‹sec:overview›" "")))
        (should (equal (prettytex-test-markup 'ref) '("3")))
        (search-forward "Long")
        (prettytex--structure-move)
        (should (equal (prettytex-test-markup "subsection") '("\\subsection[Short]{Long title}")))
        (goto-char 1)
        (prettytex--structure-move)
        (should (equal (prettytex-test-markup "subsection") '("3.1 Long title")))
        (prettytex-set-display 'source)
        (should-not (prettytex-test-markers))
        (prettytex-set-display 'pretty)
        (should (equal (prettytex-test-markup "subsection") '("3.1 Long title")))
        (should (eq undo buffer-undo-list))
        (should (equal text (buffer-string)))
        (should-not (buffer-modified-p))
        (search-forward "See ")
        (insert "also ")
        (should (equal (prettytex-test-markup "subsection") '("↺3.1 Long title")))
        (let ((prettytex-show-previous-numbers nil))
          (prettytex--structure-refresh-all)
          (should (equal (prettytex-test-markup "subsection") '("Long title"))))
        (goto-char 1)
        (search-forward "Short")
        (insert "er")
        (should prettytex--master-timer)
        (goto-char 1)
        (prettytex--master-rebuild)
        (should (equal (prettytex-test-markup "subsection") '("Long title")))))))

(ert-deftest prettytex-structure-section-number-build-choice ()
  (prettytex-test-project
    (dolist (name '("a" "b"))
      (prettytex-test--write (concat name ".tex")
        "\\documentclass{book}\n\\begin{document}\n\\input{shared}\n\\end{document}\n"))
    (prettytex-test--write "shared.tex" "Intro.\n\\chapter{Общие  сведения}\n")
    (prettytex-test--write "shared.aux"
      "\\@writefile{toc}{\\contentsline {chapter}{\\numberline {A}Общие сведения}{12}}\n")
    (prettytex-test--write "a.aux" "\\@input{shared.aux}\n")
    (prettytex-test--write "b.aux"
      "\\@writefile{toc}{\\contentsline {chapter}{\\numberline {II}Общие сведения}{9}}\n")
    (with-current-buffer (prettytex-test--open "shared.tex")
      (prettytex-latex-appearance-mode 1)
      (should (equal (prettytex-test-markup "chapter") '("Общие  сведения")))
      (prettytex-select-master "a")
      (should (equal (prettytex-test-markup "chapter") '("A Общие  сведения")))
      (prettytex-select-master "b")
      (should (equal (prettytex-test-markup "chapter") '("II Общие  сведения")))
      (delete-file "b.aux")
      (prettytex--check-files (current-buffer))
      (should (equal (prettytex-test-markup "chapter") '("Общие  сведения"))))))

(ert-deftest prettytex-structure-section-uncertain-numbers ()
  (prettytex-test-project
    (prettytex-test--write "main.tex"
      (concat "\\documentclass{article}\n\\begin{document}\n\\input{other}\n"
              "\\section{Same}\n\\section{Repeated}\n\\section{Conflict}\\label{s}\n"
              "\\section{No number}\\label{old}\n\\section{Wrong}\\label{wrong}\n\\section{Broken}\n"
              "\\subsection{Same}\n\\section*{Star}\\label{star}\n\\end{document}\n"))
    (prettytex-test--write "other.tex" "\\section{Same}\n")
    (prettytex-test--write "main.aux"
      (concat "\\@writefile{toc}{\\contentsline{section}{\\numberline{1}Same}{1}}\n"
              "\\@writefile{toc}{\\contentsline{section}{\\numberline{2}Repeated}{1}}\n"
              "\\@writefile{toc}{\\contentsline{section}{\\numberline{3}Repeated}{2}}\n"
              "\\@writefile{toc}{\\contentsline{section}{\\numberline{4}Conflict}{2}}\n"
              "\\newlabel{s}{{5}{2}{}{section.5}{}}\n"
              "\\@writefile{toc}{\\contentsline{section}{No number}{2}{section*.1}}\n"
              "\\newlabel{old}{{4}{2}{}{section*.1}{}}\n"
              "\\newlabel{wrong}{{6}{2}{}{figure.6}{}}\n"
              "\\newlabel{star}{{7}{2}{}{section.7}{}}\n"
              "\\@writefile{toc}{\\contentsline{section}{\\numberline{8}Broken}{2}{section.8}\n"
              "\\@writefile{toc}{\\contentsline{subsection}{\\numberline{5.2}Same}{4}}\n"))
    (with-current-buffer (prettytex-test--open "main.tex")
      (prettytex-latex-appearance-mode 1)
      (should (equal (prettytex-test-markup "section")
                     '("Same" "Repeated" "Conflict" "No number" "Wrong" "Broken" "Star")))
      (should (equal (prettytex-test-markup "subsection") '("5.2 Same"))))))

(ert-deftest prettytex-structure-numbered-heading ()
  (prettytex-test-project
    (prettytex-test--write "main.tex"
      (concat "\\documentclass{article}\n\\newtheorem{thm}{Теорема}[section]\n"
              "\\newtheorem{lem}[thm]{Лемма}\n\\begin{document}\n"
              "\\begin{thm}[Граница]\n  \\label{thm:x}\nText.\n\nMore.\n\\end{thm}\n"
              "\\begin{lem}% note\n\\label{lem:x}A\\end{lem}\n"
              "See~\\ref{thm:x} and~\\ref{lem:x}.\n\\end{document}\n"))
    (prettytex-test--write "main.aux"
      (concat "\\newlabel{thm:x}{{3.2}{5}{Граница}{thm.3.2}{}}\n"
              "\\newlabel{lem:x}{{3.3}{5}{}{thm.3.3}{}}\n"))
    (with-current-buffer (prettytex-test--open "main.tex")
      (let ((source (buffer-string)) (history buffer-undo-list))
        (prettytex-latex-appearance-mode 1)
        (search-forward "\\label{thm:x}")
        (let ((pos (line-beginning-position)))
          (goto-char 1)
          (prettytex--structure-fontify pos (1+ pos))
          (should (equal (get-char-property (+ 2 pos) 'display) ""))
          (should (equal (prettytex-test-markup "thm") '("Теорема 3.2 (Граница)." "")))
          (should (equal (prettytex-test-markup "lem") '("Лемма 3.3." "")))
          (should (equal (prettytex-test-markup 'ref) '("3.2" "3.3")))
          (should (equal (prettytex-test-markup 'label) '("" "")))
          (goto-char pos)
          (end-of-line)
          (prettytex--structure-move)
          (should-not (get-char-property (+ 2 pos) 'display))
          (search-forward "See~")
          (prettytex--structure-move)
          (should (equal (get-char-property (+ 2 pos) 'display) ""))
          (backward-char)
          (prettytex--structure-move)
          (should (equal (get-char-property (point) 'display) "\u00a0"))
          (forward-char 2)
          (prettytex--structure-move)
          (should-not (get-char-property (- (point) 2) 'display))
          (should (string-search "Граница" (get-char-property (point) 'help-echo)))
          (goto-char 1)
          (prettytex--structure-move)
          (should (eq history buffer-undo-list))
          (should-not (buffer-modified-p))
          (should (equal source (buffer-string)))
          (goto-char (point-max))
          (insert " ")
          (should (equal (prettytex-test-markup 'ref) '("↺3.2" "↺3.3")))
          (should (equal (car (prettytex-test-markup "thm")) "Теорема ↺3.2 (Граница)."))
          (should (string-search "Last successful" (overlay-get (car (prettytex-test-markers 'ref))
                                                               'help-echo)))
          (let ((prettytex-show-previous-numbers nil))
            (prettytex--structure-refresh-all)
            (should-not (prettytex-test-markup 'ref))
            (should (equal (car (prettytex-test-markup "thm")) "Теорема (Граница)."))
            (should (equal (car (prettytex-test-markup 'label)) "‹thm:x›"))))))))

(ert-deftest prettytex-structure-inline-heading-label ()
  (prettytex-test-project
    (prettytex-test--write "main.tex"
      (concat "\\documentclass{article}\n\\newtheorem{proposition}{Предложение}\n"
              "\\begin{document}\nIntro.\n\\begin{proposition}\\label{prop:x}\n"
              "Text.\\end{proposition}\nSee \\ref{prop:x}.\n\\end{document}\n"))
    (prettytex-test--write "main.aux" "\\newlabel{prop:x}{{9}{1}}\n")
    (with-current-buffer (prettytex-test--open "main.tex")
      (prettytex-latex-appearance-mode 1)
      (should (equal (car (prettytex-test-markup "proposition")) "Предложение 9."))
      (let ((label (car (prettytex-test-markup 'label))))
        (should (equal label " ‹prop:x›"))
        (should (eq (get-text-property 1 'face label) 'prettytex-label-face))
        (search-forward "\\label{")
        (prettytex--structure-move)
        (should (equal (prettytex-test-markup 'label) '("\\label{prop:x}")))
        (should (equal (car (prettytex-test-markup "proposition")) "Предложение 9."))
        (search-forward "Text")
        (prettytex--structure-move)
        (should (equal-including-properties label (car (prettytex-test-markup 'label))))
        (should-not (buffer-modified-p))
        (insert " edit")
        (should (equal (car (prettytex-test-markup "proposition")) "Предложение ↺9."))
        (should (equal (prettytex-test-markup 'ref) '("↺9")))
        (should (equal-including-properties label (car (prettytex-test-markup 'label))))))))

(ert-deftest prettytex-structure-previous-edit-cycle ()
  (prettytex-test-project
    (prettytex-test--write "main.tex"
      (concat "\\documentclass{article}\n\\begin{document}\nIntro.\n"
              "\\begin{theorem}\\label{x}Body.\\end{theorem}\n"
              "\\begin{equation}x=1\\label{eq}\\end{equation}\n"
              "See \\ref{x} and \\eqref{eq}.\\end{document}\n"))
    (prettytex-test--write "main.aux" "\\newlabel{x}{{4}{1}}\n\\newlabel{eq}{{2}{1}}\n")
    (save-window-excursion
      (switch-to-buffer (prettytex-test--open "main.tex"))
      (prettytex-latex-appearance-mode 1)
      (let ((source (buffer-string)))
        (should (equal (prettytex-test-markup 'ref) '("4")))
        (search-forward "Intro")
        (undo-boundary)
        (cl-letf (((symbol-function 'prettytex--master-rebuild)
                   (lambda () (ert-fail "Rescan during ordinary typing"))))
          (insert " before")
          (should (equal (prettytex-test-markup 'ref) '("↺4")))
          (let ((ref (car (prettytex-test-markers 'ref))))
            (insert " the result")
            (should (equal (prettytex-test-markup 'ref) '("↺4")))
            (should (eq ref (car (prettytex-test-markers 'ref)))))
          (should (equal (car (prettytex-test-markup "theorem")) "Theorem ↺4."))
          (should (equal (prettytex-test-equation-tags) '("(↺2)")))
          (should (equal (prettytex-test-markup 'eqref) '("(↺2)"))))
        (undo-boundary)
        (search-forward "\\ref{")
        (prettytex-follow-reference)
        (should (looking-at-p (regexp-quote "\\label{x}")))
        (xref-go-back)
        (undo-only 1)
        (should (equal (buffer-string) source))
        (should-not (buffer-modified-p))
        (run-hooks 'post-command-hook)
        (should-not prettytex--master-timer)
        (should (equal (prettytex-test-markup 'ref) '("4")))
        (should (equal (prettytex-test-equation-tags) '("(2)")))
        (goto-char 1)
        (search-forward "Intro.")
        (insert "\n\\begin{theorem}\\label{new}New.\\end{theorem}\nSee \\ref{new}.")
        (goto-char 1)
        (prettytex--master-rebuild)
        (should (equal (prettytex-test-markup 'ref) '("↺4")))
        (should (equal (prettytex-test-markup "theorem") '("Theorem." "" "Theorem ↺4." "")))
        (search-forward "\\label{x}")
        (replace-match "\\label{new}" t t)
        (goto-char 1)
        (should-not (prettytex-test-markup 'ref))
        (prettytex--master-rebuild)
        (should-not (prettytex-test-markup 'ref))
        (delete-region (progn (search-forward "Intro.") (point))
                       (progn (search-forward "See \\ref{new}.") (point)))
        (prettytex--master-rebuild)
        (should-not (prettytex-test-markup 'ref))))))

(ert-deftest prettytex-structure-undo-keeps-display ()
  (prettytex-test-project
    (prettytex-test--write "main.tex"
      (concat "\\documentclass{article}\n\\begin{document}\n\\section{First}\n"
              "Above $a$.\nText $x+1$ and $y$.\n\\label{x}\nSee \\ref{x} and \\cite{k}.\n"
              "\\end{document}\n"))
    (prettytex-test--write "main.aux" "\\newlabel{x}{{4}{1}}\n\\bibcite{k}{9}\n")
    (with-current-buffer (prettytex-test--open "main.tex")
      (prettytex-latex-appearance-mode 1)
      (should (equal (prettytex-test-markup 'cite) '("[9]")))
      (let ((heading (car (prettytex-test-markers "section")))
            (above (cdr (get-char-property-and-overlay (search-forward "$a") 'prettytex-math)))
            (source (buffer-string)))
        (should heading)
        (should above)
        (search-forward "Text")
        (undo-boundary)
        (insert " added")
        (undo-boundary)
        (should (equal (prettytex-test-markup 'ref) '("↺4")))
        (should (equal (prettytex-test-markup 'cite) '("[↺9]")))
        (search-forward "$x")
        (prettytex--move)
        (insert "2")
        (undo-boundary)
        (undo-only 1)
        (run-hooks 'post-command-hook)
        (should-not prettytex--master-timer)
        (should (buffer-modified-p))
        (should (equal (prettytex-test-markup 'ref) '("↺4")))
        ;; Undo also returned point to the end of the preceding edit.
        (should (equal (prettytex-test-math)
                       (list "a" (if (display-graphic-p) "x + 1" "x+1") "y")))
        (let ((last-command 'undo)) (undo-only 1))
        (run-hooks 'post-command-hook)
        (should-not prettytex--master-timer)
        (should-not (buffer-modified-p))
        (should (equal source (buffer-string)))
        (should (equal (prettytex-test-markup 'ref) '("4")))
        (should (equal (prettytex-test-markup 'cite) '("[9]")))
        (should (overlay-buffer above))
        (should (overlay-buffer heading))))))

(ert-deftest prettytex-structure-undo-hidden-numbers ()
  (prettytex-test-project
    (prettytex-test--write "main.tex"
      (concat "\\documentclass{article}\n\\begin{document}\nIntro.\n"
              "\\begin{theorem}\\label{x}Body.\\end{theorem}\n"
              "\\begin{equation}x=1\\label{eq}\\end{equation}\n"
              "See \\ref{x}.\n\\end{document}\n"))
    (prettytex-test--write "main.aux" "\\newlabel{x}{{4}{1}}\n\\newlabel{eq}{{2}{1}}\n")
    (with-current-buffer (prettytex-test--open "main.tex")
      (let ((prettytex-show-previous-numbers nil))
        (prettytex-latex-appearance-mode 1)
        (should (equal (prettytex-test-markup 'ref) '("4")))
        (should (equal (prettytex-test-equation-tags) '("(2)")))
        (search-forward "Intro")
        (undo-boundary)
        (insert " added")
        (undo-boundary)
        (should-not (prettytex-test-markup 'ref))
        (should-not (prettytex-test-equation-tags))
        (undo-only 1)
        (run-hooks 'post-command-hook)
        (should-not prettytex--master-timer)
        (should (equal (prettytex-test-markup 'ref) '("4")))
        (should (equal (car (prettytex-test-markup "theorem")) "Theorem 4."))
        (should (equal (prettytex-test-equation-tags) '("(2)")))))))

(ert-deftest prettytex-structure-save-keeps-display ()
  (prettytex-test-project
    (prettytex-test--write "main.tex"
      (concat "\\documentclass{article}\n\\begin{document}\n\\section{First}\n"
              "Above $a_i$.\nText $x$ and $y$.\n\\end{document}\n"))
    (with-current-buffer (prettytex-test--open "main.tex")
      (prettytex-latex-appearance-mode 1)
      (should (equal (prettytex-test-markup "section") '("First")))
      (let ((heading (car (prettytex-test-markers "section")))
            (above (cdr (get-char-property-and-overlay (search-forward "$a") 'prettytex-math)))
            (make-backup-files nil))
        (should above)
        (search-forward "$x")
        (prettytex--move)
        (insert "1")
        (should-not prettytex--master-timer)
        (save-buffer)
        (should-not prettytex--master-timer)
        (should-not (prettytex--versions-changed-p prettytex--master-files))
        ;; The user can resume typing before the watch timer fires.
        (insert "2")
        ;; A backup or a lock file changes the directory watched for
        ;; a future AUX.  Neither changes the document's appearance.
        (prettytex-test--write "main.tex~" "backup")
        (prettytex--check-files (current-buffer))
        (should (overlay-buffer above))
        (should (overlay-buffer heading))
        (should prettytex--current)
        (end-of-line)
        (prettytex--move)
        (should (equal (prettytex-test-math)
                       (list (if (display-graphic-p) "ai" "a_{i}") "x12" "y")))))))

(ert-deftest prettytex-structure-save-keeps-pending-declaration ()
  (prettytex-test-project
    (prettytex-test--write "main.tex"
      "\\documentclass{article}\n\\newcommand{\\F}{Q}\n\\begin{document}\n$\\F$\n\\end{document}\n")
    (with-current-buffer (prettytex-test--open "main.tex")
      (prettytex-latex-appearance-mode 1)
      (should (equal (prettytex-test--strings (current-buffer)) '("Q")))
      (search-forward "Q")
      (replace-match "R" t t)
      (let ((pending prettytex--master-timer) (make-backup-files nil))
        (should pending)
        (save-buffer)
        (should (eq pending prettytex--master-timer))
        (prettytex--master-rebuild)
        (should (equal (prettytex-test--strings (current-buffer)) '("R")))))))

(ert-deftest prettytex-structure-previous-save-and-failure ()
  (prettytex-test-project
    (prettytex-test--write "main.tex"
      "\\documentclass{article}\n\\begin{document}\n\\label{x}See \\ref{x}.\n$a$.\nText.\n\\end{document}\n")
    (prettytex-test--write "main.aux" "\\newlabel{x}{{3}{1}}\n")
    (prettytex-test--write "main.log" "Output written on main.pdf\n")
    (with-current-buffer (prettytex-test--open "main.tex")
      (prettytex-latex-appearance-mode 1)
      (should (equal (prettytex-test-markup 'ref) '("3")))
      (let ((math (cdr (get-char-property-and-overlay (search-forward "$a") 'prettytex-math)))
            (make-backup-files nil))
        (should math)
        (search-forward "Text")
        (insert " added")
        (save-buffer)
        (should-not prettytex--master-timer)
        (prettytex--check-files (current-buffer))
        (should (overlay-buffer math)))
      (should (equal (prettytex-test-markup 'ref) '("↺3")))
      ;; Undo back to a saved but unbuilt version must keep the stale mark.
      (undo-boundary)
      (insert " again")
      (undo-boundary)
      (undo-only 1)
      (run-hooks 'post-command-hook)
      (should-not (buffer-modified-p))
      (should-not prettytex--master-timer)
      (should (equal (prettytex-test-markup 'ref) '("↺3")))
      (prettytex-test--write "main.aux" "\\newlabel{x}{{66}{1}}\n")
      (prettytex-test--write "main.log" "! Error\nFatal error\n")
      (prettytex--check-files (current-buffer))
      (should (equal (prettytex-test-markup 'ref) '("↺3")))
      (prettytex-test--write "main.aux" "\\newlabel{x}{{4}{1}}\n")
      (prettytex-test--write "main.log" "Output written on main.pdf\n")
      (prettytex--check-files (current-buffer))
      (should (equal (prettytex-test-markup 'ref) '("4")))
      (prettytex-latex-appearance-mode -1)
      (should-not prettytex--last-good-references))))

(ert-deftest prettytex-structure-previous-selection ()
  (prettytex-test-project
    (dolist (name '("a" "b" "bad"))
      (prettytex-test--write (concat name ".tex")
        "\\documentclass{article}\n\\begin{document}\n\\input{part}\n\\end{document}\n"))
    (prettytex-test--write "part.tex" "Text.\n\\label{x}See \\ref{x}.\n")
    (prettytex-test--write "a.aux" "\\newlabel{x}{{1}{1}}\n")
    (prettytex-test--write "b.aux" "\\newlabel{x}{{9}{1}}\n")
    (prettytex-test--write "bad.aux" "\\newlabel{x}{{99}{1}}\n")
    (prettytex-test--write "bad.log" "! Missing\n")
    (with-current-buffer (prettytex-test--open "part.tex")
      (prettytex-latex-appearance-mode 1)
      (prettytex-select-master "a")
      (should (equal (prettytex-test-markup 'ref) '("1")))
      (insert "Edit ")
      (should (equal (prettytex-test-markup 'ref) '("↺1")))
      (prettytex-select-master "bad")
      (should-not (prettytex-test-markup 'ref))
      (prettytex-select-master "b")
      (should (equal (prettytex-test-markup 'ref) '("↺9")))
      (prettytex-select-master nil)
      (should-not (prettytex-test-markup 'ref)))))

(defun prettytex-test-row-tags ()
  "Read numbers from the actual row strings, including pixel-aligned rows."
  (jit-lock-fontify-now)
  (let ((ov (cl-find-if (lambda (item) (overlay-get item 'prettytex-math))
                        (overlays-in 1 (point-max)))))
    (should ov)
    (mapcar (lambda (line)
              (and (string-match (rx "(" (? "↺") (+ digit) ")" eos) line)
                   (match-string-no-properties 0 line)))
            (split-string (concat (overlay-get ov 'before-string) (overlay-get ov 'display)
                                  (overlay-get ov 'after-string)) "\n"))))

(ert-deftest prettytex-structure-reference-fonts ()
  (prettytex-test-project
    (prettytex-test--write "main.tex"
      (concat "\\documentclass{article}\n\\begin{document}\nIntro.\n"
              "\\label{x} See \\ref{x}, \\eqref{x} and \\cite{k}.\n\\end{document}\n"))
    (prettytex-test--write "main.aux" "\\newlabel{x}{{12}{1}}\n\\bibcite{k}{9}\n")
    (save-window-excursion
      (switch-to-buffer (prettytex-test--open "main.tex"))
      (prettytex-select-font-preset 'latex)
      (prettytex-latex-appearance-mode 1)
      (font-lock-ensure)
      (dolist (kind '(ref eqref cite))
        (let ((text (car (prettytex-test-markup kind))))
          (should (eq (get-text-property 0 'face text) 'prettytex-reference-face))))
      ;; A raw number may also be used later in a theorem heading.
      (should-not (text-properties-at 0 (prettytex--reference-text 'ref "x")))
      (let ((label (car (prettytex-test-markup 'label)))
            (number (car (prettytex-test-markup 'ref))))
        (should (equal label "‹x›"))
        (should (eq (get-text-property 0 'face label) 'prettytex-label-face))
        (when (display-graphic-p)
          (dolist (size '(12 16))
            (prettytex-set-font-size size)
            (redisplay t)
            (let ((body (font-at (save-excursion (search-forward "Intro") (1- (point)))))
                  (code (font-at 0 nil (propertize "x" 'face 'font-latex-sedate-face)))
                  (ref (font-at 0 nil number))
                  (key (font-at 1 nil label)))
              (should (equal (font-get body :family) (font-get ref :family)))
              (should (= (font-get body :size) (font-get ref :size)))
              (should (<= (abs (- (font-get key :size) (* 0.8 (font-get body :size)))) 1))
              (should (equal (font-get key :family) (font-get code :family))))))
        (search-forward "\\label{")
        (prettytex--structure-move)
        (should (equal (prettytex-test-markup 'label) '("\\label{x}")))
        (should-not (memq 'prettytex-label-face (flatten-tree (get-char-property (point) 'face))))
        (goto-char 1)
        (prettytex--structure-move)
        (should (equal-including-properties label (car (prettytex-test-markup 'label)))))
      (should-not (buffer-modified-p)))))

(ert-deftest prettytex-structure-numbered-rows-and-list ()
  (prettytex-test-project
    (prettytex-test--write "main.tex"
      (concat "\\documentclass{article}\n\\begin{document}\nIntro.\n"
              "\\begin{align}\nx&=1\\label{x}\\\\\ny&=2\\notag\\\\\n"
              "z&=3\\nonumber\\\\\nw&=4\\label{w}\n\\end{align}\n"
              "See~\\cref{x, w}, \\cref{x,missing} and \\eqref{w}.\n\\end{document}\n"))
    (prettytex-test--write "main.aux"
      (concat "\\newlabel{x}{{5}{1}}\n\\newlabel{x@cref}{{[equation][5][]5}{}}\n"
              "\\newlabel{w}{{6}{1}}\n\\newlabel{w@cref}{{[equation][6][]6}{}}\n"))
    (save-window-excursion
      (switch-to-buffer (prettytex-test--open "main.tex"))
      (prettytex-latex-appearance-mode 1)
      (should (equal (prettytex-test-row-tags) '("(5)" nil nil "(6)")))
      (prettytex--recenter)
      (should (equal (prettytex-test-row-tags) '("(5)" nil nil "(6)")))
      (should (equal (prettytex-test-markup 'cref) '("eqs. (5) and (6)")))
      (let ((text (car (prettytex-test-markup 'cref))))
        (should-not (text-property-not-all 0 (length text) 'face 'prettytex-reference-face text)))
      (search-forward "cref{x, ")
      (prettytex--structure-move)
      (should (equal (prettytex-test-markup 'cref) '("\\cref{x, w}")))
      (prettytex-follow-reference)
      (should (looking-at-p (regexp-quote "\\label{w}")))
      (xref-go-back)
      (goto-char 1)
      (prettytex--structure-move)
      (search-forward "Intro")
      (insert " edit")
      (should (equal (prettytex-test-row-tags) '("(↺5)" nil nil "(↺6)")))
      (should (equal (prettytex-test-markup 'cref) '("eqs. (↺5) and (↺6)")))
      (should (equal (prettytex-test-markup 'eqref) '("(↺6)")))
      (let ((text (car (prettytex-test-markup 'eqref))))
        (should (memq 'prettytex-previous-number-face (get-text-property 1 'face text)))
        (should (eq (get-text-property 2 'face text) 'prettytex-reference-face)))
      (prettytex-latex-appearance-mode -1)
      (should (equal (prettytex-test-row-tags) '(nil nil nil nil))))))

(ert-deftest prettytex-structure-uncertain-numbers ()
  (prettytex-test-project
    (prettytex-test--write "main.tex"
      (concat "\\documentclass{article}\n\\newtheorem*{note}{Note}\n\\begin{document}\n"
              "\\begin{note}\\label{n}X\\end{note}\n\\begin{lemma*}\\label{s}X\\end{lemma*}\n"
              "\\begin{proof}\\label{p}X\\end{proof}\n"
              "\\begin{lemma}Body \\label{late}\\end{lemma}\n"
              "\\begin{theorem}\\label{a}X\\end{theorem}\n"
              "\\begin{theorem}\\label{b}X\\end{theorem}\n"
              "\\label{b}See \\ref{b}.\n\\end{document}\n"))
    (prettytex-test--write "main.aux"
      (concat (mapconcat (lambda (key) (format "\\newlabel{%s}{{4}{1}}" key))
                         '("n" "s" "p" "late" "b") "\n")
              "\n\\newlabel{a}{{3}{1}{}{section.3}{}}\n"))
    (with-current-buffer (prettytex-test--open "main.tex")
      (prettytex-latex-appearance-mode 1)
      (dolist (name '("note" "lemma*" "proof" "lemma" "theorem"))
        (should-not (string-match-p "[0-9]" (car (prettytex-test-markup name)))))
      (should-not (member "" (prettytex-test-markup 'label)))
      (should-not (prettytex-test-markup 'ref)))))

(ert-deftest prettytex-stage51-apostrophe-in-equation-key ()
  (prettytex-test-project
    (prettytex-test--write "main.tex"
      (concat "\\documentclass{article}\n\\begin{document}\n"
              "\\begin{equation}x=1\\label{eq:x'}\\end{equation}\n"
              "See \\eqref{eq:x'}.\n\\end{document}\n"))
    (prettytex-test--write "main.aux" "\\newlabel{eq:x}{{1}{1}}\n\\newlabel{eq:x'}{{2}{1}}\n")
    (with-current-buffer (prettytex-test--open "main.tex")
      (jit-lock-fontify-now)
      (prettytex-latex-appearance-mode 1)
      (should (equal (prettytex-test-equation-tags) '("(2)")))
      (should (equal (prettytex-test-markup 'eqref) '("(2)"))))))

(ert-deftest prettytex-structure-equation-number-lifecycle ()
  (prettytex-test-project
    (prettytex-test--write "main.tex"
      (concat "\\documentclass{article}\n\\begin{document}\n"
              "\\begin{equation}\nx=1\\label{eq:x}\n\\end{equation}\n"
              "\\begin{equation*}\\label{eq:y}y=2\\end{equation*}\n"
              "See~\\eqref{eq:x}.\n\\end{document}\n"))
    (prettytex-test--write "main.aux" "\\newlabel{eq:x}{{3.4}{1}}\n\\newlabel{eq:y}{{3.5}{1}}\n")
    (with-current-buffer (prettytex-test--open "main.tex")
      (let ((source (buffer-string)))
        (jit-lock-fontify-now)
        (prettytex-latex-appearance-mode 1)
        (should (equal (prettytex-test-equation-tags) '("(3.4)")))
        (should (equal (prettytex-test-markup 'eqref) '("(3.4)")))
        (search-forward "x=1")
        (prettytex--move)
        (should-not (prettytex-test-equation-tags))
        (goto-char 1)
        (prettytex--move)
        (should (equal (prettytex-test-equation-tags) '("(3.4)")))
        (cl-letf (((symbol-function 'prettytex--parse)
                   (lambda (&rest _) (ert-fail "Unexpected second parse"))))
          (prettytex-test--write "main.aux" "\\newlabel{eq:x}{{17}{1}}\n")
          (prettytex--check-files (current-buffer))
          (should (equal (prettytex-test-equation-tags) '("(17)")))
          (prettytex-latex-appearance-mode -1)
          (should-not (prettytex-test-equation-tags)))
        (prettytex-latex-appearance-mode 1)
        (should (equal (prettytex-test-equation-tags) '("(17)")))
        (prettytex-set-display 'source)
        (should-not (prettytex-test-equation-tags))
        (prettytex-set-display 'pretty)
        (should (equal (prettytex-test-equation-tags) '("(17)")))
        (should (equal source (buffer-string)))
        (delete-file "main.aux")
        (prettytex--check-files (current-buffer))
        (should-not (prettytex-test-equation-tags))))))

(ert-deftest prettytex-structure-equation-row-edit ()
  (prettytex-test-project
    (prettytex-test--write "main.tex"
      (concat "\\documentclass{article}\n\\begin{document}\nIntro.\n"
              "\\begin{align}\nx&=\\frac12\\label{x}\\\\\n"
              "y&=\\beta\\label{y}\\\\\nz&=\\gamma\\label{z}\n"
              "\\end{align}\n\\end{document}\n"))
    (prettytex-test--write "main.aux"
      "\\newlabel{x}{{1}{1}}\n\\newlabel{y}{{2}{1}}\n\\newlabel{z}{{3}{1}}\n")
    (with-current-buffer (prettytex-test--open "main.tex")
      (prettytex-latex-appearance-mode 1)
      (jit-lock-fontify-now)
      (search-forward "\\beta")
      (prettytex--move)
      (should (prettytex--editing-row-p))
      (let ((left (overlay-get (car prettytex--cell-edit) 'before-string))
            (right (overlay-get (cadr prettytex--cell-edit) 'before-string)))
        (should (string-search "(1)" left))
        (should (string-search "(3)" right))
        (should-not (string-search "(2)" (concat left right))))
      (prettytex-test--write "main.aux"
        "\\newlabel{x}{{11}{1}}\n\\newlabel{y}{{12}{1}}\n\\newlabel{z}{{13}{1}}\n")
      (prettytex--check-files (current-buffer))
      (prettytex--move)
      (should (prettytex--editing-row-p))
      (should (string-search "(11)" (overlay-get (car prettytex--cell-edit) 'before-string)))
      (should (string-search "(13)" (overlay-get (cadr prettytex--cell-edit) 'before-string)))
      (goto-char 1)
      (prettytex--move)
      (should (equal (delq nil (prettytex-test-row-tags)) '("(11)" "(12)" "(13)"))))))

(ert-deftest prettytex-display-equation-axes ()
  (prettytex-test-project
    (prettytex-test--write "main.tex"
      (concat "\\documentclass{article}\n\\begin{document}\nIntro.\n"
              "\\begin{align}\nx&=\\frac12\\label{x}\\\\\n"
              "y&=\\sum_{\\substack{i>0\\\\i<n}}^n i\\label{y}\\\\\n"
              "z&=\\binom{n}{k}\\label{z}\n\\end{align}\n\\end{document}\n"))
    (prettytex-test--write "main.aux"
      "\\newlabel{x}{{1}{1}}\n\\newlabel{y}{{2}{1}}\n\\newlabel{z}{{3}{1}}\n")
    (with-current-buffer (prettytex-test--open "main.tex")
      (prettytex-latex-appearance-mode 1)
      (let* ((tags (prettytex-test-row-tags))
             (ov (cl-find-if (lambda (item) (overlay-get item 'prettytex-math))
                             (overlays-in 1 (point-max))))
             (text (concat (overlay-get ov 'before-string) (overlay-get ov 'display)))
             (measured (text-property-not-all 0 (length text) 'prettytex-display-ratio nil text)))
        (should (equal tags (append (if measured '("(1)") '(nil "(1)" nil))
                                    '(nil "(2)" nil nil nil "(3)" nil))))
        (when measured
          ;; Force a font without a suitable extender, then restore it.
          (cl-letf (((symbol-function 'prettytex-inline--display-ratio) #'ignore))
            (prettytex--recenter)
            (should (equal (prettytex-test-row-tags)
                           '(nil "(1)" nil nil "(2)" nil nil nil "(3)" nil))))
          (prettytex--recenter)
          (should (equal tags (prettytex-test-row-tags))))
        (prettytex-latex-appearance-mode -1)
        (should (equal (prettytex-test-row-tags) (make-list (length tags) nil)))))))

(ert-deftest prettytex-display-number-window ()
  "An enlarged body face must not wrap a tag below the fraction bar."
  (skip-unless (display-graphic-p))
  (prettytex-test-project
    (prettytex-test--write "main.tex"
      (concat "\\documentclass{article}\n\\begin{document}\nIntro.\n"
              "\\begin{equation}x=\\frac{a}{b}\\label{x}\\end{equation}\n"
              "\\end{document}\n"))
    (prettytex-test--write "main.aux" "\\newlabel{x}{{77}{1}}\n")
    (save-window-excursion
      (switch-to-buffer (prettytex-test--open "main.tex"))
      (prettytex-latex-appearance-mode 1)
      (visual-line-mode 1)
      (prettytex-set-font-size 16)
      (jit-lock-fontify-now)
      (redisplay t)
      (let ((width (window-body-width nil t))
            (height (window-body-height nil t)))
        ;; Check actual glyphs on one screen line, not just overlay strings.
        (should
         (cl-loop for y from 1 below height by 6
                  thereis
                  (let (bar equals tag)
                    (cl-loop for x from (/ width 4) below width by 4 do
                             (when-let* ((pos (posn-at-x-y x y)) (hit (posn-string pos))
                                         ((< (cdr hit) (length (car hit)))))
                               (pcase (aref (car hit) (cdr hit))
                                 (?─ (setq bar x))
                                 (?⁄ (when (get-text-property (cdr hit) 'prettytex-display-ratio (car hit))
                                       (setq bar x)))
                                 (?= (setq equals x)) (?7 (setq tag x)))))
                    (and bar equals tag (< equals bar tag)))))))))

(ert-deftest prettytex-structure-equation-window ()
  (skip-unless (display-graphic-p))
  (prettytex-test-project
    (prettytex-test--write "main.tex"
      (concat "\\documentclass{article}\n\\begin{document}\n"
              "\\begin{equation}\\label{eq:x}x=1\\end{equation}\n"
              "See~\\eqref{eq:x}.\n\\end{document}\n"))
    (prettytex-test--write "main.aux" "\\newlabel{eq:x}{{3.4}{1}}\n")
    (save-window-excursion
      (switch-to-buffer (prettytex-test--open "main.tex"))
      (prettytex-latex-appearance-mode 1)
      (prettytex-select-font-preset 'latex)
      (jit-lock-fontify-now)
      (redisplay t)
      (let* ((ov (cl-find-if (lambda (item) (overlay-get item 'prettytex-math))
                             (overlays-in 1 (point-max))))
             (size (window-text-pixel-size nil (overlay-start ov) (1+ (overlay-end ov))))
             (width (window-body-width nil t)))
        (let ((tag (overlay-get ov 'after-string)))
          (should (eq (get-text-property (string-match "3" tag) 'face tag) 'default)))
        (message "Tagged equation width %d in %d px" (car size) width)
        (should (< (* 0.8 width) (car size) (1+ width))))
      (let* ((ref (car (prettytex-test-markers 'eqref)))
             (where (posn-at-point (overlay-start ref))))
        (should where)
        (should (eq (lookup-key (overlay-get ref 'keymap) [mouse-1])
                    #'prettytex-follow-reference))
        (prettytex-follow-reference (list 'mouse-1 where))
        (should (looking-at-p (regexp-quote "\\label{eq:x}")))
        (xref-go-back)
        (goto-char 1))
      (search-forward "\\eqref{")
      (prettytex--structure-move)
      (let ((origin (point)))
        (execute-kbd-macro (kbd "M-."))
        (should (looking-at-p (regexp-quote "\\label{eq:x}")))
        (execute-kbd-macro (kbd "M-,"))
        (should (= (point) origin))))))

(ert-deftest prettytex-structure-follow-selected-build ()
  (prettytex-test-project
    (prettytex-test--write "part.tex" "See~\\ref{thm:x}.\n")
    (dolist (name '("a" "b"))
      (prettytex-test--write (concat name ".tex")
        (concat "\\documentclass{article}\n\\begin{document}\n% \\label{thm:x}\n"
                "\\verb|\\label{thm:x}|\n\\begin{theorem}\\label{thm:x}X\\end{theorem}\n"
                "\\input{part}\n\\end{document}\n"))
      (prettytex-test--write (concat name ".aux")
        (format "\\newlabel{thm:x}{{%s}{1}}\n" (if (equal name "a") "1" "2"))))
    (save-window-excursion
      (let ((part (prettytex-test--open "part.tex")))
        (switch-to-buffer part)
        (prettytex-latex-appearance-mode 1)
        (should-error (prettytex-follow-reference) :type 'user-error)
        (dolist (name '("a" "b"))
          (goto-char 1)
          (prettytex-select-master name)
          (should (equal (prettytex-test-markup 'ref) (if (equal name "a") '("1") '("2"))))
          (search-forward "\\ref{")
          (prettytex--structure-move)
          (let ((pos (point)))
            (should (eq (key-binding (kbd "M-.")) #'prettytex-follow-reference))
            (call-interactively #'prettytex-follow-reference)
            (cl-pushnew (current-buffer) prettytex-test--buffers)
            (should (equal buffer-file-name (expand-file-name (concat name ".tex") prettytex-test--root)))
            (should (looking-at-p (regexp-quote "\\label{thm:x}X")))
            (xref-go-back)
            (should (eq part (current-buffer)))
            (should (= (point) pos))))))))

(defconst prettytex-test-extra-environments
  '(("statement" "Утверждение" "Statement" prettytex-statement-face)
    ("assertion" "Утверждение" "Assertion" prettytex-assertion-face)
    ("task" "Задача" "Task" prettytex-task-face)
    ("exercise" "Упражнение" "Exercise" prettytex-exercise-face)))

(ert-deftest prettytex-structure-extra-org-roles ()
  (require 'prettytex-org-appearance)
  (dolist (language '(ru en))
    (with-temp-buffer
      (org-mode)
      (insert (format "#+language: %s\n\n" language))
      (dolist (entry prettytex-test-extra-environments)
        (dolist (suffix '("" "*"))
          (let ((name (concat (car entry) suffix)))
            (insert (format "#+begin_%s\nText.\n#+end_%s\n\n" name name)))))
      (insert "#+begin_src text\n#+begin_task\nIgnored.\n#+end_task\n#+end_src\n")
      (goto-char 1)
      (prettytex-org-appearance-mode 1)
      (jit-lock-fontify-now)
      (dolist (entry prettytex-test-extra-environments)
        (dotimes (_ 2)
          (search-forward (concat "#+begin_" (car entry)))
          (let ((label (get-char-property (line-beginning-position) 'display)))
            (should (equal label (concat (nth (if (eq language 'ru) 1 2) entry) ".")))
            (should (eq (get-text-property 0 'face label) (nth 3 entry))))
          (search-forward "#+end_")
          (should (equal (get-char-property (line-beginning-position) 'display) ""))))
      (search-forward "#+begin_task")
      (should-not (get-char-property (point) 'display))
      (prettytex-org-appearance-mode -1))))

(ert-deftest prettytex-structure-org-note-and-export ()
  (require 'prettytex-org-appearance)
  (require 'ox-latex)
  (with-temp-buffer
    (org-mode)
    (insert "#+language: ru\n\n#+attr_latex: :options [Вес слова]\n"
            "#+name: ex:weight\n#+begin_exercise\nText.\n#+end_exercise\n\n"
            "#+attr_latex: :options [a][b]\n#+begin_task\nText.\n#+end_task\n")
    (goto-char 1)
    (buffer-enable-undo)
    (set-buffer-modified-p nil)
    (let* ((org-export-use-babel nil) (org-latex-prefer-user-labels t)
           (source (buffer-string)) (export (org-export-as 'latex nil nil t))
           (history buffer-undo-list))
      (should (string-search "\\begin{exercise}[Вес слова]" export))
      (prettytex-org-appearance-mode 1)
      (jit-lock-fontify-now)
      (search-forward "#+begin_exercise")
      (let ((pos (line-beginning-position)))
        (should (equal (get-char-property pos 'display) "Упражнение (Вес слова)."))
        (prettytex-org--appearance-move)
        (should-not (get-char-property pos 'display))
        (forward-line)
        (prettytex-org--appearance-move)
        (should (equal (get-char-property pos 'display) "Упражнение (Вес слова).")))
      (search-forward "#+begin_task")
      (should (equal (get-char-property (line-beginning-position) 'display) "Задача."))
      (should (eq history buffer-undo-list))
      (search-backward "слова")
      (insert "кодового ")
      (undo-boundary)
      (jit-lock-fontify-now)
      (search-forward "#+begin_exercise")
      (should (equal (get-char-property (line-beginning-position) 'display)
                     "Упражнение (Вес кодового слова)."))
      (undo-only 1)
      (should (equal export (org-export-as 'latex nil nil t)))
      (prettytex-org-appearance-mode -1)
      (should (equal source (buffer-string)))
      (should-not (buffer-modified-p)))))

(ert-deftest prettytex-structure-extra-latex-roles ()
  (dolist (language '(en ru))
    (let ((prettytex-block-language language))
      (prettytex-test-latex
          (concat "Start.\n"
                  (mapconcat (lambda (entry)
                               (let ((name (car entry)))
                                 (format "\\begin{%s}[Note]X\\end{%s}\n\\begin{%s*}Y\\end{%s*}"
                                         name name name name)))
                             prettytex-test-extra-environments "\n")
                  "\n% \\begin{task}X\\end{task}\n\\verb|\\begin{exercise}Y\\end{exercise}|\n")
        (prettytex-latex-appearance-mode 1)
        (dolist (entry prettytex-test-extra-environments)
          (let ((name (car entry)) (title (nth (if (eq language 'ru) 1 2) entry)))
            (should (equal (prettytex-test-markup name) (list (concat title " (Note).") "")))
            (should (equal (prettytex-test-markup (concat name "*")) (list (concat title ".") "")))
            (should (eq (get-char-property (overlay-start (car (prettytex-test-markers name))) 'face)
                        (nth 3 entry)))))
        (prettytex-disable)))))

(ert-deftest prettytex-structure-extra-declared-roles ()
  (prettytex-test-project
    (prettytex-test--write "main.tex"
      (concat "\\documentclass{article}\n\\newtheorem{statement}{\\translate{Statement}}\n"
              "\\newtheorem{assertion}[statement]{Fact}\n"
              "\\declaretheorem[numbered=no,name={\\translate{Task}}]{task}\n"
              "\\newtheorem*{exercise}{Exercise}\n\\begin{document}\n"
              "\\begin{statement}\\label{s}Text.\\end{statement}\n"
              "\\begin{assertion}[Check] \\label{a}Text.\\end{assertion}\n"
              "\\begin{task}\\label{t}Text.\\end{task}\n"
              "\\begin{exercise}\\label{e}Text.\\end{exercise}\n\\end{document}\n"))
    (prettytex-test--write "main.aux"
      (concat "\\newlabel{s}{{1}{1}{}{statement.1}{}}\n"
              "\\newlabel{a}{{2}{1}{}{statement.2}{}}\n"
              "\\newlabel{t}{{2}{1}{}{statement.2}{}}\n"
              "\\newlabel{e}{{2}{1}{}{statement.2}{}}\n"))
    (let ((prettytex-block-language 'ru) (prettytex-environment-rules nil))
      (with-current-buffer (prettytex-test--open "main.tex")
        (prettytex-latex-appearance-mode 1)
        (should (equal (prettytex-test-markup "statement") '("Утверждение 1." "")))
        (should (equal (prettytex-test-markup "assertion") '("Fact 2 (Check)." "")))
        (should (equal (prettytex-test-markup "task") '("Задача." "")))
        (should (equal (prettytex-test-markup "exercise") '("Exercise." "")))
        (prettytex-register-environment "task" :title "Задание")
        (prettytex-register-environment "assertion" :title "Факт")
        (should (equal (prettytex-test-markup "assertion") '("Факт 2 (Check)." "")))
        (should (equal (prettytex-test-markup "task") '("Задание." "")))
        (should (equal (prettytex-test-markup 'label) '(" ‹s›" "‹a›" "‹t›" "‹e›")))))))

(defconst prettytex-test-graphic-file
  (expand-file-name "../examples/figures/weight.png" (file-name-directory load-file-name)))

(ert-deftest prettytex-structure-graphic-tikz-scope ()
  (prettytex-test-project
    (prettytex-test--write "main.tex"
      (concat "\\documentclass{article}\n\\begin{document}\nIntro.\n"
              "% \\input{comment.tikz}\n\\begin{verbatim}\n\\input{code.tikz}\n\\end{verbatim}\n"
              "\\scriptsize\n  \\input{figures/chart.tikz}\n\\caption{Words}\n"
              "\\begin{tikzpicture}\n\\begin{axis}\n\\node {$x$};\n"
              "\\end{axis}\n\\end{tikzpicture}\n"
              "\\input{../other.tikz}\n\\input{partial.tikz} text\n"
              "\\begin{tikzpicture}\n\\end{document}\n"))
    (with-current-buffer (prettytex-test--open "main.tex")
      (prettytex-latex-appearance-mode 1)
      (let ((source (buffer-string)) pictures)
        (goto-char 1)
        (while (re-search-forward prettytex-latex--delimiter nil t)
          (when-let* ((frag (save-match-data (prettytex-latex--fragment (match-beginning 0))))
                      ((eq (prettytex-fragment-kind frag) 'tikz)))
            (push (prettytex-fragment-source frag) pictures)))
        (should (length= pictures 2))
        (should (equal (cadr pictures) "\\scriptsize\n  \\input{figures/chart.tikz}"))
        (should (string-suffix-p "\\end{tikzpicture}" (car pictures)))
        (goto-char 1)
        (jit-lock-fontify-now)
        (should-not (prettytex-test--previews))
        (should-not (prettytex-test-math))
        (should (equal (prettytex-test-markup "caption") '("Caption. Words")))
        (should (equal source (buffer-string)))
        (search-forward "node")
        (insert " ")
        (should-not prettytex-latex--structure-changed)
        (should-not prettytex--master-timer)))))

(ert-deftest prettytex-structure-graphic-tikz-dependencies ()
  (prettytex-test-project
    (prettytex-test--write "header.tex" "\\usepackage{tikz}\n")
    (prettytex-test--write "a.tikz" "\\begin{tikzpicture}\\end{tikzpicture}")
    (prettytex-test--write "b.tikz" "\\input{nested.tex}")
    (prettytex-test--write "nested.tex" "\\begin{tikzpicture}\\end{tikzpicture}")
    (prettytex-test--write "main.tex"
      (concat "\\documentclass{article}\n\\input{header}\n\\begin{document}\n"
              "\\input{a.tikz}\n\\input{b.tikz}\n\\end{document}\n"))
    (with-current-buffer (prettytex-test--open "main.tex")
      (prettytex-latex-appearance-mode 1)
      (let ((prettytex-auto-preview t) keys)
        (cl-letf (((symbol-function 'display-graphic-p) #'always)
                  ((symbol-function 'image-type-available-p) #'always)
                  ((symbol-function 'prettytex--preview-schedule) #'ignore)
                  ((symbol-function 'prettytex--preview-launch)
                   (lambda (ov key _data _file)
                     (push key keys)
                     (setq prettytex--preview-running nil)
                     (overlay-put ov 'prettytex-preview 'ready))))
          (prettytex-set-display 'hybrid)
          (prettytex-test--dispatch)
          (should-not keys)
          (prettytex-trust-build)
          (prettytex-test--dispatch)
          (should (length= keys 2))
          (let ((first (cdr (get-char-property-and-overlay
                             (save-excursion (search-forward "a.tikz")) 'prettytex-preview))))
            (should first)
            (prettytex-test--write "nested.tex" "\\begin{tikzpicture}New\\end{tikzpicture}")
            (prettytex--master-update-outputs t)
            (should (overlay-buffer first))
            (prettytex-test--dispatch)
            (should (length= keys 3))
            (prettytex-test--write "header.tex" "\\usepackage{tikz}\n% Changed")
            (prettytex--master-update-outputs t)
            (prettytex-test--dispatch)
            (should (length= (delete-dups (copy-sequence keys)) 5))
            (prettytex-toggle-graphics)
            (should-not (prettytex-test--previews))
            (prettytex-test--dispatch)
            (should (length= keys 5))))))))

(ert-deftest prettytex-structure-graphic-sizing ()
  (let ((size '(800 . 400)))
    (dolist (entry '(("width=.5\\textwidth" 0.25)
                     ("width = \\linewidth" 0.5)
                     ("width=1.5\\columnwidth" 0.5)
                     ("width=2.54cm" 0.12)
                     ("height=72bp" 0.24)
                     ("scale=0.25" 0.25)
                     ("width=\\linewidth, height=1in, keepaspectratio" 0.24)
                     ("" 0.5)))
      (let ((rule (prettytex--graphic-options (car entry))))
        (should rule)
        (should (< (abs (- (prettytex--graphic-scale rule size 400 300) (cadr entry))) 0.001))))
    (dolist (bad '("width=\\macro" "scale=-1" "scale=0" "angle=10" "clip"
                   "width=2cm,height=3cm" "draft" "trim=1 2 3 4"))
      (should-not (prettytex--graphic-options bad)))))

(ert-deftest prettytex-structure-graphic-paths ()
  (prettytex-test-project
    (prettytex-test--write "a.tex"
      "\\documentclass{article}\n\\input{config}\n\\begin{document}\n\\input{sub/p}\n\\end{document}")
    (prettytex-test--write "config.tex"
      "\\graphicspath{{./images/}{pics/}}\n\\DeclareGraphicsExtensions{.jpg,.png}\n")
    (prettytex-test--write "b.tex"
      "\\documentclass{article}\n\\graphicspath{{other/}}\n\\begin{document}\n\\input{sub/p}\n\\end{document}")
    (prettytex-test--write "sub/p.tex"
      (concat "First. % \\graphicspath{{ignored/}}\n\\begingroup\\graphicspath{{local/}}\n"
              "Second.\\endgroup\nThird.\n\\graphicspath{{\\unknown/}}\nLast."))
    (with-current-buffer (prettytex-test--open "sub/p.tex")
      (should-not (prettytex--graphic-candidates "plot" 1))
      (prettytex-select-master "../a")
      (let ((default-directory (file-name-as-directory prettytex-test--root)))
        (should (equal (mapcar #'file-relative-name (prettytex--graphic-candidates "plot" 1))
                       '("plot.jpg" "images/plot.jpg" "pics/plot.jpg"
                         "plot.png" "images/plot.png" "pics/plot.png")))
        (search-forward "Second")
        (should (equal (mapcar #'file-relative-name (prettytex--graphic-candidates "plot.png" (point)))
                       '("plot.png" "local/plot.png")))
        (search-forward "Third")
        (should (length= (prettytex--graphic-candidates "plot.png" (point)) 3))
        (search-forward "Last")
        (should-not (prettytex--graphic-candidates "plot.png" (point)))
        (dolist (bad '("/tmp/x.png" "../x.png" "https://x.png" "/ssh:host:x.png" "\\macro.png"))
          (should-not (prettytex--graphic-candidates bad 1))))
      (prettytex-select-master "../b")
      (should (string-suffix-p "/other/plot.png"
                               (cadr (prettytex--graphic-candidates "plot.png" 1)))))))

(ert-deftest prettytex-structure-graphic-caption ()
  (prettytex-test-project
    (prettytex-test--write "main.tex"
      (concat "\\documentclass{article}\n\\begin{document}\nIntro.\n\\begin{figure*}\n"
              "\\includegraphics{missing.png}\n\\caption[Short]{Weights}\n\\label{fig:w}\n"
              "\\end{figure*}\nSee \\ref{fig:w}.\n\\caption{Outside}\n"
              "\\begin{figure}\\caption*{Unnumbered}\\label{fig:no}\\end{figure}\n\\end{document}"))
    (prettytex-test--write "main.aux"
      "\\newlabel{fig:w}{{4}{1}{}{figure.4}{}}\n\\newlabel{fig:no}{{4}{1}{}{figure.4}{}}\n")
    (with-current-buffer (prettytex-test--open "main.tex")
      (let ((prettytex-block-language 'ru))
        (prettytex-latex-appearance-mode 1)
        (should (equal (prettytex-test-markup "caption")
                       '("Рисунок 4. Weights" "Caption. Outside" "Caption. Unnumbered")))
        (should (equal (prettytex-test-markup 'label) '("" "‹fig:no›")))
        (search-forward "Intro")
        (insert " today")
        (should (equal (car (prettytex-test-markup "caption")) "Рисунок ↺4. Weights"))
        (should (equal (prettytex-test-markup 'ref) '("↺4")))
        (search-forward "label{fig:w")
        (prettytex--structure-move)
        (should-not (get-char-property (point) 'display))))))

(ert-deftest prettytex-structure-graphic-lifecycle ()
  (prettytex-test-project
    (prettytex-test--write "main.tex"
      (concat "\\documentclass{article}\n\\graphicspath{{figures/}}\n\\begin{document}\n"
              "Intro.\n  \\includegraphics[width=.6\\linewidth]{plot}\n"
              "% \\includegraphics{plot}\n\\verb|\\includegraphics{plot}|\n"
              "\\begin{verbatim}\n\\includegraphics{plot}\n\\end{verbatim}\n"
              "\\includegraphics[angle=90]{plot}\n\\end{document}\n"))
    (make-directory "figures")
    (let ((file (expand-file-name "figures/plot.png")))
      (copy-file prettytex-test-graphic-file file)
      (save-window-excursion
        (switch-to-buffer (prettytex-test--open "main.tex"))
        (let ((source (buffer-string)) (history buffer-undo-list))
          (prettytex-latex-appearance-mode 1)
          (jit-lock-fontify-now)
          (if (not (display-graphic-p))
              (should-not prettytex--graphics)
            (should (length= prettytex--graphics 1))
            (let* ((owner (car prettytex--graphics))
                   (pos (overlay-start owner))
                   (image (get-char-property pos 'display)))
              (should (eq (car-safe image) 'image))
              (should (equal (plist-get (cdr image) :file) file))
              (goto-char (overlay-end owner))
              (prettytex--structure-move)
              (should-not (get-char-property pos 'display))
              (let ((width (prettytex--preview-width)))
                (cl-letf (((symbol-function 'prettytex--preview-width) (lambda () (/ width 2))))
                  (prettytex--graphics-resize (selected-window))))
              (should-not (get-char-property pos 'display))
              (goto-char 1)
              (prettytex--structure-move)
              (should (< (car (image-size (get-char-property pos 'display) t))
                         (car (image-size image t))))
              ;; Some platforms deliver two actions under the same descriptor.
              (prettytex--graphic-notify (current-buffer) (list 1 'attribute-changed file))
              (let ((timer prettytex--graphic-timer))
                (should (timerp timer))
                (prettytex--graphic-notify (current-buffer) (list 1 'changed file))
                (should (eq timer prettytex--graphic-timer))
                (should (equal prettytex--graphic-changes (list file)))
                (should (overlay-buffer owner))
                (cancel-timer timer))
              (delete-file file)
              (prettytex--graphics-flush (current-buffer))
              (jit-lock-fontify-now)
              (should-not (get-char-property pos 'display))
              (copy-file prettytex-test-graphic-file file)
              (prettytex--graphics-changed (list file))
              (jit-lock-fontify-now)
              (should (get-char-property pos 'display))
              (prettytex-toggle-graphics)
              (should-not (get-char-property pos 'display))
              (should-not prettytex--graphic-watches)
              (prettytex-toggle-graphics)
              (jit-lock-fontify-now)
              (should (get-char-property pos 'display))
              (prettytex-set-display 'source)
              (should-not (get-char-property pos 'display))))
          (prettytex-disable)
          (should (equal source (buffer-string)))
          (should (eq history buffer-undo-list))
          (should-not (buffer-modified-p))
          (should-not prettytex--graphic-watches)
          (should-not prettytex--graphic-timer)
          (should-not prettytex--graphics))))))

(defconst prettytex-test-table
  (concat "\\begin{tabular}{@{}lcr@{}}\n\\toprule\n"
          "  \\textbf{Word} & Bits & Weight \\\\\n\\midrule\n"
          "  Original $x$ & 1000 & 1 \\\\\n"
          "  Complement \\(\\overline{x}\\) & 0111 & 3 \\\\\n\\bottomrule\n"
          "\\end{tabular}"))

(defun prettytex-test-table-overlay ()
  (jit-lock-fontify-now)
  (cl-find-if (lambda (ov)
                (and (overlay-get ov 'prettytex-math)
                     (save-excursion
                       (goto-char (overlay-start ov))
                       (looking-at-p (rx (* blank) "\\begin{" (or "tabular" "tabularx" "longtable") "}")))))
              (overlays-in 1 (point-max))))

(defun prettytex-test-table-edit ()
  "Exercise the same editing cycle in both adapters."
  (let ((text (buffer-string)) (history buffer-undo-list)
        (ov (prettytex-test-table-overlay)))
    (should ov)
    (should (equal history buffer-undo-list))
    (goto-char (overlay-start ov))
    (prettytex--move)
    (should-not (overlay-buffer ov))
    (let ((answers '(3 2)))
      (cl-letf (((symbol-function 'read-number) (lambda (&rest _) (pop answers))))
        (prettytex-edit-table-cell)))
    (should (looking-at-p "0111"))
    (undo-boundary)
    (insert "0")
    (undo-boundary)
    (goto-char 1)
    (prettytex--move)
    (setq ov (prettytex-test-table-overlay))
    (should ov)
    (should (string-search "00111" (concat (overlay-get ov 'before-string)
                                           (overlay-get ov 'display))))
    (undo-only 1)
    (goto-char 1)
    (prettytex--move)
    (should (equal text (buffer-string)))
    (should (prettytex-test-table-overlay))
    (should-not (buffer-modified-p))
    (prettytex-set-display 'source)
    (should-not (prettytex-test-table-overlay))
    (should (equal text (buffer-string)))))

(ert-deftest prettytex-structure-tabular-org ()
  (require 'ox-latex)
  (with-temp-buffer
    (org-mode)
    (insert "Intro.\n\n" prettytex-test-table "\n\n| Native | 3 |\n")
    (buffer-enable-undo)
    (set-buffer-modified-p nil)
    (goto-char 1)
    (let* ((prettytex-time-budget nil) (org-export-use-babel nil)
           (before (org-export-as 'latex nil nil t)))
      (prettytex-set-display 'pretty)
      (should-not (prettytex-test-table-overlay))
      (setq-local prettytex-org-math-only nil)
      (prettytex-set-display 'pretty)
      (prettytex-test-table-edit)
      (should (equal before (org-export-as 'latex nil nil t)))
      (prettytex-disable))))

(ert-deftest prettytex-structure-tabular-latex ()
  (prettytex-test-project
    (prettytex-test--write "main.tex"
      (concat "\\documentclass{article}\n\\begin{document}\n\\begin{table}\n"
              "\\caption{Words}\\label{tab:w}\n" prettytex-test-table
              "\n\\end{table}\nSee \\ref{tab:w}.\n\\end{document}"))
    (prettytex-test--write "main.aux" "\\newlabel{tab:w}{{2}{1}{}{table.2}{}}\n")
    (with-current-buffer (prettytex-test--open "main.tex")
      (let ((prettytex-block-language 'ru))
        (prettytex-latex-appearance-mode 1)
        (should (equal (prettytex-test-markup "caption") '("Таблица 2. Words")))
        (should (equal (prettytex-test-markup 'ref) '("2")))
        (should-not (prettytex-test-markers "textbf"))
        (prettytex-test-table-edit)))))

(ert-deftest prettytex-structure-tabular-window ()
  "Compare actual glyph positions and follow a click in a before-string."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (prettytex-test-latex (concat "Start.\n" prettytex-test-table "\nEnd.\n")
      (switch-to-buffer (current-buffer))
      (prettytex-select-font-preset 'latex)
      (let* ((ov (prettytex-test-table-overlay))
             (beg (overlay-start ov))
             (size (window-text-pixel-size nil beg (1+ (overlay-end ov))))
             (hits (make-hash-table :test #'equal)))
        (redisplay t)
        (cl-loop for y from 3 below (+ (cdr size) (* 2 (frame-char-height))) by 7 do
                 (cl-loop for x from 1 below (window-body-width nil t) by 3 do
                          (when-let* ((pos (posn-at-x-y x y))
                                      (hit (posn-string pos))
                                      ((< (cdr hit) (length (car hit))))
                                      (offset (get-text-property (cdr hit) 'prettytex-cell (car hit))))
                            (unless (gethash offset hits) (puthash offset pos hits)))))
        (let ((first (gethash (string-search "1000" prettytex-test-table) hits))
              (second (gethash (string-search "0111" prettytex-test-table) hits)))
          (should (and first second))
          (should (<= (abs (- (car (posn-x-y first)) (car (posn-x-y second)))) 3))
          (prettytex-edit-table-cell (list 'mouse-1 second))
          (should (looking-at-p "0111"))
          (should-not (overlay-buffer ov))))
      (prettytex-disable))))

(ert-deftest prettytex-structure-tabular-fallback ()
  (prettytex-test-latex
      (concat "Start.\n\\begin{tabular}{lp{\\customwidth}}\nWord & $x$ \\\\\n\\end{tabular}\n"
              "\\begin{tabular}{cc}\n\\multirow{2}{*}{A}&$y$\\\\\nB&$z$\\end{tabular}\n"
              "\\begin{verbatim}\n" prettytex-test-table "\n\\end{verbatim}\n"
              "Inline \\begin{tabular}{cc}A & $b$\\end{tabular}.\n")
    (should-not (prettytex-test-table-overlay))
    (should (equal (prettytex-test-math) '("x" "y" "z" "b")))))

(defconst prettytex-test-algorithm
  (concat "\\begin{algorithm}[H]\n\\caption{Count ones}\\label{alg:count}\n"
          "\\KwData{A word $x$}\n\\KwResult{Its weight}\n"
          "$s\\gets 0$\\nllabel{init}\\;\n"
          "\\For{$i\\gets 1$ \\KwTo $n$}{\n"
          "  \\If{$x_i=1$}{\n    $s\\gets s+1$\\nllabel{add}\\;\n  }\n}\n"
          "\\Return $s$\\nllabel{result}\\;\n\\end{algorithm}"))

(defconst prettytex-test-stack
  (concat "\\begin{pchstack}[center]\n"
          "\\procedure{$\\mathrm{First}(x)$}{\ny\\gets x+1 \\\\\n\\pcreturn y\n}\n"
          "\\pchspace\n\\procedure{$\\mathrm{Second}(x)$}{\n\\pcreturn x\n}\n"
          "\\end{pchstack}"))

(defun prettytex-test-pseudocode (name)
  (jit-lock-fontify-now)
  (let ((ov (cl-find-if (lambda (item)
                          (and (overlay-get item 'prettytex-math)
                               (save-excursion
                                 (goto-char (overlay-start item))
                                 (looking-at-p (concat (regexp-quote "\\begin{") name "}")))))
                        (overlays-in (point-min) (point-max)))))
    (when ov
      (substring-no-properties
       (concat (overlay-get ov 'before-string) (overlay-get ov 'display))))))

(ert-deftest prettytex-stage51-org-variants-and-then ()
  (with-temp-buffer
    (org-mode)
    (insert "Intro.\n\n\\[\\only<1>{\\alpha}\\only<2>{\\beta}\\]\n\n"
            "\\begin{pchstack}\n\\procedure{A}{\\pcif x=1 \\pcthen \\text{stop} \\\\\n"
            "\\pcif x=2 \\pcthen \\pcreturn 0}\n\\end{pchstack}\n")
    (goto-char 1)
    (setq-local prettytex-org-math-only nil)
    (let* ((prettytex-time-budget nil) (org-export-use-babel nil)
           (source (buffer-string)) (before (org-export-as 'latex nil nil t))
           (prettytex-block-language 'en))
      (prettytex-set-display 'pretty)
      (let ((shown (prettytex-test-pseudocode "pchstack")))
        (should (string-search "then stop" shown))
        (should (string-search "then return 0" shown)))
      (should (member "only<1>⟦α⟧only<2>⟦β⟧" (prettytex-test-math)))
      (should (equal source (buffer-string)))
      (should (equal before (org-export-as 'latex nil nil t))))))

(ert-deftest prettytex-structure-algorithm-org ()
  (require 'ox-latex)
  (with-temp-buffer
    (org-mode)
    (insert "Intro.\n\n" prettytex-test-algorithm "\n\n" prettytex-test-stack "\n\nEnd.\n")
    (goto-char 1)
    (buffer-enable-undo)
    (set-buffer-modified-p nil)
    (let* ((prettytex-time-budget nil) (org-export-use-babel nil)
           (source (buffer-string)) (before (org-export-as 'latex nil nil t))
           (prettytex-block-language 'ru))
      (prettytex-set-display 'pretty)
      (should-not (prettytex-test-pseudocode "algorithm"))
      (should-not (prettytex-test-pseudocode "pchstack"))
      (setq-local prettytex-org-math-only nil)
      (prettytex-set-display 'pretty)
      (let ((shown (prettytex-test-pseudocode "algorithm"))
            (pair (prettytex-test-pseudocode "pchstack")))
        (should (string-search "Алгоритм: Count ones" shown))
        (should (string-search "│  если" shown))
        (should (string-search (if (display-graphic-p) "│  │  s ← s + 1" "│  │  s←s+1") shown))
        (should (string-search "вернуть s" shown))
        (should (string-match-p "First(x) +Second(x)" pair))
        (should (string-match-p (if (display-graphic-p) "y ← x \\+ 1 +вернуть x"
                                "y←x\\+1 +вернуть x") pair))
        (should (equal before (org-export-as 'latex nil nil t))))
      (search-forward "s+1")
      (prettytex--move)
      (should-not (get-char-property (point) 'prettytex-math))
      (undo-boundary)
      (insert "0")
      (undo-boundary)
      (goto-char 1)
      (prettytex--move)
      (should (string-search (if (display-graphic-p) "s ← s + 10" "s←s+10")
                             (prettytex-test-pseudocode "algorithm")))
      (undo-only 1)
      (should (equal source (buffer-string)))
      (should (equal before (org-export-as 'latex nil nil t)))
      (prettytex-set-display 'source)
      (should-not (prettytex-test-pseudocode "algorithm"))
      (should-not (prettytex-test-pseudocode "pchstack"))
      (prettytex-disable))))

(ert-deftest prettytex-structure-algorithm-numbers ()
  (prettytex-test-project
    (prettytex-test--write "main.tex"
      (concat "\\documentclass{article}\n\\begin{document}\nIntro.\n"
              prettytex-test-algorithm "\nSee \\ref{alg:count}, \\ref{add}.\n"
              prettytex-test-stack "\n\\end{document}\n"))
    (prettytex-test--write "main.aux"
      "\\newlabel{alg:count}{{1.2}{1}{}{algocf.1.2}{}}\n\\newlabel{add}{{7}{1}{}{AlgoLine.2.7}{}}\n")
    (save-window-excursion
      (switch-to-buffer (prettytex-test--open "main.tex"))
      (should (string-search "Algorithm: Count ones" (prettytex-test-pseudocode "algorithm")))
      (prettytex-latex-appearance-mode 1)
      (let ((shown (prettytex-test-pseudocode "algorithm")))
        (should (string-search "Algorithm 1.2: Count ones" shown))
        (should (string-match-p (if (display-graphic-p) "7 +│  │  s ← s \\+ 1"
                                "7 +│  │  s←s\\+1") shown))
        (should (equal (prettytex-test-markup 'ref) '("1.2" "7")))
        (should (string-search "First(x)" (prettytex-test-pseudocode "pchstack"))))
      (prettytex-test--write "main.aux"
        "\\newlabel{alg:count}{{1.3}{1}{}{algocf.1.3}{}}\n\\newlabel{add}{{8}{1}{}{AlgoLine.3.8}{}}\n")
      (prettytex--check-files (current-buffer))
      (should (string-search "Algorithm 1.3:" (prettytex-test-pseudocode "algorithm")))
      (search-forward "Intro")
      (insert " text")
      (should (equal (prettytex-test-markup 'ref) '("↺1.3" "↺8")))
      (should (string-match-p "↺8 +│" (prettytex-test-pseudocode "algorithm")))
      (search-forward "\\ref{add")
      (prettytex-follow-reference)
      (prettytex--move)
      (should (looking-at-p (regexp-quote "\\nllabel{add}")))
      (should-not (get-char-property (point) 'prettytex-math))
      (xref-go-back)
      (prettytex--move)
      (prettytex-latex-appearance-mode -1)
      (should (string-search "Algorithm: Count ones" (prettytex-test-pseudocode "algorithm")))
      (should-not prettytex--algorithm-number-function))))

(ert-deftest prettytex-structure-algorithm-auto-language ()
  (with-temp-buffer
    (org-mode)
    (insert "#+language: ru\n\n" prettytex-test-algorithm "\n\n" prettytex-test-stack "\n")
    (goto-char 1)
    (let ((prettytex-time-budget nil) (prettytex-block-language 'auto)
          (prettytex-org-math-only nil))
      (prettytex-set-display 'pretty)
      (jit-lock-fontify-now)
      (prettytex-org-appearance-mode 1)
      (should (string-search "Алгоритм:" (prettytex-test-pseudocode "algorithm")))
      (should (string-search "вернуть" (prettytex-test-pseudocode "pchstack")))
      (prettytex-disable))))

(defconst prettytex-test-numbered-stack
  (concat "\\begin{pchstack}[center]\n"
          "\\procedure[linenumbering,space=auto]{$A(x)$}{\n"
          "\\pcwhile x>0 \\pcdo \\\\\n"
          "\\pcif x=1 \\pcthen \\\\\n"
          "\\pcreturn x \\pccomment{last} \\\\\n"
          "\\pcelse \\\\\nx\\gets x-1 \\\\\n\\pcendif \\\\\n\\pcendwhile\n}\n"
          "\\pchspace\n\\procedure[linenumbering,lnstart=7]{$B(y)$}{\\pcreturn y}\n"
          "\\end{pchstack}"))

(ert-deftest prettytex-structure-algorithm-procedures ()
  (with-temp-buffer
    (org-mode)
    (insert "Intro.\n\n" prettytex-test-numbered-stack "\n\n")
    (goto-char 1)
    (setq-local prettytex-org-math-only nil)
    (let ((prettytex-time-budget nil) (prettytex-block-language 'en))
      (prettytex-set-display 'pretty)
      (let ((shown (prettytex-test-pseudocode "pchstack")))
        (dolist (part '("1: while" "2: │  if" "3: │  │  return x" "// last" "4: │  else"
                        "6: │  endif" "7: endwhile" "8: return y"))
          (should (string-search part shown))))
      (prettytex-disable)))
  (dolist (bad '("[space=auto]{A}{\\pcif x \\pcthen}" "{A}{\\pcendif}"
                 "{A}{\\pcfor x \\pcdo \\\\ \\pcendwhile}" "[lnstart=-1]{A}{x}"
                 "[linenumbering,linenumbering=off]{A}{x}" "{A}{x \\pccomment{\\unknown}}"))
    (should-not (prettytex--parse-algorithm
                 (concat "\\begin{pchstack}\\procedure" bad "\\end{pchstack}")))))

(ert-deftest prettytex-structure-algorithm-comments-and-branches ()
  (let* ((body (concat "\\begin{algorithm}\n\\tcp{Start with $x$}\n"
                       "\\ForAll{$x$}{\n\\uIf{$a$}{\nx\\tcp*{first}\n}"
                       "\\uElseIf{$b$}{\ny\\tcc*{second}\n}\\Else{z\\;}\n}\n\\end{algorithm}"))
         (tree (prettytex--parse-algorithm body))
         (prettytex-block-language 'ru)
         (shown (prettytex--render (prettytex--algorithm-grid tree 1))))
    (dolist (word '("// Start with x" "для всех" "иначе если" "│  │  x  // first"
                    "y  /* second */" "│  иначе" "│  │  z"))
      (should (string-search word shown)))
    (dolist (bad '("\\uIf{$a$}{x\\;}" "\\tcp{a" "x\\tcc*{a} hidden" "x\\tcp*{\\unknown}"))
      (should-not (prettytex--parse-algorithm
                   (concat "\\begin{algorithm}\n" bad "\n\\end{algorithm}"))))))

(ert-deftest prettytex-structure-algorithm-fill-only-confirmed-gaps ()
  (let* ((rows (caddr (car (prettytex--parse-algorithm prettytex-test-algorithm))))
         (last "4")
         (prettytex--algorithm-number-function
          (lambda (key _pos _type) (pcase key ("init" "1") ("add" last)))))
    (should (equal (prettytex--algorithm-numbers (car rows) 1) [nil nil nil "1" "2" "3" "4" nil]))
    (dolist (bad '("5" "↺4" "4a" nil))
      (setq last bad)
      (should-not (aref (prettytex--algorithm-numbers (car rows) 1) 4)))))

(ert-deftest prettytex-structure-algorithm-fallback ()
  (dolist (body '("\\If{$x$}{$s$\\;" "\\If{$x$}{}" "\\unknown{$x$}\\;"
                  "\\begin{algorithmic}\\State Test\\end{algorithmic}" "x" "a\\; b\\;"))
    (should-not (prettytex--parse-algorithm (concat "\\begin{algorithm}\n" body "\n\\end{algorithm}"))))
  (dolist (body '("\\procedure[linenumbering,unknown]{A}{x}" "\\procedure{A}{x}\\pchspace"
                  "\\procedure{A}{\\unknown x}" "\\procedure{A}{x}\\procedure{B}{\\unknown}"))
    (should-not (prettytex--parse-algorithm (concat "\\begin{pchstack}\n" body "\n\\end{pchstack}"))))
  (should (prettytex--parse-algorithm
           "\\begin{algorithm*}\n\\While{$x$}{\n\\eIf{$y$}{\na\\;\n}{\nb\\;\n}\n}\n\\end{algorithm*}")))

(ert-deftest prettytex-structure-full-pretty-offline ()
  (prettytex-test-project
    (prettytex-test--write "main.tex"
      (concat "\\documentclass{article}\n\\newtheorem{thm}{Theorem}\n\\begin{document}\n"
              "\\begin{thm}\\label{x}Body.\\end{thm}\n"
              "See \\ref{x}. $\\unknown{x}$\n\\end{document}\n"))
    (let ((org-mode-hook nil) (LaTeX-mode-hook nil)
          (prettytex-org-default-display 'hybrid)
          (prettytex-latex-default-display 'source)
          (prettytex-setup-appearance nil)
          (prettytex-auto-preview t)
          (prettytex-org-appearance-features nil)
          (prettytex-latex-appearance-features nil)
          (prettytex-show-previous-numbers nil))
      (with-current-buffer (prettytex-test--open "main.tex")
        (prettytex-latex-appearance-mode 1)
        (prettytex-set-display 'source)
        (setq-local prettytex-latex-appearance-features '(text)
                    prettytex-auto-preview t
                    prettytex-latex-default-display 'source)
        (cl-letf (((symbol-function 'start-process) (lambda (&rest _) (ert-fail "No TeX")))
                  ((symbol-function 'make-process) (lambda (&rest _) (ert-fail "No TeX"))))
          (call-interactively #'prettytex-enable-full-pretty)
          (should (eq prettytex-display 'pretty))
          (should-not prettytex-auto-preview)
          (should (equal (prettytex-test-markup "thm") '("Theorem." "")))
          (should-not (prettytex-test-markup 'ref))
          (should (string-search "missing " (prettytex--describe-presentation)))
          (prettytex-test--write "main.aux" "\\newlabel{x}{{2.4}{1}{}{thm.2.4}{}}\n")
          (prettytex--check-files (current-buffer))
          (should (equal (prettytex-test-markup "thm") '("Theorem 2.4." "")))
          (should (equal (prettytex-test-markup 'ref) '("2.4")))
          (should (string-search "current: " (prettytex--describe-presentation)))
          (goto-char (point-max))
          (insert " ")
          (should (equal (prettytex-test-markup 'ref) '("↺2.4")))
          (should (string-search "previous (↺)" (prettytex--describe-presentation)))
          (should-not prettytex--preview-process))))))

(ert-deftest prettytex-structure-template-class ()
  (prettytex-test-project
    (prettytex-test--write "main.tex"
      (concat "\\providecommand{\\Variant}{draft}\n\\input{styles/\\Variant/setup.tex}\n"
              "\\title{Работа}\n\\begin{document}\\input{part}\\end{document}"))
    (prettytex-test--write "part.tex"
      "Intro.\n\\begin{proposition}\\label{x}\nText.\\end{proposition}\nSee \\ref{x}.")
    (prettytex-test--write "styles/draft/setup.tex" "\\documentclass[12pt]{sample}")
    (prettytex-test--write "sample.cls" "\\LoadClass{base}")
    (prettytex-test--write "styles/print/setup.tex"
      "\\documentclass{article}\\newtheorem{proposition}{Факт}")
    (prettytex-test--write "main.aux" "\\newlabel{x}{{9}{1}}\n")
    (prettytex-test--write "print.aux" "\\newlabel{x}{{4}{1}}\n")
    (let ((prettytex-class-labels '(("sample" :language ru :titles (("proposition" . "Утверждение")))))
          (records (concat "PWD " (directory-file-name default-directory) "\nINPUT main.tex\n")))
      (with-current-buffer (prettytex-test--open "part.tex")
        (prettytex-latex-appearance-mode 1)
        (should (equal (plist-get prettytex--build-presentation :class) "sample"))
        (should (equal (plist-get prettytex--build-presentation :class-file)
                       (expand-file-name "styles/draft/setup.tex")))
        (should-not (assq 'dynamic prettytex-build-diagnostics))
        (should (equal (car (prettytex-test-markup "proposition")) "Утверждение."))
        (should-not (prettytex-test-markup 'ref))
        (prettytex-test--write "main.fls"
          (concat records "INPUT styles/draft/setup.tex\nOUTPUT main.aux\n"))
        (prettytex--check-files (current-buffer))
        (should (equal (car (prettytex-test-markup "proposition")) "Утверждение 9."))
        (should (equal (prettytex-test-markup 'ref) '("9")))
        (prettytex-test--write "print.fls"
          (concat records "INPUT styles/print/setup.tex\nOUTPUT print.aux\n"))
        (prettytex-select-aux-file "print.aux")
        (should (equal (plist-get prettytex--build-presentation :class) "article"))
        (should (equal (car (prettytex-test-markup "proposition")) "Факт 4."))
        (should (equal (prettytex-test-markup 'ref) '("4")))
        ;; Two possible directories do not identify a build.
        (prettytex-test--write "print.fls"
          (concat records "INPUT styles/print/setup.tex\nINPUT styles/draft/setup.tex\n"
                  "OUTPUT print.aux\n"))
        (prettytex--check-files (current-buffer))
        (should-not (plist-get prettytex--build-presentation :class))
        (should-not (prettytex-test-markup 'ref))
        (prettytex-select-aux-file nil)
        (should (equal (car (prettytex-test-markup "proposition")) "Утверждение 9."))
        (prettytex-test--write "styles/draft/setup.tex" "\\documentclass{another}")
        (prettytex--check-files (current-buffer))
        (should (equal (plist-get prettytex--build-presentation :class) "another"))
        (should (equal (car (prettytex-test-markup "proposition")) "Предложение ↺9."))))))

(ert-deftest prettytex-structure-working-template ()
  (prettytex-test-project
    (prettytex-test--write "main.tex"
      (concat "\\providecommand{\\Variant}{draft}\n\\input{templates/\\Variant/preamble.tex}\n"
              "\\begin{document}\\input{part}\\end{document}"))
    (prettytex-test--write "part.tex" "Intro.\n\\label{x} See \\ref{x}.\n")
    (dolist (name '("draft" "print"))
      (let ((preamble (format "templates/%s/preamble.tex" name))
            (job (format "build/%s/main" name)))
        (prettytex-test--write preamble (format "\\documentclass{%s}\n" name))
        (prettytex-test--write (concat job ".aux")
          (format "\\newlabel{x}{{%s}{1}}\n" (if (equal name "draft") 3 8)))
        (prettytex-test--write (concat job ".fls")
          (concat "PWD " (directory-file-name default-directory)
                  "\nINPUT main.tex\nINPUT " preamble "\nOUTPUT " job ".aux\n"))))
    (prettytex-test--write "build/active-template" "draft\n")
    (with-current-buffer (prettytex-test--open "part.tex")
      (prettytex-latex-appearance-mode 1)
      (should (equal (prettytex-test-markup 'ref) '("3")))
      (prettytex-test--write "build/active-template" "print\n")
      (prettytex--check-files (current-buffer))
      (should (equal (plist-get prettytex--build-presentation :class) "print"))
      (should (equal (prettytex-test-markup 'ref) '("8")))
      (prettytex-select-aux-file "build/draft/main.aux")
      (should (equal (prettytex-test-markup 'ref) '("3")))
      (prettytex-select-aux-file nil)
      (should (equal (prettytex-test-markup 'ref) '("8")))
      (prettytex-test--write "build/active-template" "../draft\n")
      (prettytex--check-files (current-buffer))
      (should (assq 'invalid-template prettytex-build-diagnostics))
      (should-not (prettytex-test-markup 'ref))
      (delete-file "build/active-template")
      (prettytex--check-files (current-buffer))
      (should (equal (plist-get prettytex--build-presentation :class) "draft"))
      (should-not (buffer-modified-p)))))

(ert-deftest prettytex-structure-build-language ()
  (prettytex-test-project
    (let ((prettytex-class-labels '(("sample" :language ru :titles (("proposition" . "Утверждение")))))
          (prettytex-block-language 'auto))
      (prettytex-test--write "ru.tex" "\\documentclass{sample}\n\\begin{document}\\input{part}\\end{document}")
      (prettytex-test--write "en.tex"
        (concat "\\documentclass{sample}\n\\title{Название}\n"
                "\\usepackage[main=english,russian]{babel}\n\\begin{document}\\input{part}\\end{document}"))
      (prettytex-test--write "part.tex"
        "\\begin{proposition}Text.\\end{proposition}\n\\begin{proof}Proof.\\end{proof}\n")
      (with-current-buffer (prettytex-test--open "part.tex")
        (prettytex-latex-appearance-mode 1)
        (goto-char (point-max))
        (should-not (prettytex--build-language))
        (prettytex-select-master (expand-file-name "ru.tex"))
        (should (equal (car (prettytex-test-markup "proposition")) "Утверждение."))
        (should (equal (car (prettytex-test-markup "proof")) "Доказательство."))
        (prettytex-select-master (expand-file-name "en.tex"))
        (should (equal (car (prettytex-test-markup "proposition")) "Proposition."))
        (should (equal (car (prettytex-test-markup "proof")) "Proof."))))))

(ert-deftest prettytex-structure-latex-language-priority ()
  (dolist (header '("\\title{Заголовок}\n\\hypersetup{pdflang={English}}"
                    "\\usepackage[english,russian]{babel}"
                    "\\setdefaultlanguage{russian}" "\\setmainlanguage{russian}"))
    (prettytex-test-latex
        (concat "\\documentclass{article}\n" header "\n% \\setmainlanguage{english}\n"
                "\\newtheorem{thm}{Custom}\\begin{document}\n"
                "\\begin{theorem}A.\\end{theorem}\n\\begin{thm}B.\\end{thm}\n\\end{document}")
      (prettytex-latex-appearance-mode 1)
      (should (equal (car (prettytex-test-markup "theorem")) "Теорема."))
      (should (equal (car (prettytex-test-markup "thm")) "Custom."))
      (let ((prettytex-block-language 'en))
        (should (equal (plist-get (prettytex--environment-rule "theorem" 1) :title) "Theorem"))))))

(ert-deftest prettytex-structure-org-template-language ()
  (prettytex-test-project
    (prettytex-test--write "note.org" "#+title: Article\n#+begin_lemma\nText\n#+end_lemma\n")
    (prettytex-test--write "template.org" "#+LATEX_CLASS: sample\n")
    (let ((prettytex-class-labels '(("sample" :language ru))))
      (with-current-buffer (prettytex-test--open "note.org" 'org)
        (prettytex-org-appearance-mode 1)
        (goto-char (point-min))
        (search-forward "lemma")
        (let ((pos (line-beginning-position)))
          (goto-char (point-min))
          (jit-lock-fontify-now)
          (should (equal (get-char-property pos 'display) "Lemma."))
          (setq-local prettytex-org-preview-template-function
                      (lambda () (expand-file-name "template.org")))
          (prettytex-refresh-preamble)
          (jit-lock-fontify-now)
          (should (equal (get-char-property pos 'display) "Лемма."))
          (prettytex-test--write "template.org" "#+LATEX_CLASS: sample\n#+language: en\n")
          (prettytex-refresh-preamble)
          (jit-lock-fontify-now)
          (should (equal (get-char-property pos 'display) "Lemma.")))))))

(ert-deftest prettytex-structure-chktex-byte-columns ()
  (require 'flymake)
  (with-temp-buffer
    (insert "Я\t(x)^2 слово\n{[}12] Surname\n{[}12\nТекст )\n")
    (let* ((source (current-buffer))
           (diags (mapcar (lambda (text) (flymake-make-diagnostic source 1 4 :warning text))
                          '("brace" "found }" "found ]" "real mismatch" "solo"))))
      (goto-char 2)
      (with-temp-buffer
        (insert "stdin:1:11:3:brace\nstdin:2:3:9:found }\nstdin:2:6:9:found ]\n"
                "stdin:3:3:9:real mismatch\nstdin:4:12:10:solo\n")
        (let ((fixed (prettytex-latex--chktex-diagnostics source diags)))
          (should (equal (mapcar #'flymake-diagnostic-text fixed) '("brace" "real mismatch" "solo")))
          (with-current-buffer source
            (should (= (point) 2))
            (should (equal (mapcar (lambda (d) (buffer-substring (flymake-diagnostic-beg d)
                                                                (flymake-diagnostic-end d))) fixed)
                           '(")" "}" ")")))))
        (erase-buffer)
        (should (eq (prettytex-latex--chktex-diagnostics source diags) diags))))))

(provide 'structure-test)
;;; structure-test.el ends here
