;;; master-test.el --- Check inclusion order and dependency invalidation -*- lexical-binding: t; -*-

(require 'ert)
(require 'latex-test)
(require 'prettytex-master)
(require 'prettytex-org)

(defvar prettytex-test--buffers nil)
(defvar prettytex-test--root nil)
(defvar TeX-master)
(defvar TeX-transient-master)

(defmacro prettytex-test-project (&rest body)
  (declare (indent 0))
  `(let* ((prettytex-test--root (make-temp-file "prettytex-project-" t))
          (default-directory (file-name-as-directory prettytex-test--root))
          (prettytex-test--buffers nil)
          (prettytex--file-cache (make-hash-table :test #'equal))
          (prettytex--rules (make-hash-table :test #'equal))
          (prettytex--session-rules (make-hash-table :test #'equal))
          (prettytex-auto-profile-function nil)
          (prettytex-time-budget nil)
          (prettytex-org-preview-template-function nil)
          (inhibit-message t))
     (unwind-protect
         (progn
           (make-directory ".git")
           ,@body)
       (dolist (buf prettytex-test--buffers)
         (when (buffer-live-p buf)
           (with-current-buffer buf
             (set-buffer-modified-p nil)
             (kill-buffer))))
       (delete-directory prettytex-test--root t))))

(defun prettytex-test--write (name text)
  (let ((file (expand-file-name name prettytex-test--root)))
    (make-directory (file-name-directory file) t)
    (with-temp-file file (insert text))))

(defun prettytex-test--open (name &optional mode)
  (let* ((file (expand-file-name name prettytex-test--root))
         (buf (generate-new-buffer " *prettytex study*")))
    (push buf prettytex-test--buffers)
    (with-current-buffer buf
      (let ((coding-system-for-read 'utf-8)) (insert-file-contents file))
      (setq buffer-file-name file default-directory (file-name-directory file))
      (unless (memq mode '(raw org))
        (unless (locate-library "tex") (ert-skip "AUCTeX not installed"))
        (require 'tex)
        (require 'latex)
        (LaTeX-mode)
        ;; Mirror the user's default for chapters with no file variable.
        (unless (local-variable-p 'TeX-master) (setq-local TeX-master nil)))
      (when (eq mode 'org) (org-mode))
      (prettytex--track-open-file)
      (buffer-enable-undo)
      (set-buffer-modified-p nil)
      (let ((text (buffer-string)) (undo buffer-undo-list)
            (master (bound-and-true-p TeX-master)))
        (unless (eq mode 'raw)
          (cl-letf (((symbol-function 'TeX-master-file)
                     (lambda (&rest _) (ert-fail "Unexpected TeX-master-file call")))
                    ((symbol-function 'find-file-noselect)
                     (lambda (&rest _) (ert-fail "Static reader visited a file")))
                    ((symbol-function 'read-file-name)
                     (lambda (&rest _) (ert-fail "Unexpected master prompt"))))
            (prettytex-set-display 'pretty)))
        (should (equal master (bound-and-true-p TeX-master)))
        (should (eq undo buffer-undo-list))
        (should-not (buffer-modified-p))
        (should (equal text (buffer-string)))))
    buf))

(defun prettytex-test--strings (buffer)
  (with-current-buffer buffer
    (goto-char 1)
    (prettytex--move)
    (jit-lock-fontify-now)
    (mapcar #'substring-no-properties (prettytex-test-math))))

(defun prettytex-test--copy-example ()
  (copy-directory (expand-file-name "singleton" prettytex-test-examples)
                  (file-name-as-directory prettytex-test--root) nil nil t))

(ert-deftest prettytex-notation-signs-and-operators ()
  (prettytex-test-project
    (let ((prettytex-math-spacing 'compact)
          (expected (list "a=b" (if (display-graphic-p) "u∘ v" "u∘ v") "𝖠𝖭𝖣" "∑" "A⊈B"))
          (header (concat "\\newcommand*{\\again}[1]{#1\\nobreak\\discretionary{}"
                          "{\\hbox{\\(\\mathsurround=0pt #1\\)}}{}}\n"
                          "\\DeclareMathOperator{\\ringop}{\\circ}\n"
                          "\\DeclareMathOperator{\\logicop}{\\scriptstyle{\\mathsf {AND}}}\n"
                          "\\let\\saved = \\sum\n\\renewcommand{\\sum}{\\displaystyle\\saved}\n"))
          (body "A \\(a\\again= b\\) B \\(u\\ringop v\\) C \\(\\logicop\\) D \\(\\sum\\) E \\(A\\nsubseteq B\\).\n"))
      (prettytex-test--write "macros.tex" header)
      (prettytex-test--write "main.tex" (concat "\\documentclass{article}\n\\input{macros}\n"
                                               "\\begin{document}\n" body "\\end{document}\n"))
      (prettytex-test--write "example.org" (concat "#+LATEX_HEADER: \\input{macros.tex}\n\n" body))
      (dolist (name '("main.tex" "example.org"))
        (let ((buf (prettytex-test--open name (and (string-suffix-p ".org" name) 'org))))
          (with-current-buffer buf
            (when (derived-mode-p 'org-mode) (prettytex-refresh-preamble))
            (should (equal (prettytex-test--strings buf) expected))
            (goto-char (point-min))
            (search-forward "u\\ringop")
            (prettytex--move)
            (should-not (get-char-property (point) 'prettytex-math))
            (should (equal (prettytex-test--strings buf) expected))
            (should-not (buffer-modified-p))))))))

(ert-deftest prettytex-notation-alias-scope ()
  (prettytex-test-project
    (prettytex-test--write "scope.tex"
                           (concat "\\documentclass{article}\n\\let\\first\\sum\n"
                                   "\\renewcommand{\\sum}{X}\n\\let\\second=\\sum\n"
                                   "\\begin{document}\n\\(\\first\\) \\(\\second\\)\n"
                                   "\\begingroup\\let\\first\\prod \\(\\first\\)\\endgroup\n"
                                   "\\(\\first\\) \\(\\sum\\)\n\\end{document}\n"))
    (should (equal (prettytex-test--strings (prettytex-test--open "scope.tex"))
                   '("∑" "X" "∏" "∑" "X")))))

(ert-deftest prettytex-master-order-and-selection ()
  (dolist (first '(nil t))
    (prettytex-test-project
      (prettytex-test--copy-example)
      (let* ((early (when first (mapcar #'prettytex-test--open '("article.tex" "notes.tex"))))
             (shared (prettytex-test--open "shared/bound.tex"))
             (article (prettytex-test--open "chapters/general.tex"))
             (notes (prettytex-test--open "chapters/binary.tex"))
             (roots (or early (mapcar #'prettytex-test--open '("article.tex" "notes.tex"))))
             (q (prettytex-test--strings article)) (two (prettytex-test--strings notes))
             (fq (if (display-graphic-p) "𝔽q" "𝔽_{q}"))
             (f2 (if (display-graphic-p) "𝔽2" "𝔽_{2}")))
        (should (equal (car q) fq))
        (should (equal (car two) f2))
        (dolist (root roots)
          (with-current-buffer root (should (equal prettytex-current-master buffer-file-name))))
        (with-current-buffer shared
          (let ((text (buffer-string)) (undo buffer-undo-list))
            (should-not prettytex-current-master)
            (should (equal prettytex-master-candidates (mapcar #'buffer-file-name roots)))
            (should (length= (prettytex-test--strings shared) 7))
            (dolist (pair (list (cons "../article" fq) (cons "../notes.tex" f2)
                                (cons "../article.tex" fq)))
              (prettytex-select-master (car pair))
              (let ((shown (prettytex-test--strings shared)))
                (should (length= shown 9))
                (should (string-search (cdr pair) (car shown))))
              (should (string-search "preamble/" (prettytex-describe-command "\\Kbase")))
              (should (equal q (prettytex-test--strings article)))
              (should (equal two (prettytex-test--strings notes))))
            (prettytex-select-master nil)
            (should (length= (prettytex-test--strings shared) 7))
            (should (eq TeX-master 'shared))
            (should-not (buffer-modified-p))
            (should (eq undo buffer-undo-list))
            (should (equal text (buffer-string)))))))))

(ert-deftest prettytex-master-auctex-values ()
  (prettytex-test-project
    (prettytex-test--write "main.tex" "\\documentclass{article}\\def\\F{Q}\\input{sub/part}")
    (prettytex-test--write "sub/part.tex" "Field $\\F$.")
    (with-current-buffer (prettytex-test--open "sub/part.tex")
      (let ((root (expand-file-name "../main.tex")))
        (should (equal prettytex-current-master root))
        (dolist (value (list nil 'dwim 'shared "../main" "../main.tex" root))
          (setq-local TeX-master value)
          (prettytex--master-check-choice)
          (should (equal prettytex-current-master root))
          (should (equal (prettytex-test--strings (current-buffer)) '("Q")))
          (should (equal TeX-master value)))
        (setq-local TeX-master t)
        (prettytex--master-check-choice)
        (should (equal prettytex-current-master buffer-file-name))
        (should-not (prettytex-test--strings (current-buffer)))
        (setq-local TeX-master 'shared)
        (let ((TeX-transient-master "../main"))
          (prettytex--master-check-choice)
          (should (equal prettytex-current-master root))
          (should (eq TeX-master 'shared)))
        (setq-local TeX-master "../missing")
        (prettytex--master-check-choice)
        (should-not prettytex-current-master)
        (should (assq 'missing prettytex-build-diagnostics))
        (should-not (prettytex-test--strings (current-buffer)))
        (prettytex-select-master root)
        (should (equal (prettytex-test--strings (current-buffer)) '("Q")))
        (should (equal TeX-master "../missing"))))))

(ert-deftest prettytex-master-native-selection ()
  "Respect the choice made by AUCTeX's own find-file hook for shared files."
  (skip-unless (locate-library "tex"))
  (require 'tex)
  (require 'latex)
  (prettytex-test-project
    (prettytex-test--copy-example)
    (let ((article (expand-file-name "article.tex"))
          (LaTeX-mode-hook '(prettytex-latex-mode))
          (enable-local-variables :safe)
          (enable-local-eval nil)
          (enable-dir-local-variables nil)
          (queries 0))
      (cl-letf (((symbol-function 'read-file-name)
                 (lambda (&rest _) (cl-incf queries) article)))
        (let ((buffer (find-file-noselect "shared/bound.tex")))
          (push buffer prettytex-test--buffers)
          (with-current-buffer buffer
            (should prettytex-latex-mode)
            (should (equal prettytex-current-master article))
            (let ((chosen TeX-master) (undo buffer-undo-list))
              (cl-letf (((symbol-function 'completing-read)
                         (lambda (_prompt options &rest _)
                           (should (member article options))
                           (should (member (expand-file-name "../notes.tex") options))
                           (expand-file-name "../notes.tex"))))
                (call-interactively #'prettytex-select-master))
              (should (equal prettytex-current-master (expand-file-name "../notes.tex")))
              (should (equal TeX-master chosen))
              (should (eq undo buffer-undo-list))
              (should-not (buffer-modified-p))
              (should (= queries 1)))))))))

(ert-deftest prettytex-master-sites-and-scope ()
  (prettytex-test-project
    (prettytex-test--write "main.tex"
      (concat "\\documentclass{local}\\begin{document}\n"
              "$\\F$ \\input{part} \\renewcommand{\\F}{Y} $\\F$ \\input{part}\n"
              "\\begingroup\\def\\F{Z} $\\F$\\endgroup $\\F$\n"
              "{\\renewcommand{\\F}{W} $\\F$} $\\F$\n"
              "\\end{document}"))
    (prettytex-test--write "local.cls" "\\LoadClass{base}")
    (prettytex-test--write "base.cls" "\\RequirePackage{shared}")
    (prettytex-test--write "shared.sty" "\\def\\F{X}\\def\\same{S}\\def\\wrap{\\F}")
    (prettytex-test--write "part.tex" "A $\\F$ B $\\same$ C $\\wrap$.")
    (let ((main (prettytex-test--open "main.tex"))
          (part (prettytex-test--open "part.tex")))
      (should (equal (prettytex-test--strings main) '("X" "Y" "Z" "Y" "W" "Y")))
      (should (equal (prettytex-test--strings part) '("S")))
      (with-current-buffer part
        (should (length= prettytex--master-paths 2))
        (should (string-search "ambiguous" (prettytex-describe-command "F")))))))

(ert-deftest prettytex-master-diagnostics-and-literals ()
  (prettytex-test-project
    (prettytex-test--write "main.tex"
      (concat "\\documentclass{local}\\input{a}\\input{absent}\\input{\\generated}\n"
              "\\begin{document}\n% \\def\\F{B}\n\\verb|\\def\\F{C}|\n"
              "\\begin{verbatim}\n\\def\\F{D}\n\\end{verbatim}\nA $\\F$.\n\\end{document}"))
    (prettytex-test--write "a.tex" "\\def\\F{A}\\input{b}")
    (prettytex-test--write "b.tex" "\\input{a}\n% Local Variables:\n% eval: (error \"ran\")\n% End:\n")
    (with-current-buffer (prettytex-test--open "main.tex")
      (should (equal (prettytex-test--strings (current-buffer)) '("A")))
      (dolist (kind '(cycle missing dynamic not-local))
        (should (assq kind prettytex-build-diagnostics))))))

(ert-deftest prettytex-master-template-scope ()
  (prettytex-test-project
    (prettytex-test--write "main.tex"
      (concat "\\def\\Choice{one}\\providecommand{\\Choice}{other}\n"
              "\\input{templates/\\Choice/setup.tex}\\begin{document}\n"
              "$\\Result$ \\begingroup\\renewcommand{\\Choice}{two}\n"
              "\\input{templates/\\Choice/setup.tex}$\\Result$\\endgroup\n"
              "\\input{templates/\\Choice/setup.tex}$\\Result$\\end{document}"))
    (prettytex-test--write "templates/one/setup.tex" "\\def\\Result{A}")
    (prettytex-test--write "templates/two/setup.tex" "\\def\\Result{B}")
    (with-current-buffer (prettytex-test--open "main.tex")
      (should (equal (prettytex-test--strings (current-buffer)) '("A" "B" "A")))
      (should-not prettytex-build-diagnostics))))

(ert-deftest prettytex-master-template-unsafe-or-unknown ()
  (dolist (declaration '("" "\\def\\Choice{..}" "\\def\\Choice{one/two}"
                         "\\def\\Choice{\\Choice}" "\\def\\Choice#1{one}"
                         "\\def\\Choice{\\input{other}}" "\\ifx\\def\\Choice{one}\\fi"))
    (let* ((source (concat declaration "\n\\input{templates/\\Choice/setup.tex}\n"
                           "\\def\\Choice{one}"))
           (graph (make-prettytex--graph)))
      (prettytex--walk-tex graph (cons :buffer (prettytex-tex-events source t))
                           default-directory nil)
      (should (assq 'dynamic (prettytex--graph-problems graph)))
      (should-not (prettytex--graph-files graph)))))

(ert-deftest prettytex-master-invalidation ()
  (prettytex-test-project
    (prettytex-test--copy-example)
    (let* ((a (prettytex-test--open "chapters/general.tex"))
           (b (prettytex-test--open "chapters/binary.tex"))
           (refreshes nil) (reads 0)
           (rebuild (symbol-function 'prettytex--master-rebuild))
           (reader (symbol-function 'insert-file-contents)))
      (cl-letf (((symbol-function 'prettytex--master-rebuild)
                 (lambda (&rest args) (push (current-buffer) refreshes) (apply rebuild args)))
                ((symbol-function 'insert-file-contents)
                 (lambda (path &rest args)
                   (when (string-suffix-p "notation.sty" path) (cl-incf reads))
                   (apply reader path args))))
        (prettytex-test--write "preamble/general.tex" "\\def\\Kbase{R}\n")
        (mapc #'prettytex--check-files (list a b))
        (should (equal refreshes (list a)))
        (should (equal (car (prettytex-test--strings a)) "R"))
        (should (zerop reads))
        (setq refreshes nil)
        (prettytex-test--write "notation.sty" "\\def\\Code#1{Z}\n")
        (mapc #'prettytex--check-files (list a b))
        (should (equal refreshes (list b a)))
        (should (= reads 1))
        (should (string-prefix-p "Z=" (cadr (prettytex-test--strings b))))
        (setq refreshes nil)
        (let ((dep (prettytex-test--open "preamble/binary.tex" 'raw)))
          (with-current-buffer dep
            (erase-buffer)
            (insert "\\def\\Kbase{W}\n"))
          (should (buffer-local-value 'prettytex--watch-timer b))
          (mapc #'prettytex--check-files (list a b))
          (should (equal refreshes (list b)))
          (should (equal (car (prettytex-test--strings b)) "W"))
          (with-current-buffer dep (set-buffer-modified-p nil) (kill-buffer))
          (prettytex--check-files b)
          (should (equal (car (prettytex-test--strings b)) "𝔽_{2}")))))))

(ert-deftest prettytex-master-shared-org-dependency ()
  (prettytex-test-project
    (prettytex-test--write "main.org"
      "#+SETUPFILE: sub/setup.org\n#+INCLUDE: \"extra.org\"\n\nField \\(\\F\\G\\).\n")
    (prettytex-test--write "sub/setup.org" "#+LATEX_HEADER: \\input{defs}\n")
    (prettytex-test--write "sub/defs.tex" "\\def\\F{wrong}")
    (prettytex-test--write "extra.org" "#+LATEX_HEADER_EXTRA: \\def\\G{Z}\n")
    (prettytex-test--write "defs.tex" "\\def\\F{Q}")
    (let ((org (prettytex-test--open "main.org" 'org))
          (dep (prettytex-test--open "defs.tex" 'raw)))
      (should (equal (prettytex-test--strings org) '("QZ")))
      (with-current-buffer dep (erase-buffer) (insert "\\def\\F{R}"))
      (prettytex--check-files org)
      (with-current-buffer org
        (should prettytex-org--preamble-timer)
        (prettytex-refresh-preamble)
        (should (string-search "defs.tex" (prettytex-describe-command "F"))))
      (should (equal (prettytex-test--strings org) '("RZ"))))))

(ert-deftest prettytex-master-edit-declaration-and-stop ()
  (prettytex-test-project
    (prettytex-test--write "main.tex"
      "\\documentclass{article}\n\\newcommand{\\F}{\nQ}\n\\begin{document}\n$\\F$\n\\end{document}")
    (with-current-buffer (prettytex-test--open "main.tex")
      (should (equal (prettytex-test--strings (current-buffer)) '("Q")))
      (search-forward "Q")
      (replace-match "R" t t)
      (should prettytex--master-timer)
      (prettytex-refresh-preamble)
      (should (equal (prettytex-test--strings (current-buffer)) '("R")))
      (prettytex-latex-mode -1)
      (should-not prettytex--watched-files)
      (should-not prettytex--master-timer)
      (should-not prettytex--master-paths)
      (should-not (memq #'prettytex--master-check-choice post-command-hook)))))

(provide 'master-test)
;;; master-test.el ends here
