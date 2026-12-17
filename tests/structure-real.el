;;; structure-real.el --- Opt-in reference check against two PDFs -*- lexical-binding: t; -*-

;; Run with -Q in a separate Emacs.  Only the literals below go through TeX.
(require 'structure-test)

(defun prettytex-test-reference-pdf (name extra)
  (prettytex-test--write
   (concat name ".tex")
   (concat "\\documentclass{article}\n\\usepackage{amsmath,amsthm,hyperref,cleveref}\n"
           "\\newtheorem{theorem}{Theorem}[section]\n\\newtheorem{lemma}[theorem]{Lemma}\n"
           "\\newtheorem{statement}[theorem]{Statement}\n"
           "\\newtheorem{assertion}[theorem]{Assertion}\n"
           "\\newtheorem{task}[theorem]{Task}\n"
           "\\newtheorem{exercise}[theorem]{Exercise}\n"
           "\\newtheorem*{exercise*}{Exercise}\n"
           "\\begin{document}\n"
           (when extra "\\section{First}\n\\begin{equation}x=1\\end{equation}\n")
           "\\input{part}\n\\begin{thebibliography}{9}\n"
           (when extra "\\bibitem{other} Another book.\n")
           "\\bibitem{code} A book.\n\\end{thebibliography}\n\\end{document}\n"))
  (dotimes (_ 2)
    (let ((argv (prettytex--timed-command
                 60 (list "pdflatex" "-no-shell-escape" "-no-parse-first-line"
                          "-halt-on-error" "-interaction=nonstopmode" (concat name ".tex")))))
      (should (zerop (apply #'call-process (car argv) nil nil nil (cdr argv))))))
  (with-temp-buffer
    (should (zerop (call-process "pdftotext" nil t nil "-layout" (concat name ".pdf") "-")))
    (mapcar
     (lambda (regexp)
       (goto-char 1)
       (should (re-search-forward regexp nil t))
       (replace-regexp-in-string "[ \t]+" " " (string-trim (match-string 1))))
     '("^ *\\(Check: .*\\)" "^ *\\(Theorem .*\\.\\) First\\."
       "^ *\\(Lemma .*\\.\\) Second\\." "x *= *0 +\\(([0-9.]+)\\)"
       "^ *\\(Objects: .*\\)"
       "^ *\\(Statement .*\\.\\) Third\\." "^ *\\(Assertion .*\\.\\) Fourth\\."
       "^ *\\(Task .*\\.\\) Fifth\\." "^ *\\(Exercise .*\\.\\) Sixth\\."
       "^ *\\(Exercise\\.\\) Extra\\."))))

(ert-deftest prettytex-real-reference-builds ()
  (prettytex-test-project
    (let ((inhibit-message nil))
      (prettytex-test--write
       "part.tex"
       (concat "\\section{Codes}\\label{sec:codes}\n"
               "\\begin{theorem}[Upper bound]\\label{thm:x}First.\\end{theorem}\n"
               "\\begin{lemma}\n\\label{lem:x}Second.\\end{lemma}\n"
               "\\begin{statement}\\label{s}Third.\\end{statement}\n"
               "\\begin{assertion}\\label{a}Fourth.\\end{assertion}\n"
               "\\begin{task}\\label{t}Fifth.\\end{task}\n"
               "\\begin{exercise}[Weight]\\label{e}Sixth.\\end{exercise}\n"
               "\\begin{exercise*}Extra.\\end{exercise*}\n"
               "\\begin{equation}\\label{eq:x}x=0\\end{equation}\n"
               "Check: \\ref{sec:codes}, \\eqref{eq:x}, \\cref{sec:codes}, "
               "\\autoref{sec:codes}, \\cite{code}.\n\n"
               "Objects: Theorem~\\ref{thm:x}, Lemma~\\ref{lem:x}.\n"))
      (let ((a (prettytex-test-reference-pdf "article" nil))
            (b (prettytex-test-reference-pdf "notes" t)))
        (message "PDFs %S %S" a b)
        (should-not (equal a b))
        (with-current-buffer (prettytex-test--open "part.tex")
          (prettytex-latex-appearance-mode 1)
          (should-not (prettytex-test-markup 'ref))
          (dolist (pair (list (cons "article" a) (cons "notes" b) (cons "article" a)))
            (prettytex-select-master (car pair))
            (let ((shown (mapcar (lambda (k) (car (prettytex-test-markup k)))
                                 '(ref eqref cref autoref cite))))
              (should-not (memq nil shown))
              (should (equal (cdr pair)
                             (list (concat "Check: " (string-join shown ", ") ".")
                                   (car (prettytex-test-markup "theorem"))
                                   (car (prettytex-test-markup "lemma"))
                                   (car (prettytex-test-equation-tags))
                                   (apply #'format "Objects: Theorem %s, Lemma %s."
                                          (cdr (prettytex-test-markup 'ref)))
                                   (car (prettytex-test-markup "statement"))
                                   (car (prettytex-test-markup "assertion"))
                                   (car (prettytex-test-markup "task"))
                                   (car (prettytex-test-markup "exercise"))
                                   (car (prettytex-test-markup "exercise*")))))))
          (delete-file "article.aux")
          (prettytex--check-files (current-buffer))
          (should (equal (car (prettytex-test-markup "lemma")) "Lemma."))
          (should-not (prettytex-test-equation-tags))
          (dolist (kind '(ref eqref autoref cref cite))
            (should-not (prettytex-test-markup kind))))))))

(provide 'structure-real)
;;; structure-real.el ends here
