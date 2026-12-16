;;; structure-real.el --- Opt-in reference check against two PDFs -*- lexical-binding: t; -*-

;; Run with -Q in a separate Emacs.  Only the literals below go through TeX.
(require 'structure-test)

(defun prettytex-test-reference-pdf (name extra)
  (prettytex-test--write
   (concat name ".tex")
   (concat "\\documentclass{article}\n\\usepackage{amsmath,hyperref,cleveref}\n"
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
    (goto-char 1)
    (should (re-search-forward "^ *Check: .*" nil t))
    (replace-regexp-in-string "[ \t]+" " " (string-trim (match-string 0)))))

(ert-deftest prettytex-real-reference-builds ()
  (prettytex-test-project
    (let ((inhibit-message nil))
      (prettytex-test--write
       "part.tex"
       (concat "\\section{Codes}\\label{sec:codes}\n"
               "\\begin{equation}\\label{eq:x}x=0\\end{equation}\n"
               "Check: \\ref{sec:codes}, \\eqref{eq:x}, \\cref{sec:codes}, "
               "\\autoref{sec:codes}, \\cite{code}.\n"))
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
              (should (equal (cdr pair) (concat "Check: " (string-join shown ", ") ".")))))
          (delete-file "article.aux")
          (prettytex--check-files (current-buffer))
          (dolist (kind '(ref eqref autoref cref cite))
            (should-not (prettytex-test-markup kind))))))))

(provide 'structure-real)
;;; structure-real.el ends here
