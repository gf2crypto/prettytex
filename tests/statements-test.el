;;; statements-test.el --- Check statement and proof navigation -*- lexical-binding: t; -*-

(require 'master-test)
(require 'prettytex-latex-appearance)
(require 'prettytex-statements)

(ert-deftest prettytex-statements-inclusion-order ()
  (prettytex-test-project
    (prettytex-test--write "main.tex"
      (concat "\\documentclass{article}\n\\newtheorem{claim}{Claim}\n"
              "\\begin{document}\n\\begin{definition}Unlabelled.\\end{definition}\n"
              "\\input{part}\n\\begin{algorithm}[H]\\caption{Select}\\label{alg:s}"
              "\\Return $x$\\;\\end{algorithm}\n"
              "See \\ref{cl:a}.\n\\end{document}\n"))
    (prettytex-test--write "part.tex"
      (concat "% \\begin{lemma}Ignored.\\end{lemma}\n"
              "\\begin{verbatim}\n\\begin{lemma}Ignored.\\end{lemma}\n\\end{verbatim}\n"
              "\\begin{claim}[Bound]\\label{cl:a}Text.\\end{claim} % gap\n\n"
              "\\begin{proof}Details.\\end{proof}\n"))
    (prettytex-test--write "main.aux"
      "\\newlabel{cl:a}{{3.2}{5}{}{claim.3.2}{}}\n\\newlabel{alg:s}{{7}{5}{}{algocf.7}{}}\n")
    (save-window-excursion
      (switch-to-buffer (prettytex-test--open "main.tex"))
      (prettytex-latex-appearance-mode 1)
      (let* ((origin (current-buffer))
             (tick (buffer-chars-modified-tick))
             (graph (prettytex--statement-graph))
             (items (prettytex--statements graph))
             (choices (mapcar (lambda (item) (prettytex--statement-description item graph)) items)))
        (should (equal (mapcar #'prettytex--statement-name items) '("definition" "claim" "algorithm")))
        (should (string-prefix-p "Definition Unlabelled." (car choices)))
        (should (string-search "Claim 3.2 Bound ‹cl:a› → Proof · part.tex:5" (cadr choices)))
        (should (string-prefix-p "Algorithm 7 Select" (nth 2 choices)))
        (should-not (get-file-buffer (expand-file-name "part.tex")))
        (goto-char 1)
        (search-forward "ref{cl")
        (let ((pos (point)))
          (prettytex-goto-proof)
          (push (current-buffer) prettytex-test--buffers)
          (should (looking-at (regexp-quote "\\begin{proof}")))
          (xref-go-back)
          (should (eq origin (current-buffer)))
          (should (= (point) pos)))
        (cl-letf (((symbol-function 'completing-read)
                   (lambda (_ table &rest _)
                     (let ((matches (all-completions "" table)))
                       (should (equal matches (list (cadr choices))))
                       (car matches)))))
          (prettytex-list-statements t))
        (should (looking-at (regexp-quote "\\begin{proof}")))
        (xref-go-back)
        (should (= tick (buffer-chars-modified-tick)))
        (should-not (buffer-modified-p))))))

(ert-deftest prettytex-statements-proof-without-aux ()
  (prettytex-test-project
    (prettytex-test--write "main.tex"
      (concat "\\documentclass{article}\n\\begin{document}\n"
              "\\begin{lemma}\\label{a}First.\\end{lemma}\n"
              "Intervening text.\\begin{proof}Not linked.\\end{proof}\n"
              "\\begin{lemma}\\label{b}Second.\\end{lemma}\n"
              "\\begin{proof}Correct.\\end{proof}\n"
              "\\begin{theorem}Other.\\end{theorem}\n"
              "\\begin{proof}[Proof of \\ref{a}]Uncertain.\\end{proof}\n"
              "See \\cref{a,b}.\\end{document}\n"))
    (save-window-excursion
      (switch-to-buffer (prettytex-test--open "main.tex"))
      (goto-char 1)
      (search-forward "First.")
      (should-error (prettytex-goto-proof) :type 'user-error)
      (search-forward "Second.")
      (insert "More.")
      (prettytex-goto-proof)
      (should (looking-at (regexp-quote "\\begin{proof}Correct")))
      (xref-go-back)
      (search-forward "Other.")
      (should-error (prettytex-goto-proof) :type 'user-error)
      (search-forward "cref{")
      (should-error (prettytex-goto-proof) :type 'user-error)
      (forward-char 2)
      (prettytex-goto-proof)
      (should (looking-at (regexp-quote "\\begin{proof}Correct")))
      (xref-go-back))))

(ert-deftest prettytex-statements-build-choice-and-stale-selection ()
  (prettytex-test-project
    (prettytex-test--copy-example)
    (with-current-buffer (prettytex-test--open "shared/bound.tex")
      (should-error (prettytex-list-statements) :type 'user-error)
      (prettytex-select-master "../article.tex")
      (let* ((graph (prettytex--statement-graph))
             (item (car (prettytex--statements graph))))
        (should (prettytex--statement-proof item))
        (should (string-search "𝔽_{q}" (prettytex--statement-description item graph)))
        (prettytex-select-master "../notes.tex")
        (should-error (prettytex--statement-visit item graph) :type 'user-error))
      (let* ((graph (prettytex--statement-graph))
             (items (prettytex--statements graph)))
        (should (string-search "𝔽_{2}" (prettytex--statement-description (car items) graph)))
        (should (cl-find "Binary repetition code" items :key #'prettytex--statement-summary
                         :test #'equal))
        (goto-char 1)
        (insert "% moved\n")
        (should-error (prettytex--statement-visit (car items) graph) :type 'user-error)))))

(ert-deftest prettytex-statements-reuse-rules-within-scope ()
  (prettytex-test-project
    (prettytex-test--write "main.tex"
      (concat "\\documentclass{article}\n\\newcommand{\\sym}{\\alpha}\n\\begin{document}\n"
              "\\begin{lemma}$\\sym$ first.\\end{lemma}\n"
              "\\begin{lemma}$\\sym$ second.\\end{lemma}\n"
              "\\renewcommand{\\sym}{\\beta}\n"
              "\\begin{lemma}$\\sym$ third.\\end{lemma}\n\\end{document}\n"))
    (with-current-buffer (prettytex-test--open "main.tex")
      (let* ((graph (prettytex--statement-graph))
             (items (prettytex--statements graph))
             (cache (make-hash-table :test #'eq))
             (lines (mapcar (lambda (item) (prettytex--statement-description item graph cache))
                            items)))
        (should (string-search "α first." (car lines)))
        (should (string-search "α second." (cadr lines)))
        (should (string-search "β third." (nth 2 lines)))
        (should (= (hash-table-count cache) 2))
        (let ((prettytex--statement-deadline 0))
          (should (string-search "$\\sym$ first."
                                 (prettytex--statement-description (car items) graph cache))))))))

(ert-deftest prettytex-statements-no-ambiguous-jump ()
  (prettytex-test-project
    (prettytex-test--write "main.tex"
      (concat "\\documentclass{article}\n\\begin{document}\n"
              "\\begin{lemma}\\label{dup}First.\\end{lemma}\\begin{proof}A.\\end{proof}\n"
              "\\begin{lemma}\\label{dup}Second.\\end{lemma}\\begin{proof}B.\\end{proof}\n"
              "See \\ref{dup}.\n\\begin{theorem}Incomplete.\\end{document}\n"))
    (with-current-buffer (prettytex-test--open "main.tex")
      (goto-char 1)
      (search-forward "ref{d")
      (let* ((graph (prettytex--statement-graph)) (items (prettytex--statements graph)))
        (should (length= items 2))
        (should (string-search "‹dup !›" (prettytex--statement-description (car items) graph))))
      (should-error (prettytex-goto-proof) :type 'user-error))))

(ert-deftest prettytex-statements-reftex-backlinks ()
  (prettytex-test-project
    (prettytex-test--write "main.tex"
      (concat "\\documentclass{article}\n\\begin{document}\n"
              "\\begin{lemma}\\label{lem:b}Text.\\end{lemma}\n"
              "See \\cref{lem:a,lem:bb}, \\cref{lem:a, lem:b,lem:c} and \\ref{lem:b}.\n"
              "\\end{document}\n"))
    (save-window-excursion
      (switch-to-buffer (prettytex-test--open "main.tex"))
      (require 'reftex)
      (setq-local TeX-master t)
      (reftex-mode 1)
      (let ((original reftex-find-reference-format))
        (prettytex-latex-appearance-mode 1)
        (should (eq (key-binding (kbd "C-c &")) #'reftex-view-crossref))
        (should (eq original (default-value 'reftex-find-reference-format)))
        (goto-char 1)
        (search-forward "label{lem")
        (let ((expected (save-excursion (search-forward " lem:b,") (- (point) 6)))
              (next (save-excursion (search-forward "ref{lem:b}") (- (point) 6))))
          (unwind-protect
              (progn
                (reftex-view-crossref)
                (should (= (overlay-start (aref reftex-highlight-overlays 0)) expected))
                (reftex-view-crossref)
                (should (= (overlay-start (aref reftex-highlight-overlays 0)) next)))
            (reftex-highlight-shall-die)))
        (prettytex-latex-appearance-mode -1)
        (should (eq reftex-find-reference-format original))
        (setq-local reftex-find-reference-format "custom")
        (prettytex-latex-appearance-mode 1)
        (should (equal reftex-find-reference-format "custom"))
        (prettytex-latex-appearance-mode -1)
        (should (equal reftex-find-reference-format "custom"))))))

(provide 'statements-test)
;;; statements-test.el ends here
