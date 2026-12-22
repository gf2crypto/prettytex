;;; cu-test.el --- Synthetic Central University projects -*- lexical-binding: t; -*-

(require 'structure-test)

(defun prettytex-test-cu-files ()
  "Provide only the declaration shapes, not a copy of the template."
  (prettytex-test--write "header_Done/header_full.tex"
    (concat "\\input{header_Done/operators}\n\\input{header_Done/boxes}\n"
            "\\input{header_Done/brief_blocks}\n\\input{header_Done/lists}\n"))
  (prettytex-test--write "header_Done/operators.tex"
    "\\IfFileExists{./custom.tex}{\\input{./custom.tex}}{}\n")
  (prettytex-test--write "header_Done/brief_blocks.tex"
    "\\NewDocumentEnvironment{asideblock}{m}{#1}{}\n")
  (prettytex-test--write "header_Done/lists.tex"
    "\\newlist{numdot}{enumerate}{2}\n")
  (prettytex-test--write "header_Done/boxes.tex"
    (concat
     (mapconcat (lambda (name)
                  (format "\\NewDocumentEnvironment{%s}{O{} O{} O{}}{}{}\n" name))
                '("Th" "Def" "Lem" "Prop" "Con" "Ex" "Term" "Pb") "")
     "\\NewDocumentEnvironment{Note}{O{} O{num}}{}{}\n"
     "\\NewDocumentEnvironment{Proof}{O{}}{}{}\n"
     "\\NewDocumentEnvironment{Sol}{O{}}{}{}\n"
     "\\NewDocumentEnvironment{Q}{O{}}{}{}\n")))

(defun prettytex-test-cu-doc (name body)
  (prettytex-test--write name
    (concat "\\documentclass{article}\n\\input{header_Done/header_full}\n"
            "\\begin{document}\n" body "\n\\end{document}\n")))

(ert-deftest prettytex-cu-headings-and-lists ()
  (prettytex-test-project
    (prettytex-test-cu-files)
    (prettytex-test-cu-doc "main.tex"
      (concat "\\begin{asideblock}{Контекст}Body.\\end{asideblock}\n"
              "\\begin{Th}[][][num]\\label{th:a}Text.\\end{Th}\n"
              "\\begin{Proof}[twolines]Proof.\\end{Proof}\n"
              "\\begin{Pb}[wide][red, blue][num]\n  \\label{pb:a}\n"
              "\\begin{numdot}\n\\item First.\n\\begin{numdot}\n\\item Inner.\n"
              "\\end{numdot}\n\\item Last.\\end{numdot}\n\\end{Pb}\n"
              "\\begin{Sol}[oneline]Done.\\qed\\end{Sol}\n"
              "See \\ref{th:a} and \\ref{pb:a}."))
    (prettytex-test--write "main.aux"
      (concat "\\newlabel{th:a}{{5}{1}{}{theoremcount.5}{}}\n"
              "\\newlabel{pb:a}{{3}{1}{}{pbcount.2.3}{}}\n"))
    (with-current-buffer (prettytex-test--open "main.tex")
      (let ((text (buffer-string)) (tick (buffer-chars-modified-tick)) (undo buffer-undo-list)
            (prettytex-latex-item-markers '(("enumerate" . "‣"))))
        (prettytex-latex-appearance-mode 1)
        (should (prettytex-cu-p (point-max)))
        (should-not (assq 'missing prettytex-build-diagnostics))
        (should (equal (prettytex-test-markup "asideblock") '("Контекст" "")))
        (should (equal (prettytex-test-markup "Th") '("Теорема 5." "")))
        (should (equal (prettytex-test-markup "Proof") '("Доказательство." "□")))
        (should (equal (prettytex-test-markup "Pb") '("Задача 3." "")))
        (should (equal (prettytex-test-markup "Sol") '("Решение." "")))
        (should (equal (prettytex-test-markup "numdot") '("" "" "" "")))
        (should (equal (prettytex-test-markup "item") '("‣" "‣" "‣")))
        (should (equal (prettytex-test-markup 'ref) '("5" "3")))
        (should (equal (prettytex-test-markup 'label) '(" ‹th:a›" "")))
        (goto-char 1)
        (search-forward "[wide]")
        (prettytex--structure-move)
        (should (equal (car (prettytex-test-markup "Pb"))
                       "\\begin{Pb}[wide][red, blue][num]"))
        (goto-char 1)
        (prettytex--structure-move)
        (prettytex-set-display 'source)
        (should-not (prettytex-test-markers))
        (prettytex-set-display 'pretty)
        (should (equal (car (prettytex-test-markup "Pb")) "Задача 3."))
        (prettytex-disable)
        (should-not (prettytex-cu-p (point-max)))
        (should-not (prettytex-test-markers))
        (should (equal text (buffer-string)))
        (should (= tick (buffer-chars-modified-tick)))
        (should (eq undo buffer-undo-list))
        (should-not (buffer-modified-p))))))

(ert-deftest prettytex-cu-numbering-is-per-use ()
  (prettytex-test-project
    (prettytex-test-cu-files)
    (prettytex-test-cu-doc "main.tex"
      (concat "\\begin{Note}\\label{a}Default.\\end{Note}\n"
              "\\begin{Note}[wide][]\\label{b}Off.\\end{Note}\n"
              "\\begin{Note}[][num]\\label{c}On.\\end{Note}\n"
              "\\begin{Th}\\label{d}Off.\\end{Th}\n"
              "\\begin{Th}[][][num]\\label{e}Other counter.\\end{Th}\n"
              "\\begin{Q}[num]\\label{f}Question.\\end{Q}\n"
              "\\begin{Th}[wide][][num]Missing label.\\end{Th}"))
    (prettytex-test--write "main.aux"
      (concat "\\newlabel{a}{{3}{1}{}{notecount.3}{}}\n"
              "\\newlabel{b}{{3}{1}{}{notecount.3}{}}\n"
              "\\newlabel{c}{{4}{1}{}{notecount.4}{}}\n"
              "\\newlabel{d}{{2}{1}{}{theoremcount.2}{}}\n"
              "\\newlabel{e}{{5}{1}{}{section.5}{}}\n"
              "\\newlabel{f}{{8}{2}{}{questioncount.8}{}}\n"))
    (with-current-buffer (prettytex-test--open "main.tex")
      (prettytex-latex-appearance-mode 1)
      (should (equal (prettytex-test-markup "Note")
                     '("Замечание 3." "" "Замечание." "" "Замечание 4." "")))
      (should (equal (prettytex-test-markup "Th")
                     '("Теорема." "" "Теорема." "" "Теорема." "")))
      (should (equal (prettytex-test-markup "Q") '("Вопрос 8." ""))))))

(ert-deftest prettytex-cu-ambiguous-and-selected-master ()
  (prettytex-test-project
    (prettytex-test-cu-files)
    (prettytex-test--write "part.tex"
      "Text.\n\\begin{Th}[][][num]\\label{test}A.\\end{Th}\nSee \\ref{test}.\n")
    (prettytex-test-cu-doc "week.tex" "\\input{part}")
    (prettytex-test-cu-doc "all.tex" "\\input{part}")
    (prettytex-test--write "other.tex" "\\documentclass{article}\\begin{document}\\input{part}")
    (prettytex-test--write "week.aux" "\\newlabel{test}{{2}{1}{}{theoremcount.2}{}}\n")
    (prettytex-test--write "all.aux" "\\newlabel{test}{{5}{8}{}{theoremcount.5}{}}\n")
    (with-current-buffer (prettytex-test--open "part.tex")
      (prettytex-latex-appearance-mode 1)
      (should-not (prettytex-cu-p))
      (should-not (prettytex-test-markup "Th"))
      (dolist (choice '(("week" "2") ("all" "5")))
        (prettytex-select-master (car choice))
        (should (prettytex-cu-p))
        (should (equal (prettytex-test-markup "Th")
                       (list (concat "Теорема " (cadr choice) ".") "")))
        (should (equal (prettytex-test-markup 'ref) (cdr choice))))
      (prettytex-select-master "other")
      (should-not (prettytex-cu-p))
      (should-not (prettytex-test-markup "Th"))
      (should-not (prettytex-test-markup 'ref)))))

(ert-deftest prettytex-cu-unknown-options-and-unrelated-class ()
  (prettytex-test-project
    (prettytex-test-cu-files)
    (prettytex-test-cu-doc "cu.tex"
      (concat "\\begin{Th}[Other title]Text.\\end{Th}\n"
              "\\begin{Th}[][][nu Text.\\end{Th}\n"
              "\\begin{Th}[][][num][extra]Text.\\end{Th}\n"
              "\\verb|\\begin{Th}[][][num]Text.\\end{Th}|\n"
              "\\begin{verbatim}\n\\begin{Pb}[][][num]Text.\\end{Pb}\n\\end{verbatim}"))
    (prettytex-test--write "article.tex"
      (concat "\\documentclass{article}\n% \\input{header_Done/header_full}\n"
              "\\newtheorem{Th}{Lemma}\\begin{document}\n"
              "\\begin{Th}[Name]Text.\\end{Th}\n"
              "\\begin{numdot}\\item X.\\end{numdot}\\end{document}"))
    (with-current-buffer (prettytex-test--open "cu.tex")
      (prettytex-latex-appearance-mode 1)
      (should-not (prettytex-test-markup "Th"))
      (should-not (prettytex-test-markup "Pb")))
    (with-current-buffer (prettytex-test--open "article.tex")
      (prettytex-latex-appearance-mode 1)
      (should-not (prettytex-cu-p (point-max)))
      (should (equal (prettytex-test-markup "Th") '("Lemma (Name)." "")))
      (should-not (prettytex-test-markup "numdot"))
      (should-not (prettytex-test-markup "item")))))

(ert-deftest prettytex-cu-optional-input-and-explicit-rules ()
  (prettytex-test-project
    (prettytex-test-cu-files)
    (prettytex-test-cu-doc "main.tex"
      "\\begin{Th}[][][num]\\label{x}Body.\\end{Th}\n$\\LocalSymbol$")
    (prettytex-test--write "main.aux" "\\newlabel{x}{{7}{1}{}{theoremcount.7}{}}\n")
    (let ((prettytex-environment-rules '(("Th" :title "Факт"))))
      (with-current-buffer (prettytex-test--open "main.tex")
        (prettytex-latex-appearance-mode 1)
        (should (equal (prettytex-test-markup "Th") '("Факт 7." "")))
        (prettytex-test--write "custom.tex" "\\def\\LocalSymbol{X}")
        (prettytex--check-files (current-buffer))
        (should (equal (prettytex-test--strings (current-buffer)) '("X")))
        (prettytex-test--write "custom.tex" "\\input{required}")
        (prettytex--check-files (current-buffer))
        (should (assq 'missing prettytex-build-diagnostics))
        (should (equal (prettytex-test-markup "Th") '("Факт." "")))))))

(ert-deftest prettytex-cu-edit-options-and-follow ()
  (prettytex-test-project
    (prettytex-test-cu-files)
    (prettytex-test-cu-doc "main.tex"
      "\\begin{Th}[][][num]\\label{result}Text.\\end{Th}\nSee \\ref{result}.\n")
    (prettytex-test--write "main.aux" "\\newlabel{result}{{2}{1}{}{theoremcount.2}{}}\n")
    (save-window-excursion
      (switch-to-buffer (prettytex-test--open "main.tex"))
      (prettytex-latex-appearance-mode 1)
      (let ((prettytex-show-previous-numbers t))
        (should (equal (prettytex-test-markup 'ref) '("2")))
        (goto-char 1)
        (search-forward "\\ref{")
        (prettytex--structure-move)
        (call-interactively #'prettytex-follow-reference)
        (should (looking-at-p (regexp-quote "\\label{result}")))
        (xref-go-back)
        (search-backward "num]")
        (delete-char 3)
        (goto-char 1)
        (prettytex--structure-move)
        (should (equal (prettytex-test-markup "Th") '("Теорема." "")))
        (search-forward "\\begin{Th}[][][")
        (insert "num")
        (goto-char 1)
        (prettytex--structure-move)
        (should (equal (car (prettytex-test-markup "Th")) "Теорема ↺2."))
        (should (equal (prettytex-test-markup 'ref) '("↺2")))))))

(ert-deftest prettytex-cu-local-declarations-and-missing-aux ()
  (prettytex-test-project
    (prettytex-test-cu-files)
    (prettytex-test-cu-doc "main.tex"
      (concat "\\begin{Prop}[][][num]\\label{x}Body.\\end{Prop}\n"
              "\\begingroup\\renewenvironment{Prop}{\\textbf{Local.}}{}\n"
              "\\begin{Prop}Body.\\end{Prop}\\endgroup\n"
              "\\begin{Prop}[wide][][num]Body.\\end{Prop}\n"
              "See \\ref{x}.\n"))
    (with-current-buffer (prettytex-test--open "main.tex")
      (prettytex-latex-appearance-mode 1)
      (should (equal (prettytex-test-markup "Prop")
                     '("Утверждение." "" "Local." "" "Утверждение." "")))
      (should-not (prettytex-test-markup 'ref)))))

(provide 'cu-test)
;;; cu-test.el ends here
