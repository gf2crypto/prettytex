;;; core-test.el --- Exercise the engine independently of Org -*- lexical-binding: t; -*-

;; Run alone under -Q.  Loading the Org suite first could mask dependencies.
(require 'ert)
(require 'prettytex)

(ert-deftest prettytex-core-dependencies ()
  (should (featurep 'org-entities))
  (dolist (feature '(org org-element org-fold ox tex latex prettytex-org prettytex-org-auto))
    (should-not (featurep feature)))
  (should (equal (prettytex--render (prettytex--parse "\\alpha\\simeq\\epsilon\\ne\\varepsilon"))
                 "α≃ϵ≠ε"))
  (should-not (prettytex--parse "\\vect{x}"))
  (let ((prettytex--rules (make-hash-table :test #'equal))
        (prettytex--rules-changed-hook nil)
        (prettytex-auto-profile-function nil)
        (prettytex-colors nil))
    (load "prettytex-user" nil t)
    (should (equal (prettytex--render (prettytex--parse "\\vect{\\alpha}\\matr{G}"))
                   "𝜶𝑮"))
    (should-not (featurep 'org))
    (should-not (featurep 'tex))))

(ert-deftest prettytex-core-typography-dependencies ()
  (prettytex-define-font-preset 'core-test :text-font "Example")
  (should (featurep 'prettytex-typography))
  (dolist (feature '(org org-element ox tex latex prettytex-org prettytex-org-auto))
    (should-not (featurep feature))))

(ert-deftest prettytex-core-tex-declarations ()
  (should
   (equal
    (prettytex-tex-events
     (concat "% \\def\\skip{X}\n\\documentclass{article}\\RequirePackage{a,b}\n"
             "\\newcommand{\\field}[1][2]{\\mathbb{F}_{#1}}\\input{other}\n"
             "\\iffoo\\def\\skip{A}\\else\\def\\skip{B}\\fi\n"
             "\\DeclareMathOperator{\\wt}{wt}\\providecommand{\\x}{y}"))
    '((file "article" "cls") (file "a" "sty") (file "b" "sty")
      (rule "field" (macro 1 "\\mathbb{F}_{#1}" "2") nil)
      (file "other" "tex") (rule "wt" (macro 0 "\\operatorname{wt}" nil) nil)
      (rule "x" (macro 0 "y" nil) t)))))

(ert-deftest prettytex-core-independent-adapter ()
  (with-temp-buffer
    (insert "A @x@ and @\\unknown@.")
    (let ((prettytex-time-budget nil) offered)
      (prettytex-core-start
       (make-prettytex-adapter
        :regexp "@"
        :fragment (lambda (beg)
                    (when (looking-at "@\\([^@]+\\)@")
                      (make-prettytex-fragment
                       :beg beg :end (match-end 0) :kind 'inline
                       :source (match-string 0) :body (match-string 1))))
        :offer (lambda (fragment) (push (prettytex-fragment-source fragment) offered))))
      (should (equal (get-char-property 3 'display) "x"))
      (should-not offered)
      (goto-char 4)
      (prettytex--move)
      (should-not (get-char-property 3 'display))
      (insert "a")
      (goto-char (point-max))
      (prettytex--move)
      (should (equal (get-char-property 3 'display) "ax"))
      (prettytex-set-display 'hybrid)
      (should (equal offered '("@\\unknown@")))
      (prettytex-set-display 'source)
      (should-not (overlays-in 1 (point-max)))
      (prettytex-core-stop)
      (should-not prettytex--cache)
      (should-not (memq #'prettytex--move post-command-hook))
      (should-not (featurep 'org)))))

(ert-deftest prettytex-core-tex-candidate-boundaries ()
  (let* ((body (concat "\\inputExtra{wrong}\\definitely\\ignore\\% \\RequirePackage{ok}\n"
                       "\\\\input{escaped} \\\\% \\input{comment}\n"
                       "\\verb|\\input{code}|\\begin{verbatim}\\input{literal}\\end{verbatim}\n"
                       "Word \\(x_{24}\\in\\Kbench\\) \\{ \\}.\n"
                       "\\begingroup\\input{actual}\\endgroup\n"
                       "\\ifchoice\\input{conditional}\\fi\\LoadClassWithOptions{base}\n"
                       "{\\def\\local{L}}\\newtheorem*{claim}{Claim}\n"))
         (events (prettytex-tex-events body t)))
    (should (equal (mapcar #'cadr events)
                   '(file enter file leave file enter rule leave environment)))
    (should (equal (mapcar #'caddr (seq-filter (lambda (ev) (eq (cadr ev) 'file)) events))
                   '("ok" "actual" "base")))
    (should (= (caar (last events)) (1+ (string-search "\\newtheorem" body))))))

(provide 'core-test)
;;; core-test.el ends here
