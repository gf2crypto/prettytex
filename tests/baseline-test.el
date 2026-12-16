;;; baseline-test.el --- Frozen Org math results before extraction -*- lexical-binding: t; -*-

(require 'registry-test)

(defconst prettytex-test-baseline
  '((nil "\\epsilon\\ne\\varepsilon"
     ((symbol "ϵ") (symbol "≠") (symbol "ε"))
     "ϵ≠ε" "ϵ≠ε" nil)
    (nil "\\mathbb{F}_{q^m}"
     ((alphabet "mathbb" ((variable "F"))) (script 95 ((variable "q") (script 94 ((variable "m"))))))
     "𝔽_{q^{m}}" "𝔽qm" ((1 raise -0.22) (2 raise 0.08000000000000004)))
    (nil "a_{i,j}^{(s)}"
     ((variable "a") (script 95 ((variable "i") (literal ",") (variable "j"))) (script 94 ((literal "(") (variable "s") (literal ")"))))
     "a_{i,j}^{(s)}" "ai,j(s)" ((1 raise -0.22) (2 raise -0.22) (3 raise -0.22) (4 raise 0.4) (5 raise 0.4) (6 raise 0.4)))
    (nil "\\matr{G}_{\\str{pub}}"
     ((group "matr" ((alphabet "symbfit" ((group "" ((variable "G")))))))
      (script 95 ((group "str" ((alphabet "symup" ((group "" ((variable "p")
                                                            (variable "u")
                                                            (variable "b"))))))))))
     "𝑮_{pub}" "𝑮pub" ((1 raise -0.22) (2 raise -0.22) (3 raise -0.22)))
    (nil "\\vect{\\alpha}"
     ((group "vect" ((alphabet "symbfit" ((group "" ((symbol "α"))))))))
     "𝜶" "𝜶" nil)
    (article "\\wt(x)"
     ((group "wt" ((operator "wt"))) (literal "(") (variable "x") (literal ")"))
     "wt(x)" "wt(x)" nil)
    (coding-slides "\\wt{x}"
     ((group "wt" ((operator "wt") (literal "(") (group "" ((variable "x"))) (literal ")"))))
     "wt(x)" "wt(x)" nil)
    (coding-slides "\\gf"
     ((group "gf" ((alphabet "mathbb" ((variable "F"))) (script 95 ((group "" ((literal "2"))))))))
     "𝔽_{2}" "𝔽2" ((1 raise -0.22)))
    (nil "\\frac{a+b}{c}"
     ((fraction "frac" ((variable "a") (literal "+") (variable "b")) ((variable "c"))))
     "(a+b)/c" "(a+b)/c" nil)
    (nil "\\sqrt{x^2+y^2}"
     ((root "sqrt" ((variable "x") (script 94 ((literal "2"))) (literal "+") (variable "y") (script 94 ((literal "2")))) nil))
     "√(x^{2}+y^{2})" "√x2+y2" ((2 raise 0.4) (5 raise 0.4)))
    (nil "\\begin{pmatrix}1&2\\\\3&4\\end{pmatrix}"
     ((grid-expression nil ((grid "pmatrix" ((((literal "1")) ((literal "2"))) (((literal "3")) ((literal "4")))) nil))))
     "⎛1 2⎞\n⎝3 4⎠" "⎛1 2⎞\n⎝3 4⎠" nil)
    (nil "\\begin{aligned}x&=1\\\\y&=2\\end{aligned}"
     ((rows t ((((variable "x")) ((literal "=") (literal "1"))) (((variable "y")) ((literal "=") (literal "2"))))))
     "x=1\ny=2" "x=1\ny=2" nil)
    (nil "\\unknown{x}"
     nil
     nil nil nil)
    (nil "x^{q"
     nil
     nil nil nil))
  "Profile, source, parse tree, terminal text, graphical text and display offsets.
Recorded before extracting the shared engine.  A nil result leaves source visible.")

(ert-deftest prettytex-org-math-baseline ()
  (opm-test-with-registry
    (let ((org-pretty-math-auto-profile-function nil)
          (org-pretty-math-preview-template-function nil)
          (org-pretty-math-colors (copy-tree org-pretty-math-colors)))
      (org-pretty-math-reload-commands (locate-library "org-pretty-math-user.el"))
      (cl-letf (((symbol-function 'char-displayable-p) (lambda (_) t)))
        (pcase-dolist (`(,profile ,body ,tree ,terminal ,graphical ,offsets)
                       prettytex-test-baseline)
          (ert-info ((format "%S: %s" profile body))
            (org-pretty-math-select-preamble profile)
            (let* ((parsed (org-pretty-math--parse body))
                   (gui (org-pretty-math--render parsed t)))
              (should (equal parsed tree))
              (should (equal (org-pretty-math--render parsed) terminal))
              (should (equal gui graphical))
              (should (equal (cl-loop for i below (length gui)
                                      for display = (get-text-property i 'display gui)
                                      when display collect (cons i display))
                             offsets)))))))))

(provide 'baseline-test)
;;; baseline-test.el ends here
