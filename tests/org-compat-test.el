;;; org-compat-test.el --- Check assumptions about installed Org -*- lexical-binding: t; -*-

(require 'ert)
(require 'org)
(require 'jit-lock)

(ert-deftest prettytex-org-bounds ()
  (with-temp-buffer
    (org-mode)
    (insert "A \\(x\\)  y\n\n$z$.\n")
    (goto-char 3)
    (let ((frag (org-element-context)))
      (should (eq (org-element-type frag) 'latex-fragment))
      (should (= (org-element-property :begin frag) 3))
      (should (= (- (org-element-property :end frag)
                    (org-element-property :post-blank frag)) 8)))
    (goto-char 13)
    (should (equal (org-element-property :value (org-element-context)) "$z$"))))

(ert-deftest prettytex-org-non-math-contexts ()
  (with-temp-buffer
    (org-mode)
    (insert "#+LATEX_HEADER: \\(x\\)\n\n=\\(x\\)=\n\n"
            "#+begin_src text\n\\(x\\)\n#+end_src\n\n"
            "#+begin_example\n\\(x\\)\n#+end_example\n\n"
            "\\begin{align}\nx=1\n\\end{align}\n")
    (goto-char 1)
    (dolist (type '(keyword verbatim src-block example-block latex-environment))
      (search-forward (if (eq type 'latex-environment) "begin{" "\\("))
      (should (eq type (org-element-type (org-element-context)))))))

(ert-deftest prettytex-jit-lock-local-registration ()
  (with-temp-buffer
    (org-mode)
    (insert "a \\(x\\) b\n")
    (let* (called
           (callback (lambda (beg end) (setq called (cons beg end)) nil)))
      (unwind-protect
          (progn
            (jit-lock-register callback)
            (jit-lock-fontify-now (point-min) (point-max))
            (should (equal called (cons 1 (point-max)))))
        (jit-lock-unregister callback))
      (should-not (memq callback jit-lock-functions)))))

(ert-deftest prettytex-entity-math-field ()
  (let ((entry (org-entity-get "alpha")))
    (should (nth 2 entry))
    (should (equal (nth 6 entry) "α"))))

(provide 'org-compat-test)
;;; org-compat-test.el ends here
