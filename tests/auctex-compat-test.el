;;; auctex-compat-test.el --- Characterize AUCTeX before adapter work -*- lexical-binding: t; -*-

(require 'ert)
(require 'cl-lib)

;; Keep these probes optional even when the suite runs without AUCTeX.
(defmacro prettytex-test-with-latex (text &rest body)
  (declare (indent 1))
  `(progn
     (skip-unless (locate-library "tex"))
     (require 'tex)
     (require 'latex)
     (require 'texmathp)
     (with-temp-buffer
       (insert ,text)
       (LaTeX-mode)
       (font-lock-ensure)
       (goto-char (point-min))
       ,@body)))

(ert-deftest prettytex-auctex-math-context ()
  (prettytex-test-with-latex "\\$5 \\\\$x$"
    (should (TeX-escaped-p (1- (search-forward "$"))))
    (should-not (TeX-escaped-p (1- (search-forward "$")))))
  ;; These are observations about texmathp, including false positives
  ;; and false negatives.  They are not the desired prettytex output.
  (pcase-dolist (`(,source ,opener ,comment ,verbatim)
                 '(("Cost \\$5 and $XX$." "$" nil nil)
                   ("$$XX$$" "$$" nil nil)
                   ("\\(XX\\)" "\\(" nil nil)
                   ("\\[XX\\]" "\\[" nil nil)
                   ("$x_{i_{XX}}$" "$" nil nil)
                   ("% $XX$\n" "$" t nil)
                   ("\\verb|$XX$|" nil nil t)
                   ("\\begin{verbatim}\n$XX$\n\\end{verbatim}" nil nil t)
                   ("\\newcommand{\\foo}{$XX$}" "$" nil nil)
                   ("$XX" "$" nil nil)
                   ("% $\n$XX$" nil nil nil)
                   ("\\verb|$| $XX$" nil nil nil)))
    (ert-info (source)
      (prettytex-test-with-latex source
        (search-forward "XX")
        (backward-char)
        (should (eq (and (TeX-in-comment) t) comment))
        (should (eq (and (TeX-verbatim-p) t) verbatim))
        (should (equal (and (texmathp) (car texmathp-why)) opener))
        (when opener
          (should (= (cdr texmathp-why) (search-backward opener))))))))

(ert-deftest prettytex-auctex-balanced-regions ()
  (prettytex-test-with-latex "$x_{i_{j}}$"
    (search-forward "{")
    (should (= (TeX-find-closing-brace) (1- (point-max))))
    (should-not (TeX-find-closing-brace 1 (- (point-max) 2))))
  (prettytex-test-with-latex
      "\\begin{equation}a=\\begin{aligned}x\\end{aligned}\\end{equation}"
    (search-forward "a=")
    (let ((outer (point)))
      (search-forward "x")
      (should (equal (LaTeX-current-environment) "aligned"))
      (LaTeX-find-matching-end)
      (should (looking-at-p (regexp-quote "\\end{equation}")))
      (goto-char outer)
      (LaTeX-find-matching-end)
      (should (eobp))))
  (prettytex-test-with-latex "\\begin{align}x\\end{equation}"
    (search-forward "x")
    (should (equal (LaTeX-current-environment) "align"))
    ;; AUCTeX matches by depth even though the names differ.
    (LaTeX-find-matching-end)
    (should (eobp))))

(ert-deftest prettytex-auctex-display-owners ()
  (prettytex-test-with-latex "A $\\alpha+x_i$ B"
    (require 'tex-fold)
    (goto-char (point-max))
    (TeX-fold-mode 1)
    (setq-local prettify-symbols-alist '(("\\alpha" . ?α)))
    (prettify-symbols-mode 1)
    (font-lock-ensure)
    (let ((alpha (save-excursion (search-backward "\\alpha")))
          (index (save-excursion (search-backward "i"))))
      (should (eq TeX-install-font-lock 'font-latex-setup))
      (should (memq 'font-latex-subscript-face (get-text-property index 'face)))
      (should (eq (car-safe (get-text-property index 'display)) 'raise))
      (should (get-text-property alpha 'composition))
      (should-not (get-char-property alpha 'TeX-fold-type))
      (TeX-fold-region (point-min) (point-max))
      (should (eq (get-char-property alpha 'TeX-fold-type) 'math))
      (should (eq (get-char-property alpha 'category) 'TeX-fold))
      (should (equal (get-char-property alpha 'display) "α")))))

(ert-deftest prettytex-auctex-master-fallback ()
  (prettytex-test-with-latex "Shared text"
    (require 'reftex)
    (setq buffer-file-name (expand-file-name "examples/singleton/shared/bound.tex")
          default-directory (file-name-directory buffer-file-name))
    (setq-local TeX-transient-master nil)
    (dolist (master '(nil dwim shared t))
      (setq-local TeX-master master)
      (should (equal (TeX-master-file "tex" nil nil) "bound.tex"))
      (should (equal (reftex-TeX-master-file) buffer-file-name))
      (should (eq TeX-master master)))
    (setq-local TeX-master 'shared)
    (setq-local TeX-transient-master "../article")
    (should (equal (TeX-master-file "tex" nil nil) "../article.tex"))
    (should (equal TeX-master "../article"))
    (should (file-equal-p (reftex-TeX-master-file) "../article.tex"))
    (setq-local TeX-master "bound")
    (should (equal (TeX-master-file "tex" nil nil) "bound.tex"))
    (should (eq TeX-master t))))

(ert-deftest prettytex-auctex-preview-selection ()
  (prettytex-test-with-latex "A $x$ and $y$"
    (require 'preview)
    (setq-local TeX-master t)
    (setq-local TeX-current-process-region-p nil)
    (setq-local preview-current-region nil)
    (message "AUCTeX %s, preview-auto library %S, preview-auto-mode %S"
             AUCTeX-version (locate-library "preview-auto") (fboundp 'preview-auto-mode))
    (let (regions commands)
      ;; Exercise region selection and expansion, without files or a TeX process.
      (cl-letf (((symbol-function 'preview--counter-information) (lambda (_) ""))
                ((symbol-function 'TeX-region-create)
                 (lambda (_file text &rest _) (push text regions)))
                ((symbol-function 'preview-generate-preview)
                 (lambda (_file command) (push command commands))))
        (preview-region 3 6)
        (should (equal regions '("$x$")))
        (should (equal preview-current-region '(3 . 6)))
        (should (length= commands 1))
        (should (stringp (car commands)))
        (message "Explicit -no-shell-escape in preview command: %S"
                 (and (string-match-p "-no-shell-escape" (car commands)) t))))))

(provide 'auctex-compat-test)
;;; auctex-compat-test.el ends here
