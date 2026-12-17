;;; try-numbers.el --- Read the saved labels of an example without TeX -*- lexical-binding: t; -*-

;; M-x load-file on this file opens a new disposable copy.
(require 'tex)
(require 'latex)

(let* ((here (file-name-directory load-file-name))
       (root (expand-file-name "../" here))
       (parent (expand-file-name ".checks/" root))
       (source (expand-file-name "environments.tex" here))
       (enable-local-eval nil)
       (enable-local-variables :safe)
       (enable-dir-local-variables nil))
  (add-to-list 'load-path root)
  (require 'prettytex)
  (make-directory parent t)
  (let* ((dir (make-temp-file (expand-file-name "numbers-" parent) t))
         (copy (expand-file-name "environments.tex" dir)))
    (copy-file source copy)
    ;; Only use the four literal records from the verified PDF build for
    ;; the exact source that produced them, never for a user's document.
    (unless (equal (with-temp-buffer
                     (insert-file-contents copy)
                     (secure-hash 'sha256 (current-buffer)))
                   "3719e85e7c62dab46b5d90e1361566a69a390fe534b2e75881633d52f67c1337")
      (user-error "The example has changed since its labels were saved"))
    (with-temp-file (expand-file-name "environments.aux" dir)
      (insert "\\newlabel{st:bit}{{1.1}{1}{}{statement.1.1}{}}\n"
              "\\newlabel{as:sum}{{1.2}{1}{}{statement.1.2}{}}\n"
              "\\newlabel{task:count}{{1.3}{1}{}{statement.1.3}{}}\n"
              "\\newlabel{ex:complement}{{1.4}{1}{}{statement.1.4}{}}\n"))
    (find-file copy)
    (unless (derived-mode-p 'LaTeX-mode) (LaTeX-mode))
    (setq-local prettytex-auto-preview nil
                prettytex-latex-default-display 'pretty
                prettytex-setup-appearance '(latex)
                prettytex-latex-appearance-features (copy-sequence prettytex--latex-full-features))
    (goto-char (point-min))
    (search-forward "\\begin{document}")
    (forward-line 2)
    (prettytex-setup)))

;;; try-numbers.el ends here
