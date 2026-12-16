;;; export-singleton.el --- Reproduce the synthetic LaTeX examples -*- lexical-binding: t; -*-

(require 'ox-latex)

(defun prettytex-export-singleton (&optional write)
  "Check both reference exports.  With WRITE, replace them."
  (let* ((dir (expand-file-name "../examples/singleton/"
                                (file-name-directory (locate-library "export-singleton"))))
         (org-export-use-babel nil)
         (org-export-time-stamp-file nil)
         (org-latex-prefer-user-labels t)
         (org-latex-default-packages-alist nil)
         (org-latex-packages-alist nil)
         (org-latex-hyperref-template nil)
         (org-latex-with-hyperref nil)
         (org-latex-title-command "\\maketitle")
         (org-export-allow-bind-keywords nil)
         (enable-local-variables nil)
         (enable-local-eval nil))
    (dolist (part '(nil t))
      (let* ((source (expand-file-name (if part "bound.org" "singleton.org") dir))
             (out (expand-file-name (if part "shared/bound.tex" "singleton.tex") dir))
             (tex (with-temp-buffer
                    (setq default-directory dir buffer-file-name source)
                    (insert-file-contents source)
                    (org-mode)
                    (org-export-as 'latex nil nil part)))
             (expected (concat (string-trim-right tex)
                               "\n\n% Local " "Variables:\n% TeX-master: "
                               (if part "shared" "t") "\n% End:\n")))
        (if write
            (progn
              (make-directory (file-name-directory out) t)
              (with-temp-file out (insert expected)))
          (unless (and (file-readable-p out)
                       (equal expected (with-temp-buffer
                                         (insert-file-contents out)
                                         (buffer-string))))
            (error "Outdated LaTeX export: %s" out)))
        (message "%s %s" (if write "Wrote" "Verified") out)))))

(provide 'export-singleton)
;;; export-singleton.el ends here
