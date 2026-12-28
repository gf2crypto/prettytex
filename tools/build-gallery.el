;;; build-gallery.el --- Rebuild bundled SVG samples in a clean batch Emacs -*- lexical-binding: t; -*-

;; Run from the repository root with emacs -Q --batch -L . -l tools/build-gallery.el
(require 'prettytex-gallery)
(unless noninteractive (error "Run the gallery build in a separate batch Emacs"))
(let* ((dest prettytex-gallery--directory)
       (work (expand-file-name ".checks/" default-directory)))
  (make-directory work t)
  (make-directory dest t)
  (let ((default-directory (file-name-as-directory
                            (make-temp-file (expand-file-name "gallery." work) t))))
    (with-temp-file "samples.tex"
      (insert "\\documentclass[10pt]{article}\n\\usepackage{amsmath,amssymb}\n"
              "\\pagestyle{empty}\n\\begin{document}\n")
      (dolist (sample prettytex-gallery--samples)
        (insert "\\noindent$" (if (nth 3 sample) "\\displaystyle " "")
                (nth 2 sample) "$\\newpage\n"))
      (insert "\\end{document}\n"))
    (dolist (args '(("latex" "-no-shell-escape" "-no-parse-first-line"
                     "-halt-on-error" "-interaction=nonstopmode" "samples.tex")
                    ("dvisvgm" "--no-fonts" "--exact" "--bbox=0.8pt" "--page=1-"
                     "--output=%p.svg" "samples.dvi")))
      (let ((command (prettytex--timed-command 30 args)))
        (unless (zerop (apply #'call-process (car command) nil t nil (cdr command)))
          (error "Gallery build failed in %s" default-directory))))
    (let ((files (sort (directory-files default-directory nil "\\.svg\\'") #'string-version-lessp)))
      (unless (= (length files) (length prettytex-gallery--samples))
        (error "Unexpected SVG count in %s" default-directory))
      (cl-mapc (lambda (file sample)
                 (copy-file file (expand-file-name (concat (car sample) ".svg") dest) t))
               files prettytex-gallery--samples))))

;;; build-gallery.el ends here
