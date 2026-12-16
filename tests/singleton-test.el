;;; singleton-test.el --- Check the synthetic project inputs -*- lexical-binding: t; -*-

(require 'ert)
(require 'export-singleton)

(ert-deftest prettytex-singleton-exports ()
  (prettytex-export-singleton))

(ert-deftest prettytex-singleton-masters ()
  "Read the local variables as AUCTeX does, without querying or visiting files."
  (skip-unless (locate-library "tex"))
  (require 'tex)
  (let ((root (expand-file-name "../examples/singleton/"
                                (file-name-directory (locate-library "export-singleton")))))
    (dolist (entry '(("singleton.tex" t "singleton.tex")
                     ("article.tex" t "article.tex")
                     ("notes.tex" t "notes.tex")
                     ("chapters/general.tex" "../article" "article.tex")
                     ("chapters/binary.tex" "../notes.tex" "notes.tex")
                     ("preamble/general.tex" "../article" "article.tex")
                     ("preamble/binary.tex" "../notes.tex" "notes.tex")
                     ("shared/bound.tex" shared nil)))
      (pcase-let ((`(,file ,master ,target) entry))
        (with-temp-buffer
          (setq buffer-file-name (expand-file-name file root)
                default-directory (file-name-directory buffer-file-name))
          (insert-file-contents buffer-file-name)
          (setq-local TeX-master nil)
          (let ((enable-local-variables :safe)
                (enable-local-eval nil)
                (enable-dir-local-variables nil))
            (hack-local-variables))
          (should (equal (buffer-local-value 'TeX-master (current-buffer)) master))
          (when target
            (should (file-equal-p (expand-file-name (TeX-master-file "tex" nil nil))
                                  (expand-file-name target root)))))))))

;;; singleton-test.el ends here
