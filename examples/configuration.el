;;; configuration.el --- Try PrettyTeX in one buffer -*- lexical-binding: t; -*-

;; Run from the repository with emacs -Q -l examples/configuration.el.
(let ((here (file-name-directory (or load-file-name buffer-file-name))))
  (add-to-list 'load-path (file-name-directory (directory-file-name here)))
  (require 'prettytex-org)
  (require 'prettytex-typography)
  (require 'prettytex-org-appearance)
  (prettytex-reload-commands
   (expand-file-name "../prettytex-user.el" here))
  (find-file (expand-file-name "typography-demo.org" here))
  (setq-local org-format-latex-options
              (plist-put (copy-sequence org-format-latex-options) :scale 2))
  (prettytex-org-mode 1)
  (prettytex-select-font-preset 'latex)
  (prettytex-org-appearance-mode 1))

;;; configuration.el ends here
