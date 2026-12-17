;;; init.el --- Full PrettyTeX setup for Org and AUCTeX -*- lexical-binding: t; -*-

(defvar prettytex-example-rules-file nil
  "Absolute path to a trusted replacement for the bundled personal rules.")

(let ((root (expand-file-name "../" (file-name-directory (or load-file-name buffer-file-name)))))
  (add-to-list 'load-path root)
  (require 'prettytex)
  (prettytex-reload-commands
   (or prettytex-example-rules-file (expand-file-name "prettytex-user.el" root))))

(add-hook 'org-mode-hook #'prettytex-setup 90)
(add-hook 'LaTeX-mode-hook #'prettytex-setup 90)

;;; init.el ends here
