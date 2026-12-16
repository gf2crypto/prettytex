;;; prettytex-init.el --- Opt in to Pretty in Org and AUCTeX -*- lexical-binding: t; -*-

;; In a clean Emacs, load this file before opening the first document.
(let ((root (expand-file-name "../" (file-name-directory (or load-file-name buffer-file-name)))))
  (add-to-list 'load-path root)
  (require 'prettytex)
  (prettytex-reload-commands (expand-file-name "prettytex-user.el" root)))

(add-hook 'org-mode-hook #'prettytex-org-mode 90)
(add-hook 'LaTeX-mode-hook #'prettytex-latex-mode 90)

;;; prettytex-init.el ends here
