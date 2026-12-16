;;; prettytex-init.el --- Opt in to Pretty in Org and AUCTeX -*- lexical-binding: t; -*-

;; In a clean Emacs, load this file before opening the first document.
(when (and (featurep 'org-pretty-math-registry) (not (featurep 'prettytex-registry)))
  (user-error "Restart Emacs without the old org-pretty-math before loading PrettyTeX"))

(let ((root (expand-file-name "../" (file-name-directory (or load-file-name buffer-file-name)))))
  (add-to-list 'load-path root)
  (require 'prettytex)
  (prettytex-reload-commands (expand-file-name "prettytex-user.el" root)))

(defun prettytex-example-org-setup ()
  "Skip temporary buffers created by the Org exporter."
  (unless (bound-and-true-p org-export-current-backend)
    (prettytex-org-mode 1)))

(add-hook 'org-mode-hook #'prettytex-example-org-setup 90)
(add-hook 'LaTeX-mode-hook #'prettytex-latex-mode 90)

;;; prettytex-init.el ends here
