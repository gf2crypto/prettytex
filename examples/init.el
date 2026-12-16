;;; init.el --- Opt-in integration for an existing Emacs -*- lexical-binding: t; -*-

;; Replacement for the old org-pretty-math/examples/init.el in a fresh Emacs.
(when (and (featurep 'org-pretty-math-registry) (not (featurep 'prettytex-registry)))
  (user-error "Restart Emacs without the old org-pretty-math before loading PrettyTeX"))

(defvar prettytex-example-rules-file nil
  "Absolute path to a trusted replacement for the bundled personal rules.")

(let ((root (expand-file-name "../" (file-name-directory (or load-file-name buffer-file-name)))))
  (add-to-list 'load-path root)
  (require 'org-pretty-math)
  (require 'org-pretty-math-typography)
  (require 'org-pretty-math-appearance)
  (prettytex-reload-commands
   (or prettytex-example-rules-file (expand-file-name "prettytex-user.el" root))))

(defcustom org-pretty-math-default-display 'hybrid
  "Math display selected by `my/org-pretty-math-setup'.
Hybrid requires explicit trust for previews in each buffer."
  :group 'org-pretty-math
  :type '(choice (const hybrid) (const pretty) (const source)))

(defcustom org-pretty-math-default-profile 'minimal
  "Initial typography profile selected by `my/org-pretty-math-setup'."
  :group 'org-pretty-math-typography
  :type '(choice (const minimal) (const classic) (const paper) (const book) (const reading)
                 (symbol :tag "User profile")))

(defun my/org-pretty-math-setup ()
  "Apply the configured math display and keep any active typography profile."
  (interactive)
  ;; Org also runs mode hooks in temporary buffers when expanding INCLUDE.
  (unless (bound-and-true-p org-export-current-backend)
    (org-pretty-math-set-display org-pretty-math-default-display)
    (unless org-pretty-math-typography-mode
      (org-pretty-math-select-profile org-pretty-math-default-profile))
    (unless org-pretty-math-appearance-mode
      (org-pretty-math-appearance-mode 1))))

(add-hook 'org-mode-hook #'my/org-pretty-math-setup 90)
(add-hook 'LaTeX-mode-hook #'prettytex-latex-mode 90)

;;; init.el ends here
