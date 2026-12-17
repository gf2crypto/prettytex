;;; prettytex.el --- Math display for Emacs -*- lexical-binding: t; -*-

;; Package-Requires: ((emacs "29.1") (org "9.6"))
;; Version: 0.2.0

;;; Code:
(require 'prettytex-hybrid)
(autoload 'prettytex-org-mode "prettytex-org" nil t)
(autoload 'prettytex-toggle-preamble "prettytex-fold" nil t)
(autoload 'prettytex-register-environment "prettytex-environments")
(autoload 'prettytex-register-text-command "prettytex-environments")
(autoload 'prettytex-latex-appearance-mode "prettytex-latex-appearance" nil t)
(autoload 'prettytex-latex-mode "prettytex-latex" nil t)
(autoload 'prettytex-define-profile "prettytex-typography" nil nil)
(autoload 'prettytex-typography-mode "prettytex-typography" nil t)
(autoload 'prettytex-select-profile "prettytex-typography" nil t)
(autoload 'prettytex-toggle-reading "prettytex-typography" nil t)
(autoload 'prettytex-create-profile "prettytex-typography" nil t)
(autoload 'prettytex-edit-profile "prettytex-typography" nil t)
(autoload 'prettytex-save-profile "prettytex-typography" nil t)
(autoload 'prettytex-load-profile "prettytex-typography" nil t)
(autoload 'prettytex-set-text-font "prettytex-typography" nil t)
(autoload 'prettytex-set-heading-font "prettytex-typography" nil t)
(autoload 'prettytex-set-math-font "prettytex-typography" nil t)
(autoload 'prettytex-set-code-font "prettytex-typography" nil t)
(autoload 'prettytex-increase-font-size "prettytex-typography" nil t)
(autoload 'prettytex-decrease-font-size "prettytex-typography" nil t)
(autoload 'prettytex-reset-typography "prettytex-typography" nil t)
(autoload 'prettytex-preview-typography "prettytex-typography" nil t)
(autoload 'prettytex-select-master "prettytex-master" nil t)
(autoload 'prettytex-describe-build "prettytex-master" nil t)
(declare-function prettytex--master-rebuild "prettytex-master" ())
(declare-function org-pretty-math-refresh-preamble "org-pretty-math-auto" ())
(declare-function org-pretty-math-appearance-mode "org-pretty-math-appearance" (&optional arg))

;;;###autoload
(defun prettytex-disable ()
  "Turn off math, typography and markup in this buffer only."
  (interactive)
  (when (bound-and-true-p prettytex-latex-mode) (prettytex-latex-mode -1))
  (when (bound-and-true-p prettytex-org-mode) (prettytex-org-mode -1))
  ;; Leaving Reading can restore a previously active Org appearance mode.
  (when (bound-and-true-p prettytex-typography-mode) (prettytex-typography-mode -1))
  (when (bound-and-true-p org-pretty-math-appearance-mode)
    (org-pretty-math-appearance-mode -1)))

;;;###autoload
(defun prettytex-refresh-preamble ()
  "Refresh this buffer's dependencies and effective definitions now."
  (interactive)
  (cond ((bound-and-true-p prettytex-latex-mode) (prettytex--master-rebuild))
        ((bound-and-true-p prettytex-org-mode) (org-pretty-math-refresh-preamble))
        (t (user-error "Enable PrettyTeX in this buffer first"))))

;;;###autoload
(defun prettytex-set-display (mode)
  "Select MODE, either ‘source’, ‘pretty’ or ‘hybrid’, in this buffer.
Pretty and Hybrid render the same formulas as text.  For the rest,
Pretty keeps the source.  Hybrid can request a preview for a trusted build."
  (interactive (list (intern (completing-read "Math: " '("source" "pretty" "hybrid") nil t))))
  (unless (memq mode '(pretty source hybrid)) (user-error "Unknown display %s" mode))
  (unless (or prettytex--adapter (derived-mode-p 'org-mode 'LaTeX-mode))
    (user-error "No PrettyTeX adapter for %s" major-mode))
  (setq prettytex-display mode)
  (cond (prettytex--adapter (prettytex--refresh))
        ((derived-mode-p 'org-mode) (prettytex-org-mode 1))
        (t (prettytex-latex-mode 1))))

(provide 'prettytex)
;;; prettytex.el ends here
