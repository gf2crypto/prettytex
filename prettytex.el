;;; prettytex.el --- Math display for Emacs -*- lexical-binding: t; -*-

;; Package-Requires: ((emacs "29.1") (org "9.6"))
;; Version: 0.2.0

;;; Code:
(require 'prettytex-core)
(autoload 'prettytex-org-mode "prettytex-org" nil t)
(autoload 'prettytex-latex-mode "prettytex-latex" nil t)
(autoload 'prettytex-select-master "prettytex-master" nil t)
(autoload 'prettytex-describe-build "prettytex-master" nil t)
(declare-function prettytex--master-rebuild "prettytex-master" ())
(declare-function org-pretty-math-refresh-preamble "org-pretty-math-auto" ())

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
Pretty keeps the source and Hybrid can request a LaTeX preview in Org."
  (interactive (list (intern (completing-read
                              "Math: " (if (derived-mode-p 'LaTeX-mode)
                                           '("source" "pretty")
                                         '("source" "pretty" "hybrid")) nil t))))
  (unless (memq mode '(pretty source hybrid)) (user-error "Unknown display %s" mode))
  (when (and (eq mode 'hybrid) (derived-mode-p 'LaTeX-mode))
    (user-error "Hybrid is not available in LaTeX buffers"))
  (unless (or prettytex--adapter (derived-mode-p 'org-mode 'LaTeX-mode))
    (user-error "No PrettyTeX adapter for %s" major-mode))
  (setq prettytex-display mode)
  (cond (prettytex--adapter (prettytex--refresh))
        ((derived-mode-p 'org-mode) (prettytex-org-mode 1))
        (t (prettytex-latex-mode 1))))

(provide 'prettytex)
;;; prettytex.el ends here
