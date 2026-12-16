;;; prettytex.el --- Math display for Emacs -*- lexical-binding: t; -*-

;; Package-Requires: ((emacs "29.1") (org "9.6"))
;; Version: 0.2.0

;;; Code:
(require 'prettytex-core)
(autoload 'prettytex-org-mode "prettytex-org" nil t)

;;;###autoload
(defun prettytex-set-display (mode)
  "Select MODE, either ‘source’, ‘pretty’ or ‘hybrid’, in this buffer.
Pretty and Hybrid render the same formulas as text.  For the rest,
Pretty keeps the source and Hybrid can request a LaTeX preview."
  (interactive (list (intern (completing-read "Math: " '("source" "pretty" "hybrid") nil t))))
  (unless (memq mode '(pretty source hybrid)) (user-error "Unknown display %s" mode))
  (unless (or prettytex--adapter (derived-mode-p 'org-mode))
    (user-error "No PrettyTeX adapter for %s" major-mode))
  (setq prettytex-display mode)
  (if prettytex--adapter (prettytex--refresh) (prettytex-org-mode 1)))

(provide 'prettytex)
;;; prettytex.el ends here
