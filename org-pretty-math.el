;;; org-pretty-math.el --- Compatibility entry point for PrettyTeX in Org -*- lexical-binding: t; -*-

;;; Code:
(require 'prettytex)
(require 'org-pretty-math-render)
(require 'prettytex-org)

(defvaralias 'org-pretty-math-mode 'prettytex-org-mode)
(defvaralias 'org-pretty-math-mode-hook 'prettytex-org-mode-hook)
(defalias 'org-pretty-math-mode #'prettytex-org-mode)
(defvaralias 'org-pretty-math-display 'prettytex-display)
(defvaralias 'org-pretty-math-time-budget 'prettytex-time-budget)
(defvaralias 'org-pretty-math-skip-hidden 'prettytex-skip-hidden)
(defvaralias 'org-pretty-math-center-display 'prettytex-center-display)
(defalias 'org-pretty-math-set-display #'prettytex-set-display)
(defalias 'org-pretty-math-set-fraction-style #'prettytex-set-fraction-style)

(provide 'org-pretty-math)
;;; org-pretty-math.el ends here
