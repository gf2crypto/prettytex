;;; org-pretty-math-typography.el --- Compatibility for PrettyTeX profiles -*- lexical-binding: t; -*-

;;; Code:
(require 'org-pretty-math)
(require 'prettytex-typography)

(defgroup org-pretty-math-typography nil
  "Compatibility group for Org typography."
  :group 'org-pretty-math)

(defvaralias 'org-pretty-math-color-mode 'prettytex-color-mode)
(defvaralias 'org-pretty-math-custom-faces 'prettytex-custom-faces)
(defvaralias 'org-pretty-math-light-profiles 'prettytex-light-profiles)
(defvaralias 'org-pretty-math-profiles 'prettytex-profiles)
(defvaralias 'org-pretty-math-profile 'prettytex-profile)
(defvaralias 'org-pretty-math-typography-mode 'prettytex-typography-mode)
(defvaralias 'org-pretty-math-typography-mode-hook 'prettytex-typography-mode-hook)

(defalias 'org-pretty-math-define-profile #'prettytex-define-profile)
(defalias 'org-pretty-math-typography-mode #'prettytex-typography-mode)
(defalias 'org-pretty-math-select-profile #'prettytex-select-profile)
(defalias 'org-pretty-math-toggle-reading #'prettytex-toggle-reading)
(defalias 'org-pretty-math-create-profile #'prettytex-create-profile)
(defalias 'org-pretty-math-edit-profile #'prettytex-edit-profile)
(defalias 'org-pretty-math-save-profile #'prettytex-save-profile)
(defalias 'org-pretty-math-load-profile #'prettytex-load-profile)
(defalias 'org-pretty-math-set-text-font #'prettytex-set-text-font)
(defalias 'org-pretty-math-set-heading-font #'prettytex-set-heading-font)
(defalias 'org-pretty-math-set-math-font #'prettytex-set-math-font)
(defalias 'org-pretty-math-set-code-font #'prettytex-set-code-font)
(defalias 'org-pretty-math-increase-font-size #'prettytex-increase-font-size)
(defalias 'org-pretty-math-decrease-font-size #'prettytex-decrease-font-size)
(defalias 'org-pretty-math-reset-typography #'prettytex-reset-typography)
(defalias 'org-pretty-math-preview-typography #'prettytex-preview-typography)

(provide 'org-pretty-math-typography)
;;; org-pretty-math-typography.el ends here
