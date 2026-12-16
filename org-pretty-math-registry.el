;;; org-pretty-math-registry.el --- Compatibility for prettytex-registry -*- lexical-binding: t; -*-

(require 'prettytex-registry)

(defvaralias 'org-pretty-math-preamble-profile 'prettytex-preamble-profile)
(defvaralias 'org-pretty-math-auto-profile-function 'prettytex-auto-profile-function)
(defvaralias 'org-pretty-math--rules 'prettytex--rules)
(defalias 'org-pretty-math-register #'prettytex-register)
(defalias 'org-pretty-math-register-macro #'prettytex-register-macro)
(defalias 'org-pretty-math-register-handler #'prettytex-register-handler)
(defalias 'org-pretty-math-register-scale #'prettytex-register-scale)
(defalias 'org-pretty-math-select-preamble #'prettytex-select-preamble)
(defalias 'org-pretty-math-add-command #'prettytex-add-command)
(defalias 'org-pretty-math-describe-command #'prettytex-describe-command)
(defalias 'org-pretty-math-list-commands #'prettytex-list-commands)
(defalias 'org-pretty-math-reload-commands #'prettytex-reload-commands)
(defalias 'org-pretty-math-edit-command #'prettytex-edit-command)

(provide 'org-pretty-math-registry)
;;; org-pretty-math-registry.el ends here
