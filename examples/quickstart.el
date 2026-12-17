;;; quickstart.el --- Paste into init.el with Emacs 30+ and Git -*- lexical-binding: t; -*-

;; For a local checkout, replace :vc with :load-path "~/src/prettytex/".
(use-package prettytex
  :ensure nil
  :vc (:url "https://github.com/gf2crypto/prettytex.git" :rev :newest)
  :demand t
  :config
  (prettytex-enable-full-pretty))

;;; quickstart.el ends here
