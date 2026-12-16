;;; prettytex-singleton.el --- Explicit notation for the exported example -*- lexical-binding: t; -*-

;; Load in a clean Emacs with AUCTeX on load-path.
(require 'tex)
(require 'latex)
(require 'prettytex)
(prettytex-register-macro "\\Kbase" 0 "\\mathbb{F}_q" 'singleton)
(prettytex-register-macro "\\Code" 1 "\\mathcal{#1}" 'singleton)

(defun prettytex-singleton-setup ()
  "Select the article notation in this Org or AUCTeX buffer."
  (interactive)
  (prettytex-select-preamble 'singleton)
  (prettytex-set-display 'pretty))

(provide 'prettytex-singleton)
;;; prettytex-singleton.el ends here
