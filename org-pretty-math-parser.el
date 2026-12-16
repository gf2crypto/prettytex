;;; org-pretty-math-parser.el --- Compatibility for prettytex-parser -*- lexical-binding: t; -*-

(require 'org-pretty-math-registry)
(require 'prettytex-parser)

(defalias 'org-pretty-math--known-p #'prettytex--known-p)

(provide 'org-pretty-math-parser)
;;; org-pretty-math-parser.el ends here
