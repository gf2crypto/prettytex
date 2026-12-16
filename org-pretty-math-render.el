;;; org-pretty-math-render.el --- Compatibility for prettytex-render -*- lexical-binding: t; -*-

(require 'org-pretty-math-parser)
(require 'prettytex-render)

(defvaralias 'org-pretty-math-script-scale 'prettytex-script-scale)
(defvaralias 'org-pretty-math-script-minimum 'prettytex-script-minimum)
(defvaralias 'org-pretty-math-superscript-raise 'prettytex-superscript-raise)
(defvaralias 'org-pretty-math-subscript-lower 'prettytex-subscript-lower)
(defvaralias 'org-pretty-math-scale 'prettytex-scale)
(defvaralias 'org-pretty-math-fraction-style 'prettytex-fraction-style)
(defvaralias 'org-pretty-math-relation-space 'prettytex-relation-space)
(defvaralias 'org-pretty-math-colors 'prettytex-colors)
(defvaralias 'org-pretty-math-mathscr-font 'prettytex-mathscr-font)

(provide 'org-pretty-math-render)
;;; org-pretty-math-render.el ends here
