;;; init.el --- Math in Org and full PrettyTeX in AUCTeX -*- lexical-binding: t; -*-

(defvar prettytex-example-rules-file nil
  "Absolute path to a trusted replacement for the bundled personal rules.")

(let ((root (expand-file-name "../" (file-name-directory (or load-file-name buffer-file-name)))))
  (add-to-list 'load-path root)
  (require 'prettytex)
  (prettytex-reload-commands
   (or prettytex-example-rules-file (expand-file-name "prettytex-user.el" root))))

(prettytex-enable-full-pretty)

;;; init.el ends here
