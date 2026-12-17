;;; inventory.el --- Collect delimited math for local analysis -*- lexical-binding: t; -*-

(require 'org)
(require 'json)

(defun prettytex-inventory-file (file)
  "Read FILE as text.  Return math and preamble data to the local driver."
  (with-temp-buffer
    ;; Initialize Org before inserting content.  Never visit the file or
    ;; process its startup options, local variables, Babel or setup files.
    (let ((org-element-use-cache nil)
          (org-inhibit-startup t)
          (org-mode-hook nil)
          formulas headers)
      (org-mode)
      (insert-file-contents file)
      (org-element-map (org-element-parse-buffer)
          '(latex-fragment latex-environment keyword)
        (lambda (item)
          (let ((value (org-element-property :value item)))
            (pcase (org-element-type item)
              ('keyword
               (let ((key (org-element-property :key item)))
                 (when (member key '("LATEX_CLASS" "LATEX_COMPILER" "LATEX_HEADER"
                                     "LATEX_HEADER_EXTRA" "SETUPFILE" "INCLUDE"
                                     "STARTUP" "EXPORT_FILE_NAME"))
                   (push (vector key value) headers))))
              ('latex-environment (push (vector "env" value) formulas))
              ('latex-fragment
               (dolist (pair '(("\\(" . "\\)") ("\\[" . "\\]") ("$$" . "$$") ("$" . "$")))
                 (when (and (string-prefix-p (car pair) value)
                            (string-suffix-p (cdr pair) value)
                            (or (not (equal (car pair) "$"))
                                (not (string-prefix-p "$$" value))))
                   (let ((n (length (car pair))))
                     (push (vector (car pair) (substring value n (- n))) formulas))))))))
        nil nil '(comment-block src-block example-block export-block))
      (vector (vconcat (nreverse headers)) (vconcat (nreverse formulas))))))

(when noninteractive
  (let ((coding-system-for-write 'utf-8-unix)
        (gc-cons-threshold (* 64 1024 1024)))
    (dolist (file command-line-args-left)
      (princ (json-encode (prettytex-inventory-file file)))
      (terpri))
    (setq command-line-args-left nil)))

;;; inventory.el ends here
