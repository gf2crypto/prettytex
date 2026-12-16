;;; org-pretty-math-preamble.el --- Inspect declarations and unsupported names -*- lexical-binding: t; -*-

;;; Commentary:
;; Report candidates without installing rules or following file directives.

;;; Code:
(require 'org-element)
(require 'prettytex-parser)
(require 'prettytex-tex)

(defun org-pretty-math--unknown ()
  "Count unregistered control words in delimited math, most frequent first."
  (let ((counts (make-hash-table :test #'equal)) rows)
    (org-element-map (org-element-parse-buffer) '(latex-fragment latex-environment)
      (lambda (item)
        (let ((s (org-element-property :value item)) (pos 0))
          (when (or (eq (org-element-type item) 'latex-environment)
                    (string-match-p (rx string-start (or "$" "\\(" "\\[")) s))
            (while (string-match (rx (or (seq "%" (* nonl))
                                         (seq "\\" (or (group (+ (in "a-zA-Z"))) nonl)))) s pos)
              (let ((name (match-string 1 s)))
                (setq pos (match-end 0))
                (when (and name (not (prettytex--known-p name)))
                  (cl-incf (gethash name counts 0))))))))
      nil nil '(comment-block src-block example-block export-block))
    (maphash (lambda (name n) (push (cons name n) rows)) counts)
    (sort rows (lambda (a b)
                 (if (= (cdr a) (cdr b)) (string< (car a) (car b))
                   (> (cdr a) (cdr b)))))))

;;;###autoload
(defun org-pretty-math-report-unsupported ()
  "Show missing control words by frequency, optionally add a literal rule."
  (interactive)
  (let ((rows (org-pretty-math--unknown)))
    (if (null rows)
        (message "No unknown command names")
      (with-output-to-temp-buffer "*Org math unsupported*"
        (dolist (row rows) (princ (format "%6d  \\%s\n" (cdr row) (car row)))))
      (when (called-interactively-p 'interactive)
        (let ((name (completing-read "Add literal rule (RET to skip): " rows nil t)))
          (unless (string-empty-p name)
            (prettytex-add-command (concat "\\" name) (read-string "Display: "))))))))

(defun org-pretty-math--declarations ()
  "List declarations from the current Org headers, without evaluating them."
  (let (found)
    (org-element-map (org-element-parse-buffer) 'keyword
      (lambda (item)
        (when (member (org-element-property :key item) '("LATEX_HEADER" "LATEX_HEADER_EXTRA"))
          (let ((line (org-element-property :value item)) (pos 0))
            (while (string-match prettytex-tex-declaration-regexp line pos)
              (let ((name (match-string 2 line)) (kind (match-string 1 line))
                    (start (match-beginning 0)))
                (setq pos (match-end 0))
                (unless (string-match-p "%" (substring line 0 start))
                  (push (list name kind (line-number-at-pos (org-element-property :begin item)))
                        found))))))))
    (nreverse found)))

;;;###autoload
(defun org-pretty-math-scan-preamble ()
  "List candidate names from local Org headers.  Do not change any rules."
  (interactive)
  (let ((rows (org-pretty-math--declarations)))
    (with-output-to-temp-buffer "*Org math preamble*"
      (princ "Line    Declaration              Command\n")
      (dolist (row rows)
        (princ (format "%4d    %-24s \\%s\n" (nth 2 row) (cadr row) (car row)))))))

(provide 'org-pretty-math-preamble)
;;; org-pretty-math-preamble.el ends here
