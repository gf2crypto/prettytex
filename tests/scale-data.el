;;; scale-data.el --- Paired synthetic inputs for PrettyTeX -*- lexical-binding: t; -*-

;;; Commentary:
;; Generate all three representations from one Org source.  Use a private
;; directory so changing a preamble never touches a real project.

;;; Code:
(require 'ox-latex)
(require 'tex)
(require 'latex)
(require 'prettytex-org)
(require 'prettytex-latex-appearance)
(require 'prettytex-typography)
(require 'prettytex-org-appearance)

(defconst prettytex-scale-sizes '(1000 5000 10000))
(defvar prettytex-scale-paired nil
  "Include a second script on every variable in the stress corpus.")

(defun prettytex-scale-export (&optional body)
  (let ((org-export-use-babel nil)
        (org-export-allow-bind-keywords nil)
        (org-export-time-stamp-file nil)
        (org-latex-prefer-user-labels t)
        (org-latex-default-packages-alist nil)
        (org-latex-packages-alist nil)
        (org-latex-hyperref-template nil)
        (org-latex-with-hyperref nil))
    (org-export-as 'latex nil nil body)))

(defun prettytex-scale-defs (index)
  (format "\\newcommand{\\Kbench}{\\mathbb{F}_{%s}}\n" index))

(defun prettytex-scale-make (n)
  "Create a new project with N formulas under a private temporary directory."
  (let* ((dir (file-name-as-directory (make-temp-file "prettytex-scale-" t)))
         (default-directory dir)
         (org-inhibit-startup t)
         (header "\\usepackage{amsmath,amssymb,hyperref}")
         (org-mode-hook nil))
    (with-temp-file "fields.tex" (insert (prettytex-scale-defs "q")))
    (with-temp-file "binary.tex" (insert (prettytex-scale-defs "2")))
    (with-temp-buffer
      (insert "#+options: title:nil author:nil toc:nil date:nil timestamp:nil\n"
              "#+latex_header: " header "\n#+latex_header: \\input{fields}\n"
              "* Codes\n:PROPERTIES:\n:CUSTOM_ID: codes\n:END:\n\n")
      (dotimes (i n)
        (insert (format "Word \\(x_{%d}%s\\in\\Kbench\\) in the field.\n\n"
                        i (if prettytex-scale-paired "^{(s)}" ""))))
      (insert "See section \\ref{codes} and [[https://example.org/codes][the table]].\n")
      (org-mode)
      (write-region nil nil "codes.org" nil 'silent)
      (let ((tex (prettytex-scale-export)) (body (prettytex-scale-export t)))
        (with-temp-file "single.tex" (insert tex))
        (with-temp-file "part.tex" (insert body))))
    (dolist (name '("article" "notes"))
      (with-temp-file (concat name ".tex")
        (insert "\\documentclass[11pt]{article}\n" header "\n"
                (if (equal name "article") "\\input{fields}" "\\input{binary}")
                "\n\\begin{document}\n"
                (if (equal name "notes") "\\section{Introduction}\n" "")
                "\\input{part}\n\\end{document}\n")))
    dir))

(defun prettytex-scale-open (file &optional main)
  "Load a generated FILE in an empty buffer without evaluating local variables."
  (setq buffer-file-name (expand-file-name file))
  (let ((coding-system-for-read 'utf-8) (org-inhibit-startup t)
        (TeX-parse-self nil) (TeX-auto-save nil))
    (insert-file-contents file)
    (goto-char 1)
    (if (string-suffix-p ".org" file) (org-mode)
      (LaTeX-mode)
      (setq-local TeX-master (or main t))))
  (buffer-enable-undo)
  (set-buffer-modified-p nil)
  (setq-local truncate-lines t)
  (font-lock-mode 1))

(defun prettytex-scale-enable (mode)
  (when mode
    (prettytex-set-display (if (eq mode 'full) 'hybrid 'pretty))
    (when (derived-mode-p 'org-mode)
      (when prettytex-org--preamble-timer (prettytex-refresh-preamble)))
    (when (eq mode 'full)
      (prettytex-select-font-preset 'latex)
      (if (derived-mode-p 'org-mode) (prettytex-org-appearance-mode 1)
        (prettytex-latex-appearance-mode 1)))))

(defun prettytex-scale-disable ()
  (when prettytex-typography-mode (prettytex-typography-mode -1))
  (when prettytex-org-appearance-mode (prettytex-org-appearance-mode -1))
  (when prettytex-latex-mode (prettytex-latex-mode -1))
  (when prettytex-org-mode (prettytex-org-mode -1)))

(defun prettytex-scale-check (start end &optional index)
  "Count missing math overlays in START..END.  Reject duplicates and wrong fields."
  (let ((missing 0) (seen 0))
    (save-excursion
      (goto-char start)
      (while (re-search-forward (rx "\\(" (any "xy") "_{") end t)
        (let* ((pos (match-beginning 0))
               (ovs (cl-remove-if-not (lambda (ov) (overlay-get ov 'prettytex-math))
                                      (overlays-at pos))))
          (cl-incf seen)
          (cond
           ((null ovs) (cl-incf missing))
           ((not (and (length= ovs 1) (= pos (overlay-start (car ovs)))))
            (error "Overlapping math at %d" pos))
           ((and index (not (string-suffix-p
                             (if (display-graphic-p) (concat "𝔽" index) (concat "𝔽_{" index "}"))
                             (overlay-get (car ovs) 'display))))
            (error "Incorrect field at %d: %s" pos (overlay-get (car ovs) 'display)))))))
    (cons seen missing)))

(provide 'scale-data)
;;; scale-data.el ends here
