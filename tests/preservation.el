;;; preservation.el --- Compare stored sources and exports while displaying them -*- lexical-binding: t; -*-

(require 'scale-data)

(defun prettytex-preserve--buffer (file n output &optional main)
  (with-temp-buffer
    (prettytex-scale-open file main)
    (let ((text (buffer-string)) (tick (buffer-chars-modified-tick))
          (history buffer-undo-list) (faces (copy-tree face-remapping-alist))
          (prettytex-time-budget nil)
          (orgp (derived-mode-p 'org-mode)))
      (prettytex-scale-enable 'full)
      (dolist (choice (if main '("article" "notes" "article") '(nil)))
        (when choice (prettytex-select-master choice))
        (jit-lock-fontify-now)
        (let ((counts (prettytex-scale-check 1 (point-max) (if (equal choice "notes") "2" "q"))))
          (unless (equal counts (cons n 0))
            (error "%s: coverage %S for %s" file counts choice))))
      (when orgp
        (dolist (kind '("single.tex" "part.tex"))
          (let ((tex (prettytex-scale-export (equal kind "part.tex"))))
            (unless (equal tex (with-temp-buffer (insert-file-contents kind) (buffer-string)))
              (error "Export changed: %s" kind)))))
      ;; Materialize the exact text that would be written during display.
      (write-region nil nil (expand-file-name file output) nil 'silent)
      (prettytex-scale-disable)
      (unless (and (equal text (buffer-string)) (= tick (buffer-chars-modified-tick))
                   (not (buffer-modified-p)) (eq history buffer-undo-list)
                   (equal faces face-remapping-alist)
                   (not (cl-some
                         (lambda (ov) (or (overlay-get ov 'org-pretty-math)
                                          (overlay-get ov 'org-pretty-math-owned)
                                          (overlay-get ov 'org-pretty-math-appearance)
                                          (overlay-get ov 'prettytex-appearance)))
                         (overlays-in 1 (point-max)))))
        (error "State not restored in %s" file))
      (message "%s: %d formulas verified" file n))))

(defun prettytex-preserve (root &optional sizes)
  "Prepare before/after inputs under new directory ROOT for the PDF checks."
  (let ((gc-cons-threshold (* 96 1024 1024)))
    (dolist (n (or sizes prettytex-scale-sizes))
      (let* ((dir (expand-file-name (number-to-string n) root))
             (out (expand-file-name "after" dir))
             (before (expand-file-name "before" dir))
             (generated (prettytex-scale-make n)))
        (make-directory dir t)
        (rename-file generated before)
        (make-directory out)
        (let ((default-directory (file-name-as-directory before)))
          (dolist (file '("fields.tex" "binary.tex" "article.tex" "notes.tex"))
            (copy-file file (expand-file-name file out)))
          (prettytex-preserve--buffer "codes.org" n out)
          (prettytex-preserve--buffer "single.tex" n out)
          (prettytex-preserve--buffer "part.tex" n out "article"))))))

(provide 'preservation)
;;; preservation.el ends here
