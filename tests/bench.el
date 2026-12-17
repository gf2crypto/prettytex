;;; bench.el --- Time the first screen and an edit -*- lexical-binding: t; -*-

(require 'prettytex-org)
(require 'benchmark)

(defun prettytex-bench (n)
  "Measure first 40 lines and an edit with N formulas, in milliseconds."
  (with-temp-buffer
    (org-mode)
    (dotimes (_ n) (insert "Text \\(\\mathbb{F}_{q^m}\\) text.\n\n"))
    (goto-char 1)
    (let* ((end (save-excursion (forward-line 40) (point)))
           (first (benchmark-run 1
                    (prettytex-org-mode 1)
                    (jit-lock-fontify-now 1 end)))
           (count (length (overlays-in 1 end)))
           (edit (benchmark-run 1
                   (goto-char 1)
                   (search-forward "q")
                   (prettytex--move)
                   (delete-char -1)
                   (insert "p")
                   (jit-lock-fontify-now 1 (line-end-position))
                   (end-of-line)
                   (prettytex--move))))
      (unless (and (= count 20) (= (length (overlays-in 1 end)) count))
        (error "Expected 20 displayed formulas"))
      (prettytex-org-mode -1)
      (princ (format "%5d %7.2f %7.2f\n" n (* 1000 (car first)) (* 1000 (car edit)))))))

(when noninteractive
  (princ "    N first-ms edit-ms\n")
  (prettytex-bench 100)
  (dolist (n '(1000 5000 10000)) (prettytex-bench n)))

;;; bench.el ends here
