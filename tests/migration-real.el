;;; migration-real.el --- Opt-in GUI and PDF round trip -*- lexical-binding: t; -*-

(require 'migration-test)

(defun prettytex-migration-build (dir chapter)
  "Build only the synthetic copies in DIR and check the reference in CHAPTER."
  (let ((default-directory dir))
    (with-current-buffer chapter
      (should-not (prettytex-migration-display "\\ref{ex:rep}"))
      (should (equal "Example (" (prettytex-migration-display "\\begin{example}"))))
    (dolist (name '("singleton" "article" "notes"))
      (dotimes (_ 2)
        (let ((argv (prettytex--timed-command
                     60 (list "pdflatex" "-no-shell-escape" "-no-parse-first-line"
                              "-halt-on-error" "-interaction=nonstopmode" (concat name ".tex")))))
          (should (zerop (apply #'call-process (car argv) nil nil nil (cdr argv))))))
      (with-temp-buffer
        (should (zerop (call-process "pdftotext" nil t nil (concat name ".pdf") "-")))
        (should (> (buffer-size) 0))
        (when (equal name "article")
          (goto-char 1)
          (should (re-search-forward "Example 2 attains the bound\\." nil t))))
      (message "Checked %s.pdf" name))
    (with-current-buffer chapter
      (prettytex--check-files chapter)
      (should (equal "Example 2 (" (prettytex-migration-display "\\begin{example}")))
      (should (equal "" (prettytex-migration-display "\\label{ex:rep}")))
      (should (equal "2" (prettytex-migration-display "\\ref{ex:rep}"))))))

(defun prettytex-migration-run ()
  "Run only in the separate Emacs launched by tools/check-migration.sh."
  (let ((log (expand-file-name "migration.log" (getenv "HOME")))
        (prettytex-migration-build-function #'prettytex-migration-build)
        (status 1))
    (condition-case err
        (progn
          (unless (display-graphic-p) (error "Graphical Emacs required"))
          (let ((stats (ert-run-tests-batch "^prettytex-migration-session$")))
            (when (= 1 (ert-stats-completed-expected stats)) (setq status 0))))
      (error (message "Migration failed: %S" err)))
    (with-current-buffer "*Messages*" (write-region 1 (point-max) log nil 'silent))
    (kill-emacs status)))

(provide 'migration-real)
;;; migration-real.el ends here
