;;; scale-test.el --- Small, process-free version of the scale checks -*- lexical-binding: t; -*-

(require 'ert)

(ert-deftest prettytex-scale-source-and-export ()
  (skip-unless (locate-library "tex"))
  (require 'preservation)
  (let ((dir (make-temp-file "prettytex-preserve-" t)))
    (unwind-protect
        (progn
          (prettytex-preserve dir '(30))
          (dolist (name '("codes.org" "part.tex" "single.tex"))
            (should (equal
                     (with-temp-buffer
                       (insert-file-contents (expand-file-name (concat "30/before/" name) dir))
                       (buffer-string))
                     (with-temp-buffer
                       (insert-file-contents (expand-file-name (concat "30/after/" name) dir))
                       (buffer-string))))))
      (delete-directory dir t))))

(provide 'scale-test)
;;; scale-test.el ends here
