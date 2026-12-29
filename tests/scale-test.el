;;; scale-test.el --- Small, process-free version of the scale checks -*- lexical-binding: t; -*-

(require 'ert)

(ert-deftest prettytex-audit-first-failure ()
  (skip-unless (locate-library "tex"))
  (require 'audit)
  (with-temp-buffer
    (let ((prettytex--auto-rules (make-hash-table :test #'equal)))
      (puthash "privateName" '(macro 0 "\\undefinedInner" nil) prettytex--auto-rules)
      (dolist (item '(("\\privateName+\\uncover" macro-command)
                      ("\\only<handout:2>{x}" slide-overlay)
                      ("\\operatorname{\\unknown}" operator-body)
                      ("\\undefinedOuter" unknown-command)
                      ("\\left(x" fence)))
        (let ((frag (make-prettytex-fragment :body (car item) :beg 1 :kind 'inline)))
          (should-not (prettytex--parse (car item)))
          (should (eq (prettytex-audit--reason frag nil) (cadr item)))))
      (should-not prettytex--parse-failure-function))))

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

(ert-deftest prettytex-scale-continuous-input ()
  (skip-unless (locate-library "tex"))
  (require 'typing-bench)
  (let* ((threshold gc-cons-threshold)
         (report (prettytex-typing-report nil nil 96)))
    (should (equal (mapcar #'car report) '(auctex pretty)))
    (should (= threshold gc-cons-threshold))
    (dolist (mode report)
      (should (equal (mapcar #'car (cdr mode)) '(text math)))
      (dolist (item (cdr mode))
        (should (apply #'<= (cadr item)))
        (should (= 1 (plist-get (cddr item) :save-keys)))
        (should (length= (plist-get (cddr item) :write) 3))))
    (should-error (prettytex-typing-report nil nil 49))))

(provide 'scale-test)
;;; scale-test.el ends here
