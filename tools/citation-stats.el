;;; citation-stats.el --- Count literal citation forms in TeX sources -*- lexical-binding: t; -*-

;; emacs -Q --batch -L . -l tools/citation-stats.el chapter1.tex chapter2.tex
;; Input files are never visited.  Report totals without keys or note text.

(require 'prettytex-citations)

(defun prettytex-citation-stats (files)
  "Count commands, notes and cited keys across local TeX FILES."
  (let ((counts (make-hash-table :test #'equal))
        (case-fold-search nil))
    (dolist (file files)
      (with-temp-buffer
        (let ((format-alist nil) (after-insert-file-functions nil))
          (insert-file-contents file))
        (prettytex--tex-mask-literals)
        (goto-char 1)
        (while (re-search-forward (rx "\\" (group (or (+ (in "a-zA-Z@")) nonl))) nil t)
          (let ((name (match-string-no-properties 1)))
            (when (string-match-p "[cC]ite" name)
              (let* ((stats (or (gethash name counts)
                                (puthash name (make-vector 7 0) counts)))
                     (cite (and (string-match-p prettytex--citation-regexp name)
                                (save-excursion (prettytex--citation-read name)))))
                (cl-incf (aref stats 0))
                (if (not cite) (cl-incf (aref stats 6))
                  (let* ((groups (prettytex--citation-groups cite))
                         (keys (cl-loop for group in groups sum (length (cdr group))))
                         (notes (cons (prettytex--citation-notes cite) (mapcar #'car groups))))
                    (unless (cl-some #'identity notes) (cl-incf (aref stats 1)))
                    (when (cl-some #'car notes) (cl-incf (aref stats 2)))
                    (when (cl-some #'cdr notes) (cl-incf (aref stats 3)))
                    (when (> keys 1) (cl-incf (aref stats 4)))
                    (cl-incf (aref stats 5) keys)))))))))
    counts))

(when noninteractive
  (let ((files (delete-dups (mapcar #'file-truename command-line-args-left))))
    (setq command-line-args-left nil)
    (princ (format "files=%d\ncommand\tcalls\tplain\tprenote\tpostnote\tmultiple\tkeys\tunparsed\n"
                   (length files)))
    (maphash (lambda (name counts)
               (princ (concat name "\t" (mapconcat #'number-to-string counts "\t") "\n")))
             (prettytex-citation-stats files))))

;;; citation-stats.el ends here
