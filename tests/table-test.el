;;; table-test.el --- Table layout and native Org editing -*- lexical-binding: t; -*-

(require 'structure-test)
(require 'org-table)
(require 'ox-latex)

(defconst prettytex-test-flex-table
  (concat "\\begin{tabularx}{\\linewidth}{lX}\n"
          "Word & Meaning \\\\\n\\hline\n"
          "000 & The word $x$ has three zero coordinates and no ones. \\\\\n"
          "111 & Each of the three coordinates is equal to one.\n"
          "\\end{tabularx}"))

(ert-deftest prettytex-table-paragraph-columns ()
  (let* ((body "\\begin{tabular}{lp{5em}}A&one two three four\\\\B&$\\alpha$~beta five\\end{tabular}")
         (text (prettytex-test-draw body)))
    (should (equal (split-string text "\n")
                   '("A  one two" "   three four" "B  α beta" "   five")))
    (dolist (word '("one" "three" "four"))
      (should (= (get-text-property (string-search word text) 'prettytex-cell text)
                 (string-search "one" body)))))
  (let* ((tree (prettytex--parse prettytex-test-flex-table))
         (wide (let ((prettytex--table-limit 75)) (prettytex--render tree)))
         (narrow (let ((prettytex--table-limit 21)) (prettytex--render tree))))
    (should (length= (split-string wide "\n") 4))
    (should (> (length (split-string narrow "\n")) 6))
    (should (string-search "no ones." narrow))
    (should (equal wide (let ((prettytex--table-limit 75)) (prettytex--render tree)))))
  (should (prettytex-test-draw
           "\\begin{tabularx}{.8\\textwidth}{|*{2}{X|}}a&b\\end{tabularx}")))

(ert-deftest prettytex-table-spans-and-decimals ()
  (let* ((body (concat "\\begin{longtable}{lS[table-format=3.2]}\n"
                       "Group & {Value} \\\\ \\hline \\endhead\n"
                       "\\multirow{3}{*}{Set}&3\\\\\\cline{2-2}\n"
                       "&1.2\\\\&125.35\\end{longtable}"))
         (text (prettytex-test-draw body))
         (lines (split-string text "\n"))
         (i (string-search "Set" text)))
    (should (string-search "Set" (nth 4 lines)))
    (should (= (string-search "." (nth 4 lines)) (string-search "." (nth 5 lines))))
    (should (= (1+ (string-search "3" (nth 2 lines))) (string-search "." (nth 5 lines))))
    (should (= (get-text-property i 'prettytex-cell text) (string-search "\\multirow" body))))
  (dolist (bad '("\\begin{tabularx}{\\unknown}{lX}a&b\\end{tabularx}"
                 "\\begin{tabularx}{\\linewidth}{ll}a&b\\end{tabularx}"
                 "\\begin{tabular}{X}a\\end{tabular}"
                 "\\begin{tabular}{p{0cm}}a\\end{tabular}"
                 "\\begin{tabular}{*{50}{p{20cm}}}a\\end{tabular}"
                 "\\begin{tabular}{ll}\\multirow{2}{*}{A}&1\\\\B&2\\end{tabular}"
                 "\\begin{tabular}{ll}\\multirow{2}{*}{A}&1\\\\\\hline&2\\end{tabular}"
                 "\\begin{longtable}{ll}a&1\\\\\\endfirsthead b&2\\end{longtable}"
                 "\\begin{array}{lp{2cm}}a&b\\end{array}"))
    (should-not (prettytex--parse bad))))

(ert-deftest prettytex-table-flexible-cell-edit ()
  (dolist (org '(t nil))
    (with-temp-buffer
      (insert "Intro.\n\n" prettytex-test-flex-table "\n\nEnd.\n")
      (if org (progn (org-mode) (setq-local prettytex-org-math-only nil))
        (skip-unless (locate-library "tex"))
        (require 'tex) (require 'latex) (LaTeX-mode))
      (goto-char 1)
      (set-buffer-modified-p nil)
      (buffer-enable-undo)
      (let* ((prettytex-time-budget nil) (org-export-use-babel nil)
             (source (buffer-string)) (export (and org (org-export-as 'latex nil nil t))))
        (prettytex-set-display 'pretty)
        (let ((ov (prettytex-test-table-overlay)) (answers '(3 2)))
          (should ov)
          (goto-char (overlay-start ov))
          (prettytex--move)
          (cl-letf (((symbol-function 'read-number) (lambda (&rest _) (pop answers))))
            (prettytex-edit-table-cell))
          (should (looking-at "Each"))
          (undo-boundary) (insert "Test ") (undo-boundary)
          (goto-char 1) (prettytex--move)
          (should (prettytex-test-table-overlay))
          (undo-only 1)
          (goto-char 1) (prettytex--move)
          (should (equal source (buffer-string)))
          (should (prettytex-test-table-overlay))
          (when org (should (equal export (org-export-as 'latex nil nil t))))
          (prettytex-disable))))))

(defun prettytex-test-org-pipes ()
  "Read the actual x positions of the four boundaries of each table row."
  (redisplay t)
  (save-excursion
    (goto-char 1)
    (let (rows)
      (while (re-search-forward "^|" nil t)
        (beginning-of-line)
        (let (edges)
          (while (re-search-forward "[|+]" (line-end-position) t)
            (push (car (posn-x-y (posn-at-point (1- (point))))) edges))
          (push (nreverse edges) rows)))
      rows)))

(ert-deftest prettytex-table-org-native ()
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (org-mode)
      (insert "Text.\n\n| A | B | C |\n|---+---+---|\n| $\\alpha$ | $x^2$ | one |\n| $x$ | $\\beta$ | two |\n\n")
      (goto-char 1) (search-forward "| A")
      (org-table-align)
      (goto-char 1)
      (set-buffer-modified-p nil)
      (buffer-enable-undo)
      (let* ((prettytex-time-budget nil) (org-export-use-babel nil)
             (source (buffer-string)) (export (org-export-as 'latex nil nil t)))
        (prettytex-set-display 'pretty)
        (when (display-graphic-p) (prettytex-select-font-preset 'latex))
        (jit-lock-fontify-now)
        (let ((math (prettytex-test-overlays)))
          (should (length= math 4))
          (dolist (ov math)
            (should (overlay-get ov 'prettytex-fit))
            (unless (display-graphic-p)
              (should (= (string-width (concat (overlay-get ov 'display) (overlay-get ov 'after-string)))
                         (- (overlay-end ov) (overlay-start ov)))))))
        (when (display-graphic-p)
          (let ((rows (prettytex-test-org-pipes)))
            (should (length= rows 4))
            (should (cl-every (lambda (r) (equal (car rows) r)) rows))))
        (search-forward "alpha")
        (prettytex--move)
        (should-not (get-char-property (point) 'display))
        (should (= (org-table-current-column) 1))
        (org-cycle)
        (prettytex--move)
        (should (= (org-table-current-column) 2))
        (should (equal source (buffer-string)))
        (should-not (buffer-modified-p))
        (undo-boundary)
        (search-forward "2")
        (delete-char -1) (insert "3") (undo-boundary)
        (goto-char 1) (prettytex--move) (jit-lock-fontify-now)
        (should (string-search "$x^3$" (buffer-string)))
        (undo-only 1)
        (goto-char 1) (prettytex--move) (jit-lock-fontify-now)
        (should (equal source (buffer-string)))
        (should (equal export (org-export-as 'latex nil nil t)))
        (prettytex-disable)
        (should-not (prettytex-test-overlays))))))

(ert-deftest prettytex-table-responsive-window ()
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (prettytex-test-latex (concat "Start.\n" prettytex-test-flex-table "\nEnd.\n")
      (switch-to-buffer (current-buffer))
      (prettytex-select-font-preset 'latex)
      (let ((ov (prettytex-test-table-overlay)))
        (should (overlay-get ov 'prettytex-table-flow))
        (cl-letf (((symbol-function 'prettytex--parse) (lambda (&rest _) (ert-fail "Reparsed"))))
          (prettytex--center ov 620)
          (let ((wide (overlay-get ov 'before-string)))
            (prettytex--center ov 190)
            (let ((narrow (overlay-get ov 'before-string)))
              (should (> (cl-count ?\n narrow) (cl-count ?\n wide)))
              (should (string-search "coordinates" narrow))
              (should (string-search "one." (concat narrow (overlay-get ov 'display)))))
            (prettytex--center ov 620)
            (should (equal (overlay-get ov 'before-string) wide)))))
      (prettytex-disable))))

(ert-deftest prettytex-table-decimal-window ()
  "Compare actual decimal points and follow a multirow click."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (prettytex-test-latex
        (concat "Start.\n\\begin{longtable}{lS[table-format=3.2]}\n"
                "Group & {Value} \\\\ \\hline \\endhead\n"
                "\\multirow{3}{*}{Set}&3\\\\&1.2\\\\&125.35\\\\\\hline\n"
                "\\end{longtable}\nEnd.\n")
      (switch-to-buffer (current-buffer))
      (prettytex-select-font-preset 'latex)
      (let ((ov (prettytex-test-table-overlay)) (points (make-hash-table)) target)
        (should ov)
        (redisplay t)
        (cl-loop for y from 3 below (min 240 (window-body-height nil t)) by 5 do
                 (cl-loop for x from 1 below (window-body-width nil t) by 2 do
                          (when-let* ((pos (posn-at-x-y x y))
                                      (hit (posn-string pos))
                                      ((< (cdr hit) (length (car hit))))
                                      (offset (get-text-property (cdr hit) 'prettytex-cell (car hit))))
                            (pcase (aref (car hit) (cdr hit))
                              (?. (unless (gethash offset points)
                                    (puthash offset x points)))
                              (?S (setq target pos))))))
        (should (= (hash-table-count points) 2))
        (let ((coords (hash-table-values points)))
          (should (<= (abs (- (car coords) (cadr coords))) 2)))
        (should target)
        (prettytex-edit-table-cell (list 'mouse-1 target))
        (should (looking-at (regexp-quote "\\multirow")))
        (should-not (overlay-buffer ov)))
      (prettytex-disable))))

(provide 'table-test)
;;; table-test.el ends here
