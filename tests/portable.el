;;; portable.el --- Opt-in checks on a second graphical display -*- lexical-binding: t; -*-

;; Run with -Q, AUCTeX and the tests directory on load-path.
;; Use copies of the shipped examples.  No TeX or network access required.
(require 'structure-test)
(require 'prettytex-doctor)
(require 'tex)
(require 'latex)

(defmacro prettytex-test-portable-file (name &rest body)
  (declare (indent 1))
  `(progn
     (skip-unless (display-graphic-p))
     (prettytex-test-project
       (copy-file (expand-file-name ,name prettytex-test-examples) ,name)
       (when (equal ,name "graphics.tex")
         (make-directory "figures")
         (copy-file (expand-file-name "figures/weight.png" prettytex-test-examples)
                    "figures/weight.png"))
       (save-window-excursion
         (with-temp-buffer
           (switch-to-buffer (current-buffer))
           (insert-file-contents ,name)
           (setq buffer-file-name (expand-file-name ,name))
           (buffer-enable-undo)
           (set-buffer-modified-p nil)
           (goto-char 1)
           (let ((org-mode-hook '(prettytex-setup))
                 (LaTeX-mode-hook '(prettytex-setup))
                 (prettytex-org-math-only nil)
                 (prettytex-font-size 14)
                 (prettytex-latex-use-configured-size t)
                 (prettytex-auto-preview nil)
                 (source (buffer-string)))
             (if (string-suffix-p ".org" ,name) (org-mode) (LaTeX-mode))
             (should prettytex--adapter)
             (should (eq prettytex-display 'pretty))
             (jit-lock-fontify-now)
             (redisplay t)
             ,@body
             (prettytex-disable)
             (should-not (buffer-modified-p))
             (should (equal (buffer-string) source))))))))

(ert-deftest prettytex-portable-examples ()
  (dolist (pair '(("typography-demo.org" . "\\(F^{2^m}\\)") ("tables.tex" . "$2^4=16$")))
    (prettytex-test-portable-file (car pair)
      (let* ((pos (1- (save-excursion (search-forward (cdr pair)))))
             (shown (get-char-property pos 'display)))
        (should (stringp shown))
        (goto-char pos)
        (prettytex--move)
        (should-not (get-char-property pos 'display))
        (goto-char 1)
        (prettytex--move)
        (should (equal (get-char-property pos 'display) shown))
        (let ((inhibit-message nil))
          (message "%s line %s, 14 pt, %s" (car pair) (line-number-at-pos pos)
                   (string-trim (prettytex--doctor-fonts))))))))

(ert-deftest prettytex-portable-graphics ()
  (prettytex-test-portable-file "graphics.tex"
    (let* ((owner (car prettytex--graphics))
           (pos (overlay-start owner))
           (width (car (image-size (get-char-property pos 'display) t))))
      (split-window-right)
      (prettytex--graphics-resize (selected-window))
      (redisplay t)
      (should (< (car (image-size (get-char-property pos 'display) t)) width))
      (delete-other-windows)
      (prettytex--graphics-resize (selected-window))
      (should (= (car (image-size (get-char-property pos 'display) t)) width)))))

(ert-deftest prettytex-portable-algorithm ()
  (prettytex-test-portable-file "algorithms.org"
    (let* ((start (save-excursion (search-forward "\\begin{algorithm}") (match-beginning 0)))
           (step (save-excursion (search-forward "$s \\gets s+1$") (match-beginning 0)))
           (hit (catch 'found
                  (cl-loop for y from 3 below (window-body-height nil t) by 6 do
                           (cl-loop for x from 1 below (window-body-width nil t) by 5 do
                                    (when-let* ((pos (posn-at-x-y x y))
                                                (part (posn-string pos))
                                                ((< (cdr part) (length (car part))))
                                                (offset (get-text-property
                                                         (cdr part) 'prettytex-cell (car part)))
                                                ((= step (+ start offset))))
                                      (throw 'found pos)))))))
      (should hit)
      (prettytex-edit-table-cell (list 'mouse-1 hit))
      (should (= step (point)))
      (search-forward "s+1")
      (undo-boundary) (insert "0") (undo-boundary)
      (goto-char 1)
      (prettytex--move)
      (should (string-search "10" (prettytex-test-pseudocode "algorithm")))
      (undo-only 1))))

(ert-deftest prettytex-portable-report ()
  (prettytex-test-portable-file "tables.tex"
    (let ((origin (current-buffer)) (tick (buffer-chars-modified-tick)))
      (prettytex-doctor)
      (unwind-protect
          (progn
            (should (derived-mode-p 'special-mode))
            (should buffer-read-only)
            (should (string-search "tables.tex" (buffer-string)))
            (should (string-search "14 пт" (buffer-string)))
            (with-selected-window (get-buffer-window origin) (forward-line 1))
            (revert-buffer nil t)
            (should (string-search "строка 2" (buffer-string))))
        (when (eq prettytex--doctor-source origin) (kill-buffer)))
      (switch-to-buffer origin)
      (should (= tick (buffer-chars-modified-tick))))))

(provide 'portable)
;;; portable.el ends here
