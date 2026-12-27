;;; graphics-real.el --- Opt-in picture tests in a clean GUI -*- lexical-binding: t; -*-

(require 'structure-test)

(defun prettytex-test--wait-for-pictures ()
  (with-timeout (40 (ert-fail "Picture timeout"))
    (while (progn
             (dolist (ov (prettytex-test--previews)) (prettytex--preview-start ov))
             (or prettytex--preview-process prettytex--vector-process
                 (cl-some (lambda (ov) (eq (overlay-get ov 'prettytex-preview) 'pending))
                          (prettytex-test--previews))))
      (accept-process-output nil 0.1)))
  (redisplay t))

(ert-deftest prettytex-real-pictures ()
  (should (display-graphic-p))
  (dolist (engine '("pdflatex" "xelatex"))
    (prettytex-test-project
      (make-directory "figures")
      (dolist (name '("plots.tex" "figures/square.tikz"))
        (copy-file (expand-file-name name prettytex-test-examples) name))
      (save-window-excursion
        (switch-to-buffer (prettytex-test--open "plots.tex"))
        (let ((source (buffer-string)) (history buffer-undo-list)
              (prettytex-auto-preview t))
          (prettytex-latex-appearance-mode 1)
          (prettytex-set-display 'hybrid)
          (setf (prettytex-build-engine prettytex-current-build) engine)
          (jit-lock-fontify-now)
          (should-not (prettytex-test--previews))
          (prettytex-trust-build)
          (jit-lock-fontify-now)
          (redisplay t)
          (should (length= (prettytex-test--previews) 2))
          (prettytex-test--wait-for-pictures)
          (dolist (ov (prettytex-test--previews))
            (should (eq (overlay-get ov 'prettytex-preview) 'ready))
            (let* ((image (overlay-get ov 'display)) (size (image-size image t)))
              (message "%s TikZ preview %S" engine size)
              (should (< 30 (car size) 550))
              (should (< 30 (cdr size) 350))
              (goto-char (+ 2 (overlay-start ov)))
              (prettytex--move)
              (should-not (overlay-get ov 'display))
              (should-not (overlay-get ov 'before-string))
              (goto-char 1)
              (prettytex--move)
              (should (eq image (overlay-get ov 'display)))))
          (prettytex-toggle-graphics)
          (should-not (prettytex-test--previews))
          (prettytex-toggle-graphics)
          (jit-lock-fontify-now)
          (prettytex-test--dispatch)
          (should-not prettytex--preview-process)
          (should (length= (prettytex-test--previews) 2))
          (prettytex-disable)
          (should (equal source (buffer-string)))
          (should (eq history buffer-undo-list))
          (should-not (buffer-modified-p)))))))

(ert-deftest prettytex-real-vector-pair ()
  (should (display-graphic-p))
  (prettytex-test-project
    (prettytex-test--write "blue.svg"
      (concat "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"40\" height=\"20\">"
              "<rect width=\"40\" height=\"20\" fill=\"blue\"/></svg>"))
    (prettytex-test--write "red.tex"
      (concat "\\documentclass{article}\n\\usepackage{xcolor}\n"
              "\\begin{document}\\color{red}\\rule{2cm}{1cm}\\end{document}"))
    (should (equal 0 (call-process "pdflatex" nil nil nil "-no-shell-escape"
                                   "-halt-on-error" "red.tex")))
    (prettytex-test--write "main.tex"
      (concat "\\documentclass{article}\n\\begin{document}\nIntro.\n"
              "\\begin{figure*}[ht]\n  \\centering\n"
              "\\begin{subfigure}[b]{.45\\linewidth}\n"
              "\\includegraphics[width=\\linewidth]{red}\n\\caption{First}\n"
              "\\end{subfigure}\\hfill\n"
              "\\begin{subfigure}[b]{.45\\linewidth}\n"
              "\\includegraphics[width=\\linewidth]{blue.svg}\n\\caption{Second}\n"
              "\\end{subfigure}\n\\caption{Both}\n\\end{figure*}\n\\end{document}"))
    (save-window-excursion
      (switch-to-buffer (prettytex-test--open "main.tex"))
      (let ((source (buffer-string)))
        (prettytex-latex-appearance-mode 1)
        (jit-lock-fontify-now)
        (prettytex-test--wait-for-pictures)
        (should (length= prettytex--graphics 2))
        (should (length= prettytex--vector-cache 2))
        (should (length= (prettytex-test-markers 'figure-marker) 3))
        (let* ((group (car (prettytex-test-markers 'subfigures)))
               (row (and group (overlay-get group 'before-string))))
          (should group)
          ;; Check redisplayed glyphs, not just the cached image specs.
          (dolist (x (list (/ (window-body-width nil t) 4)
                           (/ (* 3 (window-body-width nil t)) 4)))
            (should (cl-loop for y from 0 below (window-body-height nil t) by 12
                             thereis (posn-image (posn-at-x-y x y)))))
          (should (string-search "First" row))
          (should (string-search "Second" row))
          (should (= (cl-count ?\n row) 1))
          (should (<= (string-pixel-width (car (split-string row "\n")))
                      (window-body-width nil t)))
          (goto-char 1)
          (search-forward "First")
          (prettytex--structure-move)
          (should-not (overlay-get group 'before-string))
          (should-not (get-char-property (point) 'display))
          (goto-char 1)
          (prettytex--structure-move)
          (should (overlay-get group 'before-string))
          (prettytex--columns-fit group 40 400)
          (should (= (cl-count ?\n (overlay-get group 'before-string)) 3))
          (prettytex-toggle-graphics)
          (should-not (overlay-buffer group))
          (should-not (prettytex-test-markers 'figure-marker))
          (should-not prettytex--graphics))
        (prettytex-toggle-graphics)
        (jit-lock-fontify-now)
        (should (prettytex-test-markers 'subfigures))
        (should-not prettytex--vector-process)
        (goto-char 1)
        (search-forward "First")
        (insert " caption")
        (goto-char 1)
        (prettytex--structure-move)
        (jit-lock-fontify-now)
        (should (string-search
                 "First caption"
                 (overlay-get (car (prettytex-test-markers 'subfigures)) 'before-string)))
        (undo-boundary)
        (undo-only 1)
        (setq prettytex--vector-cache nil)
        (prettytex-toggle-graphics)
        (prettytex-toggle-graphics)
        (jit-lock-fontify-now)
        (let ((proc prettytex--vector-process))
          (should proc)
          (prettytex-set-display 'source)
          (should-not (process-live-p proc))
          (should-not prettytex--vector-process))
        (should (equal source (buffer-string)))
        (should-not (buffer-modified-p))))))

(provide 'graphics-real)
;;; graphics-real.el ends here
