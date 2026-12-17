;;; latex-test.el --- Source and Pretty in AUCTeX -*- lexical-binding: t; -*-

(require 'ert)
(require 'prettytex)

(defmacro prettytex-test-latex (text &rest body)
  (declare (indent 1))
  `(progn
     (skip-unless (locate-library "tex"))
     (require 'tex)
     (require 'latex)
     (with-temp-buffer
       (insert ,text)
       (LaTeX-mode)
       (goto-char 1)
       (let ((prettytex-time-budget nil))
         (prettytex-latex-mode 1)
         (jit-lock-fontify-now)
         ,@body))))

(defun prettytex-test-math ()
  (mapcar (lambda (ov) (overlay-get ov 'display))
          (sort (cl-remove-if-not (lambda (ov) (overlay-get ov 'prettytex-math))
                                  (overlays-in (point-min) (point-max)))
                (lambda (a b) (< (overlay-start a) (overlay-start b))))))

(ert-deftest prettytex-latex-idle-edit ()
  (save-window-excursion
    (prettytex-test-latex "First $a$.\nThen $x+1$ and $b$.\n"
      (switch-to-buffer (current-buffer))
      (let ((neighbor (cdr (get-char-property-and-overlay (search-forward "$a") 'prettytex-math)))
            (origin (search-forward "$x"))
            (tick (buffer-chars-modified-tick)))
        (prettytex--move)
        (should-not (get-char-property origin 'display))
        (should (timerp prettytex--idle-timer))
        (cancel-timer prettytex--idle-timer)
        (prettytex--show-at-rest (current-buffer))
        (should (equal (get-char-property origin 'display) "x+1"))
        (prettytex--move)
        (prettytex--fontify 1 (point-max))
        (should (eq (overlay-buffer prettytex--idle-overlay) (current-buffer)))
        (should (= (point) origin))
        (should (= tick (buffer-chars-modified-tick)))
        (run-hooks 'pre-command-hook)
        (should-not (get-char-property origin 'display))
        (should (= (point) origin))
        (insert "2")
        (prettytex--move)
        (should (search-backward "$x2" nil t))
        (goto-char (1+ origin))
        (cancel-timer prettytex--idle-timer)
        (prettytex--show-at-rest (current-buffer))
        (should (equal (get-char-property (point) 'display) "x2+1"))
        (run-hooks 'pre-command-hook)
        (backward-char)
        (prettytex--move)
        (should (= (point) origin))
        (should-not (get-char-property (point) 'display))
        (end-of-line)
        (prettytex--move)
        (should-not prettytex--idle-timer)
        (should (equal (prettytex-test-math) '("a" "x2+1" "b")))
        (should (overlay-buffer neighbor))))))

(ert-deftest prettytex-latex-idle-incomplete-formula ()
  (save-window-excursion
    (prettytex-test-latex "First $x$ and $y$.\n"
      (switch-to-buffer (current-buffer))
      (search-forward "$x")
      (prettytex--move)
      (insert "\\")
      (cancel-timer prettytex--idle-timer)
      (prettytex--show-at-rest (current-buffer))
      (should-not prettytex--idle-overlay)
      (should (equal (prettytex-test-math) '("y")))
      (insert "alpha")
      (prettytex--move)
      (cancel-timer prettytex--idle-timer)
      (prettytex--show-at-rest (current-buffer))
      (should (equal (prettytex-test-math) '("xα" "y")))
      (prettytex-set-display 'source)
      (should-not prettytex--idle-overlay)
      (should-not (prettytex-test-math)))))

(ert-deftest prettytex-latex-stable-neighbors ()
  (prettytex-test-latex
      "First $x$ and $a$.\nSecond $y$.\nLast words $z$ and $b$.\n"
    (let ((all (prettytex-test-math)))
      (should (equal all '("x" "a" "y" "z" "b")))
      (search-forward "Last ")
      (cl-letf (((symbol-function 'prettytex--render)
                 (lambda (&rest _) (ert-fail "Rendered an unchanged neighbor"))))
        (insert "\n")
        (should (cl-every #'eq all (prettytex-test-math)))
        (jit-lock-fontify-now)
        (delete-char -1)
        (jit-lock-fontify-now)
        (should (cl-every #'eq all (prettytex-test-math)))
        ;; Leave a queued edit for the next pass, when the closing
        ;; dollar is temporarily escaped.
        (insert "more ")
        (search-forward "$z")
        (prettytex--move)
        (dolist (part '("\\" "alpha" "\n" "1"))
          (insert part)
          (prettytex--move)
          (should (equal (prettytex-test-math) '("x" "a" "y" "b")))
          (prettytex--fontify (point-min) (point-max))
          (should (equal (prettytex-test-math) '("x" "a" "y" "b")))))
      (end-of-line)
      (prettytex--move)
      (should (equal (prettytex-test-math) '("x" "a" "y" "zα1" "b"))))))

(ert-deftest prettytex-latex-recheck-neighbor-context ()
  (prettytex-test-latex "First $x$.\nNext $y$.\nLast $z$.\n"
    (search-forward "Next ")
    (insert "%")
    (jit-lock-fontify-now)
    (should (equal (prettytex-test-math) '("x" "z")))
    (delete-char -1)
    (backward-char)
    (jit-lock-fontify-now)
    (should (equal (prettytex-test-math) '("x" "y" "z")))
    (search-forward "$y$")
    (delete-char -1)
    (should-not (member "y" (prettytex-test-math)))
    (insert "$")
    (jit-lock-fontify-now)
    (should (equal (prettytex-test-math) '("x" "y" "z")))))

(ert-deftest prettytex-latex-new-outer-delimiters ()
  (prettytex-test-latex "Above $a$.\n$x$\nBelow $b$.\n"
    (forward-line)
    (insert "$")
    (end-of-line)
    (insert "$")
    (jit-lock-fontify-now)
    (should (equal (prettytex-test-math) '("a" "x" "b")))
    (let ((ov (cdr (get-char-property-and-overlay (line-beginning-position)
                                                   'prettytex-math))))
      (should (overlay-get ov 'prettytex-standalone))
      (should (= (point) (overlay-end ov))))))

(ert-deftest prettytex-latex-newline-by-environment ()
  (prettytex-test-latex
      "Above $a$.\n\\begin{equation}\\label{eq:x}x\\end{equation}\nBelow $b$.\n"
    (search-forward "\\label{eq:x}")
    (insert "\n")
    (should-not prettytex--master-timer)
    (search-forward "\\end{equation}")
    (insert "\n")
    (should-not prettytex--master-timer)
    (search-backward "eq:x")
    (insert "new")
    (should prettytex--master-timer)))

(ert-deftest prettytex-latex-delimiters ()
  (prettytex-test-latex
      (concat "Cost \\$5 and $x_{i_{j}}$ or $$\\alpha$$.\n"
              "\\(a\\) \\[b\\] \\begin{math}c\\end{math}\n"
              "\\begin{displaymath}d\\end{displaymath}\n"
              "\\begin{equation*}x=1\\end{equation*}\n"
              "\\begin{align*}x&=1\\\\y&=2\\end{align*}\n"
              "\\[A=\\begin{pmatrix}1&2\\end{pmatrix}\\]\n"
              "\\\\$z$ and \\(\\unknown{x}\\) and $w$$v$.")
    (should (equal (prettytex-test-math)
                   '("x_{i_{j}}" "α" "a" "b" "c" "d" "x=1" "x=1\ny=2" "A=(1 2)" "z" "w" "v")))
    (prettytex-set-display 'hybrid)
    (should (eq prettytex-display 'hybrid))
    (should-not prettytex--preview-process)
    (prettytex-set-display 'source)
    (should-not (prettytex-test-math))))

(ert-deftest prettytex-latex-literal-areas ()
  (prettytex-test-latex
      (concat "% \\begin{document}\n\\documentclass{article}\n\\title{$t$}\n"
              "\\begin{document}\n% $x$ and $\n$a$ \\verb|$| $b$\n"
              "\\begin{verbatim}\n\\(c\\)\n\\end{verbatim}\n"
              "\\begin{minted}{text}\n\n$x$\n\\end{minted}\n"
              "\\begin{lstlisting}\n$code$\n\\end{lstlisting}\n"
              "\\newcommand{\\demo}[1][$u$]{\\textbf{\n$v$}}\n"
              "\\renewcommand{\\demo}%\n[1]%\n{$v$}\n"
              "\\def\\old#1{\\(p\\)} \\NewDocumentCommand{\\Y}{m}{$y$}\n"
              "\\newenvironment{demo}{$u$}{$v$} \\verb*+$q$+\n"
              "\\begin{proof}A $d$ here.\\end{proof}\n"
              "\\end{document}\n$e$\n")
    (should (equal (prettytex-test-math) '("a" "b" "d")))))

(ert-deftest prettytex-latex-malformed ()
  (prettytex-test-latex
      (concat "A $x\n\nA $x and $y$\n\nB \\(y\\]\n\nC \\begin{align}z\\end{equation}\n\n"
              "\\[\\begin{matrix}a\\end{pmatrix}\\]\n\n"
              "\\[x% \\]\n+y\\]\n\nD $\\unknown$ E $z$ F $$incomplete")
    (should (equal (prettytex-test-math) '("z")))))

(ert-deftest prettytex-latex-edit-and-undo ()
  (prettytex-test-latex "A $x_{i}$ and $y$. End."
    (let ((source (buffer-string)) (kill-ring nil) (kill-ring-yank-pointer nil)
          (interprogram-cut-function nil) (interprogram-paste-function nil))
      (set-buffer-modified-p nil)
      (buffer-enable-undo)
      (search-forward "$x_{i}$")
      (copy-region-as-kill (match-beginning 0) (point))
      (should (equal (car kill-ring) "$x_{i}$"))
      (backward-char 2)
      (prettytex--move)
      (should (equal (prettytex-test-math) '("y")))
      (insert "j")
      (undo-boundary)
      (goto-char (point-max))
      (prettytex--move)
      (jit-lock-fontify-now)
      (should (equal (prettytex-test-math) '("x_{ij}" "y")))
      (undo-only)
      (goto-char 1)
      (prettytex--move)
      (jit-lock-fontify-now)
      (should (equal (prettytex-test-math) '("x_{i}" "y")))
      (let ((history buffer-undo-list))
        (prettytex-set-display 'source)
        (prettytex-set-display 'pretty)
        (prettytex-latex-mode -1)
        (should-not (prettytex-test-math))
        (should-not prettytex--adapter)
        (should-not (memq #'prettytex-latex--before-change before-change-functions))
        (should (eq history buffer-undo-list))
        (should-not (buffer-modified-p))
        (should (equal source (buffer-string)))))))

(ert-deftest prettytex-latex-pairing-across-jit-boundaries ()
  (prettytex-test-latex "Before\n\\[\nx^2\n\\]\nAfter.\n\nLast $y$."
    (prettytex--clear)
    (search-forward "x^2")
    (let ((inside (point)))
      (goto-char 1)
      (prettytex--fontify inside (1+ inside))
      (should (equal (prettytex-test-math) '("x^{2}"))))
    (jit-lock-refontify)
    (jit-lock-fontify-now)
    (search-forward "\\]")
    (delete-char -2)
    (jit-lock-fontify-now)
    (should (equal (prettytex-test-math) '("y")))
    (insert "\\]")
    (goto-char 1)
    (jit-lock-fontify-now)
    (should (equal (prettytex-test-math) '("x^{2}" "y")))))

(ert-deftest prettytex-latex-foreign-display ()
  (prettytex-test-latex "A $\\alpha$ B $z$."
    (require 'tex-fold)
    (TeX-fold-mode 1)
    (TeX-fold-region 1 (point-max))
    (let ((fold (seq-find (lambda (ov) (eq (overlay-get ov 'category) 'TeX-fold))
                          (overlays-in 1 (point-max))))
          (preview (make-overlay 15 16)))
      (should fold)
      (should (equal (prettytex-test-math) '("z")))
      (TeX-fold-clearout-buffer)
      (jit-lock-fontify-now)
      (should (equal (prettytex-test-math) '("α" "z")))
      (TeX-fold-region 1 (point-max))
      (setq fold (seq-find (lambda (ov) (eq (overlay-get ov 'category) 'TeX-fold))
                           (overlays-in 1 (point-max))))
      (overlay-put preview 'preview-state 'inactive)
      (prettytex--refresh)
      (should-not (prettytex-test-math))
      (prettytex-latex-mode -1)
      (should (overlay-buffer fold))
      (should (overlay-buffer preview)))))

(ert-deftest prettytex-latex-source-edits-and-locality ()
  (prettytex-test-latex "A $x_1$\nB $y$\n\nEnd."
    (let ((other (seq-find (lambda (ov) (equal (overlay-get ov 'display) "y"))
                           (overlays-in 1 (point-max)))))
      (search-forward "1")
      (insert "2")
      (goto-char 1)
      (jit-lock-fontify-now)
      (should (overlay-buffer other)))
    (prettytex-set-display 'source)
    (goto-char 1)
    (insert "\\begin{verbatim}\n")
    (goto-char (point-max))
    (insert "\n\\end{verbatim}\nC $z$.")
    (prettytex-set-display 'pretty)
    (jit-lock-fontify-now)
    (should (equal (prettytex-test-math) '("z")))))

(ert-deftest prettytex-latex-document-boundary-edit ()
  (prettytex-test-latex "Title $x$\n\n\nBody $y$."
    (should (equal (prettytex-test-math) '("x" "y")))
    (forward-line 2)
    (insert "\\begin{document}")
    (jit-lock-fontify-now)
    (should (equal (prettytex-test-math) '("y")))
    (delete-region (line-beginning-position) (point))
    (jit-lock-fontify-now)
    (should (equal (prettytex-test-math) '("x" "y")))))

(ert-deftest prettytex-latex-prettified-symbols ()
  (prettytex-test-latex "A $\\alpha+x_i$ and $y_i$."
    (setq-local prettify-symbols-alist '(("\\alpha" . ?α)))
    (prettify-symbols-mode 1)
    (font-lock-ensure)
    (should (get-text-property 4 'composition))
    (should (equal (prettytex-test-math) '("y_{i}")))
    (prettytex-latex-mode -1)
    (should (get-text-property 4 'composition))))

(defconst prettytex-test-examples
  (expand-file-name "../examples/" (file-name-directory (or load-file-name buffer-file-name))))

(ert-deftest prettytex-latex-article-chapter ()
  (prettytex-test-latex
      (with-temp-buffer
        (insert-file-contents (expand-file-name "singleton/chapters/general.tex"
                                                prettytex-test-examples))
        (buffer-string))
    (should (equal (prettytex-test-math) '("q" "q")))
    (let ((prettytex--rules (make-hash-table :test #'equal)))
      (load (expand-file-name "prettytex-singleton.el" prettytex-test-examples) nil t)
      (prettytex-singleton-setup)
      (jit-lock-fontify-now)
      (should (equal (prettytex-test-math) '("𝔽_{q}" "q" "𝔽_{q}" "q"))))))

(defun prettytex-test-pair-buffer (orgp)
  "Prepare a synthetic buffer, expanding the one known Org include in memory."
  (setq default-directory (expand-file-name "singleton/" prettytex-test-examples))
  (insert-file-contents (if orgp "singleton.org" "singleton.tex"))
  (when orgp
    (search-forward "#+INCLUDE: \"bound.org\"")
    (replace-match "" t t)
    (insert-file-contents "bound.org"))
  (goto-char 1)
  (if orgp (org-mode) (LaTeX-mode))
  (font-lock-ensure)
  (set-buffer-modified-p nil)
  (buffer-enable-undo))

(defun prettytex-test-formula-size (ov)
  "Measure OV without moving point or counting the surrounding block border."
  (save-excursion
    (save-restriction
      (narrow-to-region (overlay-start ov) (overlay-end ov))
      ;; Narrowing makes inline math the first text on a synthetic line.
      ;; Exclude the line prefix that Reading adds to the whole paragraph.
      (let ((mask (when (get-char-property (point-min) 'line-prefix)
                    (make-overlay (point-min) (point-max)))))
        (unwind-protect
            (progn
              (when mask
                (overlay-put mask 'priority 1000)
                (overlay-put mask 'line-prefix ""))
              (window-text-pixel-size (get-buffer-window) nil nil 4096))
          (when mask (delete-overlay mask)))))))

(defun prettytex-test-rendered-formulas ()
  "Read all rendered formulas with properties and graphical dimensions."
  (mapcar (lambda (ov)
            (list (overlay-get ov 'before-string) (overlay-get ov 'display)
                  (when (display-graphic-p) (prettytex-test-formula-size ov))))
          (sort (cl-remove-if-not (lambda (ov) (overlay-get ov 'prettytex-math))
                                  (overlays-in 1 (point-max)))
                (lambda (a b) (< (overlay-start a) (overlay-start b))))))

(defun prettytex-test-pair-output (auto)
  (let ((source (buffer-string))
        (undo buffer-undo-list))
    (if auto
        (progn
          (prettytex-set-display 'pretty)
          (when (derived-mode-p 'org-mode) (prettytex-refresh-preamble)))
      (prettytex-singleton-setup))
    (jit-lock-fontify-now)
    (redisplay t)
    (prog1
        (prettytex-test-rendered-formulas)
      (should-not (buffer-modified-p))
      (should (eq undo buffer-undo-list))
      (should (equal source (buffer-string))))))

(ert-deftest prettytex-latex-singleton-pair ()
  "Compare both documents in neighboring windows, including rendering properties."
  (skip-unless (locate-library "tex"))
  (prettytex-test-compare-pair nil))

(ert-deftest prettytex-master-singleton-pair ()
  "Compare the same pair using only the definitions in each document."
  (skip-unless (locate-library "tex"))
  (prettytex-test-compare-pair t))

(defun prettytex-test-compare-pair (auto)
  (require 'org)
  (require 'tex)
  (require 'latex)
  (require 'prettytex-org)
  (require 'prettytex-latex)
  (let ((prettytex--rules (make-hash-table :test #'equal))
        (prettytex-time-budget nil)
        (prettytex-org-auto-preamble auto)
        (prettytex-auto-profile-function nil)
        (native-comp-jit-compilation nil)
        calls)
    (unless auto (load (expand-file-name "prettytex-singleton.el" prettytex-test-examples) nil t))
    (save-window-excursion
      (delete-other-windows)
      ;; Centering spaces are relative to the window's pixel width.
      (let ((bottom (split-window-below)))
        (with-temp-buffer
          (let ((org-buffer (current-buffer)))
            (switch-to-buffer org-buffer)
            (prettytex-test-pair-buffer t)
            (with-temp-buffer
              (let ((tex-buffer (current-buffer)))
                (set-window-buffer bottom tex-buffer)
                (prettytex-test-pair-buffer nil)
                (cl-flet ((external (&rest args) (push (car args) calls) (error "External process")))
                  (cl-letf (((symbol-function 'call-process) #'external)
                            ((symbol-function 'make-process) #'external)
                            ((symbol-function 'start-process) #'external))
                    (let ((org (with-current-buffer org-buffer (prettytex-test-pair-output auto)))
                          (tex (with-selected-window bottom (prettytex-test-pair-output auto))))
                      (should-not calls)
                      (should (length= org 21))
                      (should (length= tex 21))
                      (cl-mapc (lambda (a b)
                                 (should (equal-including-properties (car a) (car b)))
                                 (should (equal-including-properties (cadr a) (cadr b)))
                                 (when (display-graphic-p)
                                   (should (> (car (nth 2 a)) 0)))
                                 (should (equal (nth 2 a) (nth 2 b))))
                               org tex))))))))))))

(ert-deftest prettytex-latex-window-edit ()
  "Exercise the display lifecycle in a real window, including on graphical frames."
  (save-window-excursion
    (prettytex-test-latex "A $x_2"
      (switch-to-buffer (current-buffer))
      (redisplay t)
      (should-not (prettytex-test-math))
      (goto-char (point-max))
      (insert "$")
      (jit-lock-fontify-now)
      (redisplay t)
      (let ((shown (car (prettytex-test-math)))
            (kill-ring nil) (kill-ring-yank-pointer nil) (interprogram-cut-function nil) (interprogram-paste-function nil))
        (should shown)
        (search-backward "$x_2$")
        (copy-region-as-kill (point) (match-end 0))
        (should (equal (car kill-ring) "$x_2$"))
        (prettytex--move)
        (should-not (prettytex-test-math))
        (search-forward "2")
        (buffer-enable-undo)
        (set-buffer-modified-p nil)
        (delete-char -1)
        (insert "3")
        (undo-boundary)
        (goto-char (point-max))
        (prettytex--move)
        (jit-lock-fontify-now)
        (redisplay t)
        (should (string-match-p "3" (car (prettytex-test-math))))
        (undo-only)
        (goto-char 1)
        (prettytex--move)
        (jit-lock-fontify-now)
        (should (equal-including-properties shown (car (prettytex-test-math))))
        (should-not (buffer-modified-p))
        (goto-char (point-max))
        (delete-char -1)
        (jit-lock-fontify-now)
        (should-not (prettytex-test-math))
        (prettytex-latex-mode -1)
        (should (equal (buffer-string) "A $x_2"))))))

(provide 'latex-test)
;;; latex-test.el ends here
