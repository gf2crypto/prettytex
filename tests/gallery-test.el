;;; gallery-test.el --- Check the gallery and its bundled references -*- lexical-binding: t; -*-

(require 'ert)
(require 'prettytex-gallery)

(ert-deftest prettytex-gallery-operator-forms ()
  "Compare local notation to the actual input used for the LaTeX references."
  (require 'prettytex-org)
  (with-temp-buffer
    (org-mode)
    (insert "#+LATEX_HEADER: \\let\\savedSum\\sum\n"
            "#+LATEX_HEADER: \\renewcommand{\\sum}{\\displaystyle\\savedSum}\n"
            "#+LATEX_HEADER: \\DeclareMathOperator{\\ringop}{\\circ}\n"
            "#+LATEX_HEADER: \\DeclareMathOperator{\\logicop}{\\scriptstyle{\\mathsf{AND}}}\n"
            "#+LATEX_HEADER: \\newcommand{\\repeatSign}[1]{#1\\nobreak"
            "\\discretionary{}{\\hbox{\\(#1\\)}}{}}\n")
    (prettytex-org-mode 1)
    (prettytex-refresh-preamble)
    (dolist (entry '(("sum" . "\\sum_{i=1}^{n} x_i^2")
                     ("operators" . "u\\ringop v\\quad x\\logicop y")
                     ("inclusion" . "A\\repeatSign{\\nsubseteq} B\\qquad C\\nsupseteq D")))
      (let* ((sample (assoc (car entry) prettytex-gallery--samples))
             (context (nth 3 sample))
             (local (prettytex-gallery--render (cdr entry) context))
             (reference (let ((prettytex--auto-rules nil))
                          (prettytex-gallery--render (nth 2 sample) context))))
        (should-not (eq (get-text-property 0 'face local) 'warning))
        (should (equal local reference))))
    (prettytex-org-mode -1)))

(ert-deftest prettytex-gallery-samples ()
  (dolist (sample prettytex-gallery--samples)
    (let ((file (expand-file-name (concat (car sample) ".svg") prettytex-gallery--directory)))
      (should (file-regular-p file))
      (with-temp-buffer
        (insert-file-contents file)
        (should (search-forward "<path " nil t))
        (should-not (re-search-forward "<\\(image\\|script\\|text\\)\\b\\|href=['\"][^#]" nil t))))
    (let ((rendered (prettytex-gallery--render (nth 2 sample) (nth 3 sample))))
      (should (stringp rendered))
      (should-not (eq (get-text-property 0 'face rendered) 'warning)))))

(ert-deftest prettytex-gallery-navigation ()
  (with-temp-buffer
    (prettytex-gallery-mode)
    (prettytex-gallery--refresh)
    (should buffer-read-only)
    (should-not (buffer-modified-p))
    (let ((first (car prettytex-gallery--starts))
          (last (car (last prettytex-gallery--starts))))
      (should (length= prettytex-gallery--starts (length prettytex-gallery--samples)))
      (prettytex-gallery-next)
      (should (= (point) first))
      (prettytex-gallery-previous)
      (should (= (point) last))
      (prettytex-gallery-next)
      (should (= (point) first))
      (revert-buffer nil t)
      (should (= (point) first)))))

(ert-deftest prettytex-gallery-window ()
  (skip-unless (and (display-graphic-p) (image-type-available-p 'svg)))
  (save-window-excursion
    (with-temp-buffer
      (insert "Original.\n")
      (let ((source (current-buffer)) (tick (buffer-chars-modified-tick)))
        (switch-to-buffer source)
        (prettytex-gallery)
        (unwind-protect
            (progn
              (redisplay t)
              (should (derived-mode-p 'prettytex-gallery-mode))
              (dolist (pos prettytex-gallery--starts)
                (goto-char pos)
                (search-forward "Эталон")
                (skip-chars-forward " ")
                (let* ((image (get-text-property (1- (point)) 'display))
                       (size (and (eq (car-safe image) 'image) (image-size image t))))
                  (should size)
                  (should (< 0 (car size) 600))
                  (should (< 0 (cdr size) 300))))
              (should (= tick (with-current-buffer source (buffer-chars-modified-tick)))))
          (kill-buffer (current-buffer)))))))

(provide 'gallery-test)
;;; gallery-test.el ends here
