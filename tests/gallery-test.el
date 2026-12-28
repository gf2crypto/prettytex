;;; gallery-test.el --- Check the gallery and its bundled references -*- lexical-binding: t; -*-

(require 'ert)
(require 'prettytex-gallery)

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
