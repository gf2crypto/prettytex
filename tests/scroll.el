;;; scroll.el --- Time viewport changes in a graphical Emacs -*- lexical-binding: t; -*-

;;; Commentary:
;; Load in a fresh graphical Emacs with -Q.  Only aggregates are logged.
;; The input files are read as plain text in temporary buffers.

;;; Code:
(require 'prettytex-org)

(defun prettytex-scroll-pass (input pretty)
  (let ((org-inhibit-startup t) (org-mode-hook nil)
        (org-src-fontify-natively nil) (prettytex-time-budget nil)
        (gc-cons-threshold (* 64 1024 1024)))
    (save-window-excursion
      (with-temp-buffer
        (org-mode)
        (if (integerp input)
            (dotimes (i input)
              (insert (format "Text \\(x_{%d}+\\vect{a}\\in\\mathbb{F}_{q^m}\\) text.\n\n" i)))
          (insert-file-contents input))
        (setq-local truncate-lines t)
        (goto-char 1)
        (switch-to-buffer (current-buffer))
        (font-lock-mode 1)
        (when pretty (prettytex-org-mode 1))
        (set-window-start nil 1)
        (redisplay t)
        (let ((start (current-time)) (n 0))
          (while (and (< n 20) (zerop (forward-line 20)) (not (eobp)))
            (set-window-start nil (point))
            (redisplay t)
            (cl-incf n))
          (let ((elapsed (* 1000.0 (float-time (time-subtract (current-time) start)))))
            (unless (and (= n 20) (or (not pretty)
                                       (cl-some (lambda (ov) (overlay-get ov 'prettytex-math))
                                                (overlays-in 1 (point)))))
              (error "Insufficient text or empty preview"))
            (/ elapsed n)))))))

(defun prettytex-scroll-report (&rest real-files)
  "Compare scrolling with Org and Pretty using synthetic and REAL-FILES."
  (unless (display-graphic-p) (user-error "A graphical frame is required"))
  (delete-other-windows)
  (prettytex-reload-commands (locate-library "prettytex-user.el"))
  (message "Window: %d columns, %d lines" (window-body-width) (window-body-height))
  (prettytex-scroll-pass 1000 t)
  (cl-loop for input in (append '(1000 5000 10000) real-files)
           for i from 1
           do (dolist (pretty '(nil t))
                (let ((runs (sort (cl-loop repeat 3 collect (prettytex-scroll-pass input pretty)) #'<)))
                  (message "%s %s %.2f [%.2f,%.2f]"
                           (if (integerp input) input (format "real%d" (- i 3)))
                           (if pretty "Pretty" "Org") (cadr runs) (car runs) (nth 2 runs))))))

(provide 'scroll)
;;; scroll.el ends here
