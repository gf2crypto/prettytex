;;; edit-bench.el --- Measure interactive work in a LaTeX project -*- lexical-binding: t; -*-

;;; Commentary:
;; In an isolated graphical Emacs with -Q load this file and call
;; (prettytex-edit-report master chapter neighbor) with three local paths.
;; Only aggregate timings and counters are returned.  No file is visited.

;;; Code:
(require 'tex)
(require 'latex)
(require 'prettytex-latex-appearance)
(require 'prettytex-typography)

(defun prettytex-edit--open (file master enabled)
  (let ((LaTeX-mode-hook nil) (TeX-parse-self nil) (TeX-auto-save nil))
    (LaTeX-mode)
    (prettytex--insert-version file (prettytex--version file))
    (setq buffer-file-name file default-directory (file-name-directory file))
    (setq-local TeX-master master)
    (set-visited-file-modtime)
    (set-buffer-modified-p nil)
    (goto-char 1)
    (visual-line-mode 1)
    (font-lock-mode 1)
    (unless (memq #'font-lock-fontify-region jit-lock-functions)
      (font-lock-set-defaults)
      (jit-lock-register #'font-lock-fontify-region))
    (prettytex-typography-mode 1)
    (prettytex-set-font-size 14)
    (when enabled
      (prettytex-set-display (if (eq enabled 'pretty) 'pretty 'hybrid))
      (prettytex-latex-appearance-mode 1))))

(defun prettytex-edit--measure (count fn)
  "Return median and worst elapsed milliseconds for COUNT calls to FN."
  (let ((samples
         (sort (cl-loop for i below count
                        for start = (float-time)
                        do (funcall fn i)
                        collect (round (* 1000000 (- (float-time) start)))) #'<)))
    (list (/ (nth (/ count 2) samples) 1000.0) (/ (car (last samples)) 1000.0))))

(defun prettytex-edit--type (regexp enabled)
  (goto-char (/ (point-max) 2))
  (unless (re-search-forward regexp nil t) (error "No matching edit site"))
  (recenter)
  (redisplay t)
  (when enabled (prettytex--move))
  (let ((start (point)))
    (prog1
        (prettytex-edit--measure
         20 (lambda (i)
              (if (cl-evenp i) (insert "x") (delete-char -1))
              (when enabled (prettytex--move) (prettytex--structure-move))
              (jit-lock-fontify-now (line-beginning-position) (line-end-position))
              (redisplay t)))
      (unless (= (point) start) (error "Edit site moved")))))

(defun prettytex-edit--pass (master chapter neighbor enabled)
  (let ((main (generate-new-buffer " *prettytex input*"))
        (peer (generate-new-buffer " *prettytex neighbor*"))
        (unit (symbol-function 'prettytex--space-unit))
        (resolve (symbol-function 'prettytex--master-resolve))
        (units 0) (graphs 0) scroll prose math switch)
    (unwind-protect
        (save-window-excursion
          (delete-other-windows)
          (switch-to-buffer peer)
          (prettytex-edit--open neighbor master enabled)
          (redisplay t)
          (switch-to-buffer main)
          (prettytex-edit--open chapter master enabled)
          (redisplay t)
          (when (and enabled (not (memq peer (gethash chapter prettytex--consumers))))
            (error "Sections do not share the build"))
          (garbage-collect)
          (cl-letf (((symbol-function 'prettytex--space-unit)
                     (lambda () (cl-incf units) (funcall unit)))
                    ((symbol-function 'prettytex--master-resolve)
                     (lambda (input) (cl-incf graphs) (funcall resolve input))))
            (setq scroll (prettytex-edit--measure
                          16 (lambda (_)
                               (unless (zerop (forward-line 12)) (error "Chapter too short"))
                               (set-window-start nil (point))
                               (redisplay t)))
                  prose (prettytex-edit--type (rx (>= 4 alpha) blank (>= 3 alpha)) enabled)
                  math (prettytex-edit--type (rx (or "\\(" "$") alpha) enabled))
            (when enabled (prettytex--check-files peer))
            (goto-char 1)
            (when enabled (prettytex--move))
            (setq graphs 0)
            (setq switch
                  (prettytex-edit--measure
                   8 (lambda (i)
                       (if (cl-evenp i) (insert " ") (delete-char -1))
                       (switch-to-buffer peer)
                       ;; Include the deferred dependency check in this sample.
                       (when enabled (prettytex--check-files peer))
                       (redisplay t)
                       (switch-to-buffer main)
                       (redisplay t)))))
          (list (if enabled 'hybrid 'auctex) :scroll scroll :text prose :math math
                :round-trip switch :resolutions graphs :space-probes units))
      (dolist (buffer (list main peer))
        (with-current-buffer buffer (set-buffer-modified-p nil))
        (kill-buffer buffer)))))

(defun prettytex-edit-report (master chapter neighbor &optional budget)
  "Compare editing CHAPTER and switching to NEIGHBOR under MASTER.
Each timing pair is the median and maximum in milliseconds.
BUDGET limits a fontification pass in seconds, nil measures full work."
  (let ((paths (mapcar #'expand-file-name (list master chapter neighbor)))
        (create-lockfiles nil) (auto-save-default nil) (inhibit-message t)
        (prettytex-auto-preview nil) (prettytex-idle-delay nil)
        (prettytex-time-budget budget) (gc-cons-threshold (* 16 1024 1024)))
    (unless (cl-every (lambda (path) (and (not (file-remote-p path))
                                          (file-regular-p path)
                                          (not (get-file-buffer path)))) paths)
      (error "Use local inputs in an isolated Emacs"))
    (mapcar (lambda (enabled) (apply #'prettytex-edit--pass (append paths (list enabled))))
            '(nil t))))

(provide 'edit-bench)
;;; edit-bench.el ends here
