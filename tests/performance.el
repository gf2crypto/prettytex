;;; performance.el --- Local batch measurements for Org and Pretty -*- lexical-binding: t; -*-

;;; Commentary:
;; Input files are never visited.  Report only timings, sizes and counts.
;; Run in emacs -Q --batch -L . -l tests/performance.el [FILE ...].

;;; Code:
(require 'prettytex-org)
(require 'font-lock)
(require 'seq)

(defun prettytex-bench-live-bytes ()
  (cl-loop for (_kind size used) in (garbage-collect) sum (* size used)))

(defun prettytex-bench-time (fn)
  (let ((start (current-time)))
    (funcall fn)
    (* 1000.0 (float-time (time-subtract (current-time) start)))))

(defun prettytex-bench-screen ()
  (let ((start (point)))
    (forward-line 40)
    (jit-lock-fontify-now start (point))))

(defun prettytex-bench-target ()
  ;; Pick one variable inside an ordinary, complete inline fragment.
  (goto-char 1)
  (catch 'found
    (while (re-search-forward (rx "\\(" (in "a-zA-Z")) nil t)
      (let ((pos (match-beginning 0)))
        (when (save-excursion (goto-char pos) (prettytex-org--fragment pos))
          (throw 'found (point)))))
    (error "No suitable inline formula")))

(defun prettytex-bench-run (file pretty)
  (let ((start-bytes (prettytex-bench-live-bytes))
        (org-inhibit-startup t)
        (org-mode-hook nil)
        (org-export-use-babel nil)
        (org-src-fontify-natively nil)
        (gc-cons-threshold (* 64 1024 1024))
        (prettytex-time-budget nil)
        (parses 0)
        open scroll edit memory typing)
    (with-temp-buffer
      (setq open
            (prettytex-bench-time
             (lambda ()
               (org-mode)
               (insert-file-contents file)
               (goto-char 1)
               (font-lock-set-defaults)
               (jit-lock-register #'font-lock-fontify-region)
               (when pretty (prettytex-org-mode 1))
               (prettytex-bench-screen))))
      (let ((screens 0))
        (setq scroll (prettytex-bench-time
                      (lambda ()
                        (while (and (< screens 20) (not (eobp)))
                          (prettytex-bench-screen)
                          (cl-incf screens)))))
        (setq scroll (/ scroll (max 1 screens))))
      (setq memory (/ (- (prettytex-bench-live-bytes) start-bytes) 1048576.0))
      (let ((pos (prettytex-bench-target))
            (parser (symbol-function 'prettytex--parse)))
        (jit-lock-fontify-now (line-beginning-position) (line-end-position))
        (cl-letf (((symbol-function 'prettytex--parse)
                   (lambda (body &optional stack parameters)
                     (unless stack (cl-incf parses))
                     (funcall parser body stack parameters))))
          (setq edit
                (/ (prettytex-bench-time
                    (lambda ()
                      (dotimes (k 10)
                        (goto-char pos)
                        (when pretty (prettytex--move))
                        (delete-char -1)
                        (insert-char (+ ?a k))
                        (jit-lock-fontify-now (line-beginning-position) (line-end-position))
                        (end-of-line)
                        (when pretty (prettytex--move)))))
                   10)))
        (goto-char pos)
        (when pretty (prettytex--move))
        (setq typing
              (/ (prettytex-bench-time
                  (lambda ()
                    (dotimes (k 10)
                      (delete-char -1)
                      (insert-char (+ ?a k))
                      (jit-lock-fontify-now (line-beginning-position) (line-end-position))
                      (when pretty (prettytex--move)))))
                 10)))
      (when pretty (prettytex-org-mode -1)))
    (list open scroll edit memory parses typing)))

(defun prettytex-bench-report (label file)
  (let (plain pretty)
    (dotimes (i 5)
      (if (= (mod i 2) 0)
          (progn (push (prettytex-bench-run file nil) plain) (push (prettytex-bench-run file t) pretty))
        (push (prettytex-bench-run file t) pretty) (push (prettytex-bench-run file nil) plain)))
    (dolist (runs (list plain pretty))
      (princ (format "%s %s" label (if (eq runs plain) "Org" "Pretty")))
      (dotimes (i 6)
        (let ((v (sort (mapcar (lambda (r) (nth i r)) runs) #'<)))
          (princ (format " %.3f[%.3f,%.3f]" (nth 2 v) (car v) (nth 4 v)))))
      (terpri))))

(defun prettytex-bench-synthetic (n)
  (let ((file (make-temp-file (expand-file-name ".benchmark-" default-directory))))
    (unwind-protect
        (progn
          (with-temp-file file
            (dotimes (i n)
              (insert (format "Text \\(x_{%d}+\\vect{a}\\in\\mathbb{F}_{q^m}\\) text.\n\n" i))))
          (when (= n 1000)
            (prettytex-bench-run file nil)
            (prettytex-bench-run file t))
          (prettytex-bench-report n file))
      (delete-file file))))

(when noninteractive
  (prettytex-reload-commands (locate-library "prettytex-user.el"))
  (princ "N mode open-ms page-ms edit-ms live-MiB parses-per-ten-edits typing-ms\n")
  (mapc #'prettytex-bench-synthetic '(1000 5000 10000))
  (cl-loop for file in command-line-args-left for i from 1
           do (prettytex-bench-report (format "real%d" i) file))
  (setq command-line-args-left nil))

;;; performance.el ends here
