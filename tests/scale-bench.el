;;; scale-bench.el --- Graphical performance and viewport checks -*- lexical-binding: t; -*-

;; Run in a separate graphical Emacs with -Q.  No TeX processes are needed.
(require 'scale-data)

(defvar prettytex-scale--parses 0)
(defvar prettytex-scale--seen 0)
(defvar prettytex-scale--missing 0)
(defvar prettytex-scale--late 0)
(defvar prettytex-scale--wait 0.0)
(defvar prettytex-scale--deferred nil)
(defvar prettytex-scale--bodies nil)
(defvar prettytex-scale--repeated 0)

(defun prettytex-scale--memory ()
  (cl-loop for (_kind size used) in (garbage-collect) sum (* size used)))

(defun prettytex-scale--ms (start)
  (* 1000.0 (float-time (time-subtract (current-time) start))))

(defun prettytex-scale--measure (phase operation count index)
  "Time OPERATION through redisplay, auditing all visible formulas afterwards.
Report recovery separately so an unfinished screen cannot look fast."
  (let ((prettytex-scale--parses 0) (prettytex-scale--repeated 0) (ms 0.0))
    (dotimes (_ count)
      (let ((start (current-time)))
        (funcall operation)
        (redisplay t)
        (cl-incf ms (prettytex-scale--ms start)))
      (when prettytex--adapter
        (let* ((beg (window-start)) (end (window-end nil t))
               (check (prettytex-scale-check beg end index)))
          (when (zerop (car check)) (error "Empty viewport during %s" phase))
          (cl-incf prettytex-scale--seen (car check))
          (cl-incf prettytex-scale--missing (cdr check))
          (unless (zerop (cdr check))
            ;; Let actual Emacs timers do the work, without forcing a JIT pass.
            (let ((start (current-time)) (missing (cdr check)))
              (while (and (> missing 0) (< (prettytex-scale--ms start) 400))
                (sit-for 0.005)
                (redisplay t)
                (setq missing (cdr (prettytex-scale-check beg end index))))
              (cl-incf prettytex-scale--late missing)
              (let ((wait (prettytex-scale--ms start)))
                (push (format "%s:%d:%.2f" phase (cdr check) wait) prettytex-scale--deferred)
                (cl-incf prettytex-scale--wait wait)
                (cl-incf ms wait)
                (message "Deferred %s %d -> %d (%.2f ms)" phase (cdr check) missing wait)))))))
    (list (/ ms count) prettytex-scale--parses prettytex-scale--repeated)))

(defun prettytex-scale--scroll ()
  (goto-char (window-start))
  (forward-line 20)
  (set-window-start nil (point)))

(defun prettytex-scale--go (fraction)
  (goto-char (floor (* fraction (point-max))))
  (beginning-of-line)
  (set-window-start nil (point)))

(defun prettytex-scale--run (file mode)
  (let* ((prettytex--file-cache (make-hash-table :test #'equal))
         (prettytex-scale--wait 0.0) (prettytex-scale--missing 0)
         (prettytex-scale--seen 0) (prettytex-scale--late 0)
         (prettytex-scale--deferred nil)
         (prettytex-scale--bodies (make-hash-table :test #'equal))
         (parse (symbol-function 'prettytex--parse))
         (field (expand-file-name "fields.tex"))
         (gc-cons-threshold (* 64 1024 1024))
         (base (prettytex-scale--memory))
         (gcs gcs-done))
    (write-region (prettytex-scale-defs "q") nil field nil 'silent)
    (save-window-excursion
      (with-temp-buffer
        (cl-letf (((symbol-function 'prettytex--parse)
                   (lambda (body &optional stack parameters)
                     (unless stack
                       (cl-incf prettytex-scale--parses)
                       (if (gethash body prettytex-scale--bodies)
                           (cl-incf prettytex-scale--repeated)
                         (puthash body t prettytex-scale--bodies)))
                     (funcall parse body stack parameters)))
                  ((symbol-function 'prettytex--preview-launch)
                   (lambda (&rest _) (error "Unexpected preview"))))
          (let* ((first (prettytex-scale--measure 'first
                         (lambda ()
                           (prettytex-scale-open file (and (equal file "part.tex") "article"))
                           (switch-to-buffer (current-buffer))
                           (set-window-start nil 1)
                           (prettytex-scale-enable mode)) 1 "q"))
                 (scroll (prettytex-scale--measure 'scroll #'prettytex-scale--scroll 20 "q"))
                 (memory (/ (- (prettytex-scale--memory) base) 1048576.0))
                 (_ (progn (goto-char 1) (set-window-start nil 1) (redisplay t)))
                 (again (prettytex-scale--measure 'again #'prettytex-scale--scroll 20 "q"))
                 (targets '(0.91 0.51 0.75))
                 (jump (prettytex-scale--measure 'jump
                        (lambda () (prettytex-scale--go (pop targets))) 3 "q"))
                 (pos (save-excursion (search-forward "\\(x") (1- (point))))
                 (edit (prettytex-scale--measure 'edit
                        (lambda ()
                          (goto-char pos)
                          (when mode (prettytex--move))
                          (delete-char 1)
                          (insert "y")
                          (end-of-line)
                          (when mode (prettytex--move))) 1 "q"))
                 (change (prettytex-scale--measure 'change
                          (lambda ()
                            (write-region (prettytex-scale-defs "2") nil field nil 'silent)
                            (when mode
                              (prettytex--check-files (current-buffer))
                              (when org-pretty-math--preamble-timer
                                (prettytex-refresh-preamble)))) 1 "2")))
            (when (and mode (zerop prettytex-scale--seen)) (error "No visible formulas"))
            (when (and mode (not (string-prefix-p "y" (or (get-char-property pos 'display) ""))))
              (error "Stale edit in %s" file))
            (prog1 (append first scroll again jump edit change
                           (list memory prettytex-scale--seen prettytex-scale--missing
                                 prettytex-scale--late prettytex-scale--wait (- gcs-done gcs 1)
                                 (if prettytex-scale--deferred
                                     (string-join (nreverse prettytex-scale--deferred) ",")
                                   "-")))
              (when mode (prettytex-scale-disable))
              (set-buffer-modified-p nil))))))))

(defun prettytex-scale-report (output &optional sizes repeats)
  "Write per-run data to OUTPUT.  Rotate mode order within each series."
  (unless (display-graphic-p) (error "Use a graphical frame"))
  (delete-other-windows)
  (let ((output (expand-file-name output))
        (modes '(nil pretty full))
        (files '("codes.org" "single.tex" "part.tex"))
        (org-element-cache-persistent nil)
        (org-pretty-math-disk-cache nil))
    (message "Emacs %s Org %s AUCTeX %s window %dx%d file %s"
             emacs-version (org-version) AUCTeX-version (window-body-width)
             (window-body-height) (symbol-file 'prettytex--parse))
    (write-region
     (concat "n\tfile\tmode\trun\topen\topen_p\topen_r\tscroll\tscroll_p\tscroll_r\t"
             "warm\twarm_p\twarm_r\tjump\tjump_p\tjump_r\tedit\tedit_p\tedit_r\t"
             "change\tchange_p\tchange_r\tMiB\tseen\tmissing\tlate\twait\tgc\tdeferred\n")
     nil output nil 'silent)
    (dolist (n (cons 500 (or sizes prettytex-scale-sizes)))
      (let ((default-directory (prettytex-scale-make n)))
        (unwind-protect
            (dotimes (run (if (= n 500) 1 (or repeats 3)))
              (dolist (file files)
                (dolist (mode modes)
                  (let ((data (prettytex-scale--run file mode)))
                    (message "%s %s %s %s %S" n file mode run data)
                    (unless (= n 500)
                      (write-region
                       (concat (mapconcat (lambda (v) (if (floatp v) (format "%.4f" v)
                                                        (format "%s" v)))
                                          (append (list n file (or mode 'off) (1+ run)) data)
                                          "\t") "\n")
                       nil output t 'silent)))))
              (unless (= n 500) (setq modes (append (cdr modes) (list (car modes))))))
          (delete-directory default-directory t))))))

(defun prettytex-scale-run-and-exit (output)
  "Run the suite in a disposable graphical Emacs and log next to OUTPUT."
  (run-at-time
   0.35 nil
   (lambda (path)
     (let (status)
       (condition-case err
           (prettytex-scale-report path)
         (error (message "Failed: %S" err) (setq status 1)))
       (unwind-protect
           (with-current-buffer "*Messages*"
             (write-region 1 (point-max) (concat path ".log") nil 'silent))
         (kill-emacs (or status 0)))))
   (expand-file-name output)))

(provide 'scale-bench)
;;; scale-bench.el ends here
