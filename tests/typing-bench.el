;;; typing-bench.el --- Measure continuous input with GC and auto-save -*- lexical-binding: t; -*-

;; Run with -Q in an isolated graphical Emacs, as for edit-bench.el.
;; Never auto-save real input.  Only the generated article is written.

(require 'edit-bench)

(defun prettytex-typing--stats (values)
  "Return the median, 95th percentile and maximum, in milliseconds."
  (when values
    (let* ((sorted (sort values #'<)) (n (length sorted)))
      (mapcar (lambda (k) (/ (round (* 1e6 (nth (1- (ceiling (* n k) 100)) sorted))) 1000.0))
              '(50 95 100)))))

(defun prettytex-typing--series (math count save &optional pause)
  "Type and erase 24 characters at a time, keeping each site intact.
When provided, run PAUSE between bursts, outside per-key timings."
  (goto-char (/ (point-max) 2))
  (unless (re-search-forward (if math (rx (or "\\(" "$") alpha)
                               (rx (>= 4 alpha) blank (>= 3 alpha))) nil t)
    (error "No matching input site"))
  (when prettytex--adapter
    (unless (eq math (and (prettytex-latex--at (point)) t))
      (error "Edit site does not match the requested context"))
    (prettytex--move))
  (recenter)
  (redisplay t)
  (let ((start (point)) samples regular worst collections idle-gcs saves writes commands fonts draws
        conses)
    (garbage-collect)
    (setq conses (car (memory-use-counts)))
    (dotimes (i count)
      (when (and pause (> i 0) (zerop (% i 48)))
        (let ((gc gcs-done) (elapsed gc-elapsed))
          (funcall pause)
          (unless (= gc gcs-done) (push (- gc-elapsed elapsed) idle-gcs))))
      (let* ((deleting (>= (% i 48) 24))
             (this-command (if deleting 'delete-backward-char 'self-insert-command))
             (last-command-event (if math ?x (aref "text " (% i 5))))
             (gc gcs-done) (elapsed gc-elapsed) (begin (float-time))
             (saving (and save (zerop (% (1+ i) 50)))) edited painted)
        (run-hooks 'pre-command-hook)
        (if deleting (delete-char -1) (self-insert-command 1))
        (run-hooks 'post-command-hook)
        (setq edited (float-time))
        (when saving
          (let ((before (float-time)))
            (do-auto-save t t)
            (push (- (float-time) before) writes))
          (unless (and (recent-auto-save-p)
                       (= (file-attribute-size (file-attributes save)) (buffer-size)))
            (error "Expected an auto-save of the synthetic ASCII buffer")))
        (jit-lock-fontify-now (line-beginning-position) (line-end-position))
        (setq painted (float-time))
        (redisplay t)
        (let* ((finish (float-time)) (duration (- finish begin)))
          (when (or (null worst) (> duration (car worst)))
            (setq worst (list duration (- edited begin) (- painted edited)
                              (- finish painted) (- gc-elapsed elapsed))))
          (push duration samples)
          (when saving (push duration saves))
          (when (/= gc gcs-done) (push (- gc-elapsed elapsed) collections))
          (when (and (= gc gcs-done) (not saving))
            (push duration regular)
            (push (- edited begin) commands)
            (push (- painted edited) fonts)
            (push (- finish painted) draws)))))
    (unless (= start (point)) (error "Input site shifted"))
    (list (if math 'math 'text) (prettytex-typing--stats samples)
          :worst-ms (mapcar (lambda (x) (/ (round (* x 1e6)) 1000.0)) worst)
          :ordinary (prettytex-typing--stats regular)
          :input (prettytex-typing--stats commands)
          :jit (prettytex-typing--stats fonts)
          :redisplay (prettytex-typing--stats draws)
          :gc-keys (length collections) :gc (prettytex-typing--stats collections)
          :idle-gcs (length idle-gcs) :idle-ms (prettytex-typing--stats idle-gcs)
          :save-keys (length saves) :save (prettytex-typing--stats saves)
          :write (prettytex-typing--stats writes)
          :conses (/ (- (car (memory-use-counts)) conses) count))))

(defun prettytex-typing--pass (master chapter enabled count save)
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (unwind-protect
          (progn
            (prettytex-edit--open chapter master (and enabled 'pretty))
            (buffer-enable-undo)
            (setq-local buffer-auto-save-file-name save)
            (redisplay t)
            (let* ((before (buffer-substring-no-properties 1 (point-max)))
                   (text (prettytex-typing--series nil count save))
                   (math (prettytex-typing--series t count save)))
              (unless (equal before (buffer-substring-no-properties 1 (point-max)))
                (error "Input changed"))
              (list (if enabled 'pretty 'auctex) text math)))
        (setq buffer-auto-save-file-name nil)
        (set-buffer-modified-p nil)))))

(defun prettytex-typing-report (&optional master chapter count)
  "Compare AUCTeX and Pretty, including redisplay, over COUNT edits per site.
Use local MASTER and CHAPTER in memory, or omit both to generate an
article and force a real auto-save of it every 50 edits.  COUNT must
be a positive multiple of 48.  Time triples contain median, p95 and
maximum milliseconds.  The input, JIT and redisplay breakdown excludes
edits with auto-save or GC.  Return aggregate statistics only."
  (let* ((count (or count 240))
         (create-lockfiles nil) (auto-save-default nil) (auto-save-list-file-name nil)
         (inhibit-message t) (prettytex-auto-preview nil) (prettytex-idle-delay nil)
         (prettytex-time-budget 0.008) (gc-cons-threshold (* 16 1024 1024))
         (gc-cons-percentage 0.1))
    (unless (and (integerp count) (> count 0) (zerop (% count 48)))
      (error "Use a positive multiple of 48"))
    (when (or master chapter)
      (unless (cl-every (lambda (path) (and path (not (file-remote-p path))
                                            (file-regular-p path) (not (get-file-buffer path))))
                        (list master chapter))
        (error "Use local inputs in an isolated Emacs")))
    (let ((dir (unless chapter (make-temp-file "prettytex-typing-" t))))
      (unwind-protect
          (progn
            (when dir
              (setq master (expand-file-name "main.tex" dir) chapter master)
              (with-temp-file master
                (insert "\\documentclass{article}\n\\begin{document}\n")
                (dotimes (_ 1000)
                  (insert "The next term is $a_i+b_i$ and its square is $x^2$. "
                          "Compare this with $y^2$ before continuing.\n\n"))
                (insert "\\end{document}\n")))
            (mapcar (lambda (mode)
                      (prettytex-typing--pass (expand-file-name master) (expand-file-name chapter)
                                              mode count (and dir (expand-file-name "#main.tex#" dir))))
                    '(nil t)))
        (when dir (delete-directory dir t))))))

(defun prettytex-typing-live (count &optional setup pause)
  "Measure COUNT edits per site in a temporary AUCTeX buffer, off and on.
SETUP may enable local editing modes in both passes.  Skip global
command hooks and file services.  Optionally call PAUSE between
48-key bursts in the Pretty pass to simulate idle work without
sleeping.  Count collections during PAUSE separately in :idle-gcs.
The :worst-ms row gives total, input, fontification, redisplay and
overlapping GC for the slowest edit.  Other timing triples give
median, p95 and maximum in ms."
  (unless (and (integerp count) (> count 0) (zerop (% count 48)))
    (error "Use a positive multiple of 48"))
  (let ((inhibit-message t) (auto-save-default nil)
        (TeX-parse-self nil) (TeX-auto-save nil) (TeX-mode-hook nil)
        (LaTeX-mode-hook nil) (prettytex-auto-preview nil)
        (prettytex-idle-delay nil)
        (line "The next term is $a_i+b_i$ and its square is $x^2$. Compare with $y^2$.\n\n"))
    (save-window-excursion
      (mapcar
       (lambda (enabled)
         (with-temp-buffer
           (switch-to-buffer (current-buffer))
           (LaTeX-mode)
           (dotimes (_ 400) (insert line))
           (visual-line-mode 1)
           (font-lock-mode 1)
           (unless (memq #'font-lock-fontify-region jit-lock-functions)
             (font-lock-set-defaults)
             (jit-lock-register #'font-lock-fontify-region))
           (prettytex-typography-mode 1)
           (when setup (funcall setup))
           (when enabled
             (prettytex-set-display 'pretty)
             (prettytex-latex-appearance-mode 1))
           (dolist (hook '(pre-command-hook post-command-hook))
             (let ((local (and (local-variable-p hook) (symbol-value hook))))
               (set (make-local-variable hook) (remq t (copy-sequence local)))))
           (buffer-enable-undo)
           (let* ((source (buffer-substring-no-properties 1 (point-max)))
                  (text (prettytex-typing--series nil count nil (and enabled pause)))
                  (math (prettytex-typing--series t count nil (and enabled pause))))
             (unless (equal source (buffer-substring-no-properties 1 (point-max)))
               (error "Unexpected edit"))
             (list (if enabled 'pretty 'auctex) text math))))
       '(nil t)))))

(provide 'typing-bench)
;;; typing-bench.el ends here
