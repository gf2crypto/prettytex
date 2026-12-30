;;; typing-bench.el --- Measure continuous input with GC and auto-save -*- lexical-binding: t; -*-

;; Run with -Q in an isolated graphical Emacs, as for edit-bench.el.
;; Never auto-save real input.  Only the generated article is written.

(require 'edit-bench)
(require 'org)
(require 'org-element)

(defvar prettytex-typing-jit-on-redisplay nil
  "When non-nil, leave fontification to the graphical redisplay engine.
Bind this only for graphical tests.  The :redisplay timings then include
JIT work and the separate :jit timings are omitted.")

(defun prettytex-typing--ms (seconds)
  (when seconds (/ (round (* 1e6 seconds)) 1000.0)))

(defun prettytex-typing--stats (values)
  "Return the median, 95th percentile and maximum, in milliseconds."
  (when values
    (let* ((sorted (sort values #'<)) (n (length sorted)))
      (mapcar (lambda (k) (prettytex-typing--ms (nth (1- (ceiling (* n k) 100)) sorted)))
              '(50 95 100)))))

(defun prettytex-typing--series (math count save &optional pause site)
  "Type and erase 24 characters at a time, keeping each site intact.
When provided, run PAUSE between bursts, outside per-key timings.
:conses and :vector-cells count allocations per edit across the series,
including any work done in PAUSE."
  (when (and site prettytex--adapter)
    (goto-char (point-min))
    (prettytex--move)
    (save-excursion
      (goto-char site)
      (let ((a (line-beginning-position)) (b (line-end-position)))
        (goto-char (point-min))
        (prettytex--fontify a b))))
  (if site (goto-char site)
    (goto-char (/ (point-max) 2))
    (unless (re-search-forward (if math (rx (or "\\(" "$") alpha)
                                 (rx (>= 4 alpha) blank (>= 3 alpha))) nil t)
      (error "No matching input site")))
  (when prettytex--adapter
    (unless (eq math (if (derived-mode-p 'org-mode)
                         (eq (org-element-type (org-element-context)) 'latex-fragment)
                       (and (prettytex-latex--at (point)) t)))
      (error "Edit site does not match the requested context"))
    (prettytex--move))
  (recenter)
  (redisplay t)
  (let* ((start (point)) (window (selected-window))
         (slow 0) (menus 0) (longest -1.0)
         tracking at-window menu
         ;; A forced redisplay can process native events and timers before
         ;; it even reaches the window.  Observe, never drain those events.
         (menu-bar-update-hook
          (cons (lambda ()
                  (when (and tracking (not menu))
                    (setq menu (if at-window 'during 'before))))
                menu-bar-update-hook))
         (pre-redisplay-functions
          (cons (lambda (win)
                  (when (and tracking (not at-window) (eq win window))
                    (setq at-window (float-time))))
                pre-redisplay-functions))
         samples regular worst collections idle-gcs saves writes commands fonts draws
         before after slowest)
    (garbage-collect)
    (setq before (memory-use-counts))
    (dotimes (i count)
      (when (and pause (> i 0) (zerop (% i 48)))
        (let ((gc gcs-done) (elapsed gc-elapsed))
          (funcall pause)
          (unless (= gc gcs-done) (push (- gc-elapsed elapsed) idle-gcs))))
      (let* ((deleting (>= (% i 48) 24))
             (this-command (if deleting 'delete-backward-char 'self-insert-command))
             (last-command-event (if math ?x (aref "text " (% i 5))))
             (gc gcs-done) (elapsed gc-elapsed) (begin (float-time))
             (saving (and save (zerop (% (1+ i) 50)))) edited painted cpu)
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
        (unless prettytex-typing-jit-on-redisplay
          (jit-lock-fontify-now (line-beginning-position) (line-end-position)))
        (setq menu nil at-window nil tracking t
              cpu (get-internal-run-time) painted (float-time))
        (redisplay t)
        (let* ((finish (float-time)) (duration (- finish begin))
               (draw (- finish painted)) (cpu-end (get-internal-run-time)))
          (setq tracking nil)
          (when (or (null worst) (> duration (car worst)))
            (setq worst (list duration (- edited begin) (- painted edited)
                              (- finish painted) (- gc-elapsed elapsed))))
          (push duration samples)
          (when saving (push duration saves))
          (when (/= gc gcs-done) (push (- gc-elapsed elapsed) collections))
          (when (and (= gc gcs-done) (not saving))
            (push duration regular)
            (push (- edited begin) commands)
            (unless prettytex-typing-jit-on-redisplay (push (- painted edited) fonts))
            (push draw draws)
            (when (>= draw 0.05) (cl-incf slow))
            (when menu (cl-incf menus))
            (when (> draw longest)
              (setq longest draw
                    slowest
                    (list :key (1+ i) :wall-ms (prettytex-typing--ms draw)
                          :cpu-ms (prettytex-typing--ms (float-time (time-subtract cpu-end cpu)))
                          :before-window-ms (when at-window
                                              (prettytex-typing--ms (- at-window painted)))
                          :menu menu :focus (frame-focus-state)
                          :visible (frame-visible-p (selected-frame)))))))))
    (setq after (memory-use-counts))
    (unless (= start (point)) (error "Input site shifted"))
    (list (if math 'math 'text) (prettytex-typing--stats samples)
          :worst-ms (mapcar #'prettytex-typing--ms worst)
          :slowest-draw slowest :draws-50ms slow :menu-draws menus
          :ordinary (prettytex-typing--stats regular)
          :input (prettytex-typing--stats commands)
          :jit (prettytex-typing--stats fonts)
          :redisplay (prettytex-typing--stats draws)
          :gc-keys (length collections) :gc (prettytex-typing--stats collections)
          :idle-gcs (length idle-gcs) :idle-ms (prettytex-typing--stats idle-gcs)
          :save-keys (length saves) :save (prettytex-typing--stats saves)
          :write (prettytex-typing--stats writes)
          :conses (/ (- (car after) (car before)) count)
          :vector-cells (/ (- (nth 2 after) (nth 2 before)) count))))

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

(defun prettytex-typing--site (kind orgp)
  "Find a plain word, inline formula or braced script in the temporary copy."
  (let ((regexp (pcase kind
                  ('text (rx (>= 4 alpha) blank (>= 3 alpha)))
                  ('math (rx (or "\\(" "$") (* blank) alpha))
                  ('argument (rx (or "\\(" "$") (* blank) alpha (any "^_") "{" alnum)))))
    (save-excursion
      (goto-char (/ (point-max) 2))
      (catch 'found
        (dotimes (_ 2)
          (while (re-search-forward regexp nil t)
            (when (if orgp
                      (eq (org-element-type (org-element-context))
                          (if (eq kind 'text) 'paragraph 'latex-fragment))
                    (and (not (TeX-in-comment)) (not (TeX-verbatim-p))
                         (eq (not (texmathp)) (eq kind 'text))))
              (throw 'found (point))))
          (goto-char (point-min)))))))

(defun prettytex-typing-buffer (buffer count &optional setup)
  "Time edits on two disposable copies of local Org or LaTeX BUFFER.
No file name, project, undo history or text is returned.  SETUP
may enable local editing modes in the copies.  COUNT must be a
positive multiple of 48.  Include a script when one is available.
Bind `prettytex-typing-jit-on-redisplay' to include JIT in redisplay."
  (let ((orgp (with-current-buffer buffer (derived-mode-p 'org-mode))))
    (unless (or orgp (with-current-buffer buffer (derived-mode-p 'LaTeX-mode)))
      (error "Use an Org or AUCTeX source buffer"))
    (prettytex-typing-live count setup nil (and orgp 'math-only) buffer)))

(defun prettytex-typing-live (count &optional setup pause orgp source-buffer)
  "Measure COUNT edits per site with PrettyTeX disabled and enabled.
Use temporary AUCTeX buffers, or Org buffers when ORGP is non-nil.
Copy SOURCE-BUFFER as plain text if supplied.
With ORGP set to `math-only', omit typography and Org markup in both
passes to match the default Org setup.
SETUP may enable local editing modes in both passes.  Skip global
command hooks and file services.  Optionally call PAUSE between
48-key bursts in the Pretty pass to simulate idle work without
sleeping.  Count collections during PAUSE separately in :idle-gcs.
The :worst-ms row gives total, input, fontification, redisplay and
overlapping GC for the slowest edit.  Other timing triples give
median, p95 and maximum in ms.

:slowest-draw excludes edits with GC.  It records process CPU time
and elapsed time inside redisplay, including any event processing.
:before-window-ms ends at the first pre-redisplay hook for the selected
window, or is nil if the hook never ran.  :menu records a menu update
before or during the window pass.  :draws-50ms and :menu-draws count
redisplays taking at least 50 ms and those involving menu updates."
  (unless (and (integerp count) (> count 0) (zerop (% count 48)))
    (error "Use a positive multiple of 48"))
  (let ((inhibit-message t) (auto-save-default nil)
        (TeX-parse-self nil) (TeX-auto-save nil) (TeX-mode-hook nil)
        (LaTeX-mode-hook nil) (org-mode-hook nil) (prettytex-auto-preview nil)
        (prettytex-idle-delay nil)
        (line "The next term is $a_i+b_i$ and its square is $x^2$. Compare with $y^2$.\n\n"))
    (save-window-excursion
      (mapcar
       (lambda (enabled)
         (with-temp-buffer
           (switch-to-buffer (current-buffer))
           (if orgp (org-mode) (LaTeX-mode))
           (if source-buffer
               (insert (with-current-buffer source-buffer
                         (save-restriction
                           (widen)
                           (buffer-substring-no-properties (point-min) (point-max)))))
             (dotimes (_ 400) (insert line)))
           (visual-line-mode 1)
           (font-lock-mode 1)
           (unless (memq #'font-lock-fontify-region jit-lock-functions)
             (font-lock-set-defaults)
             (jit-lock-register #'font-lock-fontify-region))
           (unless (eq orgp 'math-only) (prettytex-typography-mode 1))
           (when setup (funcall setup))
           (when enabled
             (prettytex-set-display 'pretty)
             (cond ((not orgp) (prettytex-latex-appearance-mode 1))
                   ((not (eq orgp 'math-only)) (prettytex-org-appearance-mode 1))))
           (dolist (hook '(pre-command-hook post-command-hook))
             (let ((local (and (local-variable-p hook) (symbol-value hook))))
               (set (make-local-variable hook) (remq t (copy-sequence local)))))
           (buffer-enable-undo)
           (let* ((source (buffer-substring-no-properties 1 (point-max)))
                  (sites (when source-buffer
                           (mapcar (lambda (k) (prettytex-typing--site k orgp))
                                   '(text math argument))))
                  (text (prettytex-typing--series nil count nil (and enabled pause) (car sites)))
                  (math (prettytex-typing--series t count nil (and enabled pause) (cadr sites)))
                  (arg (when (nth 2 sites)
                         (prog1 (prettytex-typing--series t count nil nil (nth 2 sites))
                           (when (and enabled (not prettytex-edit--active))
                             (error "The script was not open for editing"))))))
             (unless (equal source (buffer-substring-no-properties 1 (point-max)))
               (error "Unexpected edit"))
             (append (list (cond (enabled 'pretty) (orgp 'org) (t 'auctex)) text math)
                     (when arg (list (cons 'argument (cdr arg))))))))
       '(nil t)))))

(provide 'typing-bench)
;;; typing-bench.el ends here
