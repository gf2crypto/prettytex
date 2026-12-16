;;; org-pretty-math-hybrid.el --- Background previews with the Org document preamble -*- lexical-binding: t; -*-

;;; Commentary:
;; Use Hybrid only with trusted content.  Run stable Org's converter in
;; a separate Emacs, one job per buffer, and cache verified SVGs.

;;; Code:
(require 'cl-lib)
(require 'org)
(require 'org-element)
(require 'subr-x)
(require 'ox)
(eval-when-compile (require 'ox-latex))

(defvar org-pretty-math-mode)
(defvar org-pretty-math-display)
(defvar org-pretty-math-auto-preview)
(defvar org-pretty-math-scale)
(defcustom org-pretty-math-disk-cache t
  "Reuse and save Hybrid SVGs in `org-preview-latex-image-directory'.
When nil, only cache background previews in the current buffer."
  :group 'org-pretty-math :type 'boolean)

(defvar org-pretty-math-preview-template-function nil
  "Optional function returning an extra Org template file for export.
Called without arguments in the source buffer.  Return nil for no template.")

(defvar-local org-pretty-math--preview-preamble nil)
(defvar-local org-pretty-math--preview-dependency-key nil)
(defvar-local org-pretty-math--header-change-hook nil)
(defvar org-pretty-math--preamble-timer)
(defvar-local org-pretty-math--page-foreground nil
  "Foreground of a local light page, or nil to follow the frame.")
(defvar-local org-pretty-math--preview-refresh-time nil)
(defvar-local org-pretty-math--preview-cache nil)
(defvar-local org-pretty-math--preview-process nil)
(defvar-local org-pretty-math--preview-timer nil)
(defvar-local org-pretty-math--preview-editing nil)
(defconst org-pretty-math--worker-file (or load-file-name buffer-file-name))

(defun org-pretty-math--preview-active-p ()
  (and org-pretty-math-mode (eq org-pretty-math-display 'hybrid)
       org-pretty-math-auto-preview
       (display-graphic-p) (image-type-available-p 'svg)))

(defun org-pretty-math--preview-header (header)
  "Omit slide decorations from Beamer previews, keeping the document theme."
  ;; Even Beamer's empty page style draws a full-size canvas.  Adjust the
  ;; actual LaTeX class (Org class names can be aliases) before hashing so
  ;; only slide previews need new cache entries.
  (let ((case-fold-search nil))
    (if (string-match-p (rx bol (* blank) "\\documentclass" (* space)
                            (? "[" (* (not (any "]"))) "]" (* space)) "{beamer}")
                        header)
        (concat header "\n\\AtBeginDocument{%\n"
                "\\setbeamertemplate{background canvas}{}%\n"
                "\\setbeamertemplate{background}{}%\n"
                "\\setbeamertemplate{navigation symbols}{}%\n"
                "}\n")
      header)))

(defun org-pretty-math--document-preamble ()
  "Build (HEADER COMPILER) from the current buffer, never running Babel."
  (require 'ox-latex)
  (org-with-wide-buffer
   (let ((template (and org-pretty-math-preview-template-function
                        (funcall org-pretty-math-preview-template-function)))
         (org-export-allow-bind-keywords nil)
         (org-export-use-babel nil)
         (org-mode-hook nil))
     (org-export-with-buffer-copy
      (when template
        (goto-char (point-max))
        (insert "\n#+INCLUDE: \"" (expand-file-name template) "\"\n"))
      (org-export-expand-include-keyword)
      (let ((info (org-export-get-environment 'latex)))
        ;; The snippet option would omit LATEX_HEADER_EXTRA.
        (list (org-pretty-math--preview-header
               (substring-no-properties (org-latex-make-preamble info)))
              (plist-get info :latex-compiler)))))))

(defun org-pretty-math--preview-context ()
  "Collect the preamble once on demand, including a failed lookup."
  (or org-pretty-math--preview-preamble
      (setq org-pretty-math--preview-preamble
            (condition-case err (org-pretty-math--document-preamble)
              (error
               (message "Hybrid preamble: %s" (error-message-string err))
               'failed)))))

(defun org-pretty-math--preview-invalidate (beg end &rest _)
  "Invalidate previews if a directive is added, changed or deleted."
  (when (or org-pretty-math--preview-preamble org-pretty-math--header-change-hook)
    (save-match-data
      (save-excursion
        (let ((case-fold-search t)
              (limit (progn (goto-char end) (line-end-position))))
          (goto-char beg)
          (beginning-of-line)
          (when (re-search-forward
                 (rx bol (* blank)
                     (or "\\SetKwFunction"
                         (seq "#+" (or "latex_" "setupfile:" "include:" "language:" "startup:"
                                       "begin_algorithm" "end_algorithm")))) limit t)
            (run-hooks 'org-pretty-math--header-change-hook)
            (when org-pretty-math--preview-preamble
              (org-pretty-math--preview-clear)
              (save-restriction (widen) (jit-lock-refontify)))))))))

(defun org-pretty-math--preview-source (value)
  "Use the contents of a figure, and avoid numbering an isolated equation."
  (let ((case-fold-search nil))
    (cond
     ((string-match
       (rx string-start (* space) "\\begin{figure}" (? "[" (* (in "!htbpH")) "]")
           (* space) (? "\\centering") (* space)
           (group (? (or "\\small" "\\footnotesize" "\\scriptsize")))
           (* space) "\\input{" (group (+ (in "a-zA-Z0-9_./-")) ".tikz") "}"
           (* space) "\\end{figure}" (* space) string-end)
       value)
      ;; Include the drawing itself in the cache key.
      (let ((size (match-string 1 value))
            (file (expand-file-name (match-string 2 value)
                                    (and buffer-file-name (file-name-directory buffer-file-name)))))
        (when (file-regular-p file)
          (with-temp-buffer
            (insert size "\n")
            (insert-file-contents file)
            (buffer-string)))))
     ((and (string-prefix-p "\\begin{equation}" (string-trim-left value))
           (string-suffix-p "\\end{equation}" (string-trim-right value)))
      (replace-regexp-in-string
       (rx "\\" (or "begin" "end") "{equation}")
       (lambda (s) (concat (substring s 0 -1) "*}")) value t t))
     (t value))))

(defun org-pretty-math--run-compiler (command seconds)
  "Run COMMAND in the preview worker, collecting output for up to SECONDS."
  ;; The parent's watchdog stops the worker, not necessarily its compiler.
  (let ((proc (make-process :name "opm-compiler" :command command
                            :buffer (current-buffer) :connection-type 'pipe
                            :noquery t :sentinel #'ignore)))
    (unwind-protect
        (progn
          (with-timeout (seconds (error "LaTeX preview exceeded %s seconds" seconds))
            (while (accept-process-output proc)))
          (unless (and (eq (process-status proc) 'exit)
                       (zerop (process-exit-status proc)))
            (error "LaTeX preview failed")))
      (when (process-live-p proc) (delete-process proc)))))

(defun org-pretty-math--preview-worker ()
  "Run one Org preview job in a clean batch Emacs."
  (require 'ox-latex)
  (let* ((temporary-file-directory (expand-file-name default-directory))
         (user-emacs-directory default-directory)
         (line (read-string ""))
         (data (read (decode-coding-string (base64-decode-string line) 'utf-8)))
         ;; Choose a fixed command, never interpolate a document option.
         (engine (pcase (nth 1 data)
                   ("xelatex" '("xelatex" "xdv" "-no-pdf"))
                   ("lualatex" '("dvilualatex" "dvi"))
                   ((or "latex" "pdflatex") '("latex" "dvi"))
                   (_ (error "Unsupported LaTeX compiler"))))
         (proc (copy-tree (cdr (assq 'dvisvgm org-preview-latex-process-alist))))
         (measure (not (eq (nth 5 data) 'figure)))
         digit-height
         (header (concat "\\def\\pgfsysdriver{pgfsys-dvisvgm.def}\n"
                         (car data)
                         "\n\\RequirePackage{color}\n"
                         "\\ifdefined\\binom\\else\\RequirePackage{amsmath}\\fi\n"
                         "\\AtBeginDocument{\\pagestyle{empty}\\thispagestyle{empty}}\n"
                         (when measure
                           "\\AtBeginDocument{\\begingroup\\setbox0=\\hbox{$1$}\\typeout{OPM-digit=\\the\\ht0}\\endgroup}\n")))
         ;; Run TeX where the source lives, including for ./ and ../ inputs.
         ;; Org generates a simple basename in the private job directory.
         (compile-tex
          (lambda (name)
            (let ((input (expand-file-name name))
                  (default-directory (or (nth 4 data) default-directory)))
              (with-temp-buffer
                (org-pretty-math--run-compiler
                 (append (list (car engine) "-no-shell-escape" "-halt-on-error"
                               "-interaction=nonstopmode"
                               (concat "-output-directory=" temporary-file-directory))
                         (cddr engine) (list input))
                 30)
                (goto-char (point-min))
                (when (re-search-forward (rx bol "OPM-digit=" (group (+ (in "0-9."))) "pt") nil t)
                  (setq digit-height (string-to-number (match-string 1))))))))
         (org-preview-latex-process-alist
          (list (cons 'dvisvgm
                      (org-combine-plists
                       proc (list :latex-header header :programs (list (car engine) "dvisvgm")
                                  :image-input-type (cadr engine)
                                  :latex-compiler compile-tex))))))
    (cl-letf (((symbol-function 'org-latex-color-format) #'identity))
      (org-create-formula-image (nth 2 data) (expand-file-name "preview.svg")
                                (nth 3 data) t 'dvisvgm))
    ;; Store the reference in SVG units.  TeX uses 72.27 pt per inch,
    ;; dvisvgm uses 72 bp.  Never scale a matrix by its total height.
    (when (and digit-height (> digit-height 0))
      (let ((scale (* (plist-get (nth 3 data) :scale)
                      (or (car (plist-get proc :image-size-adjust)) 1.0))))
        (write-region (format "\n<!-- opm-digit %.6f -->\n"
                              (* digit-height scale (/ 72.0 72.27)))
                      nil "preview.svg" t 'silent)))))

(defun org-pretty-math--preview-options ()
  (let ((fg (or org-pretty-math--page-foreground (plist-get org-format-latex-options :foreground)))
        (bg (unless org-pretty-math--page-foreground (plist-get org-format-latex-options :background))))
    (list :foreground (org-latex-color-format
                       (if (stringp fg) fg (face-foreground 'default nil t)))
          :background (if (and (stringp bg) (not (equal bg "Transparent")))
                          (org-latex-color-format bg) "Transparent")
          :scale (* (or (plist-get org-format-latex-options :scale) 1.0)
                    (/ (org--get-display-dpi) 140.0)))))

(defun org-pretty-math--preview-at-point-p (ov)
  (and (overlay-buffer ov) (<= (overlay-start ov) (point)) (< (point) (overlay-end ov))))

(defun org-pretty-math--preview-width ()
  "Return the pixel budget shared by all windows showing this buffer."
  ;; With visual-line-mode an oversized image can stall Emacs 30 redisplay.
  ;; Body width includes line numbers.  Leave room for continuation glyphs.
  (cl-loop for win in (get-buffer-window-list nil nil t)
           when (display-graphic-p (window-frame win))
           minimize (with-selected-window win
                      (max 1 (- (window-body-width win t)
                                (line-number-display-width t)
                                (* 2 (frame-char-width)))))))

(defun org-pretty-math--preview-digit (win)
  "Measure the same digit and face used by the text renderer in WIN."
  (when (and win (display-graphic-p (window-frame win)))
    (let ((sample (propertize "1" 'face (list (list :height (float org-pretty-math-scale))
                                               'org-pretty-math-number-face))))
      (when-let* ((font (font-at 0 win sample))
                  (glyph (aref (font-get-glyphs font 0 1 sample) 0))
                  (height (aref glyph 7))
                  ((> height 0)))
        height))))

(defun org-pretty-math--preview-fit (image width digit)
  "Match IMAGE to DIGIT and cap its width without changing the cache."
  (let* ((props (and (eq (car-safe image) 'image) (cdr image)))
         (reference (plist-get props :opm-digit))
         (scale (and reference digit (/ (float digit) reference))))
    (if (and props (or (and width (not (eql width (plist-get props :max-width))))
                       (and scale (not (eql scale (plist-get props :scale))))))
        (let ((copy (copy-sequence props)))
          (when width (setq copy (plist-put copy :max-width width)))
          (when scale (setq copy (plist-put copy :scale scale)))
          (cons 'image copy))
      image)))

(defun org-pretty-math--preview-resize (win)
  "Refit ready previews after WIN or its margins change."
  (with-current-buffer (window-buffer win)
    (save-restriction
      (widen)
      (let ((width (org-pretty-math--preview-width))
            (digit (org-pretty-math--preview-digit win)))
        (dolist (ov (overlays-in (point-min) (point-max)))
          (when-let* ((image (overlay-get ov 'org-pretty-math-svg))
                      (fitted (org-pretty-math--preview-fit image width digit))
                      ((not (eq fitted image))))
            (overlay-put ov 'org-pretty-math-svg fitted)
            ;; Keep the source visible while editing the fragment.
            (when (eq image (overlay-get ov 'display))
              (overlay-put ov 'display fitted))))))))

(defun org-pretty-math--preview-put (ov image)
  ;; Run after margin adjustments by modes such as Olivetti.
  (add-hook 'window-size-change-functions #'org-pretty-math--preview-resize 95 t)
  (setq image (org-pretty-math--preview-fit
               image (org-pretty-math--preview-width)
               (and (eq (car-safe image) 'image) (plist-get (cdr image) :opm-digit)
                    (org-pretty-math--preview-digit (get-buffer-window nil t)))))
  (overlay-put ov 'org-pretty-math-hybrid 'ready)
  (overlay-put ov 'org-pretty-math-svg image)
  (if (org-pretty-math--preview-at-point-p ov)
      (setq org-pretty-math--preview-editing ov)
    (overlay-put ov 'display image)))

(defun org-pretty-math--preview-directory ()
  (when (and org-pretty-math-disk-cache buffer-file-name
             (stringp org-preview-latex-image-directory)
             (not (string-empty-p org-preview-latex-image-directory))
             (not (file-remote-p buffer-file-name))
             (not (file-remote-p org-preview-latex-image-directory)))
    (expand-file-name org-preview-latex-image-directory
                      (file-name-directory buffer-file-name))))

(defun org-pretty-math--save-svg (file bytes)
  "Publish BYTES atomically.  A read-only cache must not prevent display."
  (when (and file org-pretty-math-disk-cache)
    (condition-case nil
        (let ((dir (file-name-directory file)) tmp)
          (make-directory dir t)
          (unless (or (file-symlink-p file) (file-directory-p file))
            (unwind-protect
                (let ((coding-system-for-write 'no-conversion))
                  (setq tmp (make-temp-file (expand-file-name ".opm-" dir)))
                  (write-region bytes nil tmp nil 'silent)
                  (rename-file tmp file t)
                  (setq tmp nil))
              (when tmp (delete-file tmp)))))
      (file-error nil))))

(defun org-pretty-math--preview-reference (bytes)
  "Return the reference digit height as a fraction of the SVG view box."
  (when (string-match (rx "<!-- opm-digit " (group (+ (in "0-9."))) " -->") bytes)
    (let ((height (string-to-number (match-string 1 bytes))))
      (when (and (> height 0)
                 (string-match (rx "viewBox=" (any "'\"") (= 3 (+ (not space)) " ")
                                   (group (+ (in "0-9."))) (any "'\"")) bytes))
        (let ((box (string-to-number (match-string 1 bytes))))
          (when (> box 0) (/ (float height) box)))))))

(defun org-pretty-math--preview-ready (ov key path &optional destination)
  (let* ((bytes (with-temp-buffer
                  (set-buffer-multibyte nil)
                  (insert-file-contents-literally path)
                  (buffer-string)))
         (reference (org-pretty-math--preview-reference bytes))
         (image (if reference (create-image bytes 'svg t :ascent 'center :scale 1.0)
                  (create-image bytes 'svg t :ascent 'center)))
         (size (and image (image-size image t))))
    (unless (and size (string-match-p "<svg\\b" bytes) (string-search "</svg>" bytes)
                 (string-match-p (rx "<" (or "path" "use" "rect" "text" "polygon")) bytes)
                 (> (car size) 0) (> (cdr size) 0))
      (error "Empty SVG"))
    ;; SVG backends can map pt to a different number of device pixels.
    (when reference
      (setq image (cons 'image (cl-list* :opm-digit (* reference (cdr size)) (cdr image)))))
    (org-pretty-math--save-svg destination bytes)
    (when (>= (hash-table-count org-pretty-math--preview-cache) 128)
      (clrhash org-pretty-math--preview-cache))
    (puthash key image org-pretty-math--preview-cache)
    (org-pretty-math--preview-put ov image)
    t))

(defun org-pretty-math--preview-restore (ov key file)
  (if-let* ((image (gethash key org-pretty-math--preview-cache)))
      (progn (org-pretty-math--preview-put ov image) t)
    (and file
         (condition-case nil
             (and (file-regular-p file) (not (file-symlink-p file))
                  (or (not org-pretty-math--preview-refresh-time)
                      (time-less-p org-pretty-math--preview-refresh-time
                                   (file-attribute-modification-time (file-attributes file))))
                  (org-pretty-math--preview-ready ov key file))
           (error nil)))))

(defun org-pretty-math--preview-finish (process buffer ov key dir destination)
  (unwind-protect
      (when (buffer-live-p buffer)
        (with-current-buffer buffer
          (when (eq process org-pretty-math--preview-process)
            (setq org-pretty-math--preview-process nil)
            (when (and (overlay-buffer ov)
                       (eq (overlay-get ov 'org-pretty-math-hybrid) 'running)
                       (org-pretty-math--preview-active-p))
              (condition-case nil
                  (if (zerop (process-exit-status process))
                      (org-pretty-math--preview-ready
                       ov key (expand-file-name "preview.svg" dir) destination)
                    (overlay-put ov 'org-pretty-math-hybrid 'failed))
                (error (overlay-put ov 'org-pretty-math-hybrid 'failed))))
            (org-pretty-math--preview-schedule))))
    (when-let* ((timer (process-get process 'timeout))) (cancel-timer timer))
    (when (file-directory-p dir) (delete-directory dir t))))

(defun org-pretty-math--preview-launch (ov key payload destination)
  (let* ((buffer (current-buffer))
         (dir (make-temp-file "opm-preview-" t))
         (default-directory (file-name-as-directory dir))
         (process-environment (copy-sequence process-environment)))
    (setenv "TEXMFOUTPUT" dir)
    (setenv "openout_any" "p")
    (condition-case err
        (progn
          (setq org-pretty-math--preview-process
                (make-process
                 :name "org-pretty-math-preview" :buffer nil :noquery t
                 :connection-type 'pipe :coding 'binary
                 :command (list (expand-file-name invocation-name invocation-directory)
                                "-Q" "--batch" "-l" org-pretty-math--worker-file
                                "-f" "org-pretty-math--preview-worker")
                 :sentinel
                 (lambda (p _event)
                   (when (memq (process-status p) '(exit signal))
                     (org-pretty-math--preview-finish p buffer ov key dir destination)))))
          (overlay-put ov 'org-pretty-math-hybrid 'running)
          (process-put org-pretty-math--preview-process 'timeout
                       (run-at-time 45 nil
                                    (lambda (p)
                                      (when (process-live-p p) (delete-process p)))
                                    org-pretty-math--preview-process))
          (process-send-string org-pretty-math--preview-process
                               (concat (base64-encode-string payload t) "\n"))
          (process-send-eof org-pretty-math--preview-process))
      (error
       (unless org-pretty-math--preview-process (delete-directory dir t))
       (signal (car err) (cdr err))))))

(defun org-pretty-math--preview-base ()
  "Resolve relative TeX inputs from the local document directory."
  (let ((dir (if buffer-file-name (file-name-directory buffer-file-name)
               default-directory)))
    (unless (file-remote-p dir) (expand-file-name dir))))

(defun org-pretty-math--preview-start (ov)
  "Restore OV immediately or queue it behind the single running job."
  (when (and (org-pretty-math--preview-active-p)
             (eq (overlay-get ov 'org-pretty-math-hybrid) 'pending)
             (not (org-pretty-math--preview-at-point-p ov)))
    (let* ((context (org-pretty-math--preview-context))
           (raw (buffer-substring-no-properties (overlay-start ov) (overlay-end ov)))
           (source (org-pretty-math--preview-source raw)))
      (if (or (eq context 'failed) (not source))
          (overlay-put ov 'org-pretty-math-hybrid 'failed)
        (let* ((print-length nil) (print-level nil)
               (figure (string-match-p
                        (rx string-start (* space) (or "\\begin{figure}" "\\begin{tikzpicture}"))
                        raw))
               (payload (encode-coding-string
                         (prin1-to-string
                          (append context (list source (org-pretty-math--preview-options)
                                                (org-pretty-math--preview-base)
                                                (when figure 'figure))))
                         'utf-8))
               (key (secure-hash 'sha256 (concat "opm-dvisvgm-3:" org-pretty-math--preview-dependency-key payload)))
               (dir (org-pretty-math--preview-directory))
               (file (and dir (expand-file-name (concat "org-pretty-math_" key ".svg") dir))))
          (or (org-pretty-math--preview-restore ov key file)
              org-pretty-math--preview-process
              (org-pretty-math--preview-launch ov key payload file)))))))

(defun org-pretty-math--preview-next (buffer)
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (setq org-pretty-math--preview-timer nil)
      (when (and (org-pretty-math--preview-active-p)
                 (not (bound-and-true-p org-pretty-math--preamble-timer)))
        ;; Cached neighbours need not wait for a slow TeX job.
        (dolist (win (get-buffer-window-list nil nil 'visible))
          (with-selected-window win
            (dolist (ov (overlays-in (window-start) (window-end nil t)))
              (when (and (eq (overlay-get ov 'org-pretty-math-hybrid) 'pending)
                         (not (org-pretty-math--preview-at-point-p ov))
                         (not (invisible-p (overlay-start ov))))
                (condition-case nil (org-pretty-math--preview-start ov)
                  (error (overlay-put ov 'org-pretty-math-hybrid 'failed)))))))))))

(defun org-pretty-math--preview-schedule (&rest _)
  (when (and (org-pretty-math--preview-active-p)
             (not org-pretty-math--preview-timer))
    (setq org-pretty-math--preview-timer
          (run-with-idle-timer 0.2 nil #'org-pretty-math--preview-next (current-buffer)))))

(defun org-pretty-math--preview-offer (beg end)
  (when (and (org-pretty-math--preview-active-p)
             (not (invisible-p beg))
             (not (cl-some (lambda (o) (or (overlay-get o 'org-pretty-math-hybrid)
                                           (overlay-get o 'display)))
                           (overlays-in beg end))))
    (let ((ov (make-overlay beg end nil t nil)))
      (overlay-put ov 'org-pretty-math-hybrid 'pending)
      (overlay-put ov 'org-pretty-math-owned t)
      (overlay-put ov 'evaporate t)
      (overlay-put ov 'modification-hooks (list #'org-pretty-math--preview-modified))
      (when (org-pretty-math--preview-at-point-p ov)
        (setq org-pretty-math--preview-editing ov))
      (org-pretty-math--preview-schedule))))

(defun org-pretty-math--preview-modified (ov &rest _)
  (when-let* ((beg (overlay-start ov)))
    (jit-lock-refontify beg (overlay-end ov))
    (delete-overlay ov)))

(defun org-pretty-math--preview-move ()
  (let ((old org-pretty-math--preview-editing))
    (when (and old (not (org-pretty-math--preview-at-point-p old)))
      (setq org-pretty-math--preview-editing nil)
      (when (overlay-buffer old)
        (overlay-put old 'display (overlay-get old 'org-pretty-math-svg))
        (org-pretty-math--preview-schedule))))
  (dolist (ov (overlays-at (point)))
    (when (overlay-get ov 'org-pretty-math-hybrid)
      (setq org-pretty-math--preview-editing ov)
      (overlay-put ov 'display nil))))

(defun org-pretty-math--preview-clear ()
  (setq org-pretty-math--preview-preamble nil)
  (remove-hook 'window-size-change-functions #'org-pretty-math--preview-resize t)
  (when org-pretty-math--preview-timer (cancel-timer org-pretty-math--preview-timer))
  (setq org-pretty-math--preview-timer nil org-pretty-math--preview-editing nil)
  (save-restriction
    (widen)
    (remove-overlays (point-min) (point-max) 'org-pretty-math-owned t)))

;;;###autoload
(defun org-pretty-math-refresh-previews ()
  "Reread the document preamble and bypass old SVGs after external edits."
  (interactive)
  (unless (and org-pretty-math-mode (eq org-pretty-math-display 'hybrid))
    (user-error "Select Hybrid first"))
  (org-pretty-math--preview-clear)
  (setq org-pretty-math--preview-refresh-time (current-time))
  (clrhash org-pretty-math--preview-cache)
  (save-restriction
    (widen)
    (jit-lock-refontify)))

(provide 'org-pretty-math-hybrid)
;;; org-pretty-math-hybrid.el ends here
