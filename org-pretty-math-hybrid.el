;;; org-pretty-math-hybrid.el --- Background previews with the Org document preamble -*- lexical-binding: t; -*-

;;; Commentary:
;; Use Hybrid only with trusted content.  Run stable Org's converter in
;; a separate Emacs, one job per buffer, and cache verified SVGs.

;;; Code:
(require 'prettytex-hybrid)
(require 'org)
(require 'org-element)
(require 'subr-x)
(require 'ox)
(eval-when-compile (require 'ox-latex))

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
(defconst org-pretty-math--worker-file (or load-file-name buffer-file-name))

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
              (prettytex--preview-clear)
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
                 (prettytex--timed-command
                  30 (append (list (car engine) "-no-shell-escape" "-no-parse-first-line"
                                   "-halt-on-error" "-interaction=nonstopmode"
                                   (concat "-output-directory=" temporary-file-directory))
                             (cddr engine) (list input)))
                 33)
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
    (let ((sample (propertize "1" 'face (list (list :height (float prettytex-scale))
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
          (when-let* ((image (overlay-get ov 'prettytex-image))
                      (fitted (org-pretty-math--preview-fit image width digit))
                      ((not (eq fitted image))))
            (overlay-put ov 'prettytex-image fitted)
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
  (prettytex--preview-put ov image))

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
    (when (>= (hash-table-count prettytex--preview-cache) 128)
      (clrhash prettytex--preview-cache))
    (puthash key image prettytex--preview-cache)
    (org-pretty-math--preview-put ov image)
    t))

(defun org-pretty-math--preview-restore (ov key file)
  (if-let* ((image (gethash key prettytex--preview-cache)))
      (progn (org-pretty-math--preview-put ov image) t)
    (and file
         (condition-case nil
             (and (file-regular-p file) (not (file-symlink-p file))
                  (or (not prettytex--preview-refresh-time)
                      (time-less-p prettytex--preview-refresh-time
                                   (file-attribute-modification-time (file-attributes file))))
                  (org-pretty-math--preview-ready ov key file))
           (error nil)))))

(defun org-pretty-math--preview-build ()
  (when (and buffer-file-name (not (file-remote-p buffer-file-name)))
    (ignore-errors
      (let ((template (when org-pretty-math-preview-template-function
                        (funcall org-pretty-math-preview-template-function))))
        (unless (and template (file-remote-p template))
          (list (expand-file-name buffer-file-name)
                (and template (expand-file-name template))))))))

(defun org-pretty-math--preview-prepare (raw)
  (let* ((context (org-pretty-math--preview-context))
         (source (org-pretty-math--preview-source raw))
         (base (file-name-directory buffer-file-name)))
    (when (and source (consp context)
               (member (nth 1 context) '("latex" "pdflatex" "xelatex")))
      (append context
              (list source (org-pretty-math--preview-options) base
                    (when (string-match-p
                           (rx string-start (* space) (or "\\begin{figure}" "\\begin{tikzpicture}"))
                           raw)
                      'figure)
                    org-pretty-math--preview-dependency-key)))))

(defun org-pretty-math--preview-command ()
  (list (expand-file-name invocation-name invocation-directory)
        "-Q" "--batch" "-L" (file-name-directory org-pretty-math--worker-file)
        "-l" org-pretty-math--worker-file "-f" "org-pretty-math--preview-worker"))

(defun org-pretty-math--preview-reset ()
  (setq org-pretty-math--preview-preamble nil)
  (remove-hook 'window-size-change-functions #'org-pretty-math--preview-resize t))

(defconst prettytex-org--backend
  (make-prettytex-backend
   :type 'svg :build #'org-pretty-math--preview-build
   :busy (lambda () (bound-and-true-p org-pretty-math--preamble-timer))
   :prepare #'org-pretty-math--preview-prepare
   :command #'org-pretty-math--preview-command
   :restore #'org-pretty-math--preview-restore
   :ready (lambda (ov key path destination)
            (org-pretty-math--preview-ready ov key path destination))
   :reset #'org-pretty-math--preview-reset
   :destination (lambda (key)
                  (when-let* ((dir (org-pretty-math--preview-directory)))
                    (expand-file-name (concat "org-pretty-math_" key ".svg") dir)))))

(defalias 'org-pretty-math-refresh-previews #'prettytex-refresh-previews)
(provide 'org-pretty-math-hybrid)
;;; org-pretty-math-hybrid.el ends here
