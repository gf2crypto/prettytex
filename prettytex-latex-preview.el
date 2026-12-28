;;; prettytex-latex-preview.el --- AUCTeX backend for Hybrid -*- lexical-binding: t; -*-

;;; Commentary:
;; Keep preview-latex's region, command buffer and temporary overlays out
;; of the user's document.  Only the resulting PNG crosses back to Emacs.

;;; Code:
(require 'prettytex-hybrid)
(require 'prettytex-master)

(defconst prettytex-latex--worker-file (or load-file-name buffer-file-name))
(defvar-local prettytex-latex--header nil)
(defvar-local prettytex-latex--header-files nil)
(defconst prettytex-latex--drawing-engines '("pdflatex" "xelatex" "lualatex"))

(defconst prettytex-latex--tikz-opener
  (rx (? (seq "\\" (or "small" "footnotesize" "scriptsize" "tiny" "normalsize")
              (* blank) (? "\n" (* blank))))
      (or (seq "\\begin" (* blank) "{tikzpicture}")
          (seq "\\input" (* blank) "{" (* (+ (in "a-zA-Z0-9_-")) "/")
               (+ (in "a-zA-Z0-9_.-")) ".tikz}"))))

(defun prettytex-latex--preview-build ()
  (when (and prettytex-current-master
             (not (file-remote-p prettytex-current-master))
             (length= prettytex--master-paths 1)
             (equal prettytex--last-master-input (prettytex--master-input)))
    (list prettytex-current-master
          (prettytex-build-name prettytex-current-build)
          (prettytex-build-engine prettytex-current-build)
          (prettytex-build-directory prettytex-current-build)
          (prettytex-build-aux-dir prettytex-current-build)
          (prettytex-build-texinputs prettytex-current-build))))

(defun prettytex-latex--read-header ()
  "Read only the selected preamble, without visiting a file or running hooks."
  (let* ((file prettytex-current-master)
         (source
          (if (equal file buffer-file-name)
              (save-restriction
                (widen)
                (buffer-substring-no-properties (point-min) (point-max)))
            (with-temp-buffer
              (let ((coding-system-for-read 'utf-8)
                    (format-alist nil) (after-insert-file-functions nil))
                (insert-file-contents file))
              (buffer-string))))
         (start (cl-find-if (lambda (ev) (equal (cdr ev) '(enter "document")))
                            (prettytex-tex-events source t))))
    (when start
      (let* ((header (substring source 0 (1- (car start))))
             (node (cons file (prettytex-tex-events header t)))
             (prettytex-preamble-profile nil)
             (prettytex--auto-rules nil)
             (graph (make-prettytex--graph :build prettytex-current-build))
             (bindings (prettytex--walk-tex
                        graph node
                        (prettytex-build-directory prettytex-current-build) nil)))
        (setq prettytex-latex--header-files (prettytex--graph-files graph))
        (cons header bindings)))))

(defun prettytex-latex--drawing-input (raw header paths)
  "Prepare a picture with its own inputs and the selected HEADER and PATHS."
  (let* ((build prettytex-current-build)
         (dir (prettytex-build-directory build))
         (engine (or (prettytex-build-engine build) "pdflatex"))
         (graph (make-prettytex--graph :build build)))
    (prettytex--walk-tex graph (cons :drawing (prettytex-tex-events raw t)) dir nil)
    (when (and (member engine prettytex-latex--drawing-engines)
               (not (prettytex--graph-problems graph))
               (not (prettytex--graph-scopes graph))
               (cl-every (lambda (entry)
                           (and (file-in-directory-p (car entry) (prettytex-build-root build))
                                (not (bufferp (cadr entry)))
                                (member entry prettytex--master-files)))
                         (prettytex--graph-files graph)))
      (list 'tikz header raw paths engine
            (append prettytex-latex--header-files (prettytex--graph-files graph))))))

(defun prettytex-latex--preview-prepare (raw)
  "Prepare one formula or a complete drawing using the selected preamble."
  (let* ((header (or prettytex-latex--header
                     (setq prettytex-latex--header (or (prettytex-latex--read-header) 'failed))))
         (points (cdar prettytex--master-paths)))
    (when (and (consp header) points
               ;; The isolated preamble cannot reproduce local redefinitions
               ;; in the body or on the path from the master to this file.
               (equal (cdr header) (cdr (aref points (prettytex--checkpoint points (point))))))
      (let ((paths (mapconcat #'identity (prettytex-build-directories prettytex-current-build)
                              path-separator)))
        (if (string-match-p (concat "\\`" prettytex-latex--tikz-opener) raw)
            (prettytex-latex--drawing-input raw (car header) paths)
          (list (car header) raw paths
                ;; Rasterize at higher resolution, then fit to the actual body font.
                (list (* 3.0 prettytex-scale)
                      (cons (round (/ (* 25.4 (display-pixel-width)) (max 1 (display-mm-width))))
                            (round (/ (* 25.4 (display-pixel-height)) (max 1 (display-mm-height)))))
                      (vector (color-values (or prettytex--page-background
                                              (face-background 'default nil t)))
                              (color-values (or prettytex--page-foreground
                                              (face-foreground 'default nil t))) nil nil))))))))

(defun prettytex-latex--preview-command ()
  (let ((preview (or (locate-library "preview") (error "preview-latex unavailable"))))
    (list (expand-file-name invocation-name invocation-directory)
          "-Q" "--batch" "-L" (file-name-directory preview)
          "-L" (file-name-directory prettytex-latex--worker-file)
          "-l" prettytex-latex--worker-file "-f" "prettytex-latex--preview-worker")))

(defun prettytex-latex--preview-restore (ov key _file)
  (when-let* ((image (gethash key prettytex--preview-cache)))
    (prettytex--preview-put ov image)
    t))

(defun prettytex-latex--preview-ready (ov key path _destination)
  (let* ((bytes (with-temp-buffer
                  (set-buffer-multibyte nil)
                  (insert-file-contents-literally path)
                  (buffer-string)))
         (drawing (overlay-get ov 'prettytex-tikz))
         (reference (unless drawing
                      (with-temp-buffer
                        (insert-file-contents-literally
                         (expand-file-name "digit" (file-name-directory path)))
                        (string-to-number (buffer-string)))))
         (image (and (or drawing (> reference 0))
                     (create-image bytes 'png t :ascent 'center :scale (if drawing 0.5 1.0)
                                   :prettytex-tikz drawing
                                   :prettytex-digit reference)))
         (size (and image (image-size image t))))
    (unless (and size (> (car size) 0) (> (cdr size) 0))
      (error "Empty preview-latex result"))
    (when (>= (hash-table-count prettytex--preview-cache) 128)
      (clrhash prettytex--preview-cache))
    (puthash key image prettytex--preview-cache)
    (prettytex--preview-put ov image)))

(defconst prettytex-latex--backend
  (make-prettytex-backend
   :type 'png :build #'prettytex-latex--preview-build
   :busy (lambda () prettytex--master-timer)
   :prepare #'prettytex-latex--preview-prepare
   :command #'prettytex-latex--preview-command
   :restore #'prettytex-latex--preview-restore
   :ready #'prettytex-latex--preview-ready
   :reset (lambda () (setq prettytex-latex--header nil prettytex-latex--header-files nil))))

;; The remaining code runs only in an isolated -Q worker.  No command
;; strings, style hooks or project-local settings come from the parent.
(declare-function LaTeX-mode "latex" ())
(declare-function preview-region "preview" (begin end))
(defvar preview-LaTeX-command)
(defvar preview-LaTeX-command-replacements)
(defvar preview-auto-cache-preamble)
(defvar preview-preprocess-functions)
(defvar preview-image-type)
(defvar preview-dvipng-command)
(defvar preview-nonready-icon)
(defvar preview-icon)
(defvar preview-error-icon)
(defvar TeX-parse-self)
(defvar TeX-auto-save)
(defvar TeX-process-asynchronous)
(defvar TeX-PDF-mode)

(defconst prettytex-latex--compiler
  '("latex" "-no-shell-escape" "-no-parse-first-line" "-interaction=nonstopmode" "_region_.tex"))

(defun prettytex-latex--drawing-worker (data)
  "Crop one TikZ picture with preview.sty using the selected PDF engine."
  (let ((engine (nth 4 data))
        (coding-system-for-write 'utf-8-unix))
    (unless (member engine prettytex-latex--drawing-engines)
      (error "Unsupported preview engine"))
    (write-region
     (concat (nth 1 data) "\n\\RequirePackage[active,tightpage]{preview}\n"
             "\\setlength\\PreviewBorder{2pt}\n\\begin{document}\n\\begin{preview}\n"
             (nth 2 data) "\n\\end{preview}\n\\end{document}\n")
     nil "snippet.tex" nil 'silent)
    (dolist (args (list (prettytex--timed-command
                         prettytex--compiler-seconds
                         (list engine "-no-shell-escape" "-no-parse-first-line"
                               "-halt-on-error" "-interaction=nonstopmode" "snippet.tex"))
                        (prettytex--timed-command
                         prettytex--converter-seconds
                         '("pdftocairo" "-png" "-singlefile" "-r" "192"
                           "snippet.pdf" "preview"))))
      (unless (equal 0 (apply #'call-process (car args) nil nil nil (cdr args)))
        (error "Picture preview failed")))
    (unless (and (file-regular-p "preview.png") (not (file-symlink-p "preview.png"))
                 (< 0 (file-attribute-size (file-attributes "preview.png")) (* 16 1024 1024)))
      (error "Invalid picture preview"))))

(defun prettytex-latex--preview-worker ()
  "Run a single preview in the worker's private directory."
  (require 'tex)
  (require 'latex)
  (require 'preview)
  (let* ((data (read (decode-coding-string (base64-decode-string (read-string "")) 'utf-8)))
         (drawing (eq (car data) 'tikz)))
    (setenv "TEXINPUTS" (concat (expand-file-name "latex" (file-name-directory (locate-library "preview")))
                                path-separator (nth (if drawing 3 2) data) path-separator))
    (if drawing (prettytex-latex--drawing-worker data)
      (prettytex-latex--formula-worker data))))

(defun prettytex-latex--formula-worker (data)
  "Run preview-region in a temporary standalone document, returning one PNG."
  (let* ((dir default-directory)
         (temporary-file-directory dir)
         (user-emacs-directory dir)
         (enable-local-variables nil)
         (enable-local-eval nil)
         (enable-dir-local-variables nil)
         (TeX-parse-self nil) (TeX-auto-save nil)
         (TeX-process-asynchronous t) (TeX-PDF-mode nil)
         (preview-LaTeX-command (list (string-join prettytex-latex--compiler " ")))
         (preview-LaTeX-command-replacements nil)
         (preview-auto-cache-preamble nil)
         (preview-preprocess-functions nil)
         (preview-image-type 'dvipng)
         ;; Match dvisvgm's ink bounds without TeX page margins.
         (preview-dvipng-command "dvipng -picky -noghostscript -T tight %d -o %m/prev%%03d.png")
         (preview-nonready-icon '(image :type png)) (preview-icon '(image :type png))
         (preview-error-icon '(image :type png))
         (output (expand-file-name "preview.png" dir))
         (master (expand-file-name "snippet.tex" dir))
         (header (concat (car data)
                         "\n\\usepackage[active,auctex]{preview}\n"
                         "\\AtBeginDocument{\\begingroup\\setbox0=\\hbox{$1$}"
                         "\\typeout{PrettyTeX-digit=\\the\\ht0}\\endgroup}\n"
                         "\\begin{document}\n"))
         (region (concat "\\begin{preview}\n" (nth 1 data) "\n\\end{preview}"))
         (begin (1+ (length header)))
         compiler converter dpi digit)
    (write-region (concat header region "\n\\end{document}\n") nil master nil 'silent)
    (with-current-buffer (find-file-noselect master)
      (unless (derived-mode-p 'LaTeX-mode) (LaTeX-mode))
      (setq-local TeX-master t)
      (goto-char 1)
      ;; Keep AUCTeX's region writer, parser and DviPNG pipeline.  Supply
      ;; frame geometry from the parent, and transport the completed icon
      ;; as bytes instead of displaying it on the worker's terminal.
      (cl-letf (((symbol-function 'preview-get-geometry) (lambda () (nth 3 data)))
                ((symbol-function 'image-type-available-p) (lambda (type) (eq type 'png)))
                ((symbol-function 'preview-create-icon)
                 (lambda (path type &rest _)
                   (unless (and (eq type 'png) (file-in-directory-p path dir)
                                (not (file-symlink-p path)))
                     (error "Unexpected preview output"))
                   (copy-file path output)
                   (list '(image :type png))))
                ((symbol-function 'start-process)
                 (lambda (name buffer _shell _switch command)
                   ;; Never invoke a shell or the Ghostscript fallback.
                   (let* ((args (split-string-and-unquote command))
                          (tex (equal name "Preview-LaTeX")))
                     (unless (if tex (and (not compiler) (equal args prettytex-latex--compiler))
                               (and (equal name "Preview-DviPNG") (not converter)
                                    (equal (car args) "dvipng")
                                    (member "-noghostscript" args)))
                       (error "Unexpected preview command: %s" command))
                     (unless tex
                       (let ((option (seq-find (lambda (arg) (string-prefix-p "-D" arg)) args)))
                         (setq dpi (string-to-number (substring option 2)))))
                     (let ((proc (make-process
                                  :name name :buffer buffer :connection-type 'pipe :noquery t
                                  :command (prettytex--timed-command
                                            (if tex prettytex--compiler-seconds
                                              prettytex--converter-seconds)
                                            args))))
                       (if tex (setq compiler proc) (setq converter proc))
                       proc)))))
        (preview-region begin (+ begin (length region)))
        (while (or (process-live-p compiler) (and converter (process-live-p converter)))
          (accept-process-output nil 0.1))
        ;; The preview package deliberately emits two TeX errors marking
        ;; the snippet.  Reject partial output on any other TeX error.
        (unless (and compiler (eq (process-status compiler) 'exit)
                     (= (process-exit-status compiler) 1)
                     (with-temp-buffer
                       (insert-file-contents (expand-file-name "_region_.log" dir))
                       (when (re-search-forward (rx bol "PrettyTeX-digit=" (group (+ (in "0-9."))) "pt") nil t)
                         (setq digit (string-to-number (match-string 1))))
                       (goto-char (point-min))
                       (let (errors)
                         (while (re-search-forward "^! .*" nil t)
                           (push (match-string 0) errors))
                         (and (length= errors 2)
                              (string-prefix-p "! Preview: Snippet 1 ended." (car errors))
                              (string-prefix-p "! Preview: Snippet 1 started." (cadr errors)))))
                     converter (eq (process-status converter) 'exit)
                     (zerop (process-exit-status converter))
                     (file-regular-p output) digit dpi (> digit 0) (> dpi 0))
          (error "No preview-latex image"))
        ;; TeX points to pixels at the resolution chosen by preview-latex.
        (write-region (number-to-string (/ (* digit dpi) 72.27)) nil
                      (expand-file-name "digit" dir) nil 'silent)))))

(provide 'prettytex-latex-preview)
;;; prettytex-latex-preview.el ends here
