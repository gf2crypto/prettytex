;;; prettytex-graphics.el --- Local LaTeX illustrations -*- lexical-binding: t; -*-

;;; Commentary:
;; Use the selected build's directory and graphics declarations at point.
;; Only pass literal local raster files to built-in image types.

;;; Code:
(require 'prettytex-master)
(require 'prettytex-hybrid)
(require 'image)

(defvar prettytex-latex-appearance-mode)
(defvar prettytex-latex-appearance-features)
(declare-function prettytex--structure-group "prettytex-latex-appearance" (&optional bracket))
(declare-function prettytex--structure-owner "prettytex-latex-appearance" (beg end name))
(declare-function prettytex--structure-part "prettytex-latex-appearance"
                  (owner beg end display &optional face))
(declare-function prettytex--structure-drop "prettytex-latex-appearance" (owner))

(defvar-local prettytex--graphics nil "Owners of literal includegraphics commands.")
(defvar-local prettytex--graphic-watches nil)
(defvar-local prettytex--graphic-changes nil)
(defvar-local prettytex--graphic-timer nil)

(defun prettytex--graphic-directories (value)
  "Parse the list of braced directories in VALUE, or reject the declaration."
  (with-temp-buffer
    (insert (or value (throw 'unsupported nil)))
    (goto-char 1)
    (let (dirs)
      (while (progn (skip-chars-forward " \t\r\n") (not (eobp)))
        (let ((dir (prettytex--tex-group)))
          (unless (and dir (string-suffix-p "/" dir) (< (length dirs) 16))
            (throw 'unsupported nil))
          (push dir dirs)))
      (nreverse dirs))))

(defun prettytex--graphic-path (root path)
  (unless (and (not (string-empty-p path))
               (not (file-name-absolute-p path))
               (not (string-match-p (rx (any "\\#%$~:{}|\n\r\0")) path))
               (not (member ".." (split-string path "/"))))
    (throw 'unsupported nil))
  (expand-file-name path root))

(defun prettytex--graphic-candidates (name pos)
  "Resolve literal NAME at POS in TeX search order, without running TeX."
  (when (and (not (string-blank-p name))
             prettytex-current-master (length= prettytex--master-paths 1)
             (equal prettytex--last-master-input (prettytex--master-input)))
    (catch 'unsupported
      (let* ((root (prettytex-build-directory prettytex-current-build))
             (points (cdar prettytex--master-paths))
             (bindings (cdr (aref points (prettytex--checkpoint points pos))))
             (paths (assoc '(graphics . "graphicspath") bindings))
             (exts (assoc '(graphics . "DeclareGraphicsExtensions") bindings))
             (dirs (cons root (mapcar (lambda (path) (prettytex--graphic-path root path))
                                      (and paths (prettytex--graphic-directories (cadr paths))))))
             (suffixes (cond ((file-name-extension name) '(""))
                             (exts (split-string (or (cadr exts) "") "," t "[ \t\n]+"))
                             ;; A PDF of the same name must not be bypassed.
                             (t '(".pdf" ".png" ".jpg" ".mps" ".jpeg" ".jbig2" ".jb2"
                                  ".PDF" ".PNG" ".JPG" ".JPEG")))))
        (when (and (<= (length suffixes) 16)
                   (cl-every (lambda (s) (string-match-p (rx bos (? "." (+ alnum)) eos) s))
                             suffixes))
          (delete-dups
           (cl-loop for ext in suffixes append
                    (cl-loop for dir in dirs
                             collect (prettytex--graphic-path dir (concat name ext))))))))))

(defun prettytex--graphic-inputs (name pos)
  "Search each graphicx candidate through the same paths as TeX inputs."
  (let* ((build prettytex-current-build)
         (dir (and build (prettytex-build-directory build)))
         (dirs (and build (prettytex-build-directories build))))
    (cl-loop for candidate in (prettytex--graphic-candidates name pos)
             for relative = (substring candidate (length dir))
             append (if (prettytex--search-explicit-p name) (list candidate)
                      (mapcar (lambda (path) (expand-file-name relative path)) dirs)))))

(defun prettytex--graphic-options (text)
  "Return a sizing rule for TEXT.  Never silently discard a transformation."
  (catch 'unsupported
    (let (size keep)
      (dolist (part (split-string (or text "") "," t "[ \t\n]+"))
        (cond
         ((member part '("keepaspectratio" "keepaspectratio=true")) (setq keep t))
         ((string-match
           (rx bos (group (or "width" "height" "scale")) (* space) "=" (* space)
               (group (* digit) (? "." (* digit))) (* space)
               (group (? (or "pt" "bp" "cm" "mm" "in" "\\linewidth" "\\columnwidth"
                             "\\textwidth" "\\textheight"))) eos)
           part)
          (let* ((key (match-string 1 part)) (n (match-string 2 part))
                 (unit (match-string 3 part))
                 (factor (if (string-empty-p n) 1.0 (string-to-number n))))
            (unless (and (not (assoc key size)) (< 0 factor 10000)
                         (cond ((equal key "scale") (and (equal unit "") (not (equal n ""))))
                               ((member unit '("\\linewidth" "\\columnwidth" "\\textwidth"))
                                (equal key "width"))
                               ((equal unit "\\textheight") (equal key "height"))
                               (t (and (not (equal unit "")) (not (equal n ""))))))
              (throw 'unsupported nil))
            (push (list key factor unit) size)))
         (t (throw 'unsupported nil))))
      (cond ((not size) 'natural)
            ((or (not (cdr size)) (and keep (not (assoc "scale" size)))) size)))))

(defun prettytex--graphic-scale (rule size width height)
  "Fit the requested SIZE to the available WIDTH and HEIGHT in pixels."
  (let ((x (/ (float width) (car size))) (y (/ (float height) (cdr size))))
    (min x y
         (if (eq rule 'natural) 1.0
           (cl-loop for (key factor unit) in rule minimize
                    (* factor
                       (pcase unit
                         ("" 1.0)
                         ((or "\\linewidth" "\\columnwidth" "\\textwidth") x)
                         ("\\textheight" y)
                         (_ (/ (pcase unit
                                 ("cm" (/ 96.0 2.54)) ("mm" (/ 96.0 25.4))
                                 ("in" 96.0) ("pt" (/ 96.0 72.27)) ("bp" (/ 96.0 72)))
                               (if (equal key "width") (car size) (cdr size)))))))))))

(defun prettytex--graphic-height ()
  (cl-loop for win in (get-buffer-window-list nil nil t)
           when (display-graphic-p (window-frame win))
           minimize (max 1 (- (window-body-height win t)
                              (* 2 (frame-char-height (window-frame win)))))))

(defun prettytex--graphic-fit (owner width height)
  "Size the cached image for every window without concealing an edit."
  (when-let* (width height
              (part (car (overlay-get owner 'prettytex-parts)))
              (scale (prettytex--graphic-scale (overlay-get owner 'prettytex-sizing)
                                              (overlay-get owner 'prettytex-dimensions)
                                              width height))
              (old (overlay-get part 'prettytex-value))
              ((not (equal scale (plist-get (cdr old) :scale)))))
    (let ((image (cons 'image (plist-put (copy-sequence (cdr old)) :scale scale))))
      (overlay-put part 'prettytex-value image)
      (when (overlay-get part 'display) (overlay-put part 'display image)))))

(defun prettytex--graphics-resize (window)
  (with-current-buffer (window-buffer window)
    (let ((width (prettytex--preview-width)) (height (prettytex--graphic-height)))
      (dolist (owner prettytex--graphics)
        (when (overlay-buffer owner) (prettytex--graphic-fit owner width height))))))

(defun prettytex--graphics-clear ()
  (dolist (watch prettytex--graphic-watches)
    (ignore-errors (file-notify-rm-watch (cdr watch))))
  (when prettytex--graphic-timer (cancel-timer prettytex--graphic-timer))
  (setq prettytex--graphic-watches nil prettytex--graphics nil
        prettytex--graphic-timer nil prettytex--graphic-changes nil)
  (remove-hook 'window-size-change-functions #'prettytex--graphics-resize t)
  (remove-hook 'window-buffer-change-functions #'prettytex--graphics-resize t)
  (remove-hook 'kill-buffer-hook #'prettytex--graphics-clear t))

(defun prettytex--graphic-forget (owner)
  (when (overlay-get owner 'prettytex-graphic-files)
    (setq prettytex--graphics (delq owner prettytex--graphics))
    (if (not prettytex--graphics) (prettytex--graphics-clear)
      (dolist (path (overlay-get owner 'prettytex-graphic-watches))
        (when-let* ((entry (assoc path prettytex--graphic-watches))
                    ((not (cl-some (lambda (other)
                                     (member path (overlay-get other 'prettytex-graphic-watches)))
                                   prettytex--graphics))))
          (setq prettytex--graphic-watches (delq entry prettytex--graphic-watches))
          (ignore-errors (file-notify-rm-watch (cdr entry))))))))

(defun prettytex--graphics-changed (files)
  "Refontify only commands whose selected file or search order changed."
  (save-restriction
    (widen)
    (dolist (owner prettytex--graphics)
      (when (and (overlay-buffer owner)
                 (cl-intersection files (overlay-get owner 'prettytex-graphic-files) :test #'equal))
        (jit-lock-refontify (overlay-start owner) (overlay-end owner))
        (prettytex--structure-drop owner)))))

(defun prettytex--graphics-flush (buffer)
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (let ((files prettytex--graphic-changes))
        (setq prettytex--graphic-timer nil prettytex--graphic-changes nil)
        (prettytex--graphics-changed files)))))

(defun prettytex--graphic-notify (buffer event)
  "Finish dispatching all actions in EVENT before removing a watch.
On kqueue one write can report both attribute-changed and changed."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (if (eq (cadr event) 'stopped)
          (setq prettytex--graphic-watches
                (cl-remove (car event) prettytex--graphic-watches :key #'cdr :test #'equal))
        (dolist (file (cddr event))
          (when (cl-some (lambda (ov) (member file (overlay-get ov 'prettytex-graphic-files)))
                         prettytex--graphics)
            (cl-pushnew file prettytex--graphic-changes :test #'equal)))
        (when (and prettytex--graphic-changes (not prettytex--graphic-timer))
          (setq prettytex--graphic-timer
                (run-at-time 0.15 nil #'prettytex--graphics-flush buffer)))))))

(defun prettytex--graphic-track (owner files selected)
  (push owner prettytex--graphics)
  (overlay-put owner 'prettytex-graphic-files files)
  (add-hook 'window-size-change-functions #'prettytex--graphics-resize 95 t)
  (add-hook 'window-buffer-change-functions #'prettytex--graphics-resize 95 t)
  (add-hook 'kill-buffer-hook #'prettytex--graphics-clear nil t)
  ;; Directory watches see atomic replacements.  Some backends also
  ;; need a watch on the file itself for writes to the existing inode.
  (unless noninteractive
    (let ((buffer (current-buffer))
          (paths (delete-dups (mapcar #'file-name-directory files))))
      (when (and selected (file-regular-p selected)) (push selected paths))
      (overlay-put owner 'prettytex-graphic-watches paths)
      (dolist (path paths)
        (when-let* (((not (assoc path prettytex--graphic-watches)))
                    ((file-exists-p path))
                    (watch
                     (ignore-errors
                       (file-notify-add-watch
                        path '(change attribute-change)
                        (lambda (event) (prettytex--graphic-notify buffer event))))))
          (push (cons path watch) prettytex--graphic-watches))))))

(defun prettytex--graphic-install (beg end rule files)
  "Install a reversible picture or track a missing file for later creation."
  (let ((roots (cons (prettytex-build-directory prettytex-current-build)
                     (prettytex-build-directories prettytex-current-build)))
        watched selected)
    (while (and files (not selected))
      (let ((file (pop files)))
        (unless (seq-some (lambda (root) (and (string-prefix-p root file)
                                              (file-in-directory-p file root))) roots)
          (throw 'unsupported nil))
        (push file watched)
        (when (file-exists-p file) (setq selected file))))
    (when-let* ((watched) (owner (prettytex--structure-owner beg end "includegraphics")))
      (prettytex--graphic-track owner watched selected)
      (when-let* ((selected)
                  (type (pcase (downcase (or (file-name-extension selected) ""))
                          ("png" 'png) ((or "jpg" "jpeg") 'jpeg)))
                  ((image-type-available-p type))
                  (version (prettytex--version selected))
                  ((and (not (bufferp (car version))) (<= (cadr version) (* 16 1024 1024))))
                  ((eq type (image-type-from-file-header selected)))
                  (image (create-image selected type nil :scale 1.0 :ascent 'center
                                       :prettytex-version version))
                  (size (image-size image t))
                  ((and (> (car size) 0) (> (cdr size) 0))))
        (overlay-put owner 'prettytex-sizing rule)
        (overlay-put owner 'prettytex-dimensions size)
        (overlay-put owner 'help-echo selected)
        (prettytex--structure-part owner beg end image)
        (prettytex--graphic-fit owner (prettytex--preview-width) (prettytex--graphic-height))))))

(defun prettytex--graphic-at (beg)
  "Read includegraphics after its control word at BEG."
  (when (and (memq 'graphics prettytex-latex-appearance-features)
             (display-graphic-p) (not (get-char-property beg 'display))
             (not (get-char-property beg 'prettytex-graphic-files)))
    (catch 'unsupported
      (condition-case nil
          (progn
            (when (eq (char-after) ?*) (forward-char))
            (skip-chars-forward " \t\n")
            (when-let* ((options (if (eq (char-after) ?\[) (prettytex--tex-group t) ""))
                        (rule (prettytex--graphic-options options))
                        (bounds (prettytex--structure-group))
                        (name (buffer-substring-no-properties (car bounds) (cdr bounds)))
                        (files (prettytex--graphic-inputs name beg)))
              (prettytex--graphic-install beg (point) rule files)))
        (error nil)))))

;;;###autoload
(defun prettytex-toggle-graphics ()
  "Toggle inline LaTeX pictures in this buffer, keeping captions and math."
  (interactive)
  (unless (bound-and-true-p prettytex-latex-appearance-mode)
    (user-error "Enable prettytex-latex-appearance-mode first"))
  (if (memq 'graphics prettytex-latex-appearance-features)
      (progn
        (setq-local prettytex-latex-appearance-features
                    (remq 'graphics prettytex-latex-appearance-features))
        (mapc #'prettytex--structure-drop prettytex--graphics))
    (setq-local prettytex-latex-appearance-features
                (cons 'graphics prettytex-latex-appearance-features)))
  (save-restriction (widen) (jit-lock-refontify)))

(provide 'prettytex-graphics)
;;; prettytex-graphics.el ends here
