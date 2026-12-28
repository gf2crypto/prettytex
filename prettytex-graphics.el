;;; prettytex-graphics.el --- Local LaTeX illustrations -*- lexical-binding: t; -*-

;;; Commentary:
;; Use the selected build's directory and graphics declarations at point.
;; Decode local raster files natively and convert vector images off the UI thread.

;;; Code:
(require 'prettytex-latex)
(require 'prettytex-hybrid)
(require 'image)

(defvar prettytex-latex-appearance-mode)
(defvar prettytex--revealed-command)
(defvar-local prettytex--vector-cache nil)
(defvar-local prettytex--vector-process nil)
(defvar prettytex-latex-appearance-features)
(declare-function prettytex--structure-group "prettytex-latex-appearance" (&optional bracket))
(declare-function prettytex--structure-owner "prettytex-latex-appearance" (beg end name))
(declare-function prettytex--structure-part "prettytex-latex-appearance"
                  (owner beg end display &optional face))
(declare-function prettytex--structure-replace "prettytex-latex-appearance"
                  (beg end name display &optional face))
(declare-function prettytex--structure-show "prettytex-latex-appearance" (owner reveal))
(declare-function prettytex--structure-move "prettytex-latex-appearance" ())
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

(defun prettytex--enclosing-pair (pos)
  "Return the index of the innermost complete environment around POS."
  (let* ((pairs prettytex-latex--pairs)
         (i (and (> (length pairs) 0) (prettytex--checkpoint pairs pos))))
    (while (and i (>= i 0) (>= pos (nth 5 (aref pairs i))))
      (setq i (1- (prettytex--checkpoint pairs (nth 2 (aref pairs i))))))
    (when (and i (>= i 0) (<= (nth 3 (aref pairs i)) pos)) i)))

(defun prettytex--inside-figure-p (pos)
  (when-let* ((i (prettytex--enclosing-pair pos)))
    (member (nth 1 (aref prettytex-latex--pairs i)) '("figure" "figure*" "subfigure"))))

(defun prettytex--subfigure (entry)
  "Read one literal subfigure with a single ready image and a short caption."
  (pcase-let ((`(,pos ,name ,beg ,inside ,close ,end) entry))
    (when (and (eq pos beg) (equal name "subfigure")
               (<= (point-min) beg inside close end (point-max)))
      (goto-char inside)
      (when-let* (((looking-at (rx (* blank) (? "[" (in "btc") "]") (* blank)
                                   "{" (group (? "0") "." (+ digit))
                                   (or "\\linewidth" "\\textwidth" "\\columnwidth") "}"
                                   (* (in " \t\n")) (? "\\centering" (+ (in " \t\n"))))))
                  (fraction (string-to-number (match-string 1)))
                  ((< 0 fraction 1))
                  (start (goto-char (match-end 0)))
                  (owner (cl-find-if (lambda (ov) (overlay-get ov 'prettytex-graphic-files))
                                     (overlays-at start)))
                  ((= start (overlay-start owner)))
                  ((overlay-get owner 'prettytex-dimensions))
                  ((not (overlay-get owner 'prettytex-group)))
                  ((progn (goto-char (overlay-end owner))
                          (looking-at (rx (* (in " \t\n")) "\\caption{" (group (** 1 80
                                              (not (in "\\{}$%~#&_^\n")))) "}" (* (in " \t\n"))
                                          (? "\\label{" (+ (or alnum (in ":._/'-"))) "}" (* (in " \t\n")))))))
                  ((= close (match-end 0))))
        (list owner fraction (propertize (match-string-no-properties 1) 'face 'italic))))))

(defun prettytex--columns-fit (group width height)
  "Align both images over their captions.  Stack if either caption is too wide."
  (when (and width height)
    (let* ((columns (overlay-get group 'prettytex-columns))
           (cells (mapcar
                   (lambda (column)
                     (pcase-let* ((`(,owner ,fraction ,caption) column)
                                  (budget (max 1 (floor (* fraction width))))
                                  (part (car (overlay-get owner 'prettytex-parts)))
                                  (props (copy-sequence (cdr (overlay-get part 'prettytex-value))))
                                  (scale (prettytex--graphic-scale
                                          (overlay-get owner 'prettytex-sizing)
                                          (overlay-get owner 'prettytex-dimensions) budget height))
                                  (image (cons 'image (plist-put props :scale scale))))
                       (list (propertize " " 'display image) (car (image-size image t))
                             caption (string-pixel-width caption) budget)))
                   columns))
           (left (car cells)) (right (cadr cells))
           (stack (cl-some (lambda (cell) (> (nth 3 cell) (nth 4 cell))) cells))
           (text (if stack
                     (concat (car left) "\n" (nth 2 left) "\n" (car right) "\n" (nth 2 right))
                   (mapconcat
                    (lambda (i)
                      (let ((a (nth (1+ i) left)) (b (nth (1+ i) right)))
                        (concat (prettytex--center-space (/ (+ (nth 4 right) a) 2))
                                (nth i left)
                                (prettytex--center-space (/ (- b (nth 4 left)) 2))
                                (nth i right))))
                    '(0 2) "\n"))))
      (overlay-put group 'prettytex-row text)
      (unless (eq group prettytex--revealed-command)
        (overlay-put group 'before-string text)))))

(defun prettytex--columns-release (group)
  (dolist (column (overlay-get group 'prettytex-columns))
    (let ((owner (car column)))
      (overlay-put owner 'prettytex-group nil)
      (prettytex--graphic-fit owner (prettytex--preview-width) (prettytex--graphic-height))
      (prettytex--structure-show owner nil))))

(defun prettytex--columns-at (i)
  "Group two consecutive, fully recognized subfigures starting at index I."
  (let ((pairs prettytex-latex--pairs))
    (when (and (>= i 0) (< (+ i 3) (length pairs)))
      (let* ((first (aref pairs i)) (second (aref pairs (+ i 2)))
             (beg (nth 2 first)) (end (nth 5 second)))
        (when-let* ((left (prettytex--subfigure first))
                    (right (prettytex--subfigure second))
                    ((<= (+ (cadr left) (cadr right)) 1.0))
                    ((progn (goto-char (nth 5 first))
                            (looking-at (rx (* (in " \t\n")) (? "\\hfill" (* (in " \t\n")))))))
                    ((= (match-end 0) (nth 2 second)))
                    ((prettytex--inside-figure-p (1- beg)))
                    ((not (prettytex-latex--conflict beg end)))
                    (width (prettytex--preview-width)) (height (prettytex--graphic-height))
                    ;; An empty string would merge with a preceding hidden
                    ;; centering line and swallow this overlay's before-string.
                    (group (prettytex--structure-replace beg end 'subfigures '(space :width (1)))))
          (overlay-put group 'prettytex-columns (list left right))
          (overlay-put group 'prettytex-figure-markup t)
          (dolist (ov (overlays-in beg end))
            (when (and (overlay-get ov 'prettytex-structure)
                       (not (memq ov (list group (car left) (car right)))))
              (prettytex--structure-drop ov)))
          (dolist (owner (list (car left) (car right)))
            (when (eq owner prettytex--revealed-command)
              (setq prettytex--revealed-command nil))
            (overlay-put owner 'prettytex-group group)
            (prettytex--structure-show owner t))
          (prettytex--columns-fit group width height)
          t)))))

(defun prettytex--group-graphics (owner)
  (when-let* ((i (prettytex--enclosing-pair (overlay-start owner)))
              ((equal (nth 1 (aref prettytex-latex--pairs i)) "subfigure")))
    (save-match-data
      (when (save-excursion (or (prettytex--columns-at i) (prettytex--columns-at (- i 2))))
        (prettytex--structure-move)))))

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
      (when (overlay-get part 'display) (prettytex--picture-display part image)))))

(defun prettytex--graphics-resize (window)
  (with-current-buffer (window-buffer window)
    (let ((width (prettytex--preview-width)) (height (prettytex--graphic-height)))
      (dolist (owner prettytex--graphics)
        (when (overlay-buffer owner)
          (if-let* ((group (overlay-get owner 'prettytex-group)))
              (when (eq owner (caar (overlay-get group 'prettytex-columns)))
                (prettytex--columns-fit group width height))
            (prettytex--graphic-fit owner width height)))))))

(defun prettytex--graphics-clear ()
  (when prettytex--vector-process
    (let ((process prettytex--vector-process))
      (setq prettytex--vector-process nil)
      (delete-process process)))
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
    (when-let* ((group (overlay-get owner 'prettytex-group)))
      (jit-lock-refontify (overlay-start group) (overlay-end group))
      (prettytex--structure-drop group))
    (setq prettytex--graphics (delq owner prettytex--graphics))
    (when (and prettytex--vector-process
               (eq owner (process-get prettytex--vector-process 'owner)))
      (delete-process prettytex--vector-process))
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

(defun prettytex--graphic-attach (owner image)
  "Fit IMAGE after decoding, respecting point movements during conversion."
  (when-let* ((size (and image (image-size image t)))
              ((and (> (car size) 0) (> (cdr size) 0)))
              (beg (overlay-start owner)) (end (overlay-end owner))
              ((not (prettytex-latex--conflict beg end)))
              ((not (get-char-property beg 'display)))
              (part (prettytex--structure-part owner beg end image)))
    (overlay-put owner 'prettytex-dimensions size)
    (when (save-excursion
            (goto-char beg) (skip-chars-backward " \t")
            (and (bolp) (progn (goto-char end) (looking-at-p "[ \t]*$"))))
      (overlay-put part 'prettytex-centered t))
    (prettytex--picture-display part (unless (eq owner prettytex--revealed-command) image))
    (prettytex--graphic-fit owner (prettytex--preview-width) (prettytex--graphic-height))
    (prettytex--group-graphics owner)))

(defun prettytex--vector-finish (proc buffer dir key)
  "Accept a completed conversion only for the same file and live owner."
  (unwind-protect
      (when (buffer-live-p buffer)
        (with-current-buffer buffer
          (when (eq proc prettytex--vector-process)
            (setq prettytex--vector-process nil)
            (let* ((owner (process-get proc 'owner))
                   (path (expand-file-name "preview.png" dir))
                   (version (cdr key)))
              (when (and (overlay-buffer owner) (memq owner prettytex--graphics)
                         (eq (process-status proc) 'exit) (zerop (process-exit-status proc))
                         (equal version (prettytex--version (car key)))
                         (file-regular-p path) (not (file-symlink-p path))
                         (< 0 (file-attribute-size (file-attributes path)) (* 16 1024 1024)))
                (ignore-errors
                  (let* ((bytes (with-temp-buffer
                                  (set-buffer-multibyte nil)
                                  (insert-file-contents-literally path)
                                  (buffer-string)))
                         (image (create-image bytes 'png t :scale 1.0 :ascent 'center)))
                    (when (>= (length prettytex--vector-cache) 16)
                      (setq prettytex--vector-cache nil))
                    (push (cons key image) prettytex--vector-cache)
                    (prettytex--graphic-attach owner image)))))
            (prettytex--vector-next))))
    (when (file-directory-p dir) (delete-directory dir t))))

(defun prettytex--vector-start (owner key)
  "Use fixed converter arguments and a private directory with no sibling files."
  (let* ((file (car key))
         (svg (equal (downcase (file-name-extension file)) "svg"))
         (args (prettytex--timed-command
                prettytex--converter-seconds
                (if svg
                    '("rsvg-convert" "--width" "1600" "--height" "1600"
                      "--keep-aspect-ratio" "--output" "preview.png" "input.svg")
                  (list "pdftocairo" "-png" "-singlefile" "-f" "1" "-l" "1"
                        "-scale-to" "1600" file "preview"))))
         (buffer (current-buffer))
         (dir (make-temp-file "prettytex-image-" t))
         (default-directory (file-name-as-directory dir)))
    (unwind-protect
        (progn
          ;; librsvg resolves relative links against the input's directory.
          (when svg (copy-file file "input.svg"))
          (setq prettytex--vector-process
                (make-process
                 :name "prettytex-image" :noquery t :connection-type 'pipe
                 :command args :buffer nil :filter #'ignore
                 :sentinel (lambda (proc _event)
                             (when (memq (process-status proc) '(exit signal))
                               (prettytex--vector-finish proc buffer dir key)))))
          (process-put prettytex--vector-process 'owner owner))
      (unless prettytex--vector-process (delete-directory dir t)))))

(defun prettytex--vector-next ()
  "Drain cache hits and run at most one PDF or SVG converter per buffer."
  (dolist (owner prettytex--graphics)
    (when-let* (((not prettytex--vector-process)) ((overlay-buffer owner))
                (key (overlay-get owner 'prettytex-vector)))
      (overlay-put owner 'prettytex-vector nil)
      (ignore-errors
        (if-let* ((hit (assoc key prettytex--vector-cache)))
            (prettytex--graphic-attach owner (cdr hit))
          (prettytex--vector-start owner key))))))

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
                  (ext (downcase (or (file-name-extension selected) "")))
                  (version (prettytex--version selected))
                  ((and (not (bufferp (car version))) (< 0 (cadr version) (* 16 1024 1024)))))
        (overlay-put owner 'prettytex-sizing rule)
        (overlay-put owner 'help-echo selected)
        (if (member ext '("pdf" "svg"))
            (when (image-type-available-p 'png)
              (overlay-put owner 'prettytex-vector (cons selected version))
              (prettytex--vector-next))
          (when-let* ((type (pcase ext ("png" 'png) ((or "jpg" "jpeg") 'jpeg)))
                      ((image-type-available-p type))
                      ((eq type (image-type-from-file-header selected))))
            (prettytex--graphic-attach
             owner (create-image selected type nil :scale 1.0 :ascent 'center
                                 :prettytex-version version))))))))

(defun prettytex--graphic-at (beg)
  "Read includegraphics after its control word at BEG."
  (when-let* ((owner (cl-find-if (lambda (ov) (overlay-get ov 'prettytex-graphic-files))
                                 (overlays-at beg)))
              ((overlay-get owner 'prettytex-dimensions))
              ((not (overlay-get owner 'prettytex-group))))
    (prettytex--group-graphics owner))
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

(defun prettytex--drawings-clear ()
  (save-restriction
    (widen)
    (dolist (ov (overlays-in (point-min) (point-max)))
      (cond ((overlay-get ov 'prettytex-tikz) (prettytex--preview-modified ov))
            ((overlay-get ov 'prettytex-figure-markup) (prettytex--structure-drop ov))))))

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
        (prettytex--drawings-clear)
        (mapc #'prettytex--structure-drop prettytex--graphics))
    (setq-local prettytex-latex-appearance-features
                (cons 'graphics prettytex-latex-appearance-features)))
  (save-restriction (widen) (jit-lock-refontify)))

(provide 'prettytex-graphics)
;;; prettytex-graphics.el ends here
