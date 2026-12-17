;;; prettytex-references.el --- Read literal last-build labels -*- lexical-binding: t; -*-

;;; Commentary:
;; Keep these tables per consumer, not per directory.  An AUX file is
;; executable TeX.  Read only literal records and never load it as code.

;;; Code:
(require 'prettytex-master)
(require 'prettytex-environments)
(require 'xref)

(defvar reftex-label-alist)
(defvar-local prettytex--references nil)
(defvar-local prettytex--reference-tick nil)
(defvar-local prettytex--reference-previous nil
  "Non-nil if numbers describe a previous version of the selected build.")
(defvar-local prettytex--last-good-references nil
  "Pair of master file and last verified table, for a failed rebuild.")
(defcustom prettytex-show-previous-numbers t
  "Mark previous LaTeX numbers with ↺ while editing.
Only show a previous number when the label still has a unique target.
With nil, leave the original reference until a current build is available."
  :type 'boolean :group 'prettytex
  :set (lambda (symbol value)
         (set-default symbol value)
         (when (boundp 'prettytex--structure-changed-hook)
           (run-hooks 'prettytex--structure-changed-hook))))

(defface prettytex-previous-number-face '((t :inherit warning :weight bold))
  "Marker for a number taken from a previous build."
  :group 'prettytex)

(defun prettytex--reference-help (text)
  (if prettytex--reference-previous
      (concat text " · ↺ Last successful build, number may have changed")
    text))

(defun prettytex--mark-number (number)
  (if prettytex--reference-previous
      (concat (propertize "↺" 'face 'prettytex-previous-number-face) number)
    number))

(defcustom prettytex-reference-names
  '(("equation" "Equation" "eq.") ("section" "section" "section")
    ("subsection" "subsection" "section") ("chapter" "chapter" "chapter")
    ("figure" "Figure" "fig.") ("table" "Table" "table")
    ("algocf" "Algorithm" "algorithm") ("AlgoLine" "line" "line"))
  "Display labels by confirmed AUX type for autoref and cref, respectively."
  :type '(repeat (list string string string)) :group 'prettytex)

(defun prettytex--reference-hint (key)
  "Use RefTeX prefix conventions as hints only, never to infer a number."
  (when (bound-and-true-p reftex-mode)
    (cl-loop for entry in (bound-and-true-p reftex-label-alist)
             when (and (consp entry) (stringp (car entry)) (stringp (nth 2 entry))
                       (not (string-empty-p (nth 2 entry)))
                       (string-prefix-p (nth 2 entry) key))
             return (format "%s (%s)" key (car entry)))))

(defun prettytex--aux-field (value n)
  (when value
    (with-temp-buffer
      (insert value)
      (goto-char 1)
      (dotimes (_ n) (prettytex--tex-group))
      (prettytex--tex-group))))

(defun prettytex--aux-record (table command key value)
  (let* ((cite (equal command "bibcite"))
         (id (cons (if cite 'cite 'ref) key))
         (number (if cite value (prettytex--aux-field value 0)))
         (anchor (unless cite (prettytex--aux-field value 3)))
         (type (when (and anchor (string-match (rx string-start (group (+ alpha)) ".") anchor))
                 (match-string 1 anchor))))
    (cond
     ((and (string-suffix-p "@cref" key) number
           (string-match (rx string-start "[" (group (+ alpha)) "]") number))
      (puthash (cons 'cref (string-remove-suffix "@cref" key)) (match-string 1 number) table))
     ((or (gethash id table) (not number)
          (not (string-match-p (rx string-start (+ (or alnum (any ".:+/-"))) string-end) number)))
      (puthash id 'ambiguous table))
     (t
      (puthash id (cons number type) table)
      (when-let* ((title (and (not cite) (prettytex--tex-title (prettytex--aux-field value 2)))))
        (puthash (cons 'title key) title table))))))

(defun prettytex--aux-path (root path)
  (when (and path (string-match-p (rx string-start (+ (in "a-zA-Z0-9_./-")) ".aux" string-end)
                                  path)
             (not (file-name-absolute-p path))
             (not (member ".." (split-string path "/"))))
    (let ((file (expand-file-name path root)))
      (when (file-in-directory-p file root) file))))

(defun prettytex--aux-parse (table root)
  "Read one AUX buffer into TABLE.  Return safe include paths below ROOT."
  (let (children)
    (while (re-search-forward
            (rx bol (* blank) "\\" (group (or "@input" "newlabel" "bibcite" "bibdata")) "{")
            nil t)
      (let ((command (match-string 1)))
        (backward-char)
        (save-restriction
          (narrow-to-region (point) (line-end-position))
          (let ((key (prettytex--tex-group)))
            (unless key (throw 'stale nil))
            (pcase command
              ("@input" (push (or (prettytex--aux-path root key) (throw 'stale nil)) children))
              ("bibdata" (puthash 'bibdata (append (split-string key "," t "[ \t]+")
                                                  (gethash 'bibdata table)) table))
              (_ (prettytex--aux-record table command key
                                        (or (prettytex--tex-group) (throw 'stale nil)))))))))
    children))

(defun prettytex--bibliography-versions (table base stamp)
  "Watch literal BibTeX inputs and suppress citations from an outdated BBL."
  (when-let* ((names (gethash 'bibdata table)))
    (let* ((root (file-name-directory base))
           (bbl (concat base ".bbl"))
           (version (prettytex--version bbl))
           (time (car version))
           (files (list (cons bbl version)))
           (valid (and time (not (bufferp time)) (not (time-less-p stamp time)))))
      (if (> (length names) 64)
          (setq valid nil)
        (dolist (name names)
          (if-let* ((path (prettytex--local-path root name "bib"))
                    ((file-in-directory-p path root)))
              (let ((data (prettytex--version path)))
                (push (cons path data) files)
                (unless (and valid data (not (bufferp (car data)))
                             (not (time-less-p time (car data))))
                  (setq valid nil)))
            (setq valid nil))))
      (unless valid (puthash 'stale-cites t table))
      files)))

(defun prettytex--aux-read-file (path table root)
  "Reject failed builds.  Parse literal records without format or coding hooks."
  (with-temp-buffer
    (let ((format-alist nil) (after-insert-file-functions nil)
          (coding-system-for-read 'utf-8) (file-name-handler-alist nil)
          (case-fold-search nil))
      (insert-file-contents path)
      (if (not (string-suffix-p ".log" path))
          (prettytex--aux-parse table root)
        (when (or (re-search-forward
                   (rx (or (seq bol "!") "multiply defined" "undefined references"
                           "Rerun to get cross-references right" "Fatal error"))
                   nil t)
                  (not (re-search-forward "^Output written on " nil t)))
          (throw 'stale 'failed))
        nil))))

(defun prettytex--read-references (inputs)
  "Read outputs matching INPUTS.  Return versions to watch on failure too."
  (setq prettytex--references nil prettytex--reference-previous nil
        prettytex--reference-tick (buffer-chars-modified-tick))
  (unless (equal (car prettytex--last-good-references) prettytex-current-master)
    (setq prettytex--last-good-references nil))
  (when (and prettytex-current-master (length= prettytex--master-paths 1)
             (not (cl-some (lambda (problem) (not (eq (car problem) 'not-local)))
                           prettytex-build-diagnostics)))
    (let* ((base (file-name-sans-extension prettytex-current-master))
           (root (file-name-directory base))
           (main (concat base ".aux"))
           (log (concat base ".log"))
           (queue (list main))
           (table (make-hash-table :test #'equal))
           (budget (* 8 1024 1024))
           (previous (buffer-modified-p))
           latest stamp files result)
      (dolist (entry inputs)
        (when-let* ((time (cadr entry)))
          (if (bufferp time) (setq previous t)
            (when (or (not latest) (time-less-p latest time)) (setq latest time)))))
      ;; Watch both even when a failed run leaves an incomplete AUX.
      (let ((log-version (prettytex--version log)))
        (push (cons log log-version) files)
        (push (cons main (prettytex--version main)) files)
        (setq stamp (cadr (assoc main files)))
        (when log-version (push log queue)))
      (setq result
            (ignore-errors
              (catch 'stale
                (unless (and stamp (not (bufferp stamp))) (throw 'stale nil))
                (while queue
                  (let* ((file (pop queue))
                         (known (assoc file files))
                         (version (if known (cdr known) (prettytex--version file)))
                         (time (car version)))
                    (unless known (push (cons file version) files))
                    (unless (and time (not (bufferp time)) (< (length files) 130)
                                 (>= (cl-decf budget (cadr version)) 0))
                      (throw 'stale nil))
                    (if (equal file log)
                        (when (time-less-p time stamp) (throw 'stale 'failed))
                      (when (time-less-p stamp time) (throw 'stale nil)))
                    (when (and latest (time-less-p time latest)) (setq previous t))
                    (dolist (child (prettytex--aux-read-file file table root))
                      (when (or (assoc child files) (member child queue)
                                (>= (length queue) 128))
                        (throw 'stale nil))
                      (push child queue))))
                (setq files (nconc (prettytex--bibliography-versions table base stamp) files))
                (unless (prettytex--versions-changed-p files) 'ok))))
      (pcase result
        ('ok
         (setq prettytex--references table
               prettytex--reference-previous previous
               prettytex--last-good-references (cons prettytex-current-master table)))
        ('failed
         ;; A failed TeX run can overwrite the AUX before reporting the error.
         (setq prettytex--references (cdr prettytex--last-good-references)
               prettytex--reference-previous t)))
      files)))

(defun prettytex--reference-text (kind keys)
  "Format a confirmed reference, or nil to keep the entire source."
  ;; Font locking can temporarily mark a buffer modified by adding properties.
  (when (and prettytex--references (eql prettytex--reference-tick (buffer-chars-modified-tick))
             (equal prettytex--last-master-input (prettytex--master-input)))
    (let ((names (split-string keys "," nil "[ \t]+")))
      (cond
       ((eq kind 'cite)
        (let ((numbers (mapcar (lambda (key)
                                 (car-safe (gethash (cons 'cite key) prettytex--references)))
                               names)))
          (when (and numbers (not prettytex--reference-previous)
                     (not (gethash 'stale-cites prettytex--references))
                     (not (memq nil numbers)))
            (concat "[" (string-join numbers ", ") "]"))))
       ((length= names 1)
        (let ((target (and prettytex--master-labels (gethash keys prettytex--master-labels))))
          (when-let* (((not (eq target 'ambiguous)))
                      ((or (not prettytex--reference-previous)
                           (and prettytex-show-previous-numbers (consp target))))
                      (record (gethash (cons 'ref keys) prettytex--references))
                      (raw (car-safe record))
                      (number (prettytex--mark-number raw)))
            (pcase kind
              ('ref number)
              ('eqref (concat "(" number ")"))
              ((or 'autoref 'cref)
               (when-let* ((type (if (eq kind 'cref)
                                     (gethash (cons 'cref keys) prettytex--references)
                                   (cdr record)))
                           (title (or (nth (if (eq kind 'cref) 2 1)
                                           (assoc type prettytex-reference-names))
                                      (when-let* ((label (nth 2 (prettytex--block-role type))))
                                        (if (eq kind 'cref) (downcase label) label)))))
                 (concat title " " (if (and (eq kind 'cref) (equal type "equation"))
                                       (concat "(" number ")") number))))))))))))

(defun prettytex--cref-values (names)
  "Format a complete list of NAMES, keeping a separate string per link."
  (when (and prettytex--references (not (member "" names)))
    (let* ((pair (and (length= names 2)
                      (equal (nth 2 (assoc "equation" prettytex-reference-names)) "eq.")
                      (cl-every (lambda (key)
                                  (equal (gethash (cons 'cref key) prettytex--references)
                                         "equation"))
                                names)))
           (values (mapcar (lambda (key) (prettytex--reference-text (if pair 'eqref 'cref) key))
                           names)))
      (unless (memq nil values)
        (if pair
            (list (concat "eqs. " (car values)) (concat " and " (cadr values)))
          (cons (car values) (mapcar (lambda (value) (concat ", " value)) (cdr values))))))))

(defun prettytex--label-number (key pos)
  "Return a number only for KEY's actual definition at POS."
  (when-let* (prettytex--master-labels
              (target (gethash key prettytex--master-labels))
              ((equal (car-safe target) buffer-file-name))
              ((= (cdr target) pos)))
    (prettytex--reference-text 'ref key)))

(defconst prettytex--reference-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "M-.") #'prettytex-follow-reference)
    (define-key map [mouse-1] #'prettytex-follow-reference)
    map))

(defun prettytex--link-reference (owner key)
  "Offer navigation only when the selected build has a unique target."
  (let* ((target (and prettytex--master-labels (gethash key prettytex--master-labels)))
         (title (gethash (cons 'title key) prettytex--references))
         (hint (or (prettytex--reference-hint key) key)))
    (when (consp target)
      (overlay-put owner 'prettytex-target key)
      (overlay-put owner 'keymap prettytex--reference-map)
      (overlay-put owner 'mouse-face 'highlight)
      (overlay-put owner 'help-echo
                   (prettytex--reference-help
                    (string-join (delq nil (list hint title (file-name-nondirectory (car target))))
                                 " · "))))))

;;;###autoload
(defun prettytex-follow-reference (&optional event)
  "Visit the unique label of the reference at point or mouse EVENT.
Use the standard xref history to return to the reference."
  (interactive (list (when (mouse-event-p last-input-event) last-input-event)))
  (when event (mouse-set-point event))
  (let* ((key (get-char-property (point) 'prettytex-target))
         (target (and key prettytex--master-labels (gethash key prettytex--master-labels))))
    (unless (and (consp target) (prettytex--reference-text 'ref key)
                 (not (prettytex--versions-changed-p prettytex--watched-files)))
      (user-error "No current, unique PrettyTeX target here"))
    (let* ((enable-local-eval nil)
           (enable-local-variables :safe)
           (buffer (find-file-noselect (car target)))
           (pos (cdr target)))
      ;; Verify the position even if a visiting buffer uses another encoding.
      (unless (with-current-buffer buffer
                (save-excursion
                  (save-restriction
                    (widen)
                    (goto-char pos)
                    (let ((case-fold-search nil))
                      (and (or (looking-at prettytex-tex-label-regexp)
                               (looking-at prettytex-tex-line-label-regexp))
                           (equal key (match-string-no-properties 1)))))))
        (user-error "Label position changed, refresh the build"))
      (xref-push-marker-stack)
      (switch-to-buffer buffer)
      (unless (<= (point-min) pos (point-max)) (widen))
      (goto-char pos))))

(provide 'prettytex-references)
;;; prettytex-references.el ends here
