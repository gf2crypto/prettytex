;;; prettytex-links.el --- Read citations and statements in context -*- lexical-binding: t; -*-

;;; Commentary:
;; Keep file access out of font locking.  Only an explicit click asks
;; Citar for attachments.  Hovering never visits a file or starts TeX.

;;; Code:
(require 'prettytex-references)
(require 'prettytex-render)
(declare-function bibtex-set-dialect "bibtex" (&optional dialect local))
(declare-function bibtex-parse-entry "bibtex" (&optional content keep-opt-alt))
(declare-function citar-get-entry "citar" (key))
(declare-function citar-get-files "citar" (&optional keys))
(declare-function citar-file-open "citar-file" (file))
(defvar citar-bibliography)
(defvar citar-major-mode-functions)

(defvar-local prettytex--bib-cache nil)

(defun prettytex--local-bibs (paths)
  (delete-dups (cl-loop for path in (ensure-list paths)
                        when (and (stringp path) (not (file-remote-p path)))
                        collect (expand-file-name path))))

(defun prettytex--bib-files ()
  "Prefer literal bibliography inputs of this build to Citar defaults."
  (prettytex--local-bibs (or (gethash 'bib-files prettytex--references)
                             (bound-and-true-p citar-bibliography))))

(defun prettytex--link-lines (text)
  "Wrap long tooltip lines while preserving the faces and raised scripts."
  (if (<= (string-width text) 72) text
    (with-temp-buffer
      (insert text)
      (let ((fill-column 72)
            (sentence-end-double-space nil))
        (fill-region (point-min) (point-max)))
      (buffer-string))))

(defun prettytex--bib-record (key)
  "Read one literal KEY from the current data buffer, including its position."
  (require 'bibtex)
  (bibtex-set-dialect 'biblatex t)
  (goto-char (point-min))
  (let ((case-fold-search nil)
        (pattern (concat (rx bol (* blank) "@" (+ alpha) (* space) (any "{(") (* space))
                         (regexp-quote key) (rx (* space) ","))))
    (when (re-search-forward pattern nil t)
      (let ((pos (match-beginning 0)))
        (if (re-search-forward pattern nil t) 'ambiguous
          (goto-char pos)
          (skip-chars-forward " \t")
          (when-let* ((case-fold-search t)
                      (entry (bibtex-parse-entry t))
                      ((equal key (cdr (assoc "=key=" entry)))))
            (cons pos entry)))))))

(defun prettytex--bib-read (key versions)
  "Check KEY for conflicts in the bibliography inputs with VERSIONS."
  (let ((budget (* 8 1024 1024)) result)
    (catch 'done
      (dolist (file versions)
        (when (cdr file)
          (when (< (cl-decf budget (nth 2 file)) 0) (throw 'done nil))
          (when-let* ((record (with-temp-buffer
                                (prettytex--insert-version (car file) (cdr file))
                                (prettytex--bib-record key))))
            (when (or result (eq record 'ambiguous)) (throw 'done nil))
            (setq result (cons (car file) record))
            ;; Citar's own list is ordered from local to global.
            (unless (gethash 'bib-files prettytex--references) (throw 'done result)))))
      result)))

(defun prettytex--bib-lookup (key)
  "Return (FILE POSITION . FIELDS) for a unique KEY, or nil."
  (when-let* ((files (prettytex--bib-files))
              (versions (mapcar (lambda (path) (cons path (prettytex--version path))) files)))
    (unless (equal versions (car prettytex--bib-cache))
      (setq prettytex--bib-cache (cons versions (make-hash-table :test #'equal))))
    (let* ((cache (cdr prettytex--bib-cache)) (old (gethash key cache :missing)))
      (if (eq old :missing)
          (puthash key (prettytex--bib-read key versions) cache)
        old))))

(defun prettytex--bib-value (entry &rest names)
  (when-let* ((raw (cl-some (lambda (name) (cdr (assoc-string name entry t))) names)))
    (string-join (split-string (replace-regexp-in-string "[{}]" "" raw) "[ \t\r\n]+" t) " ")))

(defun prettytex--bib-field (entry &rest names)
  (when-let* ((value (apply #'prettytex--bib-value entry names)))
    (prettytex--link-lines (truncate-string-to-width value 180 nil nil "…"))))

(defun prettytex--citation-help (key)
  (let* ((entry (cddr (prettytex--bib-lookup key)))
         (record (gethash (cons 'cite key) prettytex--references))
         (author (or (prettytex--bib-field entry "author" "editor") (nth 1 record)))
         (title (prettytex--bib-field entry "title"))
         (journal (prettytex--bib-field entry "journaltitle" "journal" "booktitle" "publisher"))
         (year (or (prettytex--bib-field entry "year" "date") (nth 2 record))))
    (string-join
     (delq nil (list author (and title (propertize title 'face 'bold))
                     (when (or journal year) (string-join (delq nil (list journal year)) ", "))
                     (prettytex--reference-help key t))) "\n")))

(defun prettytex--citar-pdfs (key)
  (let ((files (citar-get-files key)))
    (delete-dups
     (cl-loop for file in (and files (gethash key files))
              when (and (stringp file) (string-suffix-p ".pdf" file t)
                        (not (file-remote-p file)) (file-regular-p file) (file-readable-p file))
              collect (expand-file-name file)))))

(defun prettytex--citation-pdfs (key)
  "Ask Citar for readable local PDFs, without prompting for another master."
  (when (require 'citar nil t)
    (let* ((citar-major-mode-functions nil)
           (files (prettytex--bib-files))
           (others (seq-difference (prettytex--local-bibs citar-bibliography) files)))
      (or (let ((citar-bibliography files)) (prettytex--citar-pdfs key))
          ;; Exporting a bibliography often strips the personal file field.
          ;; A shared key alone does not identify a work across projects.
          (when-let* ((others)
                      (title (prettytex--bib-value (cddr (prettytex--bib-lookup key)) "title"))
                      ((not (string-empty-p title)))
                      (citar-bibliography others)
                      (global (citar-get-entry key))
                      ((equal title (prettytex--bib-value global "title"))))
            (prettytex--citar-pdfs key))))))

;;;###autoload
(defun prettytex-open-citation (&optional event entry-only)
  "Open the PDF at mouse EVENT or point, or visit its bibliography entry.
With prefix argument ENTRY-ONLY, go straight to the entry."
  (interactive (list (when (mouse-event-p last-input-event) last-input-event)
                     current-prefix-arg))
  (when event (mouse-set-point event))
  (let ((key (get-char-property (point) 'prettytex-cite-key)))
    (unless (and key (prettytex--references-current-p))
      (user-error "No current PrettyTeX citation here"))
    (let* ((files (unless entry-only
                    (condition-case err (prettytex--citation-pdfs key)
                      (error (message "Citar: %s" (error-message-string err)) nil))))
           (file (if (cdr files) (completing-read "PDF: " files nil t) (car files)))
           (entry (unless file (prettytex--bib-lookup key)))
           (enable-local-eval nil)
           (enable-local-variables :safe))
      (cond
       (file (citar-file-open file))
       (entry
        (let ((buffer (find-file-noselect (car entry))))
          (xref-push-marker-stack)
          (switch-to-buffer buffer)
          (unless (<= (point-min) (cadr entry) (point-max)) (widen))
          (goto-char (cadr entry))))
       (t (user-error "No unique bibliography entry for %s" key))))))

(defconst prettytex--citation-source-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "M-.") #'prettytex-open-citation)
    map))

(defconst prettytex--citation-keymap
  (let ((map (copy-keymap prettytex--citation-source-map)))
    (define-key map [mouse-1] #'prettytex-open-citation)
    map))

(defun prettytex--init-link (part kind key hint)
  "Attach a link both to PART and to the replacement string hit by the mouse."
  (let ((text (overlay-get part 'prettytex-value))
        (map (if (eq kind 'cite) prettytex--citation-keymap prettytex--reference-map)))
    (overlay-put part 'prettytex-link kind)
    (overlay-put part 'prettytex-key key)
    (overlay-put part 'prettytex-hint hint)
    (overlay-put part 'priority '(nil . 1))
    (add-text-properties 0 (length text)
                         (list 'keymap map 'mouse-face 'highlight 'help-echo #'prettytex--link-help
                               'prettytex-link kind 'prettytex-key key 'prettytex-hint hint)
                         text)
    (prettytex--show-link part nil)))

(defun prettytex--show-link (part reveal)
  "Keep normal mouse editing on a revealed citation."
  (when (eq (overlay-get part 'prettytex-link) 'cite)
    (overlay-put part 'keymap (if reveal prettytex--citation-source-map prettytex--citation-keymap))
    (overlay-put part 'mouse-face (unless reveal 'highlight)))
  (overlay-put part 'help-echo (if reveal (overlay-get part 'prettytex-hint)
                                #'prettytex--link-help)))

(defun prettytex--statement-until (env)
  "Read up to the end of ENV, skipping comments and rejecting mismatched ends."
  (let ((start (point)) (stack (list env)) pieces)
    (catch 'done
      (while (re-search-forward
              (rx (or (seq "%" (* nonl)) (seq "\\" (or "end" "begin" nonl)))) nil t)
        (let ((token (match-string-no-properties 0)) (beg (match-beginning 0)))
          (cond
           ((string-prefix-p "%" token)
            (push (buffer-substring-no-properties start beg) pieces)
            (setq start (point)))
           ((member token '("\\begin" "\\end"))
            (when-let* ((name (prettytex--tex-environment-name)))
              (cond
               ((equal token "\\begin")
                (when (member name '("proof" "document")) (throw 'done nil))
                (push name stack))
               ((not (equal name (pop stack))) (throw 'done nil))
               ((null stack)
                (push (buffer-substring-no-properties start beg) pieces)
                (throw 'done (string-join (split-string (apply #'concat (nreverse pieces))
                                                        "[ \t\n\r]+" t) " "))))))))))))

(defun prettytex--statement-at (pos key env)
  "Read a bounded statement with KEY at POS just after the ENV heading."
  (save-excursion
    (save-restriction
      (widen)
      (goto-char pos)
      (narrow-to-region (max (point-min) (- pos 1024)) (min (point-max) (+ pos 4096)))
      (let ((case-fold-search nil))
        (when-let* (((looking-at prettytex-tex-label-regexp))
                    ((equal key (match-string-no-properties 1)))
                    (start (match-end 0))
                    ((re-search-backward (concat (rx "\\begin" (* space) "{")
                                                 (regexp-quote env) "}") nil t)))
          (goto-char (match-end 0))
          (prettytex--tex-group t)
          (when (and (looking-at (rx (* (or space (seq "%" (* nonl) "\n")))))
                     (= (match-end 0) pos))
            (goto-char start)
            (prettytex--statement-until env)))))))

(defun prettytex--statement-body (target key env)
  "Use the live source or the verified version of an included chapter."
  (let ((file (car target)) (pos (cdr target)))
    (if (equal file buffer-file-name)
        (prettytex--statement-at pos key env)
      (when-let* ((version (cdr (assoc file prettytex--master-files)))
                  ((equal version (prettytex--version file))))
        (with-temp-buffer
          (prettytex--insert-version file version)
          (prettytex--statement-at pos key env))))))

(defvar prettytex--statement-deadline nil
  "Stop decorating additional formulas in a long completion list at this time.")

(defun prettytex--statement-math (body bindings &optional plain cache)
  "Format formulas in BODY using BINDINGS.  PLAIN keeps scripts in text.
CACHE shares rules for identical bindings during one completion request."
  (let ((prettytex--auto-rules
         (or (and cache (gethash bindings cache))
             (let ((rules (car (prettytex--materialize bindings prettytex-current-master))))
               (when cache (puthash bindings rules cache))
               rules)))
        (pos 0) parts)
    (while (and (or (not prettytex--statement-deadline)
                    (< (float-time) prettytex--statement-deadline))
                (string-match (rx (or "\\\\" "\\$" "\\(" "\\[" "$$" "$")) body pos))
      (let* ((open (match-string 0 body)) (from (match-beginning 0)) (start (match-end 0))
             (close (pcase open ("\\(" "\\)") ("\\[" "\\]") ((or "$" "$$") open)))
             (end (and close (string-search close body start))))
        (push (substring body pos from) parts)
        (setq pos (if end (+ end (length close)) start))
        (push (or (when-let* ((end) (tree (prettytex--parse (substring body start end))))
                    (prettytex--render tree (and (not plain) (display-graphic-p)) t))
                  (substring body from pos)) parts)))
    (push (substring body pos) parts)
    (apply #'concat (nreverse parts))))

(defun prettytex--statement-help (key hint)
  (when-let* (((not prettytex--master-timer))
              (context (and prettytex--label-contexts (gethash key prettytex--label-contexts)))
              (target (gethash key prettytex--master-labels))
              ((consp target))
              (rule (prettytex--resolve-environment (car context) (cdr context)))
              ((not (plist-get rule :proof)))
              (title (plist-get rule :title))
              (number (prettytex--reference-text 'ref key))
              (body (prettytex--statement-body target key (car context)))
              ((not (string-empty-p body))))
    (concat (propertize (concat title " " number) 'face 'bold) "\n"
            (prettytex--link-lines
             (prettytex--statement-math (truncate-string-to-width body 600 nil nil "…")
                                        (cdr context)))
            "\n" hint)))

(defun prettytex--link-help (window object pos)
  "Resolve help in WINDOW for a display string or an overlay OBJECT at POS."
  (when-let* ((buffer (if (overlayp object) (overlay-buffer object)
                        (and (stringp object) (window-live-p window) (window-buffer window)))))
    (with-current-buffer buffer
      (save-excursion
        (save-match-data
          (let* ((props (if (overlayp object) (overlay-properties object)
                          (text-properties-at pos object)))
                 (key (plist-get props 'prettytex-key))
                 (hint (plist-get props 'prettytex-hint)))
            (or (and key (prettytex--references-current-p)
                     (ignore-errors
                       (if (eq (plist-get props 'prettytex-link) 'cite)
                           (prettytex--citation-help key)
                         (prettytex--statement-help key hint))))
                hint key)))))))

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
                                 " · ") nil key))
      (prettytex--init-link (or (car (overlay-get owner 'prettytex-parts)) owner)
                            'ref key (overlay-get owner 'help-echo)))))

(provide 'prettytex-links)
;;; prettytex-links.el ends here
