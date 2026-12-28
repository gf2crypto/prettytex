;;; prettytex-references.el --- Read literal last-build labels -*- lexical-binding: t; -*-

;;; Commentary:
;; Keep these tables per consumer, not per directory.  An AUX file is
;; executable TeX.  Read only literal records and never load it as code.

;;; Code:
(require 'prettytex-master)
(require 'prettytex-citations)
(require 'prettytex-environments)
(require 'xref)

(defvar reftex-label-alist)
(defvar reftex-find-reference-format)
(defvar-local prettytex--reftex-format nil)

(defun prettytex--reftex-groups ()
  "Let RefTeX find a literal key inside a comma-separated reference.
Keep its macro pattern and the group number used for highlighting.
Leave custom local patterns and unfamiliar RefTeX versions alone."
  (let ((tail "{\\(%s\\)}"))
    (cond
     ((not (bound-and-true-p reftex-mode)) (prettytex--reftex-restore))
     ((and (bound-and-true-p reftex-find-reference-format)
           (not (local-variable-p 'reftex-find-reference-format))
           (string-suffix-p tail reftex-find-reference-format))
      (setq prettytex--reftex-format
            (concat (string-remove-suffix tail reftex-find-reference-format)
                    (rx "{" (* space)
                        (* (seq (+ (or alnum (any ":._/'-"))) (* space) "," (* space))))
                    "\\(%s\\)" (rx (* space) (any ",}"))))
      (setq-local reftex-find-reference-format prettytex--reftex-format)))))

(defun prettytex--reftex-restore ()
  (when (and prettytex--reftex-format
             (eq prettytex--reftex-format reftex-find-reference-format))
    (kill-local-variable 'reftex-find-reference-format))
  (setq prettytex--reftex-format nil))

(defvar-local prettytex--references nil)
(defvar-local prettytex--reference-tick nil)
(defvar-local prettytex--reference-previous nil
  "Non-nil if numbers describe a previous version of the selected build.")
(defvar-local prettytex--last-good-references nil
  "Pair of (MASTER . AUX) and last verified table, for a failed rebuild.")
(defcustom prettytex-show-previous-numbers t
  "Mark previous LaTeX numbers with ↺ while editing.
Only show a previous number for a unique label or bibliography record.
Show a citation key absent from the previous build as @key.
With nil, leave the original reference until a current build is available."
  :type 'boolean :group 'prettytex
  :set (lambda (symbol value)
         (set-default symbol value)
         (when (boundp 'prettytex--structure-changed-hook)
           (run-hooks 'prettytex--structure-changed-hook))))

(defface prettytex-previous-number-face '((t :inherit warning :weight bold))
  "Marker for a number taken from a previous build."
  :group 'prettytex)

(defun prettytex--reference-help (text &optional citation key)
  (if (or prettytex--reference-previous
          (and (not citation) prettytex--references
               (gethash (cons 'previous (or key text)) prettytex--references))
          (and citation prettytex--references (gethash 'previous-cites prettytex--references)))
      (concat text (if citation " · ↺ Previous build, @key has no confirmed number"
                     " · ↺ Last successful build, number may have changed"))
    text))

(defun prettytex--previous-number (number)
  (concat (propertize "↺" 'face 'prettytex-previous-number-face) number))

(defun prettytex--mark-number (number)
  (if prettytex--reference-previous
      (prettytex--previous-number number)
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

(defun prettytex--natbib-record (value)
  "Read natbib's four literal groups as (LABEL SHORT-AUTHOR YEAR LONG-AUTHOR).
Keep a confirmed label even if the author needs TeX to typeset it."
  (with-temp-buffer
    (insert value)
    (goto-char 1)
    (when-let* ((label (prettytex--tex-group))
                (year (prettytex--tex-group))
                (short (prettytex--tex-group))
                (long (prettytex--tex-group))
                ((eobp)))
      (cl-labels ((author (text)
                    (when (string-match-p (rx bos (+ (or alnum (any " .,'’{}~-"))) eos) text)
                      (let ((plain (string-trim (replace-regexp-in-string "[{}]" "" text))))
                        (unless (string-empty-p plain) (string-replace "~" "\u00a0" plain))))))
        (list label (author short)
              (when (string-match-p (rx bos (repeat 4 digit) (? alpha) eos) year) year)
              (author long))))))

(defun prettytex--aux-record (table command key value)
  (let* ((cite (equal command "bibcite"))
         (id (cons (if cite 'cite 'ref) key))
         (natbib (and cite (string-prefix-p "{" value) (prettytex--natbib-record value)))
         (number (cond (natbib (car natbib)) (cite value) (t (prettytex--aux-field value 0))))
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
      (puthash id (or natbib (cons number type)) table)
      (when-let* ((title (and (not cite) (prettytex--tex-title (prettytex--aux-field value 2)))))
        (puthash (cons 'title key) title table))))))

(defvar-local prettytex--aux-file nil)
(defvar-local prettytex--aux-problem nil)
(defvar prettytex--aux-watches nil
  "Versions used to locate the main AUX during one reference update.")

(defun prettytex--aux-watch (file)
  (let ((version (prettytex--version file)))
    (push (cons file version) prettytex--aux-watches)
    version))

(defun prettytex--aux-insert (file limit)
  "Insert a small local data FILE without format or coding hooks.
Return the version watched, or nil if FILE exceeds LIMIT or is unsafe."
  (when-let* ((version (prettytex--aux-watch file))
              ((not (bufferp (car version))))
              ((<= (cadr version) limit))
              ((not (file-symlink-p file))))
    (let ((format-alist nil) (after-insert-file-functions nil)
          (coding-system-for-read 'utf-8) (file-name-handler-alist nil))
      (insert-file-contents file nil 0 limit)
      version)))

(defun prettytex--aux-latexmk-dir (root)
  "Recognize a literal aux_dir assignment without evaluating Perl."
  (with-temp-buffer
    (let ((case-fold-search nil))
      (when (and (or (prettytex--aux-insert (expand-file-name ".latexmkrc" root) 65536)
                     (prettytex--aux-insert (expand-file-name "latexmkrc" root) 65536))
                 (re-search-forward
                  (rx bol (* blank) "$aux_dir" (* blank) "=" (* blank)
                      (group (any "'\"")) (group (+ (or alnum (any " _./-")))) (backref 1)
                      (* blank) ";" (* blank) (or "#" eol)) nil t))
        (let ((dir (match-string 2)))
          (unless (or (file-name-absolute-p dir) (member ".." (split-string dir "/"))
                      (re-search-forward (rx "$aux_dir") nil t))
            dir))))))

(defun prettytex--aux-search (root name)
  "Find a unique NAME below ROOT.  Never choose from a partial traversal."
  (let ((pending (list root)) (dirs 64) (entries 4096) found)
    (catch 'stop
      (while pending
        (let* ((dir (pop pending))
               (_ (prettytex--aux-watch dir))
               (items (directory-files-and-attributes dir t "^[^.]" t 'integer (1+ entries))))
          (when (< (cl-decf entries (length items)) 0)
            (throw 'stop 'limit))
          (dolist (item items)
            (let ((path (car item)) (type (cadr item)))
              (cond
               ((eq type t)
                (when (< (cl-decf dirs) 0) (throw 'stop 'limit))
                (push (file-name-as-directory path) pending))
               ((and (null type) (equal (file-name-nondirectory path) name)
                     (not (file-exists-p (concat (file-name-sans-extension path) ".tex"))))
                (when found (throw 'stop 'ambiguous))
                (setq found path)))))))
      found)))

(defun prettytex--aux-locate (master)
  "Return the main AUX for MASTER, including its expected path before a build."
  (let* ((root (prettytex-build-directory prettytex-current-build))
         (name (concat (prettytex-build-jobname prettytex-current-build) ".aux"))
         (adjacent (expand-file-name name root))
         (choice (cdr prettytex--aux-choice))
         (dir (unless choice (or (bound-and-true-p TeX-output-dir)
                                 (prettytex-build-aux-dir prettytex-current-build)
                                 (plist-get prettytex--build-presentation :template-dir)
                                 (prettytex--aux-latexmk-dir root)))))
    (cond
     ((or dir choice)
      (let ((file (or choice (expand-file-name name (expand-file-name dir root)))))
        (if (or (file-remote-p file) (not (file-in-directory-p file (prettytex--build-root master))))
            (progn (setq prettytex--aux-problem "AUX outside the build root") nil)
          ;; Watch creation of a not-yet-existing output directory.
          (let ((parent (file-name-directory file)))
            (unless (file-directory-p parent)
              (while (and (not (equal parent (prettytex--build-root master)))
                          (not (file-directory-p parent)))
                (setq parent (file-name-directory (directory-file-name parent))))
              (prettytex--aux-watch parent)))
          file)))
     ((file-exists-p adjacent) adjacent)
     (t
      (pcase (prettytex--aux-search root name)
        ((and (or 'limit 'ambiguous) reason)
         (setq prettytex--aux-problem
               (format "%s for %s, use M-x prettytex-select-aux-file"
                       (if (eq reason 'limit) "search limit reached" "ambiguous AUX") name))
         nil)
        (file (or file adjacent)))))))

;;;###autoload
(defun prettytex-select-aux-file (file)
  "Read numbers from FILE for this buffer's master, even with a custom jobname.
With a prefix argument or nil FILE, resume automatic lookup."
  (interactive
   (list (unless current-prefix-arg
           (read-file-name "AUX file for numbers: "
                           (and prettytex-current-master (file-name-directory prettytex-current-master))
                           nil t))))
  (unless (and prettytex--build-files-function prettytex-current-master)
    (user-error "Enable LaTeX appearance and select a main file first"))
  (let ((root (file-name-directory prettytex-current-master)))
    (when file
      (setq file (expand-file-name file root))
      (unless (and (not (file-remote-p file)) (string-suffix-p ".aux" file)
                   (file-in-directory-p file (prettytex--build-root prettytex-current-master))
                   (file-regular-p file))
        (user-error "Expected a local .aux file under %s" (prettytex--build-root prettytex-current-master))))
    (setq prettytex--aux-choice (and file (cons prettytex-current-master file)))
    (prettytex--master-update-outputs)
    (message "%s" (prettytex--describe-presentation))))

(defun prettytex--aux-recorded-p (problem paths)
  "Does exactly one input in PATHS account for this dynamic dependency?"
  (when-let* (((eq (car problem) 'dynamic))
              (parts (prettytex--template-parts (cdr problem))))
    (length= (prettytex--template-matches parts paths) 1)))

(defun prettytex--aux-recorded-inputs (main problems inputs)
  "Check template choices against MAIN and date numbers using recorded inputs."
  (let* ((root (prettytex-build-directory prettytex-current-build))
         (parents (cl-remove-if-not (lambda (p) (eq (car p) 'dynamic-parent)) problems))
         (owner (cadar parents))
         (recorded (prettytex--read-recorder prettytex-current-build main
                                             #'prettytex--aux-watch owner))
         (paths (mapcar (lambda (path) (file-relative-name path root)) recorded))
         (case-fold-search nil))
    (when (and paths (not (cdr parents))
               ;; A different local wrapper may load the same final base.
               (or (not owner)
                   (not (cl-set-exclusive-or
                         (cl-loop for (file . version) in inputs
                                  when (and version (string-suffix-p ".cls" file))
                                  collect file)
                         (cl-remove-if-not (lambda (p) (string-suffix-p ".cls" p)) recorded)
                         :test #'equal)))
               (cl-every (lambda (name) (member name paths))
                         (plist-get prettytex--build-presentation :templates))
               (cl-every (lambda (problem) (prettytex--aux-recorded-p problem paths))
                         (remq (car parents) problems)))
      (catch 'missing
        (dolist (name paths)
          (let ((path (expand-file-name name root)))
            (unless (assoc path inputs)
              (unless (prettytex--aux-watch path)
                (throw 'missing nil))
              (push (car prettytex--aux-watches) inputs))))
        inputs))))

(defun prettytex--aux-path (root path)
  (when (and path (string-match-p (rx string-start (+ (in "a-zA-Z0-9_./-")) ".aux" string-end)
                                  path)
             (not (file-name-absolute-p path))
             (not (member ".." (split-string path "/"))))
    (let ((file (expand-file-name path root)))
      (when (file-in-directory-p file root) file))))

(defun prettytex--aux-toc (table)
  "Record a literal contents line from a TOC write in the current AUX line.
Keep the printed number, never the page or the Hyperref destination."
  (when (and (save-excursion (prettytex--tex-group))
             (looking-at (rx (* blank) "{" (* blank) "\\contentsline" (* blank) "{")))
    (goto-char (1- (match-end 0)))
    (when-let* ((level (prettytex--tex-group))
                (entry (prettytex--tex-group))
                ((prettytex--tex-group))) ; Page.
      (let* ((numbered (string-match
                        (rx bos (* blank) "\\numberline" (* blank)
                            "{" (group (+ (or alnum (any ".:+/-")))) "}") entry))
             (number (and numbered (match-string 1 entry)))
             (title (if numbered (substring entry (match-end 0)) entry))
             (key (prettytex--toc-key level title)))
        (when key
          ;; A repeated title, even on an unnumbered line, is ambiguous.
          (puthash key (if (gethash key table) 'ambiguous (or number 'unnumbered))
                   table))))))

(defun prettytex--biblatex-context (table context)
  "Restrict numeric citations to a single literal biblatex context."
  (let ((old (gethash 'biblatex-context table)))
    (if (or (not context) (and old (not (equal old context))))
        (puthash 'stale-cites t table)
      (puthash 'biblatex-context context table))))

(defun prettytex--biblatex-number (table)
  "Read the key, section, context and label after the instance counter."
  (let* ((key (prettytex--tex-group))
         (section (prettytex--tex-group))
         (context (prettytex--tex-group))
         (number (prettytex--tex-group)))
    (prettytex--biblatex-context table context)
    (if (and key (equal section "0") number (string-match-p (rx bos (+ digit) eos) number))
        (prettytex--aux-record table "bibcite" key number)
      (puthash 'stale-cites t table))))

(defun prettytex--aux-parse (table root)
  "Read one AUX buffer into TABLE.  Return safe include paths below ROOT."
  (let (children)
    (while (re-search-forward
            (rx bol (* blank) "\\" (group (or "@input" "newlabel" "bibcite" "bibdata"
                                               "abx@aux@number" "abx@aux@refcontext"
                                               "abx@aux@cite" "@writefile")) "{")
            nil t)
      (let ((command (match-string 1)))
        (backward-char)
        (save-restriction
          (narrow-to-region (point) (line-end-position))
          (let ((key (prettytex--tex-group)))
            (unless key (throw 'stale nil))
            (pcase command
              ("abx@aux@refcontext" (prettytex--biblatex-context table key))
              ("abx@aux@number" (prettytex--biblatex-number table))
              ;; The first field of a citation event is a section, not a label.
              ("abx@aux@cite" (unless (equal key "0") (puthash 'stale-cites t table)))
              ("@writefile" (when (equal key "toc") (prettytex--aux-toc table)))
              ("@input" (push (or (prettytex--aux-path root key) (throw 'stale nil)) children))
              ("bibdata" (puthash 'bibdata (append (split-string key "," t "[ \t]+")
                                                  (gethash 'bibdata table)) table))
              (_ (prettytex--aux-record table command key
                                        (or (prettytex--tex-group) (throw 'stale nil)))))))))
    children))

(defun prettytex--biblatex-sources (base)
  "Read local file names from the Biber control file for BASE as plain text."
  (with-temp-buffer
    (when (prettytex--aux-insert (concat base ".bcf") (* 4 1024 1024))
      (let ((case-fold-search nil) names)
        (catch 'invalid
          (while (search-forward "<bcf:datasource" nil t)
            (unless (looking-at
                     (rx (+ blank) "type=\"file\"" (+ blank) "datatype=\"bibtex\""
                         (? (+ blank) "glob=\"false\"") (* blank) ">"
                         (group (+ (or alnum (any " _./-"))) ".bib") "</bcf:datasource>"))
              (throw 'invalid nil))
            (push (match-string-no-properties 1) names)
            (when (> (length names) 64) (throw 'invalid nil)))
          (delete-dups names))))))

(defun prettytex--bibliography-versions (table base stamp root)
  "Distinguish edits to bibliography inputs from unverified build outputs."
  (when (gethash 'biblatex-context table)
    (if-let* ((sources (prettytex--biblatex-sources base)))
        (puthash 'bibdata sources table)
      (puthash 'stale-cites t table)))
  (when-let* ((names (gethash 'bibdata table)))
    (let* ((bbl (concat base ".bbl"))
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
                (push path (gethash 'bib-files table))
                (push (cons path data) files)
                (cond ((not data) (setq valid nil))
                      ((and valid (or (bufferp (car data)) (time-less-p time (car data))))
                       ;; A bibliography edit does not date equation or section numbers.
                       (puthash 'previous-cites t table))))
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
        (when (save-excursion
                (re-search-forward (rx (or "Please (re)run Biber" "Please rerun LaTeX")) nil t))
          (puthash 'stale-cites t table))
        ;; A completed PDF can have a missing citation alongside valid
        ;; bibliography numbers.  Never use a label for the reported key.
        (save-excursion
          (while (re-search-forward (rx "Warning: Citation " (group (* nonl)) "undefined") nil t)
            (let ((warning (match-string-no-properties 1)))
              (if (string-match (rx bos (any "'`") (group (+ (not (any "'")))) "'") warning)
                  (progn
                    (push (match-string 1 warning) (gethash 'missing-cites table))
                    (puthash 'previous-cites t table))
                (puthash 'stale-cites t table)))))
        ;; The final summary can also refer to a missing citation.  Only
        ;; individual warnings identify which cross-references are unsafe.
        (save-excursion
          (while (re-search-forward
                  (rx "Warning: " (or "Label" "Reference") blank (any "'`")
                      (group (+ (not (any "'\r\n")))) "'" (* nonl)
                      (or "multiply defined" "undefined"))
                  nil t)
            (push (match-string-no-properties 1) (gethash 'unresolved-labels table))))
        (when (or (re-search-forward
                   (rx (or (seq bol "!") "Rerun to get cross-references right" "Fatal error"))
                   nil t)
                  (not (re-search-forward "^Output written on " nil t)))
          (throw 'stale 'failed))
        nil))))

(defun prettytex--read-references (inputs)
  "Read outputs matching INPUTS.  Return versions to watch on failure too."
  (setq prettytex--references nil prettytex--reference-previous nil
        prettytex--reference-tick (buffer-chars-modified-tick))
  (unless (equal (car prettytex--aux-choice) prettytex-current-master)
    (setq prettytex--aux-choice nil))
  (setq prettytex--aux-file nil prettytex--aux-problem nil)
  (let ((prettytex--aux-watches nil))
    (when (and prettytex-current-master (length= prettytex--master-paths 1))
      (condition-case err
          (setq prettytex--aux-file (prettytex--aux-locate prettytex-current-master))
        (file-error (setq prettytex--aux-problem (error-message-string err)))))
    (let ((key (cons prettytex-current-master prettytex--aux-file))
          (problems (cl-remove 'not-local prettytex-build-diagnostics :key #'car)))
      (unless (equal (car prettytex--last-good-references) key)
        (setq prettytex--last-good-references nil))
      (when prettytex--aux-file
        (when (or problems (plist-get prettytex--build-presentation :templates))
          (unless (and (cl-every (lambda (p) (memq (car p) '(dynamic dynamic-parent))) problems)
                       (setq inputs (ignore-errors
                                      (prettytex--aux-recorded-inputs
                                       prettytex--aux-file problems inputs))))
            (setq prettytex--aux-problem (format "unresolved inputs for %s" prettytex--aux-file))))
        ;; A user can point two masters at the same output directory.
        ;; Do not display another master's labels just because the job
        ;; names and even some label names coincide.
        (when (and (not prettytex--aux-problem)
                   (not (prettytex-build-recorded prettytex-current-build))
                   (file-exists-p prettytex--aux-file)
                   (let ((fls (concat (file-name-sans-extension prettytex--aux-file) ".fls")))
                     (and (prettytex--aux-watch fls)
                          (not (prettytex--read-recorder prettytex-current-build
                                                         prettytex--aux-file #'ignore)))))
          (setq prettytex--aux-problem (format "unverified recorder for %s" prettytex--aux-file)))
        (unless prettytex--aux-problem
          (setq prettytex--aux-watches
                (nconc (prettytex--aux-load prettytex--aux-file inputs key)
                       prettytex--aux-watches)))))
    prettytex--aux-watches))

(defun prettytex--latexmk-records (master aux)
  "Read file sizes and checksums from one successful latexmk rule.
MASTER and AUX are lists of accepted spellings for the selected build."
  (let ((case-fold-search nil))
    (when-let* (((looking-at (rx "# Fdb version 4" eol)))
                ((re-search-forward
                  (rx bol "[\"" (? (or "pdf" "xe" "lua")) "latex\"] " (+ (in "0-9."))
                      " \"" (group (+ (not (any "\"\n")))) "\" " (* nonl) " 0" eol)
                  nil t))
                ((member (match-string 1) master))
                (end (save-excursion
                       (when (re-search-forward (rx bol (or "[" "  (generated)")) nil t)
                         (unless (eq (char-before) ?\[) (point)))))
                ;; An AUX read by the engine might belong to another document.
                ((save-excursion
                   (goto-char end)
                   (let (found)
                     (while (and (not found) (zerop (forward-line 1))
                                 (looking-at (rx "  \"" (group (+ (not (any "\"\n")))) "\"" eol)))
                       (setq found (member (match-string 1) aux)))
                     found))))
      (let ((records (make-hash-table :test #'equal)))
        (while (re-search-forward
                (rx bol "  \"" (group (+ (not (any "\"\n")))) "\" " (+ (in "0-9."))
                    " " (group (+ digit)) " " (group (= 32 xdigit)) " \"")
                end t)
          (let ((name (match-string 1)))
            (puthash name (if (gethash name records) 'ambiguous
                            (cons (string-to-number (match-string 2)) (match-string 3)))
                     records)))
        records))))

(defun prettytex--latexmk-inputs-match-p (main newer)
  "Check NEWER input versions against a successful latexmk run for MAIN.
Only read paths already known to the build.  Match the AUX itself as
well, so an unrelated or obsolete database cannot certify these inputs."
  (let* ((dir (prettytex-build-directory prettytex-current-build))
         (master (prettytex-build-master prettytex-current-build))
         (root (prettytex-build-root prettytex-current-build))
         (db (concat (file-name-sans-extension main) ".fdb_latexmk"))
         (budget (* 8 1024 1024)))
    (condition-case nil
        (when-let* ((master)
                    (aux (prettytex--version main))
                    ((not (bufferp (car aux))))
                    (records
                     (with-temp-buffer
                       (when-let* ((version (prettytex--aux-insert db (* 1024 1024)))
                                   ((not (time-less-p (car version) (car aux)))))
                         (prettytex--latexmk-records
                          (list master (file-relative-name master dir))
                          (list main (file-relative-name main dir)))))))
          (cl-every
           (lambda (entry)
             (let* ((path (car entry)) (version (cdr entry))
                    (record (or (gethash (file-relative-name path dir) records)
                                (gethash path records))))
               (and (consp record) (equal (car record) (cadr version))
                    (>= (cl-decf budget (car record)) 0)
                    (file-in-directory-p path root)
                    (not (file-symlink-p path))
                    (with-temp-buffer
                      (set-buffer-multibyte nil)
                      (insert-file-contents-literally path nil 0 (car record))
                      (equal (cdr record) (md5 (current-buffer))))
                    (equal version (prettytex--version path)))))
           (cons (cons main aux) newer)))
      (file-error nil))))

(defun prettytex--aux-label-warnings (table old)
  "Keep verified numbers in TABLE and consult OLD only for reported keys."
  (dolist (name (delete-dups (gethash 'unresolved-labels table)))
    (let ((reuse (and old (consp (gethash (cons 'ref name) old))
                      (not (eq (gethash (cons 'ref name) table) 'ambiguous)))))
      (dolist (kind '(ref cref title))
        (let* ((id (cons kind name)) (value (and reuse (gethash id old))))
          (if value (puthash id value table) (remhash id table))))
      (when reuse (puthash (cons 'previous name) t table)))))

(defun prettytex--aux-load (main inputs key)
  "Read MAIN and related outputs for INPUTS.  Retain old data only for KEY."
  (let* ((base (file-name-sans-extension main))
         (source-dir (prettytex-build-bib-directory prettytex-current-build))
         (root (file-name-directory main))
         (log (concat base ".log"))
         (queue (list main))
         (table (make-hash-table :test #'equal))
         (budget (* 8 1024 1024))
         (previous (buffer-modified-p))
         oldest stamp files result)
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
                  (when (or (not oldest) (time-less-p time oldest)) (setq oldest time))
                  (dolist (child (prettytex--aux-read-file file table root))
                    (when (or (assoc child files) (member child queue)
                              (>= (length queue) 128))
                      (throw 'stale nil))
                    (push child queue))))
              (unless previous
                (let (newer)
                  (dolist (entry inputs)
                    (when-let* ((time (cadr entry)))
                      (cond ((bufferp time) (setq previous t))
                            ((time-less-p oldest time) (push entry newer)))))
                  (when (and newer (not previous)
                             (not (prettytex--latexmk-inputs-match-p main newer)))
                    (setq previous t))))
              (setq files (nconc (prettytex--bibliography-versions table base stamp source-dir)
                                 files))
              (unless (or (prettytex--versions-changed-p files)
                          (prettytex--versions-changed-p prettytex--aux-watches)) 'ok))))
    (dolist (missing (gethash 'missing-cites table))
      (remhash (cons 'cite missing) table))
    (pcase result
      ('ok
       (if (gethash 'unresolved-labels table)
           (prettytex--aux-label-warnings table (cdr prettytex--last-good-references))
         (setq prettytex--last-good-references (cons key table)))
       (setq prettytex--references table prettytex--reference-previous previous))
      ('failed
       ;; A failed TeX run can overwrite the AUX before reporting the error.
       (setq prettytex--references (cdr prettytex--last-good-references)
             prettytex--reference-previous t)))
    files))

(defun prettytex--references-current-p ()
  ;; Font locking can temporarily mark a buffer modified by adding properties.
  (and prettytex--references (eql prettytex--reference-tick (buffer-chars-modified-tick))
       (equal prettytex--last-master-input (prettytex--master-input))))

(defun prettytex--reference-text (kind keys &optional citation)
  "Format a confirmed reference or parsed CITATION for KEYS."
  (when (prettytex--references-current-p)
    (let ((names (split-string keys "," nil "[ \t]+")))
      (cond
       ((eq kind 'cite)
        (let ((previous (or prettytex--reference-previous
                            (gethash 'previous-cites prettytex--references))))
          (unless (or (gethash 'stale-cites prettytex--references)
                      (and previous (not prettytex-show-previous-numbers)))
            (prettytex--citation-text
             (or citation (prettytex--make-citation :command "cite" :groups (list (cons nil names))))
             prettytex--references (and previous #'prettytex--previous-number)))))
       ((length= names 1)
        (let ((target (and prettytex--master-labels (gethash keys prettytex--master-labels)))
              (prettytex--reference-previous
               (or prettytex--reference-previous (gethash (cons 'previous keys) prettytex--references))))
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
  "Return a number only for KEY's actual label or heading at POS."
  (when-let* (prettytex--master-labels
              (target (gethash key prettytex--master-labels))
              ((equal (car-safe target) buffer-file-name))
              ((= (cdr target) pos)))
    (if (stringp key) (prettytex--reference-text 'ref key)
      (when (and (prettytex--references-current-p)
                 (or (not prettytex--reference-previous) prettytex-show-previous-numbers))
        (let ((number (gethash key prettytex--references)))
          (when (stringp number) (prettytex--mark-number number)))))))

(defconst prettytex--reference-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "M-.") #'prettytex-follow-reference)
    (define-key map [mouse-1] #'prettytex-follow-reference)
    map))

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
