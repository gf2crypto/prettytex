;;; prettytex-master.el --- Resolve local TeX builds at point -*- lexical-binding: t; -*-

;;; Commentary:
;; Never call TeX-master-file: even without prompting it can change
;; TeX-master.  Explicit and AUCTeX choices belong to this buffer alone.
;; With no choice, retain all verified inclusion paths.  Only rules
;; common to every path can be used without further disambiguation.

;;; Code:
(require 'prettytex-deps)
(require 'prettytex-core)

(defvar TeX-master)
(defvar TeX-output-dir)
(defvar TeX-transient-master)
(defvar-local prettytex-current-master nil
  "Absolute main file selected for display, or nil if unresolved.")
(defvar-local prettytex-master-candidates nil
  "Main files found to include this buffer.")
(defvar-local prettytex--master-choice nil)
(defvar-local prettytex--aux-choice nil
  "Explicit (MASTER . AUX) choice for this buffer.")
(defvar prettytex--discovered-aux nil
  "One (MASTER . AUX) found by the reference reader after the first pass.")
(defvar prettytex--aux-file)
(defvar prettytex--references)
(defvar prettytex--reference-previous)
(defvar-local prettytex--last-master-input nil)
(defvar-local prettytex--master-paths nil)
(defvar-local prettytex--master-timer nil)
(defvar-local prettytex--master-reuse nil
  "Whether all edits pending on the master timer allow reuse of unchanged notation.")
(defvar-local prettytex--environments nil)
(defvar-local prettytex--master-dirty nil)
(defvar-local prettytex--master-files nil
  "Input versions used to compute the current notation, including this file.")
(defvar-local prettytex--section-events nil
  "Last verified events of ordinary sections in this buffer's build.")
(defvar-local prettytex--master-labels nil
  "Unique positions of labels and literal TOC titles in the selected build.")
(defvar-local prettytex--label-contexts nil
  "Enclosing environments and notation at labels in the selected build.")
(defvar-local prettytex--build-files-function nil
  "Optional reader of build outputs given input versions.  Return files to watch.")
(defvar-local prettytex--references-changed-hook nil
  "Refresh numbers when the notation and document presentation are unchanged.")

(defun prettytex--master-input ()
  (let ((value (bound-and-true-p TeX-master)))
    (list buffer-file-name prettytex--master-choice
          (if (and (memq value '(nil shared)) (bound-and-true-p TeX-transient-master))
              TeX-transient-master
            value)
          (bound-and-true-p TeX-output-dir) (getenv "TEXINPUTS")
          prettytex-build-resolvers prettytex-kpsewhich-roots)))

(defun prettytex--master-name (name)
  (when (and (stringp name) (not (string-empty-p name))
             (not (file-remote-p name)))
    (expand-file-name (if (file-name-extension name) name (concat name ".tex"))
                      (if buffer-file-name (file-name-directory buffer-file-name)
                        default-directory))))

(defun prettytex--master-document-p (node)
  (or (cl-some (lambda (ev)
                 (or (equal (cdr ev) '(enter "document"))
                     (and (eq (cadr ev) 'file) (equal (nth 3 ev) "cls"))))
               (cdr node))
      ;; Some masters get their class and document environment from an input.
      (and (stringp (car node))
           (cl-find 'file (cdr node) :key #'cadr)
           (ignore-errors
             (run-hook-with-args-until-success 'prettytex-build-resolvers (car node))))))

(defun prettytex--master-neighbors (target)
  "Search locally, without running a project backend or walking subtrees."
  (let ((dir (file-name-directory target)) files)
    (dotimes (_ 4)
      (when (and dir (not (equal dir (expand-file-name "~/")))
                 (not (equal dir "/")) (<= (length files) 64))
        (let ((siblings (ignore-errors (directory-files dir t "\\.tex\\'" nil 66))))
          (dolist (buffer (buffer-list))
            (when-let* ((file (buffer-file-name buffer))
                        ((equal dir (file-name-directory file)))
                        ((string-suffix-p ".tex" file)))
              (cl-pushnew file siblings :test #'equal)))
          (dolist (file (sort siblings #'string<))
            (unless (or (equal file target) (> (length files) 64))
              (push file files))))
        (setq dir (unless (file-exists-p (expand-file-name ".git" dir))
                    (file-name-directory (directory-file-name dir))))))
    (nreverse files)))

(defun prettytex--master-visit (graph node)
  (let* ((master (car node))
         (file (and (stringp master) master))
         (build (condition-case err
                    (prettytex--build-resolve file default-directory)
                  (error
                   (prettytex--problem graph 'build (error-message-string err))
                   (let (prettytex-build-resolvers)
                     (prettytex--build-resolve file default-directory)))))
         (dir (prettytex-build-directory build))
         (job (and (equal master (car prettytex--aux-choice)) (cdr prettytex--aux-choice)))
         (output (or (bound-and-true-p TeX-output-dir)
                     (prettytex-build-aux-dir build) dir))
         (aux (and file
                   (or job (and (equal file (car prettytex--discovered-aux))
                                (cdr prettytex--discovered-aux))
                       (expand-file-name (concat (prettytex-build-jobname build) ".aux")
                                         (expand-file-name output dir)))))
         (records (and aux (not (file-remote-p aux))
                       (file-in-directory-p aux (prettytex-build-root build))
                       (prettytex--read-recorder build aux
                         (lambda (path) (prettytex--graph-watch graph path)))))
         (prettytex--template-records
          (and job (mapcar (lambda (path) (file-relative-name path dir)) records))))
    (setf (prettytex-build-recorded build) records)
    (prettytex--prepare-search graph build)
    (prettytex--walk-tex graph node dir nil)
    ;; The recorder is an output.  Its timestamp must not date the AUX.
    (when job
      (setf (plist-get (prettytex--graph-presentation graph) :template-aux) job))))

(defun prettytex--master-discover (graph file)
  "Keep only verified paths to FILE, with a shared budget for all candidates."
  (let ((neighbors (prettytex--master-neighbors file)) candidates)
    (when (> (length neighbors) 64)
      (prettytex--problem graph 'limit file)
      (setq neighbors (butlast neighbors)))
    (catch 'limit
      (dolist (candidate neighbors)
        (let* ((trial (make-prettytex--graph
                       :target file :visits (prettytex--graph-visits graph)
                       :bytes (prettytex--graph-bytes graph) :steps (prettytex--graph-steps graph)))
               (node (prettytex--load-node trial candidate nil)))
          (when (prettytex--master-document-p node)
            (prettytex--master-visit trial node))
          (setf (prettytex--graph-visits graph) (prettytex--graph-visits trial)
                (prettytex--graph-bytes graph) (prettytex--graph-bytes trial)
                (prettytex--graph-steps graph) (prettytex--graph-steps trial))
          (when-let* ((issue (assq 'limit (prettytex--graph-problems trial))))
            (push issue (prettytex--graph-problems graph))
            (throw 'limit nil))
          (when (prettytex--graph-paths trial)
            (push candidate candidates)
            (setf (prettytex--graph-build graph) (prettytex--graph-build trial))
            ;; Used only when exactly one candidate survives discovery.
            (setf (prettytex--graph-labels graph) (prettytex--graph-labels trial))
            (setf (prettytex--graph-label-contexts graph) (prettytex--graph-label-contexts trial))
            (setf (prettytex--graph-presentation graph) (prettytex--graph-presentation trial))
            (dolist (entry (prettytex--graph-files trial))
              (cl-pushnew entry (prettytex--graph-files graph) :test #'equal))
            (dolist (issue (prettytex--graph-problems trial))
              (cl-pushnew issue (prettytex--graph-problems graph) :test #'equal))
            (setf (prettytex--graph-paths graph)
                  (append (prettytex--graph-paths trial) (prettytex--graph-paths graph)))))))
    candidates))

(defun prettytex--master-resolve (input)
  "Find builds for INPUT, returning dependency versions and notation paths."
  (let* ((file (car input))
         (target (or file :buffer))
         (request (or (cadr input) (nth 2 input)))
         (root (if (eq request t) file (prettytex--master-name request)))
         (graph (make-prettytex--graph :target target))
         (prettytex--auto-rules nil)
         (prettytex-preamble-profile nil)
         candidates)
    (cond
     ((or (and file (file-remote-p file)) (file-remote-p default-directory))
      (prettytex--problem graph 'nonlocal file))
     ((and (stringp request) (not root))
      (prettytex--problem graph 'invalid-master request))
     (root
      (when-let* ((node (prettytex--load-node graph root nil)))
        (prettytex--master-visit graph node)
        (if (prettytex--graph-paths graph) (push root candidates)
          (prettytex--problem graph 'not-included file))))
     (t
      (let ((self (if file (prettytex--load-node graph file nil)
                    (save-restriction
                      (widen)
                      (cons target (prettytex-tex-events
                                    (buffer-substring-no-properties (point-min) (point-max)) t))))))
        (cond
         ((not self))
         ((or (not file) (prettytex--master-document-p self))
          (when file (push file candidates))
          (prettytex--master-visit graph self))
         (t
          (setq candidates (prettytex--master-discover graph file))
          (unless candidates
            (prettytex--problem graph 'unknown-master file)
            (prettytex--master-visit graph self)))))))
    ;; Never infer a unique build from an incomplete search.
    (when (assq 'limit (prettytex--graph-problems graph))
      (setf (prettytex--graph-paths graph) nil))
    (setq candidates (sort candidates #'string<)
          prettytex-master-candidates candidates
          prettytex-current-master (when (and (prettytex--graph-paths graph)
                                              (length= candidates 1)) (car candidates)))
    (when (cdr candidates)
      (prettytex--problem graph 'ambiguous prettytex-master-candidates))
    graph))

(defun prettytex--checkpoint (points pos)
  "Find the last position in POINTS that does not exceed POS."
  (let ((lo 0) (hi (length points)))
    (while (> (- hi lo) 1)
      (let ((mid (/ (+ lo hi) 2)))
        (if (<= (car (aref points mid)) pos) (setq lo mid) (setq hi mid))))
    lo))

(defun prettytex--merge-notation (first other)
  "Keep identical rules, blocking absent or conflicting ones even on expansion."
  (let ((rules (car first)) (origins (cadr first)))
    (dolist (table (list rules (car other)))
      (maphash
       (lambda (name _)
         (unless (equal (gethash name rules) (gethash name (car other)))
           (puthash name '(unsupported) rules)
           (puthash name (list "ambiguous inclusion") origins)))
       table))
    first))

(defun prettytex--master-environment (pos)
  "Memoize a rule table per combination of inclusion sites at POS."
  (when prettytex--master-paths
    (let ((key (mapcar (lambda (path) (prettytex--checkpoint (cdr path) pos))
                       prettytex--master-paths)))
      (or (gethash key prettytex--environments)
          (let (merged)
            (cl-mapc
             (lambda (visit index)
               (let* ((master (caar visit))
                      (env (prettytex--materialize (cdr (aref (cdr visit) index))
                                                  (when (stringp master) master))))
                 (if merged (prettytex--merge-notation merged env) (setq merged env))))
             prettytex--master-paths key)
            (puthash key (append merged (list (hash-table-count prettytex--environments)))
                     prettytex--environments))))))

(defun prettytex--master-dependencies ()
  "Return project inputs other than the source handled by change hooks."
  (cl-remove buffer-file-name prettytex--master-files :key #'car :test #'equal))

(defun prettytex--master-watch ()
  "Watch inputs and any additional outputs used by the structure mode."
  (let* ((outputs (when prettytex--build-files-function
                    (funcall prettytex--build-files-function prettytex--master-files)))
         (watched (plist-get prettytex--build-presentation :recorder))
         (aux (and prettytex--build-files-function prettytex--aux-file))
         (fls (and aux (concat (file-name-sans-extension aux) ".fls"))))
    ;; Only after walking the source do we know if a unique subdirectory
    ;; or a literal latexmk setting supplies a different output location.
    (if (and fls (not prettytex--discovered-aux) (not (assoc fls watched))
             (assq 'missing prettytex-build-diagnostics) (file-regular-p fls))
        (let ((prettytex--discovered-aux (cons prettytex-current-master aux)))
          (prettytex--master-rebuild))
      (prettytex--watch
       (append watched outputs (prettytex--master-dependencies))
       (lambda () (prettytex--master-update-outputs t))))))

(defun prettytex--master-watched-files ()
  "Return watched file versions without directory timestamps.
Searching for an AUX also watches directories where Emacs creates
lock files and backups."
  (cl-remove-if (lambda (entry) (directory-name-p (car entry))) prettytex--watched-files))

(defun prettytex--section-snapshots ()
  "Keep shared event lists for sections whose positions affect only labels.
Definitions and aliases carry source locations into the notation registry.
Always revisit the graph for those files and for generated inputs."
  (when (and prettytex-current-master (length= prettytex--master-paths 1)
             (not (cl-remove 'not-local prettytex-build-diagnostics :key #'car)))
    (cl-loop for (file . version) in prettytex--master-files
             for cached = (and version (string-suffix-p ".tex" file)
                               (not (equal file buffer-file-name))
                               (not (equal file prettytex-current-master))
                               (gethash (cons file nil) prettytex--file-cache))
             when (and cached (equal version (car cached))
                       (cl-every (lambda (ev) (memq (cadr ev) '(enter leave label file)))
                                 (cdr cached)))
             collect (cons file (cdr cached)))))

(defun prettytex--changed-section ()
  "Return (ENTRY . VERSION) if only one unsaved section has changed.
Check all watched versions, including outputs.  ENTRY must be shared
by the input graph and the list watched for changes."
  (catch 'changed
    (let (found)
      (dolist (entry prettytex--watched-files)
        (let ((version (prettytex--version (car entry))))
          (unless (equal version (cdr entry))
            (unless (and (not found) (bufferp (car version))
                         (<= (cadr version) (* 4 1024 1024))
                         (eq entry (assoc (car entry) prettytex--master-files)))
              (throw 'changed nil))
            (setq found (cons entry version)))))
      found)))

(defun prettytex--advance-section ()
  "Accept an unsaved section edit if all events still occur in order."
  (when-let* ((prettytex--section-events)
              (change (prettytex--changed-section))
              (entry (car change))
              (file (car entry))
              (snapshot (assoc file prettytex--section-events)))
    (let ((events (prettytex--read-events file (cdr change))))
      (when (equal (mapcar #'cdr (cdr snapshot)) (mapcar #'cdr events))
        ;; Links look up their position by key.  Keep duplicates ambiguous.
        (dolist (event events)
          (when (eq (cadr event) 'label)
            (let ((target (gethash (nth 2 event) prettytex--master-labels)))
              (when (equal (car-safe target) file) (setcdr target (car event))))))
        (setcdr snapshot events)
        (setcdr entry (cdr change))
        (let ((previous (bound-and-true-p prettytex--reference-previous))
              (refs (bound-and-true-p prettytex--references)))
          (when refs (setq prettytex--reference-previous t))
          (prettytex--master-refresh-annotations refs prettytex--master-labels previous))
        t))))

(defun prettytex--master-update-outputs (&optional notified)
  "Refresh references without discarding math when only outputs changed.
When NOTIFIED by a watch, ignore directory changes that leave the same files."
  (cond
   ((or prettytex--master-timer
        (not (equal prettytex--last-master-input (prettytex--master-input)))
        (prettytex--versions-changed-p (plist-get prettytex--build-presentation :recorder))
        (and (or (plist-get prettytex--build-presentation :templates)
                 (plist-get prettytex--build-presentation :recorder)
                 (plist-get prettytex--build-presentation :template-aux))
             (not (equal (cdr prettytex--aux-choice)
                         (plist-get prettytex--build-presentation :template-aux)))))
    (prettytex--master-rebuild notified))
   ;; Typing may already have resumed since the file was saved.
   ((prettytex--versions-changed-p
     (if (and notified (buffer-modified-p))
         (prettytex--master-dependencies)
       prettytex--master-files))
    (unless (and notified (prettytex--advance-section))
      (prettytex--master-rebuild notified)))
   (t
    (let ((old (and notified (prettytex--master-watched-files))))
      (prettytex--master-watch)
      (unless (and notified (equal old (prettytex--master-watched-files)))
        (run-hooks 'prettytex--before-refresh-hook)
        (save-restriction (widen) (jit-lock-refontify)))))))

(defun prettytex--master-notation-key ()
  "Return the build and the ordered notation checkpoints of this buffer.
The version of a sibling file can change without affecting any of these."
  (list prettytex--last-master-input prettytex-current-build
        prettytex--build-presentation prettytex--master-paths))

(defun prettytex--master-same-records-p (old new &optional labels)
  "Compare OLD and NEW reference tables for display in this buffer.
For LABELS in other files, navigation looks up the current position by
key.  Moving such a label within its file does not change the link."
  (or (eq old new)
      (and old new (= (hash-table-count old) (hash-table-count new))
           (catch 'changed
             (maphash
              (lambda (key value)
                (let ((other (gethash key new :absent)))
                  (unless (or (equal value other)
                              (and labels (consp value) (consp other)
                                   (not (equal (car value) buffer-file-name))
                                   (equal (car value) (car other))))
                    (throw 'changed nil))))
              old)
             t))))

(defun prettytex--master-refresh-annotations (old-refs old-labels previous)
  "Update references and previews without removing unchanged text math."
  (let ((changed
         (and prettytex--build-files-function
              (or (not (eq previous prettytex--reference-previous))
                  (not (prettytex--master-same-records-p old-refs prettytex--references))
                  (and prettytex--references
                       (not (prettytex--master-same-records-p
                             old-labels prettytex--master-labels t)))))))
    ;; External previews may depend on TeX the static reader cannot interpret.
    (when (eq prettytex-display 'hybrid)
      (when-let* ((clear (prettytex-adapter-clear prettytex--adapter)))
        (funcall clear t)))
    (when changed (run-hooks 'prettytex--references-changed-hook))
    (when (or changed (eq prettytex-display 'hybrid))
      (jit-lock-refontify))))

(defun prettytex--master-rebuild (&optional reuse)
  "Replace this buffer's snapshot without evaluating file variables.
REUSE unchanged notation after file notifications or delimiter edits.
A pending full refresh takes precedence."
  (when prettytex--master-timer
    (cancel-timer prettytex--master-timer)
    (setq reuse prettytex--master-reuse
          prettytex--master-timer nil prettytex--master-reuse nil))
  (save-excursion
    (save-match-data
      (save-restriction
        (widen)
        (let* ((old-key (and reuse prettytex--master-paths
                             (prettytex--master-notation-key)))
               (old-labels prettytex--master-labels)
               (old-refs (bound-and-true-p prettytex--references))
               (previous (bound-and-true-p prettytex--reference-previous))
               (input (prettytex--master-input))
               (graph (prettytex--master-resolve input)))
          (setq prettytex--last-master-input input
                prettytex-current-build
                (and prettytex-current-master (prettytex--graph-build graph))
                prettytex--build-presentation
                (when (and (prettytex--graph-paths graph) (not (cdr prettytex-master-candidates)))
                  (prettytex--graph-presentation graph))
                prettytex--master-files (prettytex--graph-files graph)
                prettytex--master-labels (and prettytex-current-master
                                              (prettytex--graph-labels graph))
                prettytex--label-contexts (and prettytex-current-master
                                               (prettytex--graph-label-contexts graph))
                prettytex--master-paths (prettytex--graph-paths graph)
                prettytex-build-diagnostics (prettytex--graph-problems graph)
                prettytex--section-events (prettytex--section-snapshots))
          ;; Ordinary edits move later checkpoints without rescanning the file.
          (when prettytex--master-labels
            (maphash (lambda (_ target)
                       (when (equal (car-safe target) buffer-file-name)
                         (setcdr target (copy-marker (cdr target) t))))
                     prettytex--master-labels))
          (dolist (visit prettytex--master-paths)
            ;; The initial bindings always start at point-min, even
            ;; when a new environment is inserted before the first word.
            (cl-loop for entry across (cdr visit) for i from 0
                     do (setcar entry (copy-marker (car entry) (> i 0)))))
          (when (and (not noninteractive) (not prettytex-current-master))
            (cond
             ((cdr prettytex-master-candidates)
              (message "Choose a build with M-x prettytex-select-master: %s"
                       (string-join prettytex-master-candidates ", ")))
             ((and (or (stringp (nth 2 input)) (cadr input)) prettytex-build-diagnostics)
              (message "PrettyTeX: %S" (car prettytex-build-diagnostics)))))
          ;; A cache key contains an index into this exact environment
          ;; table.  Always retain or replace the two together.
          (let ((keep (and old-key (equal old-key (prettytex--master-notation-key)))))
            (unless keep (setq prettytex--environments (make-hash-table :test #'equal)))
            (prettytex--master-watch)
            (if keep
                (prettytex--master-refresh-annotations old-refs old-labels previous)
              (prettytex--reset-notation))))))))

(defun prettytex--master-queue (&optional reuse)
  "Recheck the project after typing stops, merging pending requests."
  (setq prettytex--master-reuse (and reuse (or (not prettytex--master-timer)
                                              prettytex--master-reuse)))
  (unless prettytex--master-timer
    (setq prettytex--master-timer
          (run-with-idle-timer
           0.3 nil
           (lambda (buffer)
             (when (buffer-live-p buffer)
               (with-current-buffer buffer
                 (when (eq prettytex--environment-function #'prettytex--master-environment)
                   (prettytex--master-rebuild)))))
           (current-buffer)))))

(defun prettytex--master-check-choice ()
  (unless (equal prettytex--last-master-input (prettytex--master-input))
    (prettytex--master-rebuild)))

(defconst prettytex--master-directive
  (rx "\\" (or "input" "include" "IfFileExists" "usepackage" "RequirePackage" "documentclass"
               (seq (regexp (regexp-opt prettytex--tex-input-commands))
                    (or eol (not (in "a-zA-Z@"))))
               (seq (regexp (regexp-opt prettytex--section-commands))
                    (or eol (not (in "a-zA-Z@"))))
               "LoadClass" "graphicspath" "DeclareGraphicsExtensions"
               "title" "setmainlanguage" "setdefaultlanguage"
               "newcommand" "providecommand" "renewcommand" "def"
               (seq "let" (or eol (not (in "a-zA-Z@"))))
               "DeclareMathOperator" "NewDocumentCommand" "DeclareRobustCommand"
               "begingroup" "endgroup" "begin" "end" "label" "nllabel" "SetKwFunction"
               "newtheorem" "declaretheorem" "newenvironment" "renewenvironment"
               "NewDocumentEnvironment" "RenewDocumentEnvironment" "DeclareDocumentEnvironment")))

(defun prettytex--untouched-directive-p (start beg end)
  "Whether the delimiter, label or heading at START is outside BEG..END.
Check both sides of a change.  A comment or escape before the command
can change its meaning even when its spelling stays the same."
  (save-excursion
    (save-match-data
      (goto-char start)
      (let ((simple (looking-at (rx "\\" (or "begin" "end" "label" "nllabel")
                                    (* blank) "{" (+ (not (any "{}\\%\n"))) "}"))))
        (or (and simple (<= (match-end 0) beg))
            ;; The heading's position is a marker, even for a TOC title.
            ;; Only skip edits before it, never edits to its arguments.
            (and (<= end start)
                 (or simple (looking-at-p (rx "\\" (regexp (regexp-opt prettytex--section-commands))
                                               (or eol (not (in "a-zA-Z@"))))))
                 (not (eq (char-before) ?\\))
                 (not (search-backward "%" (line-beginning-position) t))))))))

(defun prettytex--master-directive-p (beg end)
  (save-excursion
    (save-match-data
      (let ((limit (progn (goto-char end) (line-end-position)))
            (case-fold-search nil))
        (goto-char beg)
        (beginning-of-line)
        (catch 'changed
          (while (re-search-forward prettytex--master-directive limit t)
            (unless (prettytex--untouched-directive-p (match-beginning 0) beg end)
              (throw 'changed t))))))))

(defun prettytex--master-before (beg end)
  (setq prettytex--master-dirty (prettytex--master-directive-p beg end)))

(defun prettytex--master-after (beg end _old)
  (when (or prettytex--master-dirty (prettytex--master-directive-p beg end))
    (prettytex--master-queue (eq prettytex--master-dirty 'environment))))

(defun prettytex--master-after-save ()
  "Record the saved source version without clearing the current display.
Change hooks already queue a rebuild for edits to definitions and labels.
Keep that request intact and check other files independently."
  (unless prettytex--master-timer
    (let ((entry (assoc buffer-file-name prettytex--master-files)))
      (cond
       ((or (not (equal prettytex--last-master-input (prettytex--master-input)))
            (and entry (not (cdr entry))))
        (prettytex--master-queue))
       (t
        (when entry (setcdr entry (prettytex--version buffer-file-name)))
        ;; The current source is deliberately not watched.  Saving the
        ;; exact bytes recorded by latexmk can restore current numbers
        ;; even when none of the other files changed.
        (if (and entry prettytex--build-files-function prettytex--reference-previous
                 prettytex--aux-file
                 (file-regular-p (concat (file-name-sans-extension prettytex--aux-file)
                                         ".fdb_latexmk"))
                 (not (prettytex--versions-changed-p (prettytex--master-watched-files))))
            (let ((old prettytex--references))
              (prettytex--master-watch)
              (prettytex--master-refresh-annotations old prettytex--master-labels t))
          (prettytex--schedule-check)))))))

(defun prettytex--master-start ()
  (setq prettytex--environment-function #'prettytex--master-environment)
  (prettytex--master-rebuild)
  (add-hook 'before-change-functions #'prettytex--master-before nil t)
  (add-hook 'after-change-functions #'prettytex--master-after nil t)
  (add-hook 'post-command-hook #'prettytex--master-check-choice nil t)
  (add-hook 'hack-local-variables-hook #'prettytex--master-check-choice nil t)
  ;; AUCTeX can resolve 'shared in its own find-file hook, after mode setup.
  (add-hook 'find-file-hook #'prettytex--master-check-choice 90 t)
  (add-hook 'after-set-visited-file-name-hook #'prettytex--master-check-choice nil t)
  (add-hook 'kill-buffer-hook #'prettytex--master-stop nil t))

(defun prettytex--master-stop ()
  (remove-hook 'before-change-functions #'prettytex--master-before t)
  (remove-hook 'after-change-functions #'prettytex--master-after t)
  (remove-hook 'post-command-hook #'prettytex--master-check-choice t)
  (remove-hook 'hack-local-variables-hook #'prettytex--master-check-choice t)
  (remove-hook 'find-file-hook #'prettytex--master-check-choice t)
  (remove-hook 'after-set-visited-file-name-hook #'prettytex--master-check-choice t)
  (remove-hook 'kill-buffer-hook #'prettytex--master-stop t)
  (prettytex--unwatch)
  (when prettytex--master-timer (cancel-timer prettytex--master-timer))
  (setq prettytex--master-timer nil prettytex--master-reuse nil
        prettytex--master-paths nil prettytex--master-files nil prettytex--section-events nil
        prettytex--master-labels nil prettytex--label-contexts nil prettytex--build-presentation nil
        prettytex--environment-function nil prettytex--environments nil
        prettytex-current-master nil prettytex-current-build nil prettytex-master-candidates nil
        prettytex-build-diagnostics nil))

(defun prettytex--read-master ()
  "Include alternatives even when AUCTeX has already chosen a main file."
  (unless (bound-and-true-p prettytex-latex-mode)
    (user-error "Enable prettytex-latex-mode first"))
  (let ((options prettytex-master-candidates)
        (prettytex-master-candidates nil)
        (prettytex-current-master nil))
    (when buffer-file-name
      (prettytex--master-resolve (list buffer-file-name nil nil))
      (setq options (delete-dups (append prettytex-master-candidates options))))
    (if options (completing-read "Main file for display: " options nil nil)
      (read-file-name "Main file for display: " nil nil t))))

;;;###autoload
(defun prettytex-select-master (file)
  "Use FILE as this buffer's main file.
With a prefix, or with nil for FILE, return to automatic selection."
  (interactive (list (unless current-prefix-arg (prettytex--read-master))))
  (unless (bound-and-true-p prettytex-latex-mode)
    (user-error "Enable prettytex-latex-mode first"))
  (setq prettytex--master-choice (when file (or (prettytex--master-name file)
                                                (user-error "Expected a local TeX file"))))
  (prettytex--master-rebuild)
  (if prettytex-current-master
      (message "PrettyTeX main file: %s" prettytex-current-master)
    (when (called-interactively-p 'interactive) (prettytex-describe-build))))

(defvar prettytex-latex-appearance-features)
(defvar prettytex-org-appearance-features)
(defvar prettytex-block-start)
(defvar prettytex--references)
(defvar prettytex--aux-problem)
(defvar prettytex--reference-previous)
(defvar prettytex-show-previous-numbers)

(defun prettytex--describe-presentation ()
  "Describe activation separately from the availability of build numbers."
  (let* ((latex (bound-and-true-p prettytex-latex-mode))
         (features (if latex
                       (and (bound-and-true-p prettytex-latex-appearance-mode)
                            prettytex-latex-appearance-features)
                     (and (bound-and-true-p prettytex-org-appearance-mode)
                          prettytex-org-appearance-features)))
         (aux (bound-and-true-p prettytex--aux-file)))
    (format "Display: %s\nEnvironment headings: %s\nNumbers: %s\n"
            prettytex-display
            (if (and (not (eq prettytex-display 'source))
                     (if latex (memq 'environments features)
                       (and (memq 'blocks features) (eq prettytex-block-start 'label))))
                "on" "off")
            (cond
             ((not (or latex (bound-and-true-p prettytex-org-mode))) "PrettyTeX disabled")
             ((not latex) "Org blocks have no build numbers")
             ((eq prettytex-display 'source) "hidden in Source")
             ((not (memq 'references features)) "references disabled")
             ((not prettytex-current-master) "select a main file with M-x prettytex-select-master")
             (prettytex--aux-problem prettytex--aux-problem)
             ((not aux) "no unique inclusion path")
             ((not (file-exists-p aux)) (concat "missing " aux))
             ((or (not prettytex--references) (zerop (hash-table-count prettytex--references)))
              (concat "no usable data from " aux))
             (prettytex--reference-previous
              (concat (if prettytex-show-previous-numbers "previous (↺): " "previous, hidden: ") aux))
             (t (concat "current: " aux))))))

;;;###autoload
(defun prettytex-describe-build ()
  "Report main file, inclusion paths and unresolved dependencies."
  (interactive)
  (let ((main (or prettytex-current-master
                  (if (bound-and-true-p prettytex-latex-mode)
                      "No unique main file" (or buffer-file-name "current buffer"))))
        (paths prettytex--master-paths)
        (context (prettytex--build-description prettytex-current-build))
        (presentation (prettytex--describe-presentation))
        (cu (and (fboundp 'prettytex-cu-p) (prettytex-cu-p (point-max))))
        (class (plist-get prettytex--build-presentation :class))
        (class-file (plist-get prettytex--build-presentation :class-file))
        (profile (or prettytex-preamble-profile
                     (if prettytex--manual-default "global" "automatic")))
        (problems prettytex-build-diagnostics))
    (with-output-to-temp-buffer "*PrettyTeX build*"
      (princ (format "Main file: %s\nNotation: %s\n" main profile))
      (when context (princ context))
      (when class
        (princ (format "Document class: %s%s\n" class
                       (if (stringp class-file) (concat " in " class-file) ""))))
      (when-let* ((bases (plist-get prettytex--build-presentation :base-classes)))
        (princ (format "Base classes: %s\n" (string-join bases " → "))))
      (when (bound-and-true-p prettytex-latex-mode)
        (princ (format "Environment language: %s (%s)\n"
                       (if (prettytex--russian-labels-p) "ru" "en")
                       (if (memq (bound-and-true-p prettytex-block-language) '(ru en))
                           "manual" "auto"))))
      (when cu (princ "Environment template: CU\n"))
      (princ presentation)
      (dolist (visit paths)
        (princ (format "\n%s\n" (mapconcat (lambda (path) (format "%s" path))
                                         (car visit) " → "))))
      (when problems
        (princ "\nDependency diagnostics\n")
        (dolist (entry problems)
          (princ (format "  %-14s %s\n" (car entry) (cdr entry))))))))

(provide 'prettytex-master)
;;; prettytex-master.el ends here
