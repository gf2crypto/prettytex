;;; prettytex-deps.el --- Local dependency graph for Org and TeX -*- lexical-binding: t; -*-

;;; Commentary:
;; Cache syntax per source version.  Replay it on every inclusion, using
;; the build directory for TeX paths and the including file for Org paths.
;; A binding is (NAME RULE FILE POSITION [PROVIDE]).  Bindings are immutable:
;; a checkpoint in one chapter can share its tail with the next chapter.

;;; Code:
(require 'prettytex-tex)
(require 'prettytex-search)
(require 'prettytex-parser)
(require 'filenotify)

(defvar prettytex--file-cache (make-hash-table :test #'equal))
(defvar-local prettytex-build-diagnostics nil
  "Problems encountered while reading the current build, without running TeX.")

(cl-defstruct prettytex--graph
  files problems (visits 0) (bytes 0) (steps 0) target paths presentation
  build scopes (lookups (make-hash-table :test #'equal)) (probes 0)
  (labels (make-hash-table :test #'equal))
  (label-contexts (make-hash-table :test #'equal)))

(defun prettytex--version (file)
  "Prefer unsaved edits over the disk version of a local FILE."
  (when (and file (not (file-remote-p file)))
    (let ((buffer (get-file-buffer file)))
      (cond
       ;; The AUX search tracks directory entries as well as file contents.
       ((directory-name-p file)
        (when-let* ((attrs (file-attributes file 'integer)))
          (list 'directory (file-attribute-modification-time attrs)
                (file-attribute-inode-number attrs))))
       ((and buffer (buffer-modified-p buffer))
        (with-current-buffer buffer
          (save-restriction
            (widen)
            (list buffer (buffer-size) (buffer-chars-modified-tick)))))
       ((and (file-regular-p file) (file-readable-p file))
        (let ((attrs (file-attributes file 'integer)))
          (list (file-attribute-modification-time attrs) (file-attribute-size attrs)
                (file-attribute-inode-number attrs) (file-attribute-status-change-time attrs))))))))

(defun prettytex--insert-version (file version)
  "Insert local FILE as data, using a modified buffer indicated by VERSION."
  (if (bufferp (car version))
      (insert (with-current-buffer (car version)
                (save-restriction
                  (widen)
                  (buffer-substring-no-properties (point-min) (point-max)))))
    ;; AUCTeX's latexenc coding detector can *visit* a master
    ;; while reading a chapter.  Bypass file-format converters,
    ;; coding callbacks and insert hooks for static input.
    (let ((coding-system-for-read 'utf-8)
          (file-name-handler-alist nil)
          (format-alist nil)
          (after-insert-file-functions nil))
      (insert-file-contents file))))

(defun prettytex--read-events (file version &optional org-reader)
  "Read data only.  ORG-READER, when supplied, extracts Org directives."
  (let* ((key (cons file org-reader))
         (cached (gethash key prettytex--file-cache)))
    (if (equal version (car cached)) (cdr cached)
      (let ((events
             (with-temp-buffer
               (prettytex--insert-version file version)
               (if org-reader (funcall org-reader)
                 (prettytex-tex-events (buffer-string) t)))))
        (when (>= (hash-table-count prettytex--file-cache) 256)
          (clrhash prettytex--file-cache))
        (puthash key (cons version events) prettytex--file-cache)
        events))))

(defun prettytex--problem (graph kind file)
  (cl-pushnew (cons kind file) (prettytex--graph-problems graph) :test #'equal)
  nil)

(defun prettytex--local-path (dir name ext)
  "Resolve a literal dependency NAME relative to DIR, without a TeX lookup."
  (when (and dir (not (file-remote-p dir)) (stringp name)
             (not (string-empty-p name))
             (not (string-match-p (rx (any ":\\{}#$%|\n\0")) name)))
    (let ((path (if (or (equal ext "org") (string-suffix-p (concat "." ext) name)
                        (and (equal ext "tex") (file-name-extension name)))
                    name (concat name "." ext))))
      (when (or (not (equal ext "org"))
                (member (file-name-extension path) '("org" "setup" "inc")))
        (ignore-errors (expand-file-name path dir))))))

(defun prettytex--load-node (graph file ancestors &optional org-reader text)
  "Return (FILE . EVENTS) for one edge, bounding work even on acyclic graphs."
  (cond
   ((or (not file) (file-remote-p file)) (prettytex--problem graph 'nonlocal file))
   ((member file ancestors) (prettytex--problem graph 'cycle file))
   ((or (>= (length ancestors) 32) (> (cl-incf (prettytex--graph-visits graph)) 256))
    (prettytex--problem graph 'limit file))
   (t
    (condition-case nil
        (let ((version (if text (list :generated (string-bytes text))
                         (prettytex--version file))))
          (unless text
            (setf (alist-get file (prettytex--graph-files graph) nil nil #'equal) version))
          (cond
           ((not version)
            ;; Bare classes and packages may belong to the system TeX tree.
            (prettytex--problem graph (if (member (file-name-extension file) '("sty" "cls"))
                                         'not-local 'missing) file))
           ((or (> (cadr version) (* 4 1024 1024))
                (> (cl-incf (prettytex--graph-bytes graph) (cadr version)) (* 16 1024 1024)))
            (prettytex--problem graph 'limit file))
           (t (cons file (if text (prettytex-tex-events text t)
                           (prettytex--read-events file version org-reader))))))
      (file-error (prettytex--problem graph 'unreadable file))))))

(defun prettytex--graph-watch (graph path)
  "Track a selector or search directory without dating reference numbers."
  (let ((entry (cons path (prettytex--version path))))
    (cl-pushnew entry (plist-get (prettytex--graph-presentation graph) :recorder)
                :test #'equal)))

(defun prettytex--prepare-search (graph build)
  (setf (prettytex--graph-build graph) build)
  (when (prettytex-build-problem build)
    (prettytex--problem graph 'build (prettytex-build-problem build)))
  (dolist (path (prettytex-build-watch build))
    (prettytex--graph-watch graph path))
  (dolist (path (prettytex-build-inputs build))
    (push (cons path (prettytex--version path)) (prettytex--graph-files graph)))
  (when (prettytex--search-prepare build (lambda (path) (prettytex--graph-watch graph path)))
    (prettytex--problem graph 'limit "TEXINPUTS")))

(defun prettytex--search-input (graph dir name ext)
  "Find a literal input, retaining earlier misses for dependency invalidation."
  (when-let* ((direct (prettytex--local-path dir name ext)))
    (if (or (prettytex--search-explicit-p name) (member ".." (split-string name "/")))
        direct
      (let* ((build (prettytex--graph-build graph))
             (key (file-relative-name direct dir))
             (cache (prettytex--graph-lookups graph)))
        (or (gethash key cache)
            (puthash
             key (or (cdr (assoc key (prettytex-build-overrides build)))
                     (cl-loop for base in (prettytex-build-directories build)
                              for file = (expand-file-name key base)
                              do (when (> (cl-incf (prettytex--graph-probes graph)) 4096)
                                   (prettytex--problem graph 'limit "TEXINPUTS")
                                   (throw 'limit nil))
                              if (prettytex--version file) return file
                              else do (push (list file) (prettytex--graph-files graph)))
                     (prettytex--search-recorded build key)
                     (prettytex--search-kpsewhich build key)
                     (when-let* ((first (car (prettytex-build-directories build))))
                       (expand-file-name key first)))
             cache))))))

(defvar prettytex--template-records nil
  "Verified local input names for an explicitly selected LaTeX job.")

(defun prettytex--template-parts (name)
  "Split a relative TeX input into (PREFIX MACRO SUFFIX) or return nil."
  (when (and (not (file-name-absolute-p name))
             (not (member ".." (split-string name "/")))
             (string-match (rx bos (group (* (+ (or alnum (any "_.-"))) "/"))
                               "\\" (group (+ (in "a-zA-Z")))
                               (group "/" (+ (or alnum (any "_./-"))) ".tex") eos)
                           name))
    (list (match-string 1 name) (match-string 2 name) (match-string 3 name))))

(defun prettytex--template-matches (parts paths)
  "Find recorded PATHS matching the literal components of PARTS."
  (let ((pattern (rx bos (literal (car parts)) (+ (or alnum (any "_-")))
                     (literal (nth 2 parts)) eos)))
    (seq-filter (lambda (path) (string-match-p pattern path)) paths)))

(defun prettytex--working-template (graph dir default)
  "Read a local build/active-template as data.  Never evaluate a build script."
  (let* ((file (expand-file-name "build/active-template" dir))
         (version (prettytex--version file)))
    ;; A selection changes which inputs to read, not the age of their numbers.
    (cl-pushnew (cons file version)
                (plist-get (prettytex--graph-presentation graph) :recorder) :test #'equal)
    (if (not (file-exists-p file)) default
      (if-let* ((version) ((not (bufferp (car version)))) ((<= (cadr version) 128))
                ((not (file-symlink-p file))) ((file-in-directory-p file dir))
                (name (ignore-errors
                        (with-temp-buffer
                          (let ((file-name-handler-alist nil))
                            (insert-file-contents-literally file nil 0 128))
                          (when (looking-at (rx bos (group (in "a-zA-Z0-9")
                                                           (* (in "a-zA-Z0-9_-")))
                                                (? (or "\r\n" "\n")) eos))
                            (match-string 1))))))
          (progn
            (setf (plist-get (prettytex--graph-presentation graph) :template-dir)
                  (concat "build/" name))
            name)
        (prettytex--problem graph 'invalid-template file)))))

(defun prettytex--template-path (graph dir name bindings)
  "Resolve one directory component of NAME from a literal TeX definition.
Only a default declared with providecommand can vary between recorded jobs."
  (let ((case-fold-search nil))
    (when-let* ((dir)
                (parts (prettytex--template-parts name))
                (entry (assoc (cadr parts) bindings))
                (value (pcase (cadr entry) (`(macro 0 ,text nil) text)))
                ((string-match-p (rx bos (+ (or alnum (any "_-"))) eos) value)))
      (let* ((matches (and (nth 4 entry) prettytex--template-records
                           (prettytex--template-matches parts prettytex--template-records)))
             (choice (if (and (not matches) (nth 4 entry)
                              (equal (car parts) "templates/")
                              (equal (nth 2 parts) "/preamble.tex"))
                         (prettytex--working-template graph dir value)
                       value))
             (relative (or (car matches) (concat (car parts) choice (nth 2 parts))))
             (path (and choice (prettytex--local-path dir relative "tex"))))
        (when (and (not (cdr matches)) path (file-in-directory-p path dir))
          (cl-pushnew relative (plist-get (prettytex--graph-presentation graph) :templates)
                      :test #'equal)
          path)))))

(defun prettytex--walk-input (graph input path dir bindings)
  "Apply a file or a trusted adapter's static INPUT to BINDINGS."
  (if-let* ((data (if (consp input)
                      (prettytex--load-node graph (car input) path nil (cdr input))
                    (prettytex--load-node graph input path))))
      (prettytex--walk-tex graph data dir bindings path)
    bindings))

(defvar prettytex--scope-observer nil
  "Optional callback for an explicit traversal of one selected build.
Pass the file, position, shared scope object and whether it is opening.")

(defun prettytex--walk-tex (graph node dir bindings &optional ancestors)
  "Apply NODE to BINDINGS in order.  DIR stays fixed throughout the build.
Capture every visit to GRAPH's target, including the path of inclusion.
Each visit records only positions at which effective definitions change."
  (unless (prettytex--graph-build graph)
    (prettytex--prepare-search graph (prettytex--build-resolve nil dir)))
  (let* ((file (car node))
         (path (cons file ancestors))
         (capture (and file (equal file (prettytex--graph-target graph))))
         (points (when capture (list (cons 1 bindings)))))
    (catch 'limit
      (dolist (event (cdr node))
        (when (> (cl-incf (prettytex--graph-steps graph)) 50000)
          (prettytex--problem graph 'limit file)
          (throw 'limit nil))
        (let ((old bindings) (pos (car event)))
          (pcase (cdr event)
            (`(presentation ,key ,value)
             (unless (or (prettytex--graph-scopes graph) (and (eq key :class)
                                     (plist-get (prettytex--graph-presentation graph) :class)))
               (when (eq key :class)
                 (setf (plist-get (prettytex--graph-presentation graph) :class-file) file))
               (setf (plist-get (prettytex--graph-presentation graph) key) value)))
            (`(alias ,name ,source)
             ;; Capture the binding now.  Looking it up on use would
             ;; recurse after a redefinition of the original operator.
             (let* ((glyph (prettytex--base-symbol source))
                    (saved (cadr (assoc source bindings)))
                    (rule (or saved (and (member glyph prettytex--large-operators)
                                         (list 'saved-operator glyph)))))
               (when (or rule (assoc name bindings)
                         (member (prettytex--base-symbol name) prettytex--large-operators))
                 (push (list name (or rule '(unsupported)) file pos) bindings))))
            (`(rule ,name ,rule ,provide)
             (unless (and provide (or (assoc name bindings) (prettytex--known-p name)))
               (push (list name rule file pos provide) bindings)))
            (`(environment ,name ,props)
             (push (list (cons 'environment name) props file pos) bindings))
            (`(graphics ,name ,value)
             (push (list (cons 'graphics name) value file pos) bindings))
            (`(label ,key)
             (when (and (prettytex--graph-target graph) (stringp file))
               (let ((labels (prettytex--graph-labels graph))
                     (env (caar (prettytex--graph-scopes graph))))
                 ;; Share immutable bindings.  A sibling chapter can use
                 ;; different notation from the one containing the link.
                 (when (and (stringp key) env (not (equal env "document")))
                   (puthash key (cons env bindings) (prettytex--graph-label-contexts graph)))
                 (puthash key (if (gethash key labels) 'ambiguous (cons file pos)) labels))))
            (`(input-command ,command)
             ;; Recognized commands are inert outside a matching project.
             (when-let* ((build (prettytex--graph-build graph))
                         (input (cdr (assoc command (prettytex-build-overrides build)))))
               (setq bindings (prettytex--walk-input graph input path dir bindings))))
            (`(dynamic-parent ,name)
             (if (and (stringp file) (string-suffix-p ".cls" file)
                      (not (prettytex--graph-scopes graph)))
                 (prettytex--problem graph 'dynamic-parent (cons file pos))
               (prettytex--problem graph 'dynamic name)))
            (`(optional-input ,name)
             (when-let* ((child (prettytex--search-input graph dir name "tex")))
               (if (or (consp child) (prettytex--version child) (file-exists-p child))
                   (setq bindings (prettytex--walk-input graph child path dir bindings))
                 ;; Its creation must still invalidate the current snapshot.
                 (push (list child) (prettytex--graph-files graph)))))
            (`(file ,name ,ext)
             ;; The top-level class can delegate to a selected preamble.
             ;; Preserve :class and its source for build diagnostics.
             (when (and (equal ext "cls") (not (prettytex--graph-scopes graph))
                        (string-match-p (rx bos (+ (or alnum (any "._/-"))) eos) name))
               (let* ((display (prettytex--graph-presentation graph))
                      (bases (plist-get display :base-classes)))
                 (unless (or (equal name (plist-get display :class)) (member name bases))
                   (setf (plist-get (prettytex--graph-presentation graph) :base-classes)
                         (append bases (list name))))))
             (if-let* ((child (or (prettytex--search-input graph dir name ext)
                                  (and (equal ext "tex")
                                       (prettytex--template-path graph dir name bindings)))))
                 (setq bindings (prettytex--walk-input graph child path dir bindings))
               (prettytex--problem graph 'dynamic name)))
            (`(dynamic ,name) (prettytex--problem graph 'dynamic name))
            ;; An environment may span several \input files.
            (`(enter ,env)
             (push (cons env bindings) (prettytex--graph-scopes graph))
             (when prettytex--scope-observer
               (funcall prettytex--scope-observer file pos (car (prettytex--graph-scopes graph)) t)))
            (`(leave ,env)
             (if (equal (caar (prettytex--graph-scopes graph)) env)
                 (let ((scope (pop (prettytex--graph-scopes graph))))
                   (when prettytex--scope-observer
                     (funcall prettytex--scope-observer file pos scope nil))
                   (setq bindings (cdr scope)))
               (prettytex--problem graph 'unbalanced file))))
          (when (and capture (not (eq bindings old)))
            (push (cons pos bindings) points)))))
    (when capture
      (push (cons (reverse path) (vconcat (nreverse points))) (prettytex--graph-paths graph)))
    bindings))

(defun prettytex--materialize (bindings template)
  "Apply the personal profile to one immutable environment of BINDINGS.
Return (RULES SOURCES PROFILE).  A profile may replace a TeX convention."
  (let ((rules (make-hash-table :test #'equal))
        (sources (make-hash-table :test #'equal))
        (prettytex--auto-rules nil)
        (prettytex-preamble-profile nil))
    (dolist (entry bindings)
      (when (and (stringp (car entry)) (not (gethash (car entry) rules)))
        (puthash (car entry) (cadr entry) rules)
        (puthash (car entry) (cddr entry) sources)))
    (let ((profile (when prettytex-auto-profile-function
                     (funcall prettytex-auto-profile-function template rules))))
      (maphash (lambda (key _)
                 (unless (gethash key rules) (remhash key sources))) sources)
      (when profile
        (maphash (lambda (key rule)
                   (when (and (eq (car key) profile) (not (gethash (cdr key) rules)))
                     (puthash (cdr key) rule rules)))
                 prettytex--rules))
      (list rules sources profile))))

;; Directory watches notice atomic saves.  Buffer hooks also notice changes
;; that have not reached disk yet, including a subsequently opened dependency.
(defvar-local prettytex--watched-files nil)
(defvar-local prettytex--watch-callback nil)
(defvar-local prettytex--watch-handles nil)
(defvar-local prettytex--watch-timer nil)
(defvar-local prettytex--watch-edit-only nil
  "Non-nil if the pending check only concerns unsaved edits in another buffer.")
(defvar prettytex--consumers (make-hash-table :test #'equal))

(defun prettytex--versions-changed-p (files)
  (cl-some (lambda (entry)
             (not (equal (cdr entry) (prettytex--version (car entry)))))
           files))

(defun prettytex--check-files (buffer)
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when prettytex--watch-timer (cancel-timer prettytex--watch-timer))
      (setq prettytex--watch-timer nil prettytex--watch-edit-only nil)
      (when (and prettytex--watch-callback
                 (prettytex--versions-changed-p prettytex--watched-files))
        (funcall prettytex--watch-callback)))))

(defun prettytex--schedule-check (&optional window)
  ;; A save, a new build, or showing the buffer takes precedence over
  ;; a pending idle check, even for an output with no visible window.
  (with-current-buffer (if window (window-buffer window) (current-buffer))
    (when prettytex--watch-edit-only
      (cancel-timer prettytex--watch-timer)
      (setq prettytex--watch-timer nil prettytex--watch-edit-only nil))
    (when (and prettytex--watch-callback (not prettytex--watch-timer))
      (setq prettytex--watch-timer
            (run-at-time 0.15 nil #'prettytex--check-files (current-buffer))))))

(defun prettytex--check-visible-dependencies (buffer)
  "Update a displayed BUFFER after typing stops in a dependency.
For hidden buffers the window change hook checks the latest versions
when the buffer is shown again."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when prettytex--watch-edit-only
        (if (get-buffer-window buffer 'visible)
            (prettytex--check-files buffer)
          (setq prettytex--watch-timer nil prettytex--watch-edit-only nil))))))

(defun prettytex--notify-consumers (&optional beg &rest _)
  "Coalesce edits to a shared file.  Only after-change supplies BEG."
  (dolist (buffer (gethash buffer-file-name prettytex--consumers))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (if (not beg)
            (prettytex--schedule-check)
          (when (and prettytex--watch-callback (not prettytex--watch-timer))
            (setq prettytex--watch-edit-only t
                  prettytex--watch-timer
                  (run-with-idle-timer 0.3 nil #'prettytex--check-visible-dependencies buffer))))))))

(defun prettytex--track-open-file ()
  (when (gethash buffer-file-name prettytex--consumers)
    (dolist (hook '(after-change-functions after-save-hook kill-buffer-hook))
      (add-hook hook #'prettytex--notify-consumers nil t))))

(defun prettytex--unwatch ()
  (remove-hook 'window-buffer-change-functions #'prettytex--schedule-check t)
  (remove-hook 'kill-buffer-hook #'prettytex--unwatch t)
  (when prettytex--watch-timer (cancel-timer prettytex--watch-timer))
  (mapc (lambda (w) (ignore-errors (file-notify-rm-watch w))) prettytex--watch-handles)
  (dolist (entry prettytex--watched-files)
    (let* ((file (car entry))
           (rest (delq (current-buffer) (gethash file prettytex--consumers))))
      (if rest (puthash file rest prettytex--consumers)
        (remhash file prettytex--consumers)
        (when-let* ((open (get-file-buffer file)))
          (with-current-buffer open
            (dolist (hook '(after-change-functions after-save-hook kill-buffer-hook))
              (remove-hook hook #'prettytex--notify-consumers t)))))))
  (when (zerop (hash-table-count prettytex--consumers))
    (remove-hook 'find-file-hook #'prettytex--track-open-file))
  (setq prettytex--watch-timer nil prettytex--watch-edit-only nil prettytex--watch-handles nil
        prettytex--watched-files nil prettytex--watch-callback nil))

(defun prettytex--watch (files callback)
  "Notify CALLBACK only if a dependency of this buffer has changed."
  (prettytex--unwatch)
  ;; A new project's selector and output directories may not exist yet.
  ;; Watch the closest existing ancestor until the leaf can be watched.
  (unless noninteractive
    (dolist (dir (delete-dups (mapcar (lambda (item) (file-name-directory (car item))) files)))
      (unless (or (file-remote-p dir) (file-directory-p dir))
        (while (and dir (not (file-directory-p dir)))
          (setq dir (file-name-directory (directory-file-name dir))))
        (when dir (cl-pushnew (cons dir (prettytex--version dir)) files :test #'equal)))))
  (setq prettytex--watched-files files prettytex--watch-callback callback)
  (add-hook 'window-buffer-change-functions #'prettytex--schedule-check nil t)
  (add-hook 'kill-buffer-hook #'prettytex--unwatch nil t)
  (when files (add-hook 'find-file-hook #'prettytex--track-open-file))
  (dolist (entry files)
    (cl-pushnew (current-buffer) (gethash (car entry) prettytex--consumers))
    (when-let* ((open (get-file-buffer (car entry))))
      (with-current-buffer open (prettytex--track-open-file))))
  (unless noninteractive
    (let ((buffer (current-buffer)))
      (dolist (dir (delete-dups (mapcar (lambda (pair) (file-name-directory (car pair))) files)))
        (when-let* (((file-directory-p dir))
                    (watch
                     (ignore-errors
                       (file-notify-add-watch
                        dir '(change attribute-change)
                        (lambda (event)
                          (when (and (buffer-live-p buffer) (not (eq (cadr event) 'stopped)))
                            (with-current-buffer buffer
                              (when (or (assoc dir prettytex--watched-files)
                                        (cl-some (lambda (path) (assoc path prettytex--watched-files))
                                                 (cddr event)))
                                (prettytex--schedule-check)))))))))
          (push watch prettytex--watch-handles))))))

(provide 'prettytex-deps)
;;; prettytex-deps.el ends here
