;;; prettytex-org-auto.el --- Local notation from document headers -*- lexical-binding: t; -*-

;;; Commentary:
;; Cache declarations, not expanded macros.  The same setup file can be
;; included with different definitions in two documents.  No TeX, Babel,
;; file-local variables or external programs are run by this reader.

;;; Code:
(require 'prettytex-org-preamble)
(require 'prettytex-org-preview)
(require 'prettytex-deps)

(defcustom prettytex-org-auto-preamble t
  "Read simple math declarations and local dependencies when enabling the mode."
  :type 'boolean :group 'prettytex-org)

(defvar org-latex-classes)
(defvar org-latex-default-class)
(defvar prettytex-org--header-cache (make-hash-table :test #'equal))
(defvar-local prettytex-org--dependencies nil)
(defvar-local prettytex-org--preamble-timer nil)
(defvar-local prettytex-org--preamble-job nil)
(defvar-local prettytex-org--export-class nil
  "Class selected by the latest completed scan, including setup files.")
(defvar-local prettytex-org--notation-active nil)
(defvar prettytex-org--notation-updated-hook nil)

;; The work queue starts with Org keywords, then processes the class,
;; ordinary headers and extra headers in export order.
(cl-defstruct (prettytex-org--job (:constructor prettytex-org--make-job))
              queue template class language headers extras bindings
              (graph (make-prettytex--graph)))

(defun prettytex-org--org-events ()
  "Read header directives without visiting files or running Org startup."
  (save-excursion
    (goto-char (point-min))
    (let ((case-fold-search t) events)
      ;; Search for the literal prefix first, even in a book-sized buffer.
      (while (search-forward "#+" nil t)
        (when (and (save-excursion
                     (backward-char 2)
                     (skip-chars-backward " \t")
                     (bolp))
                   (looking-at
                    (rx (group (or "latex_header" "latex_header_extra"
                                   "latex_class" "language" "setupfile" "include"
                                   "begin_src" "begin_example" "begin_export"
                                   "begin_comment" (seq "begin_algorithm" (? "*"))))
                        (or ":" blank eol) (* blank) (group (* nonl)))))
          (let ((key (downcase (match-string-no-properties 1)))
                (value (string-trim (match-string-no-properties 2))))
            (goto-char (line-end-position))
            (cond
             ((string-prefix-p "begin_algorithm" key)
              ;; Some Org slides place declarations directly in the
              ;; algorithm block.  Do not treat the whole block as TeX.
              (let ((end (save-excursion
                           (when (re-search-forward
                                  (concat "^[ \t]*#\\+end_" (regexp-quote (substring key 6)) "[ \t]*$")
                                  nil t)
                             (point)))))
                (when end
                  (while (re-search-forward
                          (rx bol (* blank) (group "\\SetKwFunction" (* blank)
                                                   "{" (+ alpha) "}" (* blank)
                                                   "{" (+ (or alnum "-")) "}")
                              (* blank) (? "%" (* nonl)) eol) end t)
                    (push (list 'extra (match-string-no-properties 1)) events))
                  (goto-char end))))
             ((string-prefix-p "begin_" key)
              (unless (re-search-forward (concat "^[ \t]*#\\+end_" (substring key 6) "[ \t]*$") nil t)
                (goto-char (point-max))))
             ((member key '("include" "setupfile"))
              (when (string-match (rx string-start (or (seq "\"" (group (+ (not (any "\"")))) "\"")
                                                       (group (+ (not blank))))
                                      (* blank) string-end) value)
                (push (list 'file (or (match-string 1 value) (match-string 2 value)) "org") events)))
             ((equal key "latex_class") (push (list 'class value) events))
             ((equal key "language")
              (push (list 'language (if (string-match-p (rx bos "ru" word-end) value) 'ru 'en)) events))
             (t (push (list (if (equal key "latex_header") 'header 'extra) value) events))))))
      (nreverse events))))

(defun prettytex-org--enqueue (job events dir &optional path)
  (setf (prettytex-org--job-queue job)
        (nconc (mapcar (lambda (ev) (cons dir (cons path ev))) events)
               (prettytex-org--job-queue job))))

(defun prettytex-org--header-events (lines)
  "Keep consecutive headers from one source together for multiline declarations."
  (let (events)
    (while lines
      (let ((dir (caar lines)) (path (cadar lines)) chunk)
        (while (and lines (equal (caar lines) dir) (equal (cadar lines) path))
          (push (nth 2 (pop lines)) chunk))
        (push (list dir path 'tex (mapconcat #'identity (nreverse chunk) "\n")) events)))
    (nreverse events)))

(defun prettytex-org--step (job)
  (let ((graph (prettytex-org--job-graph job)))
    (pcase (pop (prettytex-org--job-queue job))
      (`(,dir ,path file ,name "org")
       (if-let* ((file (prettytex--local-path dir name "org")))
           (when-let* ((node (prettytex--load-node graph file path #'prettytex-org--org-events)))
             (prettytex-org--enqueue job (cdr node) (file-name-directory file) (cons file path)))
         (prettytex--problem graph 'dynamic name)))
      (`(,dir ,path header ,text)
       (push (list dir path text) (prettytex-org--job-headers job)))
      (`(,dir ,path extra ,text)
       (push (list dir path text) (prettytex-org--job-extras job)))
      (`(,_ ,_ class ,name) (setf (prettytex-org--job-class job) name))
      (`(,_ ,_ language ,lang) (setf (prettytex-org--job-language job) lang))
      (`(,_ ,path tex ,text)
       (let* ((key (secure-hash 'sha256 text))
              (template (prettytex-org--job-template job))
              ;; SETUPFILE is relative to the Org source.  Its TeX inputs
              ;; are relative to the directory of the resulting build.
              (dir (if template (file-name-directory template) default-directory)))
         (when (>= (hash-table-count prettytex-org--header-cache) 256)
           (clrhash prettytex-org--header-cache))
         (let ((events (cdr (or (gethash key prettytex-org--header-cache)
                                (puthash key (cons t (prettytex-tex-events text t))
                                         prettytex-org--header-cache)))))
           (setf (prettytex-org--job-bindings job)
                 (prettytex--walk-tex graph (cons (car path) events) dir
                                      (prettytex-org--job-bindings job))))))
      ('headers
       (let* ((class (or (prettytex-org--job-class job) (bound-and-true-p org-latex-default-class)))
              (header (and class (cadr (assoc class (bound-and-true-p org-latex-classes)))))
              (template (prettytex-org--job-template job))
              (dir (if template (file-name-directory template) default-directory)))
         (setf (prettytex-org--job-queue job)
               (append (when class
                         (list (list dir nil 'tex
                                     (or header (concat "\\documentclass{" class "}")))))
                       (prettytex-org--header-events (nreverse (prettytex-org--job-headers job)))
                       (prettytex-org--header-events (nreverse (prettytex-org--job-extras job))))))))))


(defun prettytex-org--commit-job (job)
  "Publish complete rules and dependency metadata in one step."
  (let* ((graph (prettytex-org--job-graph job))
         (files (append (plist-get (prettytex--graph-presentation graph) :recorder)
                        (prettytex--graph-files graph)))
         (changed (not (equal prettytex-org--dependencies files)))
         (old prettytex--auto-rules)
         (environment (prettytex--materialize (prettytex-org--job-bindings job)
                                             (prettytex-org--job-template job)))
         (rules (car environment)))
    (when (prettytex-org--job-language job)
      (setf (plist-get (prettytex--graph-presentation graph) :language)
            (prettytex-org--job-language job)))
    (setq prettytex--build-presentation (prettytex--graph-presentation graph)
          prettytex--auto-profile (nth 2 environment) prettytex--auto-rules rules
          prettytex--sources (cadr environment)
          prettytex-build-diagnostics (prettytex--graph-problems graph)
          prettytex-org--export-class (prettytex-org--job-class job)
          prettytex-org--dependencies files prettytex-org--preamble-job nil)
    (when changed
      (let ((print-length nil) (print-level nil))
        (setq prettytex-org--preview-dependency-key
              (when files (secure-hash 'sha256 (prin1-to-string files)))))
      (prettytex--watch files #'prettytex-org--queue-preamble))
    (run-hook-with-args 'prettytex-org--notation-updated-hook old rules changed)
    (prettytex--preview-schedule)))

(defun prettytex-org--start-job ()
  (save-restriction
    (widen)
    (let* ((prettytex--auto-rules nil)
           (template (when (and prettytex-org-preview-template-function
                                (not (file-remote-p default-directory)))
                       (ignore-errors (funcall prettytex-org-preview-template-function))))
           (path (and template (not (file-remote-p template)) (expand-file-name template)))
           (job (prettytex-org--make-job :template path :queue '(headers))))
      (when path (prettytex-org--enqueue job (list (list 'file path "org")) default-directory))
      (prettytex-org--enqueue job (prettytex-org--org-events) default-directory
                                 (when buffer-file-name (list buffer-file-name)))
      job)))

(defun prettytex-org--advance (buffer &optional sync)
  "Run one slice of BUFFER's preamble scan or finish it when SYNC."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (setq prettytex-org--preamble-timer nil)
      (when prettytex-org--notation-active
        (save-excursion
          (save-match-data
            (condition-case err
                (let* ((job (or prettytex-org--preamble-job
                                (setq prettytex-org--preamble-job (prettytex-org--start-job))))
                       (deadline (+ (float-time) 0.008)))
                  (let ((prettytex--auto-rules nil)
                        (prettytex-preamble-profile nil))
                    (while (and (prettytex-org--job-queue job)
                                (or sync (and (not (input-pending-p)) (< (float-time) deadline))))
                      (prettytex-org--step job)))
                  (if (prettytex-org--job-queue job)
                      (setq prettytex-org--preamble-timer
                            (run-at-time 0.03 nil #'prettytex-org--advance buffer))
                    (if (and (not sync)
                             (prettytex--versions-changed-p
                              (prettytex--graph-files (prettytex-org--job-graph job))))
                        (prettytex-org--queue-preamble)
                      (prettytex-org--commit-job job))))
              (error
               (setq prettytex-org--preamble-job nil)
               (prettytex--preview-schedule)
               (if sync (signal (car err) (cdr err))
                 (message "Org math preamble: %s" (error-message-string err)))))))))))

(defun prettytex-org--cancel-scan ()
  (when prettytex-org--preamble-timer (cancel-timer prettytex-org--preamble-timer))
  (setq prettytex-org--preamble-timer nil prettytex-org--preamble-job nil))

(defun prettytex-org--queue-preamble ()
  "Coalesce header edits before rescanning the current buffer."
  (when prettytex-org--notation-active
    (prettytex-org--cancel-scan)
    ;; A notification can arrive in an already idle session.  In that
    ;; case another idle timer might wait for the next keypress.
    (setq prettytex-org--preamble-timer
          (funcall (if (current-idle-time) #'run-at-time #'run-with-idle-timer)
                   0.1 nil #'prettytex-org--advance (current-buffer)))))

(defun prettytex-org--refresh-preamble ()
  "Recompute automatic notation now, keeping manually selected rules."
  (unless prettytex-org--notation-active (user-error "Automatic notation is disabled"))
  (prettytex-org--cancel-scan)
  (prettytex-org--advance (current-buffer) t))

(defun prettytex-org--auto-stop ()
  (prettytex-org--cancel-scan)
  (prettytex--unwatch)
  (setq prettytex-org--notation-active nil prettytex-org--export-class nil
        prettytex--build-presentation nil
        prettytex--sources nil prettytex-build-diagnostics nil
        prettytex-org--dependencies nil prettytex-org--preview-dependency-key nil
        prettytex--auto-rules nil prettytex--auto-profile nil)
  (remove-hook 'after-set-visited-file-name-hook #'prettytex-org--queue-preamble t)
  (remove-hook 'kill-buffer-hook #'prettytex-org--auto-stop t)
  (remove-hook 'prettytex-org--header-change-hook #'prettytex-org--queue-preamble t))

(defun prettytex-org--auto-start ()
  (when prettytex-org-auto-preamble
    (setq prettytex-org--notation-active t)
    (add-hook 'prettytex-org--header-change-hook #'prettytex-org--queue-preamble nil t)
    (add-hook 'kill-buffer-hook #'prettytex-org--auto-stop nil t)
    (add-hook 'after-set-visited-file-name-hook #'prettytex-org--queue-preamble nil t)
    (if noninteractive (prettytex-org--refresh-preamble)
      (prettytex-org--queue-preamble))))

(provide 'prettytex-org-auto)
;;; prettytex-org-auto.el ends here
