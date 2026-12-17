;;; org-pretty-math-auto.el --- Local notation from document headers -*- lexical-binding: t; -*-

;;; Commentary:
;; Cache declarations, not expanded macros.  The same setup file can be
;; included with different definitions in two documents.  No TeX, Babel,
;; file-local variables or external programs are run by this reader.

;;; Code:
(require 'org-pretty-math-preamble)
(require 'org-pretty-math-hybrid)
(require 'prettytex-deps)

(defcustom org-pretty-math-auto-preamble t
  "Read simple math declarations and local dependencies when enabling the mode."
  :type 'boolean :group 'org-pretty-math)

(defvar org-latex-classes)
(defvar org-latex-default-class)
(defvaralias 'org-pretty-math--file-cache 'prettytex--file-cache)
(defvar org-pretty-math--header-cache (make-hash-table :test #'equal))
(defvar-local org-pretty-math--dependencies nil)
(defvar-local org-pretty-math--preamble-timer nil)
(defvar-local org-pretty-math--preamble-job nil)
(defvar-local org-pretty-math--export-class nil
  "Class selected by the latest completed scan, including setup files.")
(defvar-local org-pretty-math--notation-active nil)
(defvar org-pretty-math--notation-updated-hook nil)

;; The work queue starts with Org keywords, then processes the class,
;; ordinary headers and extra headers in export order.
(cl-defstruct (org-pretty-math--job (:constructor org-pretty-math--make-job))
              queue template class headers extras bindings
              (graph (make-prettytex--graph)))

(defun org-pretty-math--org-events ()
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
                                   "latex_class" "setupfile" "include"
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
             (t (push (list (if (equal key "latex_header") 'header 'extra) value) events))))))
      (nreverse events))))

(defun org-pretty-math--enqueue (job events dir &optional path)
  (setf (org-pretty-math--job-queue job)
        (nconc (mapcar (lambda (ev) (cons dir (cons path ev))) events)
               (org-pretty-math--job-queue job))))

(defun org-pretty-math--header-events (lines)
  "Keep consecutive headers from one source together for multiline declarations."
  (let (events)
    (while lines
      (let ((dir (caar lines)) (path (cadar lines)) chunk)
        (while (and lines (equal (caar lines) dir) (equal (cadar lines) path))
          (push (nth 2 (pop lines)) chunk))
        (push (list dir path 'tex (mapconcat #'identity (nreverse chunk) "\n")) events)))
    (nreverse events)))

(defun org-pretty-math--step (job)
  (let ((graph (org-pretty-math--job-graph job)))
    (pcase (pop (org-pretty-math--job-queue job))
      (`(,dir ,path file ,name "org")
       (if-let* ((file (prettytex--local-path dir name "org")))
           (when-let* ((node (prettytex--load-node graph file path #'org-pretty-math--org-events)))
             (org-pretty-math--enqueue job (cdr node) (file-name-directory file) (cons file path)))
         (prettytex--problem graph 'dynamic name)))
      (`(,dir ,path header ,text)
       (push (list dir path text) (org-pretty-math--job-headers job)))
      (`(,dir ,path extra ,text)
       (push (list dir path text) (org-pretty-math--job-extras job)))
      (`(,_ ,_ class ,name) (setf (org-pretty-math--job-class job) name))
      (`(,_ ,path tex ,text)
       (let* ((key (secure-hash 'sha256 text))
              (template (org-pretty-math--job-template job))
              ;; SETUPFILE is relative to the Org source.  Its TeX inputs
              ;; are relative to the directory of the resulting build.
              (dir (if template (file-name-directory template) default-directory)))
         (when (>= (hash-table-count org-pretty-math--header-cache) 256)
           (clrhash org-pretty-math--header-cache))
         (let ((events (cdr (or (gethash key org-pretty-math--header-cache)
                                (puthash key (cons t (prettytex-tex-events text t))
                                         org-pretty-math--header-cache)))))
           (setf (org-pretty-math--job-bindings job)
                 (prettytex--walk-tex graph (cons (car path) events) dir
                                      (org-pretty-math--job-bindings job))))))
      ('headers
       (let* ((class (or (org-pretty-math--job-class job) (bound-and-true-p org-latex-default-class)))
              (header (and class (cadr (assoc class (bound-and-true-p org-latex-classes)))))
              (template (org-pretty-math--job-template job))
              (dir (if template (file-name-directory template) default-directory)))
         (setf (org-pretty-math--job-queue job)
               (append (when class
                         (list (list dir nil 'tex
                                     (or header (concat "\\documentclass{" class "}")))))
                       (org-pretty-math--header-events (nreverse (org-pretty-math--job-headers job)))
                       (org-pretty-math--header-events (nreverse (org-pretty-math--job-extras job))))))))))

(defalias 'org-pretty-math--check-files #'prettytex--check-files)

(defun org-pretty-math--commit-job (job)
  "Publish complete rules and dependency metadata in one step."
  (let* ((graph (org-pretty-math--job-graph job))
         (files (prettytex--graph-files graph))
         (changed (not (equal org-pretty-math--dependencies files)))
         (old prettytex--auto-rules)
         (environment (prettytex--materialize (org-pretty-math--job-bindings job)
                                             (org-pretty-math--job-template job)))
         (rules (car environment)))
    (setq prettytex--auto-profile (nth 2 environment) prettytex--auto-rules rules
          prettytex--sources (cadr environment)
          prettytex-build-diagnostics (prettytex--graph-problems graph)
          org-pretty-math--export-class (org-pretty-math--job-class job)
          org-pretty-math--dependencies files org-pretty-math--preamble-job nil)
    (when changed
      (let ((print-length nil) (print-level nil))
        (setq org-pretty-math--preview-dependency-key
              (when files (secure-hash 'sha256 (prin1-to-string files)))))
      (prettytex--watch files #'org-pretty-math--queue-preamble))
    (run-hook-with-args 'org-pretty-math--notation-updated-hook old rules changed)
    (prettytex--preview-schedule)))

(defun org-pretty-math--start-job ()
  (save-restriction
    (widen)
    (let* ((prettytex--auto-rules nil)
           (template (when (and org-pretty-math-preview-template-function
                                (not (file-remote-p default-directory)))
                       (ignore-errors (funcall org-pretty-math-preview-template-function))))
           (path (and template (not (file-remote-p template)) (expand-file-name template)))
           (job (org-pretty-math--make-job :template path :queue '(headers))))
      (when path (org-pretty-math--enqueue job (list (list 'file path "org")) default-directory))
      (org-pretty-math--enqueue job (org-pretty-math--org-events) default-directory
                                 (when buffer-file-name (list buffer-file-name)))
      job)))

(defun org-pretty-math--advance (buffer &optional sync)
  "Run one slice of BUFFER's preamble scan or finish it when SYNC."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (setq org-pretty-math--preamble-timer nil)
      (when org-pretty-math--notation-active
        (save-excursion
          (save-match-data
            (condition-case err
                (let* ((job (or org-pretty-math--preamble-job
                                (setq org-pretty-math--preamble-job (org-pretty-math--start-job))))
                       (deadline (+ (float-time) 0.008)))
                  (let ((prettytex--auto-rules nil)
                        (prettytex-preamble-profile nil))
                    (while (and (org-pretty-math--job-queue job)
                                (or sync (and (not (input-pending-p)) (< (float-time) deadline))))
                      (org-pretty-math--step job)))
                  (if (org-pretty-math--job-queue job)
                      (setq org-pretty-math--preamble-timer
                            (run-at-time 0.03 nil #'org-pretty-math--advance buffer))
                    (if (and (not sync)
                             (prettytex--versions-changed-p
                              (prettytex--graph-files (org-pretty-math--job-graph job))))
                        (org-pretty-math--queue-preamble)
                      (org-pretty-math--commit-job job))))
              (error
               (setq org-pretty-math--preamble-job nil)
               (prettytex--preview-schedule)
               (if sync (signal (car err) (cdr err))
                 (message "Org math preamble: %s" (error-message-string err)))))))))))

(defun org-pretty-math--cancel-scan ()
  (when org-pretty-math--preamble-timer (cancel-timer org-pretty-math--preamble-timer))
  (setq org-pretty-math--preamble-timer nil org-pretty-math--preamble-job nil))

(defun org-pretty-math--queue-preamble ()
  "Coalesce header edits before rescanning the current buffer."
  (when org-pretty-math--notation-active
    (org-pretty-math--cancel-scan)
    ;; A notification can arrive in an already idle session.  In that
    ;; case another idle timer might wait for the next keypress.
    (setq org-pretty-math--preamble-timer
          (funcall (if (current-idle-time) #'run-at-time #'run-with-idle-timer)
                   0.1 nil #'org-pretty-math--advance (current-buffer)))))

;;;###autoload
(defun org-pretty-math-refresh-preamble ()
  "Recompute automatic notation now, keeping manually selected rules."
  (interactive)
  (unless org-pretty-math--notation-active (user-error "Automatic notation is disabled"))
  (org-pretty-math--cancel-scan)
  (org-pretty-math--advance (current-buffer) t))

(defun org-pretty-math--auto-stop ()
  (org-pretty-math--cancel-scan)
  (prettytex--unwatch)
  (setq org-pretty-math--notation-active nil org-pretty-math--export-class nil
        prettytex--sources nil prettytex-build-diagnostics nil
        org-pretty-math--dependencies nil org-pretty-math--preview-dependency-key nil
        prettytex--auto-rules nil prettytex--auto-profile nil)
  (remove-hook 'after-set-visited-file-name-hook #'org-pretty-math--queue-preamble t)
  (remove-hook 'kill-buffer-hook #'org-pretty-math--auto-stop t)
  (remove-hook 'org-pretty-math--header-change-hook #'org-pretty-math--queue-preamble t))

(defun org-pretty-math--auto-start ()
  (when org-pretty-math-auto-preamble
    (setq org-pretty-math--notation-active t)
    (add-hook 'org-pretty-math--header-change-hook #'org-pretty-math--queue-preamble nil t)
    (add-hook 'kill-buffer-hook #'org-pretty-math--auto-stop nil t)
    (add-hook 'after-set-visited-file-name-hook #'org-pretty-math--queue-preamble nil t)
    (if noninteractive (org-pretty-math-refresh-preamble)
      (org-pretty-math--queue-preamble))))

(provide 'org-pretty-math-auto)
;;; org-pretty-math-auto.el ends here
