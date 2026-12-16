;;; org-pretty-math-auto.el --- Local notation from document headers -*- lexical-binding: t; -*-

;;; Commentary:
;; Cache declarations, not expanded macros.  The same setup file can be
;; included with different definitions in two documents.  No TeX, Babel,
;; file-local variables or external programs are run by this reader.

;;; Code:
(require 'org-pretty-math-preamble)
(require 'org-pretty-math-hybrid)
(require 'filenotify)
(require 'prettytex-tex)

(defcustom org-pretty-math-auto-preamble t
  "Read simple math declarations and local dependencies when enabling the mode."
  :type 'boolean :group 'org-pretty-math)

(defvar org-latex-classes)
(defvar org-latex-default-class)
(defvar org-pretty-math--file-cache (make-hash-table :test #'equal))
(defvar org-pretty-math--header-cache (make-hash-table :test #'equal))
(defvar-local org-pretty-math--dependencies nil)
(defvar-local org-pretty-math--preamble-timer nil)
(defvar-local org-pretty-math--preamble-job nil)
(defvar-local org-pretty-math--check-timer nil)
(defvar-local org-pretty-math--watches nil)
(defvar-local org-pretty-math--notation-active nil)
(defvar org-pretty-math--notation-updated-hook nil)

;; The work queue starts with Org keywords, then processes the class,
;; ordinary headers and extra headers in export order.
(cl-defstruct (org-pretty-math--job (:constructor org-pretty-math--make-job))
              queue template class headers extras dependencies
              (rules (make-hash-table :test #'equal)))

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

(defun org-pretty-math--stamp (file)
  (when-let* ((attrs (file-attributes file 'integer))
              ((file-regular-p file)))
    (list (file-attribute-modification-time attrs) (file-attribute-size attrs)
          (file-attribute-inode-number attrs) (file-attribute-status-change-time attrs))))

(defun org-pretty-math--read-local (file stamp orgp)
  "Reuse the static events of FILE until its STAMP changes."
  (let ((cached (gethash file org-pretty-math--file-cache)))
    (if (equal stamp (car cached)) (cdr cached)
      (let ((events (with-temp-buffer
                      (insert-file-contents file)
                      (if orgp (org-pretty-math--org-events)
                        (prettytex-tex-events (buffer-string))))))
        (when (>= (hash-table-count org-pretty-math--file-cache) 256)
          (clrhash org-pretty-math--file-cache))
        (puthash file (cons stamp events) org-pretty-math--file-cache)
        events))))

(defun org-pretty-math--enqueue (job events dir)
  (setf (org-pretty-math--job-queue job)
        (nconc (mapcar (lambda (ev) (cons dir ev)) events)
               (org-pretty-math--job-queue job))))

(defun org-pretty-math--include (job dir name ext)
  "Search for a literal local NAME only.  Never invoke TeX or a path resolver."
  (when (and dir (not (file-remote-p dir))
             (not (string-match-p (rx (any ":\\{}#$%|\n")) name))
             (not (string-empty-p name))
             (< (length (org-pretty-math--job-dependencies job)) 256))
    (let* ((orgp (equal ext "org"))
           (path (if (or orgp (string-suffix-p (concat "." ext) name)
                         (and (equal ext "tex") (string-suffix-p ".sty" name)))
                     name (concat name "." ext))))
      (when (or (not orgp) (member (file-name-extension path) '("org" "setup" "inc")))
        (catch 'resolved
          (dolist (base (delete-dups (list dir default-directory)))
            (let ((file (expand-file-name path base)))
              (unless (file-remote-p file)
                (when (assoc file (org-pretty-math--job-dependencies job))
                  (throw 'resolved nil))
                (let ((stamp (org-pretty-math--stamp file)))
                  (push (cons file stamp) (org-pretty-math--job-dependencies job))
                  (when stamp
                    (when (<= (cadr stamp) (* 1024 1024))
                      (org-pretty-math--enqueue
                       job (org-pretty-math--read-local file stamp orgp)
                       (file-name-directory file)))
                    (throw 'resolved t)))))))))))

(defun org-pretty-math--header-events (lines)
  "Keep consecutive header lines together for multiline declarations."
  (let (events)
    (while lines
      (let ((dir (caar lines)) chunk)
        (while (and lines (equal (caar lines) dir))
          (push (cdr (pop lines)) chunk))
        (push (cons dir (list 'tex (mapconcat #'identity (nreverse chunk) "\n"))) events)))
    (nreverse events)))

(defun org-pretty-math--step (job)
  (pcase (pop (org-pretty-math--job-queue job))
    (`(,dir file ,name ,ext)
     (condition-case nil (org-pretty-math--include job dir name ext) (file-error nil)))
    (`(,dir header ,text) (push (cons dir text) (org-pretty-math--job-headers job)))
    (`(,dir extra ,text) (push (cons dir text) (org-pretty-math--job-extras job)))
    (`(,_ class ,name) (setf (org-pretty-math--job-class job) name))
    (`(,dir tex ,text)
     (let ((key (secure-hash 'sha256 text)))
       (when (>= (hash-table-count org-pretty-math--header-cache) 256)
         (clrhash org-pretty-math--header-cache))
       (org-pretty-math--enqueue
        job (cdr (or (gethash key org-pretty-math--header-cache)
                     (puthash key (cons t (prettytex-tex-events text))
                              org-pretty-math--header-cache))) dir)))
    (`(,_ rule ,name ,rule ,provide)
     (let ((rules (org-pretty-math--job-rules job)))
       (unless (and provide (or (gethash name rules) (prettytex--known-p name)))
         (puthash name rule rules))))
    ('headers
     (let* ((class (or (org-pretty-math--job-class job) (bound-and-true-p org-latex-default-class)))
            (header (and class (cadr (assoc class (bound-and-true-p org-latex-classes)))))
            (template (org-pretty-math--job-template job))
            (dir (if template (file-name-directory template) default-directory)))
       (setf (org-pretty-math--job-queue job)
             (append (cond (header (list (list dir 'tex header)))
                           (class (list (list dir 'file class "cls"))))
                     (org-pretty-math--header-events (nreverse (org-pretty-math--job-headers job)))
                     (org-pretty-math--header-events (nreverse (org-pretty-math--job-extras job)))))))))

(defun org-pretty-math--unwatch ()
  (mapc (lambda (watch) (ignore-errors (file-notify-rm-watch watch)))
        org-pretty-math--watches)
  (setq org-pretty-math--watches nil))

(defun org-pretty-math--watch ()
  "Watch directories so atomic saves and replacement files are noticed."
  (org-pretty-math--unwatch)
  (unless noninteractive
    (let ((buffer (current-buffer)))
      (dolist (dir (delete-dups (mapcar (lambda (dep) (file-name-directory (car dep)))
                                        org-pretty-math--dependencies)))
        (when (file-directory-p dir)
          (when-let* ((watch
                       (ignore-errors
                         (file-notify-add-watch
                          dir '(change attribute-change)
                          (lambda (event)
                            (when (and (buffer-live-p buffer) (not (eq (cadr event) 'stopped)))
                              (with-current-buffer buffer
                                (when (cl-some (lambda (path) (assoc path org-pretty-math--dependencies))
                                               (cddr event))
                                  (org-pretty-math--schedule-check)))))))))
            (push watch org-pretty-math--watches)))))))

(defun org-pretty-math--schedule-check (&rest _)
  "Check dependency metadata only after a notification or a buffer switch."
  (when (and org-pretty-math--notation-active org-pretty-math--dependencies
             (not org-pretty-math--check-timer))
    (setq org-pretty-math--check-timer
          (run-at-time 0.2 nil #'org-pretty-math--check-files (current-buffer)))))

(defun org-pretty-math--check-files (buffer)
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (setq org-pretty-math--check-timer nil)
      (when (and org-pretty-math--notation-active
                 (cl-some (lambda (entry)
                            (not (equal (cdr entry) (org-pretty-math--stamp (car entry)))))
                          org-pretty-math--dependencies))
        (org-pretty-math--queue-preamble)))))

(defun org-pretty-math--commit-job (job)
  "Publish complete rules and dependency metadata in one step."
  (let* ((rules (org-pretty-math--job-rules job))
         (profile (when prettytex-auto-profile-function
                    ;; Never use the previous snapshot to build its replacement.
                    (let ((prettytex--auto-rules nil)
                          (prettytex-preamble-profile nil))
                      (funcall prettytex-auto-profile-function
                               (org-pretty-math--job-template job) rules))))
         (files (org-pretty-math--job-dependencies job))
         (changed (not (equal org-pretty-math--dependencies files)))
         (old prettytex--auto-rules))
    (when profile
      (maphash (lambda (key rule)
                 (when (and (eq (car key) profile) (not (gethash (cdr key) rules)))
                   (puthash (cdr key) rule rules)))
               prettytex--rules))
    (setq prettytex--auto-profile profile prettytex--auto-rules rules
          org-pretty-math--dependencies files org-pretty-math--preamble-job nil)
    (when changed
      (let ((print-length nil) (print-level nil))
        (setq org-pretty-math--preview-dependency-key
              (when files (secure-hash 'sha256 (prin1-to-string files)))))
      (org-pretty-math--watch))
    (run-hook-with-args 'org-pretty-math--notation-updated-hook old rules changed)
    (org-pretty-math--preview-schedule)))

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
      (org-pretty-math--enqueue job (org-pretty-math--org-events) default-directory)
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
                    (org-pretty-math--commit-job job)))
              (error
               (setq org-pretty-math--preamble-job nil)
               (org-pretty-math--preview-schedule)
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
  (org-pretty-math--unwatch)
  (when org-pretty-math--check-timer (cancel-timer org-pretty-math--check-timer))
  (setq org-pretty-math--notation-active nil org-pretty-math--check-timer nil
        org-pretty-math--dependencies nil org-pretty-math--preview-dependency-key nil
        prettytex--auto-rules nil prettytex--auto-profile nil)
  (remove-hook 'window-buffer-change-functions #'org-pretty-math--schedule-check t)
  (remove-hook 'after-set-visited-file-name-hook #'org-pretty-math--queue-preamble t)
  (remove-hook 'kill-buffer-hook #'org-pretty-math--auto-stop t)
  (remove-hook 'org-pretty-math--header-change-hook #'org-pretty-math--queue-preamble t))

(defun org-pretty-math--auto-start ()
  (when org-pretty-math-auto-preamble
    (setq org-pretty-math--notation-active t)
    (add-hook 'org-pretty-math--header-change-hook #'org-pretty-math--queue-preamble nil t)
    (add-hook 'kill-buffer-hook #'org-pretty-math--auto-stop nil t)
    (add-hook 'window-buffer-change-functions #'org-pretty-math--schedule-check nil t)
    (add-hook 'after-set-visited-file-name-hook #'org-pretty-math--queue-preamble nil t)
    (if noninteractive (org-pretty-math-refresh-preamble)
      (org-pretty-math--queue-preamble))))

(provide 'org-pretty-math-auto)
;;; org-pretty-math-auto.el ends here
