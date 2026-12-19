;;; prettytex-search.el --- Local TeX search paths -*- lexical-binding: t; -*-

;;; Commentary:
;; Expand an explicit path once per build.  The default path contributes
;; the working directory.  Parsing a system TeX installation on every
;; buffer visit would both hide local definitions and exhaust the graph.

;;; Code:
(require 'prettytex-build)
(require 'seq)

(defcustom prettytex-kpsewhich-roots nil
  "Local trees in which to accept additional input files from kpsewhich.
By default PrettyTeX never starts kpsewhich.  To search an installed
personal tree, add its root here.  Only unresolved literal TeX input
names are looked up, never expressions, graphics or executable commands."
  :type '(repeat directory) :group 'prettytex)
(put 'prettytex-kpsewhich-roots 'risky-local-variable t)

(defun prettytex--search-recursive (base suffix visit)
  "Visit BASE and subdirectories breadth first.  Do not follow symlinks.
VISIT is called with each candidate and its directory for file watches."
  (let ((queue (list base)) (budget 4096))
    (while queue
      (let ((dir (pop queue)))
        (funcall visit (expand-file-name suffix dir) dir)
        (when (file-directory-p dir)
          (let ((entries (directory-files-and-attributes
                          dir t directory-files-no-dot-files-regexp nil 'integer (1+ budget))))
            (when (< (cl-decf budget (length entries)) 0) (throw 'too-many t))
            (dolist (entry entries)
              (when (eq t (cadr entry))
                (setq queue (nconc queue (list (file-name-as-directory (car entry)))))))))))))

(defun prettytex--search-prepare (build watch)
  "Expand BUILD's TEXINPUTS.  Register recursive directories through WATCH.
Return nil on success, or a diagnostic on a truncated search."
  (let ((base (prettytex-build-directory build))
        (path (prettytex-build-texinputs build))
        (remaining 128) dirs)
    (cl-labels
        ((visit (dir &optional parent)
           (when (< (cl-decf remaining) 0) (throw 'too-many t))
           (when parent (funcall watch parent))
           (push (file-name-as-directory dir) dirs)))
      (prog1
          (catch 'too-many
            (dolist (raw (split-string path (regexp-quote path-separator) nil))
              (when-let* ((part (substitute-env-vars raw t))
                          ((not (or (file-remote-p part)
                                    (string-match-p "[{}$\n\0]" part)
                                    (string-prefix-p "!!" part)))))
                (cond
                 ((string-empty-p part) (visit base))
                 ((string-match (rx bos (group (+? nonl)) "//" (group (* nonl)) eos) part)
                  (let ((root (match-string 1 part)) (rest (match-string 2 part)))
                    (prettytex--search-recursive
                     (prettytex--build-directory root base) rest #'visit)))
                 (t (visit (expand-file-name part base)))))))
        (setf (prettytex-build-directories build) (delete-dups (nreverse dirs)))))))

(defun prettytex--search-explicit-p (name)
  (or (file-name-absolute-p name)
      (string-prefix-p "./" name) (string-prefix-p "../" name)))

(defun prettytex--search-recorded (build name)
  "Match only a unique relative input NAME in this job's verified recorder."
  (let ((suffix (concat "/" name)) found)
    (dolist (path (prettytex-build-recorded build))
      (when (string-suffix-p suffix path)
        (push path found)))
    (and (length= found 1) (car found))))

(defun prettytex--search-kpsewhich (build name)
  "Ask Kpathsea for NAME in an explicitly enabled local tree."
  (when (and prettytex-kpsewhich-roots
             (string-match-p (rx bos alnum (* (or alnum (any " _./-"))) eos) name)
             (not (member ".." (split-string name "/")))
             (executable-find "kpsewhich"))
    (let ((default-directory (prettytex-build-directory build))
          (process-environment (copy-sequence process-environment))
          (roots prettytex-kpsewhich-roots)
          (engine (prettytex-build-engine build)))
      (setenv "TEXINPUTS" (prettytex-build-texinputs build))
      (with-temp-buffer
        (when (and (eq 0 (ignore-errors
                           (call-process "kpsewhich" nil t nil
                                         (concat "--progname=" (or engine "latex"))
                                         "--format=tex" name)))
                   (goto-char (point-min))
                   (looking-at (rx bos (group (+ nonl)) (? "\n") eos)))
          (let ((file (expand-file-name (match-string 1))))
            (when (and (not (file-remote-p file))
                       (seq-some (lambda (dir)
                                   (and (not (file-remote-p dir))
                                        (file-in-directory-p file dir)))
                                 roots))
              file)))))))

(provide 'prettytex-search)
;;; prettytex-search.el ends here
