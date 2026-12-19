;;; prettytex-paper.el --- Build adapter for latex-paper-template -*- lexical-binding: t; -*-

;;; Commentary:
;; Keep the article layout out of the TeX reader.  Selection is persistent
;; per document; an unrelated one-off make target must not change it.

;;; Code:
(require 'prettytex-deps)

(defun prettytex-paper--text (file root)
  "Read bounded local data from FILE, preferring unsaved edits."
  (when (and (file-in-directory-p file root) (not (file-symlink-p file)))
    (when-let* ((version (prettytex--version file))
                ((<= (cadr version) (* 1024 1024))))
      (if (bufferp (car version))
          (with-current-buffer (car version)
            (save-restriction
              (widen) (buffer-substring-no-properties (point-min) (point-max))))
        (with-temp-buffer
          (let ((file-name-handler-alist nil) (format-alist nil)
                (coding-system-for-read 'utf-8) (after-insert-file-functions nil))
            (insert-file-contents file nil 0 (* 1024 1024)))
          (buffer-string))))))

(defun prettytex-paper--settings (file section root)
  "Read only single-line values from SECTION of a local INI FILE."
  (let ((case-fold-search nil) active values)
    (dolist (line (split-string (or (prettytex-paper--text file root) "") "\n") values)
      (cond
       ((string-match (rx bos (* blank) "[" (group (+ (not (any "]")))) "]") line)
        (setq active (equal section (match-string 1 line))))
       ((and active (string-match (rx bos (* blank) (group (+ (in "a-z_")))
                                      (* blank) (any "=:") (* blank) (group (* nonl))) line))
        (push (cons (match-string 1 line) (string-trim-right (match-string 2 line))) values))))))

(defun prettytex-paper--parts (root preamble wrapper fragment)
  "Split the source template at the body marker without expanding metadata."
  (when-let* ((text (prettytex-paper--text preamble root))
              (source (if wrapper
                          (when-let* ((outer (prettytex-paper--text wrapper root))
                                      (fragment)
                                      (tag (concat "\\input{" fragment "}"))
                                      ((string-search tag outer)))
                            (string-replace tag text outer))
                        text))
              (parts (split-string source "@@body@@" nil))
              ((length= parts 2)))
    ;; Read notation as a dependency at its original insertion point.
    (list (cons "paper-front.tex"
                (cons preamble (string-replace "@@notation@@" "\\input{notation.tex}" (car parts))))
          (cons "paper-back.tex" (cons preamble (cadr parts))))))

(defun prettytex-paper--fresh-p (files aux inputs)
  "Whether FILES are present and the job reflects saved INPUTS.
The generator preserves timestamps of unchanged fragments.  In
particular, changing notation need not rewrite the end of the document."
  (let ((time (car (prettytex--version aux))))
    (and time (not (bufferp time)) (cl-every #'file-regular-p files)
         (cl-every
          (lambda (input)
            (let ((modified (car (prettytex--version input))))
              (and modified (not (bufferp modified)) (not (time-less-p time modified)))))
          inputs))))

(defun prettytex-paper--build (master root doc)
  (let* ((dir (file-name-directory master))
         (active (expand-file-name "build/active-template" dir))
         (metadata (expand-file-name "metadata.ini" dir))
         (templates (expand-file-name "templates/" root))
         (name (if (file-exists-p active)
                   (string-trim (or (prettytex-paper--text active root) ""))
                 (or (cdr (assoc "template" (prettytex-paper--settings metadata "document" root)))
                     "draft")))
         (type (cond ((equal doc "paper") "article")
                     ((string-prefix-p "slides/" doc) "slides")
                     (t "abstract")))
         (case-fold-search nil)
         (build (make-prettytex-build
                 :root root :bib-directory root :name (concat doc " / " name) :watch (list active)
                 :inputs (delete-dups (list metadata (expand-file-name "metadata.ini" root))))))
    (if (not (string-match-p (rx bos (in "a-z0-9") (* (in "a-z0-9-")) eos) name))
        (setf (prettytex-build-problem build) "Invalid template name")
      (let* ((base (expand-file-name (concat name "/") templates))
             (out (expand-file-name (concat "builds/" doc "/" name "/") root))
             (aux (expand-file-name (concat (file-name-base master) ".aux") out))
             (profile (expand-file-name "profile.ini" base))
             (cfg (prettytex-paper--settings profile "build" root))
             (preamble (expand-file-name "preamble.tex" base))
             (notation (expand-file-name "notation.tex" root))
             (wrapper (when-let* ((file (cdr (assoc "wrapper" cfg)))
                                   ((string-match-p (rx bos (+ (in "a-zA-Z0-9_-")) ".tex" eos) file)))
                        (expand-file-name file base)))
             (generated (mapcar (lambda (file) (expand-file-name file out))
                                '("paper-front.tex" "paper-back.tex")))
             (sources (append (delq nil (list profile preamble notation wrapper))
                              (prettytex-build-inputs build)))
             assets)
        (dolist (file (split-string (or (cdr (assoc "files" cfg)) "")))
          (when (string-match-p (rx bos (+ (in "a-zA-Z0-9_./-")) eos) file)
            (let ((path (expand-file-name file base)))
              (when (file-in-directory-p path templates)
                (push path sources)
                (push (cons (file-name-nondirectory path) path) assets)))))
        (setf (prettytex-build-inputs build) sources
              (prettytex-build-engine build) (cdr (assoc "engine" cfg))
              (prettytex-build-aux-dir build) out
              (prettytex-build-texinputs build)
              (mapconcat #'identity (list "." out root (or (getenv "TEXINPUTS") "") "")
                         path-separator))
        (cond
         ((not (and (file-in-directory-p out root) cfg
                    (equal type (or (cdr (assoc "type" cfg)) "article"))))
          (setf (prettytex-build-problem build) "Missing or incompatible template"))
         ((not (prettytex-paper--fresh-p generated aux sources))
          ;; Watch both outputs so that a first compilation replaces the
          ;; provisional inputs, even if the master buffer stays open.
          (setf (prettytex-build-watch build) (append (list active aux) generated))
          (if-let* ((parts (prettytex-paper--parts root preamble wrapper
                                                   (cdr (assoc "fragment" cfg)))))
              (setf (prettytex-build-overrides build)
                    (append parts (cons (cons "notation.tex" notation) assets)))
            (setf (prettytex-build-problem build) "Incomplete template sources"))))))
    build))

;;;###autoload
(defun prettytex-paper-resolve (master)
  "Describe an article, abstract or slide deck from latex-paper-template."
  (let* ((dir (file-name-directory master))
         (stem (file-name-base master))
         (sub (file-name-nondirectory (directory-file-name dir)))
         (kind (file-name-nondirectory (directory-file-name (expand-file-name ".." dir))))
         (nested (and (equal sub stem) (member kind '("slides" "abstracts" "theses"))))
         (root (if nested (expand-file-name "../../" dir) dir)))
    (when (and (or nested (equal stem "paper"))
               (file-regular-p (expand-file-name "tools/paper.py" root))
               (file-regular-p (expand-file-name "metadata.ini" dir))
               (file-regular-p (expand-file-name "paper.tex" root)))
      (prettytex-paper--build master root (if nested (concat kind "/" sub) "paper")))))

(provide 'prettytex-paper)
;;; prettytex-paper.el ends here
