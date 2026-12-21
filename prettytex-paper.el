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

(defun prettytex-paper--parts (root preamble wrapper fragment packages tex-metadata)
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
              ((length= parts 2))
              (notation (concat (when tex-metadata "\\input{metadata.tex}\n")
                                (when packages "\\input{preambles/packages.tex}\n")
                                "\\input{notation.tex}")))
    ;; Read notation as a dependency at its original insertion point.
    (list (cons "paper-front.tex"
                (cons preamble (string-replace "@@notation@@" notation (car parts))))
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

(defconst prettytex-paper--identifier
  (rx bos (in "a-zA-Z0-9") (* (in "a-zA-Z0-9_-")) eos))

(defun prettytex-paper--author (build root name preamble tex-metadata)
  "Describe an article using PREAMBLE and the shared author fragments."
  (let* ((out (expand-file-name (concat "build/" name "/") root))
         (front (expand-file-name "preambles/front.tex" root))
         (back (expand-file-name "preambles/back.tex" root))
         (vendor (expand-file-name "vendor/" root)))
    (if (not (and (file-in-directory-p out root)
                  (not (file-symlink-p (directory-file-name vendor)))
                  (cl-every (lambda (path) (and (file-in-directory-p path root)
                                                (file-regular-p path)))
                            (list preamble front back))))
        (setf (prettytex-build-problem build) "Incomplete or invalid author preamble")
      ;; Match latexmkrc, including the recursive tree before the first
      ;; compilation.  Keep it out of journal and slide builds.
      (setf (prettytex-build-engine build) "xelatex"
            (prettytex-build-aux-dir build) out
            (prettytex-build-texinputs build)
            (mapconcat #'identity
                       (list "." out root (concat (file-name-directory preamble) "/")
                             (concat vendor "/") (or (getenv "TEXINPUTS") "") "")
                       path-separator)
            (prettytex-build-overrides build)
            (list (cons "paper-front.tex"
                        (cons (expand-file-name "paper-front.tex" out)
                              (concat "\\input{preambles/" name "/preamble.tex}\n"
                                      (when tex-metadata "\\input{metadata.tex}\n")
                                      "\\input{preambles/front.tex}\n")))
                  (cons "paper-back.tex" back))))))

(defun prettytex-paper--build (master root doc settings)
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
         (local (and (equal type "article")
                     (string-match-p prettytex-paper--identifier name)
                     (expand-file-name (concat "preambles/" name "/preamble.tex") root)))
         (tex-metadata (member (downcase (or (cdr (assoc "tex_metadata" settings)) ""))
                               '("yes" "1" "on" "true")))
         (extra (expand-file-name "metadata.tex" root))
         (build (make-prettytex-build
                 :root root :bib-directory root :name (concat doc " / " name) :watch (list active)
                 :inputs (delete-dups (list metadata (expand-file-name "metadata.ini" root))))))
    (when (or tex-metadata (file-regular-p extra))
      (push extra (prettytex-build-inputs build)))
    (cond
     ((and local (file-regular-p local))
      (let ((other (expand-file-name (concat name "/preamble.tex") templates)))
        (push other (prettytex-build-watch build))
        (if (file-regular-p other)
            (setf (prettytex-build-problem build) "Duplicate local and journal template")
          (prettytex-paper--author build root name local tex-metadata))))
     ((not (string-match-p (rx bos (in "a-z0-9") (* (in "a-z0-9-")) eos) name))
      (setf (prettytex-build-problem build) "Invalid template name"))
     (t
      (let* ((base (expand-file-name (concat name "/") templates))
             (out (expand-file-name (concat "builds/" doc "/" name "/") root))
             (aux (expand-file-name (concat (file-name-base master) ".aux") out))
             (profile (expand-file-name "profile.ini" base))
             (cfg (prettytex-paper--settings profile "build" root))
             (preamble (expand-file-name "preamble.tex" base))
             (notation (expand-file-name "notation.tex" root))
             (packages (and (equal type "article")
                            (expand-file-name "preambles/packages.tex" root)))
             (journal-bib (expand-file-name "journal-references.bib" out))
             (wrapper (when-let* ((file (cdr (assoc "wrapper" cfg)))
                                   ((string-match-p (rx bos (+ (in "a-zA-Z0-9_-")) ".tex" eos) file)))
                        (expand-file-name file base)))
             (generated (mapcar (lambda (file) (expand-file-name file out))
                                '("paper-front.tex" "paper-back.tex")))
             (sources (append (delq nil (list profile preamble notation wrapper))
                              (prettytex-build-inputs build)))
             assets)
        (when local (push local (prettytex-build-watch build)))
        (if (and packages (file-regular-p packages))
            (push packages sources)
          (setq packages nil))
        (push journal-bib (prettytex-build-watch build))
        (when (and (file-in-directory-p journal-bib root) (file-regular-p journal-bib))
          (setf (prettytex-build-bib-directory build) out)
          (push (expand-file-name "references.bib" root) sources))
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
          (setf (prettytex-build-watch build)
                (append (prettytex-build-watch build) (list aux) generated))
          (if-let* ((parts (prettytex-paper--parts root preamble wrapper
                                                   (cdr (assoc "fragment" cfg)) packages tex-metadata)))
              (setf (prettytex-build-overrides build)
                    (append parts (cons (cons "notation.tex" notation) assets)))
            (setf (prettytex-build-problem build) "Incomplete template sources")))))))
    build))

(defun prettytex-paper--stem (settings fallback)
  "Return the local master basename, never a path from an INI file."
  (let* ((case-fold-search nil)
         (name (or (cdr (assoc "master" settings)) fallback))
         (stem (string-remove-suffix ".tex" name)))
    (and (string-match-p prettytex-paper--identifier stem)
         (not (member (downcase stem) '("metadata" "notation" "paper-front"
                                        "paper-back" "paper-english" "manuscript-body")))
         stem)))

;;;###autoload
(defun prettytex-paper-resolve (master)
  "Describe an article, abstract or slide deck from latex-paper-template.
Document directories select the build tree.  Their own master settings
select the TeX source and AUX basename independently."
  (let* ((dir (file-name-directory master))
         (sub (file-name-nondirectory (directory-file-name dir)))
         (kind (file-name-nondirectory (directory-file-name (expand-file-name ".." dir))))
         (nested (and (member kind '("slides" "abstracts" "theses"))
                      (not (file-regular-p (expand-file-name "tools/paper.py" dir)))))
         (root (if nested (expand-file-name "../../" dir) dir))
         (metadata (expand-file-name "metadata.ini" root))
         (local (expand-file-name "metadata.ini" dir)))
    (when (and (file-regular-p (expand-file-name "tools/paper.py" root))
               (file-regular-p metadata)
               (file-regular-p local)
               (file-regular-p master)
               (file-in-directory-p master root)
               (not (file-symlink-p master))
               (or (not nested) (string-match-p prettytex-paper--identifier sub)))
      (let* ((settings (prettytex-paper--settings metadata "document" root))
             (stem (if nested
                       (prettytex-paper--stem
                        (prettytex-paper--settings local "document" root) sub)
                     (prettytex-paper--stem settings "paper"))))
        (when (and stem (equal (file-name-nondirectory master) (concat stem ".tex")))
          (prettytex-paper--build master root (if nested (concat kind "/" sub) "paper")
                                  settings))))))

(provide 'prettytex-paper)
;;; prettytex-paper.el ends here
