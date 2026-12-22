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

(defconst prettytex-paper--identifier
  (rx bos (in "a-zA-Z0-9") (* (in "a-zA-Z0-9_-")) eos))

(defun prettytex-paper--default (master root)
  "Recognize the first TeX command without executing code from MASTER."
  (let ((case-fold-search nil))
    (when-let* ((source (prettytex-paper--text master root))
                ((string-match
                  (rx bos (* (* blank) (? "%" (* nonl)) "\n") (* blank)
                      "\\def\\PaperTemplate{" (group (+ (not (any "}\n")))) "}")
                  source)))
      (match-string 1 source))))

(defun prettytex-paper--header (file root kind)
  "Return the engine of FILE for KIND or nil.  Read only TeX comments."
  (let ((case-fold-search nil))
    (when-let* ((source (prettytex-paper--text file root))
                ((string-match
                  (rx bol "%" (* blank) "!TeX" (+ blank) "template-type"
                      (* blank) "=" (* blank) (literal kind) (* blank) eol)
                  source))
                ((string-match
                  (rx bol "%" (* blank) "!TeX" (+ blank) "program"
                      (* blank) "=" (* blank) (group (or "pdflatex" "xelatex")) (* blank) eol)
                  source)))
      (match-string 1 source))))

(defun prettytex-paper--kind (doc)
  (cond ((equal doc "paper") "article")
        ((string-prefix-p "slides/" doc) "slides")
        (t "abstract")))

(defun prettytex-paper--profile (root name kind)
  "Return (ENGINE BASE PARTS) for a unique compatible template."
  (when (string-match-p prettytex-paper--identifier name)
    (let* ((author (expand-file-name (concat "preambles/" name "/") root))
           (journal (expand-file-name (concat "templates/" name "/") root))
           (local (file-regular-p (expand-file-name "preamble.tex" author)))
           (base (if local author journal))
           (parts (if local (expand-file-name "preambles/" root) base)))
      (when-let* (((or (not local) (and (equal kind "article")
                                        (not (file-exists-p (expand-file-name "preamble.tex" journal))))))
                  ((file-in-directory-p base root))
                  ((cl-every (lambda (f) (let ((path (expand-file-name f parts)))
                                           (and (file-regular-p path)
                                                (file-in-directory-p path root))))
                             '("front.tex" "title.tex" "back.tex")))
                  (engine (prettytex-paper--header (expand-file-name "preamble.tex" base) root kind)))
        (list engine base parts)))))

(defun prettytex-paper--build (master root doc default)
  "Resolve the same document-specific selector and TeX paths as latexmk."
  (let* ((dir (file-name-directory master))
         (active (expand-file-name "build/active-template" dir))
         (name (if (file-exists-p active)
                   (string-trim (or (prettytex-paper--text active root) ""))
                 default))
         (profile (prettytex-paper--profile root name (prettytex-paper--kind doc)))
         (build (make-prettytex-build :root root :bib-directory root
                                      :name (concat doc " / " name) :watch (list active))))
    (if (not profile)
        (setf (prettytex-build-problem build) "Missing, duplicate or incompatible template")
      (pcase-let* ((`(,engine ,base ,parts) profile)
                   (local (not (equal base parts)))
                   (out (expand-file-name
                         (concat (if local "build/" (concat "builds/" doc "/")) name "/") root))
                   (other (if local "templates/" "preambles/"))
                   (common (expand-file-name "templates/common/" root))
                   (vendor (expand-file-name "vendor/" root))
                   (metadata (expand-file-name "paper-metadata.tex" common))
                   (class (expand-file-name "paper-project.cls" common))
                   (front (expand-file-name "front.tex" parts))
                   (journal-bib (expand-file-name "journal-references.bib" out))
                   (search (append (list "." root base common)
                                   (when local (list (concat base "/") (concat vendor "/")))
                                   (list (or (getenv "TEXINPUTS") "") ""))))
        (setf (prettytex-build-inputs build) (list class metadata))
        (push (expand-file-name (concat other name "/preamble.tex") root)
              (prettytex-build-watch build))
        (push journal-bib (prettytex-build-watch build))
        (when (and (file-in-directory-p journal-bib root) (file-regular-p journal-bib))
          (setf (prettytex-build-bib-directory build) out)
          (push (expand-file-name "references.bib" root) (prettytex-build-inputs build)))
        (if (not (and (file-in-directory-p out root)
                      (or (not local) (not (file-symlink-p (directory-file-name vendor))))))
            (setf (prettytex-build-problem build) "Invalid project directory")
          (setf (prettytex-build-engine build) engine
                (prettytex-build-aux-dir build) out
                (prettytex-build-texinputs build) (mapconcat #'identity search path-separator)
                (prettytex-build-overrides build)
                (list (cons "paper-project.cls" (expand-file-name "preamble.tex" base))
                      (cons "\\PaperFront"
                            ;; Companion drivers hide the class in a conditional.
                            ;; Both branches select the same wrapper.
                            (if (and (not (equal doc "paper"))
                                     (string-search "\\ifdefined\\PaperStart"
                                                    (prettytex-paper--text master root)))
                                (cons class "\\documentclass{paper-project}\n\\input{front.tex}")
                              front))
                      (cons "\\PaperTitle" (expand-file-name "title.tex" parts))
                      (cons "\\PaperBack" (expand-file-name "back.tex" parts))
                      (cons "\\PaperSetup"
                            (cons metadata (concat "\\input{paper-data.tex}\n"
                                                   (unless (equal doc "paper")
                                                     "\\input{../../metadata.tex}\n")
                                                   "\\input{metadata.tex}\n\\input{notation.tex}\n"))))))))
    build))

;;;###autoload
(defun prettytex-paper-resolve (master)
  "Describe an article, abstract or slide deck, including uncompiled projects."
  (let* ((dir (file-name-directory master))
         (sub (file-name-nondirectory (directory-file-name dir)))
         (kind (file-name-nondirectory (directory-file-name (expand-file-name ".." dir))))
         (nested (and (member kind '("slides" "abstracts" "theses"))
                      (not (file-regular-p (expand-file-name "templates/common/paper-project.cls" dir)))))
         (root (if nested (expand-file-name "../../" dir) dir)))
    (when-let* (((file-regular-p (expand-file-name "templates/common/paper-project.cls" root)))
                ((file-regular-p (expand-file-name "metadata.tex" root)))
                ((file-regular-p (expand-file-name "metadata.tex" dir)))
                ((string-match-p prettytex-paper--identifier (file-name-base master)))
                ((or (not nested) (string-match-p prettytex-paper--identifier sub)))
                (default (prettytex-paper--default master root)))
      (prettytex-paper--build master root (if nested (concat kind "/" sub) "paper") default))))

(defvar prettytex-current-master)
(defvar TeX-master)
(declare-function TeX-master-directory "tex")
(declare-function prettytex-refresh-preamble "prettytex")

(defun prettytex-paper--choices (root kind)
  "List only templates for KIND, including local author preambles."
  (let (names)
    (dolist (area (if (equal kind "article") '("templates" "preambles") '("templates")))
      (let ((dir (expand-file-name area root)))
        (when (and (file-directory-p dir) (file-in-directory-p dir root))
          (dolist (name (directory-files dir nil prettytex-paper--identifier))
            (when (prettytex-paper--profile root name kind)
              (push name names))))))
    (sort names #'string<)))

;;;###autoload
(defun prettytex-paper-select-template (&optional reset)
  "Choose a local template for this master.  With prefix RESET use its TeX choice.
Never load project Lisp, run a build or change the manuscript buffer."
  (interactive "P")
  (let* ((dir (cond ((bound-and-true-p prettytex-current-master)
                     (file-name-directory prettytex-current-master))
                    ((and (bound-and-true-p TeX-master) (fboundp 'TeX-master-directory))
                     (TeX-master-directory))
                    (t default-directory)))
         (root (and (not (file-remote-p dir))
                    (locate-dominating-file dir "templates/common/paper-project.cls"))))
    (if (not root)
        (if (commandp 'paper-select-template)
            (call-interactively 'paper-select-template)
          (user-error "No paper project here"))
      (let* ((rel (file-relative-name dir root))
             (doc (if (string-match
                       (rx bos (group (or "slides" "abstracts" "theses")
                                      "/" (+ (in "a-zA-Z0-9_-"))) "/") rel)
                      (match-string 1 rel) "paper"))
             (kind (prettytex-paper--kind doc))
             (folder (if (equal doc "paper") root (expand-file-name doc root)))
             (build (expand-file-name "build" folder))
             (active (expand-file-name "active-template" build)))
        (unless (and (file-in-directory-p build root)
                     (not (file-symlink-p build)) (not (file-symlink-p active)))
          (user-error "Linked build directory or selector"))
        (if reset
            (when (file-exists-p active) (delete-file active))
          (let* ((choices (or (prettytex-paper--choices root kind)
                              (user-error "No compatible templates for %s" kind)))
                 (name (completing-read (if (equal kind "slides") "Beamer theme: " "Template: ")
                                        choices nil t)))
            (unless (member name choices) (user-error "Choose a compatible template"))
            (make-directory build t)
            (let ((tmp (make-temp-file (expand-file-name "active-template-" build))))
              (unwind-protect
                  (let ((coding-system-for-write 'utf-8-unix))
                    (write-region (concat name "\n") nil tmp nil 'silent)
                    (rename-file tmp active t))
                (when (file-exists-p tmp) (delete-file tmp))))))
        (when (bound-and-true-p prettytex-latex-mode) (prettytex-refresh-preamble))
        (message "Template for %s: %s. Run LaTeXMk to update the PDF"
                 doc (if reset "from TeX" (string-trim (prettytex-paper--text active root))))))))

(provide 'prettytex-paper)
;;; prettytex-paper.el ends here
