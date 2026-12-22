;;; prettytex-build.el --- Per-master LaTeX build settings -*- lexical-binding: t; -*-

;;; Commentary:
;; Resolvers are installed by the user or package.  Never evaluate a
;; project's build script or load a Lisp file from a document directory.

;;; Code:
(require 'cl-lib)
(require 'subr-x)

(cl-defstruct prettytex-build
  "Search and output settings for one main file.
DIRECTORY is the working directory, ROOT bounds build outputs.  Both
default to the master directory.  AUX-DIR and BIB-DIRECTORY are relative
to DIRECTORY.  The latter locates the database for citation freshness.
TEXINPUTS is a search path string, defaulting to the buffer environment.
WATCH lists paths selecting this build.  INPUTS lists source paths that
also affect the freshness of its numbers.  OVERRIDES maps literal input
names (including extensions) or recognized control words (with their
backslash) to local files or (SOURCE . TEXT) pairs
for generated fragments.  Return a fresh object from each resolver."
  master name directory root aux-dir bib-directory jobname engine texinputs
  watch inputs overrides problem
  ;; Prepared when visiting the master.  Never shared between buffers.
  directories recorded)

(defvar-local prettytex-current-build nil
  "Resolved settings for this buffer's unique LaTeX master, or nil.")

(defcustom prettytex-build-resolvers nil
  "Functions called with an absolute main file name, in order.
Return a fresh `prettytex-build' for a recognized project or nil to
try the next function.  These functions run while opening a document.
Only install trusted functions.  They should read data without executing
code from the project or changing the buffer."
  :type 'hook :group 'prettytex)
(put 'prettytex-build-resolvers 'risky-local-variable t)

(defun prettytex--build-directory (name base)
  (let ((path (file-name-as-directory (expand-file-name (or name ".") base))))
    (when (file-remote-p path) (error "Remote TeX directory: %s" path))
    path))

(defun prettytex--build-resolve (master &optional working-directory)
  "Normalize the first matching description of MASTER, or use defaults.
WORKING-DIRECTORY alone describes a TeX header without a .tex master."
  (let* ((home (if master (file-name-directory master) working-directory))
         (build (or (and master (run-hook-with-args-until-success
                                 'prettytex-build-resolvers master))
                    (make-prettytex-build)))
         (dir (prettytex--build-directory (prettytex-build-directory build) home))
         (root (prettytex--build-directory (prettytex-build-root build) home))
         (aux (prettytex-build-aux-dir build))
         (job (or (prettytex-build-jobname build) (and master (file-name-base master)))))
    (when (and job (or (string-empty-p job) (string-match-p "[/\\\\:\n\0]" job)))
      (error "Invalid TeX job name"))
    (setf (prettytex-build-master build) master
          (prettytex-build-directory build) dir
          (prettytex-build-root build) root
          (prettytex-build-aux-dir build) (and aux (prettytex--build-directory aux dir))
          (prettytex-build-bib-directory build)
          (prettytex--build-directory (prettytex-build-bib-directory build) dir)
          (prettytex-build-jobname build) job
          (prettytex-build-inputs build)
          (mapcar (lambda (path) (expand-file-name path dir)) (prettytex-build-inputs build))
          (prettytex-build-watch build)
          (mapcar (lambda (path) (expand-file-name path dir)) (prettytex-build-watch build))
          (prettytex-build-texinputs build)
          (or (prettytex-build-texinputs build) (getenv "TEXINPUTS") ""))
    build))

(defun prettytex--build-root (master)
  (or (and prettytex-current-build (prettytex-build-root prettytex-current-build))
      (file-name-directory master)))

(defun prettytex--read-recorder (build aux watch &optional parent-source)
  "Read BUILD's local recorder for AUX if available.  Register it with WATCH.
If PARENT-SOURCE is given, verify its external base class as well."
  (condition-case nil
      (prettytex--recorder-inputs build aux watch parent-source)
    ;; A concurrent latexmk can replace the recorder during this read.
    (file-error nil)))

(defun prettytex--recorded-parent-p (source dir root)
  "Check for one external class immediately after SOURCE in this recorder.
Ignore consecutive duplicate INPUT lines.  Never visit the external file."
  (save-excursion
    (goto-char (point-min))
    (let (last external)
      (catch 'invalid
        (while (re-search-forward (rx bol "INPUT " (group (+ nonl) ".cls") eol) nil t)
          (let ((name (match-string 1)))
            (unless (string-match-p (rx bos (+ (or alnum (any " _./-"))) eos) name)
              (throw 'invalid nil))
            (let ((path (expand-file-name name dir)))
              (unless (equal last path)
                (when external (throw 'invalid nil))
                (unless (string-prefix-p root path)
                  (unless (and (file-name-absolute-p name) (equal last source))
                    (throw 'invalid nil))
                  (setq external t))
                (setq last path)))))
        external))))

(defun prettytex--recorder-inputs (build aux watch &optional parent-source)
  "Return local absolute inputs only for a recorder matching BUILD and AUX.
Check the working directory, main input and exact AUX output.  A recorder
is data, never an instruction to follow an arbitrary path."
  (let* ((dir (prettytex-build-directory build))
         (root (prettytex-build-root build))
         (fls (concat (file-name-sans-extension aux) ".fls"))
         (limit (* 1024 1024))
         (case-fold-search nil)
         paths output)
    (funcall watch fls)
    (when (and (file-regular-p fls) (not (file-symlink-p fls))
               (file-in-directory-p fls root)
               (when-let* ((attrs (file-attributes fls)))
                 (<= (file-attribute-size attrs) limit)))
      (with-temp-buffer
        (let ((format-alist nil) (after-insert-file-functions nil)
              (coding-system-for-read 'utf-8) (file-name-handler-alist nil))
          (insert-file-contents fls nil 0 limit))
        (when (and (looking-at (rx "PWD " (group (+ nonl)) eol))
                   (equal (file-name-as-directory (match-string 1)) dir))
          (while (re-search-forward
                  (rx bol (group (or "INPUT" "OUTPUT")) " "
                      (group (+ (or alnum (any " _./-"))) "."
                             (or "tex" "sty" "cls" "tikz" "aux")) eol) nil t)
            (let* ((kind (match-string 1)) (name (match-string 2))
                   (path (expand-file-name name dir)))
              (when (string-prefix-p root path)
                (if (equal kind "OUTPUT")
                    (when (equal path aux) (setq output t))
                  (unless (string-suffix-p ".aux" path) (push path paths))))))
          (setq paths (delete-dups paths))
          (when (and output (member (prettytex-build-master build) paths)
                     (<= (length paths) 256)
                     (or (not parent-source)
                         (prettytex--recorded-parent-p parent-source dir root))
                     (cl-every (lambda (path) (file-in-directory-p path root)) paths))
            paths))))))

(defun prettytex--build-description (build)
  (when build
    (format "Build: %s\nWorking directory: %s\nOutput root: %s\nJob name: %s\nTEXINPUTS: %s\n%s%s%s%s"
            (or (prettytex-build-name build) "default")
            (prettytex-build-directory build) (prettytex-build-root build)
            (prettytex-build-jobname build) (prettytex-build-texinputs build)
            (if-let* ((dir (prettytex-build-aux-dir build))) (format "AUX directory: %s\n" dir) "")
            (if-let* ((engine (prettytex-build-engine build))) (format "Engine: %s\n" engine) "")
            (if-let* ((paths (prettytex-build-recorded build)))
                (format "Recorder: %d verified local inputs\n" (length paths)) "")
            (if-let* ((parts (prettytex-build-overrides build)))
                (format "Source substitutions: %s\n" (mapconcat #'car parts ", ")) ""))))

(provide 'prettytex-build)
;;; prettytex-build.el ends here
