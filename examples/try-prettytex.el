;;; try-prettytex.el --- Try both adapters in emacs -Q -*- lexical-binding: t; -*-

;; Supply the installed AUCTeX directory with -L.  No package installation,
;; compilation or changes to the original examples.
(require 'tex)
(require 'latex)

(defconst prettytex-example-directory (file-name-directory load-file-name))
(load (expand-file-name "init.el" prettytex-example-directory) nil t t)

(defun prettytex-example-open ()
  "Open four fresh copies and return their buffers in comparison order."
  (let ((parent (expand-file-name "../.checks/" prettytex-example-directory))
        (enable-local-variables :safe)
        (enable-local-eval nil)
        (enable-dir-local-variables nil))
    (make-directory parent t)
    (let* ((work (make-temp-file (expand-file-name "migration-" parent) t))
           (dir (expand-file-name "singleton" work)))
      (copy-directory (expand-file-name "singleton" prettytex-example-directory)
                      dir nil nil t)
      (message "PrettyTeX example: %s" dir)
      (mapcar (lambda (file) (find-file-noselect (expand-file-name file dir)))
              '("singleton.org" "singleton.tex"
                "chapters/general.tex" "chapters/binary.tex")))))

(defvar prettytex-example-buffers (prettytex-example-open))

(defconst prettytex-example-root
  (buffer-local-value 'default-directory (car prettytex-example-buffers)))

(defun prettytex-example-documents ()
  "Include any main files AUCTeX visited on behalf of the two chapters."
  (append prettytex-example-buffers
          (delq nil (mapcar (lambda (file)
                              (get-file-buffer (expand-file-name file prettytex-example-root)))
                            '("article.tex" "notes.tex")))))

(defun prettytex-example-stop ()
  "Detach the example setup and restore its documents, keeping edits."
  (interactive)
  (remove-hook 'org-mode-hook #'prettytex-setup)
  (remove-hook 'LaTeX-mode-hook #'prettytex-setup)
  (advice-remove 'org-mode #'prettytex--org-pretty-startup)
  (dolist (buf (prettytex-example-documents))
    (when (buffer-live-p buf) (with-current-buffer buf (prettytex-disable)))))

(switch-to-buffer (car prettytex-example-buffers))

;;; try-prettytex.el ends here
