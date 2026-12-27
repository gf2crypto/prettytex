;;; migration-test.el --- Check the transition in a fresh Emacs -*- lexical-binding: t; -*-

(require 'ert)
(require 'export-singleton)

(defvar LaTeX-mode-hook)
(defvar prettytex-example-buffers)
(defvar prettytex-example-rules-file)
(defvar prettytex-time-budget)
(defvar prettytex-migration-build-function nil) ; Only set by migration-real.el.

(ert-deftest prettytex-migration-personal-rules ()
  (let ((org-mode-hook nil) (LaTeX-mode-hook nil)
        (prettytex-example-rules-file (make-temp-file "notation-" nil ".el"))
        (rules "(prettytex-register \"\\\\old\" \"Ω\")\n"))
    (unwind-protect
        (progn
          (with-temp-file prettytex-example-rules-file (insert rules))
          (load "examples/init.el" nil t t)
          (prettytex-add-command "\\extra" "α")
          (prettytex-reload-commands prettytex-example-rules-file)
          (should (equal (prettytex--lookup "old") '(literal "Ω")))
          (should (equal (prettytex--lookup "extra") '(literal "α")))
          (should (equal rules (with-temp-buffer
                                 (insert-file-contents prettytex-example-rules-file)
                                 (buffer-string))))
          (with-temp-buffer
            (org-mode)
            (should prettytex-org-mode)
            (should (advice-member-p #'prettytex-org--unfold-block 'org-fold-core-region))
            (fundamental-mode)
            (should-not (advice-member-p #'prettytex-org--unfold-block 'org-fold-core-region)))
          (with-current-buffer (generate-new-buffer " *migration*")
            (org-mode)
            (kill-buffer (current-buffer)))
          (should-not (memq #'prettytex--theme-faces enable-theme-functions))
          (should-not (memq #'prettytex--preview-theme-changed enable-theme-functions)))
      (delete-file prettytex-example-rules-file))))

(defun prettytex-migration-display (needle)
  (jit-lock-fontify-now)
  (save-excursion
    (goto-char 1)
    (search-forward needle)
    (get-char-property (match-beginning 0) 'display)))

(defun prettytex-migration-edit (index)
  (let ((source (buffer-string))
        (expected (if (display-graphic-p) (concat "𝔽" index) (concat "𝔽_{" index "}"))))
    (should (equal (prettytex-migration-display "\\(\\Kbase\\)") expected))
    (goto-char 1)
    (search-forward "\\(\\Kbase")
    (prettytex--move)
    (should-not (get-char-property (1- (point)) 'display))
    (undo-boundary)
    (insert "+1")
    (undo-boundary)
    (goto-char 1)
    (prettytex--move)
    (should (equal (prettytex-migration-display "\\(\\Kbase+1\\)") (concat expected "+1")))
    (undo-only 1)
    (goto-char 1)
    (prettytex--move)
    (should (equal (prettytex-migration-display "\\(\\Kbase\\)") expected))
    (should (equal source (buffer-string)))
    (should-not (buffer-modified-p))))

(defun prettytex-migration-check-local ()
  (dolist (name '(prettytex-org-mode prettytex-latex-mode prettytex-typography-mode
                  prettytex-latex-appearance-mode prettytex-org-appearance-mode
                  prettytex--handlers prettytex--adapter prettytex--backend prettytex--cache
                  prettytex--fold-overlays prettytex--fold-region prettytex--fold-reader
                  prettytex--scroll-timer prettytex--resume-timer prettytex--watch-timer
                  prettytex--watch-handles prettytex--master-timer prettytex--preview-timer
                  prettytex--preview-process prettytex-org--preamble-timer))
    (should-not (and (boundp name) (symbol-value name))))
  (dolist (ov (overlays-in 1 (point-max)))
    (dolist (key '(prettytex-math prettytex-owned prettytex-org-appearance
                   prettytex-structure prettytex-appearance prettytex-fold))
      (should-not (overlay-get ov key))))
  (dolist (var (buffer-local-variables))
    (when (and (consp var) (string-match-p (rx (or "hook" "functions" "predicates") eos)
                                           (symbol-name (car var))))
      (dolist (fn (cdr var))
        (when (and (symbolp fn)
                   (string-match-p (rx bos "prettytex-")
                                   (symbol-name fn)))
          (ert-fail (list (buffer-name) (car var) fn))))))
  (dolist (fn '(prettytex-org--font-lock prettytex-latex--fontified))
    (should-not (advice-function-member-p fn font-lock-fontify-region-function))))

(defun prettytex-migration-check-global ()
  (should (zerop (hash-table-count prettytex--consumers)))
  (should (zerop (hash-table-count prettytex--trusted-builds)))
  (should-not (memq #'prettytex--track-open-file find-file-hook))
  (dolist (group '(prettytex--core-handlers prettytex--preview-handlers
                   prettytex-org--handlers prettytex-latex--handlers
                   prettytex--typography-handlers prettytex--structure-handlers
                   prettytex-org--appearance-handlers))
    (dolist (entry (and (boundp group) (symbol-value group)))
      (let ((target (car entry)) (fn (cadr entry)))
        (if (nth 2 entry)
            (should-not (advice-member-p fn target))
          (should-not (memq fn (default-value target))))))))

(ert-deftest prettytex-migration-session ()
  (skip-unless (locate-library "tex"))
  (let ((org-mode-hook nil) (LaTeX-mode-hook nil)
        (prettytex-time-budget nil))
    (load "examples/try-prettytex.el" nil t t)
    (unwind-protect
        (let* ((buffers prettytex-example-buffers)
               (dir (buffer-local-value 'default-directory (car buffers))))
          (should (= (length buffers) 4))
          (should (advice-member-p #'prettytex-user--template-changed 'my/paper--remember))
          (cl-mapc
           (lambda (buf master index)
             (switch-to-buffer buf)
             (if master
                 (progn
                   (should (and prettytex-latex-mode prettytex-latex-appearance-mode
                                prettytex-typography-mode))
                   (should (eq prettytex-display 'hybrid))
                   (should prettytex-auto-preview)
                   (should-not (prettytex--preview-trusted-p))
                   (should (equal prettytex-current-master (expand-file-name master dir))))
               (should prettytex-org-mode)
               (should-not (bound-and-true-p prettytex-org-appearance-mode))
               (should-not (bound-and-true-p prettytex-typography-mode))
               (should-not prettytex-auto-preview)
               (should (eq prettytex-display 'pretty)))
             (prettytex-select-font-preset 'latex)
             (should (eq prettytex--font-choice 'latex))
             (prettytex-set-display 'hybrid)
             (prettytex-refresh-preamble)
             (redisplay t)
             (prettytex-migration-edit index)
             (should-not prettytex--preview-process))
           buffers '(nil "singleton.tex" "article.tex" "notes.tex") '("q" "q" "q" "2"))
          (should (equal (with-current-buffer (car buffers) (prettytex-singleton-tex))
                         (with-current-buffer (cadr buffers) (buffer-string))))
          (when prettytex-migration-build-function
            (funcall prettytex-migration-build-function dir (nth 2 buffers)))
          (dolist (buf buffers)
            (switch-to-buffer buf)
            (let ((foreign (make-overlay 1 2)) (master TeX-master) (undo buffer-undo-list))
              (prettytex-set-page-color 'black)
              (prettytex-disable)
              (when (eq buf (car buffers))
                (should (advice-member-p #'prettytex-latex--yield 'TeX-fold-make-overlay))
                (should-not (advice-member-p #'prettytex-org--unfold-block 'org-fold-core-region)))
              (should (overlay-buffer foreign))
              (should (eq undo buffer-undo-list))
              (should (equal master TeX-master))
              (should-not face-remapping-alist)
              (should-not (buffer-modified-p))
              (should (verify-visited-file-modtime buf))))
          (prettytex-example-stop)
          (should-not (memq #'prettytex-setup org-mode-hook))
          (should-not (memq #'prettytex-setup LaTeX-mode-hook))
          (dolist (buf (prettytex-example-documents))
            (with-current-buffer buf (prettytex-migration-check-local)))
          (prettytex-migration-check-global))
      (mapc #'kill-buffer (prettytex-example-documents)))))

(provide 'migration-test)
;;; migration-test.el ends here
