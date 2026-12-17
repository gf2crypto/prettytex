;;; prettytex.el --- Math display for Emacs -*- lexical-binding: t; -*-

;; Package-Requires: ((emacs "29.1") (org "9.6"))
;; Version: 0.3.0

;;; Code:
(require 'prettytex-hybrid)
(autoload 'prettytex-org-mode "prettytex-org" nil t)
(autoload 'prettytex-org-appearance-mode "prettytex-org-appearance" nil t)
(autoload 'prettytex-org-toggle-appearance-feature "prettytex-org-appearance" nil t)
(autoload 'prettytex-report-unsupported "prettytex-org-preamble" nil t)
(autoload 'prettytex-scan-preamble "prettytex-org-preamble" nil t)
(autoload 'prettytex-toggle-preamble "prettytex-fold" nil t)
(autoload 'prettytex-register-environment "prettytex-environments")
(autoload 'prettytex-register-text-command "prettytex-environments")
(autoload 'prettytex-latex-appearance-mode "prettytex-latex-appearance" nil t)
(autoload 'prettytex-latex-mode "prettytex-latex" nil t)
(autoload 'prettytex-define-profile "prettytex-typography" nil nil)
(autoload 'prettytex-define-font-preset "prettytex-typography" nil nil)
(autoload 'prettytex-create-font-preset "prettytex-typography" nil t)
(autoload 'prettytex-select-font-preset "prettytex-typography" nil t)
(autoload 'prettytex-typography-mode "prettytex-typography" nil t)
(autoload 'prettytex-select-profile "prettytex-typography" nil t)
(autoload 'prettytex-toggle-reading "prettytex-typography" nil t)
(autoload 'prettytex-create-profile "prettytex-typography" nil t)
(autoload 'prettytex-edit-profile "prettytex-typography" nil t)
(autoload 'prettytex-save-profile "prettytex-typography" nil t)
(autoload 'prettytex-load-profile "prettytex-typography" nil t)
(autoload 'prettytex-set-text-font "prettytex-typography" nil t)
(autoload 'prettytex-set-heading-font "prettytex-typography" nil t)
(autoload 'prettytex-set-math-font "prettytex-typography" nil t)
(autoload 'prettytex-set-code-font "prettytex-typography" nil t)
(autoload 'prettytex-set-font-size "prettytex-typography" nil t)
(autoload 'prettytex-increase-font-size "prettytex-typography" nil t)
(autoload 'prettytex-decrease-font-size "prettytex-typography" nil t)
(autoload 'prettytex-reset-typography "prettytex-typography" nil t)
(autoload 'prettytex-preview-typography "prettytex-typography" nil t)
(autoload 'prettytex-select-master "prettytex-master" nil t)
(autoload 'prettytex-select-aux-file "prettytex-references" nil t)
(autoload 'prettytex-describe-build "prettytex-master" nil t)
(declare-function prettytex--master-rebuild "prettytex-master" ())
(declare-function prettytex-org--refresh-preamble "prettytex-org-auto" ())

(defcustom prettytex-org-default-display 'pretty
  "Initial math display for Org buffers opened with `prettytex-setup'.
Hybrid requires explicit trust before it can request a preview."
  :group 'prettytex :type '(choice (const hybrid) (const pretty) (const source)))

(defcustom prettytex-latex-default-display 'pretty
  "Initial math display for AUCTeX buffers opened with `prettytex-setup'."
  :group 'prettytex :type '(choice (const pretty) (const hybrid) (const source)))

(defcustom prettytex-default-profile 'minimal
  "Initial typography profile for `prettytex-setup'.  Nil leaves typography off."
  :group 'prettytex :type '(choice (const nil) (const minimal) (const classic)
                                  (const paper) (const book) (const reading) symbol))

(defcustom prettytex-setup-appearance '(org latex)
  "Formats in which `prettytex-setup' also enables markup display."
  :group 'prettytex :type '(set (const org) (const latex)))

(defconst prettytex--org-full-features
  '(blocks stars tags preamble export metadata properties drawers comments emphasis prose)
  "All compatible Org features.  Hidden tags take precedence over muted tags.")

(defconst prettytex--latex-full-features
  '(text headings metadata preamble environments lists references annotations graphics comments directives)
  "All built-in LaTeX markup features.")

;;;###autoload
(defun prettytex-disable ()
  "Turn off math, typography and markup in this buffer only."
  (interactive)
  (when (bound-and-true-p prettytex-latex-mode) (prettytex-latex-mode -1))
  (when (bound-and-true-p prettytex-org-mode) (prettytex-org-mode -1))
  ;; Leaving Reading can restore a previously active Org appearance mode.
  (when (bound-and-true-p prettytex-typography-mode) (prettytex-typography-mode -1))
  (when (bound-and-true-p prettytex-org-appearance-mode)
    (prettytex-org-appearance-mode -1)))

;;;###autoload
(defun prettytex-refresh-preamble ()
  "Refresh this buffer's dependencies and effective definitions now."
  (interactive)
  (cond ((bound-and-true-p prettytex-latex-mode) (prettytex--master-rebuild))
        ((bound-and-true-p prettytex-org-mode) (prettytex-org--refresh-preamble))
        (t (user-error "Enable PrettyTeX in this buffer first"))))

;;;###autoload
(defun prettytex-set-display (mode)
  "Select MODE, either ‘source’, ‘pretty’ or ‘hybrid’, in this buffer.
Pretty and Hybrid render the same formulas as text.  For the rest,
Pretty keeps the source.  Hybrid can request a preview for a trusted build."
  (interactive (list (intern (completing-read "Math: " '("source" "pretty" "hybrid") nil t))))
  (unless (memq mode '(pretty source hybrid)) (user-error "Unknown display %s" mode))
  (unless (or prettytex--adapter (derived-mode-p 'org-mode 'LaTeX-mode))
    (user-error "No PrettyTeX adapter for %s" major-mode))
  (setq prettytex-display mode)
  (cond (prettytex--adapter (prettytex--refresh))
        ((derived-mode-p 'org-mode) (prettytex-org-mode 1))
        (t (prettytex-latex-mode 1))))

;;;###autoload
(defun prettytex-setup ()
  "Apply the configured display in Org or AUCTeX, keeping an active profile.
Suitable for `org-mode-hook' and `LaTeX-mode-hook'.  Skip temporary
Org buffers used to expand INCLUDE during export."
  (interactive)
  (let ((orgp (derived-mode-p 'org-mode)))
    (unless (or orgp (derived-mode-p 'LaTeX-mode))
      (user-error "PrettyTeX requires Org or AUCTeX"))
    (unless (and orgp (bound-and-true-p org-export-current-backend))
      (prettytex-set-display (if orgp prettytex-org-default-display
                              prettytex-latex-default-display))
      (when (and prettytex-default-profile (not (bound-and-true-p prettytex-typography-mode)))
        (prettytex-select-profile prettytex-default-profile))
      (cond ((and orgp (memq 'org prettytex-setup-appearance)
                  (not (bound-and-true-p prettytex-org-appearance-mode)))
             (prettytex-org-appearance-mode 1))
            ((and (not orgp) (memq 'latex prettytex-setup-appearance)
                  (not (bound-and-true-p prettytex-latex-appearance-mode)))
             (prettytex-latex-appearance-mode 1))))))

(defvar org-startup-options)
(defvar org-startup-with-latex-preview)

(defun prettytex--org-pretty-startup (start &rest args)
  "Keep Org from starting TeX before its mode hook can enable Pretty.
Only shadow the startup option while entering Org.  Manual previews
and export commands are independent of this setting."
  (if (and (memq #'prettytex-setup (default-value 'org-mode-hook))
           (eq prettytex-org-default-display 'pretty)
           (not prettytex-auto-preview))
      (let ((org-startup-with-latex-preview nil)
            (org-startup-options
             (cons '("latexpreview" org-startup-with-latex-preview nil)
                   org-startup-options)))
        (apply start args))
    (apply start args)))

;;;###autoload
(defun prettytex-enable-full-pretty (&optional current)
  "Enable full Pretty in Org and AUCTeX without automatic TeX previews.
Call once after loading the notation rules in your init file.  When
called interactively or with CURRENT non-nil, also apply the settings
in the current document.
Keep the user's typography profile independent of the display mode."
  (interactive (list t))
  (setq-default prettytex-org-default-display 'pretty
                prettytex-latex-default-display 'pretty
                prettytex-auto-preview nil
                prettytex-setup-appearance '(org latex)
                prettytex-org-appearance-features (copy-sequence prettytex--org-full-features)
                prettytex-latex-appearance-features (copy-sequence prettytex--latex-full-features)
                prettytex-block-start 'label
                prettytex-block-end 'hide
                prettytex-block-border t
                prettytex-show-previous-numbers t
                prettytex-org-auto-preamble t)
  (add-hook 'org-mode-hook #'prettytex-setup 90)
  (add-hook 'LaTeX-mode-hook #'prettytex-setup 90)
  (with-eval-after-load 'org
    (advice-add 'org-mode :around #'prettytex--org-pretty-startup))
  (when (and current (not (bound-and-true-p org-export-current-backend))
             (derived-mode-p 'org-mode 'LaTeX-mode))
    ;; Reinstall the appearance hooks even when a partial setup was active.
    (when (bound-and-true-p prettytex-org-appearance-mode)
      (prettytex-org-appearance-mode -1))
    (when (bound-and-true-p prettytex-latex-appearance-mode)
      (prettytex-latex-appearance-mode -1))
    (kill-local-variable 'prettytex-auto-preview)
    (kill-local-variable 'prettytex-setup-appearance)
    (mapc #'kill-local-variable
          (if (derived-mode-p 'org-mode)
              '(prettytex-org-default-display prettytex-org-appearance-features
                prettytex-block-start prettytex-block-end prettytex-block-border
                prettytex-org-auto-preamble)
            '(prettytex-latex-default-display prettytex-latex-appearance-features
              prettytex-show-previous-numbers)))
    (prettytex-setup)))

(provide 'prettytex)
;;; prettytex.el ends here
