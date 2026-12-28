;;; prettytex.el --- Math display for Emacs -*- lexical-binding: t; -*-

;; Package-Requires: ((emacs "29.1") (org "9.6"))
;; Version: 0.3.0

;;; Code:
(require 'prettytex-hybrid)
(require 'prettytex-build)
(autoload 'prettytex-paper-resolve "prettytex-paper")
(add-hook 'prettytex-build-resolvers #'prettytex-paper-resolve 90)
(autoload 'prettytex-org-mode "prettytex-org" nil t)
(autoload 'prettytex-org-appearance-mode "prettytex-org-appearance" nil t)
(autoload 'prettytex-org-toggle-appearance-feature "prettytex-org-appearance" nil t)
(autoload 'prettytex-report-unsupported "prettytex-org-preamble" nil t)
(autoload 'prettytex-scan-preamble "prettytex-org-preamble" nil t)
(autoload 'prettytex-toggle-preamble "prettytex-fold" nil t)
(autoload 'prettytex-toggle-frame "prettytex-beamer" nil t)
(autoload 'prettytex-register-environment "prettytex-environments")
(autoload 'prettytex-register-text-command "prettytex-environments")
(autoload 'prettytex-latex-appearance-mode "prettytex-latex-appearance" nil t)
(autoload 'prettytex-latex-mode "prettytex-latex" nil t)
(autoload 'prettytex-define-font-preset "prettytex-typography" nil nil)
(autoload 'prettytex-create-font-preset "prettytex-typography" nil t)
(autoload 'prettytex-select-font-preset "prettytex-typography" nil t)
(autoload 'prettytex-typography-mode "prettytex-typography" nil t)
(autoload 'prettytex--apply-typography "prettytex-typography")
(autoload 'prettytex-set-text-font "prettytex-typography" nil t)
(autoload 'prettytex-set-heading-font "prettytex-typography" nil t)
(autoload 'prettytex-set-math-font "prettytex-typography" nil t)
(autoload 'prettytex-set-code-font "prettytex-typography" nil t)
(autoload 'prettytex-set-page-color "prettytex-typography" nil t)
(autoload 'prettytex-set-font-size "prettytex-typography" nil t)
(autoload 'prettytex-increase-font-size "prettytex-typography" nil t)
(autoload 'prettytex-decrease-font-size "prettytex-typography" nil t)
(autoload 'prettytex-reset-typography "prettytex-typography" nil t)
(autoload 'prettytex-preview-typography "prettytex-typography" nil t)
(autoload 'prettytex-select-master "prettytex-master" nil t)
(autoload 'prettytex-select-aux-file "prettytex-references" nil t)
(autoload 'prettytex-describe-build "prettytex-master" nil t)
(autoload 'prettytex-doctor "prettytex-doctor" nil t)
(autoload 'prettytex-gallery "prettytex-gallery" nil t)
(autoload 'prettytex-list-statements "prettytex-statements" nil t)
(autoload 'prettytex-goto-proof "prettytex-statements" nil t)
(declare-function prettytex--master-rebuild "prettytex-master" (&optional notified))
(declare-function prettytex-org--refresh-preamble "prettytex-org-auto" ())

;; The typography preset can be applied before the LaTeX markup is loaded.
(defface prettytex-label-face '((t :inherit (shadow fixed-pitch default) :height 0.8))
  "Compact label keys displayed in place of LaTeX label commands."
  :group 'prettytex)

(defcustom prettytex-org-default-display 'pretty
  "Initial math display for Org buffers opened with `prettytex-setup'.
Hybrid requires explicit trust before it can request a preview."
  :group 'prettytex :type '(choice (const hybrid) (const pretty) (const source)))

(defcustom prettytex-latex-default-display 'pretty
  "Initial math display for AUCTeX buffers opened with `prettytex-setup'."
  :group 'prettytex :type '(choice (const pretty) (const hybrid) (const source)))

(defcustom prettytex-org-math-only t
  "Limit PrettyTeX in Org to math by default.
Skip LaTeX tables and algorithms, and do not start typography or
markup automatically.  You can still enable either minor mode by hand.
Set to nil to use the shared setup options in Org as well as AUCTeX."
  :group 'prettytex :type 'boolean)

(defcustom prettytex-setup-typography t
  "Apply size, page color and fonts unless `prettytex-org-math-only' applies."
  :group 'prettytex :type 'boolean)

(defcustom prettytex-setup-appearance '(org latex)
  "Formats in which setup enables markup unless `prettytex-org-math-only' applies."
  :group 'prettytex :type '(set (const org) (const latex)))

(defconst prettytex--org-full-features
  '(blocks stars tags preamble export metadata properties drawers comments emphasis prose)
  "All compatible Org features.  Hidden tags take precedence over muted tags.")

(defconst prettytex--latex-full-features
  '(text headings metadata preamble environments beamer lists references annotations graphics comments directives)
  "All built-in LaTeX markup features.")

(defvar-local prettytex-current-preset 'default
  "Last presentation preset selected in this buffer.
Individual changes do not change the direction of `prettytex-toggle-preset'.")

(defun prettytex--reset-preset ()
  "Release the buffer-local Org settings installed by the edit preset."
  (when (and (eq prettytex-current-preset 'edit) (derived-mode-p 'org-mode))
    (kill-local-variable 'prettytex-org-math-only)
    (kill-local-variable 'prettytex-org-appearance-features))
  (setq prettytex-current-preset 'default))

;;;###autoload
(defun prettytex-disable ()
  "Turn off math, typography and markup in this buffer only."
  (interactive)
  (when (bound-and-true-p prettytex-latex-mode) (prettytex-latex-mode -1))
  (when (bound-and-true-p prettytex-org-mode) (prettytex-org-mode -1))
  (when (bound-and-true-p prettytex-typography-mode) (prettytex-typography-mode -1))
  (when (bound-and-true-p prettytex-org-appearance-mode)
    (prettytex-org-appearance-mode -1))
  (prettytex--reset-preset))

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
  "Apply the configured display in Org or AUCTeX, keeping local typography.
Suitable for `org-mode-hook' and `LaTeX-mode-hook'.  Skip temporary
Org buffers used to expand INCLUDE during export."
  (interactive)
  (let ((orgp (derived-mode-p 'org-mode)))
    (unless (or orgp (derived-mode-p 'LaTeX-mode))
      (user-error "PrettyTeX requires Org or AUCTeX"))
    (unless (and orgp (bound-and-true-p org-export-current-backend))
      (prettytex-set-display (if orgp prettytex-org-default-display
                              prettytex-latex-default-display))
      (unless (and orgp prettytex-org-math-only)
        (when (and prettytex-setup-typography (not (bound-and-true-p prettytex-typography-mode)))
          (prettytex-typography-mode 1))
        (when (memq (if orgp 'org 'latex) prettytex-setup-appearance)
          (if orgp
              (unless (bound-and-true-p prettytex-org-appearance-mode)
                (prettytex-org-appearance-mode 1))
            (unless (bound-and-true-p prettytex-latex-appearance-mode)
              (prettytex-latex-appearance-mode 1))))))))

(defvar prettytex-org-appearance-features)
(defvar prettytex-latex-appearance-features)

;;;###autoload
(defun prettytex-select-preset (preset)
  "Apply PRESET once in this Org or AUCTeX buffer.
‘default’ keeps Org math-only and uses the configured typography in LaTeX.
‘edit’ uses full markup with the latex font families, a white page and
12 point text.  Both presets preserve an active Hybrid display in LaTeX.
Individual display and typography commands remain available."
  (interactive (list (intern (completing-read "Preset: " '("default" "edit") nil t))))
  (unless (memq preset '(default edit)) (user-error "Unknown preset %s" preset))
  (let ((orgp (derived-mode-p 'org-mode))
        (edit (eq preset 'edit)))
    (unless (or orgp (derived-mode-p 'LaTeX-mode))
      (user-error "PrettyTeX requires Org or AUCTeX"))
    (when orgp
      (if edit
          (setq-local prettytex-org-math-only nil
                      prettytex-org-appearance-features (copy-sequence prettytex--org-full-features))
        (when (bound-and-true-p prettytex-org-appearance-mode)
          (prettytex-org-appearance-mode -1))
        (prettytex--reset-preset)
        (unless prettytex-org-math-only (setq-local prettytex-org-math-only t))))
    ;; Changing the Org scope also changes which environments can be
    ;; rendered.  AUCTeX can keep its math and the selected auxiliary file.
    (when (or orgp (not prettytex--adapter) (eq prettytex-display 'source))
      (prettytex-set-display 'pretty))
    (cond
     (orgp (when edit (prettytex-org-appearance-mode 1)))
     ((or (not (bound-and-true-p prettytex-latex-appearance-mode))
          (not (equal prettytex-latex-appearance-features prettytex--latex-full-features)))
      (setq-local prettytex-latex-appearance-features (copy-sequence prettytex--latex-full-features))
      (prettytex-latex-appearance-mode 1)))
    (cond (edit (prettytex--apply-typography 12 'white 'latex))
          ((not orgp) (prettytex--apply-typography nil nil nil))
          ((bound-and-true-p prettytex-typography-mode) (prettytex-reset-typography)))
    (setq prettytex-current-preset preset)))

;;;###autoload
(defun prettytex-toggle-preset ()
  "Switch between the edit and default presets in the current buffer."
  (interactive)
  (prettytex-select-preset (if (eq prettytex-current-preset 'edit) 'default 'edit))
  (message "PrettyTeX: %s" prettytex-current-preset))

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
  "Enable Pretty in Org and AUCTeX without automatic TeX previews.
Use full presentation in AUCTeX and respect `prettytex-org-math-only' in Org.
Call once after loading the notation rules in your init file.  When
called interactively or with CURRENT non-nil, also apply the settings
in the current document.
Leave local typography settings alone."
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
