;;; org-pretty-math-typography.el --- Local Org typography -*- lexical-binding: t; -*-

;;; Commentary:
;; Profiles are plain property lists.  A buffer owns its face remapping
;; cookies and saved local variables independently of the math mode.

;;; Code:
(require 'org-pretty-math)
(require 'color)
(require 'face-remap)
(require 'seq)
(declare-function olivetti-set-buffer-windows "olivetti")
(declare-function org-pretty-math-appearance-mode "org-pretty-math-appearance" (&optional arg))
(defvar org-pretty-math-appearance-mode)

(defgroup org-pretty-math-typography nil
  "Optional local typography for Org buffers."
  :group 'org-pretty-math)

(defcustom org-pretty-math-color-mode 'inherit
  "Use theme faces, custom face attributes, or one foreground for math."
  :type '(choice (const inherit) (const custom) (const monochrome)))
(defcustom org-pretty-math-custom-faces nil
  "Face and attribute pairs to apply in custom color mode."
  :type '(alist :key-type face :value-type plist))
(defcustom org-pretty-math-light-profiles '(paper book)
  "Profiles that use a white page when the frame has a dark background.
Set to nil to keep the theme everywhere.  Reselect the profile to apply."
  :type '(repeat symbol))

(defface org-pretty-math-metadata-face '((t :inherit shadow))
  "Org metadata and technical directives.")
(defface org-pretty-math-source-face '((t nil))
  "Unrendered LaTeX fragments.")
(defface org-pretty-math-code-face '((t nil)) "Program source text.")
(defface org-pretty-math-table-face '((t nil)) "Table cells.")
(defface org-pretty-math-tag-face '((t nil)) "Headline tags.")

(defconst org-pretty-math--builtin-profiles
  '((minimal)
    (classic :text-font "Victor Mono" :math-font "STIX Two Math"
             :code-font "Victor Mono"
             ;; Match the taller lowercase letters of Victor Mono.
             :faces ((org-pretty-math-symbol-face :height 1.25)))
    (paper :text-font "STIX Two Text"
           :heading-font "Inter" :heading-weights (bold semi-bold)
           :heading-heights (1.24 1.14 1.06 1.0)
           :math-font "STIX Two Math" :math-variable-font "STIX Two Text"
           :operator-font "STIX Two Text" :code-font "Victor Mono" :code-height 0.88
           :script-scale 0.79 :script-minimum 0.65 :line-spacing 0.15 :body-width 85
           :relation-space " " :muted t)
    (book :text-font "STIX Two Text" :text-height 1.12
          :heading-font "STIX Two Text" :heading-heights (1.42 1.25 1.12 1.05)
          :math-font "STIX Two Math" :math-variable-font "STIX Two Text"
          :operator-font "STIX Two Text" :code-font "Victor Mono" :code-height 0.82
          :script-scale 0.8 :script-minimum 0.67 :line-spacing 0.23 :body-width 74
          :relation-space " " :muted t)
    (reading :text-font "STIX Two Text" :text-height 1.15
             :heading-font "STIX Two Text" :heading-weights (bold) :heading-base default
             :heading-heights (1.24 1.12 1.04 1.0)
             :math-font "STIX Two Math" :math-variable-font "STIX Two Text"
             :operator-font "STIX Two Text" :code-font "Victor Mono" :code-height 0.84
             :script-scale 0.8 :script-minimum 0.67 :line-spacing 0.16 :body-width 64
             :relation-space " " :muted t :line-numbers nil :wrap t
             :appearance-features (blocks stars tags emphasis preamble export metadata prose)
             :faces ((default :weight normal)
                     (org-document-title :inherit default :weight bold :height 1.45)
                     (org-document-info :inherit shadow :height 0.94)
                     (org-link :underline nil))))
  "Default typography profiles before user customizations.")

(defvar org-pretty-math-profiles (copy-tree org-pretty-math--builtin-profiles)
  "Named typography profiles.  Use ‘org-pretty-math-define-profile’ to extend.")

(defvar-local org-pretty-math-profile 'minimal)
(defvar-local org-pretty-math--settings nil)
(defvar-local org-pretty-math--cookies nil)
(defvar-local org-pretty-math--locals nil)
(defvar-local org-pretty-math--appearance-was-on nil)
(defvar-local org-pretty-math--before-reading nil)
(defvar org-pretty-math-typography-mode)
(defconst org-pretty-math--demo-file
  (expand-file-name "examples/typography-demo.org"
                    (file-name-directory (or load-file-name buffer-file-name))))
(defconst org-pretty-math--math-faces
  '(org-pretty-math-symbol-face org-pretty-math-variable-face
    org-pretty-math-operator-face org-pretty-math-number-face
    org-pretty-math-script-face))

(defun org-pretty-math-define-profile (name &rest props)
  "Define profile NAME from PROPS without changing any buffer.
For :text-height and :code-height, floats are relative factors and
integers are absolute heights in tenths of a point, as in Emacs faces."
  (unless (and name (symbolp name) (plistp props))
    (user-error "Expected a name and a property list"))
  (dolist (key '(:math-scale :script-scale :script-minimum :text-height :code-height))
    (when-let* ((value (plist-get props key)))
      (unless (and (numberp value) (> value 0))
        (user-error "%s must be positive" key))))
  (setf (alist-get name org-pretty-math-profiles) (copy-tree props))
  name)

(defun org-pretty-math--bind (symbol value)
  (push (list symbol (local-variable-p symbol) (and (boundp symbol) (symbol-value symbol)))
        org-pretty-math--locals)
  (set (make-local-variable symbol) value))

(defun org-pretty-math--remap (face &rest specs)
  (setq specs (delq nil specs))
  (when (and (facep face) specs)
    (push (apply #'face-remap-add-relative face specs)
          org-pretty-math--cookies)))

(defun org-pretty-math--width-update ()
  (when (and (bound-and-true-p olivetti-mode) (fboundp 'olivetti-set-buffer-windows))
    (olivetti-set-buffer-windows)))

(defun org-pretty-math--restore ()
  (setq org-pretty-math--page-foreground nil)
  (mapc #'face-remap-remove-relative org-pretty-math--cookies)
  (dolist (entry org-pretty-math--locals)
    (if (cadr entry) (set (car entry) (nth 2 entry))
      (kill-local-variable (car entry))))
  (when (assq 'olivetti-body-width org-pretty-math--locals)
    (org-pretty-math--width-update))
  (when (assq 'org-pretty-math-appearance-features org-pretty-math--locals)
    (org-pretty-math-appearance-mode (if org-pretty-math--appearance-was-on 1 -1)))
  (setq org-pretty-math--cookies nil org-pretty-math--locals nil))

(defun org-pretty-math--font (family sample)
  "Resolve FAMILY for SAMPLE, falling back to the frame's default family.
Leave unspecified families alone, including those in the Minimal profile."
  (when (and (display-graphic-p) family)
    (let ((font (ignore-errors
                  (when-let* ((entity (find-font (font-spec :family family))))
                    (open-font entity 18)))))
      (list :family
            (if (and font (cl-every (lambda (c) (font-has-char-p font c)) sample))
                family
              (face-attribute 'default :family nil t))))))

(defun org-pretty-math--remap-spec (spec)
  "Apply a user face SPEC without storing fallback values in the profile."
  (let* ((attrs (cdr spec))
         (family (plist-get attrs :family)))
    (when (and (stringp family) (display-graphic-p))
      (setq attrs (plist-put (copy-sequence attrs) :family
                             (plist-get (org-pretty-math--font family "") :family))))
    (org-pretty-math--remap (car spec) attrs)))

(defun org-pretty-math--page-color (color lightness)
  "Keep COLOR's hue but limit saturation and set HSL LIGHTNESS."
  (when-let* ((rgb (and (stringp color) (color-name-to-rgb color)))
              (hsl (apply #'color-rgb-to-hsl rgb)))
    (apply #'color-rgb-to-hex
           (color-hsl-to-rgb (car hsl) (min 0.65 (cadr hsl)) lightness))))

(defun org-pretty-math--light-page ()
  "Make the document light without enabling a frame-wide theme."
  (let* ((win (get-buffer-window nil t))
         (frame (if win (window-frame win) (selected-frame))))
    (setq org-pretty-math--page-foreground
          (and (memq org-pretty-math-profile org-pretty-math-light-profiles)
               (display-graphic-p frame)
               (eq (frame-parameter frame 'background-mode) 'dark)
               (or (org-pretty-math--page-color (face-background 'default frame t) 0.12)
                   "black")))
    (when-let* ((ink org-pretty-math--page-foreground)
                (muted (org-pretty-math--page-color ink 0.40))
                (tint (org-pretty-math--page-color ink 0.96)))
      (org-pretty-math--remap 'default (list :background "white" :foreground ink))
      (org-pretty-math--remap 'org-hide '(:foreground "white"))
      (dolist (face '(fringe olivetti-fringe line-number line-number-current-line
                      org-block-begin-line org-block-end-line))
        (org-pretty-math--remap face (list :background "white" :foreground muted)))
      (dolist (face '(hl-line org-block org-modern-tag org-modern-done org-modern-date-active))
        (org-pretty-math--remap face (list :background tint :foreground ink)))
      (dolist (face '(shadow org-meta-line org-document-info-keyword org-tag
                      org-special-keyword org-drawer org-property-value
                      font-lock-comment-face font-lock-comment-delimiter-face))
        (org-pretty-math--remap face (list :foreground muted)))
      (dolist (face '(org-document-title org-document-info org-level-1 org-level-2
                      org-level-3 org-level-4 org-level-5 org-level-6 org-level-7 org-level-8
                      org-link org-table org-code org-verbatim org-latex-and-related
                      org-formula org-date org-todo org-done org-footnote org-cite
                      link success warning error font-lock-keyword-face font-lock-type-face
                      font-lock-function-name-face font-lock-constant-face font-lock-string-face
                      font-lock-variable-name-face font-lock-builtin-face font-lock-doc-face))
        (when (facep face)
          (let ((color (face-foreground face frame t)))
            (org-pretty-math--remap
             face (list :foreground (or (org-pretty-math--page-color color 0.30) ink)))))))))

(defun org-pretty-math--faces (settings)
  (let* ((body (org-pretty-math--font (plist-get settings :text-font) "AaЯёж"))
         (title (org-pretty-math--font (plist-get settings :heading-font) "AaЯёж"))
         (levels (plist-get settings :heading-heights))
         (weights (plist-get settings :heading-weights))
         (math (org-pretty-math--font (plist-get settings :math-font) "α∈𝔽𝒙𝜶"))
         (variables (org-pretty-math--font (plist-get settings :math-variable-font) "Ax"))
         (operators (org-pretty-math--font (plist-get settings :operator-font) "log"))
         (mono (org-pretty-math--font (plist-get settings :code-font) "AaЯёж"))
         (height (plist-get settings :text-height))
         (small (plist-get settings :code-height))
         (muted (plist-get settings :muted)))
    (org-pretty-math--remap 'default body (and height (list :height height)))
    (dotimes (index 8)
      (let ((scale (or (nth index levels) (car (last levels))))
            (weight (or (nth index weights) (car (last weights)))))
        (org-pretty-math--remap (intern (format "org-level-%d" (1+ index)))
                                title (and scale (list :height scale))
                                (and weight (list :weight weight))
                                (when-let* ((base (plist-get settings :heading-base)))
                                  (list :inherit base)))))
    (org-pretty-math--remap 'org-pretty-math-symbol-face math)
    (org-pretty-math--remap 'org-pretty-math-variable-face variables)
    (org-pretty-math--remap 'org-pretty-math-operator-face operators)
    (org-pretty-math--remap 'org-pretty-math-number-face operators)
    (when settings
      (dolist (pair '((org-code . org-pretty-math-code-face)
                      (org-verbatim . org-pretty-math-code-face)
                      (org-block . org-pretty-math-code-face)
                      (org-latex-and-related . org-pretty-math-source-face)
                      (org-table . org-pretty-math-table-face)
                      (org-tag . org-pretty-math-tag-face)
                      (org-meta-line . org-pretty-math-metadata-face)
                      (org-block-begin-line . org-pretty-math-metadata-face)
                      (org-block-end-line . org-pretty-math-metadata-face)))
        (org-pretty-math--remap
         (car pair) (and (or muted (not (eq (cdr pair) 'org-pretty-math-metadata-face)))
                         (cdr pair))
         (and muted (eq (car pair) 'org-tag) 'shadow)
         mono (and small (list :height small)))))
    (org-pretty-math--light-page)
    (pcase org-pretty-math-color-mode
      ('monochrome
       (dolist (face org-pretty-math--math-faces)
         (org-pretty-math--remap face (list :foreground (or org-pretty-math--page-foreground
                                                            (face-foreground 'default nil t))))))
      ('custom
       (dolist (spec org-pretty-math-custom-faces)
         (org-pretty-math--remap-spec spec))))
    (dolist (spec (plist-get settings :faces))
      (org-pretty-math--remap-spec spec))))

(defun org-pretty-math--apply-typography (settings)
  (let ((previous-script org-pretty-math-mathscr-font)
        (previous-ink org-pretty-math--page-foreground))
    (org-pretty-math--install-typography settings)
    (when org-pretty-math-mode
      (prettytex--refresh (and (equal previous-script org-pretty-math-mathscr-font)
                                     (equal previous-ink org-pretty-math--page-foreground))))))

(defun org-pretty-math--install-typography (settings)
  (org-pretty-math--restore)
  (setq org-pretty-math--settings (copy-tree settings))
  (dolist (pair '((:line-spacing . line-spacing)
                  (:line-numbers . display-line-numbers)
                  (:math-scale . org-pretty-math-scale)
                  (:mathscr-font . org-pretty-math-mathscr-font)
                  (:script-scale . org-pretty-math-script-scale)
                  (:script-minimum . org-pretty-math-script-minimum)
                  (:superscript-raise . org-pretty-math-superscript-raise)
                  (:subscript-lower . org-pretty-math-subscript-lower)
                  (:relation-space . org-pretty-math-relation-space)
                  (:color-mode . org-pretty-math-color-mode)))
    (when (plist-member settings (car pair))
      (org-pretty-math--bind (cdr pair) (plist-get settings (car pair)))))
  (when (plist-get settings :wrap)
    (org-pretty-math--bind 'word-wrap t)
    (org-pretty-math--bind 'truncate-lines nil))
  (when (plist-member settings :appearance-features)
    (require 'org-pretty-math-appearance)
    (setq org-pretty-math--appearance-was-on org-pretty-math-appearance-mode)
    (org-pretty-math--bind 'org-pretty-math-appearance-features
                           (copy-sequence (plist-get settings :appearance-features)))
    (org-pretty-math-appearance-mode 1))
  (org-pretty-math--faces settings)
  (when (and (plist-get settings :body-width) (bound-and-true-p olivetti-mode))
    (org-pretty-math--bind 'olivetti-body-width (plist-get settings :body-width))
    (org-pretty-math--width-update)))

(defun org-pretty-math--theme-faces (&rest _)
  ;; Both the fallback family and monochrome foreground can change.
  (dolist (buf (buffer-list))
    (with-current-buffer buf
      (when org-pretty-math-typography-mode
        (mapc #'face-remap-remove-relative org-pretty-math--cookies)
        (setq org-pretty-math--cookies nil)
        (org-pretty-math--faces org-pretty-math--settings)))))

(defun org-pretty-math--typography-off ()
  (remove-hook 'change-major-mode-hook #'org-pretty-math--typography-off t)
  ;; During a major mode change both minor modes are going away.
  (when org-pretty-math-typography-mode
    (setq org-pretty-math--appearance-was-on nil))
  (org-pretty-math--restore)
  (setq org-pretty-math--settings nil org-pretty-math-profile 'minimal
        org-pretty-math--before-reading nil)
  (when org-pretty-math-mode (prettytex--refresh)))

;;;###autoload
(define-minor-mode org-pretty-math-typography-mode
  "Use an independent, reversible visual profile in the current Org buffer."
  :lighter nil
  (if (not org-pretty-math-typography-mode)
      (org-pretty-math--typography-off)
    (unless (derived-mode-p 'org-mode)
      (setq org-pretty-math-typography-mode nil)
      (user-error "This mode requires Org"))
    (add-hook 'change-major-mode-hook #'org-pretty-math--typography-off nil t)
    (org-pretty-math--apply-typography
     (alist-get org-pretty-math-profile org-pretty-math-profiles))))

(defun org-pretty-math--read-profile ()
  (intern (completing-read "Profile: " org-pretty-math-profiles nil t)))

;;;###autoload
(defun org-pretty-math-select-profile (name)
  "Apply NAME locally.  Only working profiles specify display and notation."
  (interactive (list (org-pretty-math--read-profile)))
  (unless (assq name org-pretty-math-profiles) (user-error "Unknown profile %s" name))
  (unless (eq name org-pretty-math-profile)
    (setq org-pretty-math--before-reading
          (when (and (eq name 'reading) org-pretty-math-typography-mode)
            (cons org-pretty-math-profile org-pretty-math--settings))))
  (setq org-pretty-math-profile name)
  (org-pretty-math-typography-mode 1)
  (when (plist-member org-pretty-math--settings :preamble)
    (org-pretty-math-select-preamble (plist-get org-pretty-math--settings :preamble)))
  (when-let* ((mode (plist-get org-pretty-math--settings :display)))
    (org-pretty-math-set-display mode)))

;;;###autoload
(defun org-pretty-math-toggle-reading ()
  "Switch between Reading and the previous local typography settings."
  (interactive)
  (cond
   ((not (eq org-pretty-math-profile 'reading))
    (org-pretty-math-select-profile 'reading))
   (org-pretty-math--before-reading
    (let ((saved org-pretty-math--before-reading))
      (setq org-pretty-math-profile (car saved)
            org-pretty-math--before-reading nil)
      (org-pretty-math--apply-typography (cdr saved))))
   (t (org-pretty-math-reset-typography))))

(defun org-pretty-math-create-profile (name &optional working)
  "Copy settings to NAME.  With WORKING include notation and display."
  (interactive (list (intern (read-string "New profile name: ")) current-prefix-arg))
  (when (assq name org-pretty-math-profiles) (user-error "Profile already exists"))
  (let ((props (copy-tree org-pretty-math--settings)))
    (dolist (key '(:preamble :display)) (cl-remf props key))
    (when working
      (setq props (append props (list :preamble (or org-pretty-math-preamble-profile
                                                   (unless prettytex--manual-default 'auto))
                                     :display org-pretty-math-display))))
    (apply #'org-pretty-math-define-profile name props)
    (org-pretty-math-select-profile name)))

(defun org-pretty-math-edit-profile (props)
  "Edit the active profile using PROPS, a Lisp property list."
  (interactive (list (read-from-minibuffer "Settings: "
                                           (prin1-to-string org-pretty-math--settings)
                                           read-expression-map t)))
  (apply #'org-pretty-math-define-profile org-pretty-math-profile props)
  (org-pretty-math-select-profile org-pretty-math-profile))

(defun org-pretty-math-save-profile (file)
  "Save the current local profile as plain data in FILE."
  (interactive (list (read-file-name "Save profile: " nil nil nil
                                     (format "%s.opm" org-pretty-math-profile))))
  (when (and (called-interactively-p 'interactive) (file-exists-p file)
             (not (yes-or-no-p (format "Replace %s? " file))))
    (user-error "Cancelled"))
  (let ((data (cons org-pretty-math-profile org-pretty-math--settings)))
    (with-temp-file file
      (insert (prin1-to-string data) "\n"))))

(defun org-pretty-math-load-profile (file)
  "Import a saved profile from FILE and apply it locally."
  (interactive "fProfile file: ")
  (let ((form (with-temp-buffer (insert-file-contents file) (read (current-buffer)))))
    (apply #'org-pretty-math-define-profile form)
    (org-pretty-math-select-profile (car form))))

(defun org-pretty-math--adjust (key value)
  (unless org-pretty-math-typography-mode (org-pretty-math-typography-mode 1))
  (org-pretty-math--apply-typography
   (plist-put (copy-tree org-pretty-math--settings) key value)))

(defun org-pretty-math--read-font ()
  (unless (display-graphic-p) (user-error "Use a graphical frame to select fonts"))
  (completing-read "Font family: " (font-family-list) nil t))

(defmacro org-pretty-math--font-command (command key)
  `(defun ,command (family)
     ,(format "Set %s to FAMILY in this buffer." key)
     (interactive (list (org-pretty-math--read-font)))
     (org-pretty-math--adjust ,key family)))

(org-pretty-math--font-command org-pretty-math-set-text-font :text-font)
(org-pretty-math--font-command org-pretty-math-set-heading-font :heading-font)
(org-pretty-math--font-command org-pretty-math-set-math-font :math-font)
(org-pretty-math--font-command org-pretty-math-set-code-font :code-font)

(defun org-pretty-math-increase-font-size (&optional steps)
  "Increase body size by STEPS points.
Use text scale steps for relative profiles on terminals without a point size."
  (interactive "p")
  (let* ((height (or (plist-get org-pretty-math--settings :text-height) 1.0))
         (base (face-attribute 'default :height nil t))
         (steps (or steps 1))
         (delta (* 10 steps)))
    (org-pretty-math--adjust
     :text-height
     (cond ((integerp height) (max 60 (+ height delta)))
           ((<= base 1) (* height (expt text-scale-mode-step steps)))
           (t (/ (max 60.0 (+ (* height base) delta)) base))))))

(defun org-pretty-math-decrease-font-size (&optional steps)
  "Decrease body size by STEPS points."
  (interactive "p")
  (org-pretty-math-increase-font-size (- (or steps 1))))

(defun org-pretty-math-reset-typography ()
  "Restore the buffer's original typography."
  (interactive)
  (org-pretty-math-typography-mode -1))

(defun org-pretty-math-preview-typography ()
  "Show the bundled demonstration with the current typography."
  (interactive)
  (let ((profile org-pretty-math-profile)
        (settings org-pretty-math--settings))
    (find-file org-pretty-math--demo-file)
    (org-pretty-math-mode 1)
    (org-pretty-math-select-profile profile)
    (org-pretty-math--apply-typography settings)))

(add-hook 'enable-theme-functions #'org-pretty-math--theme-faces)
(add-hook 'disable-theme-functions #'org-pretty-math--theme-faces)
(provide 'org-pretty-math-typography)
;;; org-pretty-math-typography.el ends here
