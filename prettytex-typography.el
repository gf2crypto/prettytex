;;; prettytex-typography.el --- Shared Org and LaTeX typography -*- lexical-binding: t; -*-

;;; Commentary:
;; Profiles are plain property lists.  A buffer owns its face remapping
;; cookies and saved local variables independently of the math mode.

;;; Code:
(require 'prettytex)
(require 'color)
(require 'face-remap)
(require 'seq)
(declare-function prettytex-org-appearance-mode "prettytex-org-appearance" (&optional arg))
(defvar prettytex-org-appearance-mode)

(defgroup prettytex-typography nil
  "Local typography for Org and AUCTeX buffers."
  :group 'prettytex)

(defvar prettytex-typography-mode)
(defvar-local prettytex--size-override nil
  "Body size in points chosen for this buffer, independent of the profile.")
(defvar-local prettytex--size-cookie nil)
(defvar-local prettytex--body-height nil)

(defun prettytex--customize-size (symbol value)
  (when (and (eq symbol 'prettytex-font-size) value
             (not (and (numberp value) (> value 0))))
    (user-error "Font size must be positive"))
  (set-default symbol value)
  (when (fboundp 'prettytex--update-size)
    (dolist (buffer (buffer-list))
      (with-current-buffer buffer
        (when (bound-and-true-p prettytex-typography-mode)
          (prettytex--update-size))))))

(defcustom prettytex-font-size 14
  "Body size in points before text scaling.  Nil keeps the Emacs size.
Use ‘prettytex-set-font-size’ to override this in one buffer."
  :type '(choice (const :tag "Keep Emacs size" nil) number)
  :set #'prettytex--customize-size)

(defcustom prettytex-use-monitor-size t
  "Estimate physical points from the dimensions of the frame's monitor.
If nil, or if the monitor size is unavailable, use Emacs points."
  :type 'boolean :set #'prettytex--customize-size)

(defconst prettytex--font-keys
  '(:text-font :heading-font :math-font :math-variable-font :operator-font :code-font))

(defvar prettytex-font-presets
  '((default)
    (latex :text-font "STIX Two Text" :heading-font "STIX Two Text"
           :math-font "STIX Two Math" :math-variable-font "STIX Two Text"
           :operator-font "STIX Two Text" :code-font "Victor Mono"))
  "Font families by preset name.  Extend with ‘prettytex-define-font-preset’.")

(defcustom prettytex-font-preset 'default
  "Font preset for new buffers.  ‘default’ keeps the Emacs font families.
Use ‘prettytex-select-font-preset’ to override it in the current buffer."
  :type '(choice (const default) (const latex) (symbol :tag "User preset")))

(defvar-local prettytex--font-choice nil
  "Explicit font preset, or nil to follow the configured default.")
(defvar-local prettytex--font-adjustments nil
  "Individual font overrides made after selecting a named preset.")

(defun prettytex--use-profile-fonts-p ()
  "Keep legacy profile families until the user selects a font preset."
  (and (null prettytex--font-choice) (eq prettytex-font-preset 'default)))

(defun prettytex--font-settings (settings)
  "Resolve families separately from other typography SETTINGS."
  (if (prettytex--use-profile-fonts-p)
      settings
    (append prettytex--font-adjustments
            (alist-get (or prettytex--font-choice prettytex-font-preset)
                       prettytex-font-presets))))

(defcustom prettytex-color-mode 'inherit
  "Use theme faces, custom face attributes, or one foreground for math."
  :type '(choice (const inherit) (const custom) (const monochrome)))
(defcustom prettytex-custom-faces nil
  "Face and attribute pairs to apply in custom color mode."
  :type '(alist :key-type face :value-type plist))
(defcustom prettytex-light-profiles '(paper book)
  "Profiles that use a white page when the frame has a dark background.
Set to nil to keep the theme everywhere.  Reselect the profile to apply."
  :type '(repeat symbol))

(defface prettytex-metadata-face '((t :inherit shadow))
  "Org metadata and technical directives.")
(defface prettytex-source-face '((t nil))
  "Unrendered LaTeX fragments.")
(defface prettytex-code-face '((t nil)) "Program source text.")
(defface prettytex-tag-face '((t nil)) "Headline tags.")

(defconst prettytex--builtin-profiles
  '((minimal)
    (classic :text-font "Victor Mono" :math-font "STIX Two Math"
             :code-font "Victor Mono"
             ;; Match the taller lowercase letters of Victor Mono.
             :faces ((prettytex-symbol-face :height 1.25)))
    (paper :text-font "STIX Two Text"
           :heading-font "Inter" :heading-weights (bold semi-bold)
           :heading-heights (1.24 1.14 1.06 1.0)
           :math-font "STIX Two Math" :math-variable-font "STIX Two Text"
           :operator-font "STIX Two Text" :code-font "Victor Mono" :code-height 0.88
           :script-scale 0.79 :script-minimum 0.65 :line-spacing 0.15
           :relation-space " " :muted t)
    (book :text-font "STIX Two Text"
          :heading-font "STIX Two Text" :heading-weights (bold)
          :heading-heights (1.42 1.25 1.12 1.05)
          :math-font "STIX Two Math" :math-variable-font "STIX Two Text"
          :operator-font "STIX Two Text" :code-font "Victor Mono" :code-height 0.82
          :script-scale 0.8 :script-minimum 0.67 :line-spacing 0.23
          :relation-space " " :muted t)
    (reading :text-font "STIX Two Text"
             :heading-font "STIX Two Text" :heading-weights (bold) :heading-base default
             :heading-heights (1.24 1.12 1.04 1.0)
             :math-font "STIX Two Math" :math-variable-font "STIX Two Text"
             :operator-font "STIX Two Text" :code-font "Victor Mono" :code-height 0.84
             :script-scale 0.8 :script-minimum 0.67 :line-spacing 0.16
             :relation-space " " :muted t :line-numbers nil :wrap t
             :appearance-features (blocks stars tags emphasis preamble export metadata prose)
             :faces ((default :weight normal))
             :org-faces ((org-document-title :inherit default :weight bold :height 1.45)
                         (org-document-info :inherit shadow :height 0.94)
                         (org-link :underline nil))))
  "Default typography profiles before user customizations.")

(defvar prettytex-profiles (copy-tree prettytex--builtin-profiles)
  "Named typography profiles.  Use ‘prettytex-define-profile’ to extend.")

(defvar-local prettytex-profile 'minimal)
(defvar-local prettytex--settings nil)
(defvar-local prettytex--cookies nil)
(defvar-local prettytex--locals nil)
(defvar-local prettytex--appearance-was-on nil)
(defvar-local prettytex--before-reading nil)
(defconst prettytex--demo-file
  (expand-file-name "examples/typography-demo.org"
                    (file-name-directory (or (locate-library "prettytex-typography.el")
                                             load-file-name buffer-file-name))))
(defconst prettytex--math-faces
  '(prettytex-symbol-face prettytex-variable-face
    prettytex-operator-face prettytex-number-face
    prettytex-script-face))

(defun prettytex-define-profile (name &rest props)
  "Define profile NAME from PROPS without changing any buffer.
For :text-height and :code-height, floats are relative factors and
integers are absolute heights in tenths of a point, as in Emacs faces."
  (unless (and name (symbolp name) (plistp props))
    (user-error "Expected a name and a property list"))
  (dolist (key '(:math-scale :script-scale :script-minimum :text-height :code-height))
    (when-let* ((value (plist-get props key)))
      (unless (and (numberp value) (> value 0))
        (user-error "%s must be positive" key))))
  (setf (alist-get name prettytex-profiles) (copy-tree props))
  name)

(defun prettytex--bind (symbol value)
  (push (list symbol (local-variable-p symbol) (and (boundp symbol) (symbol-value symbol)))
        prettytex--locals)
  (set (make-local-variable symbol) value))

(defun prettytex--remap (face &rest specs)
  (setq specs (delq nil specs))
  (when (and (facep face) specs)
    (push (apply #'face-remap-add-relative face specs)
          prettytex--cookies)))

(defun prettytex--size-frame ()
  "Use the selected view when the buffer is visible on several monitors."
  (let ((window (get-buffer-window nil 'visible)))
    (if window (window-frame window) (selected-frame))))

(defun prettytex--point-factor (frame)
  "Return the number of Emacs points per physical point on FRAME.
Measure a one-inch em in the same display coordinates as the monitor.
Do not multiply by a backing-store scale factor on HiDPI screens."
  (or (and prettytex-use-monitor-size
           (ignore-errors
             (let* ((attrs (frame-monitor-attributes frame))
                    (pixels (nth 3 (alist-get 'geometry attrs)))
                    (mm (cadr (alist-get 'mm-size attrs))))
               (when (and (> pixels 0) (> mm 0))
                 (let* ((sample (propertize "M" 'face '(:height 720)))
                        (font (font-at 0 (frame-selected-window frame) sample))
                        (em (font-get font :size)))
                   (when (> em 0) (/ (* 25.4 pixels) (* mm em))))))))
      1.0))

(defun prettytex--size-height (frame)
  "Resolve the buffer size for FRAME, honoring old custom profile heights."
  (when (display-graphic-p frame)
    (let ((legacy (plist-get prettytex--settings :text-height))
          (points (or prettytex--size-override prettytex-font-size)))
      (cond ((and legacy (not prettytex--size-override)) legacy)
            (points (max 1 (round (* 10 points (prettytex--point-factor frame)))))))))

(defun prettytex--clear-size ()
  (when prettytex--size-cookie
    (face-remap-remove-relative prettytex--size-cookie))
  (setq prettytex--size-cookie nil prettytex--body-height nil))

(defun prettytex--update-size (&optional installing)
  "Remap only the body size.  INSTALLING means the caller refreshes math."
  (let ((height (prettytex--size-height (prettytex--size-frame))))
    (unless (equal height prettytex--body-height)
      (prettytex--clear-size)
      (when height
        (setq prettytex--size-cookie (face-remap-add-relative 'default :height height)
              prettytex--body-height height))
      (when (and prettytex--adapter (not installing)) (prettytex--recenter)))))

(defun prettytex--size-window (window)
  (with-current-buffer (window-buffer window)
    (when (and prettytex-typography-mode (eq (window-frame window) (prettytex--size-frame)))
      (prettytex--update-size))))

(defun prettytex--size-frame-moved (frame)
  (when (and prettytex-use-monitor-size (display-graphic-p frame))
    (mapc #'prettytex--size-window (window-list frame 'no-minibuffer))))

(defun prettytex--restore ()
  (setq prettytex--page-foreground nil)
  (prettytex--clear-size)
  (mapc #'face-remap-remove-relative prettytex--cookies)
  (dolist (entry prettytex--locals)
    (if (cadr entry) (set (car entry) (nth 2 entry))
      (kill-local-variable (car entry))))
  (when (assq 'prettytex-org-appearance-features prettytex--locals)
    (prettytex-org-appearance-mode (if prettytex--appearance-was-on 1 -1)))
  (setq prettytex--cookies nil prettytex--locals nil))

(defun prettytex--font (family sample)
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

(defun prettytex--remap-spec (spec)
  "Apply a user face SPEC without storing fallback values in the profile."
  (let* ((attrs (cdr spec))
         (family (plist-get attrs :family)))
    (when (and (stringp family) (display-graphic-p))
      (setq attrs (plist-put (copy-sequence attrs) :family
                             (plist-get (prettytex--font family "") :family))))
    (prettytex--remap (car spec) attrs)))

(defun prettytex--page-color (color lightness)
  "Keep COLOR's hue but limit saturation and set HSL LIGHTNESS."
  (when-let* ((rgb (and (stringp color) (color-name-to-rgb color)))
              (hsl (apply #'color-rgb-to-hsl rgb)))
    (apply #'color-rgb-to-hex
           (color-hsl-to-rgb (car hsl) (min 0.65 (cadr hsl)) lightness))))

(defconst prettytex--org-roles
  '((org-code . prettytex-code-face)
    (org-verbatim . prettytex-code-face)
    (org-block . prettytex-code-face)
    (org-latex-and-related . prettytex-source-face)
    (org-table . prettytex-table-face)
    (org-tag . prettytex-tag-face)
    (org-meta-line . prettytex-metadata-face)
    (org-block-begin-line . prettytex-metadata-face)
    (org-block-end-line . prettytex-metadata-face)))

(defconst prettytex--latex-roles
  '((font-latex-verbatim-face . prettytex-code-face)
    (font-latex-math-face . prettytex-source-face)
    (font-latex-sedate-face . prettytex-metadata-face)))

(defun prettytex--heading-faces ()
  "Return groups of faces, starting with the top level of an article."
  (if (derived-mode-p 'org-mode)
      '((org-level-1) (org-level-2) (org-level-3) (org-level-4)
        (org-level-5) (org-level-6) (org-level-7) (org-level-8))
    ;; AUCTeX uses 2 for section, and 5 for all paragraph levels.
    '((font-latex-sectioning-0-face font-latex-sectioning-1-face
       font-latex-sectioning-2-face font-latex-slide-title-face)
      (font-latex-sectioning-3-face) (font-latex-sectioning-4-face)
      (font-latex-sectioning-5-face))))

(defun prettytex--light-page ()
  "Make the document light without enabling a frame-wide theme."
  (let* ((win (get-buffer-window nil t))
         (frame (if win (window-frame win) (selected-frame))))
    (setq prettytex--page-foreground
          (and (memq prettytex-profile prettytex-light-profiles)
               (display-graphic-p frame)
               (eq (frame-parameter frame 'background-mode) 'dark)
               (or (prettytex--page-color (face-background 'default frame t) 0.12)
                   "black")))
    (when-let* ((ink prettytex--page-foreground)
                (muted (prettytex--page-color ink 0.40))
                (tint (prettytex--page-color ink 0.96)))
      (prettytex--remap 'default (list :background "white" :foreground ink))
      (when (derived-mode-p 'org-mode)
        (prettytex--remap 'org-hide '(:foreground "white"))
        (dolist (face '(org-block-begin-line org-block-end-line))
          (prettytex--remap face (list :background "white" :foreground muted)))
        (dolist (face '(org-block org-modern-tag org-modern-done org-modern-date-active))
          (prettytex--remap face (list :background tint :foreground ink)))
        (dolist (face '(org-meta-line org-document-info-keyword org-tag
                        org-special-keyword org-drawer org-property-value))
          (prettytex--remap face (list :foreground muted))))
      (dolist (face '(fringe line-number line-number-current-line))
        (prettytex--remap face (list :background "white" :foreground muted)))
      (prettytex--remap 'hl-line (list :background tint :foreground ink))
      (dolist (face '(shadow font-lock-comment-face font-lock-comment-delimiter-face))
        (prettytex--remap face (list :foreground muted)))
      (dolist (face (append
                     (apply #'append (prettytex--heading-faces))
                     (if (derived-mode-p 'org-mode)
                         '(org-document-title org-document-info org-link org-table org-code
                           org-verbatim org-latex-and-related org-formula org-date org-todo
                           org-done org-footnote org-cite)
                       '(font-latex-math-face font-latex-verbatim-face font-latex-sedate-face))
                     '(link success warning error font-lock-keyword-face font-lock-type-face
                       font-lock-function-name-face font-lock-constant-face font-lock-string-face
                       font-lock-variable-name-face font-lock-builtin-face font-lock-doc-face)))
        (when (facep face)
          (let ((color (face-foreground face frame t)))
            (prettytex--remap
             face (list :foreground (or (prettytex--page-color color 0.30) ink)))))))))

(defun prettytex--faces (settings)
  (let* ((fonts (prettytex--font-settings settings))
         (body (prettytex--font (plist-get fonts :text-font) "AaЯёж"))
         (title (prettytex--font (plist-get fonts :heading-font) "AaЯёж"))
         (levels (plist-get settings :heading-heights))
         (weights (plist-get settings :heading-weights))
         (math (prettytex--font (plist-get fonts :math-font) "α∈𝔽𝒙𝜶"))
         (variables (prettytex--font (plist-get fonts :math-variable-font) "Ax"))
         (operators (prettytex--font (plist-get fonts :operator-font) "log"))
         (mono (prettytex--font (plist-get fonts :code-font) "AaЯёж"))
         (small (plist-get settings :code-height))
         (muted (plist-get settings :muted)))
    (prettytex--remap 'default body)
    (prettytex--update-size t)
    (cl-loop for group in (prettytex--heading-faces)
             for index from 0
             for scale = (or (nth index levels) (car (last levels)))
             for weight = (or (nth index weights) (car (last weights)))
             do (dolist (face group)
                  (prettytex--remap face title (and scale (list :height scale))
                                    (and weight (list :weight weight))
                                    ;; The sectioning faces in font-latex inherit
                                    ;; progressively larger sizes from each other.
                                    (when scale
                                      (list :inherit (or (plist-get settings :heading-base)
                                                         'default))))))
    (prettytex--remap 'prettytex-symbol-face math)
    (prettytex--remap 'prettytex-variable-face variables)
    (prettytex--remap 'prettytex-operator-face operators)
    (prettytex--remap 'prettytex-number-face operators)
    (prettytex--remap 'prettytex-table-face mono)
    (when (or settings mono)
      (dolist (pair (if (derived-mode-p 'org-mode) prettytex--org-roles prettytex--latex-roles))
        (prettytex--remap
         (car pair) (and settings (or muted (not (eq (cdr pair) 'prettytex-metadata-face)))
                         (cdr pair))
         (and muted (eq (car pair) 'org-tag) 'shadow)
         mono (and small (list :height small)))))
    (prettytex--light-page)
    (pcase prettytex-color-mode
      ('monochrome
       (dolist (face prettytex--math-faces)
         (prettytex--remap face (list :foreground (or prettytex--page-foreground
                                                            (face-foreground 'default nil t))))))
      ('custom
       (dolist (spec prettytex-custom-faces)
         (prettytex--remap-spec spec))))
    (dolist (spec (append (plist-get settings :faces)
                          (plist-get settings (if (derived-mode-p 'org-mode)
                                                  :org-faces :latex-faces))))
      (prettytex--remap-spec spec))))

(defun prettytex--apply-typography (settings)
  (let ((previous-scale prettytex-scale)
        (previous-script prettytex-mathscr-font)
        (previous-ink prettytex--page-foreground))
    (prettytex--install-typography settings)
    (when prettytex--adapter
      (prettytex--refresh (and (= previous-scale prettytex-scale)
                               (equal previous-script prettytex-mathscr-font)
                               (equal previous-ink prettytex--page-foreground))))))

(defun prettytex--install-typography (settings)
  (prettytex--restore)
  (setq prettytex--settings (copy-tree settings))
  (dolist (pair '((:line-spacing . line-spacing)
                  (:line-numbers . display-line-numbers)
                  (:math-scale . prettytex-scale)
                  (:mathscr-font . prettytex-mathscr-font)
                  (:script-scale . prettytex-script-scale)
                  (:script-minimum . prettytex-script-minimum)
                  (:superscript-raise . prettytex-superscript-raise)
                  (:subscript-lower . prettytex-subscript-lower)
                  (:relation-space . prettytex-relation-space)
                  (:color-mode . prettytex-color-mode)))
    (when (plist-member settings (car pair))
      (prettytex--bind (cdr pair) (plist-get settings (car pair)))))
  (when (plist-get settings :wrap)
    (prettytex--bind 'word-wrap t)
    (prettytex--bind 'truncate-lines nil))
  (when (and (derived-mode-p 'org-mode) (plist-member settings :appearance-features))
    (require 'prettytex-org-appearance)
    (setq prettytex--appearance-was-on prettytex-org-appearance-mode)
    (prettytex--bind 'prettytex-org-appearance-features
                     (copy-sequence (plist-get settings :appearance-features)))
    (prettytex-org-appearance-mode 1))
  (prettytex--faces settings))

(defun prettytex--refresh-faces ()
  "Reapply faces without reinstalling the profile or its markup modes."
  (mapc #'face-remap-remove-relative prettytex--cookies)
  (setq prettytex--cookies nil)
  (prettytex--faces prettytex--settings))

(defun prettytex--theme-faces (&rest _)
  ;; Both the fallback family and monochrome foreground can change.
  (dolist (buf (buffer-list))
    (with-current-buffer buf
      (when prettytex-typography-mode
        (prettytex--clear-size)
        (prettytex--refresh-faces)))))

(defconst prettytex--typography-handlers
  '((move-frame-functions prettytex--size-frame-moved)
    (enable-theme-functions prettytex--theme-faces)
    (disable-theme-functions prettytex--theme-faces)))

(defun prettytex--typography-off ()
  (prettytex--release-handlers 'prettytex--typography-handlers)
  (remove-hook 'window-state-change-functions #'prettytex--size-window t)
  (remove-hook 'change-major-mode-hook #'prettytex--typography-off t)
  ;; During a major mode change both minor modes are going away.
  (when prettytex-typography-mode
    (setq prettytex--appearance-was-on nil))
  (prettytex--restore)
  (setq prettytex--settings nil prettytex-profile 'minimal
        prettytex--font-choice nil prettytex--font-adjustments nil
        prettytex--before-reading nil prettytex--size-override nil)
  (when prettytex--adapter (prettytex--refresh)))

;;;###autoload
(define-minor-mode prettytex-typography-mode
  "Apply a reversible visual profile in this Org or AUCTeX buffer."
  :lighter nil
  (if (not prettytex-typography-mode)
      (prettytex--typography-off)
    (unless (derived-mode-p 'org-mode 'LaTeX-mode)
      (setq prettytex-typography-mode nil)
      (user-error "This mode requires Org or AUCTeX"))
    (prettytex--use-handlers 'prettytex--typography-handlers)
    (add-hook 'window-state-change-functions #'prettytex--size-window nil t)
    (add-hook 'change-major-mode-hook #'prettytex--typography-off nil t)
    (prettytex--apply-typography
     (alist-get prettytex-profile prettytex-profiles))))

(defun prettytex--read-profile ()
  (intern (completing-read "Profile: " prettytex-profiles nil t)))

;;;###autoload
(defun prettytex-select-profile (name)
  "Apply NAME locally.  Only working profiles specify display and notation."
  (interactive (list (prettytex--read-profile)))
  (unless (assq name prettytex-profiles) (user-error "Unknown profile %s" name))
  (unless (eq name prettytex-profile)
    (setq prettytex--before-reading
          (when (and (eq name 'reading) prettytex-typography-mode)
            (cons prettytex-profile prettytex--settings))))
  (setq prettytex-profile name)
  (prettytex-typography-mode 1)
  (when (plist-member prettytex--settings :preamble)
    (prettytex-select-preamble (plist-get prettytex--settings :preamble)))
  (when-let* ((mode (plist-get prettytex--settings :display)))
    (prettytex-set-display mode)))

;;;###autoload
(defun prettytex-toggle-reading ()
  "Switch between Reading and the previous local typography settings."
  (interactive)
  (cond
   ((not (eq prettytex-profile 'reading))
    (prettytex-select-profile 'reading))
   (prettytex--before-reading
    (let ((saved prettytex--before-reading))
      (setq prettytex-profile (car saved)
            prettytex--before-reading nil)
      (prettytex--apply-typography (cdr saved))))
   (t (prettytex-reset-typography))))

(defun prettytex-create-profile (name &optional working)
  "Copy settings to NAME.  With WORKING include notation and display."
  (interactive (list (intern (read-string "New profile name: ")) current-prefix-arg))
  (when (assq name prettytex-profiles) (user-error "Profile already exists"))
  (let ((props (copy-tree prettytex--settings)))
    (dolist (key '(:preamble :display)) (cl-remf props key))
    (when working
      (setq props (append props (list :preamble (or prettytex-preamble-profile
                                                   (unless prettytex--manual-default 'auto))
                                     :display prettytex-display))))
    (apply #'prettytex-define-profile name props)
    (prettytex-select-profile name)))

(defun prettytex-edit-profile (props)
  "Edit the active profile using PROPS, a Lisp property list."
  (interactive (list (read-from-minibuffer "Settings: "
                                           (prin1-to-string prettytex--settings)
                                           read-expression-map t)))
  (apply #'prettytex-define-profile prettytex-profile props)
  (prettytex-select-profile prettytex-profile))

(defun prettytex-save-profile (file)
  "Save the current local profile as plain data in FILE."
  (interactive (list (read-file-name "Save profile: " nil nil nil
                                     (format "%s.prettytex" prettytex-profile))))
  (when (and (called-interactively-p 'interactive) (file-exists-p file)
             (not (yes-or-no-p (format "Replace %s? " file))))
    (user-error "Cancelled"))
  (let ((data (cons prettytex-profile prettytex--settings)))
    (with-temp-file file
      (insert (prin1-to-string data) "\n"))))

(defun prettytex-load-profile (file)
  "Import a saved profile from FILE and apply it locally."
  (interactive "fProfile file: ")
  (let ((form (with-temp-buffer (insert-file-contents file) (read (current-buffer)))))
    (apply #'prettytex-define-profile form)
    (prettytex-select-profile (car form))))

(defun prettytex--adjust (key value)
  (unless prettytex-typography-mode (prettytex-typography-mode 1))
  (prettytex--apply-typography
   (plist-put (copy-tree prettytex--settings) key value)))

(defun prettytex--read-font (&optional prompt)
  (unless (display-graphic-p) (user-error "Use a graphical frame to select fonts"))
  (completing-read (or prompt "Font family: ") (font-family-list) nil t))

(defun prettytex--refresh-fonts ()
  (if prettytex-typography-mode
      (progn
        (prettytex--refresh-faces)
        (when prettytex--adapter (prettytex--recenter)))
    (prettytex-typography-mode 1)))

;;;###autoload
(defun prettytex-define-font-preset (name &rest fonts)
  "Define or replace a user font preset NAME and refresh buffers using it.
FONTS pairs any of :text-font, :heading-font, :math-font,
:math-variable-font, :operator-font and :code-font with family names.
Omitted roles keep their normal Emacs face inheritance."
  (unless (and name (symbolp name) (not (keywordp name))
               (not (memq name '(default latex)))
               (not (string-blank-p (symbol-name name))))
    (user-error "Expected a user font preset name"))
  (unless (and fonts (plistp fonts))
    (user-error "Expected font roles and family names"))
  (let ((available prettytex--font-keys))
    (cl-loop for (key family) on fonts by #'cddr do
             (unless (and (memq key available) (stringp family)
                          (not (string-blank-p family)))
               (user-error "Invalid or repeated font setting %s" key))
             (setq available (remq key available))))
  (setf (alist-get name prettytex-font-presets) (copy-tree fonts))
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (when (and prettytex-typography-mode
                 (eq name (or prettytex--font-choice prettytex-font-preset)))
        (prettytex--refresh-fonts))))
  name)

;;;###autoload
(defun prettytex-select-font-preset (name)
  "Select font families from NAME in this buffer.
With a prefix argument or nil NAME, follow ‘prettytex-font-preset’ again."
  (interactive
   (list (unless current-prefix-arg
           (intern (completing-read "Font preset: " prettytex-font-presets nil t)))))
  (unless (or (null name) (assq name prettytex-font-presets))
    (user-error "Unknown font preset %s" name))
  (unless (derived-mode-p 'org-mode 'LaTeX-mode)
    (user-error "This command requires Org or AUCTeX"))
  (setq prettytex--font-choice name prettytex--font-adjustments nil)
  (prettytex--refresh-fonts))

;;;###autoload
(defun prettytex-create-font-preset (name text math code)
  "Create a session preset NAME from TEXT, MATH and CODE and select it.
Use ‘prettytex-define-font-preset’ in your init file for persistent presets."
  (interactive
   (let ((name (intern (string-trim (read-string "New font preset: ")))))
     (when (or (null name) (string-empty-p (symbol-name name))
               (assq name prettytex-font-presets))
       (user-error "Choose a new font preset name"))
     (list name (prettytex--read-font "Text, headings, variables and operators: ")
           (prettytex--read-font "Math symbols: ")
           (prettytex--read-font "Code and tables: "))))
  (when (assq name prettytex-font-presets)
    (user-error "Font preset %s already exists" name))
  (unless (derived-mode-p 'org-mode 'LaTeX-mode)
    (user-error "This command requires Org or AUCTeX"))
  (prettytex-define-font-preset
   name :text-font text :heading-font text :math-font math
   :math-variable-font text :operator-font text :code-font code)
  (prettytex-select-font-preset name))

(defmacro prettytex--font-command (command key)
  `(defun ,command (family)
     ,(format "Set %s to FAMILY in this buffer." key)
     (interactive (list (prettytex--read-font)))
     (if (prettytex--use-profile-fonts-p)
         (prettytex--adjust ,key family)
       (setq prettytex--font-adjustments
             (plist-put prettytex--font-adjustments ,key family))
       (prettytex--refresh-fonts))))

(prettytex--font-command prettytex-set-text-font :text-font)
(prettytex--font-command prettytex-set-heading-font :heading-font)
(prettytex--font-command prettytex-set-math-font :math-font)
(prettytex--font-command prettytex-set-code-font :code-font)

(defun prettytex--current-points ()
  "Return the current base size, before any text-scale-mode adjustment."
  (or prettytex--size-override
      (and (not (plist-get prettytex--settings :text-height)) prettytex-font-size)
      (let* ((frame (prettytex--size-frame))
             (base (face-attribute 'default :height frame t))
             (height (or (plist-get prettytex--settings :text-height) 1.0)))
        (if (and (display-graphic-p frame) (numberp base))
            (/ (if (integerp height) height (* height base))
               (* 10.0 (prettytex--point-factor frame)))
          14))))

;;;###autoload
(defun prettytex-set-font-size (points)
  "Set this buffer's body size to POINTS independently of the profile.
With a prefix argument or nil POINTS, follow the default again."
  (interactive (list (unless current-prefix-arg
                       (read-number "Body size in points: " (prettytex--current-points)))))
  (unless (or (null points) (and (numberp points) (> points 0)))
    (user-error "Font size must be positive"))
  (unless prettytex-typography-mode (prettytex-typography-mode 1))
  (setq prettytex--size-override points)
  (prettytex--update-size)
  (when (called-interactively-p 'interactive)
    (message "PrettyTeX: %s%s"
             (if points (format "%g pt" points) "default size")
             (if (display-graphic-p) "" " (terminal font unchanged)"))))

(defun prettytex-increase-font-size (&optional steps)
  "Increase the buffer's body size by STEPS points."
  (interactive "p")
  (prettytex-set-font-size (max 1 (+ (prettytex--current-points) (or steps 1)))))

(defun prettytex-decrease-font-size (&optional steps)
  "Decrease body size by STEPS points."
  (interactive "p")
  (prettytex-increase-font-size (- (or steps 1))))

(defun prettytex-reset-typography ()
  "Restore the buffer's original typography."
  (interactive)
  (prettytex-typography-mode -1))

(defun prettytex-preview-typography ()
  "Show the bundled demonstration with the current typography."
  (interactive)
  (let ((profile prettytex-profile)
        (size prettytex--size-override)
        (choice prettytex--font-choice)
        (fonts (copy-sequence prettytex--font-adjustments))
        (settings prettytex--settings))
    (find-file prettytex--demo-file)
    (prettytex-org-mode 1)
    (setq prettytex--size-override size prettytex--font-choice choice
          prettytex--font-adjustments fonts)
    (prettytex-select-profile profile)
    (prettytex--apply-typography settings)))

(provide 'prettytex-typography)
;;; prettytex-typography.el ends here
