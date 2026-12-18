;;; prettytex-typography.el --- Shared Org and LaTeX typography -*- lexical-binding: t; -*-

;;; Commentary:
;; Size, page color and font families are independent buffer-local choices.
;; Face remapping leaves the original document and the frame theme alone.

;;; Code:
(require 'prettytex)
(require 'color)
(require 'face-remap)
(require 'seq)

(defgroup prettytex-typography nil
  "Local typography for Org and AUCTeX buffers."
  :group 'prettytex)

(defvar prettytex-typography-mode)
(defvar prettytex-beamer--bodies)
(defvar-local prettytex--size-override nil
  "Body size in points, nil for the configured size or ‘emacs’ for no remap.")
(defvar-local prettytex--size-cookie nil)
(defvar-local prettytex--body-cookie nil)
(defvar-local prettytex--body-height nil)

(defface prettytex-body-size '((t nil))
  "Buffer-local point size, independent of Emacs text scaling.")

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
  "Body size for Org typography, optionally also for LaTeX.
Nil keeps the Emacs size.  See `prettytex-latex-use-configured-size'.
Use ‘prettytex-set-font-size’ to override this in one buffer."
  :type '(choice (const :tag "Keep Emacs size" nil) number)
  :set #'prettytex--customize-size)

(defcustom prettytex-latex-use-configured-size nil
  "If non-nil, use `prettytex-font-size' in LaTeX as well as Org.
By default, keep the size selected by Emacs and AUCTeX.  An explicit
size in the current buffer, including the edit preset, takes precedence."
  :type 'boolean :set #'prettytex--customize-size)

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

(defcustom prettytex-page-color 'default
  "Page color for new buffers.  ‘default’ follows the active theme."
  :type '(choice (const default) (const white) (const black)))

(defvar-local prettytex--page-choice nil
  "Local page color, or nil to follow ‘prettytex-page-color’.")

(defcustom prettytex-color-mode 'inherit
  "Use theme faces, custom face attributes, or one foreground for math."
  :type '(choice (const inherit) (const custom) (const monochrome)))
(defcustom prettytex-custom-faces nil
  "Face and attribute pairs to apply in custom color mode."
  :type '(alist :key-type face :value-type plist))

(defvar-local prettytex--cookies nil)
(defconst prettytex--demo-file
  (expand-file-name "examples/typography-demo.org"
                    (file-name-directory (or (locate-library "prettytex-typography.el")
                                             load-file-name buffer-file-name))))
(defconst prettytex--math-faces
  '(prettytex-symbol-face prettytex-variable-face
    prettytex-operator-face prettytex-number-face
    prettytex-script-face))

(defun prettytex--remap (face attrs)
  (when (and attrs (facep face))
    (push (face-remap-add-relative face attrs) prettytex--cookies)))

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

(defun prettytex--size-points ()
  "Return the requested point size, or nil to leave the Emacs size alone."
  (unless (or (eq prettytex--size-override 'emacs)
              (and (not prettytex-typography-mode) (derived-mode-p 'org-mode)
                   prettytex-org-math-only))
    (or prettytex--size-override
        (and (or (not (derived-mode-p 'LaTeX-mode))
                 prettytex-latex-use-configured-size)
             prettytex-font-size))))

(defun prettytex--size-height (frame)
  "Resolve the buffer size for FRAME in tenths of an Emacs point."
  (when-let* (((display-graphic-p frame))
              (points (prettytex--size-points)))
    (max 1 (round (* 10 points (prettytex--point-factor frame))))))

(defun prettytex--clear-size ()
  (when prettytex--body-cookie
    (face-remap-remove-relative prettytex--body-cookie))
  (when prettytex--size-cookie
    (face-remap-remove-relative prettytex--size-cookie))
  (setq prettytex--body-cookie nil prettytex--size-cookie nil prettytex--body-height nil))

(defun prettytex--update-size (&optional installing)
  "Remap only the body size.  INSTALLING means the caller refreshes math."
  (let ((height (prettytex--size-height (prettytex--size-frame))))
    (unless (equal height prettytex--body-height)
      (prettytex--clear-size)
      (when height
        ;; Olivetti interprets a numeric :height directly on ‘default’
        ;; as a width multiplier.  Leave that slot to text-scale-mode.
        (setq prettytex--size-cookie (face-remap-add-relative 'prettytex-body-size :height height)
              prettytex--body-cookie (face-remap-add-relative 'default 'prettytex-body-size)
              prettytex--body-height height))
      (when (and prettytex--adapter (not installing)) (prettytex--recenter)))))

(defun prettytex--size-window (window)
  (with-current-buffer (window-buffer window)
    (when (and prettytex-typography-mode (eq (window-frame window) (prettytex--size-frame)))
      (prettytex--update-size))))

(defun prettytex--size-frame-moved (frame)
  (when (and prettytex-use-monitor-size (display-graphic-p frame))
    (mapc #'prettytex--size-window (window-list frame 'no-minibuffer))))

(defun prettytex--clear-faces ()
  (mapc #'face-remap-remove-relative prettytex--cookies)
  (setq prettytex--cookies nil
        prettytex--page-background nil prettytex--page-foreground nil))

(defun prettytex--page-changed (previous)
  "Invalidate images when the page differs from PREVIOUS.
Rendered text already uses remapped faces and needs no glyph lookup."
  (when (and prettytex--backend (eq prettytex-display 'hybrid)
             (not (equal previous prettytex--page-background)))
    (prettytex--preview-clear)
    (jit-lock-refontify)))

(defun prettytex--font (family sample)
  "Resolve FAMILY for SAMPLE, falling back to the frame's default family.
Leave unspecified families alone."
  (when (and (display-graphic-p) family)
    (let ((font (ignore-errors
                  (when-let* ((entity (find-font (font-spec :family family))))
                    (open-font entity 18)))))
      (list :family
            (if (and font (cl-every (lambda (c) (font-has-char-p font c)) sample))
                family
              (face-attribute 'default :family nil t))))))

(defun prettytex--remap-spec (spec)
  "Apply a user face SPEC without overwriting its family."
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

(defconst prettytex--org-code-faces
  '(org-code org-verbatim org-block org-latex-and-related org-table org-tag
    org-meta-line org-block-begin-line org-block-end-line))

(defconst prettytex--latex-code-faces
  '(font-latex-verbatim-face font-latex-math-face font-latex-sedate-face
    prettytex-label-face))

(defun prettytex--heading-faces ()
  "Return the heading faces used in this buffer."
  (if (derived-mode-p 'org-mode)
      '(org-level-1 org-level-2 org-level-3 org-level-4
        org-level-5 org-level-6 org-level-7 org-level-8)
    '(font-latex-sectioning-0-face font-latex-sectioning-1-face
      font-latex-sectioning-2-face font-latex-slide-title-face
      font-latex-sectioning-3-face font-latex-sectioning-4-face
      font-latex-sectioning-5-face)))

(defun prettytex--apply-page-color ()
  "Remap the local page and keep theme accents legible on its background."
  (let* ((frame (prettytex--size-frame))
         (page (or prettytex--page-choice prettytex-page-color))
         (dark (eq page 'black)))
    (when (and (memq page '(white black)) (display-graphic-p frame))
      (let ((background (symbol-name page))
            (ink (if dark "white" "black"))
            (muted (if dark "#aeaeae" "#5c5c5c"))
            (tint (if dark "#191919" "#f5f5f5")))
        (setq prettytex--page-background background prettytex--page-foreground ink)
        ;; Paint the whole buffer, including the space below the last
        ;; line.  Shared faces such as ‘shadow’ can appear in the mode
        ;; line too, so never give those faces a page background.
        (prettytex--remap 'default (list :background background :foreground ink))
        ;; Olivetti puts its own face before ‘fringe’ in the remapping.
        ;; Both need the page color, even with plain margins.
        (dolist (face '(fringe olivetti-fringe line-number line-number-current-line))
          (prettytex--remap face (list :background background :foreground muted)))
        (when (derived-mode-p 'org-mode)
          (prettytex--remap 'org-hide (list :foreground background))
          (dolist (face '(org-block-begin-line org-block-end-line))
            (prettytex--remap face (list :foreground muted)))
          (dolist (face '(org-block org-modern-tag org-modern-done org-modern-date-active))
            (prettytex--remap face (list :background tint :foreground ink)))
          (dolist (face '(org-meta-line org-document-info-keyword org-tag
                          org-special-keyword org-drawer org-property-value))
            (prettytex--remap face (list :foreground muted))))
        (prettytex--remap 'hl-line (list :background tint :foreground ink))
        ;; A fixed page can have the opposite polarity from the frame theme.
        (when (derived-mode-p 'LaTeX-mode)
          ;; Setup can select the page before it enables LaTeX markup.
          (require 'prettytex-beamer)
          (dolist (face prettytex-beamer--bodies)
            (unless (or (get face 'customized-face) (get face 'saved-face))
              (let ((colors (get face 'prettytex-page-tints)))
                (prettytex--remap face (list :background (if dark (cdr colors) (car colors))))))))
        (dolist (face '(shadow font-lock-comment-face font-lock-comment-delimiter-face))
          (prettytex--remap face (list :foreground muted)))
        (dolist (face (append
                       (prettytex--heading-faces)
                       (if (derived-mode-p 'org-mode)
                           '(org-document-title org-document-info org-link org-table org-code
                             org-verbatim org-latex-and-related org-formula org-date org-todo
                             org-done org-footnote org-cite)
                         '(font-latex-math-face font-latex-verbatim-face font-latex-sedate-face
                           font-latex-bold-face font-latex-italic-face font-latex-underline-face
                           font-latex-string-face font-latex-warning-face font-latex-script-char-face))
                       '(link success warning error font-lock-keyword-face font-lock-type-face
                         font-lock-function-name-face font-lock-constant-face font-lock-string-face
                         font-lock-variable-name-face font-lock-builtin-face font-lock-doc-face)))
          (when (facep face)
            (let* ((color (face-foreground face frame t))
                   (accent (prettytex--page-color color (if dark 0.75 0.26))))
              (prettytex--remap face (list :foreground (or accent ink))))))))))

(defun prettytex--refresh-faces ()
  "Apply only the buffer's font families, size and colors."
  (prettytex--clear-faces)
  (let* ((name (or prettytex--font-choice prettytex-font-preset))
         (fonts (append prettytex--font-adjustments (alist-get name prettytex-font-presets)))
         (title (prettytex--font (plist-get fonts :heading-font) "AaЯёж"))
         (operators (prettytex--font (plist-get fonts :operator-font) "log"))
         (code (prettytex--font (plist-get fonts :code-font) "AaЯёж")))
    (prettytex--update-size t)
    (prettytex--remap 'default (prettytex--font (plist-get fonts :text-font) "AaЯёж"))
    (when title
      (dolist (face (prettytex--heading-faces))
        (prettytex--remap face title)))
    (prettytex--remap 'prettytex-symbol-face
                      (prettytex--font (plist-get fonts :math-font) "α∈𝔽𝒙𝜶"))
    (prettytex--remap 'prettytex-variable-face
                      (prettytex--font (plist-get fonts :math-variable-font) "Ax"))
    (prettytex--remap 'prettytex-operator-face operators)
    (prettytex--remap 'prettytex-number-face operators)
    (when code
      (prettytex--remap 'prettytex-table-face code)
      (dolist (face (if (derived-mode-p 'org-mode)
                        prettytex--org-code-faces prettytex--latex-code-faces))
        (prettytex--remap face code)))
    (prettytex--apply-page-color)
    (pcase prettytex-color-mode
      ('monochrome
       (let ((ink (or prettytex--page-foreground (face-foreground 'default nil t))))
         (dolist (face prettytex--math-faces)
           (prettytex--remap face (list :foreground ink)))))
      ('custom
       (dolist (spec prettytex-custom-faces)
         (prettytex--remap-spec spec))))))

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
  (let ((previous prettytex--page-background))
    (prettytex--clear-size)
    (prettytex--clear-faces)
    (setq prettytex--font-choice nil prettytex--font-adjustments nil
          prettytex--page-choice nil prettytex--size-override nil)
    (prettytex--page-changed previous)
    (when prettytex--adapter (prettytex--recenter))))

;;;###autoload
(define-minor-mode prettytex-typography-mode
  "Apply size, page color and fonts in this Org or AUCTeX buffer."
  :lighter nil
  (if (not prettytex-typography-mode)
      (prettytex--typography-off)
    (unless (derived-mode-p 'org-mode 'LaTeX-mode)
      (setq prettytex-typography-mode nil)
      (user-error "This mode requires Org or AUCTeX"))
    (prettytex--use-handlers 'prettytex--typography-handlers)
    (add-hook 'window-state-change-functions #'prettytex--size-window nil t)
    (add-hook 'change-major-mode-hook #'prettytex--typography-off nil t)
    (let ((previous prettytex--page-background))
      (prettytex--refresh-faces)
      (prettytex--page-changed previous)
      (when prettytex--adapter (prettytex--recenter)))))

(defun prettytex--start-for-font-or-color ()
  "Keep the original size when changing just fonts or colors in math-only Org."
  (when (and (derived-mode-p 'org-mode) prettytex-org-math-only)
    (setq prettytex--size-override 'emacs))
  (prettytex-typography-mode 1))

;;;###autoload
(defun prettytex-set-page-color (color)
  "Choose COLOR for this buffer.  With a prefix or nil, follow the default.
Use ‘default’ to follow the Emacs theme, or ‘white’ or ‘black’ to fix the page."
  (interactive
   (list (unless current-prefix-arg
           (intern (completing-read "Page color: " '("default" "white" "black") nil t)))))
  (unless (memq color '(nil default white black))
    (user-error "Unknown page color %s" color))
  (unless (derived-mode-p 'org-mode 'LaTeX-mode)
    (user-error "This command requires Org or AUCTeX"))
  (setq prettytex--page-choice color)
  (if (not prettytex-typography-mode)
      (prettytex--start-for-font-or-color)
    (let ((previous prettytex--page-background))
      (prettytex--refresh-faces)
      (prettytex--page-changed previous))))

(defun prettytex--read-font (&optional prompt)
  (unless (display-graphic-p) (user-error "Use a graphical frame to select fonts"))
  (completing-read (or prompt "Font family: ") (font-family-list) nil t))

(defun prettytex--refresh-fonts ()
  (if prettytex-typography-mode
      (progn
        (prettytex--refresh-faces)
        (when prettytex--adapter (prettytex--recenter)))
    (prettytex--start-for-font-or-color)))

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
     (setq prettytex--font-adjustments
           (plist-put prettytex--font-adjustments ,key family))
     (prettytex--refresh-fonts)))

(prettytex--font-command prettytex-set-text-font :text-font)
(prettytex--font-command prettytex-set-heading-font :heading-font)
(prettytex--font-command prettytex-set-math-font :math-font)
(prettytex--font-command prettytex-set-code-font :code-font)

(defun prettytex--current-points ()
  "Return the current base size, before any text-scale-mode adjustment."
  (or (prettytex--size-points)
      (let* ((frame (prettytex--size-frame))
             (base (face-attribute 'default :height frame t)))
        (if (and (display-graphic-p frame) (numberp base))
            (/ base (* 10.0 (prettytex--point-factor frame)))
          14))))

;;;###autoload
(defun prettytex-set-font-size (points)
  "Set this buffer's body size to POINTS.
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

(defun prettytex--apply-typography (size page fonts &optional adjustments)
  "Apply SIZE, PAGE, FONTS and ADJUSTMENTS in one face refresh.
Nil values follow the configured defaults."
  (setq prettytex--size-override size prettytex--page-choice page
        prettytex--font-choice fonts prettytex--font-adjustments adjustments)
  (prettytex-typography-mode 1))

(defun prettytex-preview-typography ()
  "Show the bundled demonstration with the current typography."
  (interactive)
  (let ((size prettytex--size-override)
        (page prettytex--page-choice)
        (choice prettytex--font-choice)
        (fonts (copy-sequence prettytex--font-adjustments)))
    (find-file prettytex--demo-file)
    (prettytex-org-mode 1)
    (prettytex--apply-typography size page choice fonts)))

(provide 'prettytex-typography)
;;; prettytex-typography.el ends here
