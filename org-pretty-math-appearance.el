;;; org-pretty-math-appearance.el --- Optional presentation of Org markup -*- lexical-binding: t; -*-

;;; Commentary:
;; One line at a time, independently of math parsing and typography.
;; Org retains ownership of folds, tags and the underlying document.

;;; Code:
(require 'org)
(require 'org-element)
(require 'jit-lock)
(require 'cl-lib)

(defgroup org-pretty-math-appearance nil
  "Optional presentation of Org markup."
  :group 'org)

(require 'prettytex-environments)
(require 'prettytex-fold)
(defvar org-latex-default-class)

(defcustom org-pretty-math-block-start 'label
  "How to show beginning lines."
  :type '(choice (const label) (const source) (const hide)))
(defcustom org-pretty-math-block-end 'hide
  "How to show closing lines."
  :type '(choice (const hide) (const source) (const label)))
(defcustom org-pretty-math-block-border t
  "Show a left rule in the color of the block heading."
  :type 'boolean)
(defcustom org-pretty-math-block-indent 0
  "Number of additional spaces before block lines."
  :type 'natnum)
(defcustom org-pretty-math-appearance-features '(blocks preamble)
  "Select independent changes to the current buffer's Org presentation."
  :type '(set (const blocks) (const stars) (const tags) (const muted-tags)
              (const preamble) (const export) (const properties)
              (const drawers) (const comments) (const emphasis)
              (const metadata) (const prose)))

(defface org-pretty-math-block-border-face '((t nil))
  "Optional override for the color of all block borders.")

(defvar org-pretty-math-appearance-mode)
(defvar-local org-pretty-math--labels-ru nil)
(defvar-local org-pretty-math--revealed nil)
(defvar-local org-pretty-math--saved-emphasis nil)

(defun org-pretty-math--appearance-mark (beg end text &optional face)
  (when (< beg end)
    (let ((ov (make-overlay beg end nil t nil)))
      (overlay-put ov 'org-pretty-math-appearance t)
      (overlay-put ov 'evaporate t)
      (overlay-put ov 'priority '(nil . 30))
      (overlay-put ov 'org-pretty-math-label text)
      (when text (overlay-put ov 'display text))
      (when face (overlay-put ov 'face face))
      ov)))

(defun org-pretty-math--appearance-move ()
  "Reveal markup anywhere on the line being edited."
  (let ((beg (line-beginning-position)) (end (line-end-position)))
    (dolist (ov org-pretty-math--revealed)
      (when (overlay-buffer ov)
        (overlay-put ov 'invisible nil)
        (overlay-put ov 'display (overlay-get ov 'org-pretty-math-label))))
    (setq org-pretty-math--revealed nil)
    (dolist (ov (overlays-in beg end))
      (when (and (overlay-get ov 'org-pretty-math-appearance)
                 (overlay-get ov 'org-pretty-math-label)
                 (or (not (overlay-get ov 'org-pretty-math-dash))
                     (<= (overlay-start ov) (point) (overlay-end ov))))
        (push ov org-pretty-math--revealed)
        ;; org-modern hides the directive prefix with a text property.
        ;; Mask that category only while editing, leaving Org folds alone.
        (when (eq (get-text-property (overlay-start ov) 'invisible) 'org-modern)
          (overlay-put ov 'invisible 'org-pretty-math-visible))
        (overlay-put ov 'display nil)))))

(defun org-pretty-math--proof-mark (block)
  (and org-pretty-math-proof-end
       (save-excursion
         (goto-char (or (org-element-property :contents-begin block) (point)))
         (not (re-search-forward
               prettytex--proof-mark-regexp
               (or (org-element-property :contents-end block) (point)) t)))
       org-pretty-math-proof-end))

(defun org-pretty-math--block-prefix (face)
  "Build a single rule for both physical and wrapped lines."
  (concat
   (when org-pretty-math-block-border
     (let ((style (list 'org-pretty-math-block-border-face face)))
       (if (and (display-graphic-p) (fboundp 'define-fringe-bitmap)
                (> (car (window-fringes)) 0))
           (progn
             (unless (fringe-bitmap-p 'org-pretty-math--rule)
               (define-fringe-bitmap 'org-pretty-math--rule [60] nil 8 '(top t)))
             (concat
              (propertize " " 'display
                          (list 'left-fringe 'org-pretty-math--rule
                                (if (eq (face-attribute 'org-pretty-math-block-border-face
                                                        :foreground) 'unspecified)
                                    face 'org-pretty-math-block-border-face)))
              " "))
         (propertize "│ " 'face style))))
   (make-string org-pretty-math-block-indent ?\s)))

(defun org-pretty-math--block-rule (name)
  (when (or (assoc name org-pretty-math-block-labels)
            (assoc name prettytex-environment-rules))
    (let ((org-pretty-math-block-language (if org-pretty-math--labels-ru 'ru 'en)))
      (prettytex--resolve-environment name nil))))

(defun org-pretty-math--decorate-block (block beg end compact)
  (when-let* ((name (downcase (org-element-property :type block)))
              (entry (org-pretty-math--block-rule name))
              ;; Org includes affiliated keywords and trailing blank lines.
              (start (org-element-property :post-affiliated block))
              ((>= beg start))
              ((or (= beg start) (< beg (or (org-element-property :contents-end block) start))
                   (looking-at-p "[ \t]*#\\+end_"))))
    (let* ((open (= beg start))
           (close (and (not open) (>= beg (or (org-element-property :contents-end block) start))))
           (custom-end (and close (plist-member entry :end-display)))
           (ending (plist-get entry :end-display))
           (style (cond (open org-pretty-math-block-start)
                        (custom-end (if (eq ending 'source) 'source 'hide))
                        (close org-pretty-math-block-end)))
           (face (plist-get entry :face))
           (title (plist-get entry :title))
           (mark (cond ((and close (plist-get entry :proof))
                        (let ((org-pretty-math-proof-end
                               (if custom-end ending org-pretty-math-proof-end)))
                          (org-pretty-math--proof-mark block)))
                       (custom-end ending)))
           (label (cond ((eq style 'source) nil)
                        (mark mark)
                        ((eq style 'hide) "")
                        ((eq style 'label) (concat title "."))))
           (prefix (if (equal label "") "" (org-pretty-math--block-prefix face)))
           (ov (when (or label (not (string-empty-p prefix)))
                 (org-pretty-math--appearance-mark
                  beg (if (or (null label) (and compact (equal label "")))
                          (min (point-max) (1+ end)) end)
                  (when label
                    (propertize label 'face (if mark 'org-pretty-math-proof-end-face face)))))))
      (when (and ov (or org-pretty-math-block-border (> org-pretty-math-block-indent 0)))
        ;; Override org-modern's fringe only here.  Its properties remain
        ;; intact beneath the overlay and reappear when the mode is disabled.
        (dolist (prop '(line-prefix wrap-prefix))
          (let ((indent (and (bound-and-true-p org-indent-mode)
                             (get-text-property beg prop))))
            (overlay-put ov prop (if (stringp indent) (concat prefix indent) prefix))))))))

(defun org-pretty-math--prose-line (item end)
  "Join soft line breaks and typeset dashes inside ordinary Org paragraphs."
  (let ((case-fold-search nil))
    (while (re-search-forward (rx "--" (? "-")) end t)
      (let* ((a (match-beginning 0)) (b (point))
             (dash (if (= (- b a) 3)
                       (and (memq (char-before a) '(?\s ?\t))
                            (memq (char-after b) '(?\s ?\t)) "—")
                     (and (char-before a) (char-after b)
                          (eq (char-syntax (char-before a)) ?w)
                          (eq (char-syntax (char-after b)) ?w) "–"))))
        (when (and dash (save-excursion
                          (goto-char a)
                          (eq (org-element-type (org-element-context item)) 'paragraph)))
          (overlay-put (org-pretty-math--appearance-mark a b dash)
                       'org-pretty-math-dash t)))))
  (goto-char end)
  (when (and (< (1+ end) (min (point-max) (org-element-property :contents-end item)))
             (not (memq (char-after (1+ end)) '(?\s ?\t ?\n)))
             (not (save-excursion
                    (beginning-of-line)
                    (looking-at-p (rx (* blank) (or "\\[" "\\]" "$$")))))
             (not (looking-at-p (rx "\n" (or "\\[" "$$"))))
             (not (save-excursion
                    (skip-chars-backward " \t")
                    (looking-back (rx (or "\\" "\\]" "$$")) (max (point-min) (- (point) 2)))))
             ;; Org may return the inline object just before the newline.
             (let ((context (org-element-context item)))
               (or (eq (org-element-type context) 'paragraph)
                   (<= (org-element-property :end context) end))))
    (org-pretty-math--appearance-mark end (1+ end) " ")))

(defun prettytex-org--fold-region ()
  "Group leading LaTeX export settings without reading body or source blocks."
  (goto-char (point-min))
  (let ((case-fold-search t) start end class keep latex)
    (while (and (not (eobp))
                (or (looking-at-p (rx (* blank) eol))
                    (looking-at
                     (rx (* blank) "#+" (group (or "title" "author" "date" "subtitle"
                                                   "language" "startup" "options" "setupfile"
                                                   (seq "latex_" (+ (or alpha "_")))))
                         ":" (* blank) (group (* nonl))))))
      (if (looking-at-p (rx (* blank) eol))
          (forward-line)
        (let ((key (downcase (match-string-no-properties 1)))
              (value (string-trim (match-string-no-properties 2)))
              (from (point)))
          (forward-line)
          (setq start (or start from) end (point))
          (cond ((member key '("title" "author" "date" "subtitle"))
                 (push (cons from end) keep))
                ((or (string-prefix-p "latex_" key) (equal key "setupfile"))
                 (setq latex t)
                 (when (equal key "latex_class") (setq class value)))))))
    (when latex
      (list start end (or class (bound-and-true-p org-pretty-math--export-class)
                          (bound-and-true-p org-latex-default-class) "article")
            (nreverse keep)))))

(defun prettytex-org--fold-class (&rest _)
  "Reflect an asynchronous change of export class in the header."
  (when (and prettytex--fold-region (not prettytex--fold-dirty))
    (let ((class (or (bound-and-true-p org-pretty-math--export-class)
                     (bound-and-true-p org-latex-default-class) "article")))
      (unless (equal class (nth 2 prettytex--fold-region))
        (setf (nth 2 prettytex--fold-region) class)
        (prettytex--fold-draw)))))

(defun org-pretty-math--appearance-line (features)
  (let ((beg (point)) (end (line-end-position)) (case-fold-search t))
    (cond
     ((looking-at org-complex-heading-regexp)
      (when (match-beginning 5)
        (cond ((memq 'tags features)
               (org-pretty-math--appearance-mark (match-beginning 5) (match-end 5) ""))
              ((memq 'muted-tags features)
               (org-pretty-math--appearance-mark (match-beginning 5) (match-end 5) nil 'shadow))))
      (when (memq 'stars features)
        (cond
         ((memq 'prose features)
          (org-pretty-math--appearance-mark beg (min end (1+ (match-end 1))) ""))
         ((not (bound-and-true-p org-modern-mode))
          (org-pretty-math--appearance-mark beg (match-end 1) "›")))))
     ((or (looking-at-p "[ \t]*#") (memq 'prose features)
          (memq 'drawers features) (memq 'properties features) (memq 'comments features)
          (and (memq 'blocks features)
               (or org-pretty-math-block-border (> org-pretty-math-block-indent 0))))
      (let* ((item (org-element-at-point))
             (type (org-element-type item))
             (drawer (org-element-lineage item '(drawer property-drawer) t))
             (block (org-element-lineage item 'special-block t))
             (compact (memq 'metadata features))
             (directive (or (eq type 'keyword)
                            (< beg (or (org-element-property :post-affiliated item) beg))))
             (next (min (point-max) (1+ end))))
        (when (and (memq 'prose features) (eq type 'paragraph)
                   (>= beg (org-element-property :contents-begin item))
                   (not (org-element-lineage item '(item verse-block))))
          (save-excursion (org-pretty-math--prose-line item end)))
        (cond
         ((and prettytex--fold-region
               (<= (car prettytex--fold-region) beg)
               (< beg (nth 1 prettytex--fold-region)))
          (when (and (not (eq prettytex-display 'source))
                     (looking-at (rx (* blank) "#+" (or "title" "author" "date" "subtitle")
                                     ":" (* blank))))
            (org-pretty-math--appearance-mark beg (match-end 0) "")))
         ((and (not (eq prettytex-display 'source)) compact directive
               (looking-at-p (rx (* blank) "#+" (or "name" "attr_latex" "startup" "language") ":")))
          (org-pretty-math--appearance-mark beg next ""))
         ((and (not (eq prettytex-display 'source)) compact directive
               (looking-at (rx (* blank) "#+" (or "title" "date" "author" "subtitle" "caption") ":" (* blank))))
          (org-pretty-math--appearance-mark beg (match-end 0) ""))
         ((memq type '(src-block example-block export-block fixed-width)) nil)
         ((and (memq 'prose features) (= beg end) (< end next)
               (memq type '(paragraph headline special-block keyword section)))
          (let ((ov (org-pretty-math--appearance-mark beg next nil '(:height 0.50))))
            (overlay-put ov 'line-spacing 0)))
         ((or (and drawer (memq (if (eq (org-element-type drawer) 'drawer)
                                    'drawers 'properties) features))
              (and (memq 'comments features) (memq type '(comment comment-block)))
              (and (eq type 'keyword)
                   (let ((key (org-element-property :key item)))
                     (or (and (not (eq prettytex-display 'source)) (memq 'preamble features)
                              (string-match-p "^[[:blank:]]*\\(SETUPFILE\\|LATEX_.*\\)$" key))
                         (and (memq 'export features)
                              (string-match-p "^\\(OPTIONS\\|EXPORT_.*\\|SELECT_TAGS\\|EXCLUDE_TAGS\\|REQUIRED_TAGS\\|CITE_EXPORT\\)$" key))))))
          (org-pretty-math--appearance-mark beg (if compact next end) ""))
         ((and block (memq 'blocks features))
          (org-pretty-math--decorate-block block beg end compact))))))))

(defun org-pretty-math--appearance-fontify (start end)
  (prettytex--fold-update)
  (save-match-data
    (save-excursion
      (goto-char end)
      (setq end (line-end-position))
      (goto-char start)
      (beginning-of-line)
      (setq end (min (point-max) (1+ end)))
      (remove-overlays (point) end 'org-pretty-math-appearance t)
      (while (< (point) end)
        (save-excursion (org-pretty-math--appearance-line org-pretty-math-appearance-features))
        (forward-line))))
  (org-pretty-math--appearance-move)
  nil)

(defun org-pretty-math--appearance-change (beg end _len)
  (save-excursion
    (goto-char beg)
    (let ((from (line-beginning-position (if (memq 'prose org-pretty-math-appearance-features) 0 1))))
      (goto-char end)
      (let* ((block (and (memq 'blocks org-pretty-math-appearance-features)
                         (org-element-lineage (org-element-at-point) 'special-block t)))
             (to (or (and block (org-element-property :end block))
                     (min (point-max) (1+ (line-end-position))))))
        (remove-overlays from to 'org-pretty-math-appearance t)
        (jit-lock-refontify from to)))))

(defun org-pretty-math--refresh-block-rules ()
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (when org-pretty-math-appearance-mode
        (save-restriction
          (widen)
          (remove-overlays (point-min) (point-max) 'org-pretty-math-appearance t)
          (jit-lock-refontify))))))

(defconst org-pretty-math--appearance-handlers
  '((prettytex--structure-changed-hook org-pretty-math--refresh-block-rules)))

(defun prettytex-org--show-preamble-source ()
  ;; Source does not request another JIT pass.  Retire hidden keyword
  ;; prefixes immediately, without changing presentation of the body.
  (when (and prettytex--fold-region (eq prettytex-display 'source))
    (save-restriction
      (widen)
      (remove-overlays (car prettytex--fold-region) (nth 1 prettytex--fold-region)
                       'org-pretty-math-appearance t))))

(defun org-pretty-math--appearance-off ()
  (prettytex--fold-stop)
  (remove-hook 'org-pretty-math--notation-updated-hook #'prettytex-org--fold-class t)
  (remove-hook 'prettytex--before-refresh-hook #'prettytex-org--show-preamble-source t)
  (prettytex--release-handlers 'org-pretty-math--appearance-handlers)
  (remove-hook 'change-major-mode-hook #'org-pretty-math--appearance-off t)
  (remove-hook 'post-command-hook #'org-pretty-math--appearance-move t)
  (remove-hook 'after-change-functions #'org-pretty-math--appearance-change t)
  (jit-lock-unregister #'org-pretty-math--appearance-fontify)
  (save-restriction
    (widen)
    (remove-overlays (point-min) (point-max) 'org-pretty-math-appearance t))
  (setq org-pretty-math--revealed nil)
  (when org-pretty-math--saved-emphasis
    (if (car org-pretty-math--saved-emphasis)
        (setq-local org-hide-emphasis-markers (cdr org-pretty-math--saved-emphasis))
      (kill-local-variable 'org-hide-emphasis-markers))
    (setq org-pretty-math--saved-emphasis nil)
    (font-lock-flush)))

(defun org-pretty-math--russian-labels-p ()
  "Prefer explicit language to a Cyrillic document title."
  (pcase org-pretty-math-block-language
    ('ru t)
    ('auto
     (save-excursion
       (save-match-data
         (goto-char (point-min))
         (let ((case-fold-search t) title)
           (catch 'language
             (while (re-search-forward
                     "^[ \t]*#\\+\\(language\\|title\\):[ \t]*\\(.*\\)$" nil t)
               (let ((key (downcase (match-string-no-properties 1)))
                     (value (match-string-no-properties 2)))
                 (when (eq (org-element-type (org-element-at-point)) 'keyword)
                   (if (equal key "language")
                       (throw 'language (string-match-p (rx string-start "ru" word-end) value))
                     (setq title value)))))
             (and title (string-match-p "[А-Яа-яЁё]" title)))))))))

;;;###autoload
(define-minor-mode org-pretty-math-appearance-mode
  "Display selected Org markup without changing source or export."
  :lighter nil
  (when (or (not org-pretty-math-appearance-mode)
            (memq #'org-pretty-math--appearance-fontify jit-lock-functions))
    (org-pretty-math--appearance-off))
  (when org-pretty-math-appearance-mode
    (unless (derived-mode-p 'org-mode)
      (setq org-pretty-math-appearance-mode nil)
      (user-error "This mode requires Org"))
    (setq org-pretty-math--labels-ru (org-pretty-math--russian-labels-p))
    (when (memq 'preamble org-pretty-math-appearance-features)
      (add-hook 'org-pretty-math--notation-updated-hook #'prettytex-org--fold-class nil t)
      (add-hook 'prettytex--before-refresh-hook #'prettytex-org--show-preamble-source nil t)
      (prettytex--fold-start #'prettytex-org--fold-region))
    (when (memq 'emphasis org-pretty-math-appearance-features)
      (setq org-pretty-math--saved-emphasis
            (cons (local-variable-p 'org-hide-emphasis-markers) org-hide-emphasis-markers))
      (setq-local org-hide-emphasis-markers t)
      (font-lock-flush))
    (prettytex--use-handlers 'org-pretty-math--appearance-handlers)
    (add-hook 'post-command-hook #'org-pretty-math--appearance-move nil t)
    (add-hook 'after-change-functions #'org-pretty-math--appearance-change 80 t)
    (add-hook 'change-major-mode-hook #'org-pretty-math--appearance-off nil t)
    (jit-lock-register #'org-pretty-math--appearance-fontify)
    (jit-lock-refontify)))

(defun org-pretty-math-toggle-appearance-feature (feature)
  "Toggle FEATURE in the current Org buffer only."
  (interactive
   (list (intern (completing-read
                  "Toggle: " '(blocks stars tags muted-tags preamble export
                               properties drawers comments emphasis metadata prose) nil t))))
  (setq-local org-pretty-math-appearance-features
              (if (memq feature org-pretty-math-appearance-features)
                  (remq feature org-pretty-math-appearance-features)
                (cons feature org-pretty-math-appearance-features)))
  (org-pretty-math-appearance-mode 1))

(provide 'org-pretty-math-appearance)
;;; org-pretty-math-appearance.el ends here
