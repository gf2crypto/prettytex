;;; prettytex-org-appearance.el --- Optional presentation of Org markup -*- lexical-binding: t; -*-

;;; Commentary:
;; One line at a time, independently of math parsing and typography.
;; Org retains ownership of folds, tags and the underlying document.

;;; Code:
(require 'org)
(require 'org-element)
(require 'jit-lock)
(require 'cl-lib)

(defgroup prettytex-org-appearance nil
  "Optional presentation of Org markup."
  :group 'prettytex)

(require 'prettytex-environments)
(require 'prettytex-fold)
(defvar org-latex-default-class)
(declare-function org-export-read-attribute "ox" (attribute element &optional property))

(defcustom prettytex-block-start 'label
  "How to show beginning lines."
  :type '(choice (const label) (const source) (const hide)))
(defcustom prettytex-block-end 'hide
  "How to show closing lines."
  :type '(choice (const hide) (const source) (const label)))
(defcustom prettytex-block-border t
  "Show a left rule in the color of the block heading."
  :type 'boolean)
(defcustom prettytex-block-indent 0
  "Number of additional spaces before block lines."
  :type 'natnum)
(defcustom prettytex-org-appearance-features '(blocks preamble)
  "Select independent changes to the current buffer's Org presentation."
  :type '(set (const blocks) (const stars) (const tags) (const muted-tags)
              (const preamble) (const export) (const properties)
              (const drawers) (const comments) (const emphasis)
              (const metadata) (const prose)))

(defface prettytex-block-border-face '((t nil))
  "Optional override for the color of all block borders.")

(defvar prettytex-org-appearance-mode)
(defvar-local prettytex-org--labels-ru nil)
(defvar-local prettytex-org--label-class nil)
(defvar-local prettytex-org--slides nil)

(defun prettytex-org--slides-p ()
  "Recognize a slide deck even before the export template is available."
  (or (equal (plist-get prettytex--build-presentation :class) "beamer")
      (plist-get prettytex--build-presentation :beamer)
      (equal (bound-and-true-p prettytex-org--export-class) "beamer")
      (save-match-data
        (save-excursion
          (goto-char (point-min))
          (let ((case-fold-search t))
            (cl-loop while (re-search-forward
                            (rx bol (* blank) "#+" (or "startup" "latex_class") ":"
                                (* nonl) symbol-start "beamer" symbol-end) nil t)
                     thereis (eq (org-element-type (org-element-at-point)) 'keyword)))))))

(defvar-local prettytex-org--revealed nil)
(defvar-local prettytex-org--saved-emphasis nil)

(defun prettytex-org--appearance-mark (beg end text &optional face)
  ;; Org leaves just the newline before the next heading visible when
  ;; folding a subtree.  Keep it outside compact markup even when the
  ;; overlay is installed before the user folds the subtree.
  (when (and (or (equal text "") (eq text prettytex--noindent-mark))
             (eq (char-before end) ?\n)
             (save-excursion (goto-char end) (org-at-heading-p))
             (not (save-excursion (goto-char beg) (org-before-first-heading-p))))
    (setq end (1- end)))
  (when (< beg end)
    (let ((ov (make-overlay beg end nil t nil)))
      (overlay-put ov 'prettytex-org-appearance t)
      (overlay-put ov 'evaporate t)
      (overlay-put ov 'priority '(nil . 30))
      (overlay-put ov 'prettytex-org-label text)
      (when text (overlay-put ov 'display text))
      (when face (overlay-put ov 'face face))
      ov)))

(defun prettytex-org--appearance-move ()
  "Reveal markup anywhere on the line being edited."
  (let ((beg (line-beginning-position)) (end (line-end-position)))
    (dolist (ov prettytex-org--revealed)
      (when (overlay-buffer ov)
        (overlay-put ov 'invisible nil)
        (overlay-put ov 'display (overlay-get ov 'prettytex-org-label))))
    (setq prettytex-org--revealed nil)
    (dolist (ov (overlays-in beg end))
      (when (and (overlay-get ov 'prettytex-org-appearance)
                 (overlay-get ov 'prettytex-org-label)
                 (or (not (overlay-get ov 'prettytex-org-punctuation))
                     (and (<= (overlay-start ov) (point) (overlay-end ov))
                          ;; The first letter after a paragraph marker is
                          ;; already part of the text being edited.
                          (or (< (point) (overlay-end ov))
                              (not (eq (overlay-get ov 'prettytex-org-label)
                                       prettytex--noindent-mark))))))
        (push ov prettytex-org--revealed)
        ;; org-modern hides the directive prefix with a text property.
        ;; Mask that category only while editing, leaving Org folds alone.
        (when (eq (get-text-property (overlay-start ov) 'invisible) 'org-modern)
          (overlay-put ov 'invisible 'prettytex-org-visible))
        (overlay-put ov 'display nil)))))

(defun prettytex-org--proof-mark (block)
  (and prettytex-proof-end
       (save-excursion
         (goto-char (or (org-element-property :contents-begin block) (point)))
         (not (re-search-forward
               prettytex--proof-mark-regexp
               (or (org-element-property :contents-end block) (point)) t)))
       prettytex-proof-end))

(defun prettytex-org--block-prefix (face)
  "Build a single rule for both physical and wrapped lines."
  (concat
   (when prettytex-block-border
     (let ((style (list 'prettytex-block-border-face face)))
       (if (and (display-graphic-p) (fboundp 'define-fringe-bitmap)
                (> (car (window-fringes)) 0))
           (progn
             (unless (fringe-bitmap-p 'prettytex-org--rule)
               (define-fringe-bitmap 'prettytex-org--rule [60] nil 8 '(top t)))
             (concat
              (propertize " " 'display
                          (list 'left-fringe 'prettytex-org--rule
                                (if (eq (face-attribute 'prettytex-block-border-face
                                                        :foreground) 'unspecified)
                                    face 'prettytex-block-border-face)))
              " "))
         (propertize "│ " 'face style))))
   (make-string prettytex-block-indent ?\s)))

(defun prettytex-org--block-rule (name)
  (when (or (assoc (string-remove-suffix "*" name) prettytex-block-labels)
            (assoc name prettytex-environment-rules))
    (let ((prettytex-block-language (if prettytex-org--labels-ru 'ru 'en)))
      (prettytex--resolve-environment name nil))))

(defun prettytex-org--block-note (block entry)
  "Read a single title passed to the environment by Org's LaTeX exporter."
  (when (and (plist-get entry :argument) (org-element-property :attr_latex block))
    (require 'ox)
    (when-let* ((options (org-export-read-attribute :attr_latex block :options))
                (pattern (if (eq (plist-get entry :argument) 'required)
                             (rx bos "{" (group (+ (not (any "{}\n")))) "}" eos)
                           (rx bos "[" (group (+ (not (any "[]\n")))) "]" eos)))
                ((string-match pattern options)))
      (match-string-no-properties 1 options))))

(defun prettytex-org--decorate-block (block beg end compact)
  (when-let* ((name (downcase (org-element-property :type block)))
              (entry (prettytex-org--block-rule name))
              ;; Org includes affiliated keywords and trailing blank lines.
              (start (org-element-property :post-affiliated block))
              ((>= beg start))
              ((or (= beg start) (< beg (or (org-element-property :contents-end block) start))
                   (looking-at-p "[ \t]*#\\+end_"))))
    (let* ((open (= beg start))
           (close (and (not open) (>= beg (or (org-element-property :contents-end block) start))))
           (custom-end (and close (plist-member entry :end-display)))
           (ending (plist-get entry :end-display))
           (style (cond (open prettytex-block-start)
                        (custom-end (if (eq ending 'source) 'source 'hide))
                        (close prettytex-block-end)))
           (face (plist-get entry :face))
           (title (plist-get entry :title))
           (note (and open (eq style 'label) (prettytex-org--block-note block entry)))
           (mark (cond ((and close (plist-get entry :proof))
                        (let ((prettytex-proof-end
                               (if custom-end ending prettytex-proof-end)))
                          (prettytex-org--proof-mark block)))
                       (custom-end ending)))
           (label (cond ((eq style 'source) nil)
                        (mark mark)
                        ((eq style 'hide) "")
                        ((eq style 'label) (concat title (when note (concat " (" note ")")) "."))))
           (prefix (if (equal label "") "" (prettytex-org--block-prefix face)))
           (ov (when (or label (not (string-empty-p prefix)))
                 (prettytex-org--appearance-mark
                  beg (if (or (null label) (and compact (equal label "")))
                          (min (point-max) (1+ end)) end)
                  (when label
                    (propertize label 'face (if mark 'prettytex-proof-end-face face)))))))
      (when (and ov (or prettytex-block-border (> prettytex-block-indent 0)))
        ;; Override org-modern's fringe only here.  Its properties remain
        ;; intact beneath the overlay and reappear when the mode is disabled.
        (dolist (prop '(line-prefix wrap-prefix))
          (let ((indent (and (bound-and-true-p org-indent-mode)
                             (get-text-property beg prop))))
            (overlay-put ov prop (if (stringp indent) (concat prefix indent) prefix))))))))

(defun prettytex-org--prose-line (item end)
  "Show paragraph prefixes, soft line breaks and punctuation in Org prose."
  (unless (eq prettytex-display 'source)
    (let ((beg (point)))
      (skip-chars-forward " \t" end)
      (when-let* ((stop (prettytex--noindent-end))
                  (context (org-element-context item))
                  ((eq (org-element-type context) 'latex-fragment))
                  ((= (point) (org-element-property :begin context)))
                  (ov (prettytex-org--appearance-mark beg stop prettytex--noindent-mark)))
        (overlay-put ov 'help-echo prettytex--noindent-help)
        (overlay-put ov 'prettytex-org-punctuation t)))
    (while (re-search-forward prettytex--prose-token end t)
      (let ((a (match-beginning 0)) (b (point)))
        (when-let* ((symbol (prettytex--prose-symbol a b))
                    ((not (eq (char-before a) ?\\)))
                    ;; Only a tie between words, never a home directory.
                    ((or (not (eq (char-after a) ?~))
                         (and (not (memq (char-before a) '(nil ?\s ?\t ?\n)))
                              (not (memq (char-after b) '(nil ?\s ?\t ?\n ?/))))))
                    ((save-excursion
                       (goto-char a)
                       (eq (org-element-type (org-element-context item)) 'paragraph))))
          (overlay-put (prettytex-org--appearance-mark a b symbol)
                       'prettytex-org-punctuation t)))))
  (goto-char end)
  (when (and (< (1+ end) (min (point-max) (org-element-property :contents-end item)))
             (not (get-char-property end 'prettytex-org-punctuation))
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
    (prettytex-org--appearance-mark end (1+ end) " ")))

(defun prettytex-org--fold-region ()
  "Group leading LaTeX export settings without reading body or source blocks."
  (goto-char (point-min))
  (let ((case-fold-search t) start end class keep latex)
    (while (and (not (eobp))
                (or (looking-at-p (rx (* blank) eol))
                    (looking-at
                     (rx (* blank) "#+" (group (or "title" "author" "date" "subtitle"
                                                   "language" "startup" "options" "setupfile"
                                                   "select_tags" "exclude_tags" "required_tags"
                                                   "cite_export" (seq "export_" (+ (or alpha "_")))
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
      (list start end (or class (bound-and-true-p prettytex-org--export-class)
                          (bound-and-true-p org-latex-default-class) "article")
            (nreverse keep)))))

(defun prettytex-org--fold-class (&rest _)
  "Reflect an asynchronous change of export class in the header."
  (when (and prettytex--fold-region (not prettytex--fold-dirty))
    (let ((class (or (bound-and-true-p prettytex-org--export-class)
                     (bound-and-true-p org-latex-default-class) "article")))
      (unless (equal class (nth 2 prettytex--fold-region))
        (setf (nth 2 prettytex--fold-region) class)
        (prettytex--fold-draw)))))

(defun prettytex-org--appearance-line (features)
  (let ((beg (point)) (end (line-end-position)) (case-fold-search t))
    (cond
     ((looking-at org-complex-heading-regexp)
      (when (match-beginning 5)
        (cond ((memq 'tags features)
               (prettytex-org--appearance-mark (match-beginning 5) (match-end 5) ""))
              ((memq 'muted-tags features)
               (prettytex-org--appearance-mark (match-beginning 5) (match-end 5) nil 'shadow))))
      (when (memq 'stars features)
        (cond
         ((memq 'prose features)
          (prettytex-org--appearance-mark beg (min end (1+ (match-end 1))) ""))
         ((not (bound-and-true-p org-modern-mode))
          (prettytex-org--appearance-mark beg (match-end 1) "›")))))
     ((or (looking-at-p "[ \t]*#") (memq 'prose features)
          (memq 'drawers features) (memq 'properties features) (memq 'comments features)
          (and (memq 'blocks features)
               (or prettytex-block-border (> prettytex-block-indent 0))))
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
          (save-excursion (prettytex-org--prose-line item end)))
        (cond
         ((and prettytex--fold-region
               (<= (car prettytex--fold-region) beg)
               (< beg (nth 1 prettytex--fold-region)))
          (when (and (not prettytex--fold-open) (not (eq prettytex-display 'source))
                     (looking-at (rx (* blank) "#+" (or "title" "author" "date" "subtitle")
                                     ":" (* blank))))
            (prettytex-org--appearance-mark beg (match-end 0) "")))
         ((and (not (eq prettytex-display 'source)) compact directive
               (looking-at-p (rx (* blank) "#+" (or "name" "attr_latex" "startup" "language") ":")))
          (prettytex-org--appearance-mark beg next ""))
         ((and (not (eq prettytex-display 'source)) compact directive
               (looking-at (rx (* blank) "#+" (or "title" "date" "author" "subtitle" "caption") ":" (* blank))))
          (prettytex-org--appearance-mark beg (match-end 0) ""))
         ((memq type '(src-block example-block export-block fixed-width)) nil)
         ((and (memq 'prose features) (= beg end) (< end next)
               (memq type '(paragraph headline special-block keyword section)))
          (let ((ov (prettytex-org--appearance-mark beg next nil '(:height 0.50))))
            (overlay-put ov 'line-spacing 0)))
         ;; A separate display replacement would keep an opened drawer hidden.
         ((and prettytex-org--slides drawer (eq (org-element-type drawer) 'property-drawer)))
         ((or (and drawer (memq (if (eq (org-element-type drawer) 'drawer)
                                    'drawers 'properties) features))
              (and (memq 'comments features) (memq type '(comment comment-block)))
              (and (eq type 'keyword)
                   (let ((key (org-element-property :key item)))
                     (or (and (not (eq prettytex-display 'source)) (memq 'preamble features)
                              (string-match-p "^[[:blank:]]*\\(SETUPFILE\\|LATEX_.*\\)$" key))
                         (and (memq 'export features)
                              (string-match-p "^\\(OPTIONS\\|EXPORT_.*\\|SELECT_TAGS\\|EXCLUDE_TAGS\\|REQUIRED_TAGS\\|CITE_EXPORT\\)$" key))))))
          (prettytex-org--appearance-mark beg (if compact next end) ""))
         ((and block (memq 'blocks features))
          (prettytex-org--decorate-block block beg end compact))))))))

(defun prettytex-org--appearance-fontify (start end)
  (prettytex--fold-update)
  (save-match-data
    (save-excursion
      (goto-char end)
      (setq end (line-end-position))
      (goto-char start)
      (beginning-of-line)
      (setq end (min (point-max) (1+ end)))
      (remove-overlays (point) end 'prettytex-org-appearance t)
      (while (< (point) end)
        (save-excursion (prettytex-org--appearance-line prettytex-org-appearance-features))
        (forward-line))))
  (prettytex-org--appearance-move)
  nil)

(defun prettytex-org--appearance-change (beg end _len)
  (save-excursion
    (goto-char beg)
    (let* ((local (and (bound-and-true-p prettytex-org-mode)
                       (bound-and-true-p prettytex-org--word-edit)))
           (from (line-beginning-position
                  (if (and (not local) (memq 'prose prettytex-org-appearance-features)) 0 1))))
      (goto-char end)
      (let* ((block (and (memq 'blocks prettytex-org-appearance-features)
                         (org-element-lineage (org-element-at-point) 'special-block t)))
             ;; Fontification already includes the newline.  Marking
             ;; it separately can trigger another JIT pass at redisplay.
             (to (or (and block (org-element-property :end block))
                     (and local (line-end-position))
                     (min (point-max) (1+ (line-end-position))))))
        ;; JIT replaces the surrounding lines together.  Until then keep
        ;; their height and the block border, but never hide inserted text.
        (dolist (ov (overlays-in beg end))
          (when (overlay-get ov 'prettytex-org-label)
            (delete-overlay ov)))
        (jit-lock-refontify from to)))))

(defun prettytex-org--refresh-block-rules ()
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (when prettytex-org-appearance-mode
        (save-restriction
          (widen)
          (remove-overlays (point-min) (point-max) 'prettytex-org-appearance t)
          (jit-lock-refontify))))))

(defconst prettytex-org--appearance-handlers
  '((prettytex--structure-changed-hook prettytex-org--refresh-block-rules)))

(defun prettytex-org--show-source ()
  ;; Source does not request another JIT pass.
  (when (eq prettytex-display 'source)
    (save-restriction
      (widen)
      (remove-overlays (point-min) (point-max) 'prettytex-org-punctuation t)
      (when prettytex--fold-region
        (remove-overlays (car prettytex--fold-region) (nth 1 prettytex--fold-region)
                         'prettytex-org-appearance t)))))

(defun prettytex-org--render-fold (beg end)
  "Reveal all keyword prefixes while the preamble is open."
  (remove-overlays beg end 'prettytex-org-appearance t)
  (jit-lock-refontify beg end)
  ;; org-modern hides #+ even on the first line where TAB must work.
  ;; Leave other text properties and the surrounding Org folds intact.
  (when (bound-and-true-p org-modern-mode)
    (save-excursion
      (goto-char beg)
      (while (re-search-forward (rx bol (* blank) (group "#+"))
                                (if prettytex--fold-open end (line-end-position)) t)
        (overlay-put (prettytex--fold-overlay (match-beginning 1) (match-end 1))
                     'invisible 'prettytex-org-visible)))))

(defun prettytex-org--appearance-off ()
  (prettytex--fold-stop)
  (remove-hook 'prettytex--fold-render-hook #'prettytex-org--render-fold t)
  (remove-hook 'prettytex-org--notation-updated-hook #'prettytex-org--fold-class t)
  (remove-hook 'prettytex-org--notation-updated-hook #'prettytex-org--update-labels t)
  (remove-hook 'prettytex--before-refresh-hook #'prettytex-org--show-source t)
  (prettytex--release-handlers 'prettytex-org--appearance-handlers)
  (remove-hook 'change-major-mode-hook #'prettytex-org--appearance-off t)
  (remove-hook 'post-command-hook #'prettytex-org--appearance-move t)
  (remove-hook 'after-change-functions #'prettytex-org--appearance-change t)
  (jit-lock-unregister #'prettytex-org--appearance-fontify)
  (save-restriction
    (widen)
    (remove-overlays (point-min) (point-max) 'prettytex-org-appearance t))
  (setq prettytex-org--revealed nil)
  (when prettytex-org--saved-emphasis
    (if (car prettytex-org--saved-emphasis)
        (setq-local org-hide-emphasis-markers (cdr prettytex-org--saved-emphasis))
      (kill-local-variable 'org-hide-emphasis-markers))
    (setq prettytex-org--saved-emphasis nil)
    (font-lock-flush)))

(defun prettytex-org--russian-labels-p ()
  "Prefer explicit language to a Cyrillic document title."
  (pcase prettytex-block-language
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
             (if-let* ((lang (prettytex--build-language)))
                 (eq lang 'ru)
               (and title (string-match-p "[А-Яа-яЁё]" title))))))))))

(defun prettytex-org--update-labels (&rest _)
  "Refresh existing headings after the selected export template is read."
  (save-restriction
    (widen)
    (let ((ru (and (prettytex-org--russian-labels-p) t))
          (class (plist-get prettytex--build-presentation :class))
          (slides (prettytex-org--slides-p)))
      (unless (and (eq ru prettytex-org--labels-ru) (equal class prettytex-org--label-class)
                   (eq slides prettytex-org--slides))
        (setq prettytex-org--labels-ru ru prettytex-org--label-class class
              prettytex-org--slides slides)
        (remove-overlays (point-min) (point-max) 'prettytex-org-appearance t)
        (remove-overlays (point-min) (point-max) 'prettytex-pseudocode t)
        (jit-lock-refontify)))))

;;;###autoload
(define-minor-mode prettytex-org-appearance-mode
  "Display selected Org markup without changing source or export."
  :lighter nil
  (when (or (not prettytex-org-appearance-mode)
            (memq #'prettytex-org--appearance-fontify jit-lock-functions))
    (prettytex-org--appearance-off))
  (when prettytex-org-appearance-mode
    (unless (derived-mode-p 'org-mode)
      (setq prettytex-org-appearance-mode nil)
      (user-error "This mode requires Org"))
    (add-hook 'prettytex-org--notation-updated-hook #'prettytex-org--update-labels nil t)
    (prettytex-org--update-labels)
    ;; Math can have rendered the first block before Org selected its language.
    (save-restriction
      (widen)
      (remove-overlays (point-min) (point-max) 'prettytex-pseudocode t))
    (add-hook 'prettytex--before-refresh-hook #'prettytex-org--show-source nil t)
    (when (memq 'preamble prettytex-org-appearance-features)
      (add-hook 'prettytex--fold-render-hook #'prettytex-org--render-fold nil t)
      (add-hook 'prettytex-org--notation-updated-hook #'prettytex-org--fold-class nil t)
      (prettytex--fold-start #'prettytex-org--fold-region))
    (when (memq 'emphasis prettytex-org-appearance-features)
      (setq prettytex-org--saved-emphasis
            (cons (local-variable-p 'org-hide-emphasis-markers) org-hide-emphasis-markers))
      (setq-local org-hide-emphasis-markers t)
      (font-lock-flush))
    (prettytex--use-handlers 'prettytex-org--appearance-handlers)
    (add-hook 'post-command-hook #'prettytex-org--appearance-move nil t)
    (add-hook 'after-change-functions #'prettytex-org--appearance-change 80 t)
    (add-hook 'change-major-mode-hook #'prettytex-org--appearance-off nil t)
    (jit-lock-register #'prettytex-org--appearance-fontify)
    (jit-lock-refontify)))

(defun prettytex-org-toggle-appearance-feature (feature)
  "Toggle FEATURE in the current Org buffer only."
  (interactive
   (list (intern (completing-read
                  "Toggle: " '(blocks stars tags muted-tags preamble export
                               properties drawers comments emphasis metadata prose) nil t))))
  (setq-local prettytex-org-appearance-features
              (if (memq feature prettytex-org-appearance-features)
                  (remq feature prettytex-org-appearance-features)
                (cons feature prettytex-org-appearance-features)))
  (prettytex-org-appearance-mode 1))

(provide 'prettytex-org-appearance)
;;; prettytex-org-appearance.el ends here
