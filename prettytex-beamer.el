;;; prettytex-beamer.el --- Edit Beamer frames in AUCTeX -*- lexical-binding: t; -*-

;;; Commentary:
;; Use the adapter's matched environments, never a second TeX scanner.
;; A heading owns its band and body tint.  The body is not a command:
;; point can enter it without revealing the heading or replacing any math.

;;; Code:
(require 'prettytex-latex)
(require 'prettytex-environments)

(declare-function prettytex--structure-at "prettytex-latex-appearance" (beg name))
(declare-function prettytex--structure-group "prettytex-latex-appearance" (&optional bracket))
(declare-function prettytex--structure-argument "prettytex-latex-appearance"
                  (beg end name start stop prefix suffix face))
(declare-function prettytex--structure-replace "prettytex-latex-appearance"
                  (beg end name display &optional face))
(declare-function prettytex--structure-part "prettytex-latex-appearance"
                  (owner beg end display &optional face include-start))
(declare-function prettytex--structure-move "prettytex-latex-appearance" ())
(declare-function prettytex--structure-fontify "prettytex-latex-appearance" (from to))
(defvar prettytex-latex-appearance-mode)
(defvar prettytex-latex-appearance-features)

(defgroup prettytex-beamer nil
  "Frame and block faces for Beamer documents."
  :group 'prettytex)

(defface prettytex-beamer-title
  '((((class color)) :background "#41458b" :foreground "white"
     :height 1.25 :weight bold :extend t)
    (t :weight bold :underline t))
  "Frame title.")
(defface prettytex-beamer-subtitle
  '((t :inherit prettytex-beamer-title :height 1.05 :weight normal))
  "Frame subtitle.")
(defface prettytex-beamer-end
  '((t :inherit shadow :strike-through t :extend t))
  "Rule separating frames.")
(defface prettytex-beamer-column
  '((t :inherit font-lock-type-face :weight bold))
  "Column boundary and width.")

(defmacro prettytex-beamer--palette (role accent light dark)
  "Define customizable heading, border and body faces for ROLE."
  (let ((face (lambda (suffix) (intern (format "prettytex-beamer-%s-%s" role suffix)))))
    `(progn
       (defface ,(funcall face "title")
         '((((class color)) :background ,accent :foreground "white" :weight bold :extend t)
           (t :weight bold))
         ,(format "Heading of a Beamer %s." role) :group 'prettytex-beamer)
       (defface ,(funcall face "line")
         '((((class color)) :foreground ,accent) (t :weight bold))
         ,(format "Left rule of a Beamer %s." role) :group 'prettytex-beamer)
       (defface ,(funcall face "body")
         '((((class color) (background dark)) :background ,dark :extend t)
           (((class color)) :background ,light :extend t)
           (t nil))
         ,(format "Body of a Beamer %s." role) :group 'prettytex-beamer)
       (put ',(funcall face "body") 'prettytex-page-tints (cons ,light ,dark)))))

(prettytex-beamer--palette block "#2462aa" "#eaf2fe" "#202e47")
(prettytex-beamer--palette example "#167053" "#e5f6ef" "#193932")
(prettytex-beamer--palette alert "#b43e46" "#ffedeb" "#45282f")

(defconst prettytex-beamer--bodies
  '(prettytex-beamer-block-body prettytex-beamer-example-body prettytex-beamer-alert-body))

(defconst prettytex-beamer--commands
  '("frametitle" "framesubtitle" "column" "pause" "alert" "uncover" "visible"))

(defconst prettytex-beamer--step
  (rx (* blank) "<" (+ (not (any "<>\n%{}"))) ">"))

(defun prettytex-beamer--skip-step (&optional listp)
  "Advance over a step, also accepting a default step for a LISTP environment."
  (when (or (looking-at prettytex-beamer--step)
            (and listp (looking-at (concat "[ \t]*\\[" prettytex-beamer--step "\\]"))))
    (goto-char (match-end 0))))

(defvar-local prettytex-beamer--index nil)
(defvar-local prettytex-beamer--frames [])
(defvar-local prettytex-beamer--edited nil)

(defun prettytex-beamer--enabled-p ()
  (and (memq 'beamer prettytex-latex-appearance-features)
       (or (equal (plist-get prettytex--build-presentation :class) "beamer")
           (plist-get prettytex--build-presentation :beamer))))

(defun prettytex-beamer--frame (pos)
  "Return the matched frame enclosing POS, including its delimiters."
  (when (prettytex-beamer--enabled-p)
    (prettytex-latex--excluded-end pos)
    (unless (eq prettytex-beamer--index prettytex-latex--pairs)
      (setq prettytex-beamer--index prettytex-latex--pairs
            prettytex-beamer--frames
            (vconcat (cl-loop for entry across prettytex-latex--pairs
                              when (and (equal (cadr entry) "frame")
                                        (eq (car entry) (nth 2 entry)))
                              collect entry))))
    (when (> (length prettytex-beamer--frames) 0)
      (let ((entry (aref prettytex-beamer--frames
                         (prettytex--checkpoint prettytex-beamer--frames pos))))
        (when (and (<= (point-min) (car entry) pos) (< pos (nth 5 entry))
                   (<= (nth 5 entry) (point-max)))
          (cdr entry))))))

(defun prettytex-beamer--before-change (beg end)
  "Keep the old frame bounds in case a delimiter disappears."
  (setq prettytex-beamer--edited nil)
  (when (and (memq prettytex-display '(pretty hybrid)) (prettytex-beamer--enabled-p))
    (let ((first (prettytex-beamer--frame beg))
          (last (prettytex-beamer--frame end)))
      (when (or first last)
        (setq prettytex-beamer--edited
              (cons (nth 1 (or first last)) (nth 4 (or last first))))))))

(defun prettytex-beamer--change-region (from to)
  "Revisit both markers after a structural edit, not on ordinary typing."
  (when (prettytex-beamer--enabled-p)
    (when (or (not prettytex-latex--excluded)
              (save-excursion
                (goto-char from)
                (re-search-forward (rx "\\" (or "begin" "end") (* blank) "{") to t))
              (cl-some (lambda (ov) (or (overlay-get ov 'prettytex-frame-fold)
                                        (overlay-get ov 'prettytex-frame-heading)))
                       (overlays-in from to)))
      (let* ((new (prettytex-beamer--frame from))
             (start (min from (or (car prettytex-beamer--edited) from) (or (nth 1 new) from)))
             (stop (max to (or (cdr prettytex-beamer--edited) to) (or (nth 4 new) to))))
        (remove-overlays start stop 'prettytex-frame-fold t)
        (cons start stop)))))

(defun prettytex-beamer--ancestors (from)
  "Restore headers above a JIT slice starting inside a colored block."
  (when-let* ((frame (prettytex-beamer--frame from)))
    (cl-loop for i from (prettytex--checkpoint prettytex-latex--pairs (nth 1 frame))
             below (length prettytex-latex--pairs)
             for entry = (aref prettytex-latex--pairs i)
             for start = (car entry)
             while (< start from)
             when (and (eq start (nth 2 entry)) (<= from (nth 5 entry))
                       (not (get-char-property start 'prettytex-structure)))
             do (save-excursion
                  (goto-char start)
                  (prettytex--structure-at start "begin")))))

(defconst prettytex-beamer--map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "TAB") #'prettytex-toggle-frame)
    (define-key map [tab] #'prettytex-toggle-frame)
    map))

(defun prettytex-beamer--band (owner face &optional block)
  "Extend FACE to the right margin and return the end of the band."
  (when owner
    (let* ((beg (overlay-start owner)) (end (overlay-end owner))
           (stop (save-excursion
                   (goto-char end)
                   (if (looking-at (rx (* blank) (? "\\label{" (+ (not (any "{}\n"))) "}")
                                       (* blank) eol))
                       (min (point-max) (1+ (line-end-position)))
                     end)))
           (band (prettytex--structure-part owner beg stop nil face)))
      (when block
        (overlay-put band 'line-prefix "  ")
        (overlay-put band 'wrap-prefix "  "))
      (when (memq face '(prettytex-beamer-title prettytex-beamer-subtitle))
        (overlay-put owner 'keymap prettytex-beamer--map)
        (overlay-put owner 'prettytex-frame-heading t)
        (overlay-put owner 'help-echo "TAB: toggle frame"))
      stop)))

(defun prettytex-beamer--block (owner close name rule)
  "Decorate the existing heading OWNER without replacing its argument."
  (when owner
    (pcase-let* ((`(,title ,body ,line)
                  (cond
                   ((or (equal name "exampleblock")
                        (memq (plist-get rule :face) '(prettytex-example-face prettytex-proof-face)))
                    '(prettytex-beamer-example-title prettytex-beamer-example-body prettytex-beamer-example-line))
                   ((or (equal name "alertblock")
                        (memq (plist-get rule :face) '(prettytex-theorem-face prettytex-lemma-face)))
                    '(prettytex-beamer-alert-title prettytex-beamer-alert-body prettytex-beamer-alert-line))
                   (t '(prettytex-beamer-block-title prettytex-beamer-block-body prettytex-beamer-block-line))))
                 (prefix (concat " " (propertize "▎" 'face line) " ")))
      (dolist (part (overlay-get owner 'prettytex-parts))
        (overlay-put part 'face title))
      (when-let* ((start (prettytex-beamer--band owner title t))
                  (ov (prettytex--structure-part owner start close nil body t)))
        (overlay-put ov 'priority '(nil . -1))
        (overlay-put ov 'line-prefix prefix)
        (overlay-put ov 'wrap-prefix prefix)))))

(defun prettytex-beamer--options (count)
  "Read one literal step specification and up to COUNT bracket arguments."
  (unless (prettytex-beamer--skip-step)
    (when (looking-at-p "[ \t]*<") (throw 'incomplete nil)))
  (dotimes (_ count)
    (skip-chars-forward " \t")
    (when (eq (char-after) ?\[)
      (unless (prettytex--structure-group t) (throw 'incomplete nil)))))

(defun prettytex-beamer--argument (beg name bounds face &optional prefix)
  (prettytex--structure-argument beg (1+ (cdr bounds)) name
                                (car bounds) (cdr bounds) (or prefix "") "" face))

(defun prettytex-beamer--command (beg name frame)
  "Render an inline command inside FRAME, leaving alternatives explicit."
  (save-restriction
    (narrow-to-region (point-min) (nth 3 frame))
    (catch 'incomplete
      (prettytex-beamer--options (if (member name '("column" "frametitle" "pause")) 1 0))
      (if (equal name "pause")
          (progn
            (skip-chars-backward " \t" beg)
            (prettytex--structure-replace beg (point) name ""))
        (when-let* ((bounds (prettytex--structure-group)))
          (pcase name
            ((or "frametitle" "framesubtitle")
             (prettytex-beamer--band
              (prettytex-beamer--argument beg name bounds nil)
              (if (equal name "frametitle") 'prettytex-beamer-title 'prettytex-beamer-subtitle)))
            ("column" (prettytex-beamer--argument beg name bounds 'prettytex-beamer-column "▏ "))
            (_ (prettytex-beamer--argument beg name bounds
                                           (when (equal name "alert") 'prettytex-alert-face)))))))))

(defun prettytex-beamer--frame-heading (beg stop bounds subtitle)
  "Style the title and optional second braced argument independently."
  (if (and (not bounds) (looking-at-p (rx "\\frametitle" (not (in "a-zA-Z@")))))
      (prettytex--structure-replace beg stop "frame" "")
    (prettytex-beamer--band
     (if bounds (prettytex-beamer--argument beg "frame" bounds nil)
       (prettytex--structure-replace beg stop "frame" " "))
     'prettytex-beamer-title)
    (when subtitle
      (let* ((open (1- (car subtitle)))
             (prefix (if (<= open (save-excursion (goto-char stop) (line-end-position)))
                         "  ·  " "")))
        (prettytex-beamer--band
         (prettytex-beamer--argument open "framesubtitle" subtitle nil prefix)
         'prettytex-beamer-subtitle)))))

(defun prettytex-beamer--environment (beg name open inside close end)
  "Render paired frame, block and column markers.  Validate both ends alike."
  (goto-char inside)
  (catch 'incomplete
    (let* ((frame (equal name "frame"))
           (columns (equal name "columns"))
           (column (equal name "column"))
           (bounds
            (save-restriction
              (narrow-to-region (point-min) close)
              (prettytex-beamer--options (cond (frame 2) ((or column columns) 1) (t 0)))
              (unless columns
                (skip-chars-forward " \t\n")
                (when (or (not frame) (eq (char-after) ?{))
                  (or (prettytex--structure-group) (throw 'incomplete nil))))))
           (stop (if bounds (1+ (cdr bounds))
                   (save-excursion (skip-chars-backward " \t\n" inside) (point))))
           (subtitle (when (and frame bounds)
                       (save-restriction
                         (narrow-to-region (point-min) close)
                         (skip-chars-forward " \t\n")
                         (when (eq (char-after) ?{)
                           (or (prettytex--structure-group) (throw 'incomplete nil)))))))
      (cond
       ((/= beg open)
        (if frame
            (let* ((alone (save-excursion
                            (goto-char beg)
                            (and (progn (skip-chars-backward " \t") (bolp))
                                 (progn (goto-char end) (looking-at-p "[ \t]*$")))))
                   (rule (if (and alone (display-graphic-p)) '(space :align-to right) "────"))
                   (owner (prettytex--structure-replace beg end name rule 'prettytex-beamer-end)))
              (when (and owner alone (< end (point-max)))
                (overlay-put (prettytex--structure-part owner end (1+ end) nil)
                             'line-spacing 6)))
          (prettytex--structure-replace beg end name "")))
       (frame (prettytex-beamer--frame-heading beg stop bounds subtitle))
       (columns (prettytex--structure-replace beg stop name ""))
       (column (prettytex-beamer--argument beg name bounds 'prettytex-beamer-column "▏ "))
       (t (prettytex-beamer--block (prettytex-beamer--argument beg name bounds nil)
                                   close name nil))))))

(defun prettytex-beamer--unfold (ov)
  (delete-overlay ov)
  (prettytex--structure-move))

;;;###autoload
(defun prettytex-toggle-frame ()
  "Fold or reopen the current Beamer frame, keeping its heading visible."
  (interactive)
  (let* ((frame (and (bound-and-true-p prettytex-latex-appearance-mode)
                     (memq prettytex-display '(pretty hybrid))
                     (prettytex-beamer--frame (point))))
         (start (nth 1 frame)) (end (nth 4 frame)))
    (unless frame (user-error "No complete Beamer frame here"))
    (if-let* ((fold (cl-find-if (lambda (ov) (overlay-get ov 'prettytex-frame-fold))
                                (overlays-in start end))))
        (prettytex-beamer--unfold fold)
      (prettytex--structure-fontify start end)
      (let* ((heads (cl-remove-if-not (lambda (ov) (overlay-get ov 'prettytex-frame-heading))
                                      (overlays-in start end)))
             (last (when heads (apply #'max (mapcar #'overlay-end heads)))))
        (unless (and last (< last end)) (user-error "No visible frame heading"))
        (goto-char (apply #'min (mapcar #'overlay-start heads)))
        (let ((ov (make-overlay last end nil t nil)))
          (dolist (head heads) (overlay-put head 'prettytex-folded-into ov))
          (overlay-put ov 'prettytex-appearance t)
          (overlay-put ov 'prettytex-frame-fold t)
          (overlay-put ov 'isearch-open-invisible #'prettytex-beamer--unfold)
          (overlay-put ov 'invisible t)
          (overlay-put ov 'before-string (propertize "  …" 'face 'shadow))
          (prettytex--structure-move))))))

(provide 'prettytex-beamer)
;;; prettytex-beamer.el ends here
