;;; prettytex-beamer.el --- Edit Beamer frames in AUCTeX -*- lexical-binding: t; -*-

;;; Commentary:
;; Use the adapter's matched environments, never a second TeX scanner.
;; Style only the heading text.  The active theme supplies the accents,
;; and the editor keeps control of the body font, wrapping and margins.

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
                  (owner beg end display &optional face))
(declare-function prettytex--structure-move "prettytex-latex-appearance" ())
(declare-function prettytex--structure-fontify "prettytex-latex-appearance" (from to))
(defvar prettytex-latex-appearance-mode)
(defvar prettytex-latex-appearance-features)

(defgroup prettytex-beamer nil
  "Frame and block faces for Beamer documents."
  :group 'prettytex)

(defface prettytex-beamer-title
  '((t :inherit font-lock-type-face :height 1.15 :weight bold))
  "Frame title.")
(defface prettytex-beamer-subtitle
  '((t :inherit shadow :slant italic))
  "Frame subtitle.")
(defface prettytex-beamer-end
  '((t :inherit shadow :strike-through t))
  "Rule separating frames.")
(defface prettytex-beamer-column
  '((t :inherit shadow))
  "Column boundary and width.")
(defface prettytex-beamer-block-title
  '((t :weight semi-bold))
  "Ordinary block heading.")
(defface prettytex-beamer-example-title
  '((t :inherit success :weight semi-bold))
  "Example block heading.")
(defface prettytex-beamer-alert-title
  '((t :inherit warning :weight semi-bold))
  "Alert block heading.")

(defconst prettytex-beamer--commands
  '("frametitle" "framesubtitle" "column" "pause" "alert" "uncover" "visible" "only"))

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
  "Restore a multiline heading when JIT starts below its opening marker."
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

(defun prettytex-beamer--heading (owner face)
  "Give OWNER its heading FACE and a local folding key."
  (when owner
    (overlay-put owner 'face face)
    (overlay-put owner 'keymap prettytex-beamer--map)
    (overlay-put owner 'prettytex-frame-heading t)
    (overlay-put owner 'help-echo "TAB: toggle frame")))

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

(defun prettytex-beamer--only (beg)
  "Show the contents of an only command, separating adjacent variants."
  ;; A step can precede or follow the argument.
  (let ((step (eq (char-before) ?>)))
    (when-let* ((bounds (prettytex--structure-group)))
      (when (and (not step) (eq (char-after) ?<))
        (unless (prettytex-beamer--skip-step) (throw 'incomplete nil)))
      (let* ((previous (and (> beg (point-min))
                            (get-char-property (1- beg) 'prettytex-structure)))
             (prefix (if (equal previous "only") (propertize " · " 'face 'shadow) "")))
        (prettytex--structure-argument beg (point) "only"
                                      (car bounds) (cdr bounds) prefix "" nil)))))

(defun prettytex-beamer--command (beg name frame)
  "Render an inline command inside FRAME without selecting a slide."
  (save-restriction
    (narrow-to-region (point-min) (nth 3 frame))
    (catch 'incomplete
      (prettytex-beamer--options (if (member name '("column" "frametitle" "pause")) 1 0))
      (pcase name
        ("pause"
         (skip-chars-backward " \t" beg)
         (prettytex--structure-replace beg (point) name ""))
        ("only" (prettytex-beamer--only beg))
        (_
         (when-let* ((bounds (prettytex--structure-group)))
           (pcase name
             ((or "frametitle" "framesubtitle")
              (prettytex-beamer--heading
               (prettytex-beamer--argument beg name bounds nil)
               (if (equal name "frametitle") 'prettytex-beamer-title 'prettytex-beamer-subtitle)))
             ("column" (prettytex-beamer--argument beg name bounds 'prettytex-beamer-column "▏ "))
             (_ (prettytex-beamer--argument beg name bounds
                                            (when (equal name "alert") 'prettytex-alert-face))))))))))

(defun prettytex-beamer--frame-heading (beg stop bounds subtitle)
  "Style the title and optional second braced argument independently."
  (if (and (not bounds) (looking-at-p (rx "\\frametitle" (not (in "a-zA-Z@")))))
      (prettytex--structure-replace beg stop "frame" "")
    (prettytex-beamer--heading
     (if bounds (prettytex-beamer--argument beg "frame" bounds nil)
       (prettytex--structure-replace beg stop "frame" " "))
     'prettytex-beamer-title)
    (when subtitle
      (let* ((open (1- (car subtitle)))
             (prefix (if (<= open (save-excursion (goto-char stop) (line-end-position)))
                         "  ·  " "")))
        (prettytex-beamer--heading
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
       (t (prettytex-beamer--argument
           beg name bounds
           (pcase name
             ("exampleblock" 'prettytex-beamer-example-title)
             ("alertblock" 'prettytex-beamer-alert-title)
             (_ 'prettytex-beamer-block-title))))))))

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
