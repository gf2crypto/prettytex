;;; prettytex-fold.el --- Reversible preamble folds -*- lexical-binding: t; -*-

;;; Commentary:
;; Each adapter returns (BEG END CLASS KEEP), with KEEP a sorted list of
;; whole-line ranges for the editable title, authors and date.  END and
;; the ends of KEEP ranges are exclusive, after the last newline.

;;; Code:
(require 'prettytex-core)
(defvar isearch-other-end)
(defvar isearch-success)

(defvar-local prettytex--fold-reader nil)
(defvar-local prettytex--fold-region nil)
(defvar-local prettytex--fold-overlays nil)
(defvar-local prettytex--fold-open nil)
(defvar-local prettytex--fold-dirty nil)
(defvar-local prettytex--fold-searching nil)
(defvar-local prettytex--fold-render-hook nil
  "Functions to synchronize the adapter's markup with the fold at BEG and END.")

(defconst prettytex--fold-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "TAB") #'prettytex-toggle-preamble)
    (define-key map [tab] #'prettytex-toggle-preamble)
    map))

(defun prettytex--fold-label (class n)
  (propertize
   (format "%s LaTeX * %s * %d %s" (if prettytex--fold-open "▾" ">") class n
           (cond ((<= 11 (% n 100) 14) "строк")
                 ((= (% n 10) 1) "строка")
                 ((<= 2 (% n 10) 4) "строки")
                 (t "строк")))
   'face 'shadow))

(defun prettytex--fold-clear ()
  (mapc #'delete-overlay prettytex--fold-overlays)
  (setq prettytex--fold-overlays nil))

(defun prettytex--fold-overlay (beg end)
  (let ((ov (make-overlay beg end nil t nil)))
    (overlay-put ov 'prettytex-fold t)
    (push ov prettytex--fold-overlays)
    ov))

(defun prettytex--fold-hide (beg end keep label)
  "Replace the first technical range by LABEL and skip all later ones."
  (let ((start beg))
    (dolist (span (append keep (list (cons end end))))
      (when (< start (car span))
        ;; Keep the newline after the label so the next real line can
        ;; still be reached with ordinary vertical motion.
        (let* ((head (= start beg))
               (stop (if (and head (eq (char-before (car span)) ?\n))
                         (1- (car span)) (car span)))
               (ov (prettytex--fold-overlay start stop)))
          (overlay-put ov 'priority '(nil . 60))
          (overlay-put ov 'display (if head label ""))))
      (setq start (cdr span)))))

(defun prettytex--fold-draw ()
  "Leave metadata in place so motion, editing and undo use real positions."
  (prettytex--fold-clear)
  (when (and prettytex--fold-region (not (eq prettytex-display 'source)))
    (save-restriction
      (widen)
      (let* ((beg (car prettytex--fold-region))
             (end (nth 1 prettytex--fold-region))
             (keep (nth 3 prettytex--fold-region))
             (label (prettytex--fold-label (nth 2 prettytex--fold-region)
                                          (count-lines beg end)))
             (first (or (caar keep) end))
             (inline (and (not prettytex--fold-open) (< beg first)))
             (header (prettytex--fold-overlay
                      beg (cond (prettytex--fold-open end) (inline first) (t (1+ beg))))))
        (overlay-put header 'keymap prettytex--fold-map)
        (overlay-put header 'help-echo "TAB: toggle LaTeX")
        ;; If the title comes first, put the header above it.  In the
        ;; expanded view TAB works on every line, including the last one.
        (unless inline
          (overlay-put header 'before-string (concat label "\n")))
        (if prettytex--fold-open
            (overlay-put (prettytex--fold-overlay beg end)
                         'line-prefix (propertize "│ " 'face 'shadow))
          (prettytex--fold-hide beg end keep label))
        (run-hook-with-args 'prettytex--fold-render-hook beg end)))))

(defun prettytex--fold-update ()
  (when (and prettytex--fold-reader prettytex--fold-dirty
             (not (eq prettytex-display 'source)))
    (save-match-data
      (save-excursion
        (save-restriction
          (widen)
          (setq prettytex--fold-region (funcall prettytex--fold-reader)
                prettytex--fold-dirty nil)
          (prettytex--fold-draw))))))

(defun prettytex--fold-refresh ()
  (if (eq prettytex-display 'source)
      (prettytex--fold-clear)
    (unless prettytex--fold-overlays (prettytex--fold-draw))))

(defun prettytex--fold-change (beg end _old)
  "Invalidate the prefix only.  Never collapse it while the user is typing."
  (when (if prettytex--fold-region
            (<= (save-excursion (goto-char beg) (line-beginning-position))
                (nth 1 prettytex--fold-region))
          (save-match-data
            (save-excursion
              (let ((limit (progn (goto-char end) (line-end-position))))
                (goto-char beg)
                (beginning-of-line)
                (re-search-forward (rx (or "\\documentclass" "\\begin{document}" "#+")) limit t)))))
    (when (and prettytex--fold-region (not prettytex--fold-open)
               (< beg (nth 1 prettytex--fold-region))
               (not (cl-some (lambda (range) (<= (car range) beg (1- (cdr range))))
                             (nth 3 prettytex--fold-region))))
      ;; An edit inside hidden settings must reveal the source immediately.
      (setq prettytex--fold-open t)
      (prettytex--fold-clear))
    ;; Overlays follow edits.  Keep the header, TAB binding and line prefix
    ;; in place until the next JIT pass replaces them together.
    (setq prettytex--fold-region nil prettytex--fold-dirty t)))

(defun prettytex--fold-search ()
  "Open on a hidden hit, closing again if the search moves on."
  (when (and prettytex--fold-region (not (eq prettytex-display 'source))
             (or prettytex--fold-searching (not prettytex--fold-open)))
    (let ((hit (and isearch-success isearch-other-end
                    (< (min isearch-other-end (point)) (nth 1 prettytex--fold-region))
                    (> (max isearch-other-end (point)) (car prettytex--fold-region))
                    (not (cl-some (lambda (line)
                                    (<= (car line) (point) (1- (cdr line))))
                                  (nth 3 prettytex--fold-region))))))
      (unless (eq hit prettytex--fold-open)
        (setq prettytex--fold-open hit prettytex--fold-searching hit)
        (prettytex--fold-draw)))))

(defun prettytex--fold-search-end ()
  (when prettytex--fold-searching
    (prettytex--fold-search)
    (setq prettytex--fold-searching nil)))

;;;###autoload
(defun prettytex-toggle-preamble ()
  "Expand or collapse the current document's LaTeX preamble."
  (interactive)
  (when (eq prettytex-display 'source) (user-error "Select Pretty or Hybrid first"))
  (prettytex--fold-update)
  (unless prettytex--fold-region
    (user-error "No foldable preamble in this buffer's appearance mode"))
  (let ((start (car prettytex--fold-region)))
    (when (and (<= start (point)) (< (point) (nth 1 prettytex--fold-region)))
      (goto-char start)))
  (setq prettytex--fold-open (not prettytex--fold-open))
  (prettytex--fold-draw))

(defun prettytex--fold-stop ()
  (prettytex--fold-clear)
  (setq prettytex--fold-reader nil prettytex--fold-region nil prettytex--fold-dirty nil
        prettytex--fold-searching nil)
  (remove-hook 'prettytex--before-refresh-hook #'prettytex--fold-refresh t)
  (remove-hook 'isearch-update-post-hook #'prettytex--fold-search t)
  (remove-hook 'isearch-mode-end-hook #'prettytex--fold-search-end t)
  (remove-hook 'after-change-functions #'prettytex--fold-change t))

(defun prettytex--fold-start (reader)
  (setq prettytex--fold-reader reader prettytex--fold-dirty t)
  (add-hook 'prettytex--before-refresh-hook #'prettytex--fold-refresh nil t)
  (add-hook 'isearch-update-post-hook #'prettytex--fold-search nil t)
  (add-hook 'isearch-mode-end-hook #'prettytex--fold-search-end nil t)
  (add-hook 'after-change-functions #'prettytex--fold-change 90 t)
  (prettytex--fold-update))

(provide 'prettytex-fold)
;;; prettytex-fold.el ends here
