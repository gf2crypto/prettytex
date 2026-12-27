;;; prettytex-citations.el --- Literal citation arguments and labels -*- lexical-binding: t; -*-

;;; Commentary:
;; Keep notes with their own key lists.  Do not infer labels from citation
;; order or execute formatting commands from the document or bibliography.

;;; Code:
(require 'prettytex-tex)

(defconst prettytex--citation-commands
  '("cite" "autocite" "parencite" "footcite" "footcitetext" "supercite"
    "cites" "autocites" "parencites" "footcites" "supercites"
    "citep" "citealp" "citenum" "textcite" "textcites" "citet" "citealt"
    "citeauthor" "citeyear" "citeyearpar"))

(defconst prettytex--citation-regexp
  (rx bos (regexp (regexp-opt (append prettytex--citation-commands
                                     (mapcar #'upcase-initials prettytex--citation-commands)))) eos))

(cl-defstruct (prettytex--citation (:constructor prettytex--make-citation))
  command star notes groups spans)

(defun prettytex--citation-note (close)
  "Read a note up to CLOSE, respecting protected brackets and TeX escapes."
  (forward-char)
  (let ((depth 0) parts)
    (while (not (and (zerop depth) (eq (char-after) close)))
      (cond
       ((or (eobp) (memq (char-after) '(?% ?$ ?# ?& ?^ ?_))) (throw 'invalid nil))
       ((eq (char-after) ?{) (cl-incf depth) (forward-char))
       ((eq (char-after) ?})
        (when (< (cl-decf depth) 0) (throw 'invalid nil))
        (forward-char))
       ((looking-at (rx "\\" (group (or (+ (in "a-zA-Z@")) nonl))))
        (let ((name (match-string-no-properties 1)))
          (goto-char (match-end 0))
          (push (pcase name
                  ("S" "§") ("P" "¶") (" " "\u00a0")
                  ((or "%" "&" "#" "_" "$" "{" "}") name)
                  (_ (throw 'invalid nil))) parts)))
       ((looking-at (rx (+ (any " \n\t\r"))))
        (goto-char (match-end 0)) (push " " parts))
       ((looking-at "---") (forward-char 3) (push "—" parts))
       ((looking-at "--") (forward-char 2) (push "–" parts))
       ((eq (char-after) ?~) (forward-char) (push "\u00a0" parts))
       (t (push (string (char-after)) parts) (forward-char))))
    (forward-char)
    (let ((text (string-trim (apply #'concat (nreverse parts)))))
      (unless (string-empty-p text) text))))

(defun prettytex--read-citation-notes (open close)
  "Read optional notes, interpreting a single argument as a postnote."
  (skip-chars-forward " \t\r\n")
  (when (eq (char-after) open)
    (let ((first (prettytex--citation-note close)))
      (skip-chars-forward " \t\r\n")
      (if (eq (char-after) open)
          (cons first (prettytex--citation-note close))
        (cons nil first)))))

(defun prettytex--citation-read (name)
  "Read the arguments of NAME at point.  Leave point after the last key list.
Each group is a pair of notes and a list of literal keys.  Reject the
whole command on a malformed group, even after several valid groups."
  (catch 'invalid
    (save-restriction
      (let* ((limit (+ (point) 4096))
             (truncated (< limit (point-max)))
             (command (downcase name))
             (multi (string-suffix-p "s" command))
             (star (when (eq (char-after) ?*) (forward-char) t))
             (more t) notes groups spans)
        (when truncated (narrow-to-region (point-min) limit))
        (when multi (setq notes (prettytex--read-citation-notes ?\( ?\))))
        (when (and star (not (member command '("cite" "citep" "citealp" "citet" "citealt"
                                               "citeauthor" "parencite" "autocite"))))
          (throw 'invalid nil))
        (while more
          (let* ((local (prettytex--read-citation-notes ?\[ ?\]))
                 (arg (prettytex--tex-group))
                 (keys (and arg (split-string arg "," nil "[ \t\r\n]+"))))
            (unless (and keys (cl-every (lambda (k)
                                          (string-match-p (rx bos (+ (or alnum (any ":._+/-"))) eos) k))
                                        keys))
              (throw 'invalid nil))
            (let ((end (point)) (case-fold-search nil))
              (save-excursion
                (goto-char (- end (length arg) 1))
                (dolist (key keys)
                  (search-forward key end)
                  (push (list (match-beginning 0) (point) key) spans))))
            (push (cons local keys) groups))
          (setq more (and multi (save-excursion
                                  (skip-chars-forward " \t\r\n")
                                  ;; Never show only the first groups of a long citation.
                                  (when (and truncated (eobp)) (throw 'invalid nil))
                                  (memq (char-after) '(?\[ ?{))))))
        (prettytex--make-citation :command command :star star :notes notes
                                  :groups (nreverse groups) :spans (nreverse spans))))))

(defun prettytex--citation-annotate (text notes)
  (concat (when (car notes) (concat (car notes) " "))
          text (when (cdr notes) (concat ", " (cdr notes)))))

(defun prettytex--citation-text (citation table &optional mark-previous)
  "Render CITATION using the selected build's TABLE.
For an older build, apply MARK-PREVIOUS to each known label and show
missing keys literally.  Conflicting records still prevent rendering."
  (catch 'unresolved
    (let* ((cmd (prettytex--citation-command citation))
           (sup (member cmd '("supercite" "supercites")))
           (textual (member cmd '("textcite" "textcites" "citet" "citealt")))
           (groups (prettytex--citation-groups citation))
           (global (prettytex--citation-notes citation))
           parts)
      (when (and sup global) (throw 'unresolved nil))
      (dolist (group groups)
        (let ((notes (car group)) values author)
          (when (or (and sup notes) (and textual (cddr group)))
            (throw 'unresolved nil))
          (dolist (key (cdr group))
            (let ((record (gethash (cons 'cite key) table)))
              (cond
               ((and mark-previous (null record))
                (push (propertize (concat "@" key) 'prettytex-cite-key key) values))
               ((not (consp record)) (throw 'unresolved nil))
               (t
                (setq author (nth (if (prettytex--citation-star citation) 3 1) record))
                (when (and textual (not author)) (throw 'unresolved nil))
                (let ((value (pcase cmd
                               ("citeauthor" author)
                               ((or "citeyear" "citeyearpar") (nth 2 record))
                               (_ (car record)))))
                  (unless value (throw 'unresolved nil))
                  (push (propertize (if mark-previous (funcall mark-previous value) value)
                                    'prettytex-cite-key key) values))))))
          (let ((text (prettytex--citation-annotate (string-join (nreverse values) ", ") notes)))
            (push (if (and textual author)
                      (concat author " " (if (equal cmd "citealt") text (concat "[" text "]")))
                    text)
                  parts))))
      (let ((body (prettytex--citation-annotate (string-join (nreverse parts) "; ") global)))
        (cond
         ((or textual (member cmd '("citeauthor" "citeyear" "citealp" "citenum"))) body)
         ((equal cmd "citeyearpar") (concat "(" body ")"))
         ((string-prefix-p "foot" cmd) (concat "〔" body "〕"))
         (sup (if (display-graphic-p)
                  (propertize body 'display '(raise 0.35) 'face '(:height 0.8))
                (concat "^[" body "]")))
         (t (concat "[" body "]")))))))

(provide 'prettytex-citations)
;;; prettytex-citations.el ends here
