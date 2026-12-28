;;; audit.el --- Aggregate rendering coverage without visiting documents -*- lexical-binding: t; -*-

;; Use in an isolated Emacs -Q with PrettyTeX, Org and AUCTeX on load-path.
;; Supply local document names, not repository roots.  No source is logged.

(require 'prettytex-org)
(require 'prettytex-latex)
(require 'tex)
(require 'latex)

(defun prettytex-audit--pairs (nodes)
  "Return the first script of every pair, including nested pairs."
  (let (pairs)
    (while (consp nodes)
      (when (consp (car nodes))
        (when (and (eq (caar nodes) 'script) (consp (cdr nodes))
                   (eq (car-safe (cadr nodes)) 'script)
                   (not (eq (cadar nodes) (cadadr nodes))))
          (push (cadar nodes) pairs))
        (setq pairs (nconc (prettytex-audit--pairs (car nodes)) pairs)))
      (setq nodes (cdr nodes)))
    pairs))

(defun prettytex-audit--commands (body)
  "Count control words and escaped symbols outside comments."
  (let ((pos 0) (n 0))
    (while (string-match (rx (or (seq "%" (* nonl))
                                 (seq "\\" (group (or (+ (in "a-zA-Z")) nonl))))) body pos)
      (when (match-beginning 1) (cl-incf n))
      (setq pos (match-end 0)))
    n))

(defun prettytex-audit--failure (kind command stack)
  "Report a fixed category, never the text or a document's macro names."
  (throw 'prettytex-audit-reason
         (pcase kind
           ('command
            (cond ((equal command "nobreak") 'break-control)
                  ((member command '("only" "uncover")) 'slide-overlay)
                  ((member command '("eqnmark" "eqnmarkbox" "tikzmarknode")) 'annotation)
                  (stack 'macro-command)
                  (t 'unknown-command)))
           ('text-command (if (string-prefix-p "operatorname" command)
                              'operator-body 'text-body))
           (_ (or kind 'other-syntax)))))

(defun prettytex-audit--reason (fragment tree)
  "Diagnose only a rejected FRAGMENT, preserving its local notation.
Use the first failure inside a macro, before expansion fails in its caller."
  (let ((body (prettytex-fragment-body fragment)))
    (cond
     (tree
      (let ((displayable (symbol-function 'char-displayable-p))
            (style (symbol-function 'prettytex--styled)) reason)
        (cl-letf (((symbol-function 'prettytex--styled)
                   (lambda (char alphabet)
                     (or (catch 'unsupported (funcall style char alphabet))
                         (progn (setq reason 'alphabet) (throw 'unsupported nil)))))
                  ((symbol-function 'char-displayable-p)
                   (lambda (c) (or (funcall displayable c) (progn (setq reason 'missing-glyph) nil)))))
          (prettytex--render tree (display-graphic-p)
                             (if (prettytex--standalone-p fragment) 'display t)))
        (or reason 'layout)))
     ((string-match-p prettytex--algorithm-opener body) 'algorithm)
     ((> (length body) 4096) 'length-limit)
     (t
      (let* ((env (prettytex--environment-at (prettytex-fragment-beg fragment)))
             (prettytex--auto-rules (if env (car env) prettytex--auto-rules))
             (prettytex--parse-failure-function #'prettytex-audit--failure))
        (catch 'prettytex-audit-reason
          (prettytex--parse body)
          'other-syntax))))))

(defun prettytex-audit--file (path reasons &optional window)
  "Render all eligible fragments in PATH in a private, unvisited buffer."
  (with-temp-buffer
    (let ((orgp (string-suffix-p ".org" path))
          (org-inhibit-startup t) (org-mode-hook nil) (LaTeX-mode-hook nil)
          (org-element-cache-persistent nil) (org-export-use-babel nil)
          (prettytex-auto-preview nil) (prettytex-skip-hidden nil)
          (prettytex-time-budget nil) (prettytex-org-math-only nil)
          (prettytex-org-preview-template-function nil)
          (prettytex-kpsewhich-roots nil)
          (show (symbol-function 'prettytex--show))
          (row (make-vector 20 0)))
      (if orgp (org-mode) (LaTeX-mode))
      (prettytex--insert-version path (prettytex--version path))
      (set-buffer-modified-p nil)
      (let ((buffer-file-name path)
            (default-directory (file-name-directory path))
            (tick (buffer-chars-modified-tick)))
        (goto-char (point-max))
        (cl-letf (((symbol-function 'prettytex--watch) #'ignore)
                  ((symbol-function 'prettytex--show)
                   (lambda (fragment &optional _)
                     (cl-incf (aref row 1))
                     (condition-case nil
                         (let* ((body (prettytex-fragment-body fragment))
                                (tree (prettytex--parse-stored body (prettytex-fragment-beg fragment)))
                                (paired (prettytex-audit--pairs tree))
                                (commands (prettytex-audit--commands body))
                                (ov (funcall show fragment t)))
                           (cl-incf (aref row 10) commands)
                           (when ov (cl-incf (aref row 11) commands))
                           (cl-incf (aref row 12) (cl-count ?_ paired))
                           (cl-incf (aref row 13) (cl-count ?^ paired))
                           (if ov (cl-incf (aref row 2))
                             (cl-incf (aref row (if tree 4 3)))
                             (let ((reason (prettytex-audit--reason fragment tree)))
                               (cl-incf (gethash (list (if orgp 'org 'tex)
                                                     (if tree 'render 'parse) reason)
                                                 reasons 0))))
                           (when paired
                             (cl-incf (aref row 5))
                             (when ov (cl-incf (aref row 6))))
                           (when ov
                             (let ((s (overlay-get ov 'display))
                                   (prefix (overlay-get ov 'before-string)))
                               (cl-flet ((has (kind)
                                           (or (text-property-any 0 (length s) 'prettytex-inline-stack kind s)
                                               (and prefix (text-property-any 0 (length prefix)
                                                                              'prettytex-inline-stack kind prefix)))))
                                 (let ((fraction (has 'fraction)) (root (has 'root)))
                                   (when fraction (cl-incf (aref row 14)))
                                   (when root (cl-incf (aref row 15)))
                                   (when (or fraction root) (cl-incf (aref row 16)))))
                               (when (or (text-property-not-all 0 (length s) 'prettytex-pair nil s)
                                         (when prefix
                                           (text-property-not-all 0 (length prefix) 'prettytex-pair nil prefix)))
                                 (cl-incf (aref row 7)))
                               (when (or (text-property-not-all 0 (length s) 'prettytex-wide nil s)
                                         (and prefix
                                              (text-property-not-all 0 (length prefix) 'prettytex-wide nil prefix)))
                                 (cl-incf (aref row 17)))
                               (when (or (text-property-any 0 (length s) 'prettytex-limit t s)
                                         (and prefix (text-property-any 0 (length prefix)
                                                                        'prettytex-limit t prefix)))
                                 (cl-incf (aref row 18)))
                               (when (or (text-property-any 0 (length s) 'prettytex-matrix t s)
                                         (and prefix (text-property-any 0 (length prefix)
                                                                        'prettytex-matrix t prefix)))
                                 (cl-incf (aref row 19)))))
                           ov)
                       (error (cl-incf (aref row 8)) nil)))))
          (setq prettytex--cache (make-hash-table :test #'equal)
                prettytex--adapter (if orgp prettytex-org--adapter prettytex-latex--adapter))
          (if orgp (let ((prettytex-org--notation-active t))
                     (prettytex-org--advance (current-buffer) t))
            (let ((graph (prettytex--master-resolve (list path nil nil))))
              (setq prettytex--master-paths (prettytex--graph-paths graph)
                    prettytex--environments (make-hash-table :test #'equal)
                    prettytex--environment-function #'prettytex--master-environment)))
          (let ((start (float-time)) (inhibit-redisplay t))
            ;; Emacs resolves automatic compositions against a window.
            (if window
                (save-window-excursion
                  (set-window-buffer window (current-buffer))
                  (prettytex--fontify 1 (point-max)))
              (prettytex--fontify 1 (point-max)))
            (aset row 9 (round (* 1000 (- (float-time) start)))))
          (when (> (aref row 1) 0) (aset row 0 1))
          (unless (and (= tick (buffer-chars-modified-tick)) (not (buffer-modified-p)))
            (error "Document changed"))))
      row)))

(defun prettytex-audit (paths output &optional window)
  "Write aggregate counts and elapsed milliseconds by format to OUTPUT.
Pass the selected WINDOW of an isolated GUI to check operators and matrices."
  (let ((gc-cons-threshold (* 64 1024 1024)) (inhibit-message t)
        (reasons (make-hash-table :test #'equal))
        (org (make-list 20 0)) (tex (make-list 20 0)) (failed 0))
    (prettytex-reload-commands (locate-library "prettytex-user.el"))
    (dolist (file (delete-dups (mapcar #'expand-file-name paths)))
      (when (and (not (file-remote-p file)) (file-regular-p file)
                 (member (file-name-extension file) '("org" "tex"))
                 (not (member (downcase (file-name-nondirectory file)) '("readme.org" "worklog.org"))))
        (condition-case nil
            (let ((counts (append (prettytex-audit--file file reasons window) nil)))
              (if (string-suffix-p ".org" file)
                  (setq org (cl-mapcar #'+ org counts))
                (setq tex (cl-mapcar #'+ tex counts))))
          (error (cl-incf failed)))))
    (with-temp-file output
      (insert "format files fragments shown parse-fallback render-fallback paired shown-paired "
              "stacked errors ms commands commands-in-shown sub-first sup-first "
              "inline-fraction inline-root inline-any wide-accents measured-limits measured-matrices\n")
      (dolist (row (list (cons "org" org) (cons "tex" tex)))
        (insert (mapconcat (lambda (v) (format "%s" v)) row " ") "\n"))
      (insert (format "file-errors %d\n" failed))
      (let (lines)
        (maphash (lambda (key count)
                   (push (apply #'format "reason %s %s %s %d\n" (append key (list count))) lines))
                 reasons)
        (mapc #'insert (sort lines #'string<))))
    (when (> (+ failed (nth 8 org) (nth 8 tex)) 0)
      (error "Errors during audit, see aggregate counts"))))

(provide 'audit)
;;; audit.el ends here
