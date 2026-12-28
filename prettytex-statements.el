;;; prettytex-statements.el --- Statements in the selected LaTeX build -*- lexical-binding: t; -*-

;;; Commentary:
;; RefTeX already looks up labels and their uses.  This index also covers
;; unlabelled results.  Walk the build only on request, never while typing.

;;; Code:
(require 'prettytex-latex)
(require 'prettytex-cu)
(require 'prettytex-links)

(declare-function TeX-find-macro-boundaries "tex" (&optional lower-bound))

(defcustom prettytex-statement-math-time-limit 0.12
  "Seconds spent decorating formulas when listing statements.
Keep remaining formulas in source form.  Nil allows unlimited time."
  :type '(choice (const :tag "Unlimited" nil) number)
  :group 'prettytex)

(cl-defstruct prettytex--statement
  file start close end name rule bindings line label label-pos summary proof)

(defun prettytex--index-rule (name bindings)
  (if (member name '("algorithm" "algorithm*"))
      (list :title (if (prettytex--russian-labels-p) "Алгоритм" "Algorithm")
            :algorithm t)
    (prettytex--resolve-environment name bindings nil (prettytex-cu--rule name bindings))))

(defun prettytex--statement-spans (graph)
  "Collect full spans in order using the declaration at each opening."
  (let* ((open (make-hash-table :test #'eq))
         (master prettytex-current-master)
         (root (prettytex--load-node graph master nil))
         (items nil)
         (prettytex--scope-observer
          (lambda (file pos scope opening)
            (if opening
                (when-let* (((stringp file))
                            ((assoc "document" (prettytex--graph-scopes graph)))
                            (rule (prettytex--index-rule (car scope) (cdr scope)))
                            (item (make-prettytex--statement
                                   :file file :start pos :name (car scope) :rule rule
                                   :bindings (cdr scope))))
                  (push item items)
                  (puthash scope item open))
              (when-let* ((item (gethash scope open))
                          ((equal file (prettytex--statement-file item))))
                (setf (prettytex--statement-close item) pos))))))
    (unless root (user-error "Cannot read the selected main file"))
    (prettytex--master-visit graph root)
    (when (or (not (prettytex--graph-paths graph)) (assq 'limit (prettytex--graph-problems graph)))
      (user-error "Incomplete build, check M-x prettytex-describe-build"))
    (cl-delete-if-not #'prettytex--statement-close (nreverse items))))

(defun prettytex--statement-heading (item)
  "Read the title or the start of ITEM in a temporary source copy."
  (let* ((rule (prettytex--statement-rule item))
         (close (prettytex--statement-close item))
         (case-fold-search nil))
    (goto-char (prettytex--statement-start item))
    (forward-char (length "\\begin"))
    (prettytex--tex-environment-name)
    (save-restriction
      (narrow-to-region (point) close)
      (prettytex-latex--skip-space)
      (when (plist-get rule :cu-options)
        (setq rule (prettytex-cu--options rule close))
        (setf (prettytex--statement-rule item) rule))
      (let ((title
             (cond
              ((plist-get rule :algorithm)
               (prettytex--tex-group t)
               (prettytex-latex--skip-space)
               (when (re-search-forward (rx "\\caption" (* space) (any "[{")) nil t)
                 (backward-char)
                 (prettytex--tex-group t)
                 (prettytex--tex-group)))
              ((eq (plist-get rule :argument) 'required) (prettytex--tex-group))
              ((eq (plist-get rule :argument) 'optional) (prettytex--tex-group t)))))
        (prettytex-latex--skip-space)
        (when (looking-at prettytex-tex-label-regexp)
          (setf (prettytex--statement-label item) (match-string-no-properties 1)
                (prettytex--statement-label-pos item) (point))
          (goto-char (match-end 0))
          (prettytex-latex--skip-space))
        (let ((text (or title (plist-get rule :default)
                        (buffer-substring-no-properties (point) (min close (+ (point) 240))))))
          (setf (prettytex--statement-summary item)
                (string-join (split-string text "[ \t\r\n]+" t) " ")))))))

(defun prettytex--statement-details (items)
  "Match a statement and a complete proof separated only by space or comments."
  (let ((proofs (make-hash-table :test #'eql))
        (case-fold-search nil))
    (dolist (item items)
      (when (plist-get (prettytex--statement-rule item) :proof)
        (puthash (prettytex--statement-start item) item proofs)))
    (dolist (item items)
      (unless (plist-get (prettytex--statement-rule item) :proof)
        (setf (prettytex--statement-line item)
              (line-number-at-pos (prettytex--statement-start item)))
        (goto-char (+ (prettytex--statement-close item) (length "\\end")))
        (prettytex--tex-environment-name)
        (setf (prettytex--statement-end item) (point))
        (prettytex-latex--skip-space)
        (when-let* ((proof (gethash (point) proofs)))
          (forward-char (length "\\begin"))
          (prettytex--tex-environment-name)
          (prettytex-latex--skip-space)
          ;; An explicit proof heading may point to a different result.
          (unless (eq (char-after) ?\[)
            (setf (prettytex--statement-proof item) proof)))))
    ;; Do not treat an intervening verbatim block as a blank line.
    ;; Mask it and comments only after checking adjacency in the source.
    (prettytex--tex-mask-literals)
    (dolist (item items)
      (when (prettytex--statement-end item) (prettytex--statement-heading item)))))

(defun prettytex--statements (graph)
  "Read each source containing statements once after collecting its spans."
  (let ((items (prettytex--statement-spans graph))
        (files (make-hash-table :test #'equal)))
    (dolist (item items)
      (push item (gethash (prettytex--statement-file item) files)))
    (maphash
     (lambda (file group)
       (when-let* ((version (cdr (assoc file (prettytex--graph-files graph)))))
         (with-temp-buffer
           (prettytex--insert-version file version)
           (prettytex--statement-details group))))
     files)
    (cl-delete-if-not (lambda (item) (and (prettytex--statement-end item)
                                          (prettytex--statement-rule item))) items)))

(defun prettytex--statement-graph ()
  "Prepare a private traversal without changing the displayed master."
  (unless (and (bound-and-true-p prettytex-latex-mode) buffer-file-name)
    (user-error "Open a LaTeX file with PrettyTeX enabled"))
  (prettytex--master-check-choice)
  (unless prettytex-current-master
    (user-error "Choose a build with M-x prettytex-select-master"))
  (make-prettytex--graph :target buffer-file-name))

(defun prettytex--statement-target-p (item target)
  (and (equal (car-safe target) (prettytex--statement-file item))
       (equal (prettytex--statement-label-pos item)
              (if (markerp (cdr target)) (marker-position (cdr target)) (cdr target)))))

(defun prettytex--statement-description (item graph &optional cache)
  (let* ((key (prettytex--statement-label item))
         (rule (prettytex--statement-rule item))
         (target (and key (gethash key (prettytex--graph-labels graph))))
         (number (and key (prettytex--statement-target-p item target)
                      prettytex--master-labels
                      (prettytex--statement-target-p item (gethash key prettytex--master-labels))
                      (or (not (plist-member rule :numbered)) (plist-get rule :numbered))
                      (not (string-suffix-p "*" (prettytex--statement-name item)))
                      (prettytex--reference-text 'ref key)))
         (proof (prettytex--statement-proof item))
         (text (prettytex--statement-summary item))
         (summary (if (and (or (not prettytex--statement-deadline)
                               (< (float-time) prettytex--statement-deadline))
                           (string-match-p (rx (or "$" "\\(" "\\[")) text))
                      (prettytex--statement-math text (prettytex--statement-bindings item) t cache)
                    text)))
    (string-join
     (delq nil (list (plist-get rule :title) number
                     (truncate-string-to-width summary 75 nil nil "…")
                     (when key (format (if (eq target 'ambiguous) "‹%s !›" "‹%s›") key))
                     (when proof (concat "→ " (plist-get (prettytex--statement-rule proof) :title)))
                     (format "· %s:%d" (file-relative-name (prettytex--statement-file item)
                                                           (file-name-directory prettytex-current-master))
                             (prettytex--statement-line item))))
     " ")))

(defun prettytex--statement-visit (item graph)
  "Validate the selection before changing windows or pushing xref history."
  (unless (and (equal prettytex--last-master-input (prettytex--master-input))
               (equal prettytex-current-master (prettytex-build-master (prettytex--graph-build graph)))
               (not (prettytex--versions-changed-p (prettytex--graph-files graph)))
               (not (prettytex--versions-changed-p
                     (plist-get (prettytex--graph-presentation graph) :recorder))))
    (user-error "The build changed, repeat the command"))
  (let* ((enable-local-eval nil) (enable-local-variables :safe)
         (file (prettytex--statement-file item))
         (buffer (or (get-file-buffer file) (find-file-noselect file)))
         (pos (prettytex--statement-start item)))
    (unless (with-current-buffer buffer
              (save-restriction
                (widen)
                (save-excursion
                  (goto-char pos)
                  (let ((case-fold-search nil))
                    (and (looking-at (rx "\\begin" (* space) "{"))
                         (progn (forward-char (length "\\begin"))
                                (equal (prettytex--tex-environment-name)
                                       (prettytex--statement-name item))))))))
      (user-error "Environment position changed, repeat the command"))
    (xref-push-marker-stack)
    (switch-to-buffer buffer)
    (unless (<= (point-min) pos (point-max)) (widen))
    (goto-char pos)))

;;;###autoload
(defun prettytex-list-statements (&optional proofs)
  "Choose a statement or algorithm of the selected build in document order.
With prefix PROOFS, restrict the list to results with adjacent proofs and
jump directly to the proof.  Return with the usual xref history."
  (interactive "P")
  (let* ((graph (prettytex--statement-graph))
         (cache (make-hash-table :test #'eq))
         (items (prettytex--statements graph))
         (choices
          (let ((prettytex--statement-deadline
                 (and prettytex-statement-math-time-limit
                      (+ (float-time) prettytex-statement-math-time-limit))))
            (cl-loop for item in items
                     for dest = (if proofs (prettytex--statement-proof item) item)
                     when dest collect
                     (cons (prettytex--statement-description item graph cache) dest)))))
    (unless choices (user-error "No matching statements in this build"))
    (let ((answer (completing-read
                   (if proofs "Proof of: " "Statement: ")
                   (lambda (text pred action)
                     (if (eq action 'metadata) '(metadata (display-sort-function . identity))
                       (complete-with-action action choices text pred))) nil t)))
      (when-let* ((item (cdr (assoc answer choices))))
        (prettytex--statement-visit item graph)))))

(defun prettytex--statement-ref-key ()
  "Read a literal reference even in source display, without an AUX file."
  (or (get-char-property (point) 'prettytex-target)
      (save-excursion
        (let ((case-fold-search nil) (pos (point)))
          (when-let* ((bounds (TeX-find-macro-boundaries (line-beginning-position)))
                      ((not (prettytex-latex--protected-p (car bounds)))))
            (goto-char (car bounds))
            (when (looking-at (rx "\\" (or "ref" "autoref" "cref" "eqref") (* space) "{"
                                  (group (+ (or alnum (any ":._/', \t-")))) "}"))
              (let ((keys (match-string-no-properties 1)))
                (if (not (string-search "," keys)) (string-trim keys)
                  (goto-char pos)
                  (skip-chars-backward "[:alnum:]:._/'-" (match-beginning 1))
                  (when (looking-at (rx (+ (or alnum (any ":._/'-")))))
                    (match-string-no-properties 0))))))))))

;;;###autoload
(defun prettytex-goto-proof ()
  "From a statement or a reference to it, visit its adjacent proof."
  (interactive)
  (let* ((graph (prettytex--statement-graph))
         (key (prettytex--statement-ref-key))
         (items (prettytex--statements graph))
         (target (and key (gethash key (prettytex--graph-labels graph))))
         (item (cl-find-if
                (lambda (candidate)
                  (if key (prettytex--statement-target-p candidate target)
                    (and (equal (prettytex--statement-file candidate) buffer-file-name)
                         (<= (prettytex--statement-start candidate) (point))
                         (< (point) (prettytex--statement-end candidate)))))
                (nreverse items))))
    (unless item (user-error "No unique statement here"))
    (unless (prettytex--statement-proof item) (user-error "No adjacent proof for this statement"))
    (prettytex--statement-visit (prettytex--statement-proof item) graph)))

(provide 'prettytex-statements)
;;; prettytex-statements.el ends here
