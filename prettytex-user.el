;;; prettytex-user.el --- Personal notation for articles and lectures -*- lexical-binding: t; -*-

;;; Code:
(require 'prettytex-render)
(require 'prettytex-tex)

(defvar prettytex-latex-default-display)
(defvar prettytex-auto-preview)
(defvar prettytex-display)
(defvar LaTeX-mode-hook)
(declare-function prettytex-setup "prettytex" ())

(defcustom prettytex-user-latex-auto-preview t
  "Open local AUCTeX files in Hybrid with the personal setup.
Each buffer still needs an explicit grant from `prettytex-trust-build'."
  :group 'prettytex :type 'boolean)

(defun prettytex-user--latex-preview-defaults ()
  "Prepare Hybrid before `prettytex-setup', leaving Org and trust alone."
  (when (and prettytex-user-latex-auto-preview
             buffer-file-name (not (file-remote-p buffer-file-name))
             (memq #'prettytex-setup LaTeX-mode-hook)
             (not (local-variable-p 'prettytex-latex-default-display))
             (not (local-variable-p 'prettytex-auto-preview))
             (memq prettytex-latex-default-display '(pretty hybrid)))
    (setq-local prettytex-latex-default-display 'hybrid
                prettytex-auto-preview t)))

(add-hook 'LaTeX-mode-hook #'prettytex-user--latex-preview-defaults 85)

;; GC is process-wide.  Give a typing burst limited extra headroom, then
;; restore the previous threshold before another command or on idle.
(defconst prettytex-user--typing-threshold (* 64 1024 1024))
(defvar prettytex-user--gc-owner nil)
(defvar prettytex-user--saved-threshold nil)
(defvar-local prettytex-user--gc-timer nil)

(defun prettytex-user--typing-command-p ()
  (memq this-command '(self-insert-command org-self-insert-command
                       delete-backward-char backward-delete-char-untabify
                       org-delete-backward-char delete-char delete-forward-char)))

(defun prettytex-user--release-gc ()
  (remove-hook 'pre-command-hook #'prettytex-user--check-gc-owner)
  (let ((saved prettytex-user--saved-threshold))
    (setq prettytex-user--gc-owner nil prettytex-user--saved-threshold nil)
    ;; Never undo a change made by another package during this burst.
    (when (and saved (= (default-value 'gc-cons-threshold) prettytex-user--typing-threshold))
      (setq-default gc-cons-threshold saved))))

(defun prettytex-user--check-gc-owner ()
  "End the temporary increase before unrelated commands, even in another buffer."
  (unless (and (eq (current-buffer) prettytex-user--gc-owner)
               (not (or executing-kbd-macro (bound-and-true-p gcmh-mode)))
               (memq prettytex-display '(pretty hybrid))
               (prettytex-user--typing-command-p))
    (prettytex-user--release-gc)))

(defun prettytex-user--cancel-gc ()
  (when (eq prettytex-user--gc-owner (current-buffer))
    (prettytex-user--release-gc))
  (when prettytex-user--gc-timer
    (cancel-timer prettytex-user--gc-timer)
    (setq prettytex-user--gc-timer nil)))

(defun prettytex-user--collect-at-rest (buffer)
  "Allow one early collection after a pause while typing in BUFFER."
  ;; Temporary buffers may be killed without running kill-buffer-hook.
  (when (eq buffer prettytex-user--gc-owner)
    (prettytex-user--release-gc))
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (prettytex-user--cancel-gc)
      (when (and (bound-and-true-p prettytex--adapter)
                 (memq prettytex-display '(pretty hybrid))
                 (eq buffer (window-buffer))
                 (not (or (active-minibuffer-window) isearch-mode
                          executing-kbd-macro (bound-and-true-p gcmh-mode)
                          (input-pending-p))))
        (garbage-collect-maybe 2)))))

(defun prettytex-user--before-edit ()
  "Arm once per typing burst.  New input resets the editor's idle clock."
  (when (and (prettytex-user--typing-command-p)
             (not noninteractive) (not executing-kbd-macro)
             (bound-and-true-p prettytex--adapter)
             (not (bound-and-true-p gcmh-mode))
             (not (or (active-minibuffer-window) isearch-mode))
             (not (current-idle-time))
             (eq (current-buffer) (window-buffer))
             (memq prettytex-display '(pretty hybrid)))
    ;; Local command hooks can run before the global owner check.
    (when (and prettytex-user--gc-owner
               (not (eq prettytex-user--gc-owner (current-buffer))))
      (prettytex-user--release-gc))
    (unless prettytex-user--gc-timer
      (setq prettytex-user--gc-timer
            (run-with-idle-timer 2 nil #'prettytex-user--collect-at-rest (current-buffer))))
    (when (and (not prettytex-user--gc-owner)
               (< gc-cons-threshold prettytex-user--typing-threshold)
               (not (local-variable-p 'gc-cons-threshold)))
      (add-hook 'pre-command-hook #'prettytex-user--check-gc-owner -95)
      (setq prettytex-user--gc-owner (current-buffer)
            prettytex-user--saved-threshold gc-cons-threshold)
      (setq-default gc-cons-threshold prettytex-user--typing-threshold))))

(defun prettytex-user--idle-setup ()
  "Keep idle collection local to editing sessions using the personal profile."
  (if (and (bound-and-true-p prettytex--adapter) (fboundp 'garbage-collect-maybe))
      (progn
        (add-hook 'pre-command-hook #'prettytex-user--before-edit -90 t)
        (add-hook 'kill-buffer-hook #'prettytex-user--cancel-gc nil t)
        (add-hook 'change-major-mode-hook #'prettytex-user--cancel-gc nil t))
    (prettytex-user--cancel-gc)
    (remove-hook 'pre-command-hook #'prettytex-user--before-edit t)
    (remove-hook 'kill-buffer-hook #'prettytex-user--cancel-gc t)
    (remove-hook 'change-major-mode-hook #'prettytex-user--cancel-gc t)))

(add-hook 'prettytex-org-mode-hook #'prettytex-user--idle-setup)
(add-hook 'prettytex-latex-mode-hook #'prettytex-user--idle-setup)

;; Org already delegates the last TAB to CDLaTeX.  In AUCTeX a
;; snippet ending in $0 has no active field left at that point.
(declare-function texmathp "texmathp" ())
(declare-function TeX-escaped-p "tex" (&optional pos))
(declare-function TeX-in-comment "tex" ())
(declare-function TeX-verbatim-p "tex" (&optional pos))
(defvar texmathp-why)

(defun prettytex-user--math-tab-target ()
  "Return the position after the next closing group or math delimiter."
  (save-match-data
    (save-excursion
      (skip-chars-forward " \t")
      (when (and (derived-mode-p 'LaTeX-mode)
                 (memq (char-after) '(?} ?\\ ?$))
                 (not (TeX-escaped-p (point)))
                 (not (TeX-in-comment)) (not (TeX-verbatim-p))
                 (texmathp))
        (let ((open (nth 1 (syntax-ppss)))
              (start (cdr texmathp-why))
              (close (cdr (assoc (car texmathp-why)
                                 '(("\\(" . "\\)") ("\\[" . "\\]") ("$" . "$") ("$$" . "$$"))))))
          (cond ((and open start (> open start) (eq (char-after open) ?{)
                      (eq (char-after) ?}))
                 (1+ (point)))
                ((and close (not (and open start (> open start)))
                      (looking-at-p (regexp-quote close)))
                 (+ (point) (length close)))))))))

(defun prettytex-user--math-tab-filter (command)
  "Leave ordinary indentation, region commands and other TAB bindings alone."
  (and (not (use-region-p)) (not current-prefix-arg)
       (prettytex-user--math-tab-target) command))

(defun prettytex-user-math-tab ()
  "Step past one closing brace or the end of the current formula."
  (interactive)
  (when-let* ((target (prettytex-user--math-tab-target)))
    (goto-char target)))

(define-minor-mode prettytex-user-math-tab-mode
  "Use the indentation fallback of TAB to leave a completed LaTeX group.
YASnippet expansion and field navigation keep their own bindings."
  :lighter nil
  :keymap (let ((map (make-sparse-keymap)))
            (define-key map [remap indent-for-tab-command]
                        '(menu-item "" prettytex-user-math-tab
                                    :filter prettytex-user--math-tab-filter))
            map))

(add-hook 'LaTeX-mode-hook #'prettytex-user-math-tab-mode)

(defvar prettytex-org-preview-template-function)
(declare-function prettytex-org--queue-preamble "prettytex-org-auto" ())

;; Palette of the course slides in pres_header.sty.
(dolist (entry '(("Secondary" . "#2563EB") ("Accent" . "#F59E0B") ("Muted" . "#6B7280")))
  (unless (assoc (car entry) prettytex-colors)
    (push entry prettytex-colors)))

(declare-function my/paper--templates "paper-export" (beamer))
(declare-function my/paper--source-beamer-p "paper-export" ())
(declare-function my/paper--read-template "paper-export" (&optional ask))

(defun prettytex-user--paper-template ()
  "Use the same template as F9 without prompting or exporting."
  (when (and buffer-file-name (not (file-remote-p buffer-file-name))
             (fboundp 'my/paper--read-template)
             (not (equal (file-name-nondirectory (directory-file-name default-directory))
                         "build")))
    (let ((name (my/paper--read-template)))
      (unless (equal name "-")
        (cdr (assoc name (my/paper--templates (my/paper--source-beamer-p))))))))

(setq prettytex-org-preview-template-function #'prettytex-user--paper-template)

;; The article and thesis classes share the same Russian proposition title.
(dolist (name '("cmcmsuarticle" "ruarticle" "cmcmsuthesis" "cmcmsuthesis-doctoral"))
  (setf (alist-get name prettytex-class-labels nil nil #'equal)
        '(:language ru :titles (("proposition" . "Утверждение")))))

(prettytex-register-macro "\\vect" 1 "\\symbfit{#1}")
(prettytex-register-macro "\\matr" 1 "\\symbfit{#1}")
(prettytex-register-macro "\\code" 1 "\\mathcal{#1}")
(prettytex-register-macro "\\elt" 1 "\\symup{#1}")
(prettytex-register-macro "\\str" 1 "\\symup{#1}")
(prettytex-register-macro "\\getsR" 0 "\\sample")
(prettytex-register-scale "\\scalemath")

;; The operator in the articles takes no argument.  The coding course
;; supplies its own parentheses and consumes one argument.
(dolist (profile '(article pqsigrm book crypto-slides public-key-slides))
  (dolist (name '("wt" "rank" "supp"))
    (prettytex-register-macro
     (concat "\\" name) 0 (concat "\\operatorname{" name "}") profile)))
(dolist (profile '(article pqsigrm coding-slides crypto-slides public-key-slides))
  (prettytex-register-macro "\\ord" 0 "\\operatorname{ord}" profile))
(dolist (profile '(book coding-slides))
  (prettytex-register-macro "\\floor" 1 "\\lfloor#1\\rfloor" profile)
  (prettytex-register-macro "\\ceil" 1 "\\lceil#1\\rceil" profile))
(dolist (profile '(coding-slides crypto-slides))
  (prettytex-register-macro "\\bydef" 0 "\\stackrel{\\mathrm{def}}{=}" profile))

;; Slides using optional letters, including the bare default forms.
(prettytex-register-macro "\\vect" 1 "\\symbfit{#1}" 'coding-slides "v")
(prettytex-register-macro "\\matr" 1 "\\symbfit{#1}" 'coding-slides "M")
(prettytex-register-macro "\\code" 0 "\\mathcal{C}" 'coding-slides)
(prettytex-register-macro "\\gf" 1 "\\mathbb{F}_{#1}" 'coding-slides "2")
(prettytex-register-macro "\\gl" 1 "\\mathrm{GL}_{#1}" 'coding-slides "2")
(prettytex-register-macro "\\GL" 0 "\\mathrm{GL}" 'coding-slides)
(prettytex-register-macro "\\supp" 1 "\\operatorname{supp}(#1)" 'coding-slides)
(prettytex-register-macro "\\Supp" 1 "\\operatorname{supp}(#1)" 'coding-slides)
(prettytex-register-macro "\\wt" 1 "\\operatorname{wt}(#1)" 'coding-slides)
(prettytex-register-macro "\\rank" 1 "\\operatorname{rank}#1" 'coding-slides)
(dolist (letter '("a" "b" "c" "e" "g" "h" "m" "s" "u" "x" "y"))
  (prettytex-register-macro (concat "\\" letter "ect") 0
                                  (concat "\\vect[" letter "]") 'coding-slides))
(dolist (letter '("a" "b" "e" "f" "g" "h"))
  (prettytex-register-macro (concat "\\" letter "atr") 0
                                  (concat "\\matr[" (upcase letter) "]") 'coding-slides))
(prettytex-register-macro "\\svect" 0 "\\vect[s]" 'coding-slides)
(prettytex-register-macro "\\gpub" 0 "\\gatr_{\\mathsf{pub}}" 'coding-slides)
(prettytex-register-macro "\\hpub" 0 "\\hatr_{\\mathsf{pub}}" 'coding-slides)
(prettytex-register-macro "\\mcel" 0 "\\mathrm{McEl}" 'coding-slides)
(prettytex-register-macro "\\nied" 0 "\\mathrm{NiEd}" 'coding-slides)

;; Cryptocode with keys, primitives, asymptotics and security parameter n.
(prettytex-register-macro "\\pcalgostyle" 1 "\\mathsf{#1}" 'coding-slides)
(dolist (op '(("pk" . "pk") ("sk" . "sk") ("kgen" . "KGen")
              ("enc" . "Enc") ("dec" . "Dec") ("cgen" . "CGen")
              ("decode" . "Decode") ("proj" . "proj")))
  (prettytex-register-macro (concat "\\" (car op)) 0
                                  (concat "\\mathsf{" (cdr op) "}") 'coding-slides))
(prettytex-register-macro "\\secpar" 0 "n" 'coding-slides)
(prettytex-register-macro "\\negl" 1 "\\mathsf{negl}(#1)" 'coding-slides "\\secpar")
(prettytex-register-macro "\\adv" 0 "\\mathcal{A}" 'coding-slides)
(prettytex-register-macro "\\NN" 0 "\\mathbb{N}" 'coding-slides)
(prettytex-register-macro "\\set" 1 "\\{#1\\}" 'coding-slides)

(dolist (letter '("F" "N" "R" "Z"))
  (prettytex-register-macro (concat "\\" letter) 0
                                  (concat "\\mathbb{" letter "}") 'book))
(dolist (letter '("a" "b" "c" "e" "u" "x" "y" "z"))
  (prettytex-register-macro (concat "\\bf" letter) 0
                                  (concat "\\mathbf{" letter "}") 'book))
(prettytex-register-macro "\\Pr" 2 "\\mathrm{Pr}_{#1}[#2]" 'book)
(prettytex-register-macro "\\Exp" 2 "\\mathrm{E}_{#1}[#2]" 'book)
(prettytex-register-macro "\\bfzero" 0 "\\mathbf{0}" 'book)
(prettytex-register-macro "\\dist" 0 "\\operatorname{dist}" 'book)
(prettytex-register-macro "\\scalarmul" 2 "\\langle#1,#2\\rangle" 'book)

(dolist (profile '(article pqsigrm))
  (prettytex-register-macro "\\GF" 1 "\\mathbb{F}_{#1}" profile)
  (prettytex-register-macro "\\vecspace" 1 "\\mathcal{#1}" profile))
(prettytex-register-macro "\\eval" 0 "\\operatorname{eval}" 'article)
(prettytex-register-macro "\\HRM" 0 "\\code{HRM}" 'article)
(prettytex-register-macro "\\eval" 0 "\\mathsf{eval}" 'pqsigrm)
(prettytex-register-macro "\\Gpub" 0 "G_{\\mathrm{pub}}" 'pqsigrm)
(prettytex-register-macro "\\GL" 0 "\\mathrm{GL}" 'pqsigrm)

;; Both slide decks use mu for negligible functions, but the public-key
;; course uses upright roman letters for PubK instead of sans serif.
(dolist (profile '(crypto-slides public-key-slides))
  (dolist (name '("Enc" "Gen" "Dec"))
    (prettytex-register-macro
     (concat "\\" name) 0 (concat "\\operatorname{" name "}") profile))
  (prettytex-register-macro "\\negl" 0 "\\mu" profile)
  (prettytex-register-macro
   "\\PubK" 0 (if (eq profile 'crypto-slides) "\\mathsf{PubK}" "\\mathrm{PubK}") profile)
  (dolist (suffix '("EAV" "CPA" "CCA" "LR"))
    (prettytex-register-macro
     (concat "\\PubK" suffix) 0
     (concat "\\PubK^{\\mathrm{" (if (equal suffix "LR") "LR-cpa" suffix) "}}") profile)))

(dolist (op '(("Mac" . "Mac") ("Verify" . "Vrfy") ("SignForge" . "Sig-forge")
              ("MacForge" . "Mac-forge") ("MacSForge" . "Mac-sforge")
              ("HashColl" . "Hash-coll") ("EncForge" . "Enc-Forge") ("RSAinv" . "RSA-inv")))
  (prettytex-register-macro (concat "\\" (car op)) 0
                                  (concat "\\operatorname{" (cdr op) "}") 'crypto-slides))
(dolist (name '("PrivK" "Init" "GetBits" "Dist" "Sign" "Trans" "Ident"))
  (prettytex-register-macro (concat "\\" name) 0 (concat "\\mathsf{" name "}") 'crypto-slides))
(dolist (suffix '("EAV" "CPA" "CCA"))
  (prettytex-register-macro (concat "\\PrivK" suffix) 0
                                  (concat "\\PrivK^{\\mathrm{" suffix "}}") 'crypto-slides))
(prettytex-register-macro "\\fnc" 1 "\\mathsf{#1}" 'crypto-slides)

;; The corresponding lecture notes use typewriter lettering.
(dolist (name '("Enc" "Dec" "Gen" "PrivK" "PubK" "Dist" "Init" "GetBits"))
  (prettytex-register-macro (concat "\\" name) 0 (concat "\\mathtt{" name "}") 'crypto-notes))
(prettytex-register-macro "\\fnc" 1 "\\mathtt{#1}" 'crypto-notes)

;; The project names below are fallbacks for macros supplied by packages
;; or export templates.  A literal definition in the document wins.
(defun prettytex-user--profile (template rules)
  (let* ((file (or buffer-file-name template ""))
         (case-fold-search nil)
         (profile
          (cond
           ((or (and (gethash "mect" rules) (gethash "gatr" rules))
                (string-match-p "/intro_to_codebased_cryptography_slides/" file)) 'coding-slides)
           ((or (and (gethash "Pr" rules) (gethash "Exp" rules))
                (string-match-p "/modern-cryptography-book/" file)) 'book)
           ((or (equal (nth 2 (gethash "PubK" rules)) "\\mathsf{PubK}")
                (string-match-p "/foundations_of_cryptography\\.lecture_course/slides\\.org\\'" file))
            'crypto-slides)
           ((or (equal (nth 2 (gethash "PubK" rules)) "\\mathrm{PubK}")
                (string-match-p "/lecture_public_key_crypto/pkc\\.slides\\.org\\'" file))
            'public-key-slides)
           ((string-match-p "/cmc\\.master\\.cryptography-into\\.lecture-notes/" file)
            'crypto-notes)
           ((or (gethash "HRM" rules) (string-match-p "/article_hadamard[^/]*/" file)) 'article)
           ((or (gethash "Gpub" rules) (string-match-p "/pqsigrm-article/" file)) 'pqsigrm))))
    ;; These are intentional display conventions even if the TeX
    ;; implementation uses a font switch or a more elaborate construction.
    (dolist (name '("vect" "matr" "symbfit" "getsR" "scalemath"))
      (remhash name rules))
    (when (eq profile 'coding-slides)
      ;; The course template applies blackboard bold twice to F and
      ;; builds an operator name indirectly.  Use the equivalent rules.
      (dolist (pair '(("gf" . "\\mathbb{\\field}") ("supp" . "\\operatorname{\\supportname}")
                      ("mcel" . "\\pcnotionstyle{McEl}") ("nied" . "\\pcnotionstyle{NiEd}")))
        (when (string-search (cdr pair) (or (nth 2 (gethash (car pair) rules)) ""))
          (remhash (car pair) rules))))
    ;; Reuse notation shared by all profiles that define it.  Reject
    ;; indirect conflicts too, e.g. \gatr expands via the optional \matr.
    (let ((shared (make-hash-table :test #'equal)))
      (maphash
       (lambda (key rule)
         (let* ((name (cdr key)) (old (gethash name shared)))
           (puthash name (if (or (null old) (equal old rule)) rule 'conflict) shared)))
       prettytex--rules)
      (let ((again t))
        (while again
          (setq again nil)
          (maphash
           (lambda (name rule)
             (when (eq (car-safe rule) 'macro)
               (let ((body (concat (nth 2 rule) " " (nth 3 rule))) (pos 0))
                 (while (string-match (rx "\\" (group (+ (in "a-zA-Z")))) body pos)
                   (setq pos (match-end 0))
                   (when (eq (gethash (match-string 1 body) shared) 'conflict)
                     (puthash name 'conflict shared)
                     (setq again t))))))
           shared)))
      (maphash
       (lambda (name rule)
         (unless (or (eq rule 'conflict) (gethash name rules)
                     (gethash (cons nil name) prettytex--rules)
                     (and profile (gethash (cons profile name) prettytex--rules))
                     (prettytex--known-p name))
           (puthash name rule rules)))
       shared))
    profile))

(setq prettytex-auto-profile-function #'prettytex-user--profile)

(defun prettytex-user--template-changed (property _value)
  (when (and (eq property :template) (bound-and-true-p prettytex-org-mode))
    (prettytex-org--queue-preamble)))

(defvar prettytex-org--handlers)
(declare-function prettytex--handlers-active-p "prettytex-core" (group))
(with-eval-after-load 'prettytex-org
  (add-to-list 'prettytex-org--handlers
               '(my/paper--remember prettytex-user--template-changed :after))
  ;; The user may reload this file with Org documents already open.
  (when (prettytex--handlers-active-p 'prettytex-org--handlers)
    (advice-add 'my/paper--remember :after #'prettytex-user--template-changed)))

(provide 'prettytex-user)
;;; prettytex-user.el ends here
