;;; appearance-test.el --- Check Org presentation -*- lexical-binding: t; -*-

(require 'ert)
(require 'prettytex-org-appearance)
(require 'ox-latex)

(defun prettytex-test-labels ()
  (delq nil (mapcar (lambda (ov) (overlay-get ov 'prettytex-org-label))
                    (overlays-in (point-min) (point-max)))))

(ert-deftest prettytex-prose-only-joins-soft-breaks ()
  (with-temp-buffer
    (org-mode)
    (insert "Строка -- текст 1--3.\nВторая.\n\n"
            "Разрыв. \\\\\nДальше.\n\\[x+y\\]\nПосле.\n"
            "$$x=y$$\nКонец.\n\n"
            "Код =a--b= и \\(a--b\\)\nвнутри абзаца.\n\n"
            "Формула\n\\[\nx+y\n\\]\nотдельно.\n\n"
            "- Пункт\n  продолжение\n- Дальше\n\n"
            "#+begin_src text\n#+title: Пример\na--b\nc\n#+end_src\n")
    (setq-local prettytex-org-appearance-features '(prose metadata))
    (prettytex-org-appearance-mode 1)
    (dotimes (_ 2)
      (prettytex-org--appearance-fontify 1 (point-max))
      (should (equal (sort (prettytex-test-labels) #'string<) '(" " " " "–" "—"))))
    (goto-char 1)
    (search-forward "--")
    (prettytex-org--appearance-move)
    (should-not (get-char-property (1- (point)) 'display))
    (end-of-line)
    (prettytex-org--appearance-move)
    (should (equal (get-char-property 8 'display) "—"))
    (should (equal (get-char-property (point) 'display) " "))
    (forward-char)
    (insert "\n")
    (jit-lock-fontify-now)
    (should-not (get-char-property (- (point) 2) 'display))
    (delete-char -1)
    (jit-lock-fontify-now)
    (should (equal (get-char-property (1- (point)) 'display) " "))))

(ert-deftest prettytex-org-prose-punctuation ()
  (with-temp-buffer
    (org-mode)
    (insert "Текст -- пример слово---слово и рис.~2.\n\n"
            "Код ~a---b~, =c--d=, ~/dir, \\~a, [[https://a--b.com][a--b]].\n\n"
            "\\(a--b~c\\) и ----.\n\n"
            "#+begin_src text\na---b~c\n#+end_src\n")
    (let ((org-export-use-babel nil)
          (source (buffer-string))
          (export (org-export-as 'latex nil nil t)))
      (goto-char 1)
      (setq-local prettytex-org-appearance-features '(prose))
      (prettytex-set-display 'pretty)
      (prettytex-org-appearance-mode 1)
      (jit-lock-fontify-now)
      (should (equal (sort (prettytex-test-labels) #'string<) '("-" "\u00a0" "—")))
      (search-forward "---")
      (backward-char)
      (prettytex-org--appearance-move)
      (should-not (get-char-property (point) 'display))
      (goto-char 1)
      (prettytex-org--appearance-move)
      (should (equal export (org-export-as 'latex nil nil t)))
      (prettytex-set-display 'source)
      (should-not (prettytex-test-labels))
      (should (equal source (buffer-string))))))

(ert-deftest prettytex-reading-metadata-preserves-export ()
  (with-temp-buffer
    (org-mode)
    (insert "#+title: Title\n#+DATE: 2026-12-17\n#+language: en\n#+options: toc:nil\n"
            "* Chapter :tag:\n:PROPERTIES:\n:CUSTOM_ID: chapter\n:END:\n"
            "#+name: paragraph\n#+caption: Caption\n"
            "First --- line.\nSecond line.\n")
    (let* ((org-export-use-babel nil)
           (org-latex-prefer-user-labels t)
           (source (buffer-string))
           (export (org-export-as 'latex nil nil t)))
      (setq-local prettytex-org-appearance-features '(metadata export prose stars tags))
      (prettytex-org-appearance-mode 1)
      (prettytex-org--appearance-fontify 1 (point-max))
      (goto-char 1)
      (dolist (text '("#+title: " "#+DATE: " "#+language: en\n" "#+options: toc:nil\n"
                      "* " ":tag:" "#+name: paragraph\n" "#+caption: "))
        (search-forward text)
        (should (equal (get-char-property (1- (point)) 'display) "")))
      (should-not (get-char-property (point) 'display))
      (prettytex-org--appearance-move)
      (should-not (get-char-property (line-beginning-position) 'display))
      (should (equal source (buffer-string)))
      (should (equal export (org-export-as 'latex nil nil t))))))

(ert-deftest prettytex-block-rules-boundaries-and-editing ()
  (with-temp-buffer
    (org-mode)
    (insert "#+title: Задачи\n#+caption: Test\n#+name: ex\n"
            "#+begin_problem\nText\n\nMore\n#+end_problem\n\n"
            "#+begin_src text\n#+begin_theorem\n#+end_theorem\n#+end_src\n")
    (let ((source (buffer-string))
          (org-export-use-babel nil)
          (org-latex-prefer-user-labels t)
          (prettytex-block-border t))
      (goto-char 1)
      (let ((export (org-export-as 'latex nil nil t)))
        (prettytex-org-appearance-mode 1)
        (dotimes (_ 2) (prettytex-org--appearance-fontify 1 (point-max)))
        (should (equal (sort (prettytex-test-labels) #'string<) '("" "Задача.")))
        (search-forward "#+name:")
        (should-not (get-char-property (point) 'line-prefix))
        (forward-line)
        (let ((start (point)))
          (should (equal "Задача." (get-char-property start 'display)))
          (add-to-invisibility-spec 'org-modern)
          (with-silent-modifications
            (put-text-property start (+ start 8) 'invisible 'org-modern))
          (prettytex-org--appearance-move)
          (should-not (invisible-p start))
          (should-not (get-char-property start 'display))
          (forward-line)
          (prettytex-org--appearance-move)
          (should (equal "Задача." (get-char-property start 'display)))
          (dotimes (_ 3)
            (let ((prefix (get-char-property (point) 'line-prefix)))
              (should (stringp prefix))
              (should-not (string-empty-p prefix))
              (should (equal prefix (get-char-property (point) 'wrap-prefix))))
            (forward-line))
          (forward-line)
          (should-not (get-char-property (point) 'line-prefix))
          (should (equal export (org-export-as 'latex nil nil t)))
          (prettytex-org-appearance-mode -1)
          (should (eq (get-char-property start 'invisible) 'org-modern))
          (should-not (get-char-property start 'line-prefix))
          (should (equal source (buffer-string))))))))

(ert-deftest prettytex-block-explicit-language-wins ()
  (with-temp-buffer
    (org-mode)
    (insert "#+title: Определения\n#+language: en\n"
            "#+begin_definition\nText\n#+end_definition\n")
    (let ((prettytex-block-border nil))
      (prettytex-org-appearance-mode 1)
      (jit-lock-fontify-now)
      (should (member "Definition." (prettytex-test-labels)))
      (goto-char 1)
      (search-forward "Text")
      (should-not (get-char-property (point) 'line-prefix)))))

(ert-deftest prettytex-blocks-and-qed ()
  (with-temp-buffer
    (org-mode)
    (insert "#+language: ru\n\n#+begin_theorem\nTest\n#+end_theorem\n"
            "#+begin_proof\nText.\n#+end_proof\n"
            "#+begin_proof\nDone. \\qedhere\n#+end_proof\n"
            "#+begin_src text\n#+begin_proof\n#+end_proof\n#+end_src\n")
    (let ((text (buffer-string)))
      (prettytex-org-appearance-mode 1)
      (jit-lock-fontify-now)
      (should (member "Теорема." (prettytex-test-labels)))
      (should (= (cl-count "□" (prettytex-test-labels) :test #'equal) 1))
      (should (= (cl-count "Доказательство." (prettytex-test-labels) :test #'equal) 2))
      (goto-char 1)
      (search-forward "Text.")
      (insert " □")
      (jit-lock-fontify-now)
      (should-not (member "□" (prettytex-test-labels)))
      (delete-char -2)
      (setq-local prettytex-block-language 'en)
      (prettytex-org-appearance-mode 1)
      (jit-lock-fontify-now)
      (should (member "Theorem." (prettytex-test-labels)))
      (prettytex-org-appearance-mode -1)
      (should-not (prettytex-test-labels))
      (should (equal text (buffer-string))))))

(ert-deftest prettytex-org-compact-lines-preserve-fold-boundaries ()
  (with-temp-buffer
    (insert "Intro\n* One\n:PROPERTIES:\n:CUSTOM_ID: first\n:END:\n"
            "* Two\n#+begin_theorem\nText\n#+end_theorem\n"
            "* Three\n# comment\n* Four\n#+language: ru\n* Five\nEnd.\n")
    (goto-char 1)
    (org-mode)
    (setq-local prettytex-org-appearance-features prettytex--org-full-features)
    (prettytex-org-appearance-mode 1)
    (dotimes (_ 2)
      (org-fold-show-all)
      (prettytex-org--appearance-fontify 1 (point-max))
      (org-overview)
      (save-excursion
        (search-forward "* One")
        (dotimes (_ 4)
          (should (invisible-p (line-end-position)))
          (outline-next-heading)
          (should-not (invisible-p (1- (point))))
          (should-not (get-char-property (1- (point)) 'display))
          (should (equal (get-char-property (- (point) 2) 'display) "")))))))

(ert-deftest prettytex-hidden-tags-export ()
  (with-temp-buffer
    (org-mode)
    (insert "#+SELECT_TAGS: keep\n#+LATEX_HEADER: \\usepackage{amsmath}\n"
            "* First :keep:\n:PROPERTIES:\n:CUSTOM_ID: first\n:END:\n"
            "Included.\n* Second :drop:\nExcluded.\n")
    (setq-local prettytex-org-appearance-features '(tags preamble export))
    (let* ((org-export-use-babel nil)
           (org-latex-prefer-user-labels t)
           (before (org-export-as 'latex nil nil t)))
      (prettytex-org-appearance-mode 1)
      (jit-lock-fontify-now)
      (should (string-match-p "Included" before))
      (should-not (string-match-p "Excluded" before))
      (should (equal before (org-export-as 'latex nil nil t)))
      (goto-char 1)
      (search-forward ":keep:")
      (let ((pos (1- (point))))
        (should (equal (get-char-property pos 'display) ""))
        (prettytex-org--appearance-move)
        (should-not (get-char-property pos 'display))
        (should (member "keep" (org-get-tags)))
        (forward-line)
        (prettytex-org--appearance-move)
        (should (equal (get-char-property pos 'display) "")))
      (prettytex-org-toggle-appearance-feature 'tags)
      (jit-lock-fontify-now)
      (goto-char 1)
      ;; Both export directives share the preamble header.  Check actual
      ;; visibility rather than counting individual keyword overlays.
      (should (string-prefix-p "> LaTeX * " (get-char-property 1 'display)))
      (dolist (tag '(":keep:" ":drop:"))
        (search-forward tag)
        (should-not (get-char-property (1- (point)) 'display)))
      (prettytex-toggle-preamble)
      (should-not (get-char-property 1 'display))
      (should (equal before (org-export-as 'latex nil nil t))))))

(ert-deftest prettytex-drawers-comments-and-markers ()
  (with-temp-buffer
    (org-mode)
    (insert "* Heading\n:PROPERTIES:\n:ID: one\n:END:\n:DRAW:\nText\n:END:\n# Note\n\nBody\n")
    (setq-local prettytex-org-appearance-features '(properties comments emphasis))
    (let ((old org-hide-emphasis-markers))
      (prettytex-org-appearance-mode 1)
      (jit-lock-fontify-now)
      (should org-hide-emphasis-markers)
      (should (= 4 (length (prettytex-test-labels))))
      (prettytex-org-toggle-appearance-feature 'drawers)
      (jit-lock-fontify-now)
      (should (= 7 (length (prettytex-test-labels))))
      (prettytex-org-appearance-mode -1)
      (should (eq old org-hide-emphasis-markers)))))

(provide 'appearance-test)
;;; appearance-test.el ends here
