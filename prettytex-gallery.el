;;; prettytex-gallery.el --- Compare the live renderer with LaTeX -*- lexical-binding: t; -*-

;;; Commentary:
;; The examples and their TeX references are fixed.  Only the PrettyTeX
;; column changes with the current renderer.  Never run TeX in the viewer.

;;; Code:
(require 'prettytex)
(require 'button)
(require 'image)
(require 'color)

(defconst prettytex-gallery--directory
  (expand-file-name "gallery/" (file-name-directory (or load-file-name buffer-file-name))))

(defconst prettytex-gallery--samples
  '(("power" "Степень и индекс" "x_i^2+y_j^2")
    ("reverse" "Обратный порядок" "x^2_i+y^2_j")
    ("tuple" "Индекс с запятой" "a_{i,j}^{(s)}+b_{k,l}^{(t)}")
    ("field" "Алфавит и размерность" "\\mathbb{F}_{q}^{n}")
    ("scripts" "Индексы разной длины" "A_{12}^{k}+B_j^{m+1}")
    ("nested" "Вложенные степени" "F^{2^m}+x^{q^{m-1}}")
    ("mixed" "Степень в индексе" "\\mathbb{F}_{q^m}^{n}")
    ("greek" "Греческие буквы" "\\alpha_i^2+\\beta_j^2")
    ("sum" "Пределы суммы" "\\sum_{i=1}^{n} x_i^2" display)
    ("fraction" "Дробь и корень" "\\frac{a+b}{\\sqrt{x^2+y^2}}" display)
    ("fences" "Высокие скобки" "\\left(1+\\sqrt{\\frac{a}{b}}\\right)^2" display)
    ("matrix" "Матрица" "\\begin{pmatrix}a_{11}&a_{12}\\\\a_{21}&a_{22}\\end{pmatrix}" display)
    ("inline-fraction" "Дроби в абзаце" "\\frac{1}{2}+\\frac{n+1}{n-1}")
    ("inline-roots" "Границы корня" "\\sqrt{x}z+\\sqrt{xz}+\\sqrt{a+b}z")
    ("inline-nested" "Вложенные корни" "\\sqrt{1+\\sqrt{x}}z+\\sqrt{\\sqrt{x+y}}z")
    ("inline-mixed" "Дробь под корнем и в знаменателе" "\\sqrt{\\frac{a}{b}}z+\\frac{1}{1+\\frac{1}{n}}")
    ("script-ratios" "Индексы в числителе и знаменателе" "\\frac{x_i^2}{2n}+\\frac{a}{b^2}+\\frac{x_i^2+y_i^2}{n-1}")
    ("nested-ratios" "Вложенные дроби" "\\frac{1}{1+\\frac{1}{n}}+\\frac{\\frac12}{\\frac34}")
    ("inline-fences" "Скобки и степень всей дроби" "\\left(\\frac{x_i^2+y_i^2}{n-1}\\right)^{1/2}")
    ("inline-brackets" "Высота скобок и знака модуля" "\\left[1+\\frac{a}{b}\\right]^2+\\left|\\frac{x}{y}\\right|")
    ("wide-hats" "Ширина шляпки" "\\widehat{AB}+\\widehat{ABC}+\\widehat{xy}")
    ("wide-tildes" "Тильда и внешний индекс" "\\widetilde{xy}+\\widetilde{xyz}+\\widetilde{XYZ}_i")
    ("wide-arrows" "Направление стрелок" "\\overrightarrow{AB}+\\overleftarrow{XYZ}+\\overleftrightarrow{AB}")
    ("nested-pairs" "Вложенные индексы" "a_{i_j}^{k^2}+x_{i+1}^{q^{m-1}}")
    ("operators" "Знак и имя оператора" "u\\operatorname{\\circ}v\\quad x\\operatorname{\\scriptstyle{\\mathsf{AND}}}y")
    ("inclusion" "Отрицание включения" "A\\nsubseteq B\\qquad C\\nsupseteq D")
    ("product" "Пределы произведения" "\\prod_{k=1}^{m} a_k" display)
    ("integrals" "Пределы интеграла" "\\int_a^b f(x)\\,dx\\quad\\int\\limits_a^b f(x)\\,dx" display)
    ("overline" "Черта в индексе" "1_{\\overline{T}}+1_T=1\\quad X^{\\overline{T}}\\quad 1_{\\overline{XY}}")
    ("determinant" "Матрица и определитель" "A=\\begin{pmatrix}1&2\\\\3&4\\end{pmatrix},\\quad\\det A=\\begin{vmatrix}1&2\\\\3&4\\end{vmatrix}=-2" display)
    ("system" "Система уравнений" "\\left\\{\\begin{aligned}x+y&=1\\\\x-y&=2\\end{aligned}\\right." display)
    ("branches" "Определение по случаям" "f(x)=\\begin{cases}-x,&x<0\\\\0,&x=0\\\\x^2,&x>0\\end{cases}" display)
    ("spacing" "Запятая, операция и равенство" "f(x,y)=x+y")
    ("spacing-signs" "Знаки и скобки" "-x+y=-z\\quad a-(-b)=a+b")
    ("spacing-operators" "Оператор и индекс" "\\log_2 x+\\sin(x)=a_{i,j}")
    ("math-signs" "Звёздочка и минус" "a*b-c=-d")
    ("primes" "Штрихи у функций" "f'(x)+g''(x)=h(x)"))
  "Reference names, captions, literal bodies and optional display context.")

(defface prettytex-gallery-heading '((t :inherit font-lock-function-name-face :weight bold))
  "Sample headings in the gallery." :group 'prettytex)

(defvar-local prettytex-gallery--source nil)
(defvar-local prettytex-gallery--starts nil)

(defun prettytex-gallery--reference (file)
  "Read the bundled paths in FILE and match the current text color and size."
  (when (and (display-graphic-p) (image-type-available-p 'svg) (file-regular-p file))
    (let* ((font (font-at 0 nil (propertize "x" 'face 'prettytex-variable-face)))
           (size (or (and font (font-get font :size)) (frame-char-height)))
           (rgb (color-name-to-rgb (or prettytex--page-foreground
                                       (face-foreground 'default nil t))))
           (color (apply #'color-rgb-to-hex (append rgb '(2)))))
      (with-temp-buffer
        (insert-file-contents-literally file)
        (goto-char 1)
        (when (search-forward "<svg " nil t)
          (insert "fill='" color "' ")
          (while (re-search-forward "\\(width\\|height\\)='\\([0-9.]+\\)pt'" nil t)
            (replace-match (format "%s='%d'" (match-string 1)
                                   (max 1 (round (* size 0.1 (string-to-number (match-string 2))))))
                           t t))
          (create-image (buffer-string) 'svg t :scale 1.0 :ascent 'center))))))

(defun prettytex-gallery--render (body display)
  "Use the normal formula and grid layout without touching a document."
  (let* ((tree (prettytex--parse body))
         (text (and tree (prettytex--render tree (display-graphic-p) (or display t)))))
    (cond
     ((not text) (propertize body 'face 'warning))
     ((and (display-graphic-p) (get-text-property 0 'prettytex-grid text))
      (let ((faces face-remapping-alist) (table composition-function-table)
            (prettytex-center-display nil))
        (with-temp-buffer
          (setq-local face-remapping-alist faces composition-function-table table)
          (insert " ")
          (let ((ov (make-overlay 1 2)))
            (overlay-put ov 'prettytex-lines (split-string text "\n"))
            (prettytex--center ov)
            (concat (overlay-get ov 'before-string) (overlay-get ov 'display))))))
     (t text))))

(defun prettytex-gallery--label (label)
  (insert (propertize (format "  %-11s" label) 'face '(shadow fixed-pitch))))

(defun prettytex-gallery--sample (sample number)
  (pcase-let* ((`(,id ,caption ,body . ,context) sample)
               (file (expand-file-name (concat id ".svg") prettytex-gallery--directory))
               (text (prettytex-gallery--render body (car context)))
               (image (ignore-errors (prettytex-gallery--reference file))))
    (push (point) prettytex-gallery--starts)
    (insert (propertize (format "%02d   %s" number caption) 'face 'prettytex-gallery-heading)
            "\n")
    (prettytex-gallery--label "LaTeX-код")
    (insert (propertize body 'face 'fixed-pitch) "\n")
    (let ((label "PrettyTeX"))
      (dolist (line (split-string text "\n"))
        (prettytex-gallery--label label)
        (insert line "\n")
        (setq label "")))
    (prettytex-gallery--label "Эталон")
    (cond (image (insert (propertize " " 'display image 'help-echo body)))
          ((file-regular-p file)
           (insert-text-button "Открыть SVG" 'action (lambda (_) (find-file-other-window file))))
          (t (insert (propertize "Файл SVG отсутствует" 'face 'warning))))
    (insert "\n\n")))

(defun prettytex-gallery--refresh (&rest _)
  (let ((inhibit-read-only t)
        (pos (point)))
    (when (buffer-live-p prettytex-gallery--source)
      (dolist (key '(face-remapping-alist prettytex--page-foreground prettytex-scale
                     prettytex-math-spacing prettytex-math-spacing-scale prettytex-relation-space
                     prettytex-script-scale prettytex-script-minimum
                     prettytex-superscript-raise prettytex-subscript-lower
                     prettytex-paired-scripts prettytex-inline-stacks prettytex-wide-accents
                     prettytex-display-stacks prettytex-fraction-style))
        (set (make-local-variable key) (buffer-local-value key prettytex-gallery--source))))
    (erase-buffer)
    (setq prettytex-gallery--starts nil)
    (insert (propertize "Формулы   /   PrettyTeX и LaTeX" 'face 'bold)
            "\n" (propertize "n / p  пример     g  обновить     q  закрыть" 'face 'shadow) "\n\n")
    (cl-loop for sample in prettytex-gallery--samples for i from 1
             do (prettytex-gallery--sample sample i))
    (setq prettytex-gallery--starts (nreverse prettytex-gallery--starts))
    (goto-char (min pos (point-max)))
    (set-buffer-modified-p nil)))

(defun prettytex-gallery-next ()
  "Move to the next sample."
  (interactive)
  (goto-char (or (cl-find-if (lambda (p) (> p (point))) prettytex-gallery--starts)
                 (car prettytex-gallery--starts))))

(defun prettytex-gallery-previous ()
  "Move to the previous sample."
  (interactive)
  (goto-char (or (cl-find-if (lambda (p) (< p (point))) prettytex-gallery--starts :from-end t)
                 (car (last prettytex-gallery--starts)))))

(define-derived-mode prettytex-gallery-mode special-mode "PrettyTeX Gallery"
  "Compare fixed mathematical examples with their TeX references."
  (setq-local revert-buffer-function #'prettytex-gallery--refresh))

(define-key prettytex-gallery-mode-map (kbd "n") #'prettytex-gallery-next)
(define-key prettytex-gallery-mode-map (kbd "p") #'prettytex-gallery-previous)

;;;###autoload
(defun prettytex-gallery ()
  "Compare current formatting with bundled LaTeX references."
  (interactive)
  (let ((source (or prettytex-gallery--source (current-buffer))))
    (pop-to-buffer "*PrettyTeX Gallery*")
    (prettytex-gallery-mode)
    (setq prettytex-gallery--source source)
    (prettytex-gallery--refresh)
    (goto-char 1)))

(provide 'prettytex-gallery)
;;; prettytex-gallery.el ends here
