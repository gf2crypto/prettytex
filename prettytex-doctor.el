;;; prettytex-doctor.el --- Inspect the current PrettyTeX setup -*- lexical-binding: t; -*-

;;; Commentary:
;; Report local prerequisites separately from the active buffer's policy.
;; Do not invoke TeX, expand Org includes, evaluate templates, or grant trust.

;;; Code:
(require 'prettytex)
(require 'prettytex-typography)

(defvar AUCTeX-version)
(defvar preview-version)
(defvar reftex-version)
(defvar org-latex-compiler)
(defvar prettytex-org--preview-preamble)
(defvar prettytex-org-preview-template-function)
(defvar prettytex-current-master)
(defvar prettytex--master-paths)
(defvar prettytex-latex--header)
(defvar prettytex-latex--drawing-engines)
(defvar prettytex--references)
(defvar prettytex--reference-previous)
(defvar prettytex-latex-appearance-features)
(declare-function org-version "org" (&optional here full message))
(declare-function org-element-context "org-element" (&optional element pos))
(declare-function org-element-type "org-element" (element))

(defconst prettytex--doctor-programs
  '("latex" "pdflatex" "xelatex" "lualatex" "dvisvgm" "dvipng" "pdftocairo" "rsvg-convert"))

(defun prettytex--doctor-version (library)
  "Read a local library header without loading any optional package."
  (when-let* ((file (locate-library library)))
    (let ((source (concat (file-name-sans-extension file) ".el")))
      (or (and (not (file-remote-p source)) (file-regular-p source)
               (ignore-errors
                 (with-temp-buffer
                   (insert-file-contents-literally source nil 0 4096)
                   (when (re-search-forward
                          (rx bol ";; " (? "Package-") "Version:" (+ blank) (group (+ (not space))))
                          nil t)
                     (match-string-no-properties 1)))))
          (when (string-match (rx "-" (group digit (+ (any "0-9."))) "/" (+ (not (any "/"))) eos)
                              file)
            (match-string 1 file))
          "версия неизвестна"))))

(defun prettytex--doctor-packages ()
  "Prefer loaded version numbers when the load path has changed."
  (let ((reftex (locate-library "reftex"))
        (auctex (and (locate-library "tex") (locate-library "latex")
                     (or (bound-and-true-p AUCTeX-version)
                         (prettytex--doctor-version "auctex")
                         (prettytex--doctor-version "tex")))))
    (append
     (list (cons "Emacs" emacs-version)
           (cons "PrettyTeX" (prettytex--doctor-version "prettytex"))
           (cons "Org" (if (featurep 'org) (org-version) (prettytex--doctor-version "org")))
           (cons "AUCTeX" auctex)
           (cons "RefTeX" (or (bound-and-true-p reftex-version)
                              (and reftex
                                   (if (file-in-directory-p reftex (expand-file-name "../lisp" data-directory))
                                       emacs-version
                                     (prettytex--doctor-version "reftex")))))
           (cons "preview-latex" (and (locate-library "preview")
                                     (or (bound-and-true-p preview-version) auctex
                                         (prettytex--doctor-version "preview")))))
     (mapcar (lambda (name) (cons name (prettytex--doctor-version name)))
             '("org-fragtog" "org-modern" "olivetti" "citar")))))

(defun prettytex--doctor-org-engine ()
  "Read a known export setting or a literal compiler keyword in this file."
  (or (and (consp (bound-and-true-p prettytex-org--preview-preamble))
           (nth 1 prettytex-org--preview-preamble))
      (when (derived-mode-p 'org-mode)
        (save-excursion
          (save-restriction
            (widen)
            (goto-char 1)
            (let ((case-fold-search t))
              (catch 'found
                (while (re-search-forward
                        (rx bol (* blank) "#+latex_compiler:" (* blank) (group (+ (not space))))
                        nil t)
                  (let ((name (match-string-no-properties 1)))
                    (when (eq (org-element-type (org-element-context)) 'keyword)
                      (throw 'found name)))))))))
      (bound-and-true-p org-latex-compiler) "pdflatex"))

(defun prettytex--doctor-heading (title)
  (concat "\n" (propertize title 'face 'bold) "\n"))

(defun prettytex--doctor-status (label reasons)
  (let ((missing (delete-dups (delq nil reasons))))
    (concat "  " label " — "
            (if missing (propertize (string-join missing ", ") 'face 'warning)
              (propertize "доступно" 'face 'success))
            "\n")))

(defun prettytex--doctor-features (packages programs images graphic org-engine tikz-engine)
  "Explain each independent route, including prerequisites shared by several."
  (cl-labels
      ((program (name) (unless (cdr (assoc name programs)) (concat "нет " name)))
       (package (name &optional minimum)
         (let ((v (cdr (assoc name packages))))
           (cond ((null v) (concat "нет " name))
                 ((and minimum (string-match-p (rx bos digit) v) (version< v minimum))
                  (format "нужен %s %s или новее" name minimum)))))
       (image (type)
         (cond ((not graphic) "нужен графический Emacs")
               ((not (memq type images)) (format "Emacs не поддерживает %s" type))))
       (check (label &rest reasons) (prettytex--doctor-status label reasons)))
    (let ((emacs (package "Emacs" "29.1"))
          (org (package "Org" "9.6"))
          (tex (package "AUCTeX"))
          (preview (package "preview-latex"))
          (timer (unless (cdr (assoc "timeout" programs)) "нет gtimeout или timeout"))
          (png (image 'png)))
      (concat
       (check "Формулы Org без TeX" emacs org)
       (check "Формулы AUCTeX без TeX" emacs tex)
       (check (format "Hybrid в Org (%s)" org-engine) emacs org (image 'svg) timer
              (pcase org-engine
                ((or "latex" "pdflatex") (program "latex"))
                ("xelatex" (program "xelatex"))
                (_ "нужен latex, pdflatex или xelatex"))
              (program "dvisvgm"))
       (check "Hybrid в AUCTeX" emacs tex preview png timer (program "latex") (program "dvipng"))
       (check (format "TikZ в AUCTeX (%s)" tikz-engine) emacs tex preview png timer
              (if (member tikz-engine (or (bound-and-true-p prettytex-latex--drawing-engines)
                                         '("pdflatex" "xelatex" "lualatex")))
                  (program tikz-engine) "движок не поддерживается")
              (program "pdftocairo"))
       (check "Вставленные PDF" tex png timer (program "pdftocairo"))
       (check "Вставленные SVG" tex png timer (program "rsvg-convert"))
       (check "Вставленные PNG" tex png)
       (check "Вставленные JPEG" tex (image 'jpeg))
       (check "Открытие PDF по цитате" tex (package "citar"))
       (check "Обратные ссылки по C-c &" tex (package "RefTeX"))))))

(defun prettytex--doctor-policy (org)
  "Explain current preview gates without calling a custom template reader."
  (let* ((grant (gethash (current-buffer) prettytex--trusted-builds))
         (custom (and org (bound-and-true-p prettytex-org-preview-template-function)))
         (build (and prettytex--backend (not custom) (ignore-errors (prettytex--preview-build))))
         (failures (and prettytex--preview-failures (hash-table-count prettytex--preview-failures))))
    (concat
     (cond
      ((not prettytex--adapter) "  PrettyTeX выключен. Для включения вызовите M-x prettytex-setup.\n")
      (t
       (concat
        (format "  Режим %s, пресет %s.\n" prettytex-display prettytex-current-preset)
        (when (and org prettytex-org-math-only)
          "  В Org включена только математика. Для таблиц LaTeX и алгоритмов выберите пресет edit.\n")
        (when (and (not org) (bound-and-true-p prettytex-current-master))
          (format "  Главный файл — %s.\n" (file-name-nondirectory prettytex-current-master)))
        (unless (eq prettytex-display 'hybrid)
          "  Для автопредпросмотра выберите hybrid через M-x prettytex-set-display.\n")
        (unless prettytex-auto-preview
          "  Автопредпросмотр выключен. Проверьте prettytex-auto-preview.\n")
        (cond
         ((or (not buffer-file-name) (file-remote-p buffer-file-name))
          "  Для предпросмотра нужен локальный файл.\n")
         ((and (not org) (not (bound-and-true-p prettytex-current-master)))
          "  Не выбран главный файл. Вызовите M-x prettytex-select-master.\n")
         ((and (not org) (not (length= prettytex--master-paths 1)))
          "  Нужен один путь включения. Проверьте M-x prettytex-describe-build.\n")
         ((and (not custom) (not build))
          "  Сборка не подтверждена. Проверьте M-x prettytex-describe-build.\n")
         ((or (not grant) (and (not custom) (not (equal grant build))))
          "  Нет разрешения для сборки. Только если доверяете её файлам, вызовите M-x prettytex-trust-build.\n")
         (custom "  Разрешение выдано. Совпадение шаблона проверит Hybrid при запуске.\n")
         (t "  Для выбранной сборки есть разрешение на предпросмотр.\n"))
        (when (eq (if org (bound-and-true-p prettytex-org--preview-preamble)
                    (bound-and-true-p prettytex-latex--header)) 'failed)
          "  Не удалось подготовить преамбулу для предпросмотра.\n")
        (when (and failures (> failures 0))
          (format "  Ошибок предпросмотра в кеше — %d. После исправления вызовите M-x prettytex-refresh-previews.\n"
                  failures)))))
     (when (and (not org) prettytex--adapter
                (not (bound-and-true-p prettytex-latex-appearance-mode)))
       "  Оформление ссылок и рисунков выключено. Проверьте prettytex-latex-appearance-mode.\n")
     (when (and (not org) (bound-and-true-p prettytex-latex-appearance-mode))
       (concat
        (unless (memq 'graphics prettytex-latex-appearance-features)
          "  Показ рисунков выключен. Вызовите M-x prettytex-toggle-graphics.\n")
        (cond
         ((not (memq 'references prettytex-latex-appearance-features))
          "  Оформление ссылок выключено.\n")
         ((not (bound-and-true-p prettytex--references))
          "  Нет проверенных номеров. Проверьте M-x prettytex-describe-build.\n")
         ((bound-and-true-p prettytex--reference-previous)
          "  Номера относятся к прошлой сборке.\n")))))))

(defun prettytex--doctor-fonts ()
  "Check the actual preset and the portable LaTeX preset in this frame."
  (let* ((name (or prettytex--font-choice prettytex-font-preset))
         (fonts (append prettytex--font-adjustments (alist-get name prettytex-font-presets)))
         (attrs (frame-monitor-attributes))
         (geometry (alist-get 'geometry attrs))
         (mm (alist-get 'mm-size attrs))
         (size (and prettytex-typography-mode (prettytex--size-points)))
         (body (ignore-errors (font-at 0 nil (propertize "M" 'face 'default))))
         seen lines)
    (dolist (preset (list fonts (alist-get 'latex prettytex-font-presets)))
      (pcase-dolist (`(,key . ,sample) '((:text-font . "AaЯёж") (:heading-font . "AaЯёж")
                                        (:math-font . "α∈𝔽𝒙𝜶") (:math-variable-font . "Ax")
                                        (:operator-font . "log") (:code-font . "AaЯёж")))
        (when-let* ((family (plist-get preset key))
                    ((not (member (cons family sample) seen))))
          (push (cons family sample) seen)
          (push (prettytex--doctor-status
                 (format "%s  %s" family sample)
                 (unless (prettytex--font-supports-p family sample)
                   '("нет семейства или знаков, используется замена")))
                lines))))
    (concat
     (format "  Экран %s, %s. Тема %s.\n"
             (if geometry (format "%s × %s пикс." (nth 2 geometry) (nth 3 geometry)) "без геометрии")
             (if (and (natnump (car mm)) (natnump (cadr mm)) (> (car mm) 0) (> (cadr mm) 0))
                 (format "%s × %s мм" (car mm) (cadr mm)) "размер в мм неизвестен")
             (or (car custom-enabled-themes) 'default))
     (format "  Набор %s, кегль %s. Текст в окне — %s\n"
             (if prettytex-typography-mode name "Emacs")
             (if size (format "%s пт" size) "Emacs")
             (if body (format "%s, %s пикс." (font-get body :family) (font-get body :size))
               (face-attribute 'default :family nil t)))
     "  Проверка семейств текущего набора и latex\n"
     (apply #'concat (nreverse lines)))))

(defun prettytex--doctor-report ()
  "Return a local report without compiling or changing the document."
  (save-excursion
    (save-match-data
      (let* ((org (derived-mode-p 'org-mode))
             (tex (derived-mode-p 'LaTeX-mode))
             (graphic (display-graphic-p))
             (images (and graphic (seq-filter #'image-type-available-p '(png jpeg svg))))
             (packages (prettytex--doctor-packages))
             (programs (cons (cons "timeout" (prettytex--timeout-program))
                             (mapcar (lambda (p) (cons p (executable-find p)))
                                     prettytex--doctor-programs)))
             (engine (or (and prettytex-current-build (prettytex-build-engine prettytex-current-build))
                         "pdflatex")))
        (concat
         (propertize "PrettyTeX" 'face 'bold)
         (format "   %s   %s   %s\n" system-type (or window-system "терминал") major-mode)
         (format "%s, строка %d, столбец %d\n"
                 (if buffer-file-name (file-name-nondirectory buffer-file-name) (buffer-name))
                 (line-number-at-pos nil t) (1+ (current-column)))
         (prettytex--doctor-heading "Текущий буфер")
         (if (or org tex) (prettytex--doctor-policy org)
           "  Для проверки настроек документа вызовите команду в Org или AUCTeX.\n")
         (prettytex--doctor-heading "Возможности по установленным компонентам")
         (prettytex--doctor-features packages programs images graphic
                                     (prettytex--doctor-org-engine) engine)
         "  Поиск программ выполнен по exec-path. Компиляция и проверка преамбулы не запускались.\n"
         (unless (cdr (assoc "timeout" programs))
           "  Для ограничения времени нужен gtimeout или timeout с поддержкой -k. Проверьте exec-path.\n")
         (prettytex--doctor-heading "Пакеты в load-path")
         (mapconcat (lambda (pair) (format "  %-16s %s" (car pair) (or (cdr pair) "не найден")))
                    packages "\n")
         "\n  Автозапуск prettytex-setup в Org / AUCTeX — "
         (mapconcat (lambda (hook)
                      (if (memq #'prettytex-setup (ensure-list (and (boundp hook) (default-value hook))))
                          "да" "нет"))
                    '(org-mode-hook LaTeX-mode-hook) " / ")
         "\n"
         (prettytex--doctor-heading "Экран и шрифты")
         (if graphic (prettytex--doctor-fonts)
           "  В терминале используются текстовые формулы. Графические шрифты не проверялись.\n")
         (prettytex--doctor-heading "Программы и ограничения времени")
         (mapconcat (lambda (pair)
                      (format "  %-18s %s" (if (equal (car pair) "timeout") "gtimeout / timeout" (car pair))
                              (or (cdr pair) "не найдена")))
                    programs "\n")
         (format "\n  Компилятор — %d с, dvipng и конвертеры рисунков — %d с.\n"
                 prettytex--compiler-seconds prettytex--converter-seconds)
         (format "  До принудительной остановки — ещё %d с. На процесс Hybrid целиком — %d с.\n"
                 prettytex--kill-seconds prettytex--worker-seconds)
         (unless noninteractive "\n  g — обновить отчёт, q — закрыть.\n"))))))

(defvar-local prettytex--doctor-source nil)

(defun prettytex--doctor-refresh (&rest _)
  (unless (buffer-live-p prettytex--doctor-source)
    (user-error "Исходный буфер закрыт. Вызовите prettytex-doctor в другом буфере"))
  (let* ((source prettytex--doctor-source)
         (window (get-buffer-window source t))
         (text (if window (with-selected-window window (prettytex--doctor-report))
                 (with-current-buffer source (prettytex--doctor-report))))
         (inhibit-read-only t))
    (erase-buffer)
    (insert text)
    (goto-char (point-min))
    (set-buffer-modified-p nil)))

;;;###autoload
(defun prettytex-doctor ()
  "Show prerequisites and current buffer settings without starting TeX.
Refresh with g, quit with q.  In batch mode print the report to stdout."
  (interactive)
  (if noninteractive
      (princ (prettytex--doctor-report))
    (let* ((source (or prettytex--doctor-source (current-buffer)))
           (name "*PrettyTeX Doctor*")
           (existing (get-buffer name))
           (output (if (and existing (buffer-local-value 'prettytex--doctor-source existing))
                       existing
                     (generate-new-buffer name))))
      (with-current-buffer output
        (special-mode)
        (setq prettytex--doctor-source source)
        (setq-local revert-buffer-function #'prettytex--doctor-refresh)
        (prettytex--doctor-refresh))
      (pop-to-buffer output))))

(provide 'prettytex-doctor)
;;; prettytex-doctor.el ends here
