;;; check-hybrid.el --- Measure actual graphical previews -*- lexical-binding: t; -*-

;;; Commentary:
;; Run explicitly in a separate graphical Emacs.  This test forces visible
;; and off-screen previews of a local file you trust.  It invokes TeX
;; and may take several minutes.  Only aggregate counts are reported.

;;; Code:
(require 'prettytex-org)

(defun prettytex-check-hybrid--rows ()
  (let (rows)
    (org-element-map (org-element-parse-buffer) '(latex-fragment latex-environment)
      (lambda (item)
        (let* ((value (org-element-property :value item))
               (env (eq (org-element-type item) 'latex-environment))
               (beg (org-element-property (if env :post-affiliated :begin) item)))
          (when (or env (string-match-p (rx string-start (or "\\(" "\\[" "$")) value))
            (push (list beg (+ beg (length (string-trim-right value)))
                        (cond ((not env) :fragments)
                              ((string-match-p (rx string-start (* blank) "\\begin{figure}") value)
                               :figures)
                              (t :environments)))
                  rows))))
      nil nil '(comment-block src-block example-block export-block))
    (nreverse rows)))

(defun prettytex-check-hybrid--result (row)
  (pcase-let* ((`(,beg ,end ,kind) row)
               (ovs (cl-remove-if-not
                     (lambda (ov) (or (overlay-get ov 'prettytex-preview)
                                      (overlay-get ov 'prettytex-math)))
                     (overlays-at beg)))
               (ov (and (= 1 (length ovs)) (= beg (overlay-start (car ovs)))
                        (= end (overlay-end (car ovs))) (car ovs))))
    (when (and ov (overlay-get ov 'prettytex-preview))
      (prettytex--preview-start ov)
      (while prettytex--preview-process
        (accept-process-output prettytex--preview-process 0.1)))
    (let ((value (and ov (overlay-get ov 'display))))
      (cond
       ((and (stringp value) (> (length value) 0)
             (cl-loop for i from 0 below (length value)
                      always (or (memq (aref value i) '(?\s ?\t))
                                 (let ((font (font-at i nil value)))
                                   (and font (font-has-char-p font (aref value i)))))))
        :strings)
       ((and (eq (car-safe value) 'image) (eq (plist-get (cdr value) :type) 'svg)
             (let ((size (image-size value t))) (and (> (car size) 2) (> (cdr size) 2))))
        kind)
       (t :failed)))))

(defun prettytex-check-hybrid (file &optional trusted)
  "Measure previews for FILE only with explicit consent TRUSTED."
  (interactive (let ((file (read-file-name "Org file: ")))
                 (list file (yes-or-no-p (format "Trust %s and its TeX dependencies? " file)))))
  (unless trusted (user-error "This test runs TeX and requires a trusted file"))
  (unless (display-graphic-p) (user-error "A graphical frame is required"))
  (let ((org-mode-hook nil) (org-inhibit-startup t)
        (prettytex-org-disk-cache nil) ; Audit actual generation without writing to FILE's project.
        (prettytex-time-budget nil) (gc-cons-threshold (* 100 1024 1024)))
    (with-temp-buffer
      (org-mode)
      (insert-file-contents file)
      (setq-local buffer-file-name (expand-file-name file))
      (setq-local default-directory (file-name-directory buffer-file-name))
      (goto-char (point-max))
      (let ((tick (buffer-chars-modified-tick))
            (rows (prettytex-check-hybrid--rows))
            (counts (list :strings 0 :fragments 0 :environments 0 :figures 0 :failed 0)))
        (unwind-protect
            (progn
              (prettytex-set-display 'hybrid)
              (prettytex-refresh-preamble)
              (prettytex-trust-build)
              ;; Realize frame faces before querying thousands of glyphs.
              (redisplay t)
              (prettytex--fontify (point-min) (point-max))
              (dolist (row rows)
                (cl-incf (plist-get counts (prettytex-check-hybrid--result row))))
              (cl-assert (= tick (buffer-chars-modified-tick)))
              (message "Total %d, %S" (length rows) counts)
              counts)
          (prettytex-org-mode -1)
          (setq-local buffer-file-name nil))))))

(provide 'check-hybrid)
;;; check-hybrid.el ends here
