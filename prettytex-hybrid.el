;;; prettytex-hybrid.el --- Visible preview queue for PrettyTeX -*- lexical-binding: t; -*-

;;; Commentary:
;; One worker per buffer, one owner per fragment.  Adapters prepare input
;; and decode the stock renderer's output.  A build must be explicitly
;; trusted in this buffer, even if a hook or file variable selects Hybrid.

;;; Code:
(require 'prettytex-core)
(require 'prettytex-deps)

(defcustom prettytex-auto-preview t
  "Allow automatic previews in Hybrid for explicitly trusted builds."
  :group 'prettytex :type 'boolean)

(cl-defstruct prettytex-backend
  "Adapter operations for one preview format.
BUILD returns a local build identity or nil.  PREPARE takes the raw
fragment and returns worker input.  COMMAND returns a fixed argv list.
RESTORE and READY handle cache lookup and installation, respectively.
RESET discards adapter-specific state.  BUSY delays work during a scan."
  type build prepare command restore ready reset busy destination)

(defvar-local prettytex--page-foreground nil
  "Foreground of a local page, or nil to follow the frame.")
(defvar-local prettytex--page-background nil
  "Local page background, or nil to follow the frame.")
(defvar-local prettytex--backend nil)
(defvar-local prettytex--preview-cache nil)
(defvar-local prettytex--preview-failures nil)
(defvar-local prettytex--preview-refresh-time nil)
(defvar-local prettytex--preview-timer nil)
(defvar-local prettytex--preview-editing nil)
(defvar-local prettytex--preview-process nil)
(defvar-local prettytex--preview-running nil)
(defvar prettytex--trusted-builds (make-hash-table :test #'eq :weakness 'key)
  "In-memory grants for specific buffers.  Never read from documents.")
(put 'prettytex--trusted-builds 'risky-local-variable t)

(defun prettytex--timed-command (seconds command)
  "Bound COMMAND even if the Emacs worker is cancelled during compilation."
  (append (list (or (executable-find "gtimeout") (executable-find "timeout")
                    (error "Install timeout or gtimeout for local previews"))
                "-k" "2s" (format "%ds" seconds))
          command))

(defun prettytex--preview-build ()
  (when-let* ((prettytex--backend)
              (id (funcall (prettytex-backend-build prettytex--backend))))
    (list (prettytex-backend-type prettytex--backend) id
          prettytex-preamble-profile prettytex--manual-default)))

(defun prettytex--preview-trusted-p ()
  (when-let* ((grant (gethash (current-buffer) prettytex--trusted-builds)))
    (equal grant (prettytex--preview-build))))

;;;###autoload
(defun prettytex-trust-build (&optional revoke)
  "Trust this local build for previews in the current buffer.
Only use this command for documents and dependencies you trust to run
through TeX.  With a prefix argument REVOKE the grant.  Disabling the
minor mode also revokes it.  This command does not select Hybrid."
  (interactive "P")
  (if revoke
      (remhash (current-buffer) prettytex--trusted-builds)
    (let ((id (or (prettytex--preview-build)
                  (user-error "Enable PrettyTeX and select one local build first"))))
      (puthash (current-buffer) id prettytex--trusted-builds)))
  (when (eq prettytex-display 'hybrid) (prettytex--refresh))
  (message "PrettyTeX preview trust: %s"
           (or (gethash (current-buffer) prettytex--trusted-builds) "revoked")))

(defun prettytex--preview-active-p ()
  (and prettytex--backend (eq prettytex-display 'hybrid) prettytex-auto-preview
       (prettytex--preview-trusted-p) (display-graphic-p)
       (image-type-available-p (prettytex-backend-type prettytex--backend))))

(defun prettytex--preview-busy-p ()
  (or prettytex--watch-timer
      (when-let* ((busy (prettytex-backend-busy prettytex--backend)))
        (funcall busy))))

(defun prettytex--preview-at-point-p (ov)
  (and (overlay-buffer ov) (<= (overlay-start ov) (point)) (< (point) (overlay-end ov))))

(defun prettytex--preview-width ()
  "Return the pixel budget shared by all windows showing this buffer."
  ;; With visual-line-mode an oversized image can stall Emacs 30 redisplay.
  ;; Body width includes line numbers.  Leave room for continuation glyphs.
  (cl-loop for win in (get-buffer-window-list nil nil t)
           when (display-graphic-p (window-frame win))
           minimize (with-selected-window win
                      (max 1 (- (window-body-width win t)
                                (line-number-display-width t)
                                (* 2 (frame-char-width)))))))

(defun prettytex--preview-digit (win)
  "Measure the same digit and face used by the text renderer in WIN."
  (when (and win (display-graphic-p (window-frame win)))
    (let ((sample (propertize "1" 'face (list (list :height (float prettytex-scale))
                                               'prettytex-number-face))))
      (when-let* ((font (font-at 0 win sample))
                  (glyph (aref (font-get-glyphs font 0 1 sample) 0))
                  (height (aref glyph 7))
                  ((> height 0)))
        height))))

(defun prettytex--graphic-height ()
  (cl-loop for win in (get-buffer-window-list nil nil t)
           when (display-graphic-p (window-frame win))
           minimize (max 1 (- (window-body-height win t)
                              (* 2 (frame-char-height (window-frame win)))))))

(defun prettytex--picture-display (ov image)
  "Center a standalone picture while keeping its source flush left."
  (when (overlay-get ov 'prettytex-centered)
    (overlay-put ov 'before-string
                 (when image (prettytex--center-space (round (/ (car (image-size image t)) 2))))))
  (overlay-put ov 'display image))

(defun prettytex--preview-fit (image width digit)
  "Match IMAGE to DIGIT and cap its width without changing the cache."
  (let* ((props (and (eq (car-safe image) 'image) (cdr image)))
         (reference (plist-get props :prettytex-digit))
         (height (and (plist-get props :prettytex-tikz) (prettytex--graphic-height)))
         (scale (and reference digit (/ (float digit) reference))))
    (if (and props (or (and width (not (eql width (plist-get props :max-width))))
                       (and height (not (eql height (plist-get props :max-height))))
                       (and scale (not (eql scale (plist-get props :scale))))))
        (let ((copy (copy-sequence props)))
          (when width (setq copy (plist-put copy :max-width width)))
          (when height (setq copy (plist-put copy :max-height height)))
          (when scale (setq copy (plist-put copy :scale scale)))
          (cons 'image copy))
      image)))

(defun prettytex--preview-resize (win)
  "Refit ready previews after WIN or its margins change."
  (with-current-buffer (window-buffer win)
    (save-restriction
      (widen)
      (let ((width (prettytex--preview-width))
            (digit (prettytex--preview-digit win)))
        (dolist (ov (overlays-in (point-min) (point-max)))
          (when-let* ((image (overlay-get ov 'prettytex-image))
                      (fitted (prettytex--preview-fit image width digit))
                      ((not (eq fitted image))))
            (overlay-put ov 'prettytex-image fitted)
            ;; Keep the source visible while editing the fragment.
            (when (eq image (overlay-get ov 'display))
              (prettytex--picture-display ov fitted))))))))

(defun prettytex--preview-put (ov image)
  ;; Run after margin adjustments by modes such as Olivetti.
  (add-hook 'window-size-change-functions #'prettytex--preview-resize 95 t)
  (setq image (prettytex--preview-fit
               image (prettytex--preview-width)
               (and (eq (car-safe image) 'image) (plist-get (cdr image) :prettytex-digit)
                    (prettytex--preview-digit (get-buffer-window nil t)))))
  (prettytex--preview-display ov image))

(defun prettytex--preview-display (ov image)
  (overlay-put ov 'prettytex-preview 'ready)
  (overlay-put ov 'prettytex-image image)
  (if (prettytex--preview-at-point-p ov)
      (progn
        (setq prettytex--preview-editing ov)
        (prettytex--schedule-idle))
    (prettytex--picture-display ov image)))

(defun prettytex--preview-fail (ov key)
  (when key (puthash key t prettytex--preview-failures))
  (overlay-put ov 'display nil)
  (overlay-put ov 'prettytex-preview 'failed))

(defun prettytex--preview-cancel ()
  "Detach the job before signalling the process, including synchronous sentinels."
  (let ((process prettytex--preview-process))
    (setq prettytex--preview-running nil prettytex--preview-process nil)
    (when (and process (process-live-p process)) (delete-process process))))

(defun prettytex--preview-request (ov)
  "Build a reproducible worker payload and a build-specific cache key."
  (let* ((raw (buffer-substring-no-properties (overlay-start ov) (overlay-end ov)))
         (data (save-match-data
                 (save-excursion
                   (goto-char (overlay-start ov))
                   (funcall (prettytex-backend-prepare prettytex--backend) raw))))
         (print-length nil) (print-level nil)
         (payload (and data (encode-coding-string (prin1-to-string data) 'utf-8))))
    (when payload
      (cons (secure-hash
             'sha256
             (concat "prettytex-preview-1:"
                     (prin1-to-string
                      (list (prettytex--preview-build) raw prettytex-scale
                            (or prettytex--page-foreground (face-foreground 'default nil t))
                            (or prettytex--page-background (face-background 'default nil t))
                            ;; Drawings carry just the header and their own
                            ;; transitive file versions in the payload.
                            (unless (overlay-get ov 'prettytex-tikz)
                              prettytex--watched-files)))
                     payload))
            payload))))

(defun prettytex--preview-current-p (ov key)
  (and (eq (overlay-buffer ov) (current-buffer))
       (eq (overlay-get ov 'prettytex-preview) 'running)
       (prettytex--preview-active-p)
       (not (prettytex--preview-busy-p))
       (not (prettytex--versions-changed-p prettytex--watched-files))
       (equal key (car (prettytex--preview-request ov)))))

(defun prettytex--preview-finish (process buffer ov key dir destination)
  (unwind-protect
      (when (buffer-live-p buffer)
        (with-current-buffer buffer
          (when (and (eq process prettytex--preview-process)
                     (eq ov prettytex--preview-running))
            (setq prettytex--preview-process nil prettytex--preview-running nil)
            (when (overlay-buffer ov)
              (condition-case err
                  (cond
                   ((not (prettytex--preview-current-p ov key))
                    (overlay-put ov 'prettytex-preview 'pending))
                   ((and (eq (process-status process) 'exit)
                         (zerop (process-exit-status process)))
                    (funcall (prettytex-backend-ready prettytex--backend)
                             ov key (expand-file-name
                                     (format "preview.%s" (prettytex-backend-type prettytex--backend))
                                     dir) destination))
                   (t (prettytex--preview-fail ov key)))
                (error (message "PrettyTeX preview: %s" (error-message-string err))
                       (prettytex--preview-fail ov key))))
            (prettytex--preview-schedule))))
    (when-let* ((timer (process-get process 'timeout))) (cancel-timer timer))
    (when (file-directory-p dir) (delete-directory dir t))))

(defun prettytex--preview-launch (ov key payload destination)
  "Run the adapter worker with data on stdin, never as command arguments."
  (let* ((buffer (current-buffer))
         (command (funcall (prettytex-backend-command prettytex--backend)))
         (dir (make-temp-file "prettytex-preview-" t))
         (default-directory (file-name-as-directory dir))
         (process-environment (copy-sequence process-environment)))
    (setenv "TEXMFOUTPUT" dir)
    (setenv "openout_any" "p")
    (setenv "shell_escape" "f")
    (condition-case err
        (progn
          (setq prettytex--preview-process
                (make-process
                 :name "prettytex-preview" :buffer nil :noquery t
                 :connection-type 'pipe :coding 'binary :command command
                 :sentinel
                 (lambda (p _event)
                   (when (memq (process-status p) '(exit signal))
                     (prettytex--preview-finish p buffer ov key dir destination)))))
          (process-put prettytex--preview-process 'timeout
                       (run-at-time 45 nil
                                    (lambda (p)
                                      (when (process-live-p p) (delete-process p)))
                                    prettytex--preview-process))
          (process-send-string prettytex--preview-process
                               (concat (base64-encode-string payload t) "\n"))
          (process-send-eof prettytex--preview-process))
      (error
       (prettytex--preview-cancel)
       (when (file-directory-p dir) (delete-directory dir t))
       (signal (car err) (cdr err))))))

(defun prettytex--preview-start (ov)
  "Check trust again at dispatch.  A cache hit needs no worker slot."
  (when (and (eq (overlay-buffer ov) (current-buffer))
             (eq (overlay-get ov 'prettytex-preview) 'pending)
             (not (prettytex--preview-at-point-p ov))
             (prettytex--preview-active-p)
             (not (prettytex--preview-busy-p))
             (not prettytex--preview-running))
    (let (key)
      (condition-case err
          (cond
           ((prettytex--versions-changed-p prettytex--watched-files)
            (prettytex--schedule-check))
           ;; An external compiler can only read saved dependencies.
           ((or (cl-some (lambda (entry) (bufferp (cadr entry))) prettytex--watched-files)
                (cl-some (lambda (issue) (not (eq (car issue) 'not-local)))
                         prettytex-build-diagnostics))
            (prettytex--preview-fail ov nil))
           (t
            (let* ((request (prettytex--preview-request ov))
                   (path (prettytex-backend-destination prettytex--backend))
                   (file (and path request (funcall path (car request)))))
              (setq key (car request))
              (when (overlay-get ov 'prettytex-tikz)
                (overlay-put ov 'prettytex-key key))
              (cond
               ((or (not key) (gethash key prettytex--preview-failures))
                (prettytex--preview-fail ov key))
               ((funcall (prettytex-backend-restore prettytex--backend) ov key file))
               (t
                (setq prettytex--preview-running ov)
                (overlay-put ov 'prettytex-preview 'running)
                (unwind-protect
                    (prettytex--preview-launch ov key (cdr request) file)
                  (unless prettytex--preview-process
                    (setq prettytex--preview-running nil))))))))
        (error (message "PrettyTeX preview: %s" (error-message-string err))
               (prettytex--preview-fail ov key))))))

(defun prettytex--preview-next (buffer)
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when prettytex--preview-timer (cancel-timer prettytex--preview-timer))
      (setq prettytex--preview-timer nil)
      (when (and (not prettytex--preview-running) (prettytex--preview-active-p))
        (if (prettytex--preview-busy-p) (prettytex--preview-schedule)
          (dolist (win (get-buffer-window-list nil nil 'visible))
            (with-selected-window win
              (dolist (ov (overlays-in (window-start) (window-end nil t)))
                (when (and (not prettytex--preview-running)
                           (eq (overlay-get ov 'prettytex-preview) 'pending)
                           (not (invisible-p (overlay-start ov))))
                  (prettytex--preview-start ov))))))))))

(defun prettytex--preview-schedule (&rest _)
  (when (and (prettytex--preview-active-p) (not prettytex--preview-timer))
    (setq prettytex--preview-timer
          (funcall (if (current-idle-time) #'run-at-time #'run-with-idle-timer)
                   0.2 nil #'prettytex--preview-next (current-buffer)))))

(defun prettytex--preview-offer (fragment)
  (let ((beg (prettytex-fragment-beg fragment)) (end (prettytex-fragment-end fragment)))
    (when (and (prettytex--preview-active-p)
               (not (invisible-p beg))
               (not (cl-some (lambda (o) (or (overlay-get o 'prettytex-preview)
                                             (overlay-get o 'display)))
                             (overlays-in beg end))))
      (let ((ov (make-overlay beg end nil t nil)))
        (when (eq (prettytex-fragment-kind fragment) 'tikz)
          (overlay-put ov 'prettytex-tikz t)
          (overlay-put ov 'prettytex-centered t))
        (overlay-put ov 'prettytex-preview 'pending)
        (overlay-put ov 'prettytex-owned t)
        (overlay-put ov 'evaporate t)
        (overlay-put ov 'modification-hooks (list #'prettytex--preview-modified))
        (when (prettytex--preview-at-point-p ov) (setq prettytex--preview-editing ov))
        (prettytex--preview-schedule)))))

(defun prettytex--preview-modified (ov &rest _)
  (when-let* ((beg (overlay-start ov)))
    (when (eq ov prettytex--preview-running) (prettytex--preview-cancel))
    (when (eq ov prettytex--preview-editing) (setq prettytex--preview-editing nil))
    (jit-lock-refontify beg (overlay-end ov))
    (delete-overlay ov)
    (prettytex--preview-schedule)))

(defun prettytex--preview-move ()
  (let ((old prettytex--preview-editing))
    (when (and old (not (prettytex--preview-at-point-p old)))
      (setq prettytex--preview-editing nil)
      (when (overlay-buffer old)
        (prettytex--picture-display old (overlay-get old 'prettytex-image))
        (prettytex--preview-schedule))))
  (dolist (ov (overlays-at (point)))
    (when (overlay-get ov 'prettytex-preview)
      (setq prettytex--preview-editing ov)
      (prettytex--picture-display ov nil))))

(defun prettytex--preview-clear (&optional keep-drawings)
  "Clear previews.  On dependency updates KEEP-DRAWINGS with unchanged inputs."
  (unless keep-drawings
    (remove-hook 'window-size-change-functions #'prettytex--preview-resize t))
  (prettytex--preview-cancel)
  (when-let* ((prettytex--backend)
              (reset (prettytex-backend-reset prettytex--backend)))
    (funcall reset))
  (when prettytex--preview-timer (cancel-timer prettytex--preview-timer))
  (setq prettytex--preview-timer nil)
  (save-restriction
    (widen)
    (if (and keep-drawings (prettytex--preview-active-p))
        (dolist (ov (overlays-in (point-min) (point-max)))
          (when (and (overlay-get ov 'prettytex-owned)
                     (not (and (eq (overlay-get ov 'prettytex-preview) 'ready)
                               (overlay-get ov 'prettytex-key)
                               (equal (overlay-get ov 'prettytex-key)
                                      (car (ignore-errors (prettytex--preview-request ov)))))))
            (delete-overlay ov)))
      (remove-overlays (point-min) (point-max) 'prettytex-owned t)))
  (unless (and prettytex--preview-editing (overlay-buffer prettytex--preview-editing))
    (setq prettytex--preview-editing nil)))

(defun prettytex--preview-theme-changed (&rest _)
  (dolist (buf (buffer-list))
    (with-current-buffer buf
      (when (and prettytex--backend (eq prettytex-display 'hybrid)
                 (not prettytex--page-background))
        (prettytex--preview-clear)
        (jit-lock-refontify)))))

(defconst prettytex--preview-handlers
  '((enable-theme-functions prettytex--preview-theme-changed)
    (disable-theme-functions prettytex--preview-theme-changed)))

(defun prettytex--preview-enable (backend)
  (prettytex--use-handlers 'prettytex--preview-handlers)
  (setq prettytex--backend backend
        prettytex--preview-cache (make-hash-table :test #'equal)
        prettytex--preview-failures (make-hash-table :test #'equal))
  (add-hook 'window-scroll-functions #'prettytex--preview-schedule nil t)
  (add-hook 'kill-buffer-hook #'prettytex--preview-disable nil t))

(defun prettytex--preview-disable ()
  (prettytex--release-handlers 'prettytex--preview-handlers)
  (remove-hook 'window-scroll-functions #'prettytex--preview-schedule t)
  (remove-hook 'kill-buffer-hook #'prettytex--preview-disable t)
  (prettytex--preview-clear)
  (remhash (current-buffer) prettytex--trusted-builds)
  (setq prettytex--backend nil prettytex--preview-cache nil prettytex--preview-failures nil))

;;;###autoload
(defun prettytex-refresh-previews ()
  "Discard failures and cached images and retry visible fragments."
  (interactive)
  (unless (and prettytex--backend (eq prettytex-display 'hybrid))
    (user-error "Select Hybrid first"))
  (prettytex--preview-clear)
  (setq prettytex--preview-refresh-time (current-time))
  (clrhash prettytex--preview-cache)
  (clrhash prettytex--preview-failures)
  (save-restriction (widen) (jit-lock-refontify)))

(provide 'prettytex-hybrid)
;;; prettytex-hybrid.el ends here
