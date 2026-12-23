;;; par-jit-lock-edit.el --- Fontification after edits -*- lexical-binding: t; -*-

(require 'font-lock)
(require 'jit-lock)

(defvar jit-lock-start)
(defvar jit-lock-end)

(defun par-jit-lock-edit--line-flags ()
  (save-restriction
    (widen)
    (save-excursion
      (goto-char (point-min))
      (let (flags)
        (while (< (point) (point-max))
          (push (list (get-text-property (point) 'fontified)
                      (and (memq 'fontified (text-properties-at (point))) t))
                flags)
          (forward-line 1))
        (nreverse flags)))))

(defun par-jit-lock-edit--run (kind)
  (with-temp-buffer
    (emacs-lisp-mode)
    (buffer-enable-undo)
    (insert "(message \"one\")\n(message \"two\")\n(message \"three\")\n")
    (setq-local font-lock-mode t)
    (font-lock-mode-internal t)
    (font-lock-ensure)
    (let* ((base (current-buffer))
           (indirect (and (eq kind 'indirect)
                          (clone-indirect-buffer " *par-jit-indirect*" nil))))
      (unwind-protect
          (with-current-buffer (or indirect base)
            (let* ((first (point-min))
                   (second (save-excursion
                             (goto-char first)
                             (forward-line 1)
                             (point)))
                   (third (save-excursion
                            (goto-char second)
                            (forward-line 1)
                            (point)))
                   (position (+ second 2))
                   calls)
              ;; The marker is visible even when the effective property is nil.
              (with-silent-modifications
                (put-text-property first (point-max) 'fontified t)
                (when (eq kind 'read-only)
                  (put-text-property first third 'read-only t)))
              (set-buffer-modified-p nil)
              (goto-char position)
              (when (eq kind 'narrowed)
                (narrow-to-region second third))
              (add-hook 'jit-lock-after-change-extend-region-functions
                        (lambda (beg end old-len)
                          (push (list beg end old-len (point-min) (point-max)
                                      buffer-undo-list
                                      (and inhibit-read-only t)
                                      (and inhibit-modification-hooks t))
                                calls)
                          (setq jit-lock-start first jit-lock-end third)
                          (when (eq kind 'signal)
                            (error "extension stopped")))
                        t t)
              (let* ((undo buffer-undo-list)
                     (start (point-min))
                     (limit (point-max))
                     (result (condition-case err
                                 (progn (jit-lock-after-change position (1+ position) 0) 'ok)
                               (error (error-message-string err)))))
                (list kind result (nreverse calls)
                      (par-jit-lock-edit--line-flags)
                      (eq buffer-undo-list undo) (buffer-modified-p)
                      (= (point-min) start) (= (point-max) limit)
                      (= (point) position)
                      (and indirect
                           (with-current-buffer base (par-jit-lock-edit--line-flags)))))))
        (when indirect (kill-buffer indirect))))))

(dolist (kind '(ordinary narrowed read-only indirect signal))
  (prin1 (par-jit-lock-edit--run kind))
  (terpri))

(with-temp-buffer
  (insert "abcdef")
  (with-silent-modifications
    (put-text-property 1 4 'fontified nil)
    ;; A single interval with a different value must change.  An explicit
    ;; nil must also override an absent property in a later interval.
    (put-text-property 2 3 'fontified t)
    (let ((changed (get-text-property 2 'fontified)))
      (put-text-property 2 5 'fontified nil)
      (let ((tick (buffer-modified-tick)))
        (put-text-property 1 5 'fontified nil)
        (let ((same-tick (= tick (buffer-modified-tick))))
          (add-text-properties 1 5 '(fontified nil par-jit-extra t))
          (prin1 (list 'repeat changed same-tick
                       (mapcar (lambda (p)
                                 (and (memq 'fontified (text-properties-at p)) t))
                               '(1 2 3 4 5))
                       (get-text-property 3 'par-jit-extra)))))))
  (terpri))

(with-temp-buffer
  (emacs-lisp-mode)
  (insert "(message \"one\")\n(message \"two\")\n")
  (let ((wide-position 11) (narrow-position 28))
    (syntax-ppss wide-position)
    (save-restriction
      (narrow-to-region 17 (point-max))
      (syntax-ppss narrow-position)
      (syntax-ppss-flush-cache narrow-position)
      (syntax-ppss-flush-cache narrow-position)
      (prin1 (list 'cache (nth 8 (syntax-ppss narrow-position))
                   (progn (syntax-ppss-flush-cache (point-min))
                          (nth 8 (syntax-ppss narrow-position))))))
    (terpri)
    (prin1 (list 'wide (nth 8 (syntax-ppss wide-position))))
    (terpri)))

(princ "jit-lock edit complete\n")
