;;; par-bcinterp-localized-cache.el --- Localized bytecode reads -*- lexical-binding: t; -*-

(require 'bytecomp)

(defun par-bcil-compiled (form)
  (let ((old-warnings byte-compile-warnings))
    (unwind-protect
        (progn
          (setq byte-compile-warnings nil)
          (let ((fn (byte-compile form)))
            (unless (byte-code-function-p fn)
              (error "expected GNU bytecode: %S" form))
            fn))
      (setq byte-compile-warnings old-warnings))))

(defvar par-bcil-value 'default-value)
(defun par-bcil-read () par-bcil-value)
(fset 'par-bcil-read (par-bcil-compiled '(lambda () par-bcil-value)))

(let ((left (generate-new-buffer " *par-bcil-left*"))
      (right (generate-new-buffer " *par-bcil-right*")))
  (unwind-protect
      (progn
        (with-current-buffer left
          (make-local-variable 'par-bcil-value)
          (setq par-bcil-value 'left-value))
        (with-current-buffer right
          (make-local-variable 'par-bcil-value)
          (setq par-bcil-value 'right-value))
        (let ((caller (par-bcil-compiled '(lambda () (par-bcil-read))))
              (default-writer
               (par-bcil-compiled '(lambda (value)
                                     (setq-default par-bcil-value value))))
              (dynamic (par-bcil-compiled
                        '(lambda (other)
                           (let ((par-bcil-value 'let-value))
                             (list (par-bcil-read)
                                   (buffer-local-value 'par-bcil-value other)
                                   (with-current-buffer other (par-bcil-read))))))))
          (prin1 (list 'buffers
                       (with-current-buffer left (funcall caller))
                       (with-current-buffer right (funcall caller))
                       (with-current-buffer left (funcall dynamic right))))
          (terpri)
          ;; A compiled caller resolves the live function cell on each call.
          (let ((before (with-current-buffer left (funcall caller))))
            (fset 'par-bcil-read
                  (par-bcil-compiled '(lambda () (list 'new par-bcil-value))))
            (with-current-buffer right (setq par-bcil-value 'redefined-right))
            (prin1 (list 'redefinition before
                         (with-current-buffer left (funcall caller))
                         (with-current-buffer right (funcall caller))))
            (terpri)
            (funcall default-writer 'new-default)
            (with-current-buffer left (kill-local-variable 'par-bcil-value))
            (prin1 (list 'default-after-kill
                         (with-current-buffer left (funcall caller))
                         (buffer-local-value 'par-bcil-value left)))
            (terpri)))
        ;; Registration after an explicit local must still mark the variable
        ;; automatically local for assignments in other buffers.
        (defvar par-bcil-auto 'auto-default)
        (fset 'par-bcil-read-auto
              (par-bcil-compiled '(lambda () par-bcil-auto)))
        (with-current-buffer left
          (make-local-variable 'par-bcil-auto)
          (setq par-bcil-auto 'left-auto))
        (make-variable-buffer-local 'par-bcil-auto)
        (with-current-buffer right
          (setq par-bcil-auto 'right-auto)
          (par-bcil-read-auto))
        (prin1 (list 'automatic
                     (buffer-local-value 'par-bcil-auto left)
                     (buffer-local-value 'par-bcil-auto right)
                     (default-value 'par-bcil-auto)
                     (local-variable-if-set-p 'par-bcil-auto left)
                     (local-variable-if-set-p 'par-bcil-auto right)))
        (terpri)
        (with-current-buffer right
          (par-bcil-read-auto)
          (kill-all-local-variables))
        (prin1 (list 'kill-all
                     (with-current-buffer right (par-bcil-read-auto))
                     (buffer-local-value 'par-bcil-auto right)
                     (local-variable-p 'par-bcil-auto right)))
        (terpri))
    (when (buffer-live-p left) (kill-buffer left))
    (when (buffer-live-p right) (kill-buffer right))))

;; Warm one buffer, switch to another, then remove and recycle the selected
;; cell. A stale per-symbol cached pair would return OTHER's value (991).
(defvar par-bcil-recycled 'recycled-default)
(defvar par-bcil-other 'other-default)
(defun par-bcil-read-recycled () par-bcil-recycled)
(fset 'par-bcil-read-recycled
      (par-bcil-compiled '(lambda () par-bcil-recycled)))
(let ((peer (generate-new-buffer " *par-bcil-peer*"))
      (reader (symbol-function 'par-bcil-read-recycled)))
  (unwind-protect
      (progn
        (with-current-buffer peer
          (make-local-variable 'par-bcil-recycled)
          (setq par-bcil-recycled 'peer-value)
          (funcall reader))
        (with-temp-buffer
          (make-local-variable 'par-bcil-recycled)
          (setq par-bcil-recycled 'main-value)
          (let ((warm (funcall reader)))
            (kill-local-variable 'par-bcil-recycled)
            (make-local-variable 'par-bcil-other)
            (setq par-bcil-other 991)
            (prin1 (list 'recycled warm (funcall reader)
                         (buffer-local-value 'par-bcil-recycled (current-buffer))))
            (terpri))))
    (when (buffer-live-p peer) (kill-buffer peer))))

(defvar par-bcil-killed 'killed-default)
(defvar par-bcil-killed-other 'killed-other-default)
(defun par-bcil-read-killed () par-bcil-killed)
(fset 'par-bcil-read-killed
      (par-bcil-compiled '(lambda () par-bcil-killed)))
(let ((original (current-buffer))
      (buffer (generate-new-buffer " *par-bcil-killed*")))
  (unwind-protect
      (progn
        (set-buffer buffer)
        (make-local-variable 'par-bcil-killed)
        (setq par-bcil-killed 'killed-local)
        (let ((warm (par-bcil-read-killed)))
          (set-buffer original)
          (kill-buffer buffer)
          (setq buffer (generate-new-buffer " *par-bcil-killed*"))
          (set-buffer buffer)
          (make-local-variable 'par-bcil-killed-other)
          (setq par-bcil-killed-other 991)
          (prin1 (list 'same-name-buffer-kill warm
                       (par-bcil-read-killed)
                       (buffer-local-value 'par-bcil-killed buffer)))
          (terpri)))
    (set-buffer original)
    (when (buffer-live-p buffer) (kill-buffer buffer))))

;;; par-bcinterp-localized-cache.el ends here
