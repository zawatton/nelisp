(defun buffer-enable-undo (&rest arguments)
  "Start keeping undo information for BUFFER, defaulting to current.
BUFFER may be a buffer or its name.  Clear disabled undo lists, but
preserve any existing undo history.  Return nil."
  (unless (<= (length arguments) 1)
    (signal 'wrong-number-of-arguments
            (list 'buffer-enable-undo (length arguments))))
  (let ((buffer (car arguments)))
    (let ((target
           (cond
            ((null buffer) (current-buffer))
            ((bufferp buffer) buffer)
            ((stringp buffer)
             (or (get-buffer buffer) (error "No buffer named %s" buffer)))
            (t (signal 'wrong-type-argument (list 'stringp buffer))))))
      (when (buffer-live-p target)
        (with-current-buffer target
          (unless (local-variable-p 'buffer-undo-list)
            (make-local-variable 'buffer-undo-list))
          (when (eq buffer-undo-list t)
            (setq buffer-undo-list nil))
          (let ((nelisp-ec--current-buffer target))
            (when (eq (emacs-undo-buffer-undo-list) t)
              (emacs-undo-set-buffer-undo-list nil))))))
    nil))
