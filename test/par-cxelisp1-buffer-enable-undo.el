(with-temp-buffer
  (let ((before (local-variable-p (quote buffer-undo-list))))
    (buffer-enable-undo)
    (prin1 (list before
                 (local-variable-p (quote buffer-undo-list))
                 buffer-undo-list))
    (terpri)))
