;;; -*- lexical-binding: t; -*-
(with-temp-buffer
  (let* ((disabled (buffer-disable-undo))
        (disabled-state (symbol-value 'buffer-undo-list))
        (enabled (buffer-enable-undo))
        (enabled-state (symbol-value 'buffer-undo-list))
        (same-buffer (buffer-enable-undo (current-buffer))))
    (prin1 (list disabled disabled-state enabled enabled-state same-buffer
                 (condition-case e (buffer-enable-undo 1)
                   (error (cons 'error e)))
                 (condition-case e (buffer-disable-undo 1)
                   (error (cons 'error e)))
                 (condition-case e (buffer-enable-undo nil nil)
                   (error (cons 'error e)))))
    (terpri)))
