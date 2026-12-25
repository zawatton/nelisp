;;; ir-gct-row.el --- Post-collection typing fixture -*- lexical-binding: t; -*-

(defun selfgate-gct (n)
  "Insert N batches of 320 characters via the normal editing command."
  (with-temp-buffer
    (text-mode)
    (buffer-enable-undo)
    (insert "Existing text\n")
    (let ((start (point))
          (last-command-event ?x)
          (this-command 'self-insert-command))
      (garbage-collect)
      (dotimes (_ n)
        (dotimes (_ 320)
          (self-insert-command 1)))
      (unless (and (= (- (point) start) (* 320 n))
                   (equal (buffer-substring-no-properties start (point))
                          (make-string (* 320 n) ?x)))
        (error "Post-GC typing did not produce the expected text"))))
  (princ "IR-ROW-COMPLETE\n"))
