;;; -*- lexical-binding: t; -*-
(let ((normal (with-temp-buffer
                 (let ((handle (prepare-change-group)))
                   (activate-change-group handle)
                   (insert "a")
                   (undo-boundary)
                   (undo-auto-amalgamate)
                   (undo-amalgamate-change-group handle)
                   (accept-change-group handle)
                   (buffer-string))))
      (empty (with-temp-buffer
               (let ((handle (prepare-change-group)))
                 (activate-change-group handle)
                 (undo-boundary)
                 (undo-auto-amalgamate)
                 (undo-amalgamate-change-group handle)
                 (accept-change-group handle)
                 (buffer-string)))))
  (prin1 (list normal empty
               (condition-case e (undo-boundary t) (error (cons 'error e)))
               (condition-case e (undo-auto-amalgamate t) (error (cons 'error e)))
               (condition-case e (undo-amalgamate-change-group "bad") (error (cons 'error e)))))
  (terpri))
