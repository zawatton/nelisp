;;; par-overlays-speed2.el --- overlay creation and lookup semantics -*- lexical-binding: t; -*-
(defun ov2-row (name thunk) (princ (format "%s %S\n" name (condition-case e (funcall thunk) (error (list 'ERR (car e) (cdr e)))))))
(ov2-row "short ascii" (lambda () (with-temp-buffer (insert "abcdefgh") (let ((o (make-overlay 2 5))) (overlay-put o 'face 'bold) (list (length (overlays-at 3)) (length (overlays-in 1 6)) (next-overlay-change 1))))))
(ov2-row "long ascii" (lambda () (with-temp-buffer (insert (make-string 2048 ?a)) (let ((o (make-overlay 100 200))) (move-overlay o 1024 1500) (list (overlay-start o) (overlay-end o) (length (overlays-at 1100)))))))
(ov2-row "multibyte" (lambda () (with-temp-buffer (insert "é🙂xyz") (let ((o (make-overlay 2 4))) (list (overlay-start o) (overlay-end o) (length (overlays-in 1 5)))))))
(ov2-row "zero width" (lambda () (with-temp-buffer (insert "abc") (let ((o (make-overlay 2 2))) (list (overlay-start o) (next-overlay-change 1))))))
(ov2-row "invalid bounds" (lambda () (with-temp-buffer (insert "abc") (make-overlay 0 9))))
