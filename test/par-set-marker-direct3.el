;;; par-set-marker-direct3.el --- marker setter fast path -*- lexical-binding: t; -*-
(defun smd-row (name thunk)
  (princ (format "%s %S\n" name
                 (condition-case e (funcall thunk)
                   (error (list 'ERR (car e) (cdr e)))))))
(smd-row "same-buffer-short"
         (lambda () (with-temp-buffer (insert "abc")
           (let ((m (make-marker))) (set-marker m 2) (set-marker m 3)
             (list (marker-position m) (eq (marker-buffer m) (current-buffer)))))))
(smd-row "same-buffer-long"
         (lambda () (with-temp-buffer (insert (make-string 256 ?a))
           (let ((m (make-marker))) (set-marker m 0) (set-marker m 999)
             (marker-position m)))))
(smd-row "same-buffer-multibyte"
         (lambda () (with-temp-buffer (insert "é🙂x")
           (let ((m (make-marker))) (set-marker m 2) (set-marker m 3)
             (marker-position m)))))
(smd-row "explicit-buffer"
         (lambda () (with-temp-buffer (insert "abcd")
           (let ((m (make-marker))) (set-marker m 2 (current-buffer))
             (set-marker m 4 (current-buffer)) (marker-position m)))))
(smd-row "marker-position"
         (lambda () (with-temp-buffer (insert "abcd")
           (let ((a (make-marker)) (b (make-marker)))
             (set-marker a 2) (set-marker b a)
             (list (marker-position a) (marker-position b))))))
(smd-row "nil-detaches"
         (lambda () (with-temp-buffer (insert "abc")
           (let ((m (copy-marker 2))) (set-marker m nil)
             (list (marker-position m) (marker-buffer m))))))
(smd-row "wrong-buffer-marker"
         (lambda () (let ((a (generate-new-buffer " *smd-a*"))
                          (b (generate-new-buffer " *smd-b*")))
           (unwind-protect
               (with-current-buffer a (insert "abc")
                 (let ((m (copy-marker 2))) (set-marker m 1 b)))
             (kill-buffer a) (kill-buffer b)))))
(smd-row "wrong-position-type" (lambda () (set-marker (make-marker) "x")))
(smd-row "wrong-marker-type" (lambda () (set-marker 3 1)))
(smd-row "dead-buffer"
         (lambda () (let ((b (generate-new-buffer " *smd-dead*")))
           (with-current-buffer b (insert "abc")
             (let ((m (copy-marker 2))) (kill-buffer b)
               (list (set-marker m 1 b) (marker-buffer m)))))))
