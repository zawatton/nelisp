;;; par-buffer-swap-text-state.el --- what buffer-swap-text exchanges  -*- lexical-binding: t; coding: utf-8 -*-

(defun par-bst-p (x) (princ (format "%S\n" x)))
(defun par-bst-state (names)
  (list (buffer-string) (point) (point-min) (point-max) (mark t) mark-active
        enable-multibyte-characters (and (buffer-modified-p) t) buffer-undo-list
        (sort (mapcar (lambda (o) (list (overlay-get o 'n) (overlay-start o) (overlay-end o)
                                        (eq (overlay-buffer o) (current-buffer))))
                      (overlays-in (point-min) (point-max)))
              (lambda (a b) (< (car a) (car b))))
        (mapcar (lambda (c) (list (car c) (marker-position (cdr c))
                                  (eq (marker-buffer (cdr c)) (current-buffer))))
                names)))

(with-temp-buffer
  (let ((a (current-buffer)) (names nil))
    (buffer-enable-undo)
    (insert "first ä" (propertize "text" 'face 'bold) "\n")
    (push-mark 3 t t)
    (goto-char 5)
    (overlay-put (make-overlay 2 6) 'n 1)
    (overlay-put (make-overlay 4 4) 'n 2)
    (push (cons 'a1 (copy-marker 2)) names)
    (push (cons 'a2 (copy-marker 4 t)) names)
    (with-temp-buffer
      (let ((b (current-buffer)))
        (set-buffer-multibyte nil)
        (insert "other \377 longer text")
        (set-buffer-modified-p nil)
        (narrow-to-region 3 12)
        (goto-char 7)
        (overlay-put (make-overlay 5 9) 'n 3)
        (push (cons 'b1 (copy-marker 8)) names)
        (dolist (from (list a b a))
          (with-current-buffer from
            (par-bst-p (buffer-swap-text (if (eq from a) b a))))
          (with-current-buffer a (par-bst-p (par-bst-state names)))
          (with-current-buffer b (par-bst-p (par-bst-state names))))
        ;; Editing afterwards works on the swapped text.
        (with-current-buffer a
          (goto-char (point-min)) (insert "NEW")
          (delete-region 5 6)
          (par-bst-p (par-bst-state names)))
        (with-current-buffer b
          (goto-char (point-max)) (insert "END")
          (par-bst-p (par-bst-state names))
          (condition-case e (progn (undo-boundary) (primitive-undo 1 buffer-undo-list))
            (error (par-bst-p e)))
          (par-bst-p (par-bst-state names)))))))

(par-bst-p (condition-case e (buffer-swap-text nil) (error e)))
(par-bst-p (condition-case e
               (buffer-swap-text (let ((b (generate-new-buffer " x"))) (kill-buffer b) b))
             (error e)))
(with-temp-buffer
  (let* ((base (current-buffer)) (ind (make-indirect-buffer base " *ind*")))
    (with-temp-buffer
      (par-bst-p (condition-case e (buffer-swap-text base) (error e)))
      (par-bst-p (condition-case e (buffer-swap-text ind) (error e))))
    (kill-buffer ind)))

;;; par-buffer-swap-text-state.el ends here
