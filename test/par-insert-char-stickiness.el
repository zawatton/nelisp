;;; -*- lexical-binding: t; -*-

(defun par-insert-char-stickiness (name left right defaults &optional narrow)
  (with-temp-buffer
    (insert "abcd")
    (set-text-properties 2 3 left)
    (set-text-properties 3 4 right)
    (goto-char 3)
    (when narrow (narrow-to-region 3 4))
    (let ((text-property-default-nonsticky defaults))
      (insert-char ?雪 2 t))
    (widen)
    (prin1 (list name (buffer-substring-no-properties 1 7)
                 (get-text-property 3 'tag)
                 (get-text-property 4 'tag)
                 (get-text-property 5 'tag)))
    (terpri)))

(par-insert-char-stickiness 'unpropertized nil nil nil)
(par-insert-char-stickiness 'rear-sticky '(tag left) '(tag right front-sticky t) nil)
(par-insert-char-stickiness 'front-sticky nil '(tag right front-sticky (tag)) nil)
(par-insert-char-stickiness 'rear-nonsticky '(tag left rear-nonsticky (tag)) nil nil)
(par-insert-char-stickiness 'default-nonsticky '(tag left) nil '((tag . t)))
(par-insert-char-stickiness 'narrowed '(tag left) nil nil t)

(with-temp-buffer
  (insert "abcd")
  (put-text-property 1 2 'tag 'distant)
  (goto-char 3)
  (insert-char ?x 1 t)
  (prin1 (list 'distant (get-text-property 1 'tag) (text-properties-at 3)))
  (terpri))

(with-temp-buffer
  (insert "abcd")
  (goto-char 3)
  (let ((before-change-functions
         (list (lambda (beg _end) (put-text-property (1- beg) beg 'tag 'hook)))))
    (insert-char ?x 1 t))
  (prin1 (list 'before-hook (get-text-property 3 'tag)))
  (terpri))

(with-temp-buffer
  (insert "abcdefghij")
  (goto-char 3)
  (let* ((peer (make-indirect-buffer (current-buffer) " *par-inherit-peer*" t))
         (marker (with-current-buffer peer (copy-marker 3 t))))
    (unwind-protect
        (progn
          (insert-char ?x 1 t)
          (prin1 (list 'indirect (marker-position marker)
                       (with-current-buffer peer (buffer-string))))
          (terpri))
      (kill-buffer peer))))
