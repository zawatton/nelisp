;;; par-indirect-edit.el --- edits through an indirect buffer  -*- lexical-binding: t; -*-
;; GNU keeps each sibling's point and restriction in markers, so edits made
;; through one buffer move the other's point, markers, overlays and
;; narrowing; inherited properties are visible from both.
(setq print-escape-newlines t)
(defun par-ie-state (base m m2 ov)
  (list (with-current-buffer base (list (point) (point-min) (point-max)))
        (marker-position m) (marker-position m2)
        (overlay-start ov) (overlay-end ov)))
(with-temp-buffer
  (insert "abcdefgh") (goto-char 5)
  (let* ((base (current-buffer)) (m (copy-marker 4)) (m2 (copy-marker 6 t))
         (ov (make-overlay 3 6)) (child (make-indirect-buffer base "par-ie-1" t)))
    (with-current-buffer base (narrow-to-region 2 8))
    (with-current-buffer child
      (goto-char 2) (delete-region 1 3)
      (print (list 'delete (par-ie-state base m m2 ov)))
      (goto-char 3) (insert "QQ")
      (print (list 'insert (par-ie-state base m m2 ov)))
      (goto-char 4) (insert-before-markers "M")
      (print (list 'before-markers (par-ie-state base m m2 ov)))
      (erase-buffer)
      (print (list 'erase (par-ie-state base m m2 ov))))
    (kill-buffer child)))
(with-temp-buffer
  (insert "abcdef") (goto-char 4)
  (let* ((base (current-buffer)) (child (make-indirect-buffer base "par-ie-2" t)) r)
    (with-current-buffer child
      (goto-char 2) (delete-region 1 3) (push (with-current-buffer base (point)) r)
      (goto-char 1) (insert "QQ") (push (with-current-buffer base (point)) r)
      (goto-char (with-current-buffer base (point))) (insert-before-markers "M")
      (push (with-current-buffer base (point)) r)
      (goto-char (with-current-buffer base (point))) (insert "P")
      (push (with-current-buffer base (point)) r))
    (print (list 'base-point (nreverse r)))
    (kill-buffer child)))
(dolist (fn '(insert-and-inherit insert-before-markers-and-inherit))
  (with-temp-buffer
    (insert "abcdef") (put-text-property 2 5 'tag 'yes)
    (let* ((base (current-buffer)) (child (make-indirect-buffer base "par-ie-3" t)))
      (with-current-buffer child
        (goto-char 3) (funcall fn "XY")
        (print (list fn (get-text-property 3 'tag) (text-properties-at 3)
                     (next-single-property-change 2 'tag nil (point-max))
                     (get-text-property 2 'tag (buffer-string))
                     (with-current-buffer base (get-text-property 3 'tag)))))
      (kill-buffer child))))
(with-temp-buffer
  (insert "abc")
  (let* ((base (current-buffer)) (child (make-indirect-buffer base "par-ie-4" t)))
    (with-current-buffer child
      (goto-char (point-max)) (insert-before-markers-and-inherit "XY")
      (print (list 'eob (point) (with-current-buffer base (point)))))
    (kill-buffer child)))
