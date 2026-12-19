;;; par-textprop-face-hook.el --- add-face-text-property combines per interval -*- lexical-binding: t; -*-
;; GNU combines the face once per interval and builds a fresh list each time, so
;; neighbours stop being eq; a change hook that puts a face itself must see a plain
;; put, and an empty insert must not split an interval.
(defun tpfh-bounds (b)
  (with-current-buffer b
    (put-text-property (point-min) (point-max) 'face '(pp))
    (add-face-text-property (point-min) (point-max) 'zz t)
    (let ((p (point-min)) l)
      (while (setq p (next-property-change p)) (push p l))
      (nreverse l))))
(with-temp-buffer
  (insert "abcdefghijklmnopqrstuvwxyz")
  (put-text-property 3 9 'face '(p q))
  (put-text-property 9 15 'face '(p q))
  (add-face-text-property 1 20 'italic t)
  (add-face-text-property 5 12 'bold)
  (let (l (p 1)) (while (and p (< p 27)) (push (cons p (get-text-property p 'face)) l) (setq p (next-property-change p nil 27)))
    (prin1 (nreverse l)) (terpri))
  (let ((v (get-text-property 6 'face)))
    (prin1 (list (eq (get-text-property 6 'face) (get-text-property 7 'face)) (eq (get-text-property 10 'face) (get-text-property 11 'face)) v))
    (terpri)))
(let ((log nil))
  (with-temp-buffer
    (insert "abcdefghijklmnopqrstuvwxyz")
    (put-text-property 3 9 'face 'bold)
    (let ((before (lambda (b e) (push (list 'before b e) log) (put-text-property b e 'face 'hooked)))
          (after (lambda (b e l) (push (list 'after b e l (get-text-property b 'face)) log)
                   (let ((inhibit-modification-hooks t)) (put-text-property b e 'mark 1)))))
      (add-hook 'before-change-functions before nil t)
      (add-hook 'after-change-functions after nil t)
      (add-face-text-property 1 12 'italic t)
      (remove-hook 'before-change-functions before t)
      (remove-hook 'after-change-functions after t))
    (prin1 (list (nreverse log) (get-text-property 1 'face) (get-text-property 4 'face) (get-text-property 10 'face)
                 (get-text-property 4 'mark) (buffer-modified-p)))
    (terpri)))
(with-temp-buffer
  (buffer-enable-undo)
  (insert "abcdefghijklmn") (goto-char 3) (insert (propertize "XY" 'b nil))
  (goto-char 15) (insert "")
  (prin1 (tpfh-bounds (current-buffer))) (terpri))
(with-temp-buffer
  (insert "abcdefghijklmn") (put-text-property 8 12 'a 1) (set-text-properties 1 4 nil)
  (let ((str (buffer-substring 3 7)))
    (put-text-property 0 4 'face '(pp) str) (add-face-text-property 0 4 'zz t str)
    (prin1 (list str (next-property-change 0 str))) (terpri)))
