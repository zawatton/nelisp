;;; -*- lexical-binding: t; -*-

(dolist (edit '(insert insert-before-markers delete-region))
  (dolist (start '(1 3 5 7 9))
    (with-temp-buffer
      (insert "abcdefghij")
      (let ((markers (list (copy-marker 3) (copy-marker 3 t)
                           (copy-marker 5) (copy-marker 5 t)
                           (copy-marker 7) (copy-marker 7 t))))
        (goto-char start)
        (if (eq edit 'delete-region)
            (delete-region start (+ start 2))
          (funcall edit "!"))
        (prin1 (list edit start (mapcar #'marker-position markers) (buffer-string)))
        (terpri)))))

(with-temp-buffer
  (insert "abcdefgh")
  (let ((markers (list (copy-marker 2) (copy-marker 3 t)
                       (copy-marker 4) (copy-marker 5 t) (copy-marker 7)))
        (buffer-undo-list nil))
    (delete-region 3 6)
    (prin1 (list 'deleted (mapcar #'marker-position markers) (buffer-string)))
    (terpri)
    (let ((undo buffer-undo-list)
          (buffer-undo-list t))
      (primitive-undo 1 undo))
    (prin1 (list 'undone (mapcar #'marker-position markers) (buffer-string)))
    (terpri)))

(with-temp-buffer
  (insert "abcdefgh")
  (let ((outside (copy-marker 8))
        (inside (copy-marker 4 t)))
    (save-restriction
      (narrow-to-region 3 6)
      (goto-char 4)
      (insert "!")
      (delete-region 3 5)
      (prin1 (list 'narrowed (point-min) (point-max)
                   (marker-position inside) (marker-position outside)))
      (terpri))
    (prin1 (list 'widened (point-min) (point-max) (buffer-string)))
    (terpri)))

(with-temp-buffer
  (insert "abcdefghij")
  (let ((marker (copy-marker 6 t)))
    (goto-char 9)
    (delete-char -5)
    (prin1 (list 'backward-delete (marker-position marker) (point) (buffer-string)))
    (terpri)))

(with-temp-buffer
  (insert "abcdef")
  (let ((step (byte-compile '(lambda () (insert "λ" "" "YZ"))))
        (markers (list (copy-marker 2) (copy-marker 3)
                       (copy-marker 3 t) (copy-marker 5))))
    (goto-char 3)
    (funcall step)
    (prin1 (list 'compiled-insert (mapcar #'marker-position markers)
                 (point) (buffer-string)))
    (terpri)))
