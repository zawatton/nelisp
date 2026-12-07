;;; par-buffer-edit-native.el --- Buffer edit parity -*- lexical-binding: t; -*-

(defun pben-marker-row (editor)
  (with-temp-buffer
    (insert "a表b")
    (goto-char 2)
    (let ((plain (copy-marker 2)) (advancing (copy-marker 2 t))
          (later (copy-marker 3)))
      (funcall editor "雪")
      (list (buffer-string) (point) (mapcar #'marker-position
                                           (list plain advancing later))))))

(defun pben-delete-undo-row (insertion-type)
  (with-temp-buffer
    (insert "abcdef")
    (buffer-enable-undo)
    (let ((marker (copy-marker 3 insertion-type)))
      (goto-char 5)
      (delete-region 2 5)
      (list (buffer-string) (point) (marker-position marker)
            (mapcar (lambda (entry)
                      (if (and (consp entry) (markerp (car entry)))
                          (list 'marker (cdr entry))
                        entry))
                    buffer-undo-list)))))

(defun pben-hook-row (inhibit)
  (with-temp-buffer
    (insert "ab")
    (let* ((events nil)
           (before-change-functions (list (lambda (a b) (push (list 'before a b) events))))
           (after-change-functions (list (lambda (a b n) (push (list 'after a b n) events))))
           (inhibit-modification-hooks inhibit))
      (delete-region 1 2)
      (insert "雪")
      (list (buffer-string) (nreverse events)))))

(dolist (result (list (pben-marker-row #'insert)
                      (pben-marker-row #'insert-before-markers)
                      (pben-delete-undo-row nil)
                      (pben-delete-undo-row t)
                      (pben-hook-row nil)
                      (pben-hook-row t)))
  (prin1 result)
  (terpri))

(with-temp-buffer
  (insert "a")
  (buffer-enable-undo)
  (insert "b")
  (insert "c")
  (undo-boundary)
  (insert "d")
  (prin1 (list 'amalgamation (buffer-string) buffer-undo-list))
  (terpri))

(with-temp-buffer
  (set-buffer-multibyte nil)
  (insert (unibyte-string 128 255 0 65))
  (delete-region 2 3)
  (prin1 (list 'raw (string-to-list (buffer-string)) (buffer-size)))
  (terpri))

(with-temp-buffer
  (insert "a表雪z")
  (narrow-to-region 2 4)
  (let ((condition (condition-case err
                       (delete-region 1 2)
                     (error (car err)))))
    (goto-char 3)
    (insert "界")
    (prin1 (list 'narrow condition (point-min) (point-max) (buffer-string)))
    (terpri)))

(with-temp-buffer
  (insert "abcd")
  (put-text-property 2 4 'face 'bold)
  (put-text-property 2 4 'rear-nonsticky '(face))
  (goto-char 3)
  (insert-and-inherit "雪")
  (prin1 (list 'sticky (buffer-substring-no-properties 1 (point-max))
               (mapcar (lambda (position) (get-text-property position 'face)) '(2 3 4))))
  (terpri))

(with-temp-buffer
  (insert "abcd")
  (put-text-property 2 4 'read-only t)
  (let ((condition (condition-case err (delete-region 2 3) (error (car err)))))
    (let ((inhibit-read-only t)) (delete-region 2 3))
    (prin1 (list 'read-only condition (buffer-substring-no-properties 1 (point-max)))))
  (terpri))

(dolist (undo '(t nil))
  (with-temp-buffer
    (insert "a表z")
    (goto-char 2)
    (let ((buffer-undo-list undo)
          (inhibit-modification-hooks t))
      (insert-char ?雪 2)
      (delete-char -1)
      (prin1 (list 'char-edit (buffer-string) (point) buffer-undo-list))
      (terpri))))
