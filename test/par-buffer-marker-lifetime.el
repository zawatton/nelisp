;;; -*- lexical-binding: t; -*-

(defun par-buffer-marker-lifetime--drop (table)
  (dotimes (_ 128)
    (puthash (copy-marker 2 t) t table)))

(with-temp-buffer
  (insert "abcd")
  (let ((table (make-hash-table :test #'eq :weakness 'key))
        (live (copy-marker 2 t)))
    (puthash live t table)
    (par-buffer-marker-lifetime--drop table)
    (garbage-collect)
    (garbage-collect)
    (goto-char 2)
    (insert "!")
    (prin1 (list 'weak (hash-table-count table)
                 (eq (marker-buffer live) (current-buffer))
                 (marker-position live)))
    (terpri)))

(with-temp-buffer
  (insert "abcd")
  (let ((from (current-buffer))
        (to (generate-new-buffer " *par-marker-target*"))
        (marker (copy-marker 3 t)))
    (unwind-protect
        (progn
          (with-current-buffer to (insert "wxyz"))
          (set-marker marker 3 to)
          (goto-char 2)
          (insert "!")
          (prin1 (list 'move (eq (marker-buffer marker) to)
                       (marker-position marker)))
          (terpri)
          (with-current-buffer to
            (delete-region 2 4)
            (prin1 (list 'collapse (marker-position marker) (buffer-string)))
            (terpri))
          (set-marker marker nil from)
          (prin1 (list 'detach (marker-buffer marker) (marker-position marker)))
          (terpri))
      (kill-buffer to))))

(with-temp-buffer
  (insert "abcd")
  (let* ((base (current-buffer))
         (indirect (make-indirect-buffer base " *par-marker-indirect*" t))
         (plain (copy-marker 3))
         (moving (with-current-buffer indirect (copy-marker 3 t))))
    (unwind-protect
        (progn
          (goto-char 3)
          (insert "!")
          (prin1 (list 'indirect-insert (marker-position plain)
                       (marker-position moving)))
          (terpri)
          (with-current-buffer indirect (delete-region 2 5))
          (prin1 (list 'indirect-delete (marker-position plain)
                       (marker-position moving) (buffer-string)))
          (terpri))
      (kill-buffer indirect))))

(with-temp-buffer
  (insert "abcd")
  (goto-char 2)
  (let* ((peer (make-indirect-buffer (current-buffer) " *par-marker-error*" t))
         (marker (with-current-buffer peer (copy-marker 2 t))))
    (unwind-protect
        (progn
          (condition-case nil
              (insert "!" nil)
            (wrong-type-argument nil))
          (prin1 (list 'partial (marker-position marker)
                       (with-current-buffer peer (buffer-string))))
          (terpri))
      (kill-buffer peer))))

(with-temp-buffer
  (insert "abcdefghi")
  (goto-char 2)
  (let* ((front (copy-marker 3))
         (rear (copy-marker 4 t))
         (outside (copy-marker 8))
         (names (list (cons front 'front) (cons rear 'rear) (cons outside 'outside)))
         (buffer-undo-list nil)
         (inhibit-modification-hooks t)
         (records nil))
    (delete-region 2 6)
    (dolist (entry buffer-undo-list)
      (when (and (consp entry) (markerp (car entry)))
        (push (cons (cdr (assq (car entry) names)) (cdr entry)) records)))
    (prin1 (list 'undo-records (nreverse records)
                 (mapcar #'marker-position (list front rear outside))))
    (terpri)
    (let ((undo buffer-undo-list)
          (buffer-undo-list t))
      (primitive-undo 1 undo))
    (prin1 (list 'restored (buffer-string)
                 (mapcar #'marker-position (list front rear outside))))
    (terpri)))
