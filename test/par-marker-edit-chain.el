;;; -*- lexical-binding: t; -*-

(defun par-marker-edit-chain--abandon (probe)
  (dotimes (i 256)
    (puthash (copy-marker (1+ (% i 6)) (= (% i 2) 0)) t probe)))

(with-temp-buffer
  (insert "abcdefgh")
  (let* ((first (current-buffer))
         (second (generate-new-buffer " *marker-edit-other*"))
         (local (copy-marker 2))
         (remote (with-current-buffer second
                   (insert "ABCDEFGH")
                   (copy-marker 7 t)))
         (probe (make-hash-table :test 'eq :weakness 'key)))
    (unwind-protect
        (progn
          (puthash local t probe)
          (par-marker-edit-chain--abandon probe)
          (let ((before (hash-table-count probe)))
            (garbage-collect)
            (garbage-collect)
            (goto-char 5)
            (insert "!")
            ;; The standalone conservative stack can retain one abandoned key.
            (let ((after (hash-table-count probe)))
              (prin1 (list 'weak (and (= before 257) (<= 1 after 2))
                           (gethash local probe)
                           (marker-position local) (marker-position remote))))
            (terpri))
          (set-marker local 8)
          (set-marker remote 8 first)
          (goto-char 7)
          (insert "!")
          (prin1 (list 'repositioned (marker-position local) (marker-position remote)))
          (terpri)
          (set-marker local nil)
          (set-marker remote 6 second)
          (with-current-buffer second
            (delete-region 2 5))
          (prin1 (list 'moved (marker-position local) (marker-position remote)))
          (terpri)
          (kill-buffer second)
          (prin1 (list 'killed (marker-position remote) (marker-buffer remote)))
          (terpri))
      (when (buffer-live-p second) (kill-buffer second)))))

(with-temp-buffer
  (insert "one two three")
  (let ((cursor (copy-marker 1)))
    (read cursor)
    (goto-char 3)
    (insert "!")
    (let ((after-read (marker-position cursor)))
      (princ "?" cursor)
      (goto-char after-read)
      (insert "!")
      (prin1 (list 'stream after-read (marker-position cursor) (buffer-string)))
      (terpri))))

(with-temp-buffer
  (insert "abcdefghi")
  (let ((other (generate-new-buffer " *marker-stream-other*"))
        (cursor (copy-marker 5)))
    (unwind-protect
        (progn
          (with-current-buffer other (insert "123456789"))
          (let ((after-change-functions
                 (list (lambda (&rest _) (set-marker cursor 1 other)))))
            (princ "ABC" cursor))
          (let ((after-print (marker-position cursor)))
            (with-current-buffer (marker-buffer cursor)
              (goto-char 7)
              (insert "!"))
            (prin1 (list 'stream-hook after-print (marker-position cursor)))
            (terpri)))
      (kill-buffer other))))
