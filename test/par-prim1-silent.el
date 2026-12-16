;;; -*- lexical-binding: t; -*-
(with-temp-buffer
  (insert "x日abc語yz")
  (narrow-to-region 2 7)
  (set-buffer-modified-p nil)
  (prin1 (list (with-silent-modifications (buffer-modified-p))
               (buffer-modified-p)
               (with-silent-modifications
                 (put-text-property 2 4 'face 'bold)
                 (get-text-property 2 'face))
               (buffer-modified-p)))
  (terpri)
  (set-buffer-modified-p t)
  (prin1 (list (with-silent-modifications (buffer-modified-p))
               (buffer-modified-p)))
  (terpri)
  (set-buffer-modified-p nil)
  (condition-case nil
      (with-silent-modifications
        (put-text-property 3 5 'face 'italic)
        (error "unwind"))
    (error nil))
  (prin1 (list (buffer-modified-p) (get-text-property 3 'face)))
  (terpri))
