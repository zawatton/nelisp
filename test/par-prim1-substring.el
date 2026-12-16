;;; -*- lexical-binding: t; -*-
(with-temp-buffer
  (insert (propertize "x日ab語yz" 'face 'bold))
  (narrow-to-region 2 7)
  (goto-char 4)
  (insert "本")
  (delete-region 4 5)
  (let ((slice (buffer-substring-no-properties 6 (point-min-marker))))
    (prin1 (list slice (length slice) (get-text-property 0 'face slice)
                 (buffer-substring-no-properties 3 3)
                 (condition-case err (buffer-substring-no-properties 1 3)
                   (error (car err))))))
  (terpri)
  (prin1 (list (condition-case err
                   (buffer-substring-no-properties (make-marker) (point-max))
                 (error (car err)))))
  (terpri))

(let ((source (propertize "abcdef" 'face 'bold)))
  (prin1
   (mapcar (lambda (bounds)
             (let ((piece (apply #'substring source bounds)))
               (list piece (get-text-property 0 'face piece))))
           '((1 3) (-4 -1) (nil nil) (0 -1) (-2 nil) (2 2))))
  (terpri))
