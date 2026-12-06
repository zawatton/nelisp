;;; par-modeline-string-transfer.el --- String interval parity -*- lexical-binding: t; -*-

(defun par-modeline-string-transfer--row (name value)
  (prin1 (list name value))
  (terpri))

(let ((s (copy-sequence "abcd")))
  (put-text-property 0 3 'face 'bold s)
  (par-modeline-string-transfer--row 'put s)
  (add-text-properties 1 3 '(help-echo "tip") s)
  (par-modeline-string-transfer--row 'add s)
  (set-text-properties 2 4 '(face italic) s)
  (par-modeline-string-transfer--row 'set s)
  (remove-text-properties 2 3 '(face nil) s)
  (par-modeline-string-transfer--row 'remove s)
  (par-modeline-string-transfer--row 'get (get-text-property 1 'help-echo s))
  (par-modeline-string-transfer--row 'at (text-properties-at 1 s))
  (par-modeline-string-transfer--row 'next
                                     (next-single-property-change 0 'help-echo s)))

(let* ((s (propertize "abc" 'face 'bold))
       (copy (copy-sequence s)))
  (par-modeline-string-transfer--row 'propertize s)
  (par-modeline-string-transfer--row 'copy copy)
  (put-text-property 1 2 'face 'italic copy)
  (par-modeline-string-transfer--row 'copy-independence (list s copy))
  (par-modeline-string-transfer--row 'concat (concat "_" s "_"))
  (par-modeline-string-transfer--row 'substring (substring s 1 3))
  (par-modeline-string-transfer--row 'format (format "<%s>" s))
  (with-temp-buffer
    (insert "_")
    (insert s)
    (insert "_")
    (par-modeline-string-transfer--row
     'insert (list (get-text-property 1 'face)
                   (get-text-property 2 'face)
                   (get-text-property 5 'face)))
    (par-modeline-string-transfer--row 'buffer-substring (buffer-substring 1 5))))
