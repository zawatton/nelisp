;; -*- lexical-binding: t; -*-
(defun cxman3-prop-probe (thunk)
  (condition-case err (funcall thunk)
    (error (list 'error (car err) (cdr err)))))
(with-temp-buffer
  (insert "abλcd")
  (put-text-property 2 4 'face 'bold)
  (let ((any (list (text-property-any 1 6 'face 'bold)
                   (text-property-not-all 1 6 'face nil)))
        (miss (list (text-property-any 1 6 'face 'italic)
                    (text-property-not-all 1 2 'face nil))))
    (let ((markers (list (text-property-any (copy-marker 1) (copy-marker 6) 'face 'bold)
                         (text-property-not-all (copy-marker 1) (copy-marker 6) 'face nil))))
      (prin1 (list any miss markers
                   (cxman3-prop-probe (lambda () (text-property-any 1 6 4 'bold)))
                   (cxman3-prop-probe (lambda () (text-property-not-all 1 6 'face)))
                   (cxman3-prop-probe (lambda () (text-property-any 1 6 'face 'bold nil)))))
      (terpri))))
