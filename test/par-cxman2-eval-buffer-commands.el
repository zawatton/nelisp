;;; par-cxman2-eval-buffer-commands.el --- Region and buffer evaluation -*- lexical-binding: t; -*-
(defun cxman2-capture-region-form (thunk)
  (condition-case err (funcall thunk)
    (error (list 'ERR (car err) (cdr err)))))
(with-temp-buffer
  (insert "(setq cxman2-region-result 23)")
  (prin1 (list 'eval-region-normal (progn (eval-region (point-min) (point-max)) cxman2-region-result))) (terpri))
(with-temp-buffer
  (insert "(setq cxman2-region-empty t)")
  (let ((m (copy-marker (point-min))))
    (prin1 (list 'eval-region-edge (progn (eval-region m m) (boundp 'cxman2-region-empty)))) (terpri)))
(prin1 (list 'eval-region-wrong (cxman2-capture-region-form (lambda () (eval-region 'bad 'bad))))) (terpri)
(with-temp-buffer
  (insert "(setq cxman2-buffer-result 29)")
  (prin1 (list 'eval-buffer-normal (progn (eval-buffer) cxman2-buffer-result))) (terpri))
(with-temp-buffer
  (prin1 (list 'eval-buffer-edge (eval-buffer))) (terpri))
(prin1 (list 'eval-buffer-wrong (cxman2-capture-region-form (lambda () (eval-buffer 17))))) (terpri)
