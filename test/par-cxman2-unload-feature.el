;;; par-cxman2-unload-feature.el --- unload-feature calls -*- lexical-binding: t; -*-
(defun cxman2-capture (thunk)
  (condition-case err (funcall thunk)
    (error (list 'ERR (car err) (cdr err)))))
(provide 'cxman2-unload-normal)
(prin1 (list 'unload-normal (progn (unload-feature 'cxman2-unload-normal t) (featurep 'cxman2-unload-normal)))) (terpri)
(prin1 (list 'unload-edge (cxman2-capture (lambda () (unload-feature 'cxman2-no-such-feature t))))) (terpri)
(prin1 (list 'unload-wrong (cxman2-capture (lambda () (unload-feature 17 t))))) (terpri)
