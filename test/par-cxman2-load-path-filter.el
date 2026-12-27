;;; par-cxman2-load-path-filter.el --- load path filter calls -*- lexical-binding: t; -*-
(load "startup")
(defun cxman2-capture (thunk)
  (condition-case err (funcall thunk)
    (error (list 'ERR (car err) (cdr err)))))
(let ((dir (file-name-directory load-file-name)))
  (prin1 (list 'load-filter-normal (and (load-path-filter-cache-directory-files (list dir) "cxman2-load-probe" '(".el")) t))) (terpri)
  (prin1 (list 'load-filter-edge (load-path-filter-cache-directory-files (list dir) "cxman2-no-such-file" '(".el")))) (terpri))
(prin1 (list 'load-filter-wrong (cxman2-capture (lambda () (load-path-filter-cache-directory-files nil 17 '(".el")))))) (terpri)
