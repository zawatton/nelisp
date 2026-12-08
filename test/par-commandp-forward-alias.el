;;; par-commandp-forward-alias.el --- A forward alias inherits command status -*- lexical-binding: t; -*-

(let ((file (make-temp-file "par-commandp-alias-" nil ".el")))
  (unwind-protect
      (progn
        (with-temp-file file
          (insert ";;; -*- lexical-binding: t; -*-\n"
                  "(defalias 'par-commandp-forward 'par-commandp-target)\n"
                  "(defun par-commandp-target () (interactive))\n"))
        (load file nil t t)
        (let ((symbols '(par-commandp-forward par-commandp-target car))
              (count 0))
          (dolist (symbol symbols)
            (when (commandp symbol) (setq count (1+ count))))
          (prin1 (list 'forward-alias count (symbol-function 'par-commandp-forward)
                       (commandp 'par-commandp-forward t)))
          (terpri))
        (fset 'par-commandp-target (lambda () nil))
        (prin1 (list 'redefined (commandp 'par-commandp-forward)))
        (terpri))
    (delete-file file)))

;; Compiled files call the defalias function cell instead of going through
;; the source-loader rewrite.
(funcall (symbol-function 'defalias)
         'par-commandp-compiled-forward 'par-commandp-compiled-target)
(fset 'par-commandp-compiled-target (lambda () (interactive)))
(prin1 (list 'compiled-forward (symbol-function 'par-commandp-compiled-forward)
             (commandp 'par-commandp-compiled-forward)))
(terpri)
