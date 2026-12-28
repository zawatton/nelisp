;;; -*- lexical-binding: t -*-
;; `eval-buffer' and `eval-region' expand macros before they evaluate, record
;; definitions under the buffer's file and leave `load-file-name' alone.
(require 'macroexp)
(let ((file (make-temp-file "eval-expand" nil ".el"
                            ";;; -*- lexical-binding: t -*-
(defmacro par-where () (macroexp-file-name))
(progn (defmacro par-twice (x) `(list ,x ,x)) (setq par-t (par-twice 1)))
(defun par-fn () (list (par-where) load-file-name))
(provide 'par-eval-expand)
")))
  (with-current-buffer (find-file-noselect file)
    (dolist (run (list (lambda () (eval-buffer))
                       (lambda () (eval-region (point-min) (point-max)))))
      (setq load-history (assoc-delete-all file load-history))
      (setq features (delq 'par-eval-expand features))
      (let ((value (let ((load-file-name nil))
                     (funcall run)
                     (par-fn))))
        (prin1 (list par-t
                     (equal (car value) file)
                     (cadr value)
                     (and (member '(defun . par-fn) (assoc file load-history)) t)
                     (and (member '(provide . par-eval-expand)
                                  (assoc file load-history))
                          t))))
      (terpri)))
  (delete-file file))
