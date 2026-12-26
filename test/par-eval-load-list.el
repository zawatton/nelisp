;;; -*- lexical-binding: t -*-
;; `eval-buffer' and `eval-region' name the buffer's file in
;; `current-load-list', not in `load-file-name'.
(let ((file (make-temp-file "load-list" nil ".el"
                            ";;; -*- lexical-binding: t -*-
(setq par-ll (list (macroexp-file-name) load-file-name))
")))
  (require 'macroexp)
  (with-current-buffer (find-file-noselect file)
    (dolist (run (list (lambda () (eval-buffer))
                       (lambda () (eval-region (point-min) (point-max)))))
      (setq par-ll nil)
      (funcall run)
      (prin1 (list (equal (car par-ll) file) (equal (nth 1 par-ll) file)))
      (terpri)))
  (delete-file file))
