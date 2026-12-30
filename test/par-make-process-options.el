;;; -*- lexical-binding: t -*-
(let ((p (make-pipe-process :name "par-pipe" :noquery t)))
  (prin1 (list (buffer-name (process-buffer p)) (process-name p))) (terpri)
  (delete-process p))
(prin1 (condition-case e (make-process :name "x" :command '("true") :stop t) (error e))) (terpri)
(let ((file-name-handler-alist (list (cons "\\`par-handler:" (lambda (&rest a) (list 'handled a)))))
      (default-directory "par-handler:/d/"))
  (prin1 (make-process :name "n" :command '("/some/binary") :file-handler t)) (terpri))
