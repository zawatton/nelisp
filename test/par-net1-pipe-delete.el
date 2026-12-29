;;; par-net1-pipe-delete.el --- deleting a pipe process runs its sentinel -*- lexical-binding: t; -*-

(let* ((got nil)
       (p (make-pipe-process
           :name "par-net1-pipe" :buffer (generate-new-buffer " *par-net1-pipe*")
           :noquery t
           :sentinel (lambda (p e)
                       (push (list e (process-status p) (process-live-p p)) got)))))
  (delete-process p)
  (prin1 (list 'deleted got (process-status p) (process-live-p p)))
  (terpri)
  (delete-process p)
  (accept-process-output nil 0.1)
  (prin1 (list 'again (length got)))
  (terpri))
