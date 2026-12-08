;;; par-native-comp-async-enqueue.el --- Public enqueue boundary -*- lexical-binding: t; -*-

(require 'comp-run)
(require 'cl-lib)

(let* ((directory (make-temp-file "par-native-enqueue-" t))
       (file (expand-file-name "leaf.el" directory))
       (native-comp-eln-load-path (list (expand-file-name "cache" directory))))
  (unwind-protect
      (progn
        (with-temp-file file (insert "(defun par-enqueue-leaf () 17)\n"))
        ;; Fill the worker slots so GNU also leaves the job in the queue.
        (cl-letf (((symbol-function 'comp--async-runnings) (lambda () 1)))
          (let* ((local (fboundp 'nelisp--native-subr-create))
                 (available-before (and local (native-comp-available-p)))
                 (value (native-compile-async file)))
            (when (and local
                       (or (featurep 'comp) (featurep 'nelisp-comp)
                           (not (eq available-before (native-comp-available-p)))))
              (error "The first enqueue initialized the compiler"))
            (prin1 (list value
                         (mapcar (lambda (job)
                                   (cons (file-name-nondirectory (car job)) (cdr job)))
                                 comp-files-queue)))
            (terpri))))
    (setq comp-files-queue nil)
    (delete-directory directory t)))
