;;; par-cxelisp1-closure-condition-case.el --- lexical handler probes -*- lexical-binding: t; -*-
(prin1 (list 'closure
             (let ((answer nil))
               (funcall (lambda ()
                          (setq answer
                                (condition-case err
                                    (signal 'error '(payload))
                                  (error err)))))
               answer)))
(terpri)
(prin1 (list 'unwind
             (let ((cleaned nil))
               (let ((answer
                      (funcall (lambda ()
                                 (unwind-protect
                                     (condition-case err
                                         (signal 'error '(payload))
                                       (error err))
                                   (setq cleaned t))))))
                 (list answer cleaned)))))
(terpri)
