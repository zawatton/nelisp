;;; -*- lexical-binding: t; -*-
(require 'track-changes)
(let ((normal (with-temp-buffer
                 (let ((id (track-changes-register (lambda (_id) nil) :immediate t)))
                   (insert "x")
                   (let ((change (track-changes-fetch id (lambda (beg end before)
                                                          (list beg end before)))))
                     (track-changes-unregister id)
                     change))))
      (empty (with-temp-buffer
               (let ((id (track-changes-register (lambda (_id) nil) :immediate t)))
                 (let ((result (track-changes-fetch id (lambda (&rest args) args))))
                   (track-changes-unregister id)
                   result)))))
  (prin1 (list normal empty
               (condition-case e (track-changes-register nil) (error (cons 'error e)))
               (condition-case e (track-changes-fetch "bad" (lambda (&rest args) args)) (error (cons 'error e)))
               (condition-case e (track-changes-unregister "bad") (error (cons 'error e)))))
  (terpri))
