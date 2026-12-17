;;; par-vc-loaddefs-guards.el --- Cheap GNU backend probes -*- lexical-binding: t; -*-

(require 'vc-hooks)
(let* ((guard-backends '(RCS CVS SVN SCCS SRC Bzr Hg))
       (guard-functions (mapcar (lambda (backend)
                            (intern (format "vc-%s-registered"
                                            (downcase (symbol-name backend)))))
                          guard-backends))
       (guard-features (mapcar (lambda (backend)
                           (intern (concat "vc-" (downcase (symbol-name backend)))))
                         guard-backends))
       (guard-file (make-temp-file "par-vc-guard-")))
  (unwind-protect
      (progn
        (prin1 (cons 'guard-functions (mapcar #'fboundp guard-functions)))
        (terpri)
        (dolist (function guard-functions)
          (unless (fboundp function) (error "Missing GNU backend guard: %S" function)))
        (prin1 (cons 'unregistered
                     (mapcar (lambda (function) (funcall function guard-file)) guard-functions)))
        (terpri)
        (prin1 (cons 'lazy-backends (mapcar #'featurep guard-features)))
        (terpri))
    (delete-file guard-file)))
