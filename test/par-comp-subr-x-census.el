;;; par-comp-subr-x-census.el --- Finalize the GNU subr-x compilation unit -*- lexical-binding: t; -*-

(let* ((source (expand-file-name "../vendor/emacs-lisp/emacs-lisp/subr-x.el"
                                 (file-name-directory load-file-name)))
       (directory (make-temp-file "par-comp-subr-x-" t))
       (home (getenv "HOME"))
       (user-emacs-directory (file-name-as-directory
                              (expand-file-name "emacs" directory)))
       (native-comp-eln-load-path (list (expand-file-name "eln" directory)))
       (input (expand-file-name "subr-x.el" directory))
       (output (expand-file-name "subr-x.eln" directory)))
  (unwind-protect
      (progn
        (setenv "HOME" (expand-file-name "home" directory))
        (make-directory (getenv "HOME"))
        (make-directory user-emacs-directory)
        (make-directory (car native-comp-eln-load-path))
        (copy-file source input)
        (when (fboundp 'nelisp--native-subr-arity)
          (require 'nelisp-comp)
          (unless (nelisp-comp--initialize-backend)
            (error "NeLisp native compiler probe failed")))
        (require 'comp)
        (let ((comp-running-batch-compilation t))
          (prin1
           (condition-case data
               (list
                'subr-x-finalized
                (cl-letf (((symbol-function 'comp--compile-ctxt-to-file0)
                           (lambda (_filename)
                             (throw 'par-comp-subr-x
                                    (and (vectorp (comp-ctxt-function-docs comp-ctxt))
                                         (comp-func-p
                                          (gethash "top_level_run"
                                                   (comp-ctxt-funcs-h comp-ctxt)))
                                         t)))))
                  (catch 'par-comp-subr-x
                    (native-compile input output)
                    nil)))
             (error (list 'subr-x-finalized (car data) (cadr data))))))
        (terpri))
    (setenv "HOME" home)
    (delete-directory directory t)))
