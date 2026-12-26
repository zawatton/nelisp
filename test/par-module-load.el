;;; par-module-load.el --- dynamic modules without a C compiler -*- lexical-binding: t; -*-

;; tools/emacs-module-smoke.sh tests real modules; it needs a compiler.

(defmacro par-module-load--show (&rest forms)
  `(progn ,@(mapcar (lambda (form)
                      `(progn (prin1 ',form) (princ " => ")
                              (prin1 (condition-case err ,form (error (list 'error err))))
                              (terpri)))
                    forms)))

(let* ((dir (make-temp-file "par-module" t))
       (empty (expand-file-name "empty.so" dir))
       (text (expand-file-name "text.so" dir))
       (lisp (expand-file-name "both.el" dir))
       (default-directory "/"))
  (write-region "" nil empty nil 'silent)
  (write-region "not a shared object, but longer than an ELF header is, so that it is read\n"
                nil text nil 'silent)
  (write-region "(setq par-module-load--both 'lisp)" nil lisp nil 'silent)
  (unwind-protect
      (let ((hide (lambda (err)
                    (mapcar (lambda (x) (if (stringp x) (string-replace dir "DIR" x) x)) err))))
        (par-module-load--show
         (list module-file-suffix load-suffixes (get-load-suffixes))
         (funcall hide (condition-case err (module-load text) (error err)))
         (funcall hide (condition-case err (module-load empty) (error err)))
         (funcall hide (condition-case err (module-load dir) (error err)))
         (funcall hide (condition-case err (load text nil t) (error err)))
         (funcall hide (condition-case err (load (file-name-sans-extension text) nil t) (error err)))
         (funcall hide (condition-case err (require 'text (file-name-sans-extension text)) (error err)))
         (progn (load (file-name-sans-extension lisp) nil t) par-module-load--both)
         (string-replace dir "DIR" (locate-file "text" (list dir) (get-load-suffixes)))
         (let ((load-path (cons dir load-path)))
           (string-replace dir "DIR" (locate-library "text")))
         ;; A failed load leaves nothing behind.
         (assoc text load-history)
         load-in-progress))
    (delete-directory dir t))
  (par-module-load--show
   (module-load "/nonexistent.so")
   (module-load 'foo)
   (module-load)
   (condition-case err (module-load "/nonexistent.so") (module-load-failed (car err)))
   ;; Only modules make these objects.
   (list (module-function-p 'car) (module-function-p (symbol-function 'car)) (module-function-p nil))
   (list (user-ptrp 1) (user-ptrp nil))
   (module-function-p (record 'module-function 1 2 3 4 5 6 7 8 9))
   (functionp (record 'module-function 1 2 3 4 5 6 7 8 9))
   (commandp (record 'module-function 1 2 3 4 5 6 7 8 9))
   (user-ptrp (record 'user-ptr 1 2 3))
   (prin1-to-string (record 'user-ptr 1))
   (prin1-to-string (record 'module-function 1))
   (car (condition-case err (funcall (record 'module-function 1 2)) (error err)))
   (car (condition-case err (func-arity (record 'module-function 1 2)) (error err)))
   (mapcar (lambda (s) (list s (get s 'error-conditions) (get s 'error-message)))
           '(module-load-failed module-open-failed module-not-gpl-compatible
             missing-module-init-function module-init-failed invalid-arity
             memory-buffer-too-small module-out-of-memory))))
