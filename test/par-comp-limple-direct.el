;;; par-comp-limple-direct.el --- Same-unit native calls -*- lexical-binding: t; -*-

(let* ((directory (make-temp-file "par-comp-limple-direct-" t))
       (home (getenv "HOME"))
       (user-emacs-directory (expand-file-name "emacs/" directory))
       (native-comp-eln-load-path (list (expand-file-name "eln" directory)))
       (source (expand-file-name "direct.el" directory))
       (output (expand-file-name "direct.eln" directory))
       (nelisp (fboundp 'nelisp--native-subr-arity)))
  (unwind-protect
      (progn
        (setenv "HOME" (expand-file-name "home" directory))
        (mapc #'make-directory (list (getenv "HOME") user-emacs-directory
                                    (car native-comp-eln-load-path)))
        (when nelisp
          (require 'nelisp-comp)
          (unless (nelisp-comp--initialize-backend)
            (error "NeLisp native compiler probe failed")))
        (with-temp-file source
          (insert ";;; -*- lexical-binding: t; -*-\n"
                  "(defun par-direct-fib (n) (if (< n 2) n\n"
                  "  (+ (par-direct-fib (1- n)) (par-direct-fib (- n 2)))))\n"
                  "(defun par-direct-sibling (thing hold &optional extra)\n"
                  "  (garbage-collect) (list thing hold extra))\n"
                  "(defun par-direct-optional (x &optional y) (list x y))\n"
                  "(defun par-direct-rest (&rest xs) (garbage-collect) xs)\n"
                  "(defun par-direct-signal (x) (car x))\n"
                  "(defun par-direct-throw (x) (throw 'par-direct-tag x))\n"
                  "(defun par-direct-caller (x)\n"
                  "  (par-direct-sibling x (par-direct-optional x)))\n"
                  "(defun par-direct-many (x) (par-direct-rest x 'tail))\n"
                  "(defun par-direct-error (x) (par-direct-signal x))\n"
                  "(defun par-direct-catch (x) (par-direct-throw x))\n"
                  "(defun par-direct-rebind (x f)\n"
                  "  (let ((previous (par-direct-sibling x nil)))\n"
                  "    (funcall f) (list previous (par-direct-sibling x 'new))))\n"))
        (if (and (fboundp 'native-comp-available-p)
                 (or nelisp (native-comp-available-p)))
            (progn (native-compile source output) (native-elisp-load output))
          (byte-compile-file source)
          (load (concat source "c") nil t t))
        (let* ((token (list (make-symbol "owned")))
               (result (par-direct-caller token))
               (many (par-direct-many token)))
          (unless (and (= (par-direct-fib 12) 144)
                       (eq (car result) token)
                       (eq (caadr result) token)
                       (null (cadr (cadr result)))
                       (null (nth 2 result))
                       (eq (car many) token) (equal (cdr many) '(tail))
                       (equal (condition-case data (par-direct-error 5)
                                (error data))
                              '(wrong-type-argument listp 5))
                       (eq (catch 'par-direct-tag (par-direct-catch token)) token))
            (error "Same-unit call changed an argument, return, or exit"))
          (let ((original (symbol-function 'par-direct-sibling)))
            (unwind-protect
                (let ((observed
                       (par-direct-rebind
                        token (lambda ()
                                (fset 'par-direct-sibling
                                      (lambda (value tag) (cons tag value)))))))
                  (unless (and (eq (caar observed) token)
                               (eq (caadr observed) 'new)
                               (eq (cdadr observed) token))
                    (error "Same-unit site ignored a function cell change")))
              (fset 'par-direct-sibling original)))
          (unless (eq (car (par-direct-caller token)) token)
            (error "Restored same-unit call lost its argument")))
        (princ "LIMPLE same-unit call parity\n"))
    (setenv "HOME" home)
    (delete-directory directory t)))
