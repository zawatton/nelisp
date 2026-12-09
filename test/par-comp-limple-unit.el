;;; par-comp-limple-unit.el --- Ordinary native compilation parity -*- lexical-binding: t; -*-

(let* ((directory (make-temp-file "par-comp-limple-unit-" t))
       (home (getenv "HOME"))
       (user-emacs-directory (file-name-as-directory
                              (expand-file-name "emacs" directory)))
       (native-comp-eln-load-path (list (expand-file-name "eln" directory)))
       (input (expand-file-name "ordinary.el" directory))
       (output (expand-file-name "ordinary.eln" directory))
       (nelisp (fboundp 'nelisp--native-subr-arity)))
  (unwind-protect
      (progn
        (setenv "HOME" (expand-file-name "home" directory))
        (make-directory (getenv "HOME"))
        (make-directory user-emacs-directory)
        (make-directory (car native-comp-eln-load-path))
        (when nelisp
          (require 'nelisp-comp)
          (unless (nelisp-comp--initialize-backend)
            (error "NeLisp native compiler probe failed")))
        (with-temp-file input
          (insert ";;; -*- lexical-binding: t; -*-\n"
                  "(defvar par-limple-value (+ 11 6))\n"
                  "(put 'par-limple-value 'par-limple-property '(red blue))\n"
                  "(defun par-limple-id (value) \"Return VALUE.\" (interactive \"p\") value)\n"
                  "(defun par-limple-opt (a &optional b) (if b (list a b) a))\n"
                  "(defun par-limple-rest (a &optional b &rest tail) (list a b tail))\n"
                  "(defun par-limple-wide (a b c d e f g h i &optional j)\n"
                  "  (list a b c d e f g h i j))\n"
                  "(defun par-limple-sum (xs) (let ((sum 0))\n"
                  "  (while xs (setq sum (+ sum (car xs)) xs (cdr xs))) sum))\n"
                  "(defun par-limple-shared () '(#1=(shared value) #1#))\n"
                  "(defun par-limple-call (fn arg) (funcall fn arg))\n"
                  "(defalias 'par-limple-anon (lambda (x) \"Return X and a tag.\"\n"
                  "  (interactive \"p\") (list x 'anon)))\n"
                  "(provide 'par-limple-ordinary)\n"))
        (native-compile input output)
        (native-elisp-load output)
        (garbage-collect)
        (prin1
         (list 'limple
               (mapcar (lambda (name) (subr-native-elisp-p (symbol-function name)))
                       '(par-limple-id par-limple-opt par-limple-rest
                         par-limple-wide par-limple-sum par-limple-shared))
               (featurep 'par-limple-ordinary)
               par-limple-value (get 'par-limple-value 'par-limple-property)
               (string-prefix-p "Return VALUE." (documentation 'par-limple-id))
               (interactive-form 'par-limple-id)
               (string-prefix-p "Return X and a tag." (documentation 'par-limple-anon))
               (interactive-form 'par-limple-anon)
               (par-limple-id 'identity)
               (par-limple-opt 1) (par-limple-opt 1 2)
               (par-limple-rest 'a) (par-limple-rest 'a 'b 'c 'd)
               (par-limple-wide 1 2 3 4 5 6 7 8 9)
               (par-limple-wide 1 2 3 4 5 6 7 8 9 10)
               (par-limple-sum '(1 4 15 42))
               (let ((items (par-limple-shared))) (eq (car items) (cadr items)))
               (condition-case data (par-limple-call 'car 1) (wrong-type-argument data))
               (catch 'par-limple-tag
                 (par-limple-call (lambda (x) (throw 'par-limple-tag x)) 'caught))
               (par-limple-anon 7)))
        (terpri)
        (when nelisp
          (let ((digest (with-temp-buffer
                          (insert-file-contents-literally output)
                          (secure-hash 'sha256 (current-buffer)))))
            (with-temp-file input
              (insert ";;; -*- lexical-binding: t; -*-\n"
                      "(defun par-limple-unsupported (f)\n"
                      "  (condition-case nil (funcall f) (error nil)))\n"))
            (unless (eq 'native-ice
                        (condition-case data
                            (progn (native-compile input output) nil)
                          (native-ice (car data))))
              (error "Handler-bearing unit was accepted"))
            (unless (equal digest (with-temp-buffer
                                    (insert-file-contents-literally output)
                                    (secure-hash 'sha256 (current-buffer))))
              (error "Rejected compilation replaced the previous ELN")))))
    (setenv "HOME" home)
    (delete-directory directory t)))
