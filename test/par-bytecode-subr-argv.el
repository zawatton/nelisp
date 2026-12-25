;;; par-bytecode-subr-argv.el --- Existing Subr entries from bytecode -*- lexical-binding: t; -*-

(require 'bytecomp)

(defvar par-bytecode-subr-argv--watched 0)
(defvar par-bytecode-subr-argv--events nil)
(defun par-bytecode-subr-argv--watch (_symbol value operation _where)
  (push (list value operation) par-bytecode-subr-argv--events))

(let* ((native-comp-enable-subr-trampolines nil)
       (step (byte-compile
              '(lambda (a b text)
                 (list (+ a b) (- a b) (* a b) (/ a b)
                       (substring text 1 3) (string-bytes text)))))
       (held-plus (symbol-function '+))
       (held-bytes (symbol-function 'string-bytes))
       (call (byte-compile '(lambda (f &rest args) (apply f args))))
       (old-plus (symbol-function '+))
       (old-bytes (symbol-function 'string-bytes)))
  (unless (and (byte-code-function-p step) (byte-code-function-p call))
    (error "Expected GNU bytecode"))
  (unwind-protect
      (progn
        (add-variable-watcher 'par-bytecode-subr-argv--watched
                              #'par-bytecode-subr-argv--watch)
        (dolist (args '((7 2 "abcd") (7.5 2.0 "aあbc")
                        (1152921504606846976 2 "abcd")))
          (prin1 (apply step args)) (terpri))
        (dolist (args '((a 2 "abcd") (1 0 "abcd") (1 1 2)))
          (prin1 (condition-case err (apply step args)
                   (error (list (car err)))))
          (terpri))
        ;; Fixed buffer opcodes retain their Lisp providers. Change hooks
        ;; must still see their own watched variable writes.
        (with-temp-buffer
          (let ((before-change-functions
                 (list (lambda (&rest _) (setq par-bytecode-subr-argv--watched 1))))
                (after-change-functions
                 (list (lambda (&rest _) (setq par-bytecode-subr-argv--watched 2))))
                (insert-step (byte-compile '(lambda () (insert "aあ")))))
            (setq par-bytecode-subr-argv--events nil)
            (funcall insert-step)
            (prin1 (list (buffer-string) par-bytecode-subr-argv--watched
                         (reverse par-bytecode-subr-argv--events)))
            (terpri)))
        ;; A held Subr stays callable while symbols resolve their new cells.
        ;; Arithmetic opcodes retain GNU's primitive semantics on numbers.
        (fset '+ (lambda (&rest _args) 'redefined-plus))
        (fset 'string-bytes (lambda (_text) 'redefined-bytes))
        (prin1 (list (funcall call '+ 1 2)
                     (funcall call held-plus 1.5 2)
                     (funcall call 'string-bytes "abc")
                     (funcall call held-bytes "aあ")))
        (terpri))
    (fset '+ old-plus)
    (fset 'string-bytes old-bytes)
    (remove-variable-watcher 'par-bytecode-subr-argv--watched
                             #'par-bytecode-subr-argv--watch)))
