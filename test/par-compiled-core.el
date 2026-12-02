;;; par-compiled-core.el --- GNU bytecode owners in the runtime dump -*- lexical-binding: t; -*-
;; The second field of the function rows is "compiled": byte-code on a bytecode-only GNU
;; build, a native-compiled function on GNU 31.1 built with native compilation.

(require 'cl-lib)
(require 'cconv)
(require 'pcase)
(require 'gv)

(dolist (name '(when unless push pop dotimes when-let* if-let*))
  (let* ((cell (symbol-function name))
         (fn (cdr cell))
         (owner (symbol-file name 'defun)))
    (prin1 (list name (macrop name) (byte-code-function-p fn)
                 (func-arity name)
                 (and owner (file-name-nondirectory owner))
                 (and (member (cons 'defun name) (assoc owner load-history)) t)
                 (stringp (documentation name))))
    (terpri)))

(dolist (name '(macroexpand-1 macroexp--expand-all cconv-fv pcase--expand
                gv-get backquote-listify byte-run--parse-body))
  (let ((fn (symbol-function name))
        (owner (symbol-file name 'defun)))
    (prin1 (list name (or (byte-code-function-p fn)
                       (and (fboundp 'native-comp-function-p)
                            (native-comp-function-p fn)))
                 (interpreted-function-p fn)
                 (func-arity name)
                 (and owner (file-name-nondirectory owner))
                 (and (member (cons 'defun name) (assoc owner load-history)) t)))
    (terpri)))

(prin1 (list 'dotimes-advice
             (and (advice-member-p 'cl--wrap-in-nil-block 'dotimes) t)))
(terpri)

(let ((fn (eval '(lambda (value) value) t)))
  (prin1 (list 'eval-created (interpreted-function-p fn)
               (byte-code-function-p fn) (funcall fn 42))))
(terpri)
