;;; -*- lexical-binding: t; -*-
(require 'bytecomp)
(defvar par-tree-bindings-special 10)
(defalias 'par-tree-bindings-reader
  (byte-compile '(lambda () par-tree-bindings-special)))
(defun par-tree-bindings-row (label value)
  (princ (format "%s %S\n" label value)))
(par-tree-bindings-row
 "dynamic binding visible to bytecode"
 (list (let ((par-tree-bindings-special 20))
         (list (par-tree-bindings-reader)
               (progn (setq par-tree-bindings-special 21)
                      (par-tree-bindings-reader))))
       (par-tree-bindings-reader)))
(defvar par-tree-bindings-cleanup nil)
(par-tree-bindings-row
 "throw restores binding after cleanup"
 (list (catch 'par-tree-exit
         (let ((par-tree-bindings-special 30))
           (unwind-protect (throw 'par-tree-exit (par-tree-bindings-reader))
             (setq par-tree-bindings-cleanup (par-tree-bindings-reader)))))
       par-tree-bindings-cleanup
       (par-tree-bindings-reader)))
(par-tree-bindings-row
 "condition-case handler sees restored binding"
 (condition-case err
     (let ((par-tree-bindings-special 40))
       (unwind-protect (signal 'wrong-type-argument '(integerp invalid))
         (setq par-tree-bindings-cleanup (par-tree-bindings-reader))))
   (wrong-type-argument (list err par-tree-bindings-cleanup
                              (par-tree-bindings-reader)))))
(let ((env (list (cons 'par-tree-lexical 50))))
  (par-tree-bindings-row
   "explicit lexical alist and escaping closure"
   (list (eval '(let ((par-tree-lexical 51) (second par-tree-lexical))
                  (list par-tree-lexical second)) env)
         (funcall (eval '(let ((par-tree-second 52))
                          (lambda () (+ par-tree-lexical par-tree-second)))
                       env))
         (eval '(setq par-tree-lexical 53) env)
         (cdr (car env)))))
