;;; micro.el --- Source-loaded tree evaluator workloads -*- lexical-binding: t; -*-

(defvar tree-bench-special 0)

(defun tree-bench-loop ()
  (let ((index 0) (result 0))
    (while (< index 100)
      (if (< index 50) (setq result (+ result 2)) (setq result (+ result 1)))
      (setq index (1+ index)))
    result))

(defvar tree-bench-closure
  (let ((captured 41))
    (lambda (increment) (+ captured increment))))

(defun tree-bench-call ()
  (funcall tree-bench-closure 1))

(defun tree-bench-setq ()
  (let ((local 0) (tree-bench-special 0))
    (setq local (1+ local) tree-bench-special (1+ tree-bench-special))
    (+ local tree-bench-special)))

(defun tree-bench-specbind ()
  (let ((tree-bench-special 42))
    (symbol-value 'tree-bench-special)))

(defun tree-bench-handler ()
  (condition-case failure
      (signal 'error '(41))
    (error (1+ (cadr failure)))))

(defmacro tree-bench-increment (value)
  (list '1+ value))

(defun tree-bench-macro-fresh ()
  ;; The call constructed at runtime is invisible to load-time macroexpansion.
  (eval (list 'tree-bench-increment 41) t))

(defun tree-bench-macro-eager ()
  (tree-bench-increment 41))

;; (lambda (x) (1+ x)) in the GNU bytecode format. Use the same bytes on both hosts.
(defalias 'tree-bench-bytecode-increment
  (make-byte-code 257 (unibyte-string 84 135) [] 2))

(defun tree-bench-bytecode ()
  (tree-bench-bytecode-increment 41))

(defun tree-bench-native ()
  ;; special-variable-p uses a pinned native row on NeLisp.
  (if (special-variable-p 'tree-bench-special) 42 0))
