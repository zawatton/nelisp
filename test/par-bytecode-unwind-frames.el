;;; par-bytecode-unwind-frames.el --- Nonlocal exits through the VM -*- lexical-binding: t; -*-

(defvar par-vm-unwind-log nil)
(defvar par-vm-unwind-binding :outside)

(defalias 'par-vm-unwind-inner
  (byte-compile
   (lambda (action &optional value &rest tail)
     (let ((par-vm-unwind-binding :inner))
       (unwind-protect
           (cond
            ((eq action :throw) (throw 'par-vm-unwind-tag (list value tail)))
            ((eq action :signal) (signal 'error (list value tail)))
            (t (mapcar (lambda (name) (backtrace-frame 0 name))
                       '(par-vm-unwind-inner par-vm-unwind-mid par-vm-unwind-outer))))
         (push par-vm-unwind-binding par-vm-unwind-log))))))

(defalias 'par-vm-unwind-mid
  (byte-compile
   (lambda (action)
     (let ((par-vm-unwind-binding :middle))
       (unwind-protect
           (par-vm-unwind-inner action :value :extra)
         (push par-vm-unwind-binding par-vm-unwind-log))))))

(defalias 'par-vm-unwind-outer
  (byte-compile
   (lambda (action)
     (let ((par-vm-unwind-binding :outer))
       (unwind-protect
           (par-vm-unwind-mid action)
         (push par-vm-unwind-binding par-vm-unwind-log))))))

(defalias 'par-vm-unwind-recursive
  (byte-compile
   (lambda (depth)
     (if (= depth 0) :returned
       (par-vm-unwind-recursive (1- depth))))))

(defalias 'par-vm-unwind-list
  (byte-compile (lambda (value) (list (cdr-safe value) (car value) :end))))

(dolist (name '(par-vm-unwind-inner par-vm-unwind-mid
                par-vm-unwind-outer par-vm-unwind-recursive par-vm-unwind-list))
  (unless (byte-code-function-p (symbol-function name))
    (error "Expected bytecode: %S" name)))

(dolist (action '(:throw :signal :backtrace))
  (let* ((par-vm-unwind-log nil)
         (result (condition-case data
                     (catch 'par-vm-unwind-tag (par-vm-unwind-outer action))
                   (error data))))
    (prin1 (list action result (reverse par-vm-unwind-log) par-vm-unwind-binding))
    (terpri)))

(prin1 (list :list (par-vm-unwind-list '(head tail)) (par-vm-unwind-list nil)
             (condition-case data (par-vm-unwind-list 7)
               (wrong-type-argument data))))
(terpri)

(let ((max-lisp-eval-depth 110)
      (text-quoting-style 'grave))
  (prin1 (list :depth
               (par-vm-unwind-recursive 2)
               (condition-case data
                   (par-vm-unwind-recursive 300)
                 (error data))
               (par-vm-unwind-recursive 2)))
  (terpri))
