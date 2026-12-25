;;; par-call-edge-argv.el --- Alias and spread argument parity -*- lexical-binding: t; -*-

(require 'nadvice)
(require 'backtrace)

(defun par-call-edge-argv-target (x &optional y &rest tail)
  (list 'original x y tail))

(defun par-call-edge-argv-replacement (x &optional y &rest tail)
  (list 'replacement x y tail))

(defun par-call-edge-argv-advice (original &rest args)
  (cons 'advised (apply original args)))

(defalias 'par-call-edge-argv-middle 'par-call-edge-argv-target)
(defalias 'par-call-edge-argv-alias 'par-call-edge-argv-middle)

(let ((caller
       (byte-compile
        '(lambda ()
           (let (results)
             (dotimes (index 6)
               (pcase index
                 (1 (advice-add 'par-call-edge-argv-target :around
                                #'par-call-edge-argv-advice))
                 (2 (advice-remove 'par-call-edge-argv-target
                                   #'par-call-edge-argv-advice))
                 (3 (fset 'par-call-edge-argv-target #'par-call-edge-argv-replacement))
                 (4 (defalias 'par-call-edge-argv-alias 'par-call-edge-argv-target))
                 (5 (defalias 'par-call-edge-argv-alias #'par-call-edge-argv-advice)))
               (push (if (= index 5)
                         (par-call-edge-argv-alias #'list index)
                       (par-call-edge-argv-alias index 'optional 'rest))
                     results))
             (nreverse results))))))
  (prin1 (funcall caller)) (terpri))

(let* ((invoke (byte-compile '(lambda (fn head tail) (apply fn head tail))))
       (byte (byte-compile '(lambda (x &optional y &rest tail) (list x y tail))))
       (mutate (byte-compile '(lambda (_head &rest tail) (setcar tail 'changed) tail)))
       (spread (list 2 3))
       (eval-spread (list 4 5))
       (cycle (list 2)))
  (setcdr cycle cycle)
  (prin1 (list (funcall invoke byte 1 nil)
               (funcall invoke byte 1 '(2))
               (funcall invoke byte 1 '(2 3 4))
               (funcall invoke #'+ 1 '(2 3))
               (list (funcall invoke mutate 1 spread) spread)
               (list (eval (list 'apply (list 'quote mutate) 1
                                 (list 'quote eval-spread)) t)
                     eval-spread)
               (condition-case err (funcall invoke byte 1 '(2 . 3)) (error (car err)))
               (condition-case err (funcall invoke byte 1 cycle) (error (car err)))))
  (terpri))

(defun par-call-edge-argv-observer (mode)
  (let ((frames (backtrace-frames)))
    (prin1 (mapcar (lambda (frame) (nth 1 frame))
                   (delq nil (mapcar (lambda (frame)
                                      (and (eq (nth 1 frame) 'par-call-edge-argv-alias)
                                           frame))
                                    frames))))
    (terpri))
  (if (eq mode 'throw) (throw 'par-call-edge-argv-tag mode)
    (signal 'error (list mode))))

(defalias 'par-call-edge-argv-alias 'par-call-edge-argv-observer)
(let ((invoke (byte-compile '(lambda (mode) (par-call-edge-argv-alias mode)))))
  (dolist (mode '(throw signal))
    (let ((debug-on-error t) done)
      (prin1 (list (catch 'par-call-edge-argv-tag
                     (condition-case err
                         (unwind-protect (funcall invoke mode) (setq done t))
                       (error (car err))))
                   done))
      (terpri))))

(let* ((callee
        (byte-compile
         '(lambda (x mode)
            (prin1
             (mapcar (lambda (row) (if (eq (nth 1 row) 'apply) 'apply 'callee))
                     (delq nil (mapcar (lambda (row)
                                         (and (or (eq (nth 1 row) 'apply)
                                                  (byte-code-function-p (nth 1 row)))
                                              row))
                                       (backtrace-frames)))))
            (terpri)
            (if (eq mode 'throw) (throw 'done x) (signal 'arith-error (list x))))))
       (via (byte-compile '(lambda (fn head tail) (apply fn head tail)))))
  (dolist (mode '(throw signal))
    (let ((debug-on-error t) (trace nil))
      (prin1 (list (catch 'done
                     (condition-case err
                         (unwind-protect (funcall via callee 23 (list mode))
                           (setq trace t))
                       (arith-error (car err)))) trace))
      (terpri))))
(let* ((via (byte-compile '(lambda (fn args) (apply fn args))))
       (apply0 (symbol-function 'apply)))
  (prin1 (list (funcall via #'+ '(2 3))
               (unwind-protect
                   (progn (fset 'apply (lambda (_fn _list) 'replacement))
                          (funcall via #'+ '(2 3)))
                 (fset 'apply apply0))
               (funcall via #'+ '(2 3))))
  (terpri))
