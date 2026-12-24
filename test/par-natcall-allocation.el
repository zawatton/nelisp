;;; par-natcall-allocation.el --- Native allocations and precise roots -*- lexical-binding: t; -*-

(setq native-comp-jit-compilation nil)
(if (fboundp 'nelisp--native-subr-create)
    (progn
      (require 'nelisp-comp)
      (unless (nelisp-comp--initialize-backend)
        (error "Cannot initialize the NeLisp native compiler")))
  (require 'comp))

(defvar par-natcall-allocation-watched 'initial)

(defun par-natcall-allocation-run (value)
  (garbage-collect)
  (let ((pair (cons (vector value) value)))
    (garbage-collect)
    (let ((items (list pair value (vector pair))))
      (garbage-collect)
      (let ((closure (lambda (tail) (list tail pair items))))
        (garbage-collect)
        (funcall closure value)))))

(defun par-natcall-allocation-list (target pair value)
  (garbage-collect)
  (let ((result (funcall target pair value (vector pair))))
    (garbage-collect)
    result))

(defun par-natcall-allocation-closure (prototype value)
  (garbage-collect)
  (make-closure prototype value))

(let ((cache (make-temp-file "par-natcall-allocation-" t)))
  (unwind-protect
      (progn
        (dolist (name '(par-natcall-allocation-run par-natcall-allocation-list
                        par-natcall-allocation-closure))
          (unless (native-comp-function-p
                   (native-compile name (expand-file-name (format "%s.eln" name) cache)))
            (error "Expected native code for %s" name)))
        (dolist (value '(alpha 23 (nested list)))
          (prin1 (par-natcall-allocation-run value))
          (terpri))
        (dolist (prototype (list 'not-bytecode (byte-compile '(lambda (x) x))))
          (prin1 (condition-case data
                     (par-natcall-allocation-closure prototype (vector 'retained))
                   (error (car data))))
          (terpri))
        (let* ((events nil)
               (watcher (lambda (_symbol value operation _where)
                          (push (list operation value) events))))
          (unwind-protect
              (progn
                (add-variable-watcher 'par-natcall-allocation-watched watcher)
                (let* ((result (par-natcall-allocation-run 'watched))
                       (list-result (par-natcall-allocation-list
                                     'list (cadr result) 'watch-list)))
                  (prin1 (list result list-result events))
                  (terpri)
                  (set 'par-natcall-allocation-watched 'changed)
                  (prin1 events)
                  (terpri)))
            (remove-variable-watcher 'par-natcall-allocation-watched watcher))))
    (delete-directory cache t)))
