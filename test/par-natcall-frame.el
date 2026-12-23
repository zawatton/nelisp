;;; par-natcall-frame.el --- Native caller frame and call dispatch -*- lexical-binding: t; -*-

(setq native-comp-jit-compilation nil)
(if (fboundp 'nelisp--native-subr-create)
    (progn
      (require 'nelisp-comp)
      (unless (nelisp-comp--initialize-backend)
        (error "Cannot initialize the NeLisp native compiler")))
  (require 'comp))

(defun par-natcall-named (a b c)
  (garbage-collect)
  (list 'byte a b c))

(defun par-natcall-native (a b c)
  (garbage-collect)
  (list 'native a b c))

(defun par-natcall-frames (a b c)
  (garbage-collect)
  (let ((frames (mapcar #'cadr (backtrace-frames))))
    (list (and (memq 'par-natcall-named frames) t)
          (and (memq 'par-natcall-caller frames) t)
          a b c)))

(defun par-natcall-caller (a b c)
  (let ((held (cons a (vector b c))))
    (list (par-natcall-named (vector a) (cons b c) (vector c b))
          held)))

(defun par-natcall-dynamic (target a b c)
  (funcall target a b c))

(defun par-natcall-around (original a b c)
  (cons 'advised (funcall original a b c)))

(defun par-natcall-result (label thunk)
  (prin1 (list label (condition-case data (funcall thunk) (error data))))
  (terpri))

(let* ((cache (make-temp-file "par-natcall-" t))
       (byte (byte-compile 'par-natcall-named)))
  (unwind-protect
      (progn
        (fset 'par-natcall-named byte)
        (dolist (name '(par-natcall-caller par-natcall-dynamic par-natcall-native))
          (unless (native-comp-function-p
                   (native-compile name (expand-file-name (format "%s.eln" name) cache)))
            (error "Expected native code for %S" name)))
        (dotimes (_ 4)
          (unless (equal (par-natcall-caller 'a 'b 'c)
                         '((byte [a] (b . c) [c b]) (a . [b c])))
            (error "Live argument or caller value lost across collection")))
        (par-natcall-result 'byte (lambda () (par-natcall-caller 'a 'b 'c)))
        (par-natcall-result 'byte-object
                            (lambda () (par-natcall-dynamic byte 'a 'b 'c)))
        (fset 'par-natcall-named (symbol-function 'par-natcall-native))
        (par-natcall-result 'native (lambda () (par-natcall-caller 'a 'b 'c)))
        (par-natcall-result 'native-object
                            (lambda ()
                              (par-natcall-dynamic (symbol-function 'par-natcall-native)
                                                   'a 'b 'c)))
        (fset 'par-natcall-named byte)
        (advice-add 'par-natcall-named :around #'par-natcall-around)
        (par-natcall-result 'advised (lambda () (par-natcall-caller 'a 'b 'c)))
        (advice-remove 'par-natcall-named #'par-natcall-around)
        (par-natcall-result 'restored (lambda () (par-natcall-caller 'a 'b 'c)))
        (defalias 'par-natcall-named 'par-natcall-native)
        (par-natcall-result 'alias (lambda () (par-natcall-caller 'a 'b 'c)))
        (fset 'par-natcall-named (byte-compile '(lambda (a b) (cons a b))))
        (par-natcall-result 'arity
                            (lambda ()
                              (condition-case data (par-natcall-caller 'a 'b 'c)
                                (wrong-number-of-arguments
                                 (list (car data) (nth 2 data))))))
        (fset 'par-natcall-named (byte-compile 'par-natcall-frames))
        (par-natcall-result 'frames (lambda () (par-natcall-caller 'a 'b 'c)))
        (fmakunbound 'par-natcall-named)
        (par-natcall-result 'unbound (lambda () (par-natcall-caller 'a 'b 'c))))
    (delete-directory cache t)))
