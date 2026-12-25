;;; ir-definer-rows.el -*- lexical-binding: t; -*-

(defun selfgate-dvr (n)
  "Evaluate a defvar of the same symbol from byte-compiled code."
  (let ((step (byte-compile (lambda () (eval '(defvar selfgate-dvr-value 5))))))
    (dotimes (_ n)
      (setq selfgate-sink (funcall step)))
    (when (> n 0)
      (unless (and (eq selfgate-sink 'selfgate-dvr-value)
                   (eq (symbol-value 'selfgate-dvr-value) 5))
        (error "Wrong defvar result")))))

(defun selfgate-dcn (n)
  "Evaluate a defconst with a computed initializer from byte-compiled code."
  (let ((step (byte-compile
               (lambda () (eval '(defconst selfgate-dcn-value (list 1 2)))))))
    (dotimes (_ n)
      (setq selfgate-sink (funcall step)))
    (when (> n 0)
      (unless (and (eq selfgate-sink 'selfgate-dcn-value)
                   (equal (symbol-value 'selfgate-dcn-value) '(1 2)))
        (error "Wrong defconst result")))))
