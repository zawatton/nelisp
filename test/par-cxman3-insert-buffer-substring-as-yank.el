;;; -*- lexical-binding: t; -*-
(defun cxman3-inbufyank-capture (fn)
  (condition-case err (funcall fn)
    (error (list 'error (car err) (let ((d (cdr err))) (if (and (eq (car err) 'wrong-number-of-arguments) (consp d) (functionp (car d)) (or (not (symbolp (car d))) (let ((f (indirect-function (car d)))) (or (and (fboundp 'native-comp-function-p) (native-comp-function-p f)) (and (fboundp 'subr-native-elisp-p) (subr-native-elisp-p f)))))) (cons (func-arity (car d)) (cdr d)) d))))))
(let ((source (get-buffer-create "*cxman3-yank-source*")))
  (unwind-protect
      (progn
        (with-current-buffer source
          (erase-buffer)
          (insert (propertize "abc" 'face 'bold)))
        (prin1 (with-temp-buffer
                 (let ((yank-excluded-properties '(face)))
                   (list (insert-buffer-substring-as-yank source)
                         (buffer-string) (text-properties-at (point-min))))))
        (terpri)
        (prin1 (with-temp-buffer
                 (list (insert-buffer-substring-as-yank source 2 2)
                       (buffer-string))))
        (terpri))
    (when (buffer-live-p source) (kill-buffer source))))
(prin1 (cxman3-inbufyank-capture (lambda () (insert-buffer-substring-as-yank "abc" 1 2 t))))
(terpri)
