;;; -*- lexical-binding: t; -*-
(defvar view-mode nil)
(let ((view-read-only nil) (view-mode nil))
  (with-temp-buffer
    (let ((on (progn (read-only-mode 1) buffer-read-only))
          (off (progn (read-only-mode -1) buffer-read-only)))
      (prin1 (list on off
                   (condition-case e (read-only-mode "bad")
                     (error (cons 'error (if (and (eq (car e) 'wrong-number-of-arguments) (functionp (nth 1 e)) (or (not (symbolp (nth 1 e))) (let ((f (indirect-function (nth 1 e)))) (or (and (fboundp 'native-comp-function-p) (native-comp-function-p f)) (and (fboundp 'subr-native-elisp-p) (subr-native-elisp-p f)))))) (list (car e) (func-arity (nth 1 e)) (nth 2 e)) e))))
                   (condition-case e (read-only-mode 1 2)
                     (error (cons 'error (if (and (eq (car e) 'wrong-number-of-arguments) (functionp (nth 1 e)) (or (not (symbolp (nth 1 e))) (let ((f (indirect-function (nth 1 e)))) (or (and (fboundp 'native-comp-function-p) (native-comp-function-p f)) (and (fboundp 'subr-native-elisp-p) (subr-native-elisp-p f)))))) (list (car e) (func-arity (nth 1 e)) (nth 2 e)) e))))))
      (terpri))))
