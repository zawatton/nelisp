;;; -*- lexical-binding: t; -*-
(prin1 (list (coding-system-change-text-conversion 'utf-8 'iso-8859-1)
             (coding-system-change-text-conversion 'utf-8 nil)
             (coding-system-change-text-conversion 'utf-8 'utf-8)
             (condition-case e (coding-system-change-text-conversion 'no-such-coding 'utf-8)
               (error (cons 'error (if (and (eq (car e) 'wrong-number-of-arguments) (not (symbolp (nth 1 e))) (functionp (nth 1 e))) (list (car e) (func-arity (nth 1 e)) (nth 2 e)) e))))
             (condition-case e (coding-system-change-text-conversion 'utf-8)
               (error (cons 'error (if (and (eq (car e) 'wrong-number-of-arguments) (not (symbolp (nth 1 e))) (functionp (nth 1 e))) (list (car e) (func-arity (nth 1 e)) (nth 2 e)) e))))))
(terpri)
