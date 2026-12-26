;;; -*- lexical-binding: t; -*-
(prin1 (list (coding-system-change-eol-conversion 'utf-8 'dos)
             (coding-system-change-eol-conversion 'utf-8 'unix)
             (coding-system-change-eol-conversion 'utf-8 'mac)
             (condition-case e (coding-system-change-eol-conversion 'no-such-coding 'dos)
               (error (cons 'error (if (and (eq (car e) 'wrong-number-of-arguments) (not (symbolp (nth 1 e))) (functionp (nth 1 e))) (list (car e) (func-arity (nth 1 e)) (nth 2 e)) e))))
             (condition-case e (coding-system-change-eol-conversion 'utf-8)
               (error (cons 'error (if (and (eq (car e) 'wrong-number-of-arguments) (not (symbolp (nth 1 e))) (functionp (nth 1 e))) (list (car e) (func-arity (nth 1 e)) (nth 2 e)) e))))))
(terpri)
