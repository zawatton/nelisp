;;; par-cxman4-combine-quote.el --- Combined shell quoting parity -*- lexical-binding: t; -*-

(prin1 (combine-and-quote-strings '("a" "two words" "c")))
(terpri)
(prin1 (combine-and-quote-strings nil))
(terpri)
(prin1 (list (condition-case err (combine-and-quote-strings)
               (error (list (car err) (let ((d (cdr err))) (if (and (eq (car err) 'wrong-number-of-arguments) (consp d) (not (symbolp (car d))) (functionp (car d))) (cons (func-arity (car d)) (cdr d)) d)))))
             (condition-case err (combine-and-quote-strings '("a") ":" nil)
               (error (list (car err) (let ((d (cdr err))) (if (and (eq (car err) 'wrong-number-of-arguments) (consp d) (not (symbolp (car d))) (functionp (car d))) (cons (func-arity (car d)) (cdr d)) d)))))))
(terpri)
