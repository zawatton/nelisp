;;; par-charset-priority.el --- GNU charset priority updates -*- lexical-binding: t; -*-

(defun par-charset-priority-report (label)
  (prin1 (list label
               (seq-take (charset-priority-list) 4)
               (charset-priority-list t)
               (char-charset ?é)
               (char-charset ?あ)))
  (terpri))

(require 'seq)
(prin1 (list 'arity (func-arity 'set-charset-priority)
             (condition-case err (set-charset-priority)
               (wrong-number-of-arguments (list (car err) (nth 2 err))))))
(terpri)

(define-charset-alias 'par-charset-priority-latin 'iso-8859-1)
(set-charset-priority 'par-charset-priority-latin 'japanese-jisx0208 'iso-8859-1)
(par-charset-priority-report 'alias-and-duplicate)
(set-charset-priority 'japanese-jisx0208 'iso-8859-1)
(par-charset-priority-report 'promote-again)

;; Registration inserts a new charset in the full list and appends it to
;; the coding-specific lists. The next priority update orders them again.
(define-charset 'par-charset-priority-new "ISO-2022 test charset."
  :dimension 1 :code-space [32 127] :code-offset #xc0 :iso-final-char ?q)
(set-charset-priority 'par-charset-priority-new 'iso-8859-1)
(par-charset-priority-report 'new-charset)
(set-charset-priority 'iso-8859-1)
(par-charset-priority-report 'stable-tail)
