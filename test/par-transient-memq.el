;;; par-transient-memq.el --- GNU memq tail and error behavior -*- lexical-binding: t; -*-

;; Call the primitive through its function object to avoid a bytecode opcode.
(let* ((search (symbol-function 'memq))
       (text (copy-sequence "same"))
       (other-text (copy-sequence text))
       (symbol (make-symbol "same"))
       (other-symbol (make-symbol "same"))
       (tail (list 42 nil text symbol))
       (values (cons 'head tail))
       (dotted (cons 'found 'end))
       (cycle (list 'first 'second)))
  (setcdr (cdr cycle) cycle)
  (dolist (row
           (list
            (list 'hit-head (eq (funcall search 'head values) values))
            (list 'hit-fixnum (eq (funcall search 42 values) tail))
            (list 'hit-nil (eq (funcall search nil values) (cdr tail)))
            (list 'hit-string (eq (funcall search text values) (cddr tail)))
            (list 'hit-before-dotted-tail (eq (funcall search 'found dotted) dotted))
            (list 'hit-before-cycle (eq (funcall search 'second cycle) (cdr cycle)))
            (list 'distinct-string (funcall search other-text values))
            (list 'distinct-symbol (funcall search other-symbol values))
            (list 'empty-list (funcall search 42 nil))
            (list 'proper-miss (funcall search 'absent values))))
    (prin1 row)
    (terpri))
  (dolist (enabled '(nil t))
    (let* ((symbols-with-pos-enabled enabled)
           (positioned (position-symbol nil 1)))
      (prin1 (list 'positioned-nil enabled
                   (and (funcall search nil (list positioned)) t)
                   (and (funcall search positioned (list nil)) t)))
      (terpri)))
  (dolist (row (list (cons 'atom 'end)
                    (cons 'dotted-miss dotted)
                    (cons 'cycle-miss cycle)))
    (prin1 (list (car row)
                 (condition-case err
                     (funcall search 'absent (cdr row))
                   (wrong-type-argument (list (car err) (cadr err)
                                              (eq (nth 2 err) (cdr row))))
                   (circular-list (car err)))))
    (terpri)))

;; GNU bytecode for (lambda (needle haystack) (memq needle haystack)).
(let* ((search (make-byte-code 514 (unibyte-string 1 1 62 135) [] 4))
       (text (copy-sequence "same"))
       (values (list (copy-sequence text) text))
       (cycle (list 'one 'two)))
  (setcdr (cdr cycle) cycle)
  (prin1 (list 'bytecode-tail (eq (funcall search text values) (cdr values))))
  (terpri)
  (prin1 (list 'bytecode-cycle
               (condition-case err
                   (funcall search 'missing cycle)
                 (circular-list (car err)))))
  (terpri))
