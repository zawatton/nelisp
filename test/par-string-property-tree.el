;;; par-string-property-tree.el --- String interval edits and copies -*- lexical-binding: t; -*-

(defvar par-string-property-value nil)

(defun par-string-property-read (position string)
  (funcall 'get-text-property position 'tag string))

(let ((read (byte-compile #'par-string-property-read))
      (text (propertize "αbcdef" 'tag 'base)))
  (with-temp-buffer
    (setq-local par-string-property-value 'inner)
    (add-text-properties 2 4 (list 'tag par-string-property-value) text))
  (let* ((joined (concat (propertize "0" 'tag 'prefix) text "9"))
         (slice (substring joined 1 -1))
         (copy (copy-sequence slice))
         (same (equal-including-properties text slice))
         (owner (symbol-function 'get-text-property)))
    (set-text-properties 2 4 nil copy)
    (prin1
     (list (mapcar (lambda (position) (funcall read position text)) '(0 2 4 6))
           (mapcar (lambda (position)
                     (next-single-property-change position 'tag joined))
                   '(0 1 3 5 7))
           same
           (equal-including-properties text copy)
           (equal text copy)
           (unwind-protect
               (progn
                 (fset 'get-text-property (lambda (&rest _) 'redefined))
                 (funcall read 0 text))
             (fset 'get-text-property owner)))))
  (terpri))

(let ((text (make-string 36 ?x)))
  (dotimes (i 12)
    (add-text-properties (* 3 i) (+ (* 3 i) 2) (list 'tag i) text))
  (add-text-properties 28 31 '(extra t) text)
  (prin1
   (list (get-text-property 29 'tag text)
         (get-text-property 30 'extra text)
         (next-single-property-change 29 'tag text)
         (condition-case err (get-text-property 37 'tag text)
           (args-out-of-range (car err)))))
  (terpri))

(with-temp-buffer
  (setq-local char-property-alias-alist '((par-alias par-property)))
  (setq-local default-text-properties '(par-default fallback))
  (let ((text (propertize "x" 'par-property 'value)))
    (prin1 (list (get-text-property 0 'par-alias text)
                 (get-text-property 0 'par-default text))))
  (terpri))

(let* ((text (propertize "xy" 'tag 'initial))
       (properties (text-properties-at 0 text)))
  (setcar (cdr properties) 'changed)
  (prin1 (list (get-text-property 0 'tag text)
               (eq properties (text-properties-at 0 text))))
  (terpri))

(let* ((print-charset-text-property t)
       (print-escape-newlines t)
       (text (decode-coding-string "x\r\ny" 'cp1125)))
  (prin1 (list (get-text-property 0 'charset text)
               (prin1-to-string text)))
  (terpri))

;; A clipped copy must preserve complete, partial, empty and multi-run slices.
(let ((text (copy-sequence "abcdefghij")) results)
  (put-text-property 0 6 'face 'a text)
  (put-text-property 8 10 'face 'b text)
  (dolist (range '((1 3) (0 6) (5 9) (6 6) (7 10)))
    (let ((out (substring text (car range) (cadr range))) values)
      (dotimes (i (length out)) (push (get-text-property i 'face out) values))
      (push (list (length out) (nreverse values)) results)))
  (prin1 (list 'clipped-properties (nreverse results)))
  (terpri))
