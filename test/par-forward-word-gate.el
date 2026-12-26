;;; -*- lexical-binding: t; -*-
;; Rows for the gate variables of the native `forward-word'.  Run under GNU Emacs for the .gnu.
(defvar fg--n 0)
(defmacro fg-row (label &rest body)
  `(progn (setq fg--n (1+ fg--n))
          (princ (format "G%d %s %S\n" fg--n ,label
                         (condition-case e (progn ,@body)
                           (error (list 'ERR (car e) (cdr e))))))))
(defmacro fg-buf (text start &rest body)
  `(with-temp-buffer
     (insert ,text)
     (goto-char ,start)
     ,@body))
(defun fg-fw (&optional arg)
  (let ((v (forward-word arg))) (list (point) v)))
(defun fg-both (text start count)
  "Run forward-word COUNT twice, the second time byte-compiled."
  (list (fg-buf text start (fg-fw count))
        (fg-buf text start (funcall (byte-compile (lambda (n) (list (progn (forward-word n) (point))))) count))))

;; A property and an overlay in another buffer set the global flag first.
(defvar fg-other (get-buffer-create " fg-other"))
(with-current-buffer fg-other
  (insert "set the flag")
  (put-text-property 1 4 'face 'bold)
  (overlay-put (make-overlay 1 3) 'face 'italic))

(dolist (n (list nil 0 1 -1 2 -2 100 -100))
  (fg-row (format "count %S" n) (fg-both "alpha beta gamma delta" 12 n)))
(fg-row "omitted" (fg-buf "alpha beta" 1 (fg-fw)))
(fg-row "large count" (fg-buf "alpha beta" 1 (fg-fw most-positive-fixnum)))
(fg-row "large negative" (fg-buf "alpha beta" 11 (fg-fw most-negative-fixnum)))
(fg-row "bignum" (fg-buf "alpha beta" 1 (fg-fw (expt 2 80))))
(fg-row "float" (fg-buf "alpha beta" 1 (fg-fw 1.5)))
(fg-row "string" (fg-buf "alpha beta" 1 (fg-fw "1")))
(fg-row "symbol" (fg-buf "alpha beta" 1 (fg-fw t)))
(fg-row "marker" (fg-buf "alpha beta" 1 (fg-fw (copy-marker 2))))
(fg-row "point after error"
  (fg-buf "alpha beta" 3 (condition-case nil (forward-word 1.5) (error nil)) (point)))
(fg-row "backward-word" (fg-buf "alpha beta gamma" 17 (list (backward-word 2) (point))))
(fg-row "backward-word nil" (fg-buf "alpha beta" 11 (list (backward-word) (point))))

(fg-row "property with field here"
  (fg-buf "alpha beta gamma" 1
    (put-text-property 3 8 'field 'f)
    (list (fg-fw 2) (fg-fw 1) (fg-fw -2))))
(fg-row "plain property here"
  (fg-buf "alpha beta gamma" 1
    (put-text-property 3 8 'face 'bold)
    (list (fg-fw 2) (fg-fw -1))))
(fg-row "overlay with field here"
  (fg-buf "alpha beta gamma" 1
    (overlay-put (make-overlay 3 8) 'field 'f)
    (list (fg-fw 2) (fg-fw 1) (fg-fw -2))))
(fg-row "overlay deleted again"
  (fg-buf "alpha beta gamma" 1
    (let ((o (make-overlay 3 8))) (overlay-put o 'field 'f) (delete-overlay o))
    (list (fg-fw 2))))
(fg-row "field ignored when inhibited"
  (fg-buf "alpha beta gamma" 1
    (put-text-property 3 8 'field 'f)
    (let ((inhibit-field-text-motion t)) (list (fg-fw 2)))))
;; The gate variables are built in here and cannot be made void; void values are
;; covered by the host test of the native gate.

;; A buffer-local value, a let binding and a nil value of each gate variable.
(dolist (cell (list (list 'parse-sexp-lookup-properties t)
                    (list 'words-include-escapes t)
                    (list 'find-word-boundary-function-table (make-char-table nil))
                    (list 'word-separating-categories '((?H . ?K) (?C . ?H)))
                    (list 'default-text-properties '(field x))
                    (list 'char-property-alias-alist '((field my-field)))
                    (list 'inhibit-field-text-motion t)))
  (let ((var (car cell)) (val (cadr cell)))
    (fg-row (format "local %s" var)
      (fg-buf "ab\\cd efgh ij" 1
        (set (make-local-variable var) val)
        (list (fg-fw 2) (fg-fw -1))))
    (unless (eq var 'find-word-boundary-function-table)  ; nil there crashes GNU
      (fg-row (format "local nil %s" var)
        (fg-buf "ab\\cd efgh ij" 1
          (set (make-local-variable var) nil)
          (list (fg-fw 2) (fg-fw -1)))))
    (fg-row (format "after local %s" var)
      (fg-buf "ab\\cd efgh ij" 1 (list (fg-fw 2) (fg-fw -1))))))

(fg-row "narrowed forward"
  (fg-buf "alpha beta gamma delta" 1
    (narrow-to-region 9 14) (goto-char 9) (list (fg-fw 1) (fg-fw 3) (fg-fw 1))))
(fg-row "narrowed backward"
  (fg-buf "alpha beta gamma delta" 1
    (narrow-to-region 9 14) (goto-char 14) (list (fg-fw -1) (fg-fw -3) (fg-fw -1))))
(fg-row "narrowed empty"
  (fg-buf "alpha beta" 1 (narrow-to-region 4 4) (list (fg-fw 1) (fg-fw -1))))
(fg-row "non-ASCII multibyte" (fg-buf "héllo wörld 漢字 x" 1 (list (fg-fw 1) (fg-fw 2) (fg-fw -2))))
(fg-row "unibyte ascii"
  (with-temp-buffer (set-buffer-multibyte nil) (insert "ab cd ef") (goto-char 1)
    (list (fg-fw 2) (fg-fw -1))))
(fg-row "unibyte high bytes"
  (with-temp-buffer (set-buffer-multibyte nil) (insert "ab\351cd \200 ef") (goto-char 1)
    (list (fg-fw 1) (fg-fw 1) (fg-fw -2))))
(fg-row "words-include-escapes let"
  (fg-buf "ab\\ cd\\ef" 1 (let ((words-include-escapes t)) (list (fg-fw 1) (fg-fw 1)))))
(fg-row "modify-syntax-entry local"
  (fg-buf "ab-cd-ef gh" 1
    (let ((table (copy-syntax-table (syntax-table))))
      (modify-syntax-entry ?- "w" table)
      (with-syntax-table table (list (fg-fw 1) (fg-fw -1))))))
(fg-row "set-syntax-table then edit"
  (fg-buf "ab_cd ef" 1
    (set-syntax-table (make-syntax-table))
    (let ((a (fg-fw 1)))
      (modify-syntax-entry ?_ "w") (goto-char 1)
      (let ((b (fg-fw 1)))
        (modify-syntax-entry ?_ " ") (goto-char 1)
        (list a b (fg-fw 1))))))
(fg-row "syntax-table property"
  (fg-buf "ab-cd ef" 1
    (put-text-property 3 4 'syntax-table (string-to-syntax "w"))
    (let ((parse-sexp-lookup-properties t)) (list (fg-fw 1)))))
(fg-row "property added after the call" (fg-buf "alpha beta gamma" 1
    (let ((a (fg-fw 1))) (put-text-property 8 13 'field 'g) (list a (fg-fw 2) (fg-fw 1)))))
(fg-row "other buffer still plain" (fg-buf "alpha beta" 1 (fg-fw 2)))
