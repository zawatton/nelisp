;;; par-json-table-carve.el --- Small JSON tables across collections  -*- lexical-binding: t; -*-

(require 'json)

(defun par-jtc-report (name thunk)
  (prin1 (list name (condition-case err (funcall thunk) (error err))))
  (terpri))

(defun par-jtc-object (n)
  (let ((i 0) (parts nil))
    (while (< i n)
      (push (format "\"k%d\":\"v%d\"" i i) parts)
      (setq i (1+ i)))
    (concat "{" (mapconcat #'identity (nreverse parts) ",") "}")))

(defun par-jtc-dump (table)
  (let (out)
    (maphash (lambda (k v) (push (cons k v) out)) table)
    (list (hash-table-count table) (hash-table-test table) (nreverse out))))

;; Sizes on both sides of the single-reservation limit.
(dotimes (n 12)
  (par-jtc-report
   (intern (format "size-%d" n))
   (lambda ()
     (let ((table (json-parse-string (par-jtc-object n))))
       (garbage-collect)
       (par-jtc-dump table)))))

(par-jtc-report
 'grow-after-parse
 (lambda ()
   (let ((table (json-parse-string "{}")) (i 0))
     (while (< i 40)
       (puthash (format "g%d" i) (list i) table)
       (setq i (1+ i)))
     (garbage-collect)
     (remhash "g3" table)
     (list (hash-table-count table) (gethash "g39" table) (gethash "g3" table)))))

(par-jtc-report
 'duplicate-keys
 (lambda () (par-jtc-dump (json-parse-string "{\"a\":1,\"b\":2,\"a\":3}"))))

;; Survivors keep their contents while the neighbours die and get reused.
(par-jtc-report
 'survivors
 (lambda ()
   (let ((keep nil) (round 0))
     (while (< round 6)
       (let ((all (json-parse-string
                   (concat "["
                           (mapconcat (lambda (i) (format "{\"a\":%d,\"b\":\"x%d\"}" i i))
                                      (number-sequence 1 3000) ",")
                           "]"))))
         (push (cons (aref all (* round 7)) (aref all (- 2999 round))) keep))
       (garbage-collect)
       (setq round (1+ round)))
     (mapcar (lambda (pair)
               (list (gethash "a" (car pair)) (gethash "b" (car pair))
                     (gethash "a" (cdr pair)) (gethash "b" (cdr pair))))
             keep))))
