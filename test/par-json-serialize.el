;;; par-json-serialize.el --- JSON serialization parity -*- lexical-binding: t; -*-

(defun par-json-serialize-report (name thunk)
  (prin1
   (list name
         (condition-case err (funcall thunk)
           (error (list err (error-message-string err))))))
  (terpri))

(defmacro par-json-serialize-case (name &rest body)
  `(par-json-serialize-report ',name (lambda () ,@body)))

(par-json-serialize-case alist
  (json-serialize [((id . 42) (name . "a small object") (id . 2))
                   ((nil . 1) (:-key . t))]))
(par-json-serialize-case plist
  (json-serialize '(:key 1 key 2 : 3 :key 4)))
(par-json-serialize-case distinct-symbols
  (json-serialize (list (cons (make-symbol "a") 1) (cons (make-symbol "a") 2))))
(par-json-serialize-case sentinels
  (json-serialize [empty no t nil] :null-object 'empty :false-object 'no))
(par-json-serialize-case unicode
  (let ((text (json-serialize "é日本😀")))
    (list (multibyte-string-p text) (decode-coding-string text 'utf-8))))
(par-json-serialize-case controls
  (json-serialize (concat "a\"" (string 0 8 9 10 12 13 31 92) "b")))
(par-json-serialize-case integers
  (json-serialize [2305843009213693952 -2305843009213693953 184467440737095516151234]))
(par-json-serialize-case malformed-plist (json-serialize '(:key)))
(par-json-serialize-case non-string-hash-key
  (let ((table (make-hash-table))) (puthash 'a t table) (json-serialize table)))
(par-json-serialize-case invalid-unibyte (json-serialize (unibyte-string 233)))
(par-json-serialize-case invalid-surrogate (json-serialize (string #xd800)))
(par-json-serialize-case float-output
  (let ((float-output-format "%.2f")) (json-serialize 1.23456)))
(par-json-serialize-case large-unicode-output
  (let* ((value (propertize "é😀" 'face 'bold))
         (text (json-serialize (make-vector 20000 value))))
    (list (length text) (multibyte-string-p text)
          (get-text-property 2 'face text) (secure-hash 'sha256 text))))
