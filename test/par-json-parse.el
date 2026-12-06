;;; par-json-parse.el --- JSON string parser parity -*- lexical-binding: t; -*-

;; The baked runtime preloads json.el, which changes the EOF error message.
(require (quote json))

(defun par-json-parse-report (name thunk)
  (prin1
   (list name
         (condition-case err (funcall thunk)
           (error (list err (error-message-string err))))))
  (terpri))

(defmacro par-json-parse-case (name &rest body)
  `(par-json-parse-report ',name (lambda () ,@body)))

(par-json-parse-case representations
  (let ((text "[{\"a\":1,\"a\":2,\"b\":null}, false, true]"))
    (list (json-parse-string text :object-type 'alist :array-type 'list
                             :null-object nil :false-object 'no)
          (json-parse-string text :object-type 'plist)
          (let ((table (aref (json-parse-string text) 0)))
            (list (hash-table-test table) (hash-table-count table)
                  (gethash "a" table) (gethash "b" table))))))
(par-json-parse-case repeated-options
  (json-parse-string "[null, false]" :array-type 'list :array-type 'array
                     :null-object 'first :null-object 'second))
(par-json-parse-case integers
  (json-parse-string "[2305843009213693951,2305843009213693952,-2305843009213693952,-2305843009213693953,184467440737095516151234]"))
(par-json-parse-case unicode-strings
  (list (json-parse-string "\"é日本😀\"")
        (json-parse-string (unibyte-string 34 195 169 34))
        (append (json-parse-string "\"\\u0000\\uD83D\\uDE00\"") nil)))
(par-json-parse-case overflow (json-parse-string "1e10000"))
(par-json-parse-case trailing (json-parse-string "\"é\"x"))
(par-json-parse-case token (json-parse-string "[\n \"é\",?]"))
(par-json-parse-case literal-with-hyphen (json-parse-string "true-false"))
(par-json-parse-case literal-with-underscore (json-parse-string "true_false"))
(par-json-parse-case truncated-escape (json-parse-string "\"\\u12"))
(par-json-parse-case invalid-escape (json-parse-string "\"\\q\""))
(par-json-parse-case truncated-surrogate (json-parse-string "\"\\uD800"))
(par-json-parse-case invalid-surrogate (json-parse-string "\"\\uD800x\""))
(par-json-parse-case surrogate-character
  (json-parse-string (concat "\"" (string #xd800) "\"")))
(par-json-parse-case overlong-utf8
  (json-parse-string (unibyte-string 34 #xc0 #xaf 34)))
(par-json-parse-case surrogate-utf8
  (json-parse-string (unibyte-string 34 #xed #xa0 #x80 34)))
(par-json-parse-case truncated-utf8
  (json-parse-string (unibyte-string 34 #xf0 #x9f)))
(par-json-parse-case plain-string-storage
  (let* ((text "[{\"name\":\"same\"},{\"name\":\"same\"}]")
         (input (propertize (string-as-unibyte text) 'face 'bold))
         (objects (json-parse-string input))
         (first (gethash "name" (aref objects 0)))
         (second (gethash "name" (aref objects 1))))
    (aset first 0 ?S)
    (list first second (multibyte-string-p first)
          (multibyte-string-p second)
          (get-text-property 0 'face first)
          (json-parse-string (string-to-multibyte text) :object-type 'alist))))
(par-json-parse-case plain-empty-string
  (let ((text (json-parse-string "\"\"" :array-type 'list)))
    (list text (multibyte-string-p text))))
