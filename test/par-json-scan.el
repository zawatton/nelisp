;;; par-json-scan.el -*- lexical-binding: t -*-
;; Every truncation and single byte substitution of small documents, to
;; cover the exits of the token scan.  Compared with GNU Emacs output.
(defvar pjs-docs
  '("[1,23,-4,0,true,false,null,{\"ab\":1,\"abcdefgh\":[2 ,\t3],\n\"a_rather_long_key_name\" : 4},[[]],{}]"
    "[{\"ab\":1,\"abcdefgh\":2,\"a_rather_long_key_name\":3},{\"ab\":4,\"abcdefgh\":5,\"a_rather_long_key_name\":6},{\"ab\":[ true ] , \"abcdefgh\":123456789012345678,\"a_rather_long_key_name\":1234567890123456789012}]"
    "{\"k\":{\"k\":{\"k\":[10,200,3000,-0,1.5,2e3]}},\"s\":\"x\",\"k\":7}"))
(defvar pjs-subst '("" " " "," ":" "0" "1" "-" "." "e" "\"" "[" "]" "{" "}" "t" "\\" "é" "\0"))
(defun pjs-one (s object array)
  (condition-case err
      (let ((v (json-parse-string s :object-type object :array-type array)))
        (if (hash-table-p v) (list 'ht (hash-table-count v)) v))
    (error err)))
(setq print-quoted nil)
(let ()
  (dolist (doc pjs-docs)
    (dolist (types '((alist list) (plist array) (hash-table array)))
      (let ((i 0) (n (length doc)))
        (while (< i n)
          (prin1 (pjs-one (substring doc 0 i) (car types) (cadr types)))
          (terpri)
          (dolist (c pjs-subst)
            (prin1 (pjs-one (concat (substring doc 0 i) c (substring doc (1+ i))) (car types) (cadr types)))
            (terpri))
          (setq i (1+ i))))
      (prin1 (pjs-one doc (car types) (cadr types)))
      (terpri)))
  (dolist (depth '(9999 10000 10001))
    (dolist (types '((alist list) (plist array)))
      (prin1 (let ((r (pjs-one (concat (make-string depth ?\[) "1" (make-string depth ?\])) (car types) (cadr types))))
               (if (and (consp r) (symbolp (car r))) r 'ok)))
      (terpri))))
