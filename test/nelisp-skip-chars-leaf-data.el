;;; nelisp-skip-chars-leaf-data.el --- specs and texts -*- lexical-binding: t; -*-

(defun par-sc-specs ()
  (list
   "" "a" "abc" " " " \t" " \t\n" "^ " "^ \t\n" "^\n" "a-z" "A-Z" "0-9" "a-zA-Z"
   "^a-z" "^a-zA-Z0-9" "-" "-a" "a-" "a-b-c" "z-a" "^" "^^" "a^b" "\\" "\\\\"
   "a\\-z" "\\^" "^\\^" "]" "[]" "[a]" "]a-c" "[:alpha:]" "[:alnum:]"
   "[:digit:]" "[:xdigit:]" "[:space:]" "[:blank:]" "[:cntrl:]" "[:graph:]"
   "[:print:]" "[:punct:]" "[:ascii:]" "[:nonascii:]" "[:multibyte:]"
   "[:unibyte:]" "[:upper:]" "[:lower:]" "[:word:]" "^[:alpha:]"
   "^[:space:]" "^[:word:]" "^[:nonascii:]" "[:digit:]a-c" "a[:blank:]-"
   "[[:alpha:]]" "[:al" "[:alpha" "-~" " -~" "^ -~" "\0-\177" "\n"
   "\u3042" "\u3042-\u3093" "^\u3042-\u3093"
   "a\u3042" "^\u3001\u3002" "a-\u3093"
   "\u00e9-\u00fc" "^\u00e9" "\u00e9" "\u732b-\u9b5a"
   (string ?a ?- #x3fffff) (string #x3fff80 ?- #x3fffff)
   (string #x3fffe9) (string ?^ #x3fffe9) (string #x3042 ?- #x3fffff)
   (string #xe9 ?- #x3fffff #xfc) (string #x3042 ?a ?z ?- ?A)
   (unibyte-string #xe9) (unibyte-string ?^ #xe9) (unibyte-string #x80 ?- #xff)
   (unibyte-string ?a ?- #xff) (unibyte-string #xe3) (unibyte-string ?^ ?a #x80)
   "a\u3042[:digit:]" "\u3042[:alpha:]" "^\u3042[:space:]"
   "\\\u3042" "\u3042\\-z"))

(defun par-sc-texts ()
  (list
   (cons 'ascii "abc  def\t123 XYZ-_.^\\]\n\nfoo, bar! [x] 42\n")
   (cons 'ja "\u3042\u3044 abc\u3093\u3001\u3002\u732b \u9b5a\u00e9\u00fb\u00fc\n\u30a2\uff21 1\uff12")
   (cons 'raw (concat "a" (string #x3fff80 #x3fffe9 #x3fffff) "b" (string #xe9 #x3042) "c" (string #x3fffe9) " "))
   (cons 'uni (unibyte-string ?a ?b #x80 #xe9 #xff ?\s ?1 #xa0 #xc0 ?z ?\n #x85 #xb5))
   (cons 'uni-ascii (string-to-unibyte "abc 123\n xyz"))
   ;; Syntax tables other than the standard one.
   (cons 'elisp "(defun a-b (x) ; c\n  \"s\" `(,x . ?\\a))\u3042_w\u3001 'q\n")
   (cons 'modtab "abc_a-b c\u3042\u3044.\u00e9 1\n-x_ \u3093aa\n")))

(defun par-sc-buffer (kind text)
  (let ((b (generate-new-buffer " *par-sc*")))
    (with-current-buffer b
      (when (memq kind '(uni uni-ascii)) (set-buffer-multibyte nil))
      (when (eq kind 'elisp) (emacs-lisp-mode))
      (when (eq kind 'modtab)
        (let ((table (make-syntax-table)))
          (modify-syntax-entry ?a "." table)
          (modify-syntax-entry ?_ "w" table)
          (modify-syntax-entry ?- " " table)
          (modify-syntax-entry ?\s "w" table)
          (modify-syntax-entry ?. " " table)
          (modify-syntax-entry ?\u3042 "." table)
          (modify-syntax-entry ?\u00e9 " " table)
          (set-syntax-table table)))
      (insert text)
      ;; Move the gap into the middle of the text.
      (goto-char (+ (point-min) (/ (buffer-size) 2)))
      (insert "x")
      (delete-region (1- (point)) (point)))
    b))

(provide 'nelisp-skip-chars-leaf-data)
