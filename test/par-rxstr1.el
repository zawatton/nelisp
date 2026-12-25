;;; par-rxstr1.el --- regexp string API parity  -*- lexical-binding: t; -*-

(require 'nadvice)

(defun par-rxstr1-print (label value)
  (prin1 (list label value))
  (terpri))

(let ((text (concat (propertize "α" 'tag 'left) "   "
                    (propertize "β" 'tag 'right))))
  (par-rxstr1-print
   'properties
   (mapcar (lambda (piece)
             (list (substring-no-properties piece)
                   (get-text-property 0 'tag piece)))
           (split-string text "[ ]+")))
  (par-rxstr1-print 'split-registers (match-data)))

(par-rxstr1-print
 'empty-fields
 (list (split-string "  a   " "[ ]+")
       (split-string "  a   " "[ ]+" t)
       (split-string "  " "[ ]+" t)
       (split-string "" "[ ]+" t)
       (split-string "abc" "")))

(let ((text (copy-sequence "abc")))
  (par-rxstr1-print 'no-separator
                    (eq text (car (split-string text "[ ]+" t)))))

(par-rxstr1-print
 'trim
 (split-string " a ; ; b " "[;]+" t " +"))

(par-rxstr1-print 'split-captured-separator
                  (let ((fields (split-string "a  b   c" "\\([ ]+\\)")))
                    (list fields (match-data))))

(with-temp-buffer
  (insert "mark")
  (goto-char 2)
  (let ((case-fold-search nil))
    (par-rxstr1-print
     'fold-and-point
     (list (split-string "aXxb" "[x]+")
           (let ((case-fold-search t)) (split-string "aXxb" "[x]+"))
           (point)))))

(par-rxstr1-print
 'bad-separator
 (condition-case error-data
     (split-string "abc" "[")
   (error (car error-data))))

(par-rxstr1-print
 'replacement-options
 (list (replace-regexp-in-string "cat" "dog" "CAT Cat cat")
       (replace-regexp-in-string "cat" "dog" "CAT Cat cat" t)
       (replace-regexp-in-string "\\(a\\)b" "<\\&>-\\1" "zab" t)
       (replace-regexp-in-string "\\(a\\)\\(b\\)" "<\\&>-\\2" "zab" t nil 1)
       (replace-regexp-in-string "a" "\\&" "zaa" t t nil 2)
       (replace-regexp-in-string "x*" "-" "ab")
       (replace-regexp-in-string "x*" "-" "")))

(let (observed)
  (string-match "k" "ok")
  (par-rxstr1-print
   'replacement-callback
   (list (replace-regexp-in-string
          "\\([a-z]\\)[0-9]"
          (lambda (match)
            (push (list match (match-data) (match-string 1 match)) observed)
            "x")
          "a1 b2")
         (nreverse observed) (match-data))))

(let* ((text (concat (propertize "α" 'tag 'left) " "
                     (propertize "β" 'tag 'right)))
       (rep (propertize "!" 'tag 'replacement))
       (result (replace-regexp-in-string " " rep text)))
  (string-match "\\(β\\)" text)
  (let ((capture (match-string 1 text)))
    (par-rxstr1-print
     'replacement-and-capture-properties
     (list (substring-no-properties result)
           (mapcar (lambda (index) (get-text-property index 'tag result)) '(0 1 2))
           (substring-no-properties capture)
           (get-text-property 0 'tag capture)
           (match-string 2 text)))))

(let ((text (concat (propertize "L" 'tag 'left) "CAT"
                    (propertize "R" 'tag 'right)))
      (replacement (propertize "dog" 'tag 'new)))
  (string-match "\\(CAT\\)" text)
  (let ((result (replace-match replacement nil nil text 1)))
    (par-rxstr1-print 'replace-match-string
                      (list (substring-no-properties result)
                            (mapcar (lambda (i) (get-text-property i 'tag result))
                                    '(0 1 4))
                            (replace-match "<\\1>" t nil text 1)
                            (replace-match "\\&" t t text 1)
                            (match-data)))))

(string-match "a" "a")
(dolist (entry '((split-string "a b" "[ ]+")
                 (replace-regexp-in-string "a" "x" "a")
                 (replace-match "x" t t "a")
                 (match-string 0 "a")
                 (set-match-data (0 1))))
  (let* ((name (car entry))
         (args (cdr entry))
         (original (symbol-function name))
         (override (lambda (&rest _) 'advised)))
    (unwind-protect
        (progn
          (fset name (lambda (&rest _) 'redefined))
          (let ((redefined (apply name args)))
            (fset name original)
            (advice-add name :override override)
            (par-rxstr1-print name (list redefined (apply name args)))))
      (advice-remove name override)
      (fset name original))))

(par-rxstr1-print
 'restore-string-registers
 (mapcar (lambda (positions)
           (let ((data (copy-sequence positions)))
             (set-match-data data t)
             (list data (match-data) (match-beginning 0) (match-end 0))))
         '((0 0) (3 7) (3 7 4 6) (nil 3) (-1 4) (2 -1)
           (1073741823 2147483647) (1073741824 4) (2 2147483648))))

(with-temp-buffer
  (insert "abcd")
  (let* ((begin (copy-marker 2))
         (data (list begin 4)))
    (set-match-data data t)
    (par-rxstr1-print 'restore-markers
                      (list data (marker-position begin)
                            (eq (car (last (match-data t))) (current-buffer)))))
  (set-match-data (list 1 4 (current-buffer)))
  (par-rxstr1-print 'restore-origin
                    (eq (car (last (match-data t))) (current-buffer))))
