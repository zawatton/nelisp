;;; par-reader-labels.el --- label scope and object identity -*- lexical-binding: t; -*-
(when (fboundp 'nelisp--rd-read-label) (require 'emacs-char-table))

(defun par-reader-labels--roundtrip (object)
  (let* ((print-circle t)
         (text (prin1-to-string object)))
    (list text (string= text (prin1-to-string (read text))))))

(let* ((value (read "[#20=(node . #20#) #21=#20# #20# #21#]"))
       (first (aref value 0)) (second (aref value 1)))
  ;; A definition of an already-read cons gets its own head from GNU.
  (prin1 (list 'cons (eq (cdr first) first) (eq (cdr second) first)
               (eq first second) (eq first (aref value 2)) (eq second (aref value 3))
               (par-reader-labels--roundtrip value)))
  (terpri))

(let* ((value (read "[#1=[a #1=[b] #1# #1#] #1#]"))
       (outer (aref value 0)) (inner (aref outer 1)))
  (prin1 (list 'vector (eq outer (aref value 1)) (eq inner (aref outer 2))
               (eq inner (aref outer 3))
               (par-reader-labels--roundtrip value)
               (par-reader-labels--roundtrip (read "#1=[#1# #1#]"))))
  (terpri))

(let* ((value (read "[#1=#(\"abc\" 0 3 (self #1#)) #1#]"))
       (string (aref value 0))
       (plain (read "[#(#2=\"abc\" 0 3 (face bold)) #2#]")))
  (prin1 (list 'string (eq string (aref value 1))
               (eq string (get-text-property 0 'self string))
               (eq (aref plain 0) (aref plain 1))
               (par-reader-labels--roundtrip plain)))
  (terpri))

(let* ((value (read "[#1=#s(node #1# #2=(tag) #3=#2#) #1#]"))
       (rec (aref value 0)))
  (prin1 (list 'record (eq rec (aref value 1)) (eq rec (aref rec 1))
               (eq (aref rec 2) (aref rec 3))
               (par-reader-labels--roundtrip value)))
  (terpri))

(let* ((value (read "[#1=(key . #1#) #2=#s(hash-table test eq data (#1# #1#)) #2#]"))
       (key (aref value 0)) (table (aref value 1)))
  (prin1 (list 'hash-table (eq key (cdr key)) (eq table (aref value 2))
               (eq (gethash key table) key) (hash-table-count table)
               (par-reader-labels--roundtrip (vector key key table))))
  (terpri))

(let* ((value (read "[#2305843009213693951=#&5\"a\" #00090=ok #2305843009213693951# #90#]"))
       (other (read "[#2305843009213693951=#&5\"a\" #00090=ok #2305843009213693951# #90#]")))
  (prin1 (list 'sparse (bool-vector-p (aref value 0))
               (eq (aref value 0) (aref value 2))
               (eq (aref value 1) (aref value 3))
               (eq (aref value 0) (aref other 0))))
  (terpri))

(dolist (input '("#100#" "(#7# #7=8)" "#1=#1#" "#1=#2=#1#"
                 "(#0=zero #2305843009213693952=large)" "(#0007# #7=8)"))
  (prin1 (condition-case err (list 'read (read input)) (invalid-read-syntax err)))
  (terpri))

(let* ((text "((:element #7=(item \"title\" . #7#) :cache [#7# #7#]) (:element #8=#7# :cache [#8# #7#]))")
       (value (with-temp-buffer (insert text) (goto-char (point-min)) (read (current-buffer))))
       (first (plist-get (car value) :element))
       (cache (plist-get (cadr value) :cache)))
  (prin1 (list 'org-shape (eq first (aref cache 0)) (eq first (aref cache 1))
               (eq (plist-get (cadr value) :element) (aref cache 0))
               (par-reader-labels--roundtrip value)))
  (terpri))

(let* ((text (concat "[#1=#^[#1# nil par-label-table nil "
                     (mapconcat #'identity (make-list 64 "nil") " ")
                     "] #1#]"))
       (value (read text))
       (table (aref value 0)))
  (prin1 (list 'char-table (char-table-p table) (eq table (aref value 1))
               (and (char-table-p table) (eq table (aref table ?z)))))
  (terpri))

(let* ((value (read "[#1=#[0 \"\\300\\207\" [#1#] 1] #1#]"))
       (fun (aref value 0)))
  (prin1 (list 'closure (eq fun (aref value 1)) (eq fun (aref (aref fun 2) 0))
               (par-reader-labels--roundtrip value)))
  (terpri))

(let ((read-circle nil))
  (with-temp-buffer
    (insert "#1=object")
    (goto-char (point-min))
    (prin1 (condition-case err (list 'read (read (current-buffer)))
             (invalid-read-syntax (list (car err) (cadr err))))))
  (terpri))

(let* ((form (read "[#1=[#1#] #s(hash-table test equal data (a #2=[#2#] #1# #1#))]"))
       (key (aref form 0))
       (table (aref form 1))
       (value (gethash 'a table)))
  (prin1 (list 'hash-contained-cycles (eq value (aref value 0))
               (eq (gethash key table) key)))
  (terpri))

(let* ((value (read "[#1=#[nil ((quote x)) ((self . #1#))] #1#]"))
       (fun (aref value 0)))
  (prin1 (list 'interpreted-closure (eq fun (aref value 1))
               (eq fun (cdar (aref fun 2))) (par-reader-labels--roundtrip value)))
  (terpri))

(let* ((outer (read "#1=[#s(hash-table data (nested #2=[#1# #2#]))]"))
       (nested (gethash 'nested (aref outer 0))))
  ;; GNU can substitute the inner vector's own reference. Its hash-table
  ;; slot hides it from the substitution for the enclosing definition.
  (prin1 (list 'hash-substitution-scope (consp (aref nested 0))
               (eq nested (aref nested 1))))
  (terpri))
