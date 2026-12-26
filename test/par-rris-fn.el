;;; par-rris-fn.el --- replace-regexp-in-string with functions and groups -*- lexical-binding: t; -*-

(setq print-escape-newlines t text-quoting-style 'curve)

(defvar par-rr-subjects
  (list "" "abc" "k1=v1 k2=v2" "Foo foo FOO" "été ÉTÉ" "日本a日本b" "xx12yy345"
        (concat (propertize "ab" 'p 1) "cd" (propertize "ab" 'q 2)) (unibyte-string 97 200 98)))
(defvar par-rr-regexps
  '("a" "\\([a-zé]+\\)=\\([a-z0-9]+\\)" "\\([0-9]\\)\\([0-9]\\)?" "foo" "\\(x\\)?b" "" "$" "[[:multibyte:]]+"))

(defun par-rr-rep (kind log)
  (cond
   ((eq kind 'data) (lambda (m) (push (list m (match-data) (match-beginning 0) (match-end 1)) (car log)) "<\\&>"))
   ((eq kind 'string) (lambda (m) (push (list (match-string 0 m) (match-string 1 m) (match-string 2 m)) (car log)) (upcase m)))
   ((eq kind 'clobber) (lambda (m) (string-match "z+" "aazz") (set-match-data (list 0 1)) (concat "[" m "]")))
   ((eq kind 'search) (lambda (m) (save-match-data (string-match "." m)) (match-string 0 m)))
   ((eq kind 'nonstring) (lambda (_) 5))
   ((eq kind 'throw) (lambda (m) (throw 'out m)))
   ((eq kind 'upcase) 'upcase)
   (t kind)))

(let ((n 0))
  (dolist (s par-rr-subjects)
    (dolist (re par-rr-regexps)
      (dolist (kind '(data string clobber search nonstring throw upcase "\\&-\\1" "lit" par-rr-undefined))
        (setq n (1+ n))
        (let* ((log (list nil))
               (fc (= (% n 2) 0))
               (lit (= (% n 3) 0))
               (subexp (and (= (% n 5) 0) 1))
               (start (and (= (% n 11) 0) 1))
               (case-fold-search (= (% n 13) 0))
               (before (progn (string-match "q\\(r\\)" "pqrs") (match-data)))
               (r (condition-case err
                      (catch 'out
                        (replace-regexp-in-string re (par-rr-rep kind log) s fc lit subexp start))
                    (error (list (car err) (cdr err))))))
          (prin1 (list n re s (if (stringp kind) kind (symbol-name kind)) r (nreverse (car log))
                       (equal before (match-data))))
          (terpri))))))
