;;; par-skip-chars-all.el --- skip-chars over every spec shape  -*- lexical-binding: t; -*-

;; Every spec, buffer kind, narrowing, start, limit and direction; each line
;; is one spec in one buffer, the results (distance . point) in one vector.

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

(defun par-sc-run (spec narrow)
  (when narrow (narrow-to-region (+ (point-min) 3) (- (point-max) 4)))
  (let ((lo (point-min)) (hi (point-max)) out)
    (dolist (dir '(1 -1))
      (dolist (start (list lo (+ lo 2) (+ lo (/ (- hi lo) 2)) hi))
        (dolist (limit (list nil (- hi 5) (quote marker) 0))
          (goto-char (max lo (min hi start)))
          (let* ((lim (if (eq limit 'marker)
                          (copy-marker (max lo (min hi (+ start (* 4 dir)))))
                        limit))
                 (r (condition-case err
                        (if (> dir 0) (skip-chars-forward spec lim)
                          (skip-chars-backward spec lim))
                      (error (car (cdr err))))))
            (push (if (integerp r) (+ (* (point) 1000) r) r) out)))))
    (widen)
    (nreverse out)))

(let ((n 0))
  (dolist (entry (par-sc-texts))
    (let ((buffer (par-sc-buffer (car entry) (cdr entry))))
      (dolist (narrow '(nil t))
        (let ((s 0))
          (dolist (spec (par-sc-specs))
            (with-current-buffer buffer
              (prin1 (list (car entry) narrow s (par-sc-run spec narrow)))
              (terpri))
            (setq s (1+ s) n (1+ n)))))
      (kill-buffer buffer)))
  (prin1 (list 'rows n))
  (terpri))

;; Errors and argument shapes.
(with-temp-buffer
  (insert "abc 123")
  (dolist (args (list (list 5) (list "a" "x") (list "a" 1.5) (list "[:foo:]")
                      (list "a" (make-marker)) (list "a" nil) (list "a" -5)
                      (list "a-c" 100)))
    (goto-char 1)
    (prin1 (list (condition-case err (apply #'skip-chars-forward args)
                   (error (list (car err) (cdr err))))
                 (point)))
    (terpri)
    (goto-char (point-max))
    (prin1 (list (condition-case err (apply #'skip-chars-backward args)
                   (error (list (car err) (cdr err))))
                 (point)))
    (terpri)))

;; A buffer-local syntax table drives [:word:] and [:space:].
(with-temp-buffer
  (let ((table (make-syntax-table)))
    (modify-syntax-entry ?_ "w" table)
    (modify-syntax-entry ?- " " table)
    (modify-syntax-entry ?a "." table)
    (set-syntax-table table)
    (insert "foo_bar-baz ab_a")
    (dolist (spec '("[:word:]" "[:space:]" "^[:word:]" "[:word:]-" "^[:space:]a"))
      (goto-char 1)
      (let (out)
        (while (< (point) (point-max))
          (push (skip-chars-forward spec) out)
          (unless (eobp) (forward-char 1)))
        (prin1 (list spec (nreverse out)))
        (terpri)))))

;; One-argument calls the native scan declines with no error to signal: the
;; case classes under a case table the case memo does not cover.
(with-temp-buffer
  (let ((table (copy-sequence (standard-case-table))))
    (set-char-table-extra-slot table 0 nil)
    (set-char-table-extra-slot table 1 nil)
    (set-char-table-extra-slot table 2 nil)
    (set-case-syntax-pair ?@ ?= table)
    (set-case-table table))
  (insert "@@=abC=@@ 12")
  (dolist (spec '("[:upper:]" "[:lower:]" "[:upper:][:lower:]" "^[:upper:]"))
    (goto-char 1)
    (prin1 (list spec (condition-case e (skip-chars-forward spec) (error e)) (point)))
    (goto-char (point-max))
    (prin1 (list (condition-case e (skip-chars-backward spec) (error e)) (point)))
    (terpri)))
