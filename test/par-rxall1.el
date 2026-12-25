;;; par-rxall1.el --- Direct buffer search: table, narrowing, counts, bounds -*- lexical-binding: t; -*-

(defun par-rxall1-md ()
  (mapcar (lambda (slot) (if (bufferp slot) (eq slot (current-buffer)) slot))
          (match-data t)))

(defun par-rxall1-run (function regexp point bound noerror count)
  (goto-char point)
  (set-match-data '(1 1))
  (let ((result (condition-case err
                    (funcall function regexp bound noerror count)
                  (error (cons 'signal (car err))))))
    (prin1 (list function regexp point (if (markerp bound) 'marker bound) noerror count
                 result (point) (par-rxall1-md)))
    (terpri)))

(defun par-rxall1-sweep (regexp)
  (let* ((low (point-min)) (high (point-max)) (mid (/ (+ low high) 2))
         (marker (copy-marker mid)))
    (dolist (function '(re-search-forward re-search-backward))
      (let* ((forward (eq function 're-search-forward))
             (start (if forward low high)))
        (dolist (bound (list nil mid marker (if forward high low)
                             (if forward 10000 1) (if forward low high)))
          (dolist (noerror '(nil t 0))
            (par-rxall1-run function regexp start bound noerror nil)))
        (dolist (count '(1 2 3 100 0 -1 -2))
          (dolist (noerror '(nil t 0))
            (par-rxall1-run function regexp mid nil noerror count)))
        (par-rxall1-run function regexp mid marker t 2)
        (par-rxall1-run function regexp mid marker t 0)))))

(defun par-rxall1-all ()
  (dolist (regexp '("ab+" "\\(a\\)\\(b+\\)" "^abc" "def$" "z*\\'" "\\bfoo\\b" "[0-9]+" "(("
                    "日本" "\\(日\\|b\\)+" ""))
    (par-rxall1-sweep regexp)))

(dolist (text '("abc def abbb foo 12 ((x ABC\nabc def foo\n"
                "abc 日本語 éé Éé def\nabbb 日本 12 (( foo\nabc"))
  (with-temp-buffer
    (insert text)
    (par-rxall1-all)
    (save-restriction
      (narrow-to-region 3 (- (point-max) 4))
      (par-rxall1-all))
    (save-restriction
      (narrow-to-region 5 5)
      (par-rxall1-all))
    ;; The gap inside the accessible portion.
    (goto-char 8)
    (insert "q")
    (delete-char -1)
    (save-restriction
      (narrow-to-region 2 20)
      (par-rxall1-all))
    (let ((case-fold-search nil))
      (par-rxall1-all))))

;; More expressions than any small table holds, used in turn, then again after
;; the string objects were changed in place.
(with-temp-buffer
  (dotimes (i 200) (insert (format "k%d=%d; " i (* i 7))))
  (let ((regexps (let (list)
                   (dotimes (i 200) (push (format "k%d=\\([0-9]+\\)" i) list))
                   (nreverse list))))
    (dotimes (_ 3)
      (dolist (regexp regexps)
        (par-rxall1-run 're-search-forward regexp 1 nil t nil)))
    (dolist (regexp regexps)
      (aset regexp 0 ?K))
    (dolist (case-fold-search '(t nil))
      (dolist (regexp regexps)
        (par-rxall1-run 're-search-forward regexp 1 nil t nil)))))

;; A case table changed between two searches with the same string, and the
;; fold setting switched.
(with-temp-buffer
  (insert "aaa QQQ qqq 123 ++ 456")
  (let ((regexp (copy-sequence "q+")) (plain (copy-sequence "[0-9]+")))
    (dotimes (_ 3)
      (dolist (case-fold-search '(t nil))
        (par-rxall1-run 're-search-forward regexp 1 nil t nil)
        (par-rxall1-run 're-search-forward plain 1 nil t nil)
        (par-rxall1-run 're-search-backward plain (point-max) nil t nil)))
    (let ((table (copy-case-table (standard-case-table))))
      (set-case-syntax-pair ?A ?q table)
      (with-case-table table
        (dotimes (_ 3)
          (par-rxall1-run 're-search-forward regexp 1 nil t nil))))
    (dotimes (_ 3)
      (par-rxall1-run 're-search-forward regexp 1 nil t nil))))

;; Syntax programs in a narrowed buffer: the edges of the accessible
;; portion are the edges of the text for word and symbol assertions.
(with-temp-buffer
  (insert "foobar foo_bar 日本語abc xfoo12 foo ")
  (dotimes (_ 2)
    (save-restriction
      (narrow-to-region 4 (- (point-max) 3))
      (dolist (regexp '("\\<\\w+\\>" "\\bfoo" "bar\\b" "\\_<[a-z_]+\\_>" "\\sw+\\s-"
                        "\\W\\w" "\\B" "\\`\\w" "\\w\\'"))
        (par-rxall1-sweep regexp)
        (dolist (point (list (point-min) (+ (point-min) 4) (point-max)))
          (goto-char point)
          (set-match-data '(1 1))
          (prin1 (list 'looking-at regexp point (looking-at regexp) (point) (par-rxall1-md)))
          (terpri))))
    ;; A changed syntax table between two searches with the same strings.
    (modify-syntax-entry ?_ "w")))

;; Long subjects, with and without START.
(dolist (unit '("abc " "日本 "))
  (let ((subject (concat (apply #'concat (make-list 3000 unit)) "needle=42")))
    (dolist (regexp '("needle=\\([0-9]+\\)" "\\(c\\|本\\) n" "zzz" "\\`[^z]*42\\'" "\\bneedle\\b"))
      (dolist (start '(nil 0 4097 9000 -20))
        (set-match-data '(1 1))
        (prin1 (list 'string regexp start (string-match regexp subject start) (match-data t)))
        (terpri)
        (set-match-data '(1 1))
        (prin1 (list 'string-p regexp start (string-match-p regexp subject start) (match-data t)))
        (terpri)))))

;; Category programs, with the category table changed and switched between
;; searches with the same strings, also in a narrowed buffer.
(defun par-rxall1-both (regexp)
  (par-rxall1-run 're-search-forward regexp (point-min) nil t nil)
  (par-rxall1-run 're-search-forward regexp (point-min) nil t 2)
  (par-rxall1-run 're-search-backward regexp (point-max) nil t nil))

(with-temp-buffer
  (insert "abc 日本語 ABC éé 123 かなカナ xyz\nq日q ")
  (let ((regexps '("\\cj" "\\cj+" "\\Cj+" "\\ca\\cj" "\\(\\cj+\\) \\(ABC\\)" "x\\cl" (format "\\c%c" 52)))
        (table (copy-category-table (standard-category-table)))
        (mnemonic nil))
    (setq mnemonic (get-unused-category table))
    (define-category mnemonic "test category" table)
    (dolist (case-fold-search '(t nil))
      (setcar (last regexps) (format "\\c%c" mnemonic))
      (dotimes (_ 3) (mapc #'par-rxall1-both regexps))
      (set-category-table table)
      (dotimes (_ 2) (mapc #'par-rxall1-both regexps))
      (modify-category-entry ?b mnemonic table)
      (mapc #'par-rxall1-both regexps)
      (modify-category-entry ?日 mnemonic table)
      (mapc #'par-rxall1-both regexps)
      (save-restriction
        (narrow-to-region 3 (- (point-max) 2))
        (dotimes (_ 2) (mapc #'par-rxall1-both regexps)))
      (modify-category-entry ?b mnemonic table t)
      (modify-category-entry ?日 mnemonic table t)
      (mapc #'par-rxall1-both regexps)
      (set-category-table (standard-category-table))
      (mapc #'par-rxall1-both regexps))
    (dolist (regexp regexps)
      (dolist (subject '("zz 日本 ABC" "plain"))
        (set-match-data '(1 1))
        (prin1 (list 'cat-string regexp (string-match regexp subject) (match-data t)))
        (terpri)))))

;; Sets which bake the syntax table into the program.
(with-temp-buffer
  (insert "foo_bar baz-qux, 日本。 x.y ")
  (let ((regexps '("[[:word:]]+" "[[:space:]][[:word:]]" "[[:punct:]]+" "[^[:word:][:space:]]+"))
        (table (copy-syntax-table (standard-syntax-table))))
    (dotimes (_ 3) (mapc #'par-rxall1-both regexps))
    (modify-syntax-entry ?- "w")
    (dotimes (_ 2) (mapc #'par-rxall1-both regexps))
    (modify-syntax-entry ?- ".")
    (mapc #'par-rxall1-both regexps)
    (modify-syntax-entry ?, "w" table)
    (modify-syntax-entry ?。 "w" table)
    (with-syntax-table table
      (dotimes (_ 3) (mapc #'par-rxall1-both regexps)))
    (dotimes (_ 2) (mapc #'par-rxall1-both regexps))
    (save-restriction
      (narrow-to-region 3 12)
      (mapc #'par-rxall1-both regexps))))

;; Case tables other than the standard one.
(with-temp-buffer
  (insert "aaa AAA QQQ qqq ZzZ 123 éÉ 日 q-a ")
  (let ((regexps '("q+" "a+" "[a-c]+" "[^q ]+" "Q\\(a\\|z\\)" "zzz" "é+" "\\bqq" "\\cj\\|qa"))
        (first (copy-case-table (standard-case-table)))
        (second (copy-case-table (standard-case-table))))
    (set-case-syntax-pair ?A ?q first)
    (set-case-syntax-pair ?Z ?é second)
    (dolist (table (list first second first (standard-case-table)))
      (with-case-table table
        (dotimes (_ 3) (mapc #'par-rxall1-both regexps))
        (save-restriction
          (narrow-to-region 6 20)
          (mapc #'par-rxall1-both regexps))
        (let ((case-fold-search nil))
          (mapc #'par-rxall1-both regexps))
        (dolist (regexp regexps)
          (set-match-data '(1 1))
          (prin1 (list 'case-string regexp (string-match regexp "xx qaQ éZ aaa")
                       (match-data t)))
          (terpri))))))

;; Propertized and unibyte string subjects.
(let ((subjects (list (propertize "foo bar_baz 42 日本" 'face 'bold)
                      (concat "x " (propertize "needle=7" 'face 'bold) " y")
                      (string-to-unibyte "foo bar 42 needle=9")
                      (unibyte-string 97 98 200 201 32 102 111 111)
                      (copy-sequence "aaa日aaaaabaa"))))
  (dotimes (_ 3)
    (dolist (regexp '("foo" "ba+r" "needle=\\([0-9]+\\)" "\\bbar" "\\w+" "[[:word:]]+ "
                      "\\cj" "a+b" "日a*" "\\_<foo\\_>" "[^ ]+\\'"))
      (dolist (subject subjects)
        (dolist (start '(nil 2 -3))
          (set-match-data '(1 1))
          (prin1 (list 'subject regexp (length subject) start
                       (string-match regexp subject start) (match-data t)))
          (terpri))))))

;; Backtracking far past the small stacks, and past GNU's limit.
(dolist (regexp '("\\`\\(a\\|b\\)*c" "\\`\\(?:a\\|b\\)*?c" "\\`\\(a\\|ab\\)+\\'"))
  (dolist (size '(10 30000 200000))
    (let ((subject (make-string size ?a)))
      (with-temp-buffer
        (insert subject)
        (goto-char 1)
        (prin1 (list 'long regexp size
                     (condition-case err
                         (progn (string-match "zz" "a") (and (string-match regexp subject) (match-end 0)))
                       (error (cadr err)))
                     (condition-case err (re-search-forward regexp nil t) (error (cadr err)))
                     (progn (goto-char 1)
                            (condition-case err (looking-at regexp) (error (cadr err))))))
        (terpri)))))

;; `syntax-table' properties which change along the subject, propertized
;; lazily while the match runs, with the variable on and off.
(with-temp-buffer
  (dotimes (_ 200) (insert "foo-bar_baz qux, "))
  (setq-local syntax-propertize-function
              (lambda (start end)
                (goto-char start)
                (while (search-forward "-" end t)
                  (put-text-property (1- (point)) (point) 'syntax-table '(2)))))
  (dolist (lookup '(t nil t))
    (setq-local parse-sexp-lookup-properties lookup)
    (dolist (regexp '("\\(?:\\w+ ?\\)+," "\\<\\w+\\>" "\\bbar" "\\_<[a-z_-]+\\_>" "\\sw+\\s-" "\\W\\w"))
      (dolist (position (list 1 1200 (point-max)))
        (goto-char position)
        (prin1 (list 'prop lookup regexp position (re-search-forward regexp nil t)
                     (progn (goto-char position) (re-search-backward regexp nil t))
                     (progn (goto-char position) (looking-at regexp))))
        (terpri)))
    (remove-text-properties 1 (point-max) '(syntax-table nil))
    (syntax-ppss-flush-cache 1)))

;; A custom case table with back references and the upper and lower classes.
(with-temp-buffer
  (insert "qA aQ AA qq Zz 12 éÉ q")
  (let ((table (copy-case-table (standard-case-table))))
    (set-case-syntax-pair ?A ?q table)
    (with-case-table table
      (dotimes (_ 3)
        (dolist (regexp '("\\(a\\)\\1" "\\(.\\)\\1" "[[:upper:]]+" "[[:lower:]A]+" "[^[:upper:] ]+" "\\([[:upper:]]\\)\\1"))
          (dolist (case-fold-search '(t nil))
            (par-rxall1-both regexp)
            (set-match-data '(1 1))
            (prin1 (list 'canon regexp (string-match regexp (buffer-string)) (match-data t)
                         (progn (goto-char 1) (looking-at regexp))))
            (terpri)))))))

;; Calls the native leaves declined and Lisp answered (none allowed).
;; Worker 5: one case per closed path.
(defun par-rxall1-w5 (tag &rest values) (prin1 (cons tag values)) (terpri))
(dotimes (round 3)
  ;; 1: string searches with syntax programs and syntax-table properties.
  (let ((s (copy-sequence "ab.cd ef.gh 日本.x"))
        (parse-sexp-lookup-properties t))
    (put-text-property 2 3 'syntax-table '(2) s)
    (par-rxall1-w5 'string-prop round (string-match "\\w+" s) (match-data)
                   (string-match "\\_<ef\\b" s) (string-match "\\sw\\s.x" s))
    (let ((char-property-alias-alist '((syntax-table other))))
      (put-text-property 8 9 'other '(2) s)
      (par-rxall1-w5 'string-alias (string-match "\\<ef\\w+" s) (match-data)))
    (let ((default-text-properties '(syntax-table (2))))
      (par-rxall1-w5 'string-default (string-match "\\w+" s) (match-data))))
  ;; 2: a changed and a switched syntax table.
  (with-temp-buffer
    (let ((table (make-syntax-table)))
      (insert "ab-cd ef")
      (dolist (class '("w" "." "_"))
        (set-syntax-table table)
        (modify-syntax-entry ?- class table)
        (goto-char 1)
        (par-rxall1-w5 'table class (re-search-forward "\\w+" nil t) (match-data t)
                       (string-match "\\_<cd" "ab-cd"))
        (set-syntax-table (standard-syntax-table))
        (goto-char 1)
        (par-rxall1-w5 'switched (re-search-forward "\\w+" nil t)))))
  ;; 3: narrowed buffer with syntax properties and overlays.
  (with-temp-buffer
    (insert "xx ab.cd 日本.ef gh")
    (put-text-property 6 7 'syntax-table '(2))
    (put-text-property 12 13 'syntax-table '(2))
    (make-overlay 2 8)
    (let ((parse-sexp-lookup-properties t))
      (dolist (edges '((1 18) (4 16) (5 14)))
        (save-restriction
          (narrow-to-region (car edges) (min (cadr edges) (point-max)))
          (goto-char (point-min))
          (par-rxall1-w5 'narrow edges (re-search-forward "\\w+\\b" nil t) (match-string 0)
                         (re-search-forward "\\_<\\w+" nil t) (match-string 0))
          (goto-char (point-max))
          (par-rxall1-w5 'narrow-back (re-search-backward "\\<\\w" nil t))
          (goto-char (point-min))
          (par-rxall1-w5 'narrow-looking (looking-at "\\w+") (match-data t))))))
  ;; 4: search-spaces-regexp.
  (let ((search-spaces-regexp "[ \t\n]+"))
    (with-temp-buffer
      (insert "a \t b  c a b")
      (goto-char 1)
      (par-rxall1-w5 'spaces (re-search-forward "a b" nil t) (re-search-forward "a b" nil t)
                     (string-match "b c" "a b \n c") (match-data)
                     (string-match "[ ] +" "a   b") (match-data))))
  ;; 5: a custom case table with back references, used from two buffers.
  (let ((table (copy-case-table (standard-case-table))))
    (set-case-syntax-pair ?Q ?Z table)
    (let ((one (generate-new-buffer "one")) (two (generate-new-buffer "two"))
          (case-fold-search t))
      (dolist (b (list one two one two one))
        (with-current-buffer b
          (set-case-table table)
          (erase-buffer)
          (insert "qz xx")
          (goto-char 1)
          (par-rxall1-w5 'canon (re-search-forward "\\(q\\)\\1" nil t) (match-data t))))
      (kill-buffer one)
      (kill-buffer two)))
  ;; 6: looking-at under case folding with a letterless expression.
  (with-temp-buffer
    (insert "12 ((")
    (let ((case-fold-search t))
      (goto-char 1)
      (par-rxall1-w5 'letterless (looking-at "[0-9]+ ((") (match-data t))))
  ;; 7: watched match state.
  (when (boundp 'nlre--last-caps) (ignore))
  (par-rxall1-w5 'state (string-match "b+" "abbb") (match-data))
  ;; 8: back references under repetition and backtracking.
  (par-rxall1-w5 'backref
                 (string-match "\\(?:\\(a\\)\\|b\\)*\\1c" "abac") (match-data)
                 (string-match "\\(a*\\)\\(?:b\\1\\)+$" "aabaabaa") (match-data)))
(add-variable-watcher 'nlre--last-caps #'ignore)
(par-rxall1-w5 'watched (string-match "b+" "abbb") (match-data))
(remove-variable-watcher 'nlre--last-caps #'ignore)

;; 9: first use of an expression: compiled natively by the leaf, also with
;; `search-spaces-regexp' and syntax classes under a changed table.
(with-temp-buffer
  (insert "ab  \t cd ef$g h_i")
  (dolist (spaces '("\\s-+" "[ \t]+" nil))
    (let ((search-spaces-regexp spaces))
      (dolist (re '("ab cd" "b  +c" "d [ ]ef" "ab \\{1,2\\}" "cd ef" "[[:word:]]+ " "\\(e\\) f"))
        (goto-char 1)
        (prin1 (list 'spaces spaces re (re-search-forward re nil t)
                     (string-match re "xx ab  \t cd ef")))
        (terpri))))
  (let ((table (copy-syntax-table (syntax-table))))
    (modify-syntax-entry ?_ "w" table)
    (modify-syntax-entry ?$ "." table)
    (with-syntax-table table
      (dolist (re '("[[:word:]_]\\{3\\}" "[^[:word:]]+" "[[:space:]h]+" "\\w+\\$g"))
        (goto-char 1)
        (prin1 (list 'table re (re-search-forward re nil t) (match-data t)))
        (terpri)))))

(prin1 (list 'lisp-route (if (fboundp 'nelisp--debug-switch) (nelisp--debug-switch 87) 0)))
(terpri)
(prin1 (list 'lisp-compile (if (fboundp 'nelisp--debug-switch) (nelisp--debug-switch 88) 0)))
(terpri)
