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

;; GNU keeps a compiled pattern, with its fastmap, when a category table
;; changes, so it answers from the old table until the pattern leaves its
;; cache of 20 (regex-emacs.c, analyze_first).  NeLisp uses the current
;; table; 40 other searches make GNU compile again.
(defun par-rxall1-flush ()
  (dotimes (i 40) (string-match (format "zz%d" i) "a")))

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
      (par-rxall1-flush)
      (dotimes (_ 2) (mapc #'par-rxall1-both regexps))
      (modify-category-entry ?b mnemonic table)
      (par-rxall1-flush)
      (mapc #'par-rxall1-both regexps)
      (modify-category-entry ?日 mnemonic table)
      (par-rxall1-flush)
      (mapc #'par-rxall1-both regexps)
      (save-restriction
        (narrow-to-region 3 (- (point-max) 2))
        (dotimes (_ 2) (mapc #'par-rxall1-both regexps)))
      (modify-category-entry ?b mnemonic table t)
      (par-rxall1-flush)
      (modify-category-entry ?日 mnemonic table t)
      (par-rxall1-flush)
      (mapc #'par-rxall1-both regexps)
      (set-category-table (standard-category-table))
      (par-rxall1-flush)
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

;; Case tables other than the standard one.  "zz[z]", not "zzz": see
;; regexp-simple-search-count in known-defects.md.
(with-temp-buffer
  (insert "aaa AAA QQQ qqq ZzZ 123 éÉ 日 q-a ")
  (let ((regexps '("q+" "a+" "[a-c]+" "[^q ]+" "Q\\(a\\|z\\)" "zz[z]" "é+" "\\bqq" "\\cj\\|qa"))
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

;; Buffer searches under a custom case table (program flag of the canonical
;; table), with a back reference and without one.
(with-temp-buffer
  (insert "zz qA Aq qq aa \u00e9\u00c9 xqx ")
  (let ((table (copy-case-table (standard-case-table))))
    (set-case-syntax-pair ?A ?q table)
    (with-case-table table
      (let ((case-fold-search t))
        (dotimes (_ 3)
          (dolist (regexp '("\\(a\\)\\1" "\\(.\\)x\\1" "aa" "a[ x]" "\\_<q+\\_>"))
            (goto-char (point-min))
            (let (hits)
              (while (re-search-forward regexp nil t)
                (push (list (match-beginning 0) (match-end 0)) hits))
              (prin1 (list 'canon-forward regexp hits)))
            (terpri)
            (goto-char (point-max))
            (let (hits)
              (while (re-search-backward regexp nil t)
                (push (list (match-beginning 0) (match-end 0)) hits))
              (prin1 (list 'canon-backward regexp hits)))
            (terpri)))))))

;; Calls the native leaves declined and Lisp answered (none allowed).
;; Worker 5: one case per closed path.
(defun par-rxall1-w5 (tag &rest values) (prin1 (cons tag values)) (terpri))
;; GNU's batch *scratch* is in lisp-interaction-mode, NeLisp's is not.
(set-syntax-table (standard-syntax-table))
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

;; A sample of the regexp literals of the Emacs Lisp sources (every 91st of
;; 18,242), so that the two counters below cover ordinary expressions.
(dolist (regexp '("\0\10[index\0\10]"
                  "\n\\'"
                  "   \\[forms-last-record]:last"
                  " *-I"
                  " *\\(%s+\\.\\)?%s+[?!]? *\\(([^()]*)\\)? +="
                  " *join text*"
                  " *vc-git-prepare-patch*"
                  " [%c]     %s"
                  " as part of outline - rectify? "
                  "\"\\(([a-z0-9-]+)[ \n][^\"]\\{1,80\\}\\)\""
                  "#+call: "
                  "%% -*- latex-run-command: %s -*-\n"
                  "%\\([[:xdigit:]][[:xdigit:]]\\)"
                  "%s- [%s] %s"
                  "&=?"
                  "&U*'"
                  "&g+-"
                  "&u*!"
                  "(+ A2 100\15\2"
                  "* C-p"
                  "***************\n*** "
                  "*Browse Widget*"
                  "*ERT Backtrace*"
                  "*Improper logarithmic unit"
                  "*Modulo factorization not yet implemented"
                  "*Positions*"
                  "*Too many weekend days"
                  "*edebug*"
                  "*markdown-ts-convert errors*"
                  "*vc-bzr : %s*"
                  "+9"
                  "+p"
                  "-*-Courier New-bold-r-*-*-12-*-*-*-c-*-iso8859-1"
                  "--\\(>\\)?"
                  "-adobe-courier-bold-r-normal--*-140-*-*-m-*-iso8859-1"
                  "-schumacher-clean-medium-r-normal--8-*-*-*-c-80-iso8859-1"
                  ".*\\( \\(.+\\)\\)$"
                  ".\\c^"
                  "/\\(.:.*\\)$"
                  "/etc/grid-security/certificates/*.crl.pem"
                  "492892159375*10^(-11) ml"
                  ":\\([0-9]+\\)\\(,\\([0-9]+\\)\\)?\\([ac]\\)\15?$"
                  ";[ \11]*\\(%\\)"
                  "<[ \11\15\n]*"
                  "=?"
                  "?\\N{%s}"
                  "@\\(mixin\\|include\\)"
                  "Abort game? "
                  "BEGIN_\\S-+"
                  "C-u C-c *"
                  "Copy %s to %s? "
                  "E-?"
                  "FIXME?"
                  "First line not a complete sentence.  Add RET here?"
                  "HQqrwlntvfab/T/e*d/z?s"
                  "Image[%s]"
                  "Is this is a macOS 10.0 or later system?"
                  "Last window the `*Apropos*' buffer was displayed in."
                  "No %s buffer; use \\[help-for-help] first"
                  "O+"
                  "Passive mode:? "
                  "Put C++ style \"::\" on one line (scope-operator)"
                  "Sign? "
                  "Teile?"
                  "Undo all commands in folder? "
                  "Visit attachment `%s' in Dired? "
                  "Y*'"
                  "[\n|]"
                  "[ \11\15\n]*[\"']"
                  "[ \11]*<!--"
                  "[ \11]*\\(package\\)\\s-"
                  "[ \n\15\11]"
                  "[%3d]"
                  "['`][a-z][ \11]*"
                  "[, \11\15\n}]"
                  "[-] "
                  "[0-9]+"
                  "[:alpha:]"
                  "[?]"
                  "[Hit return to confirm] "
                  "[[#`]"
                  "[\\\"]"
                  "[^ \11\15\n]"
                  "[^-/0-9]"
                  "[^\\\"]%\\|\n\\|\\'"
                  "[_[:alpha:]]"
                  "[architecture name]"
                  "[execute in %s]:"
                  "[no series]"
                  "[unknown %s]"
                  "\\$\\|\\\\[([]\\|^[ \11]*\\\\begin{[A-Za-z0-9*]+}"
                  "\\(#\\(?:[[:xdigit:]][[:xdigit:]]\\)\\{3,4\\}\\b\\)"
                  "\\(.*\\)\n\\(.*\\)"
                  "\\(:\\([0-9]\\{2\\}\\)\\)?"
                  "\\(?://+\\|/\\*+\\)\\s *"
                  "\\(?:\\s-\\|\n\\)+"
                  "\\(To:\\)\\(..............\\)"
                  "\\([-a-zA-Z]\\)'O"
                  "\\([0-9]\\)`\\([0-9]\\)"
                  "\\([^\11 ]+\\)"
                  "\\(\\(\\(interface\\|virtual\\)\\s-+\\)?\\<class\\>\\)\\|"
                  "\\(\\<begin\\>\\)\\|\\(\\<end\\>\\)\\|\\(\\<if\\>\\)\\|\\(\\<assert\\>\\)"
                  "\\(\\S-+\\)[ \11]*$"
                  "\\(\\b[a-zA-Z0-9`_$]\\|\\]\\)"
                  "\\(^@node\\).*\n"
                  "\\(component[ \11\n\15\f]+\\)?\\(\\w+\\)"
                  "\\(struct\\|union\\|enum\\)\\s "
                  "\\*fontification"
                  "\\.Xdefaults\\'"
                  "\\.\\(bat\\|cmd\\)\\'"
                  "\\.dtd\\'"
                  "\\.l\\'"
                  "\\.s\\(v\\|iv\\|ieve\\)\\'"
                  "\\.xls"
                  "\\<dnl\\>"
                  "\\<table-with-cache-buffer\\>"
                  "\\?[-imsx]+[:)]"
                  "\\SEG"
                  "\\[\\(%s\\)\\]"
                  "\\[quit-window] to quit; \\[describe-mode] for help"
                  "\\\\[][]\\|"
                  "\\\\`{i}"
                  "\\_<.*\\_>"
                  "\\`\n"
                  "\\`--\\(resign\\|addsign\\)\\'"
                  "\\`/tmp/Re\\|/draft\\'"
                  "\\`M-x "
                  "\\`[.]?#\\|\\`[.][.]?\\'"
                  "\\`\\([0-9]+\\) \\(.*\\)"
                  "\\`\\*Finder.*\\*\\'"
                  "\\`calc-."
                  "\\`mouse-1': go to beginning\n"
                  "\\`x86_64"
                  "\\backsimeq"
                  "\\bis[^_]"
                  "\\cite[][]{%l}"
                  "\\glossary{*}"
                  "\\s-"
                  "\\s-+\\([^ =\n\15]+\\)="
                  "\\sh"
                  "\\supsetneqq"
                  "\\|=>"
                  "\\|^Output written on .*"
                  "^\15*200"
                  "^ *\\|%s"
                  "^#[ \11]*\\(?:import\\|include\\)[ \11]*\\(<[^>\"\n]*>?\\)"
                  "^([a-z]+   [A-Z]*"
                  "^-]:?;}=*/%&|,<>!@+"
                  "^200 \\(PORT\\|Port\\) \\|^331 \\|^150 \\|^350 \\|^[0-9]+ bytes \\|"
                  "^====\\(.?\\)\15?$"
                  "^CLIENTINFO\\(\\s-*\\|\\s-+.*\\)$"
                  "^Message-ID:"
                  "^W: "
                  "^[ \11]*#\\+end_comment"
                  "^[-+]?[0-9]+$"
                  "^[A-Z]"
                  "^[^:]+:"
                  "^\\(% \\|\\)"
                  "^\\([^\n\15]*\\)\\s-*="
                  "^\\(\\*\\*\\)+ "
                  "^\\*+[ \11]+\\(%s\\)\\(?:[ \11]\\|$\\)"
                  "^\\\\[sb][a-z]*{.*}\\s-*$\\|"
                  "^\\s-*\\(?:\\w-?\\)+:\\(\\s-*\\).*;"
                  "^\\s-*attribute\\s-+\\w+\\s-+of\\s-+\\(\\w+\\(,\\s-*\\w+\\)*\\)\\s-*:"
                  "^_l"
                  "^dumb"
                  "^mips-[^-]*-osf1"
                  "^w"
                  "a?`"
                  "by\\|with\\|that\\|its"
                  "csh$\\|csh.exe$"
                  "else\\b\\([^_]\\|\\'\\)"
                  "footnotes?"
                  "highlights\\.scm\\'"
                  "ipconfig\\'"
                  "ln+1"
                  "o`?"
                  "r?bash2?"
                  "smbclient [%s\\%s]"
                  "type \\[vc-next-action] to merge in changes"
                  "w+-"
                  "{.+?}"
                  "}\\|\\<\\(if\\|else\\)\\>"
                  ))
  (dolist (case-fold-search '(nil t))
    (prin1 (list 'corpus regexp
                 (condition-case err
                     (list (string-match regexp "(defun foo (a b) \"Doc.\" 12 #x1F) ;; x\n")
                           (with-temp-buffer
                             (insert "(defun foo (a b) 12)\n;; see `bar' http://x.y/z\n")
                             (goto-char (point-min))
                             (re-search-forward regexp nil t)))
                   (error (car err)))))
    (terpri)))

(prin1 (list 'lisp-route (if (fboundp 'nelisp--debug-switch) (nelisp--debug-switch 87) 0)))
(terpri)
(prin1 (list 'lisp-compile (if (fboundp 'nelisp--debug-switch) (nelisp--debug-switch 88) 0)))
(terpri)
