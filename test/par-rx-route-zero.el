;;; par-rx-route-zero.el --- sweep of regexp constructs by route -*- lexical-binding: t; -*-

;; One line per construct: (NAME CHECKSUM ROWS LISP-SEARCHES LISP-COMPILES).
;; GNU prints zero counters.  RZ_ONLY=NAME restricts the run to one
;; construct, RZ_D=1 prints every row.

;; The sweep is split so that each test fits the gate's 180 seconds:
;; par-rx-route-zero2, 3 and 4 load this file with their own `rz-part'.
(defvar rz-part 1)
(defvar rz-hash 0)
(defvar rz-rows 0)
(defvar rz-tag nil)
(defvar rz-last '(0 . 0))
(defvar rz-detail (getenv "RZ_D"))

(defun rz-counter (n)
  (if (fboundp 'nelisp--debug-switch) (nelisp--debug-switch n) 0))

(defun rz-note (row)
  (let ((s (prin1-to-string row)) (i 0))
    (while (< i (length s))
      (setq rz-hash (logand (+ (* rz-hash 131) (aref s i)) #xffffff)
            i (1+ i))))
  (setq rz-rows (1+ rz-rows))
  (when (getenv "RZ_C")
    (let ((c87 (rz-counter 87)) (c88 (rz-counter 88)))
      (when (or (> c87 (car rz-last)) (> c88 (cdr rz-last)))
        (prin1 (list 'rose (- c87 (car rz-last)) (- c88 (cdr rz-last)) rz-tag (car row))) (terpri))
      (setq rz-last (cons c87 c88))))
  (when rz-detail (prin1 (cons rz-tag row)) (terpri)))

(defmacro rz-try (tag &rest body)
  `(rz-note (list ,tag (condition-case err
                           (let ((v (progn (set-match-data nil) ,@body)))
                             (list v (and v (match-data t)) (point)))
                         (error (car err))))))

(defconst rz-msubject
  (concat "ab AB_9-x.(\u00e9\u00c9\u65e5\u672c \uff71\u3042\u30a2\u03b1\u0391\tq\"Q\\;\n\n  foo_bar a1 "
          (string #x3fff80 #x3fffff) "zz aaa\n"))

(defconst rz-usubject
  (unibyte-string ?a ?b ?\s ?A ?B ?_ ?9 ?- #x80 #xe9 #xc9 #xff ?\( ?\t ?q ?\" ?Q ?\n ?\n
                  ?\s ?\s ?f ?o ?o ?_ ?b ?a ?r ?\s #xe6 #x97 #xa5 ?z ?z ?\s ?a ?a ?a ?\n))

(defun rz-propertize (s)
  (let ((s (copy-sequence s)))
    (put-text-property 1 3 'syntax-table (string-to-syntax ".") s)
    (put-text-property 7 9 'syntax-table (string-to-syntax "w") s)
    (put-text-property 11 13 'syntax-table (string-to-syntax " ") s)
    s))

(defun rz-strings (re)
  (dolist (s (list (cons 'ms rz-msubject) (cons 'us rz-usubject)
                   (cons 'mp (rz-propertize rz-msubject))))
    (let ((parse-sexp-lookup-properties (eq (car s) 'mp)))
      (dolist (start '(nil 2 11 -7))
        (rz-try (list (car s) 'm start) (string-match re (cdr s) start))
        (rz-try (list (car s) 'p start) (string-match-p re (cdr s) start))))))

(defun rz-search (kind fun re bound noerror count)
  (rz-try (list kind (eq fun 're-search-forward) (if (markerp bound) 'mk bound) noerror count)
          (if count (funcall fun re bound noerror count)
            (funcall fun re bound noerror))))

(defun rz-buffer (re kind)
  (let ((lo (point-min)) (hi (point-max)))
    (dolist (at (list lo (+ lo 2) (+ lo 7) (+ lo 12) (/ (+ lo hi) 2) (- hi 3) hi))
      (goto-char at)
      (rz-try (list kind 'la at) (looking-at re))
      (rz-try (list kind 'lb at) (looking-back re (max lo (- at 6))))
      (rz-try (list kind 'lg at) (looking-back re lo t)))
    (dolist (noerror '(t move))
      (goto-char lo) (rz-search kind 're-search-forward re nil noerror nil)
      (rz-search kind 're-search-forward re nil noerror 2)
      (goto-char hi) (rz-search kind 're-search-backward re nil noerror nil)
      (rz-search kind 're-search-backward re nil noerror 2))
    (dolist (bound (list (+ lo 14) (copy-marker (+ lo 14))))
      (dolist (count '(nil 2 0))
        (goto-char (+ lo 3)) (rz-search kind 're-search-forward re bound t count)
        (goto-char (- hi 3)) (rz-search kind 're-search-backward re bound t count)))
    (goto-char (+ lo 5)) (rz-search kind 're-search-forward re nil t -1)
    (goto-char (- hi 5)) (rz-search kind 're-search-backward re nil t -2)
    (let ((n 0))
      (goto-char lo)
      (while (and (< n 60) (re-search-forward re nil t))
        (rz-note (list kind 'all n (match-data t)))
        (setq n (1+ n))
        (when (= (match-beginning 0) (match-end 0))
          (if (< (point) hi) (forward-char 1) (setq n 60)))))))

(defun rz-buffers (re syntax)
  (dolist (multi '(t nil))
    (with-temp-buffer
      (set-buffer-multibyte multi)
      (set-syntax-table syntax)
      (insert (if multi rz-msubject rz-usubject))
      (put-text-property 2 4 'syntax-table (string-to-syntax "."))
      (put-text-property 8 10 'syntax-table (string-to-syntax "w"))
      (setq-local parse-sexp-lookup-properties t)
      ;; Leave the gap in the middle of the text.
      (goto-char 20) (insert "@") (delete-char -1)
      (rz-buffer re (if multi 'mb 'ub))
      (narrow-to-region 4 (- (point-max) 4))
      (rz-buffer re (if multi 'mn 'un)))))

(defun rz-flush ()
  ;; GNU keeps compiled patterns whose fastmaps were computed with the
  ;; previous tables; push them out before using changed tables.
  (dotimes (i 40) (string-match (format "rz-flush-%d" i) "")))

(defconst rz-copied-case (copy-case-table (standard-case-table)))

(defconst rz-changed-case
  (let ((table (copy-case-table (standard-case-table))))
    (aset table ?Q ?a)
    (aset table ?b ?z)
    (aset table #xc9 ?e)
    (aset table #x30a2 #x3042)
    (set-char-table-extra-slot table 0 nil)
    (set-char-table-extra-slot table 1 nil)
    (set-char-table-extra-slot table 2 nil)
    table))

(defconst rz-changed-syntax
  (let ((table (copy-syntax-table (standard-syntax-table))))
    (modify-syntax-entry ?_ "w" table)
    (modify-syntax-entry ?- " " table)
    (modify-syntax-entry ?a "." table)
    (modify-syntax-entry #xe9 "." table)
    (modify-syntax-entry #x65e5 "_" table)
    (modify-syntax-entry ?q "<" table)
    (modify-syntax-entry ?\; "!" table)
    (modify-syntax-entry ?Q "|" table)
    (modify-syntax-entry ?z "/" table)
    table))

(defun rz-multi (p)
  (if (and (not (multibyte-string-p p)) (not (string-match-p "[^\0-\177]" p)))
      (list p (string-to-multibyte p))
    (list p)))

(defun rz-run (name patterns &optional spaces)
  (let ((only (getenv "RZ_ONLY")))
    (when (or (member only (list nil "")) (equal only (symbol-name name)))
      (setq rz-hash 0 rz-rows 0)
      (let ((c87 (rz-counter 87)) (c88 (rz-counter 88)))
        (dolist (pattern patterns)
          (dolist (re (rz-multi pattern))
            (dolist (env '(std copy case syntax))
              (dolist (fold '(nil t))
                (let ((case-fold-search fold)
                      (search-spaces-regexp spaces)
                      (old (current-case-table))
                      (syntax (if (eq env 'syntax) rz-changed-syntax (standard-syntax-table))))
                  (setq rz-tag (list name re env fold))
                  (unwind-protect
                      (progn
                        (set-case-table (cond ((eq env 'copy) rz-copied-case)
                                              ((eq env 'case) rz-changed-case)
                                              (t old)))
                        (rz-flush)
                        (with-syntax-table syntax (rz-strings re))
                        ;; The buffers have their own case table; GNU would reuse the
                        ;; pattern compiled for the strings' table.
                        (rz-flush)
                        (rz-buffers re syntax))
                    (set-case-table old)))))))
        (prin1 (list name rz-hash rz-rows (- (rz-counter 87) c87) (- (rz-counter 88) c88)))
        (terpri)))))

(defun rz-each (format-string items)
  (mapcar (lambda (x) (format format-string x)) items))

(when (eq rz-part 1)
(rz-run 'literal '("" "a" "ab" "foo_bar" "Q" "q\"Q"))
(rz-run 'wide-literal '("\u00e9" "\u65e5\u672c" "a\u00e9*" "\u30a2" "\u0391+"))
(rz-run 'raw (list (string #x3fff80) (unibyte-string #x80) (unibyte-string #xe9 #xc9)
                   (concat (unibyte-string #xff) "*z") (string #xe6) (concat "[" (unibyte-string #x80) "-" (unibyte-string #xff) "]")
                   (concat "[^" (string #x3fff80) "a]+")))
(rz-run 'any '("." "a.b" ".*" ".+?" "[^z]" "\\(.\\|\n\\)\\{3\\}"))
(rz-run 'sets '("[a-c]+" "[A-Z_]" "[^a-c \n]+" "[]a-]" "[\u00e0-\u00ef]+" "[\u3040-\u30ff]+" "[^\u3040-\u30ffa-z]+" "[Q\u30a2]" "[x]"))
)
(dolist (class (cond ((eq rz-part 1) '("alnum" "alpha" "blank" "cntrl" "digit"))
                     ((eq rz-part 4) '("graph" "lower" "multibyte" "nonascii" "print" "punct"
                                       "space" "unibyte" "upper" "word" "xdigit" "ascii"))))
  (rz-run (intern (concat "class-" class))
          (list (format "[[:%s:]]" class) (format "[[:%s:]]+" class) (format "[^[:%s:]]" class)
                (format "[[:%s:]A\u65e5]+" class) (format "[^[:%s:]q\u00e9]+" class)
                (format "[[:%s:][:digit:]_]" class))))
(when (eq rz-part 2)
(rz-run 'class-mix '("[[:nonascii:]\u65e5]" "[[:multibyte:]\u00e9]" "[[:upper:][:lower:]]+" "[[:lower:]\u0391-\u03a9]+"))
(rz-run 'word '("\\w" "\\W" "\\w+" "\\b" "\\B" "\\<" "\\>" "\\_<" "\\_>" "\\bfoo" "a\\b" "\\<\\w+\\>" "\\_<\\(\\sw\\|\\s_\\)+\\_>"))
(dolist (code (string-to-list " -.w_()'\"$\\/<>@!|"))
  (rz-run (intern (format "syntax-%d" code))
          (list (format "\\s%c" code) (format "\\S%c" code) (format "\\s%c+a?" code))))
)
(when (eq rz-part 3)
(rz-run 'stacked '("a**" "a*+" "a+*b" "a??b" "a*??b" "a+?*b" "a?+" "**a" "^**a" "\\(a\\)**b" "a\\{2\\}*" "a\\{2\\}\\{2\\}" "a*\\{2\\}b" "a\\{0\\}*b" "\\(a\\|b\\)\\{1,2\\}+_" "a\\{1,\\}?b" "[ab]+*_" "\\w??_"))
(rz-run 'category '("\\ca" "\\Ca" "\\cj+" "\\cl" "\\cg" "\\c|" "\\cq" "\\Cq" "\\(\\cq\\|\\sw\\)" "\\cH+\\|\\cK" "\\c!"))
(rz-run 'groups '("\\(a\\)\\(b\\)?" "\\(?:ab\\)+" "\\(?1:a\\)\\|\\(?1:b\\)" "\\(?255:a\\)b" "\\(?2:a\\)\\(b\\)"
                  "\\(\\(a\\|b\\)*\\)c?" "\\(\\)" "\\(a\\)\\(a\\)\\(a\\)\\(a\\)\\(a\\)\\(a\\)\\(a\\)\\(a\\)\\(a\\)\\(a\\)"))
(rz-run 'backref '("\\(a\\)\\1" "\\(.\\)\\1" "\\(\\w+\\) \\1" "\\(\u00e9\\|a\\)\\1*" "\\(A\\)\\1" "\\(q\\)\"\\1"))
(rz-run 'repeat '("a*" "a+" "a?" "a*?" "a+?" "a??" "\\(ab\\)*?b" "a\\{2\\}" "a\\{1,3\\}" "a\\{,2\\}" "a\\{2,\\}" "\\(a\\|b\\)\\{2,3\\}" "[a-z]*?_"))
(rz-run 'anchors '("^" "$" "^a" "a$" "^$" "\\`" "\\'" "\\`a" "z\\'" "\\=" "\\=a" "a\\=" "^\\s-*"))
(rz-run 'empty-alt '("\\|a" "a\\|" "\\(\\|a\\)b" "a\\|\\|b" "\\(?:\\)*"))
(rz-run 'spaces '("a b" "ab A" "foo bar" " +a" "\\(x \\)*" "[ ]a") "[ \t\n]+")
;; Large patterns.  GNU rejects some sizes NeLisp accepts ("Regular
;; expression too big"); only sizes GNU accepts are listed.
(rz-run 'many-groups (mapcar (lambda (n) (apply #'concat (make-list n "\\(a\\)?"))) '(200 230 231 255 256 300)))
;; The compiler parses and generates by recursion.
(rz-run 'deep-groups (mapcar (lambda (c) (concat (apply #'concat (make-list (car c) (cdr c))) "a"
                                                 (apply #'concat (make-list (car c) "\\)"))))
                             '((200 . "\\(") (2000 . "\\(?:"))))
(rz-run 'many-alts (list (mapconcat (lambda (i) (format "w%d" i)) (number-sequence 1 2000) "\\|")))
(rz-run 'wide-sets (mapcar (lambda (n) (concat (apply #'concat (make-list n "[\u0080-\U0010FFFF]?")) "a")) '(1 4 16)))
)
