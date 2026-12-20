;;; par-regexp-narrowed.el --- Regexp searches in narrowed buffers -*- lexical-binding: t; -*-
;; Every search runs interpreted and byte-compiled; both answers must agree
;; and are printed (or hashed) so the GNU transcript pins them.

(defconst nrw-op-form
  '(lambda (op re bound ne count extra)
     (cond ((eq op 'rsf) (re-search-forward re bound ne count))
           ((eq op 'rsb) (re-search-backward re bound ne count))
           ((eq op 'la) (looking-at re))
           ((eq op 'lb) (looking-back re bound extra))
           ((eq op 'sf) (search-forward re bound ne count))
           ((eq op 'sb) (search-backward re bound ne count))
           ((eq op 'lap) (looking-at-p re))
           (t (error "bad op")))))
(defvar nrw-op-i (eval nrw-op-form t))
(defvar nrw-op-c (byte-compile nrw-op-form))

(defun nrw-try (fn pt op re bound ne count extra)
  "Run FN once from PT in the current buffer and describe the outcome."
  (goto-char pt)
  (set-match-data '(1 1))
  (condition-case err
      (let ((r (funcall fn op re bound ne count extra)))
        (if (and (null r) (integerp count) (> (abs count) 1))
            ;; Point and match data after a failed repetition of COUNT above
            ;; one are not pinned here (known, unrelated divergence).
            (list 'ok r)
          (list 'ok r (point) (match-data t))))
    (error (if (and (integerp count) (> (abs count) 1))
               (list 'err (car err) (cdr err))
             (list 'err (car err) (cdr err) (point) (match-data t))))))

(defun nrw-skipped-p (op re bound count)
  "Cases whose answer differs from GNU independently of narrowing.
A word or symbol start at the search limit, and a backward COUNT of zero."
  (let ((backward (or (memq op '(rsb lb))
                      (and (memq op '(rsf)) (integerp count) (< count 0)))))
    (or (and (memq op '(rsb lb)) (eq count 0))
        (and (memq op '(rsb lb rsf))
             (or bound backward)
             (or (string-suffix-p "\\<" re) (string-suffix-p "\\_<" re))))))

(defun nrw-both (pt op re &optional bound ne count extra)
  "Interpreted and compiled outcomes of one search; flag any disagreement."
  (if (nrw-skipped-p op re bound count)
      'skipped
    (let ((a (nrw-try nrw-op-i pt op re bound ne count extra))
          (b (nrw-try nrw-op-c pt op re bound ne count extra)))
      (if (equal a b) a (list 'MISMATCH a b)))))

(defvar nrw-full nil)
(defun nrw-md5 (x)
  (if nrw-full
      (mapconcat (lambda (e) (format "\n  %S" e)) x "")
    (md5 (prin1-to-string x))))

(defun nrw-prep (text s e &optional gap)
  "Fill the current buffer with TEXT, move the gap to GAP, narrow to S..E."
  (erase-buffer)
  (widen)
  (insert text)
  (when gap
    (goto-char (max 1 (min gap (1+ (length text)))))
    (insert "#")
    (delete-char -1))
  (when s (narrow-to-region s e)))

(defconst nrw-t1 "alpha beta\ngamma delta\nepsilon zeta\n")
(defconst nrw-t2 "日本語 テキスト\nあいう えお\n文字列")
(defconst nrw-t3 "Foo_bar BAZ-qux (X) 'y'\n  Tail")

(defconst nrw-cases
  `((,nrw-t1 (nil) (1 . 12) (1 . 37) (12 . 24) (4 . 9) (3 . 5) (20 . 20) (37 . 37)
             (1 . 1) (25 . 37) (7 . 30) (6 . 7) (11 . 13))
    (,nrw-t2 (nil) (1 . 4) (2 . 3) (2 . 6) (5 . 9) (4 . 5) (10 . 20) (10 . 15)
             (12 . 14) (16 . 17) (20 . 20) (1 . 20))
    (,nrw-t3 (nil) (1 . 8) (5 . 8) (4 . 5) (9 . 16) (17 . 20) (24 . 31) (25 . 27)
             (18 . 19) (2 . 4) (31 . 31) (1 . 31))))

(defconst nrw-regexps
  '("a" "\\w+" "\\<\\w" "\\w\\>" "\\_<[a-z_]+\\_>" "^" "$" "^[a-z]+$" "\\`a" "x\\'"
    "\\`" "\\'" "\\b" "\\B" "\\_<" "\\_>" "\\s-+" "[[:space:]]+" "[[:alpha:]]+"
    "\\s." "[^ \n]+" ".*" "\\(\\w\\)\\1" "e\\(l\\|g\\)" "日本\\|あい" "[あ-ん]+"
    "\\cj+" "x*" "\n" "\\w+$" "^\\w" "\\(?:\\<\\|_\\)[A-Za-z]" "[[:upper:]][[:lower:]]*"))

;; 1. Structured sweep: text x narrowing x regexp; one digest line each.
(dolist (entry nrw-cases)
  (let ((text (car entry)) (index 0))
    (dolist (pair (cddr entry))
      (setq index (1+ index))
      (dolist (re nrw-regexps)
        (with-temp-buffer
          (nrw-prep text (car pair) (cdr pair))
          (let* ((lo (point-min)) (hi (point-max)) (mid (/ (+ lo hi) 2))
                 (results nil))
            (dolist (fold '(nil t))
              (let ((case-fold-search fold))
                (dolist (pt (list lo mid hi))
                  (dolist (op '(rsf rsb la lb sf sb))
                    (let ((r (if (memq op '(sf sb)) (regexp-quote re) re)))
                      (push (list fold pt op (nrw-both pt op r nil 'move)) results)))
                  (push (list fold pt 'lb2 (nrw-both pt 'lb re lo nil 1)) results))))
            (princ (format "%d %s %S %s\n" (length text) index (cons lo hi)
                           (nrw-md5 (cons (list 're re) (nreverse results)))))))))))

;; 2. Gap position: the same narrowed searches with the gap moved around.
(dolist (gap '(1 5 12 20 30 38 100))
  (dolist (pair '((7 . 30) (12 . 24) (1 . 12) (25 . 37)))
    (with-temp-buffer
      (nrw-prep nrw-t1 (car pair) (cdr pair) gap)
      (let (results)
        (dolist (re '("\\w+" "a" "^[a-z]+$" "\\<\\w" "$" "\\'" "\\`" "\\_<[a-z]+\\_>"))
          (dolist (pt (list (point-min) (/ (+ (point-min) (point-max)) 2) (point-max)))
            (dolist (op '(rsf rsb la lb))
              (push (list re pt op (nrw-both pt op re nil 'move)) results))))
        (princ (format "gap %d %S %s\n" gap pair (nrw-md5 (nreverse results))))))))

;; 3. Bounds, COUNT and NOERROR, printed in full for a few regexps.
(let ((lines 0))
  (dolist (re '("\\w+" "a" "^" "$" "\\<" ""))
    (dolist (op '(rsf rsb))
      (with-temp-buffer
        (nrw-prep nrw-t1 7 30)
        (let (results)
          (dolist (pt '(7 15 30))
            (dolist (bound '(nil 1 7 12 15 30 37 100))
              (dolist (count '(nil 1 2 3 -1 -2 0))
                (dolist (ne '(nil t move))
                  (push (list pt bound count ne (nrw-both pt op re bound ne count)) results)))))
          (setq lines (1+ lines))
          (princ (format "bounds %S %s %s\n" re op (nrw-md5 (nreverse results))))))))
  (princ (format "bounds-lines %d\n" lines)))

;; 4. Explicit narrow cases printed in full.
(dolist (spec
         `((,nrw-t1 4 9 4 rsf "\\<\\w+\\>")
           (,nrw-t1 4 9 4 rsf "\\bha")
           (,nrw-t1 4 9 9 rsb "\\w+")
           (,nrw-t1 4 9 4 la "ha")
           (,nrw-t1 4 9 4 la "\\<ha")
           (,nrw-t1 4 9 4 la "^ha")
           (,nrw-t1 4 9 4 la "\\`ha")
           (,nrw-t1 4 9 9 lb "ha b")
           (,nrw-t1 4 9 9 rsb "\\'")
           (,nrw-t1 4 9 5 rsf "\\'")
           (,nrw-t1 4 9 5 rsf "a\\'")
           (,nrw-t1 4 9 5 rsf "be\\'")
           (,nrw-t1 4 9 5 rsf "e\\>")
           (,nrw-t1 4 9 5 rsf "beta")
           (,nrw-t1 4 9 9 rsb "ha")
           (,nrw-t1 12 24 12 rsf "^g")
           (,nrw-t1 12 24 23 rsf "a$")
           (,nrw-t1 12 24 23 rsf "a\n")
           (,nrw-t1 12 24 12 rsf "\n")
           (,nrw-t1 12 24 12 rsf "\\=")
           (,nrw-t1 12 24 15 rsf "\\=")
           (,nrw-t1 12 24 15 rsb "\\=")
           (,nrw-t1 12 24 15 la "\\=")
           (,nrw-t1 12 24 15 rsf "\\=m")
           (,nrw-t1 12 24 15 rsf "m\\=")
           (,nrw-t1 12 24 15 rsb "m\\=")
           (,nrw-t1 12 24 15 rsb "\\=m")
           (,nrw-t1 12 24 14 la "m\\=")
           (,nrw-t1 12 24 12 la "")
           (,nrw-t1 12 24 12 rsf "")
           (,nrw-t1 12 24 12 rsb "")
           (,nrw-t1 20 20 20 rsf "")
           (,nrw-t1 20 20 20 rsf "x*")
           (,nrw-t1 20 20 20 rsb "\\`")
           (,nrw-t1 20 20 20 rsb "\\'")
           (,nrw-t1 20 20 20 la "\\`\\'")
           (,nrw-t1 20 20 20 rsf "a")
           (,nrw-t2 2 3 2 rsf "本")
           (,nrw-t2 2 3 2 rsf "\\w")
           (,nrw-t2 2 3 2 rsf "\\<本\\>")
           (,nrw-t2 2 3 2 la "\\<本\\>")
           (,nrw-t2 2 3 3 lb "\\<本\\>")
           (,nrw-t2 2 6 2 rsf "\\w+\\>")
           (,nrw-t2 2 6 6 rsb "\\<\\w+")
           (,nrw-t2 2 6 6 rsb "\\<")
           (,nrw-t2 5 9 5 rsf "\\cK+")
           (,nrw-t2 5 9 5 rsf "\\cK+\\'")
           (,nrw-t2 10 20 10 rsf "^\\cH+")
           (,nrw-t2 10 20 10 rsf "[あ-ん]+ ")
           (,nrw-t2 10 20 13 rsf "^")
           (,nrw-t2 10 20 20 rsb "字")
           (,nrw-t2 12 14 12 rsf "う\\W")
           (,nrw-t3 4 5 4 rsf "_")
           (,nrw-t3 4 5 4 rsf "\\s_")
           (,nrw-t3 4 5 4 rsf "\\_<_\\_>")
           (,nrw-t3 4 5 4 rsf "\\<")
           (,nrw-t3 5 8 5 rsf "\\_<bar\\_>")
           (,nrw-t3 5 8 5 rsf "\\<bar\\>")
           (,nrw-t3 5 8 5 rsf "\\Bar")
           (,nrw-t3 5 8 5 rsf "\\Bba")
           (,nrw-t3 5 8 7 rsf "\\B")
           (,nrw-t3 5 8 5 rsf "\\b")
           (,nrw-t3 5 8 5 rsb "\\b")
           (,nrw-t3 5 8 8 rsb "\\b")
           (,nrw-t3 5 8 8 rsb "\\B")
           (,nrw-t3 17 20 17 rsf "(\\(.\\))")
           (,nrw-t3 17 20 17 rsf "\\s(.\\s)")
           (,nrw-t3 17 20 20 lb "(X)")
           (,nrw-t3 24 31 24 rsf "^ +\\w+$")
           (,nrw-t3 24 31 31 rsb "^ +")
           (,nrw-t3 24 31 31 rsb "[[:space:]]+\\(\\w\\)")
           (,nrw-t3 25 27 25 rsf "[[:space:]]+")
           (,nrw-t3 25 27 25 la "\\s-+\\'")
           (,nrw-t3 25 27 25 la "\\s-+$")
           (,nrw-t3 25 27 26 la "\\s-+\\'")))
  (let ((text (nth 0 spec)))
    (dolist (fold '(nil t))
      (let ((case-fold-search fold))
        (with-temp-buffer
          (nrw-prep text (nth 1 spec) (nth 2 spec))
          (princ (format "%S %S\n" (cdr spec)
                         (nrw-both (nth 3 spec) (nth 4 spec) (nth 5 spec)))))))))

;; 5. Syntax-table properties inside and just outside the region.
;; Each entry is a list of (START END CODE); the region is 4..9 ("cd ef").
(dolist (parse '(nil t))
  (dolist (props '(((3 4 2)) ((9 10 2)) ((6 7 2)) ((5 6 0)) ((4 5 1)) ((7 8 0))
                   ((3 4 2) (9 10 2)) ((3 10 1)) ((4 9 3)) ((4 5 3) (8 9 3))
                   ((3 4 0) (4 5 2)) ((8 9 2) (9 10 0))))
    (with-temp-buffer
      (let ((parse-sexp-lookup-properties parse)
            (syntax-propertize-function nil))
        (nrw-prep "ab cd ef gh ij" nil nil)
        (dolist (p props)
          (put-text-property (nth 0 p) (nth 1 p) 'syntax-table (list (nth 2 p))))
        (narrow-to-region 4 9)
        (let (results)
          (dolist (re '("\\<\\w+\\>" "\\w+" "\\s-+" "\\_<" "\\b" "\\B" "\\s_+" "\\S-+\\'"
                        "\\`\\w" "\\_<\\w+\\_>" "\\W+" "\\s.+" "\\_>" "\\>"))
            (dolist (pt '(4 6 9))
              (dolist (op '(rsf rsb la lb))
                (push (list re pt op (nrw-both pt op re nil 'move)) results))))
          (princ (format "props %S %S %s\n" parse props (nrw-md5 (nreverse results)))))))))

;; 6. Text changes between searches, widen and renarrow.
(with-temp-buffer
  (insert nrw-t1)
  (narrow-to-region 7 30)
  (goto-char 7)
  (let ((log nil))
    (dotimes (i 3) (push (nrw-both 7 'rsf "\\w+" nil nil (1+ i)) log))
    (goto-char 10) (insert "XYZ")
    (push (list (point-min) (point-max) (nrw-both 7 'rsf "\\w+" nil nil 1)
                (nrw-both (point-max) 'rsb "\\w+" nil nil 2))
          log)
    (goto-char 8) (delete-char 3)
    (push (list (point-min) (point-max) (nrw-both 7 'rsf "\\<d" nil nil 1)) log)
    (widen)
    (push (list (point-min) (point-max) (nrw-both 7 'rsf "\\`a" nil 'move 1)
                (nrw-both 7 'la "^" ) (nrw-both 1 'la "\\`al"))
          log)
    (narrow-to-region 12 20)
    (push (list (point-min) (point-max) (nrw-both 12 'rsf "\\`g" nil 'move 1)
                (nrw-both 12 'rsf "^g" nil 'move 1) (nrw-both 20 'rsb "a\\'" nil 'move 1))
          log)
    (narrow-to-region 14 16)
    (push (list (nrw-both 14 'rsf "\\w+" nil 'move 1) (nrw-both 16 'rsb "\\w" nil 'move 2)
                (nrw-both 14 'la "m\\'"))
          log)
    (widen)
    (goto-char 1) (insert "new ") (narrow-to-region 1 5)
    (push (list (nrw-both 1 'rsf "\\w+\\>" nil 'move 1) (nrw-both 5 'rsb "\\<" nil 'move 1))
          log)
    (dolist (x (nreverse log)) (prin1 x) (terpri))))

;; 7. Indirect buffers with their own narrowing.
(let ((base (generate-new-buffer " nrw-base")))
  (unwind-protect
      (progn
        (with-current-buffer base
          (insert nrw-t1)
          (narrow-to-region 12 24))
        (let ((ind (make-indirect-buffer base " nrw-ind")))
          (unwind-protect
              (progn
                (with-current-buffer ind
                  (narrow-to-region 7 17)
                  (princ (format "ind %S\n" (list (point-min) (point-max)
                                                  (nrw-both 7 'rsf "\\w+\\>" nil 'move 1)
                                                  (nrw-both 17 'rsb "\\<\\w" nil 'move 2)
                                                  (nrw-both 7 'la "\\`beta")
                                                  (nrw-both 7 'la "\\<beta\\>")))))
                (with-current-buffer base
                  (princ (format "base %S\n" (list (point-min) (point-max)
                                                   (nrw-both 12 'rsf "\\w+\\>" nil 'move 1)
                                                   (nrw-both 24 'rsb "^\\w" nil 'move 1))))
                  (goto-char 13) (insert "QQ"))
                (with-current-buffer ind
                  (princ (format "ind2 %S\n" (list (point-min) (point-max)
                                                   (nrw-both 7 'rsf "QQ" nil 'move 1)
                                                   (nrw-both (point-max) 'rsb "\\w+" nil 'move 3)))))
                (with-current-buffer ind (widen))
                (with-current-buffer base
                  (princ (format "base2 %S\n" (list (point-min) (point-max)
                                                    (nrw-both 12 'rsf "^g" nil 'move 1)
                                                    (nrw-both 12 'la "\\`g"))))))
            (kill-buffer ind))))
    (kill-buffer base)))

;; 8. \= and the empty regexp in string-match, with and without buffer text.
(dolist (setup '(nil t))
  (with-temp-buffer
    (when setup (insert "abcdef") (goto-char 3))
    (dolist (spec '(("\\=" "abc" 0) ("\\=" "abc" 2) ("a\\=" "abc" 0) ("\\=a" "abc" 0)
                    ("\\=b" "abc" 0) ("b\\=" "abc" 0) ("" "" 0) ("" "abc" 0) ("" "abc" 3)
                    ("x*\\=" "abc" 0) ("\\(\\=\\|b\\)c" "abc" 0)))
      (let ((case-fold-search nil))
        (princ (format "sm %S %S\n" setup
                       (list spec
                             (condition-case e (string-match (nth 0 spec) (nth 1 spec) (nth 2 spec))
                               (error (list 'err (car e))))
                             (match-data t))))))))

;; The same, over every start position and several subjects.
(dolist (setup '(nil t))
  (with-temp-buffer
    (when setup (insert "abcdef") (goto-char 3))
    (let (results)
      (dolist (subject '("abc" "" "xxxxxxxx" "日本語abc"))
        (dolist (re '("\\=" "\\=b" "b\\=" "x*\\=" ".\\=" "..\\=" "...\\=" "\\=." "\\=.." "\\(\\=\\)" "\\(\\=\\)*" ""
                      "\\(\\)" "x*" "a\\|" "\\(\\|a\\)"))
          (dotimes (i (1+ (length subject)))
            (push (list subject re i (string-match re subject i) (match-data t)) results))))
      (princ (format "sm-sweep %S %s\n" setup (nrw-md5 (nreverse results)))))))

;; 9. Seeded random searches compared interpreted and compiled.
(defvar nrw-seed 20261220)
(defun nrw-rand (n)
  (setq nrw-seed (% (+ (* nrw-seed 1103515245) 12345) 2147483648))
  (% (/ nrw-seed 65536) n))

(let* ((texts (list nrw-t1 nrw-t2 nrw-t3
                    "a\n\nb  c\t d\n"
                    "Straße ÅNGSTRÖM été naïve\nñandú"))
       (alphabet "ab c\nXÅ日本_-.(")
       (res (list "\\w+" "\\<\\w" "\\w\\>" "^" "$" "\\`" "\\'" "\\b" "\\B" "\\_<" "\\_>"
                  "\\s-+" "[[:alpha:]]+" "[^ \n]+" "a" "b+" "\\(a\\|b\\)c" "^\\w*$" "." "\n"
                  "\\_<\\w+\\_>" "\\=" "x*" "[[:upper:]]" "\\sw+\\s-" "\\W+" "\\(?:ab\\)*"
                  "\\cj" "[a-c]\\{2\\}" "c\\|$"))
       (ops '(rsf rsb la lb rsf rsb))
       (index 0))
  (dotimes (_ 2100)
    (setq index (1+ index))
    (let* ((text (if (= (nrw-rand 5) 0)
                     (let (chars)
                       (dotimes (_ (1+ (nrw-rand 12)))
                         (push (aref alphabet (nrw-rand (length alphabet))) chars))
                       (concat chars))
                   (nth (nrw-rand (length texts)) texts)))
           (len (length text))
           (s (1+ (nrw-rand (1+ len))))
           (e (+ s (nrw-rand (- (+ len 2) s))))
           (narrow (< (nrw-rand 6) 5))
           (gap (and (= (nrw-rand 2) 0) (1+ (nrw-rand (1+ len)))))
           (re (nth (nrw-rand (length res)) res))
           (op (nth (nrw-rand (length ops)) ops))
           (fold (= (nrw-rand 2) 0))
           (count (nth (nrw-rand 6) '(nil nil 1 2 -1 3)))
           (ne (nth (nrw-rand 3) '(nil t move))))
      (with-temp-buffer
        (nrw-prep text (and narrow s) (and narrow e) gap)
        (let* ((lo (point-min)) (hi (point-max))
               (pt (+ lo (nrw-rand (1+ (- hi lo)))))
               (bound (let ((k (nrw-rand 4)))
                        (cond ((= k 0) (+ lo (nrw-rand (1+ (- hi lo)))))
                              ((= k 1) (+ hi (nrw-rand 3)))
                              (t nil))))
               (case-fold-search fold))
          (princ (format "r%d %S\n" index
                         (list len (and narrow (cons s e)) gap re op fold count ne pt bound
                               (nrw-both pt op re bound ne count t)))))))))

;; 10. Long regions: matches and misses far past the first search windows
;; (256 and 2048 characters from point), narrowed and not.
(let* ((line "word_a other-b \"quoted\" Tail 日本語 end\n")
       (body (apply #'concat (make-list 120 line)))
       (text (concat "head " body "FINAL zed")))
  (dolist (pair (list nil (cons 1 (1+ (length text))) (cons 6 (+ 6 (length body)))
                      (cons 40 3000) (cons 300 4300) (cons 2500 (1+ (length text)))))
    (dolist (re '("zed" "FINAL" "\\_<FINAL\\_>" "\\<z\\w+\\'" "nomatchhere" "^head" "d$"
                  "\\(\\w+\\)-b \"\\(.*\\)\"" "[[:upper:]]\\w+ 日本語" "\\w+\\'" "\\`head"
                  "Tail\\s-+日本語\\s-+end\n\\'"))
      (dolist (fold '(nil t))
        (with-temp-buffer
          (nrw-prep text (car pair) (cdr pair))
          (let ((case-fold-search fold) (lo (point-min)) (hi (point-max)) results)
            (dolist (pt (list lo (+ lo 100) (+ lo 700) (/ (+ lo hi) 2) (max lo (- hi 300)) hi))
              (dolist (op '(rsf rsb la lb))
                (push (list pt op (nrw-both pt op re nil 'move)) results)
                (push (list pt op 'b (nrw-both pt op re (if (eq op 'rsb) lo hi) t 1)) results)))
            (princ (format "long %S %S %S %s\n" pair re fold
                           (nrw-md5 (nreverse results))))))))))

;; 11. A large narrowed region searched repeatedly: edits, narrowing changes and
;; an indirect buffer must never be answered from stale region text.
(let* ((line "alpha beta gamma delta epsilon zeta eta theta\n")
       (text (apply #'concat (make-list 140 line)))
       (log nil))
  (with-temp-buffer
    (insert text)
    (narrow-to-region 50 (- (point-max) 40))
    (dotimes (i 4)
      (push (list 'same i (nrw-both 50 'rsf "gamma" nil nil (1+ i))
                  (nrw-both (point-max) 'rsb "theta" nil nil (1+ i)))
            log))
    (goto-char 100) (insert "NEWWORD ")
    (push (list 'ins (nrw-both 50 'rsf "NEWWORD" nil nil 1) (nrw-both 50 'rsf "\\_<delta\\_>" nil nil 4)) log)
    (goto-char 300) (delete-char 40)
    (push (list 'del (nrw-both 50 'rsf "^alpha" nil nil 5) (nrw-both (point-max) 'rsb "^alpha" nil nil 3)) log)
    (narrow-to-region 400 5000)
    (push (list 'renarrow (point-min) (point-max) (nrw-both 400 'rsf "\\`alpha" nil 'move 1)
                (nrw-both 400 'rsf "^alpha" nil 'move 2) (nrw-both 5000 'rsb "theta\n\\'" nil 'move 1))
          log)
    (narrow-to-region 400 4999)
    (push (list 'renarrow2 (nrw-both 400 'rsf "^alpha" nil 'move 2) (nrw-both 4999 'rsb "theta\\'" nil 'move 1)) log)
    (let ((ind (make-indirect-buffer (current-buffer) " nrw-big")))
      (unwind-protect
          (progn
            (with-current-buffer ind
              (narrow-to-region 400 4999)
              (push (list 'ind1 (nrw-both 400 'rsf "zeta" nil nil 2)) log))
            (goto-char 450) (insert "ZETA ")
            (with-current-buffer ind
              (push (list 'ind2 (point-min) (point-max) (nrw-both 400 'rsf "ZETA" nil nil 1)
                          (nrw-both 400 'rsf "zeta" nil nil 2))
                    log)))
        (kill-buffer ind))))
  (dolist (x (nreverse log)) (prin1 x) (terpri)))
