;;; par-regexp-syntax-span-memo.el --- remembered syntax-property proof -*- lexical-binding: t; -*-
;; Search, change one thing, search again, and print only the search results.
;; Where the memo (`nlre--synmemo-hits') exists, every item must also have been
;; answered through it, and a repeated round over unchanged text must not
;; examine anything again; a failure prints a MEMO- line that GNU never prints.
(defvar psp-res '("\\_<[a-z_]+\\_>" "\\<b[a-z]*" "\\Bt[a-z]*" "\\bk" "\\sw+\\s-" "\\s.+"
                  "[[:word:]]+" "\\_>"))
(defvar psp-dot (string-to-syntax "."))
(defvar psp-word (string-to-syntax "w"))
(defvar psp-sym (string-to-syntax "_"))
(defvar psp-text
  "alpha beta_gamma delta (eps zeta) eta.theta;\niota kappa-lambda mu nu\nxi omicron pi rho sigma\ntau upsilon phi chi psi omega\n")

(defvar psp-line nil)
(defun psp-out (label kind re p result)
  "Collect one search result; `psp-flush' prints the collected line."
  (push (format "%s:%S>%S/%S-%S" kind p result
                (and result (match-beginning 0)) (and result (match-end 0)))
        psp-line)
  (ignore label re))
(defun psp-flush (label re)
  (princ (format "%s %S %s\n" label re (mapconcat #'identity (nreverse psp-line) " ")))
  (setq psp-line nil))

(defun psp-points ()
  (let ((n (point-max)))
    (delete-dups (list 1 (max 1 (/ n 4)) (max 1 (/ n 2)) (max 1 (* 3 (/ n 4))) n))))

(defun psp-round (label &optional res print)
  "Run every search; print one line per regexp when PRINT, return all lines."
  (let ((case-fold-search nil) (parse-sexp-lookup-properties t) (syntax-propertize-function nil)
        (all nil))
    (dolist (re (or res psp-res))
      (dolist (p (psp-points))
        (goto-char p)
        (psp-out label 'f re p (re-search-forward re nil t))
        (goto-char p)
        (psp-out label 'fb re p (re-search-forward re (min (point-max) (+ p 25)) t))
        (goto-char p)
        (psp-out label 'b re p (re-search-backward re nil t))
        (goto-char p)
        (psp-out label 'bb re p (re-search-backward re (max (point-min) (- p 25)) t))
        (goto-char p)
        (psp-out label 'at re p (looking-at re)))
      (push (cons re (reverse psp-line)) all)
      (when print (psp-flush label re))
      (setq psp-line nil))
    (nreverse all)))

(defvar psp-hits0 nil)
(defvar psp-walks0 nil)
(defun psp-begin () (setq psp-hits0 (and (boundp 'nlre--synmemo-hits) nlre--synmemo-hits)))
(defun psp-end (label)
  (when (and psp-hits0 (= psp-hits0 nlre--synmemo-hits))
    (princ (format "MEMO-UNUSED %s\n" label))))
(defun psp-twice (label)
  "Search twice with nothing changed; the second round must not examine text."
  (let ((first (psp-round label nil t))
        (w (and (boundp 'nlre--synmemo-walks) nlre--synmemo-walks)))
    (let ((second (psp-round label)))
      (unless (equal first second) (princ (format "UNSTABLE %s\n" label)))
      (when (and w (/= w nlre--synmemo-walks))
        (princ (format "MEMO-REWALK %s\n" label))))))

(defmacro psp-item (label text &rest body)
  (declare (indent 2))
  `(with-temp-buffer
     (insert ,text)
     (psp-begin)
     (let ((label ,label)) (ignore label) ,@body)
     (unless (equal ,label "live-plist") (psp-end ,label))))

(defun psp-mark (from to value) (put-text-property from to 'syntax-table value))
(defun psp-find (s) (goto-char 1) (search-forward s) (match-beginning 0))

;; Edits before, inside and after a mark.
(psp-item "edit-before" psp-text
  (psp-mark 8 12 psp-word) (psp-mark 30 34 psp-dot)
  (psp-twice "e0")
  (goto-char 1) (insert "zz ") (psp-twice "e1")
  (delete-region 1 4) (psp-twice "e2")
  (goto-char 20) (insert "qq") (psp-twice "e3"))
(psp-item "edit-inside" psp-text
  (psp-mark 6 20 psp-dot) (psp-twice "i0")
  (goto-char 10) (insert "XY") (psp-twice "i1")
  (delete-region 9 13) (psp-twice "i2")
  (goto-char 10) (insert-and-inherit "k") (psp-twice "i3"))
(psp-item "edit-after" psp-text
  (psp-mark 6 20 psp-dot) (psp-twice "a0")
  (goto-char (point-max)) (insert "tail beta\n") (psp-twice "a1")
  (goto-char 30) (insert "k") (psp-twice "a2"))
(psp-item "edit-case" psp-text
  (psp-mark 6 12 psp-dot) (psp-twice "c0")
  (upcase-region 1 6) (psp-twice "c1")
  (subst-char-in-region 1 40 ?a ?b) (psp-twice "c2"))

;; Put, replace and remove a syntax-table key.
(psp-item "put-replace-remove" psp-text
  (psp-twice "p0")
  (psp-mark 8 14 psp-dot) (psp-twice "p1")
  (psp-mark 8 14 psp-word) (psp-twice "p2")
  (psp-mark 8 14 psp-sym) (psp-twice "p3")
  (psp-mark 10 11 psp-dot) (psp-twice "p4")
  (remove-text-properties 8 14 '(syntax-table nil)) (psp-twice "p5")
  (psp-mark 8 14 psp-dot) (psp-twice "p6")
  (set-text-properties 8 14 nil) (psp-twice "p7")
  (add-text-properties 8 14 (list 'syntax-table psp-dot 'face 'bold)) (psp-twice "p8")
  (remove-list-of-text-properties 1 50 '(syntax-table)) (psp-twice "p9")
  (psp-mark 8 14 psp-dot) (set-text-properties 1 (point-max) nil) (psp-twice "p10"))

;; A category symbol supplies the syntax; removing the key above it uncovers it.
(put 'psp-cat 'syntax-table psp-dot)
(psp-item "category" psp-text
  (put-text-property 8 14 'category 'psp-cat) (psp-twice "k0")
  (psp-mark 8 14 psp-word) (psp-twice "k1")
  (remove-text-properties 8 14 '(syntax-table nil)) (psp-twice "k2")
  (psp-mark 9 12 psp-word) (psp-twice "k3")
  (remove-text-properties 1 (point-max) '(syntax-table nil)) (psp-twice "k4")
  (remove-text-properties 1 (point-max) '(category nil)) (psp-twice "k5")
  (psp-mark 8 14 psp-sym) (put-text-property 8 14 'category 'psp-cat) (psp-twice "k6")
  (set-text-properties 8 14 nil) (psp-twice "k7"))

;; Editing the descriptor object itself.
(psp-item "setcar" psp-text
  (let ((d (list 2)))
    (psp-mark 8 14 d) (psp-twice "d0")
    (setcar d 1) (psp-twice "d1")
    (setcar d 3) (psp-twice "d2")
    (setcar d 2) (psp-twice "d3")
    (setcar d 'x) (psp-twice "d4")
    (setcar d 2) (psp-twice "d5")))

;; The category symbol's own plist.
(psp-item "category-symbol" psp-text
  (put 'psp-cat2 'syntax-table psp-word)
  (put-text-property 8 14 'category 'psp-cat2) (psp-twice "s0")
  (put 'psp-cat2 'syntax-table psp-dot) (psp-twice "s1")
  (setplist 'psp-cat2 nil) (psp-twice "s2")
  (setplist 'psp-cat2 (list 'syntax-table psp-dot)) (psp-twice "s3")
  (put 'psp-cat2 'syntax-table (list 1)) (psp-twice "s4")
  (setcar (get 'psp-cat2 'syntax-table) 2) (psp-twice "s5")
  (put 'psp-cat2 'syntax-table nil) (psp-twice "s6"))

;; The syntax table: its entries and its identity.
(psp-item "modify-syntax-entry" psp-text
  (let ((tb (make-syntax-table)))
    (set-syntax-table tb)
    (psp-mark 8 14 psp-word) (psp-twice "m0")
    (modify-syntax-entry ?b "." tb) (psp-twice "m1")
    (modify-syntax-entry ?e "_" tb) (psp-twice "m2")
    (modify-syntax-entry ?b "w" tb) (psp-twice "m3")
    (modify-syntax-entry ?k "w" tb) (psp-twice "m4")
    (set-syntax-table (standard-syntax-table))))
(psp-item "set-syntax-table" psp-text
  (let ((a (make-syntax-table)) (b (make-syntax-table)))
    (modify-syntax-entry ?b "." b) (modify-syntax-entry ?_ "w" b)
    (psp-mark 8 14 psp-word) (psp-mark 20 26 psp-dot)
    (set-syntax-table a) (psp-twice "t0")
    (set-syntax-table b) (psp-twice "t1")
    (set-syntax-table a) (psp-twice "t2")
    (set-syntax-table (standard-syntax-table)) (psp-twice "t3")))

(psp-item "silent" psp-text
  (psp-mark 8 14 psp-word) (psp-twice "q0")
  (with-silent-modifications (psp-mark 8 14 psp-dot)) (psp-twice "q1")
  (with-silent-modifications (remove-text-properties 8 14 '(syntax-table nil))) (psp-twice "q2")
  (with-silent-modifications (psp-mark 30 36 psp-dot)) (psp-twice "q3"))

;; Indirect buffer: the other buffer of the family changes the text and the keys.
(let ((base (generate-new-buffer " psp-base")))
  (with-current-buffer base (insert psp-text))
  (let ((ind (make-indirect-buffer base " psp-ind")))
    (with-current-buffer base
      (psp-begin) (psp-mark 8 14 psp-dot) (psp-twice "n0")
      (with-current-buffer ind (psp-twice "n1"))
      (with-current-buffer ind (psp-mark 20 26 psp-dot))
      (psp-twice "n2")
      (with-current-buffer ind (psp-twice "n3"))
      (with-current-buffer ind (goto-char 5) (insert "ww "))
      (psp-twice "n4")
      (with-current-buffer ind (psp-twice "n5") (remove-text-properties 1 (point-max) '(syntax-table nil)))
      (psp-twice "n6")
      (psp-end "indirect"))
    (kill-buffer ind))
  (kill-buffer base))

;; Narrowing.
(psp-item "narrow" psp-text
  (psp-mark 8 14 psp-dot) (psp-mark 60 66 psp-dot)
  (narrow-to-region 20 100) (psp-twice "w0")
  (psp-mark 30 36 psp-word) (psp-twice "w1")
  (widen) (psp-twice "w2")
  (narrow-to-region 1 50) (psp-twice "w3")
  (remove-text-properties 1 (point-max) '(syntax-table nil)) (psp-twice "w4")
  (widen) (psp-mark 8 14 psp-dot) (psp-twice "w5"))

;; Two buffers searched in turn; a change in one leaves the other alone.
(let ((a (generate-new-buffer " psp-a")) (b (generate-new-buffer " psp-b")))
  (with-current-buffer a (insert psp-text) (psp-mark 8 14 psp-dot))
  (with-current-buffer b (insert psp-text) (psp-mark 20 26 psp-dot) (psp-mark 8 14 psp-word))
  (psp-begin)
  (with-current-buffer a (psp-twice "x0a"))
  (with-current-buffer b (psp-twice "x0b"))
  (with-current-buffer b (psp-mark 30 36 psp-dot))
  (with-current-buffer a (psp-twice "x1a"))
  (with-current-buffer b (psp-twice "x1b"))
  (with-current-buffer a (remove-text-properties 1 (point-max) '(syntax-table nil)))
  (with-current-buffer b (psp-twice "x2b"))
  (with-current-buffer a (psp-twice "x2a"))
  (with-current-buffer a (goto-char 1) (insert "qq "))
  (with-current-buffer b (psp-twice "x3b"))
  (psp-end "two-buffers")
  (kill-buffer a) (kill-buffer b))

;; The search end grows and shrinks across a mark.
(psp-item "ends" psp-text
  (psp-mark 8 14 psp-word) (psp-mark 40 46 psp-dot)
  (let ((case-fold-search nil) (parse-sexp-lookup-properties t) (syntax-propertize-function nil))
    (dolist (re '("\\_<[a-z_]+\\_>" "\\sw+\\s-" "\\<m[a-z]*" "\\_>"))
      (dolist (lim '(5 12 30 39 41 44 47 55 70 90 120 60 45 41 38 20 10 6))
        (goto-char 3)
        (psp-out "ends" 'fwd re lim (re-search-forward re (min lim (point-max)) t))
        (goto-char (point-max))
        (psp-out "ends" 'back re lim (re-search-backward re (min lim (point-max)) t)))
      (psp-flush "ends" re))))

;; Safe text followed by unsafe text, and the reverse.
(psp-item "safe-then-unsafe" psp-text
  (psp-mark 5 15 psp-word) (psp-mark 40 50 psp-dot) (psp-twice "u0")
  (psp-mark 5 15 psp-dot) (psp-mark 40 50 psp-word) (psp-twice "u1")
  (psp-mark 1 (point-max) psp-word) (psp-twice "u2")
  (psp-mark 60 70 psp-sym) (psp-twice "u3"))

;; Undo of text and of property changes.
(psp-item "undo" psp-text
  (buffer-enable-undo)
  (psp-mark 8 14 psp-word) (psp-twice "z0")
  (setq buffer-undo-list nil)
  (psp-mark 8 14 psp-dot) (psp-twice "z1")
  (primitive-undo 1 buffer-undo-list) (setq buffer-undo-list nil) (psp-twice "z2")
  (goto-char 5) (insert "ab ") (psp-twice "z3")
  (primitive-undo 1 buffer-undo-list) (setq buffer-undo-list nil) (psp-twice "z4")
  (remove-text-properties 8 14 '(syntax-table nil)) (psp-twice "z5")
  (primitive-undo 1 buffer-undo-list) (setq buffer-undo-list nil) (psp-twice "z6"))

;; Insertion of text that carries the key.
(psp-item "insert-props" psp-text
  (psp-mark 8 14 psp-word) (psp-twice "j0")
  (goto-char 20) (insert (propertize "foo bar" 'syntax-table psp-dot)) (psp-twice "j1")
  (goto-char 3) (insert-and-inherit "yy") (psp-twice "j2")
  (let ((src (generate-new-buffer " psp-src")))
    (with-current-buffer src (insert "baz qux kk") (psp-mark 2 5 psp-dot))
    (goto-char 30) (insert-buffer-substring src) (psp-twice "j3")
    (kill-buffer src)))

;; Overlays added and removed.
(psp-item "overlay" psp-text
  (psp-mark 8 14 psp-word) (psp-twice "o0")
  (let ((o (make-overlay 20 30)))
    (psp-round "o1" nil t)
    (overlay-put o 'face 'bold) (psp-round "o2" nil t)
    (delete-overlay o))
  (psp-twice "o3"))

;; The live plist of an interval changed behind the buffer's back.  A buffer that
;; handed one out is never remembered, so this item is exempt from the use check.
(psp-item "live-plist" psp-text
  (put-text-property 1 (point-max) 'face 'bold)
  (psp-round "l0" nil t)
  (let ((pl (text-properties-at 10)))
    (plist-put pl 'syntax-table psp-dot))
  (psp-round "l1" nil t)
  (let ((pl (text-properties-at 10)))
    (setcar (cdr (memq 'syntax-table pl)) psp-word))
  (psp-round "l2" nil t)
  (let ((d (list 2)))
    (put-text-property 20 26 'syntax-table d)
    (psp-round "l3" nil t)
    (let ((pl (text-properties-at 22)))
      (setcar (cdr (memq 'syntax-table pl)) psp-dot))
    (psp-round "l4" nil t)))

;; Both ends of the examined text: a mark touching the first position a search can read.
(defvar psp-edge-res '("\\_<abc" "\\<abc" "\\Babc" "\\_>" "\\sw+\\s-"))
(defun psp-edge (label text kinds)
  (with-temp-buffer
    (insert text)
    (let ((case-fold-search nil) (parse-sexp-lookup-properties t) (syntax-propertize-function nil)
          (n (point-max)))
      (dolist (m (number-sequence 1 (1- n)))
        (dolist (v (list psp-dot psp-word psp-sym))
          (set-text-properties 1 n nil)
          (put-text-property m (1+ m) 'syntax-table v)
          (dolist (re psp-edge-res)
            (dolist (p (number-sequence 1 n))
              (when (memq 'fwd kinds)
                (goto-char p)
                (psp-out label 'fwd re (list m p) (re-search-forward re nil t)))
              (when (memq 'at kinds)
                (goto-char p)
                (psp-out label 'at re (list m p) (looking-at re)))
              (when (memq 'back kinds)
                (goto-char p)
                (psp-out label 'back re (list m p) (re-search-backward re nil t)))
              (when (memq 'back-bound kinds)
                (goto-char n)
                (psp-out label 'back-bound re (list m p) (re-search-backward re p t)))
              (when (memq 'looking-back kinds)
                (goto-char p)
                (psp-out label 'looking-back re (list m p) (looking-back re 1))))
            (psp-flush (format "%s %d %S" label m (car v)) re)))))))

(let ((h (and (boundp 'nlre--synmemo-hits) nlre--synmemo-hits)))
  (psp-edge "edge" "ab abc_d" '(fwd at back back-bound looking-back))
  (when (and h (= h nlre--synmemo-hits)) (princ "MEMO-UNUSED edge\n")))

;; A backward search that starts directly after an unsafe span, and one that
;; stops directly before it.
(psp-item "after-unsafe" "abc def ghi jkl mno"
  (psp-mark 5 8 psp-dot)
  (let ((case-fold-search nil) (parse-sexp-lookup-properties t) (syntax-propertize-function nil))
    (dolist (re '("\\_<[a-z]+\\_>" "\\<[a-z]+" "\\b[a-z]" "\\sw+"))
      (dolist (p '(4 5 6 7 8 9 10 12))
        (goto-char p)
        (psp-out "after" 'back re p (re-search-backward re nil t))
        (goto-char p)
        (psp-out "after" 'back3 re p (re-search-backward re (min p 3) t))
        (goto-char p)
        (psp-out "after" 'back8 re p (re-search-backward re (min p 8) t))
        (goto-char p)
        (psp-out "after" 'fwd re p (re-search-forward re (max p 8) t))
        (goto-char p)
        (psp-out "after" 'fwd-end re p (re-search-forward re nil t)))
      (psp-flush "after" re))))

;; Validity of what is remembered.  Every mark below is safe where it is first
;; searched (the word descriptor over letters only); the change then makes it
;; unsafe in a way only one kind of bookkeeping can see, so a stale answer
;; would take the native matcher over text whose syntax differs.
(defvar psp-text2 "alpha beta gamma delta eps zeta eta theta iota kappa\nmu nu xi omicron pi rho\n")
(defmacro psp-valid (label &rest body)
  (declare (indent 1))
  `(psp-item ,label psp-text2
     (psp-mark 1 6 psp-word) (psp-mark 12 17 psp-word) (psp-mark 18 23 psp-word)
     ,@body))
(psp-valid "v-tick"
  (psp-twice "v0")
  (goto-char 26) (insert (propertize "xx" 'syntax-table psp-dot)) (psp-twice "v1")
  (delete-region 26 28) (psp-twice "v2")
  (goto-char 3) (insert-and-inherit "k") (psp-twice "v3"))
(psp-valid "v-table-identity"
  (let ((a (make-syntax-table)) (b (make-syntax-table)))
    (modify-syntax-entry ?a "." b)
    (set-syntax-table a) (psp-twice "w0")
    (set-syntax-table b) (psp-twice "w1")
    (set-syntax-table a) (psp-twice "w2")
    (set-syntax-table (standard-syntax-table))))
(psp-valid "v-table-generation"
  (let ((a (make-syntax-table)))
    (set-syntax-table a) (psp-twice "g0")
    (modify-syntax-entry ?a "." a) (psp-twice "g1")
    (modify-syntax-entry ?a "w" a) (psp-twice "g2")
    (set-syntax-table (standard-syntax-table))))
(psp-valid "v-table-aset"
  (let ((a (make-syntax-table)))
    (set-syntax-table a) (psp-twice "x0")
    (aset a ?l (string-to-syntax ".")) (psp-twice "x1")
    (aset a ?l (string-to-syntax "w")) (psp-twice "x2")
    (set-syntax-table (standard-syntax-table))))
(psp-item "v-descriptor" psp-text2
  (let ((d (list 2)))
    (psp-mark 1 6 d) (psp-mark 12 17 d) (psp-twice "d0")
    (setcar d 1) (psp-twice "d1")
    (setcar d 2) (psp-twice "d2")))
(psp-item "v-category-symbol" psp-text2
  (put 'psp-cat3 'syntax-table psp-word)
  (put-text-property 1 6 'category 'psp-cat3) (put-text-property 12 17 'category 'psp-cat3)
  (psp-twice "c0")
  (put 'psp-cat3 'syntax-table psp-dot) (psp-twice "c1")
  (put 'psp-cat3 'syntax-table psp-word) (psp-twice "c2")
  (setplist 'psp-cat3 (list 'syntax-table psp-sym)) (psp-twice "c3"))
(psp-item "v-category-descriptor" psp-text2
  (let ((d (list 2)))
    (put 'psp-cat4 'syntax-table d)
    (put-text-property 1 6 'category 'psp-cat4) (psp-twice "e0")
    (setcar d 1) (psp-twice "e1")))
(psp-valid "v-writers"
  (psp-twice "r0")
  (psp-mark 12 17 psp-dot) (psp-twice "r1")
  (psp-mark 12 17 psp-word) (psp-twice "r2")
  (add-text-properties 18 23 (list 'syntax-table psp-dot)) (psp-twice "r3")
  (psp-mark 18 23 psp-word) (psp-twice "r4")
  (set-text-properties 1 6 (list 'syntax-table psp-dot)) (psp-twice "r5"))
(put 'psp-cat5 'syntax-table psp-dot)
(psp-valid "v-uncover"
  (put-text-property 1 6 'category 'psp-cat5) (put-text-property 12 17 'category 'psp-cat5)
  (put-text-property 18 23 'category 'psp-cat5)
  (psp-twice "u0")
  (remove-text-properties 1 6 '(syntax-table nil)) (psp-twice "u1")
  (remove-list-of-text-properties 12 17 '(syntax-table)) (psp-twice "u2")
  (psp-mark 1 6 psp-word) (psp-twice "u3")
  (set-text-properties 18 23 (list 'category 'psp-cat5)) (psp-twice "u4"))
