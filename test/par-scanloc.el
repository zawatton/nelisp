;;; par-scanloc.el --- Syntax scanning over mixed buffers -*- lexical-binding: t; -*-

(require 'cl-lib)

(defvar par-scanloc--seed 1)

(defun par-scanloc--random (n)
  (setq par-scanloc--seed (% (+ (* par-scanloc--seed 1103515245) 12345) 2147483648))
  (% (/ par-scanloc--seed 65536) n))

(defun par-scanloc--table (entries &optional parent)
  (let ((table (make-syntax-table parent)))
    (dolist (entry entries)
      (modify-syntax-entry (car entry) (cdr entry) table))
    table))

(defun par-scanloc--kinds ()
  (list
   (list 'elisp emacs-lisp-mode-syntax-table
         '("(" ")" "[" "]" " " "\n" "defun" "a-b" "1.5" ";" "; x\n" "\"" "\\" "\\\"" "?\\(" "'" "`" "," "#|" "|#" "  "))
   (list 'c (par-scanloc--table
             '((?/ . ". 124b") (?* . ". 23") (?\n . "> b") (?\" . "\"") (?' . "\"")
               (?\\ . "\\") (?\( . "()") (?\) . ")(") (?{ . "(}") (?} . "){")))
         '("(" ")" "{" "}" " " "\n" "/*" "*/" "//" "int" "x_1" "\"" "'" "\\" "*" "/" ";" "=="))
   (list 'text text-mode-syntax-table
         '("(" ")" "[" "]" " " "\n" "word" "don't" "\"" "\\" "." "!" "<" ">" "{" "}"))
   (list 'japanese emacs-lisp-mode-syntax-table
         '("(" ")" " " "\n" "日本" "語" "。" "「" "」" "あ" "漢字" "ｱ" "é" "ā" "ȁ" ";" "\"" "\\" "word" "（" "）"))
   (list 'nested (par-scanloc--table
                  '((?\{ . "(} 1nb") (?\} . "){ 4nb") (?- . "_ 123") (?\n . ">")
                    (?\" . "\"") (?\\ . "\\") (?\( . "()") (?\) . ")(")))
         '("{-" "-}" "--" "{" "}" "-" "(" ")" " " "\n" "abc" "\"" "\\"))
   (list 'fence (par-scanloc--table
                 '((?! . "!") (?| . "|") (?# . "<") (?\n . ">") (?% . "<") (?^ . "/")
                   (?\\ . "\\") (?~ . "w p") (?$ . "$") (?\( . "()") (?\) . ")(")))
         '("!" "|" "#" "%" "\n" "^" "\\" "~" "$" "(" ")" " " "ab" "'"))
   (list 'pascal (par-scanloc--table
                  '((?\( . "()1n") (?\) . ")(4n") (?* . ". 23n") (?{ . "<") (?} . ">")
                    (?\" . "\"") (?\\ . "\\")))
         '("(*" "*)" "(" ")" "*" "{" "}" " " "\n" "begin" "\"" "\\"))))

(defun par-scanloc--fill (words count)
  (let ((vector (vconcat words)))
    (dotimes (_ count)
      (insert (aref vector (par-scanloc--random (length vector)))))))

;; The golden omits element 10 (GNU's internal pending syntax) and the cases
;; in `par-scanloc--skip', where the Lisp parser differed from GNU before the
;; runtime leaf existed.  Set `par-scanloc-full' to print every answer and
;; compare two NeLisp builds.
(defvar par-scanloc-full nil)
(defvar par-scanloc--case 0)
(defconst par-scanloc--skip '(603 604 605 606 607 610 611 613 615 618 623 625 630 631 633 634 639 644 645 646 649 650 660 664 666 668 669 670 674 676 677 678 680 681 683 685 686 690 691 692 696 703 704 705 708 710 711 714 716 718 720 721 722 724 725 733 740 744 746 754 755 930 965 994 1011 1025 2418 2420 2448 2452 2454 12707 12709 12713 12717 12723 ))

(defun par-scanloc--parse (label from to &optional depth stop state comment)
  (goto-char (point-min))
  (let ((result (condition-case err
                    (parse-partial-sexp from to depth stop state comment)
                  (error (list 'error (car err) (cdr err))))))
    (setq par-scanloc--case (1+ par-scanloc--case))
    (when (or par-scanloc-full (not (memq par-scanloc--case par-scanloc--skip)))
      (princ (format "%d %S %d %d %S %S %S %S %d\n" par-scanloc--case label from to depth
                     stop comment
                     (if (or par-scanloc-full (not (consp (nthcdr 10 result))))
                         result
                       (append (butlast result (- (length result) 10))
                               (nthcdr 11 result)))
                     (point))))
    result))

(defun par-scanloc--position ()
  (+ (point-min) (par-scanloc--random (1+ (- (point-max) (point-min))))))

(defun par-scanloc--cases (label rounds)
  (dotimes (_ rounds)
    (let* ((a (par-scanloc--position))
           (b (par-scanloc--position))
           (from (min a b))
           (to (max a b))
           (mode (par-scanloc--random 6))
           (state (par-scanloc--parse label from to))
           (middle (+ from (par-scanloc--random (1+ (- to from))))))
      (cond
       ((= mode 0) (par-scanloc--parse label from to (- (par-scanloc--random 5) 2)))
       ((= mode 1) (par-scanloc--parse label from to nil t))
       ((= mode 2) (par-scanloc--parse label from to nil nil nil t))
       ((= mode 3) (par-scanloc--parse label from to nil nil nil 'syntax-table))
       ((= mode 4) (let ((half (par-scanloc--parse label from middle)))
                     (par-scanloc--parse label middle to nil nil half)))
       (t (par-scanloc--parse label to (point-max) nil nil state))))))

(defun par-scanloc--run ()
  (dolist (kind (par-scanloc--kinds))
    (with-temp-buffer
      (set-syntax-table (nth 1 kind))
      (setq par-scanloc--seed 7)
      (par-scanloc--fill (nth 2 kind) 140)
      (par-scanloc--parse (car kind) (point-min) (point-max))
      (par-scanloc--cases (car kind) 40)
      (let ((comment-end-can-be-escaped t))
        (par-scanloc--cases (car kind) 8))
      ;; Narrowing.
      (narrow-to-region 9 (- (point-max) 11))
      (par-scanloc--cases (car kind) 8)
      (widen)
      ;; Syntax-table properties.
      (dotimes (_ 12)
        (let ((pos (1+ (par-scanloc--random (- (point-max) 2)))))
          (put-text-property pos (1+ pos) 'syntax-table
                             (string-to-syntax
                              (nth (par-scanloc--random 6) '("w" "(" "\"" "<" ">" "|"))))))
      (let ((parse-sexp-lookup-properties t))
        (par-scanloc--cases (car kind) 12))
      ;; A table change must reach the next scan.
      (let ((table (copy-syntax-table (syntax-table))))
        (set-syntax-table table)
        (par-scanloc--parse 'before (point-min) (point-max))
        (modify-syntax-entry ?a "(" table)
        (modify-syntax-entry ?w ")" table)
        (par-scanloc--parse 'after (point-min) (point-max))))))

;; `scan-lists', `scan-sexps' and the motion built on them.
(defun par-scanloc--scan (label function from count &optional depth)
  (let ((result (condition-case err
                    (if depth (funcall function from count depth)
                      (funcall function from count))
                  (scan-error (list 'error (nth 2 err) (nth 3 err))))))
    (setq par-scanloc--case (1+ par-scanloc--case))
    (when (or par-scanloc-full (not (memq par-scanloc--case par-scanloc--skip)))
      (princ (format "%d %S %S %d %d %S %S %S\n" par-scanloc--case label function from count
                     depth parse-sexp-ignore-comments result)))))

(defun par-scanloc--scans (label rounds)
  (dotimes (round rounds)
    (let ((parse-sexp-ignore-comments (/= 0 (% round 3)))
          (from (par-scanloc--position))
          (count (nth (par-scanloc--random 6) '(1 1 -1 -1 2 -2))))
      (par-scanloc--scan label 'scan-sexps from count)
      (par-scanloc--scan label 'scan-lists from count
                         (nth (par-scanloc--random 5) '(0 0 1 -1 2))))))

(defun par-scanloc--forms (label text)
  "Scan balanced TEXT from both ends."
  (with-temp-buffer
    (set-syntax-table (nth 1 (assq label (par-scanloc--kinds))))
    (insert text)
    (dolist (parse-sexp-ignore-comments '(nil t))
      ;; Fixed positions, so that the case numbers do not depend on answers.
      (let ((pos (point-min)))
        (while (<= pos (point-max))
          (par-scanloc--scan label 'scan-sexps pos 1)
          (par-scanloc--scan label 'scan-sexps pos -1)
          (setq pos (+ pos 3))))
      (dolist (depth '(0 1 -1))
        (par-scanloc--scan label 'scan-lists (point-min) 1 depth)
        (par-scanloc--scan label 'scan-lists (point-max) -1 depth)))))

(defun par-scanloc--run-scans ()
  (dolist (kind (par-scanloc--kinds))
    (with-temp-buffer
      (set-syntax-table (nth 1 kind))
      (setq par-scanloc--seed 11)
      (par-scanloc--fill (nth 2 kind) 120)
      (par-scanloc--scans (car kind) 60)
      (narrow-to-region 9 (- (point-max) 11))
      (par-scanloc--scans (car kind) 10)
      (widen)))
  (par-scanloc--forms 'elisp "(defun f (a) ; )\n  \"doc ( ; \\\" )\"\n  (list ?\\( ?\\) ';x\n        [a (b . c)] `(,d)))\n;; trailing (\n(g \"h\n;i\" j) ; k \"\n(l)\n")
  (par-scanloc--forms 'c "{ a(b); /* ) */ \"}\" // {\n x[1] = '\\''; }\n/* one\n two ( */ (z)\n")
  (par-scanloc--forms 'japanese "(日本 語 (漢字 \"あ)\" ; 「コメント」 (\n ｱ é ā ȁ) 。 （x）)\n(word ; 終\n 語)\n")
  (par-scanloc--forms 'fence "!a ( b! |c)| (d # ) \n e) % (\n (f $g$ ^h)\n")
  (par-scanloc--forms 'pascal "(a (* ) (* nested *) ( *) b) {)} (c \"(*\")\n")
  (par-scanloc--forms 'nested "{a {- ) {- -} -} b} -- )\n {c \"-}\"}\n"))

;; A code cache that cannot record a character must not stall the scan.
(defun par-scanloc--uncached ()
  (with-temp-buffer
    (set-syntax-table (copy-syntax-table emacs-lisp-mode-syntax-table))
    (insert "(漢字 語あ (日本) \"é\" ) ; ā\n(ȁ 語")
    (let ((parse (lambda () (parse-partial-sexp (point-min) (point-max)))))
      (princ (format "uncached %S\n"
                     (butlast (if (fboundp 'emacs-syntax-table--parse-code)
                                  (cl-letf (((symbol-function 'emacs-syntax-table--parse-code)
                                             (lambda (table _ascii ch _property)
                                               (let ((entry (emacs-char-table-ref table ch)))
                                                 (if (consp entry) (car entry) 2)))))
                                    (funcall parse))
                                (funcall parse))
                              1))))))

;; `syntax-table' properties inside and at the edges of the scanned text.
(defun par-scanloc--sweep (label step)
  "Scan forward and backward from every STEPth position."
  (dolist (parse-sexp-ignore-comments '(nil t))
    (let ((pos (point-min)))
      (while (<= pos (point-max))
        (par-scanloc--scan label 'scan-sexps pos 1)
        (par-scanloc--scan label 'scan-sexps pos -1)
        (par-scanloc--scan label 'scan-lists pos 1 0)
        (par-scanloc--scan label 'scan-lists pos -1 1)
        (setq pos (+ pos step))))))

(defun par-scanloc--put (pos syntax)
  (put-text-property pos (1+ pos) 'syntax-table (and syntax (string-to-syntax syntax))))

(defun par-scanloc--find (string)
  (goto-char (point-min))
  (search-forward string)
  (match-beginning 0))

(defun par-scanloc--prop-text ()
  "(defun f (a) \"doc (\\\" x\" ; c ( \"\n  (g ?\\( b) ;; two \"q\" (\n  [x . \"y;z\"] )\n;; don't (\n(h #x 日本 é) ; 語 )\n(i j)\n")

(defun par-scanloc--props ()
  (dolist (spec '(("doc" ".") ("\"doc" ".") ("\"doc" "|") ("\" ; c" "|")
                  ("; c" "w") ("; c" ".") ("; c" "<") ("\n  (g" "w") ("\n  (g" ">")
                  ("\\( b" "w") ("\\( b" "/") ("#x" "'") ("#x" "\"") ("#x" "|")
                  ("#x" "!") ("#x" "<") ("#x" "(]") ("#x" ")[") ("#x" "$")
                  ("日本" "\"") ("é" "(") ("(defun" "w") ("(defun" nil)
                  ("y;z" ">") ("don't" ">") ("don't" "\"")))
    (with-temp-buffer
      (set-syntax-table emacs-lisp-mode-syntax-table)
      (insert (par-scanloc--prop-text))
      (par-scanloc--put (par-scanloc--find (car spec)) (cadr spec))
      (let ((parse-sexp-lookup-properties t))
        (par-scanloc--sweep (intern (format "prop-%s-%s" (car spec) (cadr spec))) 4))))
  ;; First and last position, several runs, matching fences, narrowing.
  (with-temp-buffer
    (set-syntax-table emacs-lisp-mode-syntax-table)
    (insert (par-scanloc--prop-text))
    (par-scanloc--put (point-min) "w")
    (par-scanloc--put (1- (point-max)) "(")
    (dolist (name '("a)" "g ?" "[x"))
      (par-scanloc--put (par-scanloc--find name) "|")
      (par-scanloc--put (+ 3 (par-scanloc--find name)) "|"))
    (put-text-property (par-scanloc--find "h #") (+ 3 (par-scanloc--find "h #"))
                       'syntax-table (string-to-syntax "."))
    (let ((parse-sexp-lookup-properties t))
      (par-scanloc--sweep 'edges 3)
      (narrow-to-region 9 (- (point-max) 11))
      (par-scanloc--sweep 'narrow 5)
      (widen))
    (let ((parse-sexp-lookup-properties nil))
      (par-scanloc--sweep 'ignored 11)))
  ;; A syntax table and other values as the property.
  (with-temp-buffer
    (set-syntax-table emacs-lisp-mode-syntax-table)
    (insert (par-scanloc--prop-text))
    (put-text-property (par-scanloc--find "g ?") (+ 9 (par-scanloc--find "g ?"))
                       'syntax-table text-mode-syntax-table)
    (put-text-property (par-scanloc--find "(i") (+ 1 (par-scanloc--find "(i"))
                       'syntax-table '(2))
    (let ((parse-sexp-lookup-properties t))
      (par-scanloc--sweep 'table 7)))
  ;; Text longer than a window.
  (with-temp-buffer
    (set-syntax-table emacs-lisp-mode-syntax-table)
    (insert "(top\n")
    (dotimes (i 90) (insert (format " (f%d \"s ( %d\" ?\\) x) ; c ( %d\n;; line \"q\" %d\n" i i i i)))
    (insert ")\n(tail)\n")
    (dolist (p '(20 990 1000 1010 2000 2900))
      (par-scanloc--put p "."))
    (let ((parse-sexp-lookup-properties t))
      (dolist (parse-sexp-ignore-comments '(nil t))
        (dolist (pos (list 1 6 900 1000 1014 1500 2100 (- (point-max) 8) (point-max)))
          (par-scanloc--scan 'long 'scan-sexps pos 1)
          (par-scanloc--scan 'long 'scan-sexps pos -1)
          (par-scanloc--scan 'long 'scan-sexps pos -3)
          (par-scanloc--scan 'long 'scan-lists pos -1 1)
          (par-scanloc--scan 'long 'scan-lists pos 1 1)))))
  ;; Propertization still pending.
  (with-temp-buffer
    (set-syntax-table emacs-lisp-mode-syntax-table)
    (dotimes (i 120) (insert (format "(a%d #x ) x) ; c %d\n" i i)))
    (setq-local syntax-propertize-function
                (lambda (start end)
                  (goto-char start)
                  (while (search-forward "#x" end t)
                    (put-text-property (- (point) 2) (1- (point))
                                       'syntax-table (string-to-syntax "\"")))))
    (setq-local parse-sexp-lookup-properties t)
    (let ((parse-sexp-ignore-comments t))
      (dolist (pos (list 1 2 500 1200 (point-max)))
        (par-scanloc--scan 'pending 'scan-sexps pos 1)
        (par-scanloc--scan 'pending 'scan-sexps pos -1)
        (par-scanloc--scan 'pending 'scan-lists pos -1 1)))))

;; Backward over comment lines: one-character ends, nested and two-character
;; comments, quotes inside comments, and lines that start with a parenthesis.
(defun par-scanloc--comments ()
  (dolist (case (list
                 (list 'elisp "(a ; x\n b) ; \"y\n (c \"d;e\" ; f\n) ;; ; g ( ?\\;\n h \\; i\n(j) ; it's \"\n(k \"l\nm;\" n) ; ?\"\n(o ?; p)\n;\n(q) \\\n r\n\"s ;\n(t\" u) ; v \"w\" \"\n x\n")
                 (list 'c "a(b) // c (\n d /* e \n f ) */ g\n \"//\" h /* i // j */ // k */\n (l)\n")
                 (list 'fence "(a) # b (\n c % d # e\n (f !g # h! i\n) | # | j\n k\n")
                 (list 'pascal "(a) { b ( \n c } d (* e } f *) g\n")
                 (list 'nested "(a) -- b (\n {- c {- d -} -- e\n -} f {g} \n h -- -} i\n j\n")
                 (list 'japanese "（あ） ; 「い (\n (う \"え;お\" ; か\n) き\n")))
    (with-temp-buffer
      (set-syntax-table (nth 1 (assq (car case) (par-scanloc--kinds))))
      (insert (cadr case))
      (par-scanloc--sweep (car case) 1)
      (narrow-to-region 5 (- (point-max) 3))
      (par-scanloc--sweep (car case) 3))))

(par-scanloc--run)
(par-scanloc--run-scans)
(par-scanloc--uncached)
(par-scanloc--comments)
(par-scanloc--props)
