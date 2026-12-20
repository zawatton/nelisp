;;; par-regexp-point-anchor.el --- \= and the empty regexp -*- lexical-binding: t; -*-
;; In string-match GNU's \= never matches; in a buffer it holds at point.

(defconst pa-form
  '(lambda (op re bound ne)
     (cond ((eq op 'rsf) (re-search-forward re bound ne))
           ((eq op 'rsb) (re-search-backward re bound ne))
           ((eq op 'la) (looking-at re))
           (t (error "bad op")))))
(defvar pa-i (eval pa-form t))
(defvar pa-c (byte-compile pa-form))

(defun pa-try (fn pt op re bound ne)
  (goto-char pt)
  (set-match-data '(1 1))
  (condition-case err
      (let ((r (funcall fn op re bound ne)))
        (list r (point) (match-data t)))
    (error (list 'err (car err) (point) (match-data t)))))

(defun pa-both (pt op re &optional bound ne)
  (let ((a (pa-try pa-i pt op re bound ne)) (b (pa-try pa-c pt op re bound ne)))
    (if (equal a b) a (list 'MISMATCH a b))))

(defconst pa-regexps
  '("\\=" "\\=a" "a\\=" "\\=\\s *[\n]" "\\(\\=\\|[^\\]\\)[\n]" "\\(\\=\\|\\(\\=\\|[^\\]\\)[\n]\\)\\s *#\\s *\\w+"
    "\\(\\=\\|b\\)c" "[;{=,@]\\|\\(\\=\\|[^:]\\):\\([^:]\\|\\'\\)" "\\(\\_<\\|\\=\\)\\_<\\(if\\|else\\)\\_>"
    "\\=\\(x\\)*" "\\(?:\\=a\\)*b" "\\(\\=a\\)+" "a*\\=" "x\\|\\=" "\\=\\'" "\\=$" "^\\=" "\\<\\=\\w"
    "\\(\\=\\)\\1" "[\\=]" "\\\\="))

(defconst pa-texts
  (list "#if A\n  #define X 1\n#else\n#endif\n x: y::z; {a=b}\n"
        "abc\n\n  # if B\n#error \"x\\\ncont\"\nb c\\\n\\=a\n"
        "日本 else if\n else\n\\\n:: :\n"))

(dolist (text pa-texts)
  (dolist (narrow '(nil half inner tiny))
    (dolist (re pa-regexps)
      (with-temp-buffer
        (insert text)
        (let* ((len (length text))
               (range (pcase narrow
                        ('half (cons (/ len 3) (- len 2)))
                        ('inner (cons 4 (- len 5)))
                        ('tiny (cons (/ len 2) (+ (/ len 2) 2)))))
               results)
          (when range (narrow-to-region (car range) (cdr range)))
          (dolist (fold '(nil t))
            (let ((case-fold-search fold))
              (dolist (pt (list (point-min) (/ (+ (point-min) (point-max)) 2) (point-max)
                                (min (point-max) (1+ (point-min)))))
                (dolist (op '(rsf rsb la))
                  (dolist (bound (if (eq op 'rsf)
                                     (list nil (point-min) pt (+ pt 1) (+ pt 3) (point-max))
                                   '(nil)))
                    (dolist (ne '(nil t move))
                      (when (or (not (eq op 'rsf)) (null bound) (>= bound pt))
                        (push (list fold pt op bound ne (pa-both pt op re bound ne))
                              results))))))))
          (princ (format "%d %S %S %s\n" (length text) narrow re
                         (md5 (prin1-to-string (nreverse results))))))))))

;; A regexp that can match both at point and later: leftmost wins, point first.
(with-temp-buffer
  (insert "ab\ncd\nef")
  (dolist (spec '((1 "\\(\\=\\|c\\)d?") (4 "\\(\\=\\|c\\)d?") (3 "\\(\\=\\|[ce]\\)") (4 "\\(\\=\\|e\\)f?")
                  (1 "\\=\\|b") (2 "\\=\\|b") (2 "b\\|\\=") (9 "\\(\\=\\|f\\)") (8 "\\(\\=\\|f\\)")))
    (let ((case-fold-search nil))
      (prin1 (list spec (pa-both (car spec) 'rsf (cadr spec) nil 'move)
                   (pa-both (car spec) 'rsf (cadr spec) (min 9 (+ (car spec) 1)) t)
                   (pa-both (car spec) 'la (cadr spec))))
      (terpri))))

;; Match data and a COUNT of two with \=.
(with-temp-buffer
  (insert "xx yy zz")
  (dolist (count '(1 2 3))
    (goto-char 1)
    (prin1 (list count (condition-case nil (re-search-forward "\\(\\=\\|\\s-\\)\\w+" nil t count) (error 'err))
                 (point) (match-data t)))
    (terpri)))

;; string-match: \= never matches; the empty regexp matches at START.
(dolist (setup '(nil t))
  (with-temp-buffer
    (when setup (insert "abcdef") (goto-char 3))
    (dolist (spec '(("\\=" "abc" 0) ("\\=" "abc" 2) ("a\\=" "abc" 0) ("\\=a" "abc" 0)
                    ("\\(\\=\\|b\\)c" "abc" 0) ("" "" nil) ("" "abc" nil) ("" "abc" 2)
                    ("" "abc" 3) ("" "abc" -1) ("" "日本" 1) ("" "abc" 4) ("" "abc" -4)))
      (set-match-data nil)
      (princ (format "sm %S %S\n" setup
                     (list spec
                           (condition-case e (apply #'string-match spec) (error (list 'err (car e))))
                           (match-data t)
                           (condition-case e (apply #'string-match-p spec) (error (list 'err (car e))))))))
    (let ((inhibit-changing-match-data t))
      (set-match-data '(7 8))
      (princ (format "inhibit %S\n" (list (string-match "" "abc" 1) (match-data t)))))))

;; Many positions: the same regexp must give point-relative answers each time.
(with-temp-buffer
  (insert "one\n  two\nthree\n   four\n")
  (let (acc (re "\\(\\=\\|[^\\]\\)[\n]\\s *\\w+"))
    (dotimes (pt (1+ (buffer-size)))
      (push (list (1+ pt) (pa-both (1+ pt) 'rsf re nil t) (pa-both (1+ pt) 'la re)) acc))
    (princ (format "walk %s\n" (md5 (prin1-to-string (nreverse acc)))))))
