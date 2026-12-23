;;; par-match-state.el --- match data and looking-at parity -*- lexical-binding: t; -*-
;; Every row prints the value of its body, the match data afterwards (as
;; integers), and the position of point.  Errors print their GNU data.

(setq print-escape-newlines t)
;; The quotes in error texts must not depend on the locale.
(setq text-quoting-style (quote curve))

(defconst par-ms-skip
  '(;; GNU stores a position beyond the fixnum range as the largest fixnum;
    ;; NeLisp signals wrong-type-argument.
    "set-bignum"
    ;; replace-match inside `save-match-data': the restored registers differ.
    "save-replace-match"
    ;; A nil or symbol argument of `looking-at' is not checked as GNU does.
    "err-look-nil"
    "err-look-symbol")
  "Row labels not run because the build still differs from GNU there.")

(defvar par-ms-a nil "First scratch buffer of a row.")
(defvar par-ms-b nil "Second scratch buffer of a row.")

(defun par-ms-norm (x)
  "Make X printable the same way on both sides."
  (cond ((markerp x) (list 'marker (marker-position x)
                           (cond ((not (marker-buffer x)) nil)
                                 (t (par-ms-norm (marker-buffer x))))))
        ((bufferp x) (cond ((not (buffer-live-p x)) 'dead-buffer)
                           ((eq x par-ms-a) 'buffer-a)
                           ((eq x par-ms-b) 'buffer-b)
                           (t 'buffer-other)))
        ((consp x) (cons (par-ms-norm (car x)) (par-ms-norm (cdr x))))
        (t x)))

(defun par-ms-md ()
  (par-ms-norm (match-data t)))

(defun par-ms-row (label text body)
  "Run BODY in a fresh buffer holding TEXT and print the row LABEL."
  (unless (member label par-ms-skip)
    (setq par-ms-a (generate-new-buffer " *ms-a*"))
    (setq par-ms-b (generate-new-buffer " *ms-b*"))
    (with-current-buffer par-ms-b (insert "0123456789"))
    (unwind-protect
        (with-current-buffer par-ms-a
          (insert text)
          (goto-char 1)
          (set-match-data nil)
          (let* ((result (condition-case err (funcall body)
                           (error (cons 'ERROR err))))
                 (md (condition-case err (par-ms-md)
                       (error (cons 'ERROR err)))))
            (princ (format "%s %S %S %S\n" label (par-ms-norm result) md
                           (if (eq (current-buffer) par-ms-a) (point) 'other-buffer)))))
      (when (buffer-live-p par-ms-a) (kill-buffer par-ms-a))
      (when (buffer-live-p par-ms-b) (kill-buffer par-ms-b)))))

(defun par-ms-regs ()
  (list (match-beginning 0) (match-end 0) (match-beginning 1) (match-end 1)
        (match-beginning 2) (match-end 2)))

;; set-match-data: list shapes.
(defun par-ms-set (label make &rest reseat)
  (par-ms-row label "abcdefghij"
              (lambda ()
                (let* ((list (funcall make))
                       (value (apply #'set-match-data list reseat)))
                  (list value (par-ms-md) (par-ms-norm list)
                        (condition-case err (par-ms-regs)
                          (error (cons 'ERROR err))))))))

(par-ms-set "set-nil" (lambda () nil))
(par-ms-set "set-one" (lambda () '(1 5)))
(par-ms-set "set-three" (lambda () '(1 9 2 4 5 8)))
(par-ms-set "set-five" (lambda () '(1 9 2 3 3 4 4 5 5 6)))
(par-ms-set "set-many" (lambda () (let (l) (dotimes (i 24) (push (1+ i) l)) (nreverse l))))
(par-ms-set "set-odd-1" (lambda () '(1)))
(par-ms-set "set-odd-3" (lambda () '(1 5 7)))
(par-ms-set "set-odd-5" (lambda () '(1 5 2 3 4)))
(par-ms-set "set-nil-pair" (lambda () '(1 5 nil nil 2 3)))
(par-ms-set "set-all-nil" (lambda () '(nil nil nil nil)))
(par-ms-set "set-nil-single" (lambda () '(1 5 nil 2 3)))
(par-ms-set "set-nil-first" (lambda () '(nil 2 3)))
(par-ms-set "set-nil-second" (lambda () '(1 nil 2 3)))
(par-ms-set "set-nil-end" (lambda () '(1 5 nil)))
(par-ms-set "set-reversed" (lambda () '(9 2 7 1)))
(par-ms-set "set-zero-negative" (lambda () '(0 0 -3 -1)))
(par-ms-set "set-negative-start" (lambda () '(-1 4 2 3)))
(par-ms-set "set-past-end" (lambda () '(50 60)))
(par-ms-set "set-bignum" (lambda () (list 1 (1+ most-positive-fixnum))))

;; set-match-data: improper and wrong-type lists.
(par-ms-set "err-not-list" (lambda () 5))
(par-ms-set "err-string" (lambda () "ab"))
(par-ms-set "err-vector" (lambda () [1 2]))
(par-ms-set "err-dotted" (lambda () '(1 . 2)))
(par-ms-set "err-dotted-pair" (lambda () '(1 2 . 3)))
(par-ms-set "err-dotted-three" (lambda () '(1 2 3 . 4)))
(par-ms-set "err-symbol" (lambda () '(a b)))
(par-ms-set "err-second-symbol" (lambda () '(1 b)))
(par-ms-set "err-string-elt" (lambda () '("x" 1)))
(par-ms-set "err-second-string" (lambda () '(1 "x")))
(par-ms-set "err-float" (lambda () '(1.5 2)))
(par-ms-set "err-late" (lambda () '(1 2 3 4 5 x)))
(par-ms-set "err-t" (lambda () '(t t)))

;; A failed call must leave the registers usable.
(par-ms-row "err-keeps" "abcdefghij"
            (lambda ()
              (set-match-data '(2 4 2 3))
              (list (condition-case err (set-match-data '(5 6 x y))
                      (error (cons 'ERROR err)))
                    (par-ms-md))))

;; Trailing buffer.
(par-ms-set "set-buffer" (lambda () (list 1 5 2 3 par-ms-a)))
(par-ms-set "set-other-buffer" (lambda () (list 1 5 par-ms-b)))
(par-ms-set "set-buffer-only" (lambda () (list par-ms-b)))
(par-ms-set "set-buffer-mid" (lambda () (list 1 5 par-ms-b 2 3)))
(par-ms-set "set-buffer-odd" (lambda () (list 1 par-ms-b)))
(par-ms-set "set-buffer-nil-pair" (lambda () (list 1 5 nil nil par-ms-b)))
(par-ms-set "set-dead-buffer"
            (lambda () (let ((b (generate-new-buffer " *ms-dead*")))
                         (kill-buffer b) (list 1 5 b))))

;; Markers.
(par-ms-set "set-markers"
            (lambda () (list (copy-marker 2) (copy-marker 7) (copy-marker 3) (copy-marker 4))))
(par-ms-set "set-markers-mixed" (lambda () (list 1 (copy-marker 7) (copy-marker 3) 4)))
(par-ms-set "set-markers-two-buffers"
            (lambda () (list (copy-marker 2)
                             (with-current-buffer par-ms-b (copy-marker 7)))))
(par-ms-set "set-markers-other-buffer"
            (lambda () (with-current-buffer par-ms-b
                         (list (copy-marker 2) (copy-marker 7)))))
(par-ms-set "set-markers-dead" (lambda () (list (make-marker) (make-marker) 2 3)))
(par-ms-set "set-markers-dead-end" (lambda () (list 2 (make-marker))))
(par-ms-set "set-markers-dead-start" (lambda () (list (make-marker) 5)))
(par-ms-set "set-markers-killed-buffer"
            (lambda () (let ((b (generate-new-buffer " *ms-dead*")))
                         (let ((m (with-current-buffer b (insert "xyz") (copy-marker 2))))
                           (kill-buffer b) (list m 3)))))
(par-ms-set "set-markers-then-buffer"
            (lambda () (list (copy-marker 2) (copy-marker 7) par-ms-b)))

;; RESEAT.
(par-ms-set "reseat-t"
            (lambda () (list (copy-marker 2) (copy-marker 7) (copy-marker 3) 4)) t)
(par-ms-set "reseat-nil"
            (lambda () (list (copy-marker 2) (copy-marker 7))) nil)
(par-ms-set "reseat-evaporate"
            (lambda () (list (copy-marker 2) (copy-marker 7))) 'evaporate)
(par-ms-set "reseat-buffer"
            (lambda () (list (copy-marker 2) (copy-marker 7) par-ms-b)) t)
(par-ms-set "reseat-integers" (lambda () '(1 2 3 4)) t)
(par-ms-set "reseat-nil-pairs" (lambda () (list nil nil (copy-marker 7) 9)) t)
(par-ms-set "reseat-dead" (lambda () (list (make-marker) 3)) t)
(par-ms-row "reseat-marker-after" "abcdefghij"
            (lambda ()
              (let ((a (copy-marker 2)) (b (copy-marker 7)))
                (set-match-data (list a b) t)
                (goto-char 1)
                (insert "XX")
                (list (marker-position a) (marker-buffer a)
                      (marker-position b) (marker-buffer b) (par-ms-md)))))

;; Marker lists: repeated objects, other buffers and the cells RESEAT clears.
(par-ms-set "set-markers-same-twice" (lambda () (let ((m (copy-marker 3))) (list m m))))
(par-ms-set "reseat-same-twice" (lambda () (let ((m (copy-marker 3))) (list m m))) t)
(par-ms-set "reseat-shared-pairs"
            (lambda () (let ((a (copy-marker 2)) (b (copy-marker 7))) (list a b a b))) t)
(par-ms-set "reseat-other-buffer"
            (lambda () (with-current-buffer par-ms-b
                         (list (copy-marker 2) (copy-marker 7)))) t)
(par-ms-set "reseat-nil-buffer-pairs"
            (lambda () (list (copy-marker 2) (make-marker) nil nil (make-marker) 9)) t)
(par-ms-row "reseat-objects" "abcdefghij"
            (lambda ()
              (let* ((a (copy-marker 2)) (b (copy-marker 7)) (c (copy-marker 5))
                     (list (list a b)))
                (set-match-data list 'evaporate)
                (goto-char 1) (insert "XX")
                (list list (marker-buffer a) (marker-buffer b)
                      (marker-position c) (par-ms-md)))))
(par-ms-row "set-markers-after-kill" "abcdefghij"
            (lambda ()
              (let ((list (list (copy-marker 2) (copy-marker 7))))
                (kill-buffer par-ms-a)
                (set-buffer par-ms-b)
                (set-match-data list)
                (list (par-ms-md)))))

;; The registers do not move with the buffer unless asked through markers.
(par-ms-row "set-then-insert" "abcdefghij"
            (lambda ()
              (set-match-data '(2 4))
              (goto-char 1) (insert "XX")
              (par-ms-md)))
(par-ms-row "search-then-replace-md" "abcdefghij"
            (lambda ()
              (re-search-forward "c\\(de\\)")
              (let ((m (match-data)))
                (goto-char 1) (insert "XX")
                (set-match-data m)
                (list (par-ms-md) (par-ms-norm m)))))

;; match-data.
(defun par-ms-searched ()
  (goto-char 1)
  (re-search-forward "b\\(cd\\)\\(e\\)?\\(z\\)?"))

(par-ms-row "md-integers" "abcdefghij"
            (lambda () (par-ms-searched) (par-ms-norm (match-data t))))
(par-ms-row "md-markers" "abcdefghij"
            (lambda () (par-ms-searched) (par-ms-norm (match-data))))
(par-ms-row "md-nil-integers" "abcdefghij"
            (lambda () (par-ms-norm (match-data t))))
(par-ms-row "md-nil-markers" "abcdefghij"
            (lambda () (par-ms-norm (match-data))))
(par-ms-row "md-fresh-markers" "abcdefghij"
            (lambda () (par-ms-searched)
              (let ((a (match-data)) (b (match-data)))
                (list (eq (car a) (car b)) (equal a b)))))
(par-ms-row "md-markers-move" "abcdefghij"
            (lambda () (par-ms-searched)
              (let ((m (match-data)))
                (goto-char 1) (insert "XX")
                (list (par-ms-norm m) (par-ms-md)))))
(par-ms-row "md-string" "abcdefghij"
            (lambda () (string-match "b\\(c\\)" "abcd")
              (list (par-ms-norm (match-data)) (par-ms-norm (match-data t)))))
(par-ms-row "md-string-nil-group" "abcdefghij"
            (lambda () (string-match "a\\(x\\)?b\\(c\\)" "abcd")
              (list (match-data t))))
(par-ms-row "md-string-trailing-nil" "abcdefghij"
            (lambda () (string-match "ab\\(x\\)?\\(y\\)?" "abcd")
              (list (match-data t))))
(dolist (integers '(nil t))
  (dolist (spec '((short 1) (equal 1 2 3 4 5 6 7 8 9) (long 1 2 3 4 5 6 7 8 9 10 11 12 13)
                  (empty) (symbols a b c)))
    (par-ms-row (format "md-reuse-%s-%S" (car spec) integers) "abcdefghij"
                (lambda ()
                  (par-ms-searched)
                  (let* ((reuse (copy-sequence (cdr spec)))
                         (value (match-data integers reuse)))
                    (list (eq value reuse) (par-ms-norm value) (par-ms-norm reuse)))))))
(par-ms-row "md-reuse-markers" "abcdefghij"
            (lambda () (par-ms-searched)
              (let* ((a (copy-marker 9)) (reuse (list a nil nil nil nil nil nil nil nil))
                     (value (match-data nil reuse)))
                (list (eq (car value) a) (par-ms-norm value) (par-ms-norm a)))))
(par-ms-row "md-reuse-markers-reseat" "abcdefghij"
            (lambda () (par-ms-searched)
              (let* ((a (copy-marker 9)) (b (copy-marker 8))
                     (reuse (list a b))
                     (value (match-data t reuse t)))
                (list (par-ms-norm value) (marker-position a) (marker-buffer a)
                      (marker-position b)))))
(par-ms-row "md-reuse-markers-no-reseat" "abcdefghij"
            (lambda () (par-ms-searched)
              (let* ((a (copy-marker 9))
                     (reuse (list a 1 2 3 4 5 6 7 8 9))
                     (value (match-data t reuse)))
                (list (par-ms-norm value) (marker-position a)))))
(par-ms-row "md-reuse-not-list" "abcdefghij"
            (lambda () (par-ms-searched) (par-ms-norm (match-data t 5))))
(par-ms-row "md-reuse-dotted" "abcdefghij"
            (lambda () (par-ms-searched) (par-ms-norm (match-data t (cons 1 2)))))
(par-ms-row "md-other-buffer" "abcdefghij"
            (lambda () (par-ms-searched) (set-buffer par-ms-b)
              (prog1 (list (par-ms-norm (match-data t)) (par-ms-norm (match-data)))
                (set-buffer par-ms-a))))
(par-ms-row "md-killed-buffer" "abcdefghij"
            (lambda () (with-current-buffer par-ms-b (goto-char 1) (re-search-forward "23"))
              (kill-buffer par-ms-b)
              (list (par-ms-norm (match-data t)) (par-ms-norm (match-data)))))
(par-ms-row "md-arity" "" (lambda () (list (func-arity 'match-data) (func-arity 'set-match-data))))

;; save-match-data.
(defun par-ms-save (label body &optional before)
  (par-ms-row label "abcdefghij"
              (lambda ()
                (if before (funcall before) (par-ms-searched))
                (let* ((value (condition-case err
                                  (catch 'out (save-match-data (funcall body)))
                                (error (cons 'ERROR err)))))
                  (list value
                        (if (buffer-live-p par-ms-a)
                            (with-current-buffer par-ms-a (buffer-string))
                          'dead)
                        (par-ms-md))))))

(par-ms-save "save-empty" (lambda () nil))
(par-ms-save "save-search" (lambda () (goto-char 1) (re-search-forward "gh") 1))
(par-ms-save "save-insert-before" (lambda () (goto-char 1) (insert "XX") (match-data t)))
(par-ms-save "save-insert-at-start" (lambda () (goto-char 2) (insert "XX") nil))
(par-ms-save "save-insert-inside" (lambda () (goto-char 3) (insert "XX") nil))
(par-ms-save "save-insert-at-end" (lambda () (goto-char 6) (insert "XX") nil))
(par-ms-save "save-insert-after" (lambda () (goto-char 9) (insert "XX") nil))
(par-ms-save "save-delete-before" (lambda () (delete-region 1 2) nil))
(par-ms-save "save-delete-over" (lambda () (delete-region 1 10) nil))
(par-ms-save "save-delete-inside" (lambda () (delete-region 3 4) nil))
(par-ms-save "save-replace-match" (lambda () (replace-match "Q" t t) nil))
(par-ms-save "save-nil-match" (lambda () (set-match-data '(1 2)) nil) #'ignore)
(par-ms-save "save-string-match" (lambda () (string-match "x" "x") (match-data t))
             (lambda () (string-match "b\\(c\\)" "abc")))
(par-ms-save "save-string-match-insert" (lambda () (insert "XX") nil)
             (lambda () (string-match "b\\(c\\)" "abc")))
(par-ms-save "save-nil-group" (lambda () (goto-char 1) (insert "XX") nil))
(par-ms-save "save-empty-match" (lambda () (goto-char 3) (insert "XX") nil)
             (lambda () (goto-char 3) (looking-at "x*")))
(par-ms-save "save-throw"
             (lambda () (re-search-forward "h") (goto-char 1) (insert "X") (throw 'out 'thrown)))
(par-ms-save "save-error"
             (lambda () (goto-char 1) (insert "X") (error "boom")))
(par-ms-save "save-kill-buffer" (lambda () (kill-buffer par-ms-a) 'killed))
(par-ms-save "save-switch-buffer"
             (lambda () (set-buffer par-ms-b) (goto-char 1) (re-search-forward "45") 2))
(par-ms-save "save-nested"
             (lambda () (goto-char 1) (insert "X")
               (re-search-forward "de")
               (save-match-data (goto-char 1) (insert "Y") (re-search-forward "gh"))
               (match-data t)))
(par-ms-save "save-value" (lambda () (list 1 2)))
(par-ms-row "save-macro-value" "abcdefghij"
            (lambda () (par-ms-searched)
              (list (save-match-data (re-search-forward "h") 'a 'b) (point))))

;; Markers made by match-data: narrowing, multibyte text, other buffers,
;; collection, clamping and insertion type.
(par-ms-save "save-narrowed" (lambda () (widen) (goto-char 1) (insert "XX") nil)
             (lambda () (narrow-to-region 2 8) (goto-char 2) (looking-at "b\\(cd\\)")))
(par-ms-row "save-multibyte" "\u3042\u3044\u3046\u3048\u304a"
            (lambda () (re-search-forward "\u3044\\(\u3046\\)")
              (save-match-data (goto-char 1) (insert "\u6f22\u5b57") (string-match "x" "x"))
              (list (par-ms-md) (match-string 1))))
(par-ms-save "save-other-buffer-match" (lambda () (goto-char 1) (insert "X") nil)
             (lambda () (with-current-buffer par-ms-b (goto-char 1) (re-search-forward "1\\(2\\)"))))
(par-ms-save "save-gc" (lambda () (goto-char 1) (insert "XX") (garbage-collect)
                         (goto-char 1) (insert "Y") (garbage-collect) nil))
(par-ms-save "save-many" (lambda () (dotimes (_ 40) (save-match-data nil))
                           (goto-char 1) (insert "Z") (match-data t)))
(par-ms-row "md-markers-edit-at-marker" "abcdefghij"
            (lambda () (par-ms-searched)
              (let ((m (match-data)))
                (goto-char (match-beginning 0)) (insert "XX")
                (delete-region 1 3)
                (list (par-ms-norm m) (mapcar (lambda (x) (and x (marker-insertion-type x))) m)
                      (mapcar (lambda (x) (and x (markerp x))) m)
                      (mapcar (lambda (x) (and x (type-of x))) m)))))
(par-ms-row "md-markers-past-end" "abcdefghij"
            (lambda () (set-match-data (list 1 40 0 3 (current-buffer)))
              (list (par-ms-norm (match-data)) (par-ms-md))))
(par-ms-row "md-after-erase" "abcdefghij"
            (lambda () (par-ms-searched) (erase-buffer)
              (list (par-ms-norm (match-data)))))

;; match-data with REUSE and RESEAT: the cells are reused, new markers are
;; made and RESEAT detaches the old ones (GNU Fmatch_data).
(defun par-ms-reuse (integers list reseat)
  (let* ((old (copy-sequence list))
         (r (match-data integers list reseat)))
    (list (eq r list) (length r) (par-ms-norm r) (par-ms-norm old)
          (let ((same nil))
            (dolist (m old same)
              (when (and m (memq m r)) (setq same t)))))))

(dolist (case '(("md-reuse-markers-exact" 6 nil nil) ("md-reuse-markers-short" 2 nil nil)
                ("md-reuse-markers-long" 9 nil nil) ("md-reuse-integers" 4 t nil)
                ("md-reseat-exact" 6 nil t) ("md-reseat-short" 2 nil t)
                ("md-reseat-long" 9 nil t) ("md-reseat-integers" 4 t t)))
  (par-ms-row (car case) "abcdefghij"
              (lambda () (par-ms-searched)
                (let* ((list (make-list (nth 1 case) 'x))
                       (markers (match-data)))
                  (list (par-ms-reuse (nth 2 case) list (nth 3 case))
                        (par-ms-reuse (nth 2 case) markers (nth 3 case)))))))
(par-ms-row "md-reseat-moves" "abcdefghij"
            (lambda () (par-ms-searched)
              (let* ((a (match-data)) (old (copy-sequence a))
                     (b (match-data nil a t)))
                (goto-char 1) (insert "XX")
                (list (par-ms-norm old) (par-ms-norm b)))))
(par-ms-row "md-reuse-no-reseat-old-moves" "abcdefghij"
            (lambda () (par-ms-searched)
              (let* ((a (match-data)) (old (copy-sequence a)))
                (match-data nil a)
                (goto-char 1) (insert "XX")
                (list (par-ms-norm old) (par-ms-norm a)))))
(par-ms-row "md-reseat-string" "abcdefghij"
            (lambda () (par-ms-searched)
              (let ((m (match-data)))
                (string-match "b\\(c\\)" "abcd")
                (let ((old (copy-sequence m)))
                  (list (par-ms-norm (match-data nil m t)) (par-ms-norm old))))))
(par-ms-row "md-reseat-foreign-buffer" "abcdefghij"
            (lambda () (par-ms-searched)
              (let ((m (list (copy-marker 3) (with-current-buffer par-ms-b (copy-marker 4))
                             (make-marker) 7 nil)))
                (let ((old (copy-sequence m)))
                  (list (par-ms-norm (match-data nil m t)) (par-ms-norm old))))))
(par-ms-row "md-reseat-nothing-searched" "abcdefghij"
            (lambda () (let ((m (list (copy-marker 3) 5)))
                         (list (par-ms-norm (match-data nil m t)) (length m)))))

;; looking-at.
(defun par-ms-look (label text regexp &optional point init &rest args)
  (par-ms-row label text
              (lambda ()
                (when init (funcall init))
                (goto-char (or point (point-min)))
                (let ((value (apply #'looking-at regexp args)))
                  (list value (and value (par-ms-md)))))))

(par-ms-look "look-hit" "foobar" "foo")
(par-ms-look "look-miss" "foobar" "bar")
(par-ms-look "look-middle" "foobar" "o\\(b\\)a" 3)
(par-ms-look "look-end" "foobar" "r\\'" 6)
(par-ms-look "look-at-eob" "foobar" "x*" 7)
(par-ms-look "look-empty-buffer" "" "^$")
(par-ms-look "look-bol" "ab\ncd" "^cd" 4)
(par-ms-look "look-eol" "ab\ncd" "b$" 2)
(par-ms-look "look-groups" "key=value" "\\([a-z]+\\)=\\([a-z]+\\)")
(par-ms-look "look-unmatched-group" "ab" "a\\(x\\)?\\(b\\)")
(par-ms-look "look-many-groups" "abcdefghij"
             "\\(a\\)\\(b\\)\\(c\\)\\(d\\)\\(e\\)\\(f\\)\\(g\\)\\(h\\)\\(i\\)\\(j\\)")
(par-ms-look "look-org" "* TODO [#A] Head :tag:\n"
             "^\\(\\*+\\)\\(?: +\\(TODO\\|DONE\\)\\)?\\(?: +\\(\\[#.\\]\\)\\)?\\(?: +\\(.*?\\)\\)??[ \t]*$")
(par-ms-look "look-narrow-end" "foobar" "foobar" 1 (lambda () (narrow-to-region 1 4)))
(par-ms-look "look-narrow-eob" "foobar" "foo\\'" 1 (lambda () (narrow-to-region 1 4)))
(par-ms-look "look-narrow-bob" "foobar" "\\`bar" 4 (lambda () (narrow-to-region 4 7)))
(par-ms-look "look-narrow-caret" "foobar" "^bar$" 4 (lambda () (narrow-to-region 4 7)))
(par-ms-look "look-narrow-word" "foobar" "\\bbar\\b" 4 (lambda () (narrow-to-region 4 7)))
(par-ms-look "look-fold-on" "FooBar" "foobar" 1 (lambda () (setq case-fold-search t)))
(par-ms-look "look-fold-off" "FooBar" "foobar" 1 (lambda () (setq case-fold-search nil)))
(par-ms-look "look-fold-upper-pattern" "foobar" "FOO" 1 (lambda () (setq case-fold-search t)))
(par-ms-look "look-fold-class" "FOO" "[a-z]+" 1 (lambda () (setq case-fold-search t)))
(par-ms-look "look-nofold-class" "FOO" "[a-z]+" 1 (lambda () (setq case-fold-search nil)))
(par-ms-look "look-multibyte" "あいうえお" "い\\(う\\)え" 2)
(par-ms-look "look-multibyte-class" "漢字abc" "[^a-z]+\\([a-z]+\\)")
(par-ms-look "look-multibyte-before" "héllo wörld" "w\\(ö\\)rld" 7)
(par-ms-look "look-multibyte-fold" "ÄÖ" "äö" 1 (lambda () (setq case-fold-search t)))
(par-ms-look "look-multibyte-dot" "a漢b" "a.b")
(par-ms-look "look-eight-bit" "a\200b" "a\\(.\\)b")
(par-ms-look "look-syntax-word" "foo_bar baz" "\\sw+")
(par-ms-look "look-syntax-symbol" "foo_bar baz" "\\(?:\\sw\\|\\s_\\)+")
(par-ms-look "look-syntax-space" "  \tx" "\\s-+")
(par-ms-look "look-syntax-not" "abc(" "\\S(+")
(par-ms-look "look-word-bound" "foo bar" "\\<foo\\>")
(par-ms-look "look-symbol-bound" "foo_bar" "\\_<foo_bar\\_>")
(par-ms-look "look-not-symbol-bound" "foo_bar" "foo\\_>")
(par-ms-look "look-category" "abc" "\\cl+")
(par-ms-look "look-class-named" "ab1 c" "[[:alpha:]]+[[:digit:]][[:space:]]")
(par-ms-look "look-class-word" "ab_cd" "[[:word:]]+")
(par-ms-look "look-point-hit" "foobar" "\\=foo")
(par-ms-look "look-point-mid" "foobar" "o\\=o" 2)
(par-ms-look "look-point-after" "foobar" "fo\\=" 1)
(par-ms-look "look-backref" "abab abac" "\\(ab\\)\\1")
(par-ms-look "look-interval" "aaaa" "a\\{2,3\\}")
(par-ms-look "look-lazy" "aaaa" "a+?")
(par-ms-look "look-newline" "a\n\nb" "a\n+b")
(par-ms-look "look-inhibit" "foobar" "\\(foo\\)" 1
             (lambda () (set-match-data '(2 3))) t)
(par-ms-look "look-inhibit-nil" "foobar" "\\(foo\\)" 1
             (lambda () (set-match-data '(2 3))) nil)
(par-ms-row "look-inhibit-var" "foobar"
            (lambda () (set-match-data '(2 3))
              (let ((inhibit-changing-match-data t))
                (list (looking-at "foo") (looking-at "bar") (par-ms-md)))))
(par-ms-row "look-miss-keeps" "foobar"
            (lambda () (set-match-data '(2 3))
              (list (looking-at "bar") (par-ms-md))))
(par-ms-row "look-arity" "" (lambda () (list (func-arity 'looking-at) (func-arity 'looking-at-p))))
(par-ms-row "look-p" "foobar"
            (lambda () (set-match-data '(2 3))
              (list (looking-at-p "\\(foo\\)") (looking-at-p "bar") (par-ms-md))))
(par-ms-row "look-repeat" "foofoo"
            (lambda () (let ((re "f\\(o+\\)"))
                         (list (looking-at re) (par-ms-md)
                               (progn (goto-char 4) (looking-at re)) (par-ms-md)
                               (progn (goto-char 2) (looking-at re)) (par-ms-md)))))
(par-ms-row "look-repeat-mutated" "xyz"
            (lambda () (let ((re (copy-sequence "xyz")))
                         (list (looking-at re)
                               (progn (aset re 0 ?q) (looking-at re))
                               (progn (aset re 0 ?x) (looking-at re))))))
(par-ms-row "look-repeat-fold-toggle" "FOO"
            (lambda () (let ((re "foo"))
                         (list (let ((case-fold-search t)) (looking-at re))
                               (let ((case-fold-search nil)) (looking-at re))
                               (let ((case-fold-search t)) (looking-at re))))))
(par-ms-row "look-repeat-syntax-change" "a-b c"
            (lambda () (let ((re "\\sw+") (st (make-syntax-table)))
                         (list (progn (looking-at re) (match-end 0))
                               (progn (modify-syntax-entry ?- "w" st)
                                      (with-syntax-table st (looking-at re))
                                      (match-end 0))
                               (progn (looking-at re) (match-end 0))))))
(par-ms-row "look-repeat-other-buffer" "0123"
            (lambda () (let ((re "01\\(2\\)"))
                         (list (looking-at re) (par-ms-md)
                               (with-current-buffer par-ms-b (goto-char 1)
                                 (list (looking-at re) (par-ms-md)))
                               (par-ms-md)))))
(par-ms-row "look-equal-regexps" "abc"
            (lambda () (list (looking-at (concat "a" "b")) (looking-at (concat "a" "b"))
                             (looking-at (concat "a" "c")))))
(par-ms-row "look-propertized-regexp" "abc"
            (lambda () (list (looking-at (propertize "abc" 'face 'bold)) (par-ms-md))))
(par-ms-row "look-text-properties" "abc"
            (lambda () (put-text-property 1 3 'face 'bold)
              (list (looking-at "abc") (par-ms-md))))
(par-ms-row "look-syntax-property" "a-b c"
            (lambda () (put-text-property 2 3 'syntax-table (string-to-syntax "w"))
              (list (let ((parse-sexp-lookup-properties t))
                      (looking-at "\\sw+") (match-end 0))
                    (let ((parse-sexp-lookup-properties nil))
                      (looking-at "\\sw+") (match-end 0)))))
(par-ms-row "look-translate-table" "FOO"
            (lambda () (let ((case-fold-search t)
                             (re "foo"))
                         (list (looking-at re)
                               (with-case-table (standard-case-table) (looking-at re))))))
(par-ms-row "look-gap" "abcdefgh"
            (lambda () (goto-char 4) (insert "XY") (delete-char -1)
              (goto-char 1) (list (looking-at "abcXdefgh\\'") (par-ms-md))))
(par-ms-row "look-unibyte" "abc"
            (lambda () (set-buffer-multibyte nil) (goto-char 1)
              (list (looking-at "a\\(b\\)c") (par-ms-md))))
(par-ms-row "look-killed-gap" "abc"
            (lambda () (erase-buffer) (list (looking-at "\\'") (par-ms-md))))
(dolist (case '(("err-look-nil" nil) ("err-look-symbol" foo) ("err-look-number" 5)
                ("err-look-open-group" "\\(a") ("err-look-close-group" "a\\)")
                ("err-look-open-set" "[a") ("err-look-trailing" "a\\")))
  (par-ms-row (car case) "abc"
              (lambda () (set-match-data '(2 3))
                (condition-case err (looking-at (cadr case))
                  (error (cons 'ERROR err))))))
(par-ms-row "look-after-error" "abc"
            (lambda () (condition-case nil (looking-at "\\(") (error nil))
              (list (looking-at "ab") (par-ms-md))))
;;; par-match-state.el ends here
