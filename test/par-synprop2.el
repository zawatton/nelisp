;;; par-synprop2.el --- Syntax-key memo across every writer, and looking-back -*- lexical-binding: t; -*-

;; Each case searches with a syntax class before and after a change that adds,
;; moves, removes or edits a `syntax-table' or `category' key.  A memo that
;; wrongly says "no keys" gives a stale answer in at least one case.

(defconst sp2-text "foo bar baz qux quux corge grault garply waldo fred")

(defun sp2-scan-once (re)
  (save-excursion
    (goto-char (point-min))
    (let (r)
      (while (re-search-forward re nil t)
        (push (cons (match-beginning 0) (match-end 0)) r))
      (nreverse r))))

(defun sp2-scan (&optional re)
  "All matches of RE, found again until 110 searches have run on this text.
The memo is built only after 100 questions, so the first answer comes without it
and the last with it; they must agree."
  (let* ((re (or re "\\sw+")) (first (sp2-scan-once re)) (last first))
    (dotimes (_ (1+ (/ 110 (1+ (length first))))) (setq last (sp2-scan-once re)))
    (if (equal first last) last (list 'changed first last))))

(defun sp2-punct () (string-to-syntax "."))

(defmacro sp2-case (name &rest body)
  `(progn
     (prin1 (cons ',name
                  (condition-case e
                      (with-temp-buffer
                        (setq-local parse-sexp-lookup-properties t)
                        (insert sp2-text)
                        ,@body)
                    (error (list 'error (car e))))))
     (terpri)))

(sp2-case end
  (list (sp2-scan) (sp2-scan)
        (progn (put-text-property 50 51 'syntax-table (sp2-punct)) (sp2-scan))
        (sp2-scan)))

(sp2-case middle
  (list (sp2-scan)
        (progn (put-text-property 6 7 'syntax-table (sp2-punct)) (sp2-scan))
        (progn (put-text-property 30 31 'syntax-table (sp2-punct)) (sp2-scan))))

(sp2-case category
  (let ((c (make-symbol "c")))
    (put c 'syntax-table (sp2-punct))
    (list (sp2-scan)
          (progn (put-text-property 5 6 'category c) (sp2-scan))
          (progn (put c 'syntax-table (string-to-syntax "w")) (sp2-scan))
          (progn (put c 'syntax-table (sp2-punct)) (sp2-scan)))))

(sp2-case category-plist-later
  (let ((c (make-symbol "c")))
    (put-text-property 5 6 'category c)
    (list (sp2-scan)
          (progn (put c 'syntax-table (sp2-punct)) (sp2-scan))
          (progn (setplist c nil) (sp2-scan)))))

(sp2-case setcar-descriptor
  (let ((d (cons 2 nil)))
    (put-text-property 5 6 'syntax-table d)
    (list (sp2-scan)
          (progn (setcar d 1) (sp2-scan))
          (progn (setcar d 2) (sp2-scan)))))

(sp2-case plist-edit-existing
  (put-text-property 5 6 'syntax-table (string-to-syntax "w"))
  (let ((pl (text-properties-at 5)))
    (list (sp2-scan)
          (progn (setcar (cdr pl) (sp2-punct)) (sp2-scan))
          (progn (setcar (cdr pl) (string-to-syntax "w")) (sp2-scan)))))

(sp2-case plist-add-key
  (put-text-property 5 6 'face 'bold)
  (let ((pl (text-properties-at 5)))
    (list (sp2-scan)
          (progn (nconc pl (list 'syntax-table (sp2-punct))) (sp2-scan))
          (sp2-scan))))

(sp2-case narrowing
  (list (sp2-scan)
        (progn (narrow-to-region 10 30) (sp2-scan))
        (progn (save-restriction (widen) (put-text-property 3 4 'syntax-table (sp2-punct))) (sp2-scan))
        (progn (put-text-property 12 13 'syntax-table (sp2-punct)) (sp2-scan))
        (progn (widen) (sp2-scan))))

;; Key writes one by one, with a search after each: spans that touch, overlap, nest,
;; join and go past the limit of 64 ranges, by every writer, with text edits between.
(defun sp2-writes (seed n words)
  (let ((x seed) (out nil) (c (make-symbol "c")))
    (put c 'syntax-table (sp2-punct))
    (erase-buffer)
    (dotimes (i words) (insert (format "w%03dx " i)))
    (dotimes (i n)
      (setq x (% (+ (* x 1103) 12345) 65521))
      (let* ((size (buffer-size)) (b (1+ (% x (- size 12)))) (e (+ b 1 (% (/ x 7) 9)))
             (k (% (/ x 5) 11))
             (v (if (= 0 (% (/ x 3) 4)) (string-to-syntax "w") (sp2-punct))))
        (cond ((< k 5) (put-text-property b (1+ b) 'syntax-table v))
              ((= k 5) (put-text-property b e 'syntax-table v))
              ((= k 6) (add-text-properties b e (list 'face 'bold 'syntax-table v)))
              ((= k 7) (put-text-property b e 'category c))
              ((= k 8) (set-text-properties b e (list 'syntax-table v)))
              ((= k 9) (remove-text-properties b e '(syntax-table nil category nil)))
              ((= 0 (% x 3)) (goto-char b) (insert (propertize "zz" 'syntax-table v)))
              (t (put-text-property b e 'face 'italic))))
      (let ((r (sp2-scan)))
        (push (list (length r) (nth (% i (max 1 (length r))) r)) out)))
    (list (md5 (prin1-to-string (nreverse out))) (nth 5 out) (length (sp2-scan)))))

(defmacro sp2-written ()
  '(progn
(sp2-case writes-few (sp2-writes 17 30 40))
(sp2-case writes-many (sp2-writes 4242 110 90))
(sp2-case writes-text (sp2-writes 999 80 30))

;; One harmful key among harmless ones ("w" on a word character changes nothing), so a
;; range missing from the memo lets the fast search run and gives the old answer.
(defun sp2-one-harmful (seed n words writer)
  (let ((x seed) (out nil) (w (string-to-syntax "w")))
    (erase-buffer)
    (dotimes (i words) (insert (format "word%03dxyz " i)))
    (put-text-property 1 3 'face 'bold)
    (push (length (sp2-scan)) out)
    (dotimes (i n)
      (setq x (% (+ (* x 1103) 12345) 65521))
      (let* ((b (+ 3 (* 11 (% x words)) (% (/ x 7) 5))) (e (+ b 1 (% (/ x 3) 3))))
        (funcall writer b e (sp2-punct))
        (let ((r (sp2-scan))) (push (cons (length r) (nth (% x (length r)) r)) out))
        (funcall writer b e w)
        (push (length (sp2-scan)) out)))
    (list (md5 (prin1-to-string (nreverse out))) (nth 1 out) (car out))))

(sp2-case harmful-put
  (sp2-one-harmful 11 30 30 (lambda (b e v) (put-text-property b e 'syntax-table v))))
(sp2-case harmful-add
  (sp2-one-harmful 12 15 30 (lambda (b e v) (add-text-properties b e (list 'syntax-table v)))))
(sp2-case harmful-set
  (sp2-one-harmful 13 15 30 (lambda (b e v) (set-text-properties b e (list 'syntax-table v)))))
(sp2-case harmful-category
  (let ((p (make-symbol "p")) (w (make-symbol "w")))
    (put p 'syntax-table (sp2-punct)) (put w 'syntax-table (string-to-syntax "w"))
    (sp2-one-harmful 14 15 30 (lambda (b e v) (put-text-property b e 'category (if (equal v (sp2-punct)) p w))))))
;; A small harmless write inside a long keyed span must not cut the span short.
(sp2-case harmful-nested
  (let ((w (string-to-syntax "w")))
    (erase-buffer) (insert "ab " (make-string 60 ?x) " cd")
    (put-text-property 1 3 'face 'bold)
    (list (sp2-scan)
          (progn (put-text-property 5 40 'syntax-table w) (sp2-scan))
          (progn (put-text-property 30 31 'syntax-table (sp2-punct)) (sp2-scan))
          (progn (put-text-property 9 10 'syntax-table w) (sp2-scan))
          (progn (put-text-property 4 7 'syntax-table w) (sp2-scan))
          (progn (put-text-property 38 44 'syntax-table w) (sp2-scan)))))
(sp2-case harmful-many
  (sp2-one-harmful 15 45 100 (lambda (b e v) (put-text-property b e 'syntax-table v))))))

(sp2-written)

(sp2-case indirect
  (let ((base (current-buffer))
        (ind (make-indirect-buffer (current-buffer) "sp2-ind")))
    (unwind-protect
        (list (sp2-scan)
              (with-current-buffer ind (sp2-scan))
              (progn (with-current-buffer ind
                       (put-text-property 5 6 'syntax-table (sp2-punct)))
                     (sp2-scan))
              (with-current-buffer ind (sp2-scan))
              (progn (put-text-property 20 21 'syntax-table (sp2-punct))
                     (with-current-buffer ind (sp2-scan)))
              (sp2-scan))
      (kill-buffer ind))))

(sp2-case undo-property
  (buffer-enable-undo)
  (setq buffer-undo-list nil)
  (list (sp2-scan)
        (progn (undo-boundary) (put-text-property 5 6 'syntax-table (sp2-punct))
               (sp2-scan))
        (progn (primitive-undo 1 buffer-undo-list) (sp2-scan))))

(sp2-case undo-delete
  (put-text-property 5 6 'syntax-table (sp2-punct))
  (buffer-enable-undo)
  (setq buffer-undo-list nil)
  (list (sp2-scan)
        (progn (undo-boundary) (delete-region 1 12) (sp2-scan))
        (progn (primitive-undo 1 buffer-undo-list) (sp2-scan))))

(sp2-case insert-propertized
  (list (sp2-scan)
        (progn (goto-char (point-max))
               (insert (propertize " xyz" 'syntax-table (sp2-punct))) (sp2-scan))
        (progn (goto-char 10) (insert "mid") (sp2-scan))
        (progn (goto-char 20)
               (insert (propertize "abc" 'syntax-table (sp2-punct))) (sp2-scan))))

(sp2-case insert-inherit
  (put-text-property 5 6 'syntax-table (sp2-punct))
  (list (sp2-scan)
        (progn (goto-char 6) (insert-and-inherit "qq") (sp2-scan))
        (progn (goto-char 1) (insert-and-inherit "zz") (sp2-scan))))

(sp2-case face-only
  (list (sp2-scan)
        (progn (put-text-property 3 9 'face 'bold) (sp2-scan))
        (progn (put-text-property 5 6 'syntax-table (sp2-punct)) (sp2-scan))
        (progn (put-text-property 7 15 'face 'italic) (sp2-scan))
        (progn (add-face-text-property 1 30 'underline) (sp2-scan))))

(sp2-case face-splits-key
  (put-text-property 5 25 'syntax-table (sp2-punct))
  (list (sp2-scan)
        (progn (put-text-property 10 12 'face 'bold) (sp2-scan))
        (progn (put-text-property 11 12 'syntax-table (string-to-syntax "w")) (sp2-scan))
        (progn (put-text-property 10 12 'face nil) (sp2-scan))
        (progn (remove-text-properties 5 25 '(syntax-table nil)) (sp2-scan))))

(sp2-case remove-then-add-elsewhere
  (list (sp2-scan)
        (progn (put-text-property 5 6 'syntax-table (sp2-punct)) (sp2-scan))
        (progn (remove-text-properties 5 6 '(syntax-table nil)) (sp2-scan))
        (progn (put-text-property 20 21 'syntax-table (sp2-punct)) (sp2-scan))
        (progn (set-text-properties 20 21 nil) (sp2-scan))
        (progn (add-text-properties 30 31 (list 'syntax-table (sp2-punct))) (sp2-scan))))

(sp2-case erase-and-reinsert
  (put-text-property 5 6 'syntax-table (sp2-punct))
  (let ((s (buffer-string)))
    (list (sp2-scan)
          (progn (erase-buffer) (insert sp2-text) (sp2-scan))
          (progn (erase-buffer) (insert s) (sp2-scan))
          (progn (subst-char-in-region 1 20 ?o ?x) (sp2-scan)))))

(sp2-case replace-contents
  (put-text-property 5 6 'syntax-table (sp2-punct))
  (list (sp2-scan)
        (progn (replace-region-contents 1 (point-max) (lambda () sp2-text)) (sp2-scan))
        (let ((other (generate-new-buffer " sp2-src")))
          (unwind-protect
              (progn (with-current-buffer other
                       (insert sp2-text)
                       (put-text-property 20 21 'syntax-table (sp2-punct)))
                     (replace-buffer-contents other)
                     (sp2-scan))
            (kill-buffer other)))))

(sp2-case swap-text
  (put-text-property 5 6 'syntax-table (sp2-punct))
  (let ((other (generate-new-buffer " sp2-swap")))
    (unwind-protect
        (list (sp2-scan)
              (progn (with-current-buffer other (insert sp2-text))
                     (buffer-swap-text other) (sp2-scan))
              (with-current-buffer other (sp2-scan)))
      (kill-buffer other))))

(sp2-case insert-buffer-substring
  (let ((src (generate-new-buffer " sp2-src")))
    (unwind-protect
        (progn
          (with-current-buffer src
            (insert "kk mm nn") (put-text-property 3 4 'syntax-table (sp2-punct)))
          (list (sp2-scan)
                (progn (goto-char 10) (insert-buffer-substring src) (sp2-scan))
                (progn (erase-buffer) (insert-buffer-substring src) (sp2-scan))))
      (kill-buffer src))))

;;; looking-back

;; More keyed ranges than the memo lists (64), then a key added, removed, and few again.
(sp2-case many-ranges
  (erase-buffer)
  (dotimes (i 120) (insert (format "w%03dx " i)))
  (let ((sum (lambda () (let ((r (sp2-scan))) (list (length r) (nth 70 r) (car (last r)))))))
    (list (funcall sum)
          (progn (dotimes (i 64) (put-text-property (+ 3 (* i 6)) (+ 4 (* i 6)) 'syntax-table (sp2-punct)))
                 (funcall sum))
          (progn (put-text-property (+ 3 (* 64 6)) (+ 4 (* 64 6)) 'syntax-table (sp2-punct)) (funcall sum))
          (progn (put-text-property (+ 3 (* 110 6)) (+ 4 (* 110 6)) 'syntax-table (sp2-punct)) (funcall sum))
          (progn (remove-text-properties 1 400 '(syntax-table nil)) (funcall sum))
          (progn (put-text-property 3 4 'syntax-table (sp2-punct)) (funcall sum))
          (progn (delete-region 1 400) (sp2-scan))
          (progn (remove-text-properties (point-min) (point-max) '(syntax-table nil)) (sp2-scan))
          (progn (put-text-property 8 9 'syntax-table (sp2-punct)) (sp2-scan)))))

;; Again now that an indirect buffer has existed, and through a live one.
(sp2-written)

(sp2-case harmful-indirect
  (let ((base (current-buffer)) (ind (make-indirect-buffer (current-buffer) " *sp2-ind*")) (flip nil))
    (unwind-protect
        (sp2-one-harmful 16 20 20
                         (lambda (b e v)
                           (with-current-buffer (if (setq flip (not flip)) ind base)
                             (put-text-property b e 'syntax-table v))))
      (kill-buffer ind))))

(defmacro sp2-lb (name &rest body)
  `(prin1 (cons ',name (condition-case e (with-temp-buffer (string-match "" "") (insert "xxabc abc") ,@body)
                         (error (list 'error (car e) (cdr e)))))))
(defmacro sp2-lbs (&rest forms)
  `(progn ,@(mapcar (lambda (f) `(progn (sp2-lb ,@(cdr f)) (terpri))) forms)))

(defun sp2-md ()
  (let ((m (match-data t)))
    (list (if (bufferp (car (last m))) (butlast m) m))))

(sp2-lbs
 (a lb-plain (list (looking-back "abc" nil) (sp2-md)))
 (b lb-fail (progn (string-match "x" "x") (list (looking-back "zzz" nil) (match-data) (point))))
 (c lb-limit (list (looking-back "a.*" 8) (sp2-md) (looking-back "xx.*" 8) (sp2-md)))
 (d lb-limit-marker (list (looking-back "a.*" (copy-marker 8)) (sp2-md)))
 (e lb-limit-past-point (progn (goto-char 5) (looking-back "x" 9)))
 (f lb-limit-bad (looking-back "x" 'foo))
 (g lb-limit-nil-greedy (list (looking-back "[a-c]+" nil t) (sp2-md)))
 (h lb-greedy-limit (list (looking-back "[a-c]+" 8 t) (sp2-md)))
 (i lb-greedy-stop (progn (goto-char 7) (list (looking-back "b?c" nil t) (sp2-md))))
 (j lb-group (list (looking-back "\\(a\\)\\(b\\)c" nil) (sp2-md) (match-beginning 2)))
 (k lb-narrow (progn (narrow-to-region 4 8) (goto-char 8)
                     (list (looking-back "a.*" nil) (sp2-md) (looking-back "xx" nil)
                           (looking-back "c" nil t) (sp2-md))))
 (l lb-narrow-limit (progn (narrow-to-region 4 8) (goto-char 8)
                           (list (looking-back "." 2) (point-min))))
 (m lb-bad-regexp (looking-back "\\(" nil))
 (n lb-nonstring (looking-back 'x nil))
 (o lb-empty (list (looking-back "" nil) (sp2-md) (looking-back "" nil t) (sp2-md)))
 (p lb-bol (progn (goto-char (point-min)) (list (looking-back "^" nil) (looking-back "x" nil))))
 (q lb-case (let ((case-fold-search nil)) (list (looking-back "ABC" nil) (looking-back "abc" nil))))
 (r lb-syntax-prop
    (progn
      (setq-local parse-sexp-lookup-properties t)
      (put-text-property 9 10 'syntax-table (sp2-punct))
      (list (looking-back "\\sw+" nil) (sp2-md)
            (progn (put-text-property 9 10 'syntax-table (string-to-syntax "w"))
                   (looking-back "\\sw+" nil))
            (sp2-md)))))
