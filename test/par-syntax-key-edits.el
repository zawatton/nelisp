;;; par-syntax-key-edits.el --- word searches after random edits next to syntax keys  -*- lexical-binding: t; -*-

;; NeLisp remembers which ranges of a buffer carry `syntax-table' or `category'
;; properties and shifts them across edits.  A range that is lost, or not
;; grown by an inherited property, changes the words found below.

(defvar pske-seed 7)
(defun pske-rnd (n)
  (setq pske-seed (% (+ (* pske-seed 1103) 12345) 1048573))
  (% (/ pske-seed 8) n))

(defun pske-pos ()
  "A random position; two times out of three the next property edge after it."
  (let ((p (+ (point-min) (pske-rnd (1+ (- (point-max) (point-min)))))))
    (pcase (pske-rnd 3)
      (0 p)
      (1 (next-single-property-change p 'syntax-table nil (point-max)))
      (_ (next-single-property-change p 'category nil (point-max))))))

(defun pske-words ()
  "A checksum of every match of a syntax class regexp in the accessible text."
  (let ((sum 0) (count 0))
    (goto-char (point-min))
    (while (and (not (eobp)) (re-search-forward "\\sw+" nil t))
      (setq count (1+ count)
            sum (% (+ (* sum 31) (* 7 (match-beginning 0)) (match-end 0)) 1000003)))
    (cons count sum)))

(defun pske-edit (op s e c)
  (pcase op
    ((or 0 1) (goto-char s) (insert "x"))
    ((or 2 3 4) (goto-char s) (insert-and-inherit "yy"))
    (5 (goto-char s) (insert (propertize "p.q" 'face 'italic)))
    (6 (goto-char s) (insert (propertize "st" 'syntax-table '(1))))
    (7 (goto-char s) (insert (concat "a" (propertize "c" 'category 'pske-punct) "b")))
    ((or 8 9 10) (delete-region s e))
    (11 (put-text-property s e 'syntax-table (if (= 0 (pske-rnd 2)) '(1) '(2))))
    (12 (put-text-property s e 'category (if (= 0 (pske-rnd 2)) 'pske-punct 'pske-plain)))
    (13 (put-text-property s e 'front-sticky t))
    (14 (put-text-property s e 'rear-nonsticky t))
    (15 (remove-text-properties s e '(syntax-table nil category nil)))
    (16 (let ((text (buffer-substring s e))) (goto-char c) (insert text)))
    (17 (put-text-property s e 'face 'underline))
    (18 (undo-boundary) (goto-char s) (insert "undo me") (undo-boundary)
        (primitive-undo 1 (if (car buffer-undo-list) buffer-undo-list (cdr buffer-undo-list))))
    (19 (if (buffer-narrowed-p) (widen) (narrow-to-region s (min (point-max) (+ s 60)))))))

(put 'pske-punct 'syntax-table '(1))
(put 'pske-plain 'face 'bold)

;; The run that had the property goes away; the character that inherited it stays.
(dolist (case '((syntax-table (1) after) (syntax-table (1) before)
                (category pske-punct after) (category pske-punct before)))
  (with-temp-buffer
    (setq-local parse-sexp-lookup-properties t)
    (insert "aaa bbb ccc")
    (put-text-property 5 8 (car case) (cadr case))
    (put-text-property 5 8 'front-sticky t)
    (let ((first (pske-words)) second)
      (if (eq (nth 2 case) 'after)
          (progn (goto-char 8) (insert-and-inherit "xy") (setq second (pske-words))
                 (delete-region 5 8))
        (goto-char 5) (insert-and-inherit "xy") (setq second (pske-words))
        (delete-region 7 10))
      (princ (format "inherit %S %S %S %S\n" case first second (pske-words))))))

(let ((parse-sexp-lookup-properties t))
  (dotimes (round 40)
    (with-temp-buffer
      (setq-local parse-sexp-lookup-properties t)
      (buffer-enable-undo)
      (dotimes (_ 5) (insert "some words, of text 漢字 (here)\n"))
      (dotimes (i 5) (put-text-property (+ 1 (* i 20)) (+ 9 (* i 20)) 'face 'bold))
      (let ((all nil))
        (dotimes (_ 50)
          (let* ((op (pske-rnd 20)) (a (pske-pos)) (c (pske-pos))
                 (s (min a c)) (e (min (max a c) (+ s 12))))
            (pske-edit op s e c)
            (push (pske-words) all)))
        (princ (format "round %d size %d %S\n" round (buffer-size) (nreverse all)))))))

;;; par-syntax-key-edits.el ends here
