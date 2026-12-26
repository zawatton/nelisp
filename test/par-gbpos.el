;;; par-gbpos.el --- character and byte positions at scattered places  -*- lexical-binding: t; -*-

;; Positions between two known places with only one-byte characters are
;; computed without a scan; every answer is checked against the text itself.

(defun par-gbpos-check (label rounds)
  (let ((text (buffer-string)) (size (buffer-size)) (p 1) (bad 0) (sum 0))
    (dotimes (k rounds)
      (setq p (1+ (% (+ (* p 31) (* k 977)) size)))
      (let ((b (position-bytes p)) (q (min (1+ size) (+ p (% k 7)))))
        (setq sum (% (+ (* sum 3) b) 1000003))
        (unless (and (eq (char-after p) (aref text (1- p)))
                     (= (byte-to-position b) p)
                     (= b (1+ (string-bytes (substring text 0 (1- p)))))
                     (equal (buffer-substring-no-properties p q)
                            (substring text (1- p) (1- q))))
          (setq bad (1+ bad)))))
    (princ (format "%s size %d bytes %d bad %d sum %d\n"
                   label size (position-bytes (point-max)) bad sum))))

(dolist (case '((ascii) (one 1500) (first 1) (last 3000) (two 700 2100)
                (dense 10 20 30 40 1000 1001 1002 2500)))
  (with-temp-buffer
    (dotimes (i 100) (insert (format "%028d\n" i)) (insert "x"))
    (dolist (p (cdr case))
      (goto-char p)
      (insert (if (= (% p 2) 0) (string 12354) (string 233))))
    (par-gbpos-check (car case) 300)
    ;; The gap and the known pair move with edits.
    (dotimes (k 12)
      (goto-char (1+ (% (* k 1237) (buffer-size))))
      (cond ((= (% k 4) 0) (insert (string 128512) "ab"))
            ((= (% k 4) 1) (insert "plain"))
            ((= (% k 4) 2) (delete-char 3))
            (t (delete-region (point) (min (point-max) (+ (point) 40)))))
      (par-gbpos-check (list (car case) k) 25))
    (sort-lines nil (point-min) (point-max))
    (par-gbpos-check (list (car case) 'sorted) 60)
    (set-buffer-multibyte nil)
    (par-gbpos-check (list (car case) 'unibyte) 40)))

(defun par-gbpos-bytes (label)
  (princ (format "%S\n"
                 (list label
                       (mapcar (lambda (b)
                                 (condition-case e (byte-to-position b) (error e)))
                               '(-1 0 1 2 3 4 5 6 7 8 9 10 11 12 99 nil 1.0))))))

(with-temp-buffer
  (par-gbpos-bytes 'empty)
  (insert "ab" (string 12354) "cd" (string 233))
  (par-gbpos-bytes 'multibyte)
  (goto-char 3) (insert "x") (delete-char -1)
  (par-gbpos-bytes 'gap)
  (narrow-to-region 3 5)
  (par-gbpos-bytes 'narrow)
  (widen) (set-buffer-multibyte nil)
  (par-gbpos-bytes 'unibyte)
  (narrow-to-region 3 5)
  (par-gbpos-bytes 'unibyte-narrow))

;; A marker as the bound of a search.
(with-temp-buffer
  (insert "one two.  three\nfour. five two\n")
  (dolist (re '("two" "t[wh]" "\\(o\\|e\\)$" "[.]\\($\\| \\)" "\\bfi" "\\w+ t"))
    (dolist (narrow '(nil t))
      (save-restriction
        (when narrow (narrow-to-region 3 28))
        (dolist (pos '(5 9 15 25 28))
          (let ((m (copy-marker pos)))
            (dolist (f '(re-search-forward re-search-backward))
              (goto-char (if (eq f 're-search-forward) (point-min) (point-max)))
              (princ (format "%S " (list (condition-case e (funcall f re m t) (error (car e)))
                                         (point) (marker-position m)))))))))
    (terpri))
  (goto-char 1)
  (princ (format "%S\n" (list (condition-case e (re-search-forward "two" (make-marker) t) (error e))
                              (condition-case e (re-search-forward "two" (copy-marker 3)) (error e))
                              (progn (goto-char 9) (condition-case e (re-search-forward "two" (copy-marker 3) t) (error e)))
                              (progn (goto-char 1) (re-search-forward "five" (copy-marker 12) 'move)) (point)))))

(with-temp-buffer
  (insert "one two")
  (dolist (f '(re-search-forward re-search-backward search-forward search-backward))
    (goto-char (if (memq f '(re-search-forward search-forward)) (point-min) (point-max)))
    (princ (format "%S " (condition-case e (funcall f "two" (make-marker) t) (error e)))))
  (terpri))
