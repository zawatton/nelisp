;;; par-flush-lines-fast.el --- flush-lines comparison rows -*- lexical-binding: t; -*-

(defun par-flush-lines-fast--repeat (line count)
  (let* ((unit (concat line "\n"))
         (text unit)
         (n 1)
         (size (length unit)))
    (while (< n count)
      (let ((take (min n (- count n))))
        (setq text (concat text (substring text 0 (* take size)))
              n (+ n take))))
    text))

(defun par-flush-lines-fast--run (text regexp &optional start end fold upper)
  (with-temp-buffer
    (insert text)
    (when fold (setq case-fold-search t))
    (when upper (setq search-upper-case t))
    (goto-char (or start (point-min)))
    (let ((result (condition-case err
                      (flush-lines regexp start end)
                    (error (list (car err) (cdr err))))))
      (list result (secure-hash 'sha256 (buffer-string))
            (buffer-size) (point)))))

(dolist (shape '(short long multibyte))
  (let* ((line (pcase shape
                 ('short "x")
                 ('long (concat (make-string 64 ?a) "x"))
                 ('multibyte (concat "é中" (make-string 64 ?ä) "x"))))
         (many (par-flush-lines-fast--repeat line 10000)))
    (dolist (pair (list (cons 1 (concat line "\n")) (cons 10000 many)))
      (prin1 (list shape (car pair)
                   (par-flush-lines-fast--run (cdr pair) "x")))
      (terpri))))

(dolist (row (list
              (list 'partial "zero\none\ntwo\nthree\n" "two" 2 13 nil nil)
              (list 'multiline "aa\nbb\ncc\n" "a\nb" 1 10 nil nil)
              (list 'empty-lines "a\n\nb\n" "^$" nil nil nil nil)
              (list 'case-fold "a\nA\na\n" "A" nil nil t t)
              (list 'no-match "a\nb\n" "z" nil nil nil nil)))
  (prin1 (cons (car row)
               (par-flush-lines-fast--run
                (nth 1 row) (nth 2 row) (nth 3 row) (nth 4 row)
                (nth 5 row) (nth 6 row))))
  (terpri))

(dolist (case '(buffer-read-only text-read-only))
  (with-temp-buffer
    (insert "hit\nkeep\nhit\n")
    (if (eq case 'buffer-read-only)
        (setq buffer-read-only t)
      (put-text-property 9 10 'read-only t))
    (let ((result (condition-case err
                      (flush-lines "hit")
                    (error (list (car err) (cdr err))))))
      (prin1 (list 'error case result
                   (secure-hash 'sha256 (buffer-string))
                   (buffer-size) (point)))
      (terpri))))
