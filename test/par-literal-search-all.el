;;; par-literal-search-all.el --- search-forward and -backward  -*- lexical-binding: t; -*-

;; Each line is one string in one text, narrowing and `case-fold-search'; the
;; vector holds, per direction, start, bound, NOERROR and COUNT, the value or
;; error, point and match data.

(defun par-ls-strings ()
  (list "" "a" "ab" "AB" "b c" "\n" "\n\n" "." ".*" "a.b" "A.B" "[x]" "^a" "c$"
        "\\" "\\(" "+?" "* " "x*y" "  " "zzz" "\u3042" "\u3042\u3044" "\u3002"
        "\u3002." "\u00e9" "\u00c9" "k" (unibyte-string #xe9) (unibyte-string ?. #xe9)
        (string #x3fffe9)))

(defun par-ls-texts ()
  (list
   (cons 'ascii "abc AB a.b .* [x] ^a c$ \\ \\( +? * x*y  end\n\nab. A.B aXb\n")
   (cons 'ja "\u3042\u3044\u3002. ab\u3042\u3002\u00e9\u00c9 a.b\n\u3044\u3042\u3044\u3002.")
   (cons 'raw (concat "a" (string #x3fffe9 #x3fffff) ".b" (string #xe9) "a.b" (string #x3fffe9)))
   (cons 'uni (unibyte-string ?a ?. ?b #xe9 ?. #xe9 ?\n ?A ?. ?B #xc9 ?*))))

(defun par-ls-run (backward string)
  (let ((lo (point-min)) (hi (point-max)) out)
    (dolist (start (list (+ lo 3) (+ lo (/ (- hi lo) 2)) (if backward hi lo)))
      (dolist (bound (list nil 'marker))
        ;; (NOERROR . COUNT)
        (dolist (args '((nil) (t) (other) (nil . 2) (t . -1) (t . 0)))
          (goto-char start)
          (set-match-data (list 1 1))
          (let* ((limit (if bound
                            (copy-marker (max lo (min hi (+ start (if backward -12 12)))))))
                 (r (condition-case err
                        (if backward
                            (search-backward string limit (car args) (cdr args))
                          (search-forward string limit (car args) (cdr args)))
                      (error (car err)))))
            ;; Point and the match, when they differ from the value.
            (push (if (and (integerp r) (= r (point))
                           (eql r (if backward (match-beginning 0) (match-end 0))))
                      (cons r (if backward (- (match-end 0) r) (- r (match-beginning 0))))
                    (list r (point) (match-beginning 0) (match-end 0)))
                  out)))))
    (nreverse out)))

(let ((n 0))
  (dolist (entry (par-ls-texts))
    (with-temp-buffer
      (when (eq (car entry) 'uni) (set-buffer-multibyte nil))
      (insert (cdr entry))
      (goto-char (+ (point-min) (/ (buffer-size) 2)))
      (insert "x")
      (delete-region (1- (point)) (point))
      (dolist (narrow '(nil t))
        (when narrow (narrow-to-region (+ (point-min) 2) (- (point-max) 3)))
        (dolist (fold '(nil t))
          (let ((case-fold-search fold) (s 0))
            (dolist (string (par-ls-strings))
              (prin1 (list (car entry) narrow fold s (par-ls-run nil string) (par-ls-run t string)))
              (terpri)
              (setq s (1+ s) n (1+ n))))))))
  (prin1 (list 'rows n))
  (terpri))

;; `search-spaces-regexp' does not apply; errors and argument shapes.
(with-temp-buffer
  (insert "a b  c.  d")
  (let ((search-spaces-regexp "[ ]+"))
    (dolist (string '(" " "  " "b c" "b  c" "c.  d" "c. d"))
      (goto-char 1)
      (prin1 (list string (search-forward string nil t)))
      (terpri)
      (goto-char (point-max))
      (prin1 (list string (search-backward string nil t)))
      (terpri)))
  (dolist (args (list (list 5) (list "a" "x") (list "a" 1.5) (list "a" nil nil 1.5)
                      (list "a" (make-marker)) (list "a.") (list "a" 1)))
    (goto-char 3)
    (prin1 (list (condition-case err (apply #'search-forward args)
                   (error (list (car err) (cdr err))))
                 (point)))
    (terpri)))
