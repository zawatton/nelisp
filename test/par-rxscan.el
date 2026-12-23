;;; par-rxscan.el --- Native regexp scanning and repeat boundaries -*- lexical-binding: t; -*-

(defun par-rxscan-search (pattern text start)
  (set-match-data '(0 0))
  (let ((hit (string-match pattern text start)))
    (prin1 (list pattern start hit
                 (if hit
                     (list (match-beginning 0) (match-end 0)
                           (match-beginning 1) (match-end 1))
                   (match-data t))))
    (terpri)))

(dolist (fold '(nil t))
  (let ((case-fold-search fold))
    (dolist (padding '(0 7 8 9 64 65))
      (let ((head (concat (make-string padding ?!) "é")))
        (par-rxscan-search "qqzzx[0-9]" (concat head "q QQZzX7") 0)
        (par-rxscan-search "qqzzx[0-9]" (concat head "qqzzx") 0)
        (par-rxscan-search "k[0-9]" (concat head "K4") 0)
        (par-rxscan-search "s[0-9]" (concat head "ſ4") 0)
        (par-rxscan-search "\\(foo\\|when\\|unless\\)" (concat head "WHEN foo") 0)
        (par-rxscan-search "\\(foo\\|when\\|\\)" head padding)
        (par-rxscan-search "\\(foo\\|日\\|unless\\)" (concat head "日unless") 0)))
    (dolist (test '(("^.*$" "αβ\n" 0)
                    ("^.*$" "αβ\n" 1)
                    ("^.*$" "\n\n" 1)
                    ("^.*a$" "abcda\n" 0)
                    ("^.*a" "abcdab\n" 0)
                    ("a.*\\(a\\)" "abcada!" 0)
                    ("[^x]*x" "aaaéx" 0)
                    ("[^x]*\\(a\\)" "abaéx" 0)
                    ("\\([a-z]+\\)z" "azz!" 0)
                    ("\\([a-z]+\\)!" "azz!" 0)
                    ("\\([a-z]+\\)" "AzK!" 0)))
      (apply #'par-rxscan-search test))))

(let ((case-fold-search t))
  (par-rxscan-search "qqzzx[0-9]" (concat "αβ" (make-string 65 ?!) "γqqzzx1") 2)
  (par-rxscan-search "qqzzx[0-9]" (concat (unibyte-string 255) (make-string 65 ?!) "qqzzx2") 1)
  (par-rxscan-search "\\(foo\\|日\\|unless\\)"
                     (concat (make-string 65 ?!) "日unless") 0))

(with-temp-buffer
  (insert "é\n(def one\nabcda\n(def two\n日\n(def three\n")
  ;; Force an interior gap at a byte boundary, including either side of LF.
  (dolist (gap '(1 2 3 8 15 25))
    (goto-char gap)
    (insert "!")
    (delete-char -1)
    (dolist (narrow '(nil t))
      (save-restriction
        (when narrow (narrow-to-region 4 (1- (point-max))))
        (dolist (pattern '("^(def" "^.*$" "^.*a$" "[^x]*a" "[a-z]+"))
          (dolist (backward '(nil t))
            (dolist (fixed '(nil t))
              (let* ((origin (if backward (point-max) (point-min)))
                     (bound (if backward
                                (if fixed (max (point-min) (- origin 10)) (point-min))
                              (if fixed (+ origin 4) (point-max)))))
                (goto-char origin)
                (set-match-data '(1 1))
                (let ((hit (funcall (if backward #'re-search-backward #'re-search-forward)
                                    pattern bound t)))
                  (prin1 (list gap narrow pattern backward fixed hit (point)
                               (match-beginning 0) (match-end 0)))
                  (terpri))))))))))

(with-temp-buffer
  (insert "日本" (make-string 67 ?!) "QQZZX7")
  (let ((case-fold-search t) (pattern "qqzzx[0-9]"))
    (dolist (gap '(3 64 69 71 74))
      (goto-char gap)
      (insert "!")
      (delete-char -1)
      (dolist (bound (list (1- (point-max)) (point-max)))
        (goto-char 2)
        (set-match-data '(1 1))
        (prin1 (list 'literal-gap gap bound
                     (re-search-forward pattern bound t) (point)
                     (match-beginning 0) (match-end 0)))
        (terpri)))))

(with-temp-buffer
  (setq-local case-fold-search nil)
  (insert (make-string 70 ?!) "QQZZX1\nqqzzx2\n")
  (let ((pattern "qqzzx[0-9]")
        (search (byte-compile (lambda () (re-search-forward "qqzzx[0-9]" nil t)))))
    (goto-char 1)
    (prin1 (list 'anchored (looking-at pattern) (point)))
    (terpri)
    (dolist (fold '(nil t))
      (goto-char 1)
      (let ((case-fold-search fold)
            (inhibit-changing-match-data t))
        (set-match-data '(1 1))
        (prin1 (list 'dynamic fold (re-search-forward pattern nil t)
                     (point) (match-data t)))
        (terpri)))
    (goto-char 1)
    (let ((f (symbol-function 're-search-forward)))
      (unwind-protect
          (progn
            (fset 're-search-forward (lambda (&rest _) 'replacement))
            (prin1 (list 'redefined (funcall search) (point)))
            (terpri))
        (fset 're-search-forward f)))
    (let ((advice (lambda (&rest _) 'advised)))
      (unwind-protect
          (progn
            (advice-add 're-search-forward :override advice)
            (prin1 (list 'advice (funcall search) (point)))
            (terpri))
        (advice-remove 're-search-forward advice)))
    (condition-case err
        (re-search-forward pattern 12)
      (search-failed (prin1 (list (car err) (point))) (terpri)))))
(with-temp-buffer
  (insert "a\né\n(def\n\n(def\n")
  (goto-char 14)
  (set-match-data '(1 1))
  (let ((hit (re-search-backward "^(def" 6 t)))
    (prin1 (list 'multibyte-backward-bound hit (point) (match-data t)))
    (terpri)))

(with-temp-buffer
  (insert "x\n語tail\n")
  (goto-char (point-max))
  (let* ((case-fold-search nil)
         (hit (re-search-backward "^語" nil t)))
    (prin1 (list 'wide-backward-bol hit (point) (match-beginning 0) (match-end 0)))
    (terpri)))

(with-temp-buffer
  (insert "ééa-xyz\n" (make-string 83 ?!) "ab-- é- abc- 🙂- A-!")
  (dolist (gap '(3 6 83 94 98))
    (goto-char gap)
    (insert "!")
    (delete-char -1)
    (dolist (pattern '("[a-z]+-" "[a-z]+--" "[a-z]\\{2,4\\}-"
                       "\\([a-z]+\\)-" "[a-z]*-" "[a-z]+-xyz"))
      (dolist (bounds (list (cons (point-max) 1) (cons 7 5)))
        (goto-char (car bounds))
        (set-match-data '(1 1))
        (prin1 (list 'backward-repeat gap pattern bounds
                     (re-search-backward pattern (cdr bounds) t)
                     (point) (match-data t)))
        (terpri)))))

(dolist (fold '(nil t))
  (let ((case-fold-search fold))
    (dolist (text (list (concat (make-string 70 ?!) ".el.EL")
                        (concat (make-string 70 ?!) ".el")
                        (concat "é" (make-string 70 ?!) ".el") "!!!.el\n"))
      (dolist (pattern '("\\.el\\'" "\\(\\.el\\)\\'" "x+\\.el\\'" "!?\\.el\\'"
                         "\\.el?\\'" "\\.e\\'"))
        (set-match-data '(1 1))
        (prin1 (list 'suffix fold (length text) pattern
                     (string-match pattern text 1) (match-data t)))
        (terpri)
        (with-temp-buffer
          (insert text)
          (goto-char (point-min))
          (set-match-data '(1 1))
          (prin1 (list 'anchored-suffix fold (length text) pattern
                       (looking-at pattern) (point) (match-data t)))
          (terpri))))))

(let ((case-fold-search nil))
  (with-temp-buffer
    (insert (make-string 70 ?!) "éxab\n" (make-string 73 ?z) "byxx\n")
    (dolist (gap '(1 64 73 150))
      (goto-char gap)
      (insert "!")
      (delete-char -1)
      (dolist (pattern '("[^x]*" "[^x]*x" "[^x]*a" "[^xy]*x" "[^xy]*" "[^\n]*"
                         "\\([^x]*\\)x" "^.*$" "^.*a"))
        (dolist (limit (list 69 (point-max)))
          (goto-char (point-min))
          (set-match-data '(1 1))
          (let ((hit (re-search-forward pattern limit t)))
            (prin1 (list 'terminal-repeat gap pattern limit hit (point) (match-data t)))
            (terpri)))))))

(with-temp-buffer
  (let ((case-fold-search nil))
    (insert (make-string 72 ?!) "yabx ~|")
    (dolist (pattern '("[^xy]*x" "[^|~]*"))
      (goto-char (point-min))
      (set-match-data '(1 1))
      (let ((hit (re-search-forward pattern nil t)))
        (prin1 (list 'negated-exclusions pattern hit (point) (match-data t)))
        (terpri)))))

(with-temp-buffer
  (insert (make-string 65 ?!) "abc-d" (make-string 8 ?!) "éKſx ! 19-4")
  (dolist (gap '(64 67 74 81))
    (goto-char gap)
    (insert "!")
    (delete-char -1)
    (dolist (fold '(nil t))
      (let ((case-fold-search fold))
        (dolist (pattern '("[a-z]+" "[a-z]*" "[A-Z]\\{1,2\\}" "[a-z]\\{2,4\\}"
                           "[a-z]+a" "\\([a-z]+\\)" "[a-zé]+" "[0-9-]+"))
          (goto-char 1)
          (set-match-data '(1 1))
          (let ((hit (re-search-forward pattern nil t)))
            (prin1 (list 'terminal-range gap fold pattern hit (point) (match-data t)))
            (terpri)))))))

(dolist (fold '(nil t))
  (let ((case-fold-search fold))
    (dolist (pattern '("\\(foo\\|when\\|unless\\)" "\\(.a\\|when\\|unless\\)"
                       "\\(foo\\|語\\|unless\\)" "\\(foo\\|when\\|\\)"))
      (dolist (padding '(63 64 65))
        (par-rxscan-search pattern
                           (concat "é" (make-string padding ?!) "a語!!!unless") 0)))))

(with-temp-buffer
  (insert "あ" (make-string 68 ?!) " whEN unless foo")
  (dolist (gap '(2 64 71 74 81))
    (goto-char gap)
    (insert "!")
    (delete-char -1)
    (dolist (fold '(nil t))
      (let ((case-fold-search fold))
        (dolist (pattern '("\\(foo\\|when\\|unless\\)" "when\\|unless"
                           "\\(.h\\|unless\\)" "\\(when\\|\\)"
                           "\\(あ\\|when\\|unless\\)"))
          (goto-char 1)
          (set-match-data '(1 1))
          (let ((hit (re-search-forward pattern nil t)))
            (prin1 (list 'block-alternation-gap gap fold pattern hit (point) (match-data t)))
            (terpri)))))))
