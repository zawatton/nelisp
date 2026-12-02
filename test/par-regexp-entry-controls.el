;;; par-regexp-entry-controls.el --- Regexp entry and handler parity -*- lexical-binding: t; -*-
(let ((file-name-handler-alist '(("x y" . spaced) ("x-y" . literal))))
  (set-match-data '(10 20))
  (prin1 (list 'handler-whitespace
               (find-file-name-handler "/x---y" 'file-directory-p)
               (let ((search-spaces-regexp "-+"))
                 (find-file-name-handler "/x---y" 'file-directory-p))
               (find-file-name-handler "/x---y" 'file-directory-p)
               (match-data t)))
  (terpri))

;; The internal matcher also applies syntax classes when native execution
;; declines.  A public function-cell replacement cannot intercept this scan.
(let ((file-name-handler-alist '(("\\sw" . word)))
      (original (symbol-function 'string-match))
      (calls 0)
      result)
  (set-match-data '(10 20))
  (unwind-protect
      (progn
        (fset 'string-match (lambda (&rest args)
                              (setq calls (1+ calls))
                              (apply original args)))
        (setq result (find-file-name-handler "/x" 'file-directory-p)))
    (fset 'string-match original))
  (prin1 (list 'handler-syntax result calls (match-data t)))
  (terpri))

(dolist (input (list (propertize "abc" 'face 'bold)
                    (propertize "éa日" 'face 'bold)
                    (string-to-multibyte "abc")
                    (unibyte-string 0 255 128)))
  (let ((out (reverse input)))
    (prin1 (list 'reverse-string (string-to-list out)
                 (multibyte-string-p out) (text-properties-at 0 out)
                 (eq out input))))
  (terpri))

;; GNU retains the whitespace string object in the compiled-pattern key.
;; Editing it in place takes effect on a compile miss.
(let ((search-spaces-regexp (copy-sequence "-+"))
      (pattern "par foo")
      (case-fold-search nil))
  (prin1
   (list 'whitespace-key
         (string-match-p pattern "par---foo")
         (progn
           (aset search-spaces-regexp 0 ?_)
           (string-match-p pattern "par---foo"))
         (string-match-p pattern "par___foo")
         (string-match-p "par foo\\'" "par___foo")))
  (terpri))
