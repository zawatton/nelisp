(defun backward-prefix-chars (&rest args)
  "Move point backward across unquoted expression prefixes.
An expression prefix has quote syntax or the prefix syntax flag."
  (unless (null args)
    (signal 'wrong-number-of-arguments (list 'backward-prefix-chars (length args))))
  (when (and (bound-and-true-p parse-sexp-lookup-properties)
             (< syntax-propertize--done (point-max))
             (fboundp 'nelisp--syntax-ready-before))
    (nelisp--syntax-ready-before (point)))
  (let ((pos (1- (point))))
    (while (and (>= pos (point-min))
                (let ((entry (car (syntax-after pos))))
                  (and entry
                       (or (= (logand entry #xFF) 6)
                           (/= 0 (logand entry #x100000)))))
                (not (emacs-syntax-table--quoted-at-p pos)))
      (setq pos (1- pos)))
    (goto-char (1+ pos)))
  nil)
