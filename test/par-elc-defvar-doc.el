;;; par-elc-defvar-doc.el --- Compiled defvar documentation -*- lexical-binding: t; -*-

(defvar par-eld-doc--during nil)

(let* ((file (make-temp-file "par-eld-doc-" nil ".elc"))
       (coding-system-for-write 'no-conversion)
       (original (symbol-function 'put))
       (calls 0))
  (unwind-protect
      (progn
        (write-region
         (concat ";ELC\037\0\0\0\n;;; Compiled\n;;; in Emacs version 31.1\n"
                 "(defvar par-eld-doc--fresh 19 \"Fresh documentation.\")\n"
                 "(defvar par-eld-doc--existing (error \"Initializer ran\") \"New documentation.\")\n"
                 "(defvar par-eld-doc--existing (error \"Initializer ran\") nil)\n"
                 "(setq par-eld-doc--during (copy-sequence current-load-list))\n")
         nil file nil 'silent)
        (set 'par-eld-doc--existing 13)
        (put 'par-eld-doc--existing 'variable-documentation "Old documentation.")
        (fset 'put
              (lambda (symbol property value)
                (if (and (eq property 'variable-documentation)
                         (memq symbol '(par-eld-doc--fresh par-eld-doc--existing)))
                    (setq calls (1+ calls))
                  (funcall original symbol property value))))
        (load file nil t t)
        (prin1
         (list 'compiled-defvar-doc calls
               (mapcar (lambda (symbol)
                         (list (symbol-value symbol)
                               (get symbol 'variable-documentation)
                               (special-variable-p symbol)))
                       '(par-eld-doc--fresh par-eld-doc--existing))
               (mapcar (lambda (entry) (if (equal entry file) :file entry))
                       par-eld-doc--during)
               (cdr (assoc file load-history))))
        (terpri))
    (fset 'put original)
    (delete-file file)))
