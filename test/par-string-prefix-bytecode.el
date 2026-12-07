;;; par-string-prefix-bytecode.el --- Vendored prefix compilation and behavior -*- lexical-binding: t; -*-

(prin1 (list 'compiled (compiled-function-p (symbol-function 'string-prefix-p))))
(terpri)
(prin1 (list 'prefix
             (string-prefix-p "foo" "foobar")
             (string-prefix-p "foobar" "foo")
             (string-prefix-p "foz" "foobar")
             (string-prefix-p "" "")
             (string-prefix-p "ÖΣ" "öςrest" t)
             (string-prefix-p "ÖΣ" "öςrest")))
(terpri)

(let ((original (symbol-function 'compare-strings))
      (calls nil))
  (unwind-protect
      (progn
        (fset 'compare-strings
              (lambda (&rest args)
                (setq calls (cons args calls))
                nil))
        (prin1 (list 'live-compare-strings
                     (string-prefix-p "foo" "foobar" t)
                     (string-prefix-p "foobar" "foo")
                     calls))
        (terpri))
    (fset 'compare-strings original)))
