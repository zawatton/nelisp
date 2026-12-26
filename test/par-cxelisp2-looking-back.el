;;; par-cxelisp2-looking-back.el --- backward regexp parity -*- lexical-binding: t; -*-
(dolist (case '(("abc" "c" nil nil)
                ("abc" "b.c" nil nil)
                ("abc" "^a" nil nil)
                ("abc" "b" 3 nil)
                ("abc" "b" 2 nil)
                ("abc" "b" nil t)))
  (with-temp-buffer
    (insert (nth 0 case))
    (goto-char (point-max))
    (prin1 (list (nth 1 case) (nth 2 case) (nth 3 case)
                 (condition-case err
                     (looking-back (nth 1 case) (nth 2 case) (nth 3 case))
                   (error (list 'ERR (car err) (cdr err))))))
    (terpri)))
