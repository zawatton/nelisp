;;; par-rxcall-p.el --- Non-publishing matching and start offsets -*- lexical-binding: t; -*-

(defun rxcall-p-check (label regexp subject start)
  (set-match-data '(2 7 3 4))
  (let ((result (condition-case problem
                    (funcall 'string-match-p regexp subject start)
                  (error problem))))
    (prin1 (list label result (match-data)))
    (terpri)))

(let ((case-fold-search nil))
  (rxcall-p-check 'quick-hit "b" "abad" nil)
  (rxcall-p-check 'quick-miss "z" "abad" nil)
  (rxcall-p-check 'native-hit "b\\(c+\\)d" "xxabccdyy" nil)
  (rxcall-p-check 'native-miss "b\\(c+\\)e" "xxabccdyy" nil)
  (rxcall-p-check 'start-positive "日" "日本語日本語" 2)
  (rxcall-p-check 'start-negative "日" "日本語日本語" -3)
  (rxcall-p-check 'start-end "$" "日本語日本語" 6)
  (rxcall-p-check 'start-before "日" "日本語日本語" -7)
  (rxcall-p-check 'start-after "日" "日本語日本語" 7))

(let ((case-fold-search t)
      (search-spaces-regexp "[ \t]+"))
  (rxcall-p-check 'custom-spacing "A B" "a\tb" 0))
