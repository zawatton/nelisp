(plain nil ("over THE hill and far away
" 9 (6 9 #<buffer  *rr-plain*>) (6 9 5 10 6 9) nil t 3 (("the" -6 nil) modtime (9 . 12) modtime)))
(plain undone "over the hill and far away
" 9 nil (6 9 5 10 9 9))
(shorter nil ("over a hill and far away
" 7 (6 7 #<buffer  *rr-shorter*>) (6 7 5 8 6 7) nil t 3 (("the" -6 nil) modtime (9 . 10) modtime)))
(shorter undone "over the hill and far away
" 9 nil (6 9 5 10 9 9))
(longer nil ("over thither hill and far away
" 13 (6 13 #<buffer  *rr-longer*>) (6 13 5 14 6 13) nil t 4 (("the" -6 nil) modtime (9 . 16) modtime)))
(longer undone "over the hill and far away
" 9 nil (6 9 5 10 9 9))
(delete nil ("over  hill and far away
" 6 (6 6 #<buffer  *rr-delete*>) (6 6 5 7 6 6) nil t 2 (("the" -6 nil) modtime (9 . 9) modtime)))
(delete undone "over the hill and far away
" 9 nil (6 6 5 10 9 9))
(same nil ("over the hill and far away
" 9 (6 9 #<buffer  *rr-same*>) (6 9 5 10 6 9) nil t 3 (("the" -6 nil) modtime (9 . 12) modtime)))
(same undone "over the hill and far away
" 9 nil (6 9 5 10 9 9))
(empty-match nil ("newover the hill and far away
" 4 (1 4 #<buffer  *rr-empty-match*>) nil nil t 2 (("" -1 nil) modtime (1 . 4) modtime)))
(empty-match undone "over the hill and far away
" 1 nil nil)
(empty-both nil ("over the hill and far away
" 1 (1 1 #<buffer  *rr-empty-both*>) nil nil nil 0 nil))
(empty-both undone "over the hill and far away
" 1 nil nil)
(case-up nil ("THAT hill
" 5 (1 5 #<buffer  *rr-case-up*>) (1 5 1 6 1 5) nil t nil nil))
(case-up undone "THE hill
" 4 nil nil)
(case-cap nil ("That hill
" 5 (1 5 #<buffer  *rr-case-cap*>) (1 5 1 6 1 5) nil t nil nil))
(case-cap undone "The hill
" 4 nil nil)
(backref nil ("over hetthe hill and far away
" 12 (6 12 6 6 6 12 #<buffer  *rr-backref*>) (6 12 5 13 6 12) nil t 4 (("the" -6 nil) modtime (9 . 15) modtime)))
(backref undone "over the hill and far away
" 9 nil (6 9 5 10 9 9))
(subexp nil ("over tHE hill and far away
" 9 (6 9 6 7 7 9 #<buffer  *rr-subexp*>) (6 9 5 10 6 9) nil t 3 (("he" -7 nil) modtime (9 . 11) modtime)))
(subexp undone "over the hill and far away
" 9 nil (6 9 5 10 6 9))
(no-subexp (error "replace-match subexpression does not exist" 2) ("over the hill and far away
" 9 (6 9 6 7 #<buffer  *rr-no-subexp*>) (6 9 5 10 6 9) nil nil 0 nil))
(bad-escape (error "Invalid use of ‘\\’ in replacement text") ("over the hill and far away
" 9 (6 9 #<buffer  *rr-bad-escape*>) (6 9 5 10 6 9) nil nil 0 nil))
(at-end nil ("THE" 4 (1 4 #<buffer  *rr-at-end*>) (1 4 1 4 1 4) nil t 3 (("the" -1 nil) modtime (4 . 7) modtime)))
(at-end undone "the" 4 nil (1 4 1 4 4 4))
(modified nil ("over THE hill and far away
!" 9 (6 9 #<buffer  *rr-modified*>) (6 9 5 10 6 9) nil t 3 (("the" -6 nil) (9 . 12) (28 . 29) modtime)))
(modified undone "over the hill and far away
" 28 nil (6 9 5 10 9 9))
(boundary nil ("over THE hill and far away
!" 9 (6 9 #<buffer  *rr-boundary*>) (6 9 5 10 6 9) nil t 3 (("the" -6 nil) (9 . 12) 29 nil (28 . 29) modtime)))
(boundary undone "over the hill and far away
!" 29 nil (6 9 5 10 9 9))
(adjacent-insert nil ("over b the hill and far away
" 8 (6 8 #<buffer  *rr-adjacent-insert*>) (6 8 5 9 6 8) nil t 3 (("a " -6 nil) (6 . 10) modtime)))
(adjacent-insert undone "over the hill and far away
" 6 nil (6 6 5 7 6 6))
(point-at-end nil ("over THE hill and far away
" 9 (6 9 #<buffer  *rr-point-at-end*>) (6 9 5 10 6 9) nil t 3 (("the" -6 nil) modtime (9 . 12) modtime)))
(point-at-end undone "over the hill and far away
" 9 nil (6 9 5 10 9 9))
(undo-off nil ("over THE hill and far away
" 9 (6 9 #<buffer  *rr-undo-off*>) (6 9 5 10 6 9) nil t 3 t))
(undo-global nil ("over THE hill and far away
" 9 (6 9 #<buffer  *rr-undo-global*>) (6 9 5 10 6 9) nil t 3 (("the" -6 nil) modtime (9 . 12) modtime)))
(undo-global undone "over the hill and far away
" 9 nil (6 9 5 10 9 9))
(narrow nil ("er THE hill " 9 (6 9 #<buffer  *rr-narrow*>) (6 9 5 10 6 9) nil t 3 (("the" -6 nil) modtime (9 . 12) modtime)))
(narrow undone "er the hill " 9 nil (6 9 5 10 9 9))
(read-only-buffer (buffer-read-only #<buffer  *rr-read-only-buffer*>) ("over the hill and far away
" 9 (6 9 #<buffer  *rr-read-only-buffer*>) (6 9 5 10 6 9) nil nil 0 nil))
(read-only-text (text-read-only) ("over the hill and far away
" 9 (6 9 #<buffer  *rr-read-only-text*>) (6 9 5 10 6 9) ((0 6 nil) (6 7 (read-only t)) (7 27 nil)) t 0 ((nil read-only nil 7 . 8) modtime)))
(props-inside nil ("over THE hill and far away
" 9 (6 9 #<buffer  *rr-props-inside*>) (6 9 5 10 6 9) nil t 4 ((nil face bold 6 . 8) ("the" -6 ((0 2 (face bold)) (2 3 nil))) (9 . 12) (nil face nil 6 . 8) modtime)))
(props-inside undone "over the hill and far away
" 9 ((0 5 nil) (5 7 (face nil)) (7 8 nil) (8 27 nil)) (6 9 5 10 9 9))
(props-elsewhere nil ("over THE hill and far away
" 9 (6 9 #<buffer  *rr-props-elsewhere*>) (6 9 5 10 6 9) ((0 5 nil) (5 8 nil) (8 14 nil) (14 19 (face bold)) (19 27 nil)) t 4 (("the" -6 nil) (9 . 12) (nil face nil 15 . 20) modtime)))
(props-elsewhere undone "over the hill and far away
" 9 ((0 5 nil) (5 8 nil) (8 14 nil) (14 19 (face nil)) (19 27 nil)) (6 9 5 10 9 9))
(props-newtext nil ("over THE hill and far away
" 9 (6 9 #<buffer  *rr-props-newtext*>) (6 9 5 10 6 9) ((0 5 nil) (5 8 (face italic)) (8 27 nil)) t 3 (("the" -6 nil) modtime (9 . 12) modtime)))
(props-newtext undone "over the hill and far away
" 9 nil (6 9 5 10 9 9))
(overlay nil ("over THE hill and far away
" 9 (6 9 #<buffer  *rr-overlay*>) (6 9 5 10 6 9) nil t 3 (("the" -6 nil) modtime (9 . 12) modtime)))
(overlay undone "over the hill and far away
" 9 nil (6 9 5 10 9 9))
(mb-old nil ("これはbookです
" 8 (4 8 #<buffer  *rr-mb-old*>) (4 8 3 9 4 8) nil t 3 (("本" -4 nil) modtime (5 . 9) modtime)))
(mb-old undone "これは本です
" 5 nil (4 5 3 6 5 5))
(mb-new nil ("over その hill and far away
" 8 (6 8 #<buffer  *rr-mb-new*>) (6 8 5 9 6 8) nil t 3 (("the" -6 nil) modtime (9 . 11) modtime)))
(mb-new undone "over the hill and far away
" 9 nil (6 9 5 10 9 9))
(mb-buffer-ascii nil ("日本 THE 語
" 7 (4 7 #<buffer  *rr-mb-buffer-ascii*>) (4 7 3 8 4 7) nil t 3 (("the" -4 nil) modtime (7 . 10) modtime)))
(mb-buffer-ascii undone "日本 the 語
" 7 nil (4 7 3 8 7 7))
(unibyte nil ("over THE hill and far away
" 9 (6 9 #<buffer  *rr-unibyte*>) (6 9 5 10 6 9) nil t 3 (("the" -6 nil) modtime (9 . 12) modtime)))
(unibyte undone "over the hill and far away
" 9 nil (6 9 5 10 9 9))
(hooks nil ("over THE hill and far away
" 9 (6 9 #<buffer  *rr-hooks*>) (6 9 5 10 6 9) nil t 3 (("the" -6 nil) modtime (9 . 12) modtime)))
(hooks undone "over the hill and far away
" 9 nil (6 9 5 10 9 9))
(combine nil ("over THE hill and far away
" 9 (6 9 #<buffer  *rr-combine*>) (6 9 5 10 6 9) nil t 3 (("the" -6 nil) modtime (9 . 12) modtime)))
(combine undone "over the hill and far away
" 9 nil (6 9 5 10 9 9))
(in-combine nil ("over THE hill and far away
" 9 (6 9 #<buffer  *rr-in-combine*>) (6 9 5 10 6 9) nil t 3 (("the" -6 nil) modtime (9 . 12) modtime)))
(in-combine undone "over the hill and far away
" 9 nil (6 9 5 10 9 9))
(log ((before 6 9) (after 6 9 3) (before 6 6) (after 6 9 0) (before 9 12) (after 9 9 3) (combined 6 9 3) (combined 6 9 0) (combined 9 9 3)))
(indirect "over THE hill and far away
" "over THE hill and far away
" (("the" -6 nil) (9 . 12)))
(advised nil ("over THE hill and far away
" 9 (6 9 #<buffer  *rr-advised*>) (6 9 5 10 6 9) nil t 3 (("the" -6 nil) modtime (9 . 12) modtime)))
(advised undone "over the hill and far away
" 9 nil (6 9 5 10 9 9))
(advice (("THE" t t)))
(loop 33525 "3639792dd8fad41f78f9a614f769ebf7" "e21b90fc7c952e83e61e853e255b0065")
