(log 28450 ("oneab é漢 two
" 9 t ((4 . 9) (1 . 9) modtime)) ((b 4 4 4 t) (a 4 5 0 5 t) (b 5 5 5 t) (a 5 6 0 6 t) (b 6 6 6 t) (a 6 7 0 7 t) (b 7 7 7 t) (a 7 8 0 8 t) (b 8 8 8 t) (a 8 9 0 9 t)))
(before-only nil ("oneab two
" 6 t ((4 . 6) (1 . 9) modtime)) ((b 4 4 4 t) (b 5 5 5 t)))
(after-only nil ("oneab two
" 6 t ((4 . 6) (1 . 9) modtime)) ((a 4 5 0 5 t) (a 5 6 0 6 t)))
(global nil ("onea two
" 5 t ((4 . 5) (1 . 9) modtime)) (local (b 4 4 4 t)))
(inhibit nil ("oneab two
" 6 t ((4 . 6) (1 . 9) modtime)) nil)
(move-point nil ("baone two
" 2 t ((1 . 2) (1 . 2) (1 . 9) modtime)) ((a 1 2 0 2 t) (a 1 2 0 2 t)))
(edit-before nil ("<><>oneab two
" 10 t ((9 . 10) (1 . 3) (6 . 7) (1 . 3) (1 . 9) modtime)) ((a 6 7 0 7 t) (a 9 10 0 10 t)))
(edit-after nil ("oneab two
!!" 6 t ((12 . 13) (5 . 6) (10 . 11) (4 . 5) (1 . 9) modtime)) nil)
(error-before ((error "no") nil nil) ("oneb two
" 5 t ((4 . 5) (1 . 9) modtime)) nil)
(error-after ((error "no") nil nil) ("oneab two
" 6 t ((4 . 6) (1 . 9) modtime)) nil)
(throw (1 nil) ("one two
" 4 t ((1 . 9) modtime)) nil)
(marker-in-hook 5 ("oneab two
" 6 t ((4 . 6) (1 . 9) modtime)) nil)
(property bold ("oneab two
" 6 t ((4 . 6) (nil face nil 1 . 3) (1 . 9) modtime)) ((a 4 5 0 5 t) (a 5 6 0 6 t)))
(overlay ((2 8)) ("oneab two
" 6 t ((4 . 6) (1 . 9) modtime)) ((a 4 5 0 5 t) (a 5 6 0 6 t)))
(narrow (1 7) ("oneab " 6 t ((4 . 6) (1 . 9) modtime)) ((a 4 5 0 5 t) (a 5 6 0 6 t)))
(switch-buffer ("par-sh-other" "a" "one two
") ("one two
" 4 t ((1 . 9) modtime)) nil)
(remove-self nil ("oneab two
" 6 t ((4 . 6) (1 . 9) modtime)) nil)
(unmodified nil ("oneab two
" 6 t ((4 . 6) modtime (1 . 9) modtime)) (first (b 4 4 4 t) (a 4 5 0 5 t) (b 5 5 5 t) (a 5 6 0 6 t)))
(undo "one two
" ("one two
" 4 t (("abc" 4) 7 nil (4 . 7) nil (1 . 9) modtime)) ((b 4 4 4 t) (a 4 5 0 5 t) (b 5 5 5 t) (a 5 6 0 6 t) (b 6 6 6 t) (a 6 7 0 7 t) (b 4 7 4 t) (a 4 4 3 4 t)))
(unibyte nil ("oneab two
" 6 t ((4 . 6) (apply set-buffer-multibyte t) (1 . 9) modtime)) ((b 4 4 4 t) (a 4 5 0 5 t) (b 5 5 5 t) (a 5 6 0 6 t)))
(elisp-mode ((0 nil 5 nil nil nil 0 nil nil nil nil) 0) ("one
(a)two
" 8 t ((5 . 8) (" " -5) (4 . 5) (1 . 9) 7 modtime)) ((a 4 5 0 5 t) (a 5 5 1 5 t) (a 5 6 0 6 t) (a 6 7 0 7 t) (a 7 8 0 8 t)))
