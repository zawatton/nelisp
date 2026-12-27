((compr "gz") (t "hello
wörld
" (text-mode "hello
wörld
" "c.txt.gz") "hello
wörld
more
"))
((compr "bz2") (t "hello
wörld
" (text-mode "hello
wörld
" "c.txt.bz2") "hello
wörld
more
"))
((compr "xz") (t "hello
wörld
" (text-mode "hello
wörld
" "c.txt.xz") "hello
wörld
more
"))
((compr "zst") (t "hello
wörld
" (text-mode "hello
wörld
" "c.txt.zst") "hello
wörld
more
"))
((compr "Z") skip)
(compr-mode-name (emacs-lisp-mode nil))
(compr-save "a
b
")
(compr-part (3 "llo"))
(compr-info (t nil))
(recentf-add ("R/r3" "R/r6" "R/r5" "R/r4" "R/r2" "R/r1" "R/r0"))
(recentf-exclude ("R/r3" "R/r0"))
(recentf-save (t nil ("R/r0" "R/r1" "R/nope")))
(recentf-cleanup ("R/r0" "R/r1"))
(recentf-find ("R/r5" "R/r0" "R/r1"))
(recentf-remove ("R/r5" "R/r0" "R/r1"))
(bookmark-set (("four") "R/r4" 2 nil nil))
(bookmark-jump ("R/r4" 2))
(bookmark-location "R/r4")
(bookmark-save-load ("four"))
(bookmark-rename ("quatre"))
(bookmark-delete nil)
(bookmark-missing (error "Invalid bookmark nope"))
(dired-basic (dired-mode ("." ".." ".hidden" "f1" "sub") "R/d/" "d"))
(dired-goto ("R/d/f1" "f1" ("f1")))
(dired-mark (("R/d/f1") ("R/d/f1")))
(dired-toggle (".hidden" "sub"))
(dired-flag-delete (nil ("." ".." "f1" "sub")))
(dired-create ("." ".." "f1" "new" "nf" "sub"))
(dired-copy (t "abc"))
(dired-rename (nil t))
(dired-recursive-delete nil)
(dired-wild ("R/d/" ("f1" "f3")))
(dired-files ("f1" "f3"))
