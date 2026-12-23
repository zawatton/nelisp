narrow-begv "^cd" t (4 6 buf)
narrow-begv "\\`cd" t (4 6 buf)
narrow-begv "cd$" t (4 6 buf)
narrow-begv "cd\\'" t (4 6 buf)
narrow-begv "$" nil nil
narrow-begv "\\'" nil nil
narrow-begv "^$" nil nil
narrow-begv "\\`\\'" nil nil
narrow-begv "^" t (4 4 buf)
narrow-begv "\\`" t (4 4 buf)
narrow-begv "\\=cd" t (4 6 buf)
narrow-begv "\\(c\\)\\(x\\)?d" t (4 6 4 5 buf)
narrow-begv "\\bcd" t (4 6 buf)
narrow-begv "\\<cd\\>" t (4 6 buf)
narrow-begv "[[:space:]]*" t (4 4 buf)
narrow-begv "[[:alnum:]]+" t (4 6 buf)
narrow-begv "" t (4 4 buf)
narrow-begv "c\\(d\\)\\'" t (4 6 5 6 buf)
narrow-midline "^cd" t (3 5 buf)
narrow-midline "\\`cd" t (3 5 buf)
narrow-midline "cd$" t (3 5 buf)
narrow-midline "cd\\'" t (3 5 buf)
narrow-midline "$" nil nil
narrow-midline "\\'" nil nil
narrow-midline "^$" nil nil
narrow-midline "\\`\\'" nil nil
narrow-midline "^" t (3 3 buf)
narrow-midline "\\`" t (3 3 buf)
narrow-midline "\\=cd" t (3 5 buf)
narrow-midline "\\(c\\)\\(x\\)?d" t (3 5 3 4 buf)
narrow-midline "\\bcd" t (3 5 buf)
narrow-midline "\\<cd\\>" t (3 5 buf)
narrow-midline "[[:space:]]*" t (3 3 buf)
narrow-midline "[[:alnum:]]+" t (3 5 buf)
narrow-midline "" t (3 3 buf)
narrow-midline "c\\(d\\)\\'" t (3 5 4 5 buf)
narrow-zv "^cd" nil nil
narrow-zv "\\`cd" nil nil
narrow-zv "cd$" nil nil
narrow-zv "cd\\'" nil nil
narrow-zv "$" t (5 5 buf)
narrow-zv "\\'" t (5 5 buf)
narrow-zv "^$" nil nil
narrow-zv "\\`\\'" nil nil
narrow-zv "^" nil nil
narrow-zv "\\`" nil nil
narrow-zv "\\=cd" nil nil
narrow-zv "\\(c\\)\\(x\\)?d" nil nil
narrow-zv "\\bcd" nil nil
narrow-zv "\\<cd\\>" nil nil
narrow-zv "[[:space:]]*" t (5 5 buf)
narrow-zv "[[:alnum:]]+" nil nil
narrow-zv "" t (5 5 buf)
narrow-zv "c\\(d\\)\\'" nil nil
narrow-zv-line "^cd" nil nil
narrow-zv-line "\\`cd" nil nil
narrow-zv-line "cd$" nil nil
narrow-zv-line "cd\\'" nil nil
narrow-zv-line "$" t (6 6 buf)
narrow-zv-line "\\'" t (6 6 buf)
narrow-zv-line "^$" nil nil
narrow-zv-line "\\`\\'" nil nil
narrow-zv-line "^" nil nil
narrow-zv-line "\\`" nil nil
narrow-zv-line "\\=cd" nil nil
narrow-zv-line "\\(c\\)\\(x\\)?d" nil nil
narrow-zv-line "\\bcd" nil nil
narrow-zv-line "\\<cd\\>" nil nil
narrow-zv-line "[[:space:]]*" t (6 6 buf)
narrow-zv-line "[[:alnum:]]+" nil nil
narrow-zv-line "" t (6 6 buf)
narrow-zv-line "c\\(d\\)\\'" nil nil
narrow-gap "^cdef\\'" t (3 7 buf)
narrow-gap "\\`cdef$" t (3 7 buf)
narrow-gap "cd\\(ef\\)" t (3 7 5 7 buf)
narrow-multibyte "^うえ" t (3 5 buf)
narrow-multibyte "\\`う\\(え\\)お\\'" t (3 6 4 5 buf)
narrow-multibyte "うえお$" t (3 6 buf)
narrow-multibyte "...\\'" t (3 6 buf)
narrow-multibyte "[[:alnum:]]+$" t (3 6 buf)
plain-bob "^cd" t (1 3 buf)
plain-bob "\\`cd" t (1 3 buf)
plain-bob "cd$" t (1 3 buf)
plain-bob "cd\\'" nil nil
plain-bob "$" nil nil
plain-bob "\\'" nil nil
plain-bob "^$" nil nil
plain-bob "\\`\\'" nil nil
plain-bob "^" t (1 1 buf)
plain-bob "\\`" t (1 1 buf)
plain-bob "\\=cd" t (1 3 buf)
plain-bob "\\(c\\)\\(x\\)?d" t (1 3 1 2 buf)
plain-bob "\\bcd" t (1 3 buf)
plain-bob "\\<cd\\>" t (1 3 buf)
plain-bob "[[:space:]]*" t (1 1 buf)
plain-bob "[[:alnum:]]+" t (1 3 buf)
plain-bob "" t (1 1 buf)
plain-bob "c\\(d\\)\\'" nil nil
plain-eob "^cd" nil nil
plain-eob "\\`cd" nil nil
plain-eob "cd$" nil nil
plain-eob "cd\\'" nil nil
plain-eob "$" t (3 3 buf)
plain-eob "\\'" t (3 3 buf)
plain-eob "^$" nil nil
plain-eob "\\`\\'" nil nil
plain-eob "^" nil nil
plain-eob "\\`" nil nil
plain-eob "\\=cd" nil nil
plain-eob "\\(c\\)\\(x\\)?d" nil nil
plain-eob "\\bcd" nil nil
plain-eob "\\<cd\\>" nil nil
plain-eob "[[:space:]]*" t (3 3 buf)
plain-eob "[[:alnum:]]+" nil nil
plain-eob "" t (3 3 buf)
plain-eob "c\\(d\\)\\'" nil nil
fold nil (nil nil t t) (1 4 buf)
fold-local nil nil nil
fold t (t t t t) (1 7 4 7 buf)
fold-local t t (1 7 buf)
syntax-modify (3 1 6 2) (1 2 buf)
syntax-switch (3 6 3 6) (1 6 buf)
syntax-property (4 2) (1 2 buf)
inhibit-modify (t (2 3)) (2 3)
inhibit-var (t (2 3)) (2 3)
looking-at-p (t (2 3)) (2 3)
miss-keeps (nil (2 3)) (2 3)
unmatched-groups (t (1 4 nil nil 3 4 #<buffer  *temp*>)) (1 4 nil nil 3 4 buf)
unibyte t (1 4 2 3 buf)
invalid (ERROR invalid-regexp "Unmatched ( or \\(") nil
after-invalid t (1 3 buf)
spaces-regexp (t (1 6 #<buffer  *temp*>)) (1 6 buf)
string-changed (nil t) (1 4 buf)
