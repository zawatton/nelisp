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
thrice "ab" ((t (1 3 buf)) (t (1 3 buf)) (t (1 3 buf))) (1 3 buf)
thrice "a\\(b\\)\\(x\\)?" ((t (1 3 2 3 buf)) (t (1 3 2 3 buf)) (t (1 3 2 3 buf))) (1 3 2 3 buf)
thrice "x" ((nil (1 2)) (nil (1 2)) (nil (1 2))) (1 2)
thrice "a\\(x\\)*b\\(c\\)" ((t (1 4 nil nil 3 4 buf)) (t (1 4 nil nil 3 4 buf)) (t (1 4 nil nil 3 4 buf))) (1 4 nil nil 3 4 buf)
thrice "[a-z]+" ((t (1 4 buf)) (t (1 4 buf)) (t (1 4 buf))) (1 4 buf)
thrice "a.c$" ((t (1 4 buf)) (t (1 4 buf)) (t (1 4 buf))) (1 4 buf)
thrice "^ab" ((t (1 3 buf)) (t (1 3 buf)) (t (1 3 buf))) (1 3 buf)
thrice "\\`ab" ((t (1 3 buf)) (t (1 3 buf)) (t (1 3 buf))) (1 3 buf)
thrice "abc\\'" ((nil (1 2)) (nil (1 2)) (nil (1 2))) (1 2)
thrice "" ((t (1 1 buf)) (t (1 1 buf)) (t (1 1 buf))) (1 1 buf)
thrice "\\(?:ab\\)\\{1,2\\}" ((t (1 3 buf)) (t (1 3 buf)) (t (1 3 buf))) (1 3 buf)
thrice "[^x]*" ((t (1 8 buf)) (t (1 8 buf)) (t (1 8 buf))) (1 8 buf)
thrice "\\(a\\)\\1?" ((t (1 2 1 2 buf)) (t (1 2 1 2 buf)) (t (1 2 1 2 buf))) (1 2 1 2 buf)
gap 1 "^cd\\(e\\)" ((t (4 7 6 7 buf)) (t (4 7 6 7 buf)) (t (4 7 6 7 buf))) (4 7 6 7 buf)
gap 4 "^cd\\(e\\)" ((t (4 7 6 7 buf)) (t (4 7 6 7 buf)) (t (4 7 6 7 buf))) (4 7 6 7 buf)
gap 5 "^cd\\(e\\)" ((t (4 7 6 7 buf)) (t (4 7 6 7 buf)) (t (4 7 6 7 buf))) (4 7 6 7 buf)
gap 6 "^cd\\(e\\)" ((t (4 7 6 7 buf)) (t (4 7 6 7 buf)) (t (4 7 6 7 buf))) (4 7 6 7 buf)
gap 10 "^cd\\(e\\)" ((t (4 7 6 7 buf)) (t (4 7 6 7 buf)) (t (4 7 6 7 buf))) (4 7 6 7 buf)
gap 1 "f$" ((nil (1 2)) (nil (1 2)) (nil (1 2))) (1 2)
gap 4 "f$" ((nil (1 2)) (nil (1 2)) (nil (1 2))) (1 2)
gap 5 "f$" ((nil (1 2)) (nil (1 2)) (nil (1 2))) (1 2)
gap 6 "f$" ((nil (1 2)) (nil (1 2)) (nil (1 2))) (1 2)
gap 10 "f$" ((nil (1 2)) (nil (1 2)) (nil (1 2))) (1 2)
gap 1 "\\`" ((nil (1 2)) (nil (1 2)) (nil (1 2))) (1 2)
gap 4 "\\`" ((nil (1 2)) (nil (1 2)) (nil (1 2))) (1 2)
gap 5 "\\`" ((nil (1 2)) (nil (1 2)) (nil (1 2))) (1 2)
gap 6 "\\`" ((nil (1 2)) (nil (1 2)) (nil (1 2))) (1 2)
gap 10 "\\`" ((nil (1 2)) (nil (1 2)) (nil (1 2))) (1 2)
gap 1 "e" ((nil (1 2)) (nil (1 2)) (nil (1 2))) (1 2)
gap 4 "e" ((nil (1 2)) (nil (1 2)) (nil (1 2))) (1 2)
gap 5 "e" ((nil (1 2)) (nil (1 2)) (nil (1 2))) (1 2)
gap 6 "e" ((nil (1 2)) (nil (1 2)) (nil (1 2))) (1 2)
gap 10 "e" ((nil (1 2)) (nil (1 2)) (nil (1 2))) (1 2)
gap 1 "d\\(x\\)?" ((nil (1 2)) (nil (1 2)) (nil (1 2))) (1 2)
gap 4 "d\\(x\\)?" ((nil (1 2)) (nil (1 2)) (nil (1 2))) (1 2)
gap 5 "d\\(x\\)?" ((nil (1 2)) (nil (1 2)) (nil (1 2))) (1 2)
gap 6 "d\\(x\\)?" ((nil (1 2)) (nil (1 2)) (nil (1 2))) (1 2)
gap 10 "d\\(x\\)?" ((nil (1 2)) (nil (1 2)) (nil (1 2))) (1 2)
gap 1 "\n\\(g\\)" ((nil (1 2)) (nil (1 2)) (nil (1 2))) (1 2)
gap 4 "\n\\(g\\)" ((nil (1 2)) (nil (1 2)) (nil (1 2))) (1 2)
gap 5 "\n\\(g\\)" ((nil (1 2)) (nil (1 2)) (nil (1 2))) (1 2)
gap 6 "\n\\(g\\)" ((nil (1 2)) (nil (1 2)) (nil (1 2))) (1 2)
gap 10 "\n\\(g\\)" ((nil (1 2)) (nil (1 2)) (nil (1 2))) (1 2)
thrice-eob (((t (3 3 buf)) (t (3 3 buf)) (t (3 3 buf))) ((nil (1 2)) (nil (1 2)) (nil (1 2)))) (1 2)
thrice-multibyte (((t (3 6 4 5 buf)) (t (3 6 4 5 buf)) (t (3 6 4 5 buf))) ((nil (1 2)) (nil (1 2)) (nil (1 2))) ((t (3 8 buf)) (t (3 8 buf)) (t (3 8 buf)))) (3 8 buf)
thrice-multibyte-gap (((t (3 6 5 6 buf)) (t (3 6 5 6 buf)) (t (3 6 5 6 buf))) ((t (3 8 buf)) (t (3 8 buf)) (t (3 8 buf)))) (3 8 buf)
thrice-fold (((t (1 7 4 7 buf)) (t (1 7 4 7 buf)) (t (1 7 4 7 buf))) ((nil (1 2)) (nil (1 2)) (nil (1 2))) ((t (1 7 4 7 buf)) (t (1 7 4 7 buf)) (t (1 7 4 7 buf))) ((nil (1 2)) (nil (1 2)) (nil (1 2)))) (1 2)
thrice-unibyte ((t (1 4 2 3 buf)) (t (1 4 2 3 buf)) (t (1 4 2 3 buf))) (1 4 2 3 buf)
aset-after-warm (((nil (1 2)) (nil (1 2)) (nil (1 2))) ((t (1 4 2 3 buf)) (t (1 4 2 3 buf)) (t (1 4 2 3 buf))) ((nil (1 2)) (nil (1 2)) (nil (1 2)))) (1 2)
fresh-strings (t t nil nil) (1 4 buf)
case-table (((t (1 4 buf)) (t (1 4 buf)) (t (1 4 buf))) ((t (1 4 buf)) (t (1 4 buf)) (t (1 4 buf))) ((t (1 4 buf)) (t (1 4 buf)) (t (1 4 buf))) ((t (1 4 buf)) (t (1 4 buf)) (t (1 4 buf)))) (1 4 buf)
syntax-warm (((t (1 4 3 4 buf)) (t (1 4 3 4 buf)) (t (1 4 3 4 buf))) ((t (1 6 buf)) (t (1 6 buf)) (t (1 6 buf))) ((t (1 4 3 4 buf)) (t (1 4 3 4 buf)) (t (1 4 3 4 buf)))) (1 4 3 4 buf)
warm-inhibit (t t (2 3) t (2 3)) (2 3)
warm-non-string (ERROR wrong-type-argument stringp 5) nil
warm-arity wrong-number-of-arguments nil
warm-spaces (((nil (1 2)) (nil (1 2)) (nil (1 2))) ((t (1 6 buf)) (t (1 6 buf)) (t (1 6 buf))) ((nil (1 2)) (nil (1 2)) (nil (1 2)))) (1 2)
declined-warm (((t (1 4 buf)) (t (1 4 buf)) (t (1 4 buf))) ((nil (1 2)) (nil (1 2)) (nil (1 2))) ((t (4 7 buf)) (t (4 7 buf)) (t (4 7 buf)))) (4 7 buf)
declined-compiled ((t (1 4 buf)) (t (1 4 buf)) (t (1 4 buf))) (1 4 buf)
declined-funcall ((t t (t nil) (1 4 buf)) (t t (t nil) (1 4 buf)) (t t (t nil) (1 4 buf))) (1 4 buf)
declined-inhibit (t t (2 3)) (2 3)
declined-errors ((wrong-type-argument stringp 5) invalid-regexp invalid-regexp wrong-number-of-arguments) nil
narrow-thrice 1 "^う" (((t (4 5 buf)) (t (4 5 buf)) (t (4 5 buf))) ((nil (1 2)) (nil (1 2)) (nil (1 2))) ((nil (1 2)) (nil (1 2)) (nil (1 2)))) (1 2)
narrow-thrice 2 "^う" (((t (4 5 buf)) (t (4 5 buf)) (t (4 5 buf))) ((nil (1 2)) (nil (1 2)) (nil (1 2))) ((nil (1 2)) (nil (1 2)) (nil (1 2)))) (1 2)
narrow-thrice 3 "^う" (((t (4 5 buf)) (t (4 5 buf)) (t (4 5 buf))) ((nil (1 2)) (nil (1 2)) (nil (1 2))) ((nil (1 2)) (nil (1 2)) (nil (1 2)))) (1 2)
narrow-thrice 4 "^う" (((t (4 5 buf)) (t (4 5 buf)) (t (4 5 buf))) ((nil (1 2)) (nil (1 2)) (nil (1 2))) ((nil (1 2)) (nil (1 2)) (nil (1 2)))) (1 2)
narrow-thrice 5 "^う" (((t (4 5 buf)) (t (4 5 buf)) (t (4 5 buf))) ((nil (1 2)) (nil (1 2)) (nil (1 2))) ((nil (1 2)) (nil (1 2)) (nil (1 2)))) (1 2)
narrow-thrice 6 "^う" (((t (4 5 buf)) (t (4 5 buf)) (t (4 5 buf))) ((nil (1 2)) (nil (1 2)) (nil (1 2))) ((nil (1 2)) (nil (1 2)) (nil (1 2)))) (1 2)
narrow-thrice 9 "^う" (((t (4 5 buf)) (t (4 5 buf)) (t (4 5 buf))) ((nil (1 2)) (nil (1 2)) (nil (1 2))) ((nil (1 2)) (nil (1 2)) (nil (1 2)))) (1 2)
narrow-thrice 1 "\\`う\\(え\\)\\(x\\)?" (((t (4 6 5 6 buf)) (t (4 6 5 6 buf)) (t (4 6 5 6 buf))) ((nil (1 2)) (nil (1 2)) (nil (1 2))) ((nil (1 2)) (nil (1 2)) (nil (1 2)))) (1 2)
narrow-thrice 2 "\\`う\\(え\\)\\(x\\)?" (((t (4 6 5 6 buf)) (t (4 6 5 6 buf)) (t (4 6 5 6 buf))) ((nil (1 2)) (nil (1 2)) (nil (1 2))) ((nil (1 2)) (nil (1 2)) (nil (1 2)))) (1 2)
narrow-thrice 3 "\\`う\\(え\\)\\(x\\)?" (((t (4 6 5 6 buf)) (t (4 6 5 6 buf)) (t (4 6 5 6 buf))) ((nil (1 2)) (nil (1 2)) (nil (1 2))) ((nil (1 2)) (nil (1 2)) (nil (1 2)))) (1 2)
narrow-thrice 4 "\\`う\\(え\\)\\(x\\)?" (((t (4 6 5 6 buf)) (t (4 6 5 6 buf)) (t (4 6 5 6 buf))) ((nil (1 2)) (nil (1 2)) (nil (1 2))) ((nil (1 2)) (nil (1 2)) (nil (1 2)))) (1 2)
narrow-thrice 5 "\\`う\\(え\\)\\(x\\)?" (((t (4 6 5 6 buf)) (t (4 6 5 6 buf)) (t (4 6 5 6 buf))) ((nil (1 2)) (nil (1 2)) (nil (1 2))) ((nil (1 2)) (nil (1 2)) (nil (1 2)))) (1 2)
narrow-thrice 6 "\\`う\\(え\\)\\(x\\)?" (((t (4 6 5 6 buf)) (t (4 6 5 6 buf)) (t (4 6 5 6 buf))) ((nil (1 2)) (nil (1 2)) (nil (1 2))) ((nil (1 2)) (nil (1 2)) (nil (1 2)))) (1 2)
narrow-thrice 9 "\\`う\\(え\\)\\(x\\)?" (((t (4 6 5 6 buf)) (t (4 6 5 6 buf)) (t (4 6 5 6 buf))) ((nil (1 2)) (nil (1 2)) (nil (1 2))) ((nil (1 2)) (nil (1 2)) (nil (1 2)))) (1 2)
narrow-thrice 1 "え\\(お\\)$" (((nil (1 2)) (nil (1 2)) (nil (1 2))) ((t (5 7 6 7 buf)) (t (5 7 6 7 buf)) (t (5 7 6 7 buf))) ((nil (1 2)) (nil (1 2)) (nil (1 2)))) (1 2)
narrow-thrice 2 "え\\(お\\)$" (((nil (1 2)) (nil (1 2)) (nil (1 2))) ((t (5 7 6 7 buf)) (t (5 7 6 7 buf)) (t (5 7 6 7 buf))) ((nil (1 2)) (nil (1 2)) (nil (1 2)))) (1 2)
narrow-thrice 3 "え\\(お\\)$" (((nil (1 2)) (nil (1 2)) (nil (1 2))) ((t (5 7 6 7 buf)) (t (5 7 6 7 buf)) (t (5 7 6 7 buf))) ((nil (1 2)) (nil (1 2)) (nil (1 2)))) (1 2)
narrow-thrice 4 "え\\(お\\)$" (((nil (1 2)) (nil (1 2)) (nil (1 2))) ((t (5 7 6 7 buf)) (t (5 7 6 7 buf)) (t (5 7 6 7 buf))) ((nil (1 2)) (nil (1 2)) (nil (1 2)))) (1 2)
narrow-thrice 5 "え\\(お\\)$" (((nil (1 2)) (nil (1 2)) (nil (1 2))) ((t (5 7 6 7 buf)) (t (5 7 6 7 buf)) (t (5 7 6 7 buf))) ((nil (1 2)) (nil (1 2)) (nil (1 2)))) (1 2)
narrow-thrice 6 "え\\(お\\)$" (((nil (1 2)) (nil (1 2)) (nil (1 2))) ((t (5 7 6 7 buf)) (t (5 7 6 7 buf)) (t (5 7 6 7 buf))) ((nil (1 2)) (nil (1 2)) (nil (1 2)))) (1 2)
narrow-thrice 9 "え\\(お\\)$" (((nil (1 2)) (nil (1 2)) (nil (1 2))) ((t (5 7 6 7 buf)) (t (5 7 6 7 buf)) (t (5 7 6 7 buf))) ((nil (1 2)) (nil (1 2)) (nil (1 2)))) (1 2)
narrow-thrice 1 "\\`" (((t (4 4 buf)) (t (4 4 buf)) (t (4 4 buf))) ((nil (1 2)) (nil (1 2)) (nil (1 2))) ((nil (1 2)) (nil (1 2)) (nil (1 2)))) (1 2)
narrow-thrice 2 "\\`" (((t (4 4 buf)) (t (4 4 buf)) (t (4 4 buf))) ((nil (1 2)) (nil (1 2)) (nil (1 2))) ((nil (1 2)) (nil (1 2)) (nil (1 2)))) (1 2)
narrow-thrice 3 "\\`" (((t (4 4 buf)) (t (4 4 buf)) (t (4 4 buf))) ((nil (1 2)) (nil (1 2)) (nil (1 2))) ((nil (1 2)) (nil (1 2)) (nil (1 2)))) (1 2)
narrow-thrice 4 "\\`" (((t (4 4 buf)) (t (4 4 buf)) (t (4 4 buf))) ((nil (1 2)) (nil (1 2)) (nil (1 2))) ((nil (1 2)) (nil (1 2)) (nil (1 2)))) (1 2)
narrow-thrice 5 "\\`" (((t (4 4 buf)) (t (4 4 buf)) (t (4 4 buf))) ((nil (1 2)) (nil (1 2)) (nil (1 2))) ((nil (1 2)) (nil (1 2)) (nil (1 2)))) (1 2)
narrow-thrice 6 "\\`" (((t (4 4 buf)) (t (4 4 buf)) (t (4 4 buf))) ((nil (1 2)) (nil (1 2)) (nil (1 2))) ((nil (1 2)) (nil (1 2)) (nil (1 2)))) (1 2)
narrow-thrice 9 "\\`" (((t (4 4 buf)) (t (4 4 buf)) (t (4 4 buf))) ((nil (1 2)) (nil (1 2)) (nil (1 2))) ((nil (1 2)) (nil (1 2)) (nil (1 2)))) (1 2)
narrow-thrice 1 "$" (((nil (1 2)) (nil (1 2)) (nil (1 2))) ((nil (1 2)) (nil (1 2)) (nil (1 2))) ((t (7 7 buf)) (t (7 7 buf)) (t (7 7 buf)))) (7 7 buf)
narrow-thrice 2 "$" (((nil (1 2)) (nil (1 2)) (nil (1 2))) ((nil (1 2)) (nil (1 2)) (nil (1 2))) ((t (7 7 buf)) (t (7 7 buf)) (t (7 7 buf)))) (7 7 buf)
narrow-thrice 3 "$" (((nil (1 2)) (nil (1 2)) (nil (1 2))) ((nil (1 2)) (nil (1 2)) (nil (1 2))) ((t (7 7 buf)) (t (7 7 buf)) (t (7 7 buf)))) (7 7 buf)
narrow-thrice 4 "$" (((nil (1 2)) (nil (1 2)) (nil (1 2))) ((nil (1 2)) (nil (1 2)) (nil (1 2))) ((t (7 7 buf)) (t (7 7 buf)) (t (7 7 buf)))) (7 7 buf)
narrow-thrice 5 "$" (((nil (1 2)) (nil (1 2)) (nil (1 2))) ((nil (1 2)) (nil (1 2)) (nil (1 2))) ((t (7 7 buf)) (t (7 7 buf)) (t (7 7 buf)))) (7 7 buf)
narrow-thrice 6 "$" (((nil (1 2)) (nil (1 2)) (nil (1 2))) ((nil (1 2)) (nil (1 2)) (nil (1 2))) ((t (7 7 buf)) (t (7 7 buf)) (t (7 7 buf)))) (7 7 buf)
narrow-thrice 9 "$" (((nil (1 2)) (nil (1 2)) (nil (1 2))) ((nil (1 2)) (nil (1 2)) (nil (1 2))) ((t (7 7 buf)) (t (7 7 buf)) (t (7 7 buf)))) (7 7 buf)
narrow-thrice 1 "\\'" (((nil (1 2)) (nil (1 2)) (nil (1 2))) ((nil (1 2)) (nil (1 2)) (nil (1 2))) ((t (7 7 buf)) (t (7 7 buf)) (t (7 7 buf)))) (7 7 buf)
narrow-thrice 2 "\\'" (((nil (1 2)) (nil (1 2)) (nil (1 2))) ((nil (1 2)) (nil (1 2)) (nil (1 2))) ((t (7 7 buf)) (t (7 7 buf)) (t (7 7 buf)))) (7 7 buf)
narrow-thrice 3 "\\'" (((nil (1 2)) (nil (1 2)) (nil (1 2))) ((nil (1 2)) (nil (1 2)) (nil (1 2))) ((t (7 7 buf)) (t (7 7 buf)) (t (7 7 buf)))) (7 7 buf)
narrow-thrice 4 "\\'" (((nil (1 2)) (nil (1 2)) (nil (1 2))) ((nil (1 2)) (nil (1 2)) (nil (1 2))) ((t (7 7 buf)) (t (7 7 buf)) (t (7 7 buf)))) (7 7 buf)
narrow-thrice 5 "\\'" (((nil (1 2)) (nil (1 2)) (nil (1 2))) ((nil (1 2)) (nil (1 2)) (nil (1 2))) ((t (7 7 buf)) (t (7 7 buf)) (t (7 7 buf)))) (7 7 buf)
narrow-thrice 6 "\\'" (((nil (1 2)) (nil (1 2)) (nil (1 2))) ((nil (1 2)) (nil (1 2)) (nil (1 2))) ((t (7 7 buf)) (t (7 7 buf)) (t (7 7 buf)))) (7 7 buf)
narrow-thrice 9 "\\'" (((nil (1 2)) (nil (1 2)) (nil (1 2))) ((nil (1 2)) (nil (1 2)) (nil (1 2))) ((t (7 7 buf)) (t (7 7 buf)) (t (7 7 buf)))) (7 7 buf)
narrow-thrice 1 "[^x]+\\'" (((t (4 7 buf)) (t (4 7 buf)) (t (4 7 buf))) ((t (5 7 buf)) (t (5 7 buf)) (t (5 7 buf))) ((nil (1 2)) (nil (1 2)) (nil (1 2)))) (1 2)
narrow-thrice 2 "[^x]+\\'" (((t (4 7 buf)) (t (4 7 buf)) (t (4 7 buf))) ((t (5 7 buf)) (t (5 7 buf)) (t (5 7 buf))) ((nil (1 2)) (nil (1 2)) (nil (1 2)))) (1 2)
narrow-thrice 3 "[^x]+\\'" (((t (4 7 buf)) (t (4 7 buf)) (t (4 7 buf))) ((t (5 7 buf)) (t (5 7 buf)) (t (5 7 buf))) ((nil (1 2)) (nil (1 2)) (nil (1 2)))) (1 2)
narrow-thrice 4 "[^x]+\\'" (((t (4 7 buf)) (t (4 7 buf)) (t (4 7 buf))) ((t (5 7 buf)) (t (5 7 buf)) (t (5 7 buf))) ((nil (1 2)) (nil (1 2)) (nil (1 2)))) (1 2)
narrow-thrice 5 "[^x]+\\'" (((t (4 7 buf)) (t (4 7 buf)) (t (4 7 buf))) ((t (5 7 buf)) (t (5 7 buf)) (t (5 7 buf))) ((nil (1 2)) (nil (1 2)) (nil (1 2)))) (1 2)
narrow-thrice 6 "[^x]+\\'" (((t (4 7 buf)) (t (4 7 buf)) (t (4 7 buf))) ((t (5 7 buf)) (t (5 7 buf)) (t (5 7 buf))) ((nil (1 2)) (nil (1 2)) (nil (1 2)))) (1 2)
narrow-thrice 9 "[^x]+\\'" (((t (4 7 buf)) (t (4 7 buf)) (t (4 7 buf))) ((t (5 7 buf)) (t (5 7 buf)) (t (5 7 buf))) ((nil (1 2)) (nil (1 2)) (nil (1 2)))) (1 2)
narrow-thrice 1 "うえ\\(お\\)\\'" (((t (4 7 6 7 buf)) (t (4 7 6 7 buf)) (t (4 7 6 7 buf))) ((nil (1 2)) (nil (1 2)) (nil (1 2))) ((nil (1 2)) (nil (1 2)) (nil (1 2)))) (1 2)
narrow-thrice 2 "うえ\\(お\\)\\'" (((t (4 7 6 7 buf)) (t (4 7 6 7 buf)) (t (4 7 6 7 buf))) ((nil (1 2)) (nil (1 2)) (nil (1 2))) ((nil (1 2)) (nil (1 2)) (nil (1 2)))) (1 2)
narrow-thrice 3 "うえ\\(お\\)\\'" (((t (4 7 6 7 buf)) (t (4 7 6 7 buf)) (t (4 7 6 7 buf))) ((nil (1 2)) (nil (1 2)) (nil (1 2))) ((nil (1 2)) (nil (1 2)) (nil (1 2)))) (1 2)
narrow-thrice 4 "うえ\\(お\\)\\'" (((t (4 7 6 7 buf)) (t (4 7 6 7 buf)) (t (4 7 6 7 buf))) ((nil (1 2)) (nil (1 2)) (nil (1 2))) ((nil (1 2)) (nil (1 2)) (nil (1 2)))) (1 2)
narrow-thrice 5 "うえ\\(お\\)\\'" (((t (4 7 6 7 buf)) (t (4 7 6 7 buf)) (t (4 7 6 7 buf))) ((nil (1 2)) (nil (1 2)) (nil (1 2))) ((nil (1 2)) (nil (1 2)) (nil (1 2)))) (1 2)
narrow-thrice 6 "うえ\\(お\\)\\'" (((t (4 7 6 7 buf)) (t (4 7 6 7 buf)) (t (4 7 6 7 buf))) ((nil (1 2)) (nil (1 2)) (nil (1 2))) ((nil (1 2)) (nil (1 2)) (nil (1 2)))) (1 2)
narrow-thrice 9 "うえ\\(お\\)\\'" (((t (4 7 6 7 buf)) (t (4 7 6 7 buf)) (t (4 7 6 7 buf))) ((nil (1 2)) (nil (1 2)) (nil (1 2))) ((nil (1 2)) (nil (1 2)) (nil (1 2)))) (1 2)
narrow-thrice 1 ".\\(.\\)\\1?" (((t (4 6 5 6 buf)) (t (4 6 5 6 buf)) (t (4 6 5 6 buf))) ((t (5 7 6 7 buf)) (t (5 7 6 7 buf)) (t (5 7 6 7 buf))) ((nil (1 2)) (nil (1 2)) (nil (1 2)))) (1 2)
narrow-thrice 2 ".\\(.\\)\\1?" (((t (4 6 5 6 buf)) (t (4 6 5 6 buf)) (t (4 6 5 6 buf))) ((t (5 7 6 7 buf)) (t (5 7 6 7 buf)) (t (5 7 6 7 buf))) ((nil (1 2)) (nil (1 2)) (nil (1 2)))) (1 2)
narrow-thrice 3 ".\\(.\\)\\1?" (((t (4 6 5 6 buf)) (t (4 6 5 6 buf)) (t (4 6 5 6 buf))) ((t (5 7 6 7 buf)) (t (5 7 6 7 buf)) (t (5 7 6 7 buf))) ((nil (1 2)) (nil (1 2)) (nil (1 2)))) (1 2)
narrow-thrice 4 ".\\(.\\)\\1?" (((t (4 6 5 6 buf)) (t (4 6 5 6 buf)) (t (4 6 5 6 buf))) ((t (5 7 6 7 buf)) (t (5 7 6 7 buf)) (t (5 7 6 7 buf))) ((nil (1 2)) (nil (1 2)) (nil (1 2)))) (1 2)
narrow-thrice 5 ".\\(.\\)\\1?" (((t (4 6 5 6 buf)) (t (4 6 5 6 buf)) (t (4 6 5 6 buf))) ((t (5 7 6 7 buf)) (t (5 7 6 7 buf)) (t (5 7 6 7 buf))) ((nil (1 2)) (nil (1 2)) (nil (1 2)))) (1 2)
narrow-thrice 6 ".\\(.\\)\\1?" (((t (4 6 5 6 buf)) (t (4 6 5 6 buf)) (t (4 6 5 6 buf))) ((t (5 7 6 7 buf)) (t (5 7 6 7 buf)) (t (5 7 6 7 buf))) ((nil (1 2)) (nil (1 2)) (nil (1 2)))) (1 2)
narrow-thrice 9 ".\\(.\\)\\1?" (((t (4 6 5 6 buf)) (t (4 6 5 6 buf)) (t (4 6 5 6 buf))) ((t (5 7 6 7 buf)) (t (5 7 6 7 buf)) (t (5 7 6 7 buf))) ((nil (1 2)) (nil (1 2)) (nil (1 2)))) (1 2)
narrow-thrice 1 "x" (((nil (1 2)) (nil (1 2)) (nil (1 2))) ((nil (1 2)) (nil (1 2)) (nil (1 2))) ((nil (1 2)) (nil (1 2)) (nil (1 2)))) (1 2)
narrow-thrice 2 "x" (((nil (1 2)) (nil (1 2)) (nil (1 2))) ((nil (1 2)) (nil (1 2)) (nil (1 2))) ((nil (1 2)) (nil (1 2)) (nil (1 2)))) (1 2)
narrow-thrice 3 "x" (((nil (1 2)) (nil (1 2)) (nil (1 2))) ((nil (1 2)) (nil (1 2)) (nil (1 2))) ((nil (1 2)) (nil (1 2)) (nil (1 2)))) (1 2)
narrow-thrice 4 "x" (((nil (1 2)) (nil (1 2)) (nil (1 2))) ((nil (1 2)) (nil (1 2)) (nil (1 2))) ((nil (1 2)) (nil (1 2)) (nil (1 2)))) (1 2)
narrow-thrice 5 "x" (((nil (1 2)) (nil (1 2)) (nil (1 2))) ((nil (1 2)) (nil (1 2)) (nil (1 2))) ((nil (1 2)) (nil (1 2)) (nil (1 2)))) (1 2)
narrow-thrice 6 "x" (((nil (1 2)) (nil (1 2)) (nil (1 2))) ((nil (1 2)) (nil (1 2)) (nil (1 2))) ((nil (1 2)) (nil (1 2)) (nil (1 2)))) (1 2)
narrow-thrice 9 "x" (((nil (1 2)) (nil (1 2)) (nil (1 2))) ((nil (1 2)) (nil (1 2)) (nil (1 2))) ((nil (1 2)) (nil (1 2)) (nil (1 2)))) (1 2)
narrow-thrice 1 "^$" (((nil (1 2)) (nil (1 2)) (nil (1 2))) ((nil (1 2)) (nil (1 2)) (nil (1 2))) ((nil (1 2)) (nil (1 2)) (nil (1 2)))) (1 2)
narrow-thrice 2 "^$" (((nil (1 2)) (nil (1 2)) (nil (1 2))) ((nil (1 2)) (nil (1 2)) (nil (1 2))) ((nil (1 2)) (nil (1 2)) (nil (1 2)))) (1 2)
narrow-thrice 3 "^$" (((nil (1 2)) (nil (1 2)) (nil (1 2))) ((nil (1 2)) (nil (1 2)) (nil (1 2))) ((nil (1 2)) (nil (1 2)) (nil (1 2)))) (1 2)
narrow-thrice 4 "^$" (((nil (1 2)) (nil (1 2)) (nil (1 2))) ((nil (1 2)) (nil (1 2)) (nil (1 2))) ((nil (1 2)) (nil (1 2)) (nil (1 2)))) (1 2)
narrow-thrice 5 "^$" (((nil (1 2)) (nil (1 2)) (nil (1 2))) ((nil (1 2)) (nil (1 2)) (nil (1 2))) ((nil (1 2)) (nil (1 2)) (nil (1 2)))) (1 2)
narrow-thrice 6 "^$" (((nil (1 2)) (nil (1 2)) (nil (1 2))) ((nil (1 2)) (nil (1 2)) (nil (1 2))) ((nil (1 2)) (nil (1 2)) (nil (1 2)))) (1 2)
narrow-thrice 9 "^$" (((nil (1 2)) (nil (1 2)) (nil (1 2))) ((nil (1 2)) (nil (1 2)) (nil (1 2))) ((nil (1 2)) (nil (1 2)) (nil (1 2)))) (1 2)
narrow-ascii (1 4) "^ab" ((t (1 3 buf)) (t (1 3 buf)) (t (1 3 buf))) (1 3 buf)
narrow-ascii (4 7) "^ab" ((t (4 6 buf)) (t (4 6 buf)) (t (4 6 buf))) (4 6 buf)
narrow-ascii (2 3) "^ab" ((nil (1 2)) (nil (1 2)) (nil (1 2))) (1 2)
narrow-ascii (7 7) "^ab" ((nil (1 2)) (nil (1 2)) (nil (1 2))) (1 2)
narrow-ascii (1 4) "b\\(c\\)$" ((nil (1 2)) (nil (1 2)) (nil (1 2))) (1 2)
narrow-ascii (4 7) "b\\(c\\)$" ((nil (1 2)) (nil (1 2)) (nil (1 2))) (1 2)
narrow-ascii (2 3) "b\\(c\\)$" ((nil (1 2)) (nil (1 2)) (nil (1 2))) (1 2)
narrow-ascii (7 7) "b\\(c\\)$" ((nil (1 2)) (nil (1 2)) (nil (1 2))) (1 2)
narrow-ascii (1 4) "\\`abc\\'" ((t (1 4 buf)) (t (1 4 buf)) (t (1 4 buf))) (1 4 buf)
narrow-ascii (4 7) "\\`abc\\'" ((t (4 7 buf)) (t (4 7 buf)) (t (4 7 buf))) (4 7 buf)
narrow-ascii (2 3) "\\`abc\\'" ((nil (1 2)) (nil (1 2)) (nil (1 2))) (1 2)
narrow-ascii (7 7) "\\`abc\\'" ((nil (1 2)) (nil (1 2)) (nil (1 2))) (1 2)
narrow-ascii (1 4) "\\(?:ab\\)*" ((t (1 3 buf)) (t (1 3 buf)) (t (1 3 buf))) (1 3 buf)
narrow-ascii (4 7) "\\(?:ab\\)*" ((t (4 6 buf)) (t (4 6 buf)) (t (4 6 buf))) (4 6 buf)
narrow-ascii (2 3) "\\(?:ab\\)*" ((t (2 2 buf)) (t (2 2 buf)) (t (2 2 buf))) (2 2 buf)
narrow-ascii (7 7) "\\(?:ab\\)*" ((t (7 7 buf)) (t (7 7 buf)) (t (7 7 buf))) (7 7 buf)
narrow-ascii (1 4) "[a-z]+$" ((t (1 4 buf)) (t (1 4 buf)) (t (1 4 buf))) (1 4 buf)
narrow-ascii (4 7) "[a-z]+$" ((t (4 7 buf)) (t (4 7 buf)) (t (4 7 buf))) (4 7 buf)
narrow-ascii (2 3) "[a-z]+$" ((t (2 3 buf)) (t (2 3 buf)) (t (2 3 buf))) (2 3 buf)
narrow-ascii (7 7) "[a-z]+$" ((nil (1 2)) (nil (1 2)) (nil (1 2))) (1 2)
narrow-ascii (1 4) "c\\'" ((nil (1 2)) (nil (1 2)) (nil (1 2))) (1 2)
narrow-ascii (4 7) "c\\'" ((nil (1 2)) (nil (1 2)) (nil (1 2))) (1 2)
narrow-ascii (2 3) "c\\'" ((nil (1 2)) (nil (1 2)) (nil (1 2))) (1 2)
narrow-ascii (7 7) "c\\'" ((nil (1 2)) (nil (1 2)) (nil (1 2))) (1 2)
narrow-fold (((t (3 9 6 9 buf)) (t (3 9 6 9 buf)) (t (3 9 6 9 buf))) ((nil (1 2)) (nil (1 2)) (nil (1 2))) ((t (3 9 6 9 buf)) (t (3 9 6 9 buf)) (t (3 9 6 9 buf)))) (3 9 6 9 buf)
narrow-unibyte ((t (2 5 3 4 buf)) (t (2 5 3 4 buf)) (t (2 5 3 4 buf))) (2 5 3 4 buf)
narrow-rewiden (((t (3 5 buf)) (t (3 5 buf)) (t (3 5 buf))) ((nil (1 2)) (nil (1 2)) (nil (1 2))) ((t (3 6 buf)) (t (3 6 buf)) (t (3 6 buf)))) (3 6 buf)
rows-fold-alternate ((t (1 7 4 7 buf)) (nil nil) (t (1 7 4 7 buf)) (nil nil) (t (1 7 4 7 buf)) (nil nil) (t (1 7 4 7 buf)) (nil nil)) nil
rows-fresh-equal ((t (1 4 2 4 buf)) (t (1 4 2 4 buf)) (t (1 4 2 4 buf)) (t (1 4 2 4 buf)) (t (1 4 2 4 buf)) (t (1 4 2 4 buf))) (1 4 2 4 buf)
rows-rotation ((0 1050 4547) (1 1050 4547) (2 1050 4547)) (1 3 buf)
rows-aset ((t (1 4 2 3 buf)) (t (1 4 2 3 buf)) (nil t (1 4 2 3 buf)) (t (1 4 2 3 buf))) (1 4 2 3 buf)
