(ext (2 16)) ("" "" "")
(del (2 16)) (16 ("abcdef
ghijkl
mn
opqrst
" 1))
(delx (2 16)) ("" "" "")
(kill (2 16)) (("" "" "") ("abcdef
ghijkl
mn
opqrst
" 1))
(clear (2 16)) ("abcdef
ghijkl
mn
opqrst
" 1)
(open (2 16)) ("abcdef
ghijkl
mn
opqrst
" 2)
(string (2 16)) ("aXYbcdef
gXYhijkl
mXYn
opqrst
" 22)
(strins (2 16)) ("aébcdef
géhijkl
mén
opqrst
" 1)
(ws (2 16)) ("a    b
cd    e
f
" 1)
(ext (16 2)) ("")
(del (16 2)) (16 ("abcdef
ghijkl
mn
opqrst
" 1))
(delx (16 2)) ("")
(kill (16 2)) (("") ("abcdef
ghijkl
mn
opqrst
" 1))
(clear (16 2)) ("abcdef
ghijkl
mn
opqrst
" 1)
(open (16 2)) ("abcdef
ghijkl
mn
opqrst
" 16)
(string (16 2)) ("abcdef
ghijkl
mXYn
opqrst
" 18)
(strins (16 2)) ("abcdef
ghijkl
mén
opqrst
" 1)
(ws (16 2)) ("a    b
cd    e
f
" 1)
(ext (1 1)) ("")
(del (1 1)) (1 ("abcdef
ghijkl
mn
opqrst
" 1))
(delx (1 1)) ("")
(kill (1 1)) (("") ("abcdef
ghijkl
mn
opqrst
" 1))
(clear (1 1)) ("abcdef
ghijkl
mn
opqrst
" 1)
(open (1 1)) ("abcdef
ghijkl
mn
opqrst
" 1)
(string (1 1)) ("XYabcdef
ghijkl
mn
opqrst
" 3)
(strins (1 1)) ("éabcdef
ghijkl
mn
opqrst
" 1)
(ws (1 1)) ("a    b
cd    e
  f
" 1)
(ext (9 9)) ("")
(del (9 9)) (9 ("abcdef
ghijkl
mn
opqrst
" 1))
(delx (9 9)) ("")
(kill (9 9)) (("") ("abcdef
ghijkl
mn
opqrst
" 1))
(clear (9 9)) ("abcdef
ghijkl
mn
opqrst
" 1)
(open (9 9)) ("abcdef
ghijkl
mn
opqrst
" 9)
(string (9 9)) ("abcdef
gXYhijkl
mn
opqrst
" 11)
(strins (9 9)) ("abcdef
géhijkl
mn
opqrst
" 1)
(ws (9 9)) ("a    b
cd    e
  f
" 1)
(ext (3 24)) ("cdef" "ijkl" "    " "qrst")
(del (3 24)) (12 ("ab
gh
mn
op
" 1))
(delx (3 24)) ("cdef" "ijkl" "    " "qrst")
(kill (3 24)) (("cdef" "ijkl" "    " "qrst") ("ab
gh
mn
op
" 1))
(clear (3 24)) ("ab
gh
mn
op
" 1)
(open (3 24)) ("ab    cdef
gh    ijkl
mn
op    qrst
" 3)
(string (3 24)) ("abXY
ghXY
mnXY
opXY
" 20)
(strins (3 24)) ("abécdef
ghéijkl
mné
opéqrst
" 1)
(ws (3 24)) ("a b
cde
  f
" 1)
(ext (10 20)) ("" "" "")
(del (10 20)) (20 ("abcdef
ghijkl
mn
opqrst
" 1))
(delx (10 20)) ("" "" "")
(kill (10 20)) (("" "" "") ("abcdef
ghijkl
mn
opqrst
" 1))
(clear (10 20)) ("abcdef
ghijkl
mn
opqrst
" 1)
(open (10 20)) ("abcdef
ghijkl
mn
opqrst
" 10)
(string (10 20)) ("abcdef
ghXYijkl
mnXY
opXYqrst
" 26)
(strins (10 20)) ("abcdef
ghéijkl
mné
opéqrst
" 1)
(ws (10 20)) ("a    b
cde
  f
" 1)
yrect ("ab12
cd34
" 8)
yrect2 ("xy
abz
cd
ef" 13)
yank-rect ("aQbc
dRRef
" 9)
rect-mb ("表" "d")
rect-tab (("    " "ghij") ("a   b
cdef
" 1))
rect-num ("5 a
6 b
7 c
" 1)
rect-num-fmt ("  9|a
 10|b
 11|c
" 1)
rect-mark (nil 2)
apply-on ((1 1) (1 1) (1 1))
copy-rect ("" "" "")
spaces "   "
(sl nil) ("B
a
b
c
" 1)
(slf nil) ("a
b
B
c
" 1)
(sp nil) ("a

b
b2

c
" 1)
(spg nil) ("a

b

c
" 1)
(sf nil) ("z 1
y 10
x 2
" 1)
(snf nil) ("w -3
z 1
x 2
y 10
v 0x1F
" 1)
(sc nil) ("b1
c2
a3
" 1)
(rl nil) ("c
b
a
" 1)
(sl t) ("c
b
a
B
" 1)
(slf t) ("c
b
B
a
" 1)
(sp t) ("c

b
b2

a
" 1)
(spg t) ("c

b

a
" 1)
(sf t) ("x 2
y 10
z 1
" 1)
(snf t) ("x 2
y 10
z 1
w -3
v 0x1F
" 1)
(sc t) ("a3
c2
b1
" 1)
(rl t) ("c
b
a
" 1)
sf-short ("a
b c
" 1)
sl-mb ("ea
zz
éb
" 1)
sl-nonl ("a
b" 1)
sr ("a2 b1
c3 d4
" 1)
sr-key ("y=1;x=2;z=3;" 1)
sr-nomatch ("abc" 1)
sort-subr ("1 2 3 " 1)
sort-fold-var ("a
B
c
" 1)
canon (ERR void-function sort-numeric-base)
tc ("bacd" 3)
tc0 ("adcb" 4)
tc-neg ("acbd" 3)
tc-end (ERR wrong-type-argument number-or-marker-p nil)
tc-end2 ("abdc" 5)
tc-bob ("abcd" 1)
tw ("two one three" 8)
tw2 ("two three one" 14)
tw-neg ("two one three" 4)
tw0 ("three two one" 14)
tw-punct ("bar, foo" 9)
tw-end ("one" 1)
tl ("l2
l1
l3
" 7)
tl2 ("l2
l3
l1
" 10)
tl-neg ("l2
l1
l3
" 4)
tl-first ("l2
l1
" 7)
tl-last ("l2
l1
" 7)
ts ("(b) (a) (c)" 8)
ts2 ("bar foo baz" 8)
ts-err ("(b a)" 5)
tpara ("
b
a

c
" 6)
tsent ("Two.  One.  Three." 11)
transpose-regions ("efgcdabh" 6)
transpose-regions2 ("efgcdabh" 6)
transpose-regions-adj ("cdabefgh" 3)
transpose-regions-ov ("abcdefgh" 1)
transpose-markers (7 2 ("efgcdabh" 6))
transpose-undo ("abcdefgh" 1)
transpose-props (#("efcdab" 0 2 (b 2) 4 6 (a 1)) ((0 2 (b 2)) (2 4 nil) (4 6 (a 1))))
(tr (1 3 5 8) 1) (("efgcdabh" 6) ((1 . 8) ("abcdefg" . 1)))
(tr (1 3 5 8) 4) (("efgcdabh" 5) ((1 . 8) ("abcdefg" . 1)))
(tr (1 3 5 8) 9) (("efgcdabh" 9) ((1 . 8) ("abcdefg" . 1)))
(tr (1 3 3 5) 1) (("cdabefgh" 3) ((1 . 5) ("abcd" . 1)))
(tr (1 3 3 5) 4) (("cdabefgh" 2) ((1 . 5) ("abcd" . 1)))
(tr (1 3 3 5) 9) (("cdabefgh" 9) ((1 . 5) ("abcd" . 1)))
(tr (1 4 5 6) 1) (("edabcfgh" 3) ((1 . 6) ("abcde" . 1)))
(tr (1 4 5 6) 4) (("edabcfgh" 2) ((1 . 6) ("abcde" . 1)))
(tr (1 4 5 6) 9) (("edabcfgh" 9) ((1 . 6) ("abcde" . 1)))
tl-undo (("l2
l1
l3
" 7) (("l2
" . 7) (4 . 7) ("l1
" . 1) (4 . 7)))
