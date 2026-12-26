kn (("b" "a") "b" "a" "a")
kn-repl ("b")
kappend ("cab")
kappend-empty ("x")
kmax ("c" "b")
kdup ("a")
kline (("cd" "
" "ab") ("

ef" 1))
kline-n (("b
cd
") ("aef
" 2))
kline-0 (("a") ("b
cd
" 1))
kline-neg (("ab
c") ("d
" 1))
kline-end (ERR end-of-buffer)
kline-ws (("   
") ("abcd" 3))
kwhole-var (("ab
") ("cd
" 1))
kword (("foo bar") (" baz" 1))
kword-append (("foo bar") (" baz" 1))
bkword (("bar baz") ("foo " 5))
bkword-neg (("foo bar") (" baz" 1))
kregion (("bc") ("adef" 1))
kregion-rev (("bc") ("adef" 1))
kregion-ro ((buffer-read-only #<killed buffer>) ("bc"))
kregion-ro2 (nil ("bc"))
kring-save (("bc") ("abcdef" 1))
copy-region (("bc") ("abcdef" 1))
ksexp (("(a b) (c)") (" d" 1))
ksexp-b (("(c)") ("(a b)  d" 7))
ksent (("One.  Two.") ("  Three." 1))
bksent (("Two.") ("One.  " 7))
kpara (("a
b
") ("
c
" 1))
yank (("two" 4) 1)
yank2 (("one" 4) 1)
yankC (("one" 1) 4)
yank-pop (("twox" 4) 1)
yank-pop2 (("onex" 4) 1)
yank-empty (error "Kill ring is empty")
yank-neg ("b" 2)
yank-props (rear-nonsticky t face y foo 1)
yank-handler ("<Q>" 4)
yank-excl nil
insert-kill ("a
b" 4)
append-next ("abc def")
rotate ("b" ("b" "a"))
kill-emptyring (error "Kill ring is empty")
killbuf (("abc
def
") ("" 1))
kwl-neg (("
ghi") ("abc
def
" 8))
kwl-0 (("abc") ("
def
" 1))
reg-str ("xhelloy" 2)
reg-num (("x5y" 3) 5)
reg-inc 7
reg-inc-str (ERR error "The mark is not set now, so there is no region")
reg-inc-none nil
reg-point 3
reg-jump-bad (user-error "Register doesn’t contain a buffer position or configuration")
reg-empty (user-error "Register does not contain text")
reg-copy ("bc" ("abcdef" 1))
reg-copy-del ("bc" ("adef" 1))
reg-append "eac"
reg-rect (("b" "e" "h") ("abc
def
ghi
b
e
h" 13))
reg-win ok
reg-view "Register v contains text starting with
    vvv"
reg-desc ("Register v contains 5" "Register v contains the empty string" "Register v contains text starting with
    ab" "Register v contains a rectangle starting with r1" "Register v contains Garbage:
" "Register v contains Garbage:
")
register-val text starting with
    abc("abc")
