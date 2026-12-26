command-string: "hi"
echo a b: ("a" "b")
echo (+ 1 2): 3
echo {echo nested}: "nested"
echo ${echo sub}: "sub"
echo $f2-var-unset: nil
setq f2-v 5: 5
echo $f2-v: 5
(* 6 7): 42
+ 1 2: 3
echo *.txt: ("x.txt" "y.txt")
ls: #("es  x.txt  y.txt
" 0 2 (font-lock-face eshell-ls-directory))
ls -a: #(".  ..  es  x.txt  y.txt
" 0 1 (font-lock-face eshell-ls-directory) 3 5 (font-lock-face eshell-ls-directory) 7 9 (font-lock-face eshell-ls-directory))
pwd: "ROOT"
cat x.txt: "hello
world
"
cat x.txt | wc -l: "2
"
seq 3 | sort -r: "3
2
1
"
cat y.txt | sort | head -n 1: "a
"
which echo: #("eshell/echo is a byte-code-function in ‘em-basic.el’.
" 17 35 (help-args (byte-code-function) category help-type-button button (t)) 40 51 (button (t) category help-function-def-button help-args (eshell/echo "/usr/local/share/emacs/31.1/lisp/eshell/em-basic.el")))
basename /a/b.txt: "b.txt"
dirname /a/b.txt: "/a/"
env | grep -c ^HOME=: "(standard input):1
"
printnl a b c: "a
b
c
"
length (list 1 2 3): 3
echo 1; echo 2: #("12" 0 1 (number t) 1 2 (number t))
false && echo no: nil
false || echo yes: "yes"
true && echo yes: "yes"
for i in 1 2 3 { echo $i }: #("123" 0 1 (number t) 1 2 (number t) 2 3 (number t))
if {true} {echo t} {echo f}: "t"
echo "q $f2-v": "q 5"
echo 'q $f2-v': "q $f2-v"
cp x.txt z.txt: nil
cat z.txt: "hello
world
"
mv z.txt w.txt: nil
ls: #("es  w.txt  x.txt  y.txt
" 0 2 (font-lock-face eshell-ls-directory))
rm: remove ‘w.txt’? (y or n) rm w.txt: "rm: End of file during parsing: Error reading from stdin"
ls: #("es  w.txt  x.txt  y.txt
" 0 2 (font-lock-face eshell-ls-directory))
mkdir d1: nil
cd d1: nil
pwd: "ROOT"
cd ..: nil
rmdir d1: nil
du -s x.txt: "4	x.txt
"
diff x.txt y.txt: "1,2c1,2
< hello
< world
---
> b
> a
"
date +%Y: "date: Invalid time specification"
whoami: "root"
uname: "Linux
"
echo $?: 0
nosuchcommand_f2: "nosuchcommand_f2: command not found
"
*cat x.txt: "hello
world
"
export F2X=1: nil
echo $F2X: nil
history: "history: No history"
redirect-buffer: "redirected"
redirect-file: "one
two
"
eshell-buffer: (eshell-mode "$ ")
interactive: "$ echo hi
hi
$ cat x.txt
hello
world
$ cat x.txt | tr a-z A-Z
HELLO
WORLD
$ seq 2
1
2
$ "
prev-input: "seq 2"
last-output: "zz
"
kill-output: "$ echo hi
hi
$ cat x.txt
hello
world
$ cat x.txt | tr a-z A-Z
HELLO
WORLD
$ seq 2
1
2
$ echo zz
*** output flushed ***
$ "
