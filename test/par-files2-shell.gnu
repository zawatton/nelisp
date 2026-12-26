sync: "a
b
"
sync-exit: 3
one-line: nil
to-string: "hello
world
42
"
jp: "日本語
"
insert: ("1
2
3
" 1 7)
region: "a
b
c
"
region-new: "3
"
async: "start
end
"
amp: "amp
"
async-mode: shell-command-mode
process-file: (2 "ROOT
")
start-file-process: (exit "zz

Process p finished
")
comint-run: (comint-mode #("abc
" 0 4 (insert-in-front-hooks (comint--mark-as-output comint--mark-yanked-as-output) inhibit-line-move-field-capture t front-sticky (field inhibit-line-move-field-capture) rear-nonsticky (field inhibit-line-move-field-capture read-only font-lock-face insert-in-front-hooks) field output)))
shell-start: (shell-mode (run open listen connect stop) "$ ")
shell-echo: "$ echo hello $((1+2))
hello 3
$ "
shell-cd: "sub/"
shell-pwd: "$ pwd
ROOT/sub
$ "
shell-back: "./"
shell-ansi: ("$ printf '\\033[31mred\\033[0m\\n'
red
$ " (:foreground "red3"))
shell-last-output: ("1
2
3
$ " "seq 3")
history: "seq 3"
matching: "echo hello $((1+2))"
ring: ("seq 3" "printf '\\033[31mred\\033[0m\\n'" "cd .." "pwd" "cd sub" "echo hello $((1+2))")
completion: "cat x.txt "
interrupt: t
shell-exit: (nil "
Process shell finished
")
term: "term-out
Xb

Process t1
"
term-emulate: "xxe
two
g"
