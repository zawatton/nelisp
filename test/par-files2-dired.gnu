open: (" ." " .." " .hidden" " a.txt" " b.el" " c.log" " sub" " z~" " 日本語.txt")
listing-len: 10
listing: ("  ROOT:" "  drwxr-xr-x 4096 Jan  1  2020 ." "  drwx------ 4096 Jan  1  2020 .." "  -rw-r--r-- 7 Jan  1  2020 .hidden" "  -rw-r--r-- 5 Jan  1  2020 a.txt" "  -rw-r--r-- 13 Jan  1  2020 b.el" "  -rw-r--r-- 5 Jan  1  2020 c.log" "  drwxr-xr-x 4096 Jan  1  2020 sub" "  -rw-r--r-- 2 Jan  1  2020 z~" "  -rw-r--r-- 16 Jan  1  2020 日本語.txt")
switches-t: 9
switches-S: (" ." " .." " sub" " 日本語.txt" " b.el" " .hidden" " a.txt" " c.log" " z~")
switches-al: (" ." " .." " .hidden" " a.txt" " b.el" " c.log" " sub" " z~" " 日本語.txt")
toggle-sort: "-alt"
mark-re: (" ." " .." " .hidden" "*a.txt" " b.el" " c.log" " sub" " z~" "*日本語.txt")
marked: ("a.txt" "日本語.txt")
toggle: (" ." " .." "*.hidden" " a.txt" "*b.el" "*c.log" "*sub" "*z~" " 日本語.txt")
unmark-all: (" ." " .." " .hidden" " a.txt" " b.el" " c.log" " sub" " z~" " 日本語.txt")
flag-backup: (" ." " .." " .hidden" " a.txt" " b.el" " c.log" " sub" "Dz~" " 日本語.txt")
unmark-all2: (" ." " .." " .hidden" " a.txt" " b.el" " c.log" " sub" " z~" " 日本語.txt")
mark-ext: (" ." " .." " .hidden" " a.txt" " b.el" "*c.log" " sub" " z~" " 日本語.txt")
do-copy: (" ." " .." " .hidden" " a.txt" " a2.txt" " b.el" " c.log" " sub" " z~" " 日本語.txt")
do-rename: (" ." " .." " .hidden" " a.txt" " a3.txt" " b.el" " c.log" " sub" " z~" " 日本語.txt")
rename-exists: (ERR file-already-exists ("File already exists" "ROOT/a.txt"))
delete: (" ." " .." " .hidden" " a.txt" " b.el" " c.log" " sub" " z~" " 日本語.txt")
do-delete-marked: (" ." " .." " .hidden" " a.txt" " b.el" " sub" " z~" " 日本語.txt")
subdir: (" ." " .." " .hidden" " a.txt" " b.el" " sub" " z~" " 日本語.txt" " ." " .." " inner.txt")
subdir-alist: ("sub/" "./")
next-subdir: "sub/"
kill-subdir: (" ." " .." " .hidden" " a.txt" " b.el" " sub" " z~" " 日本語.txt")
get-file-for-visit: "b.el"
find-file: ("b.el" emacs-lisp-mode "(defun x ())
")
kill-lines: (" ." " .." " .hidden" " a.txt" " sub" " z~" " 日本語.txt")
omit: (" .hidden" " a.txt" " b.el" " sub" " 日本語.txt")
omit-off: 8
hide-details: ""
wdired: (dired-mode (" ." " .." " .hidden" " a.txt" " renamed.el" " sub" " z~" " 日本語.txt") t)
wdired-abort: (dired-mode (" ." " .." " .hidden" " a.txt" " renamed.el" " sub" " z~" " 日本語.txt"))
wdired-swap: ((" ." " .." " .hidden" " a.txt" " renamed.el" " sub" " z~" " 新しい.txt") t)
do-create-dir: t
marked-copy-to-dir: ("a.txt" "新しい.txt")
find-name: (dired-mode ("a.txt" "made/a.txt" "made/\346\226\260\343\201\227\343\201\204.txt" "sub/inner.txt" "\346\226\260\343\201\227\343\201\204.txt"))
find-args: "-name \\*.txt"
compare-marked-re: (" ." " .." " .hidden" "*a.txt" " renamed.el" " sub" " z~" " made" "*新しい.txt")
number-marked: "2 marked files (21 B total size)"
shell-command-marked: "sub
"
