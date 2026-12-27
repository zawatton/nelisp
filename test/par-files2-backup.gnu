backup-name: "a.txt~"
backup-on-save: (t "v1
" t)
find-backup: ("a.txt~")
numbered: ("n.txt" "n.txt.~1~" "n.txt.~4~" "n.txt.~5~")
latest: "n.txt.~5~"
versions: 8
sans: ("n.txt" "a" t)
backup-dir: "ROOT/bk/ROOT!a.txt~"
auto-save-name: "#a.txt#"
auto-save-non-file: "ROOT/#scr%2Fx#R#"
auto-save: (t "v1
v2
unsaved
" t)
recover: ("v1
v2
unsaved
" autosaved nil "a.txt")
lock: (t "root@H.N:N" t)
lock-unmod: (nil nil)
lock-foreign: "other"
lock-ask: (ERR error ("Invalid error symbol" file-locked))
lock-file-fn: (t 1)
lock-name: ".#a.txt"
modtime: (t nil)
revert: "changed outside
"
auto-revert: ("auto!
" t t)
notify: (t t)
tail: "auto!
auto!
"
