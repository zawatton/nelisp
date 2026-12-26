features: (t (t t t))
special: file-notify-handle-event
bad-aspect: (ERR file-notify-error ("Unknown aspect" "Invalid argument" bogus))
bad-aspect-string: (ERR file-notify-error ("Unknown aspect" "Invalid argument" "x"))
bad-aspect-first: (ERR file-notify-error ("Unknown aspect" "Invalid argument" bogus))
bad-aspect-dotted: (ERR wrong-type-argument (listp (create . modify)))
bad-file-type: (ERR wrong-type-argument (stringp 1))
missing: (ERR file-notify-error ("Could not add watch for file" "No such file or directory" "ROOT/no"))
onlydir: (ERR file-notify-error ("Could not add watch for file" "Not a directory" "ROOT/plain"))
rm-bad: file-notify-error
rm-unknown: t
valid-bad: (nil nil nil)
add: (t 0 1 t t nil)
create: ((0 (create) "a" 0) (1 (create) "a" 0) (0 (open) "a" 0) (0 (modify) "a" 0) (0 (close-write) "a" 0))
modify: ((0 (open) "a" 0) (0 (modify) "a" 0) (0 (close-write) "a" 0))
rename: ((0 (moved-from) "a" 1) (0 (moved-to) "b" 1))
attrib: ((0 (attrib) "b" 0))
mkdir: ((0 (isdir create) "sub" 0) (1 (isdir create) "sub" 0))
delete: ((0 (delete) "b" 0) (1 (delete) "b" 0))
no-delivery-without-reading: 0
rm-first: (t nil t)
after-rm: ((1 (create) "d" 0) (1 (delete) "d" 0))
rm-again: t
reuse-id: (0 t)
rm-all: (t nil)
self: (((0 (move-self) t 0) (0 (delete-self) t 0) (0 (ignored) t 0)) nil)
symbols: 21
