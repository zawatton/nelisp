library: (t t t)
hello: ((text/enriched) nil "This is a list of ways to write a \"hello\" greeting using
va" t nil)
hello-insert: (t 1 nil "This is a list of ways to write a \"hello\" greeting using
va")
decode: ((text/enriched) text-mode t "Hi there

End < x
" (bold) nil t)
literally: (nil 94)
encode: ("Content-Type: text/enriched
Text-Width: 70

<bold>Hi</bold> <italic>there</italic>


End << x
more
" "Hi there

End < x
more
" nil)
write-region-format: ("Content-Type: text/enriched
Text-Width: 70

<bold>bold</bold> plain
" "bold plain
")
auto-save-format: "Content-Type: text/enriched
Text-Width: 70

<bold>Hi</bold> <italic>there</italic>


End << x
more
z"
custom-decode: (12 "EBG13
hello
")
explicit: (nil "nop
" nil)
annotations: "<bcd>"
unknown: (ERR error ("Unknown format no-such"))
