(call-process exit 130 "Terminated")
(call-process streams 7 "data
" "error")
(call-process display 0 "data
")
(call-process output-file 0 "data
")
(call-process environment-and-cwd 0 t)
(call-process missing file-missing)
(process-file exit 130 "Terminated")
(process-file streams 7 "data
" "error")
(process-file display 0 "data
")
(process-file output-file 0 "data
")
(process-file environment-and-cwd 0 t)
(process-file missing file-missing)
(wake-on-child-exit 1 nil 0 nil)
(wake-on-small-reply "reply" t 0)
(reply-child-exit 1 3)
(pty-controlling-terminal "tty" 0)
