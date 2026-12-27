(cp-nil (0))
((cp t) (0 "a
b"))
((cp nil) (0 ""))
((cp 0) (nil ""))
(cp-buffer (0 ("pre:Z" 6)))
(cp-bufname (0 "Q"))
((cp-dest (:file "o1")) (0 "" ("out
err
" nil nil nil)))
((cp-dest (t t)) (0 "out
err
" ("out
err
" nil nil nil)))
((cp-dest (t nil)) (0 "out
" ("out
err
" nil nil nil)))
((cp-dest (nil t)) (0 "" ("out
err
" nil nil nil)))
((cp-dest (t "err1")) (0 "out
" ("out
err
" nil "err
" nil)))
((cp-dest (nil "err2")) (0 "" ("out
err
" nil "err
" "err
")))
((cp-dest (:file "o2")) (0 "" ("out
err
" "out
err
" "err
" "err
")))
(cp-append "y
")
(cp-infile (0 "in-data"))
(cp-infile-missing (file-missing "Opening process input file" "No such file or directory" "R/nope-in"))
((exit "0") 0)
((exit "1") 1)
((exit "7") 7)
((exit "255") 255)
(signal "Terminated")
(signal9 "Killed")
(missing (file-missing "Searching for program" "No such file or directory" "no-such-prog-zz"))
(notexec (permission-denied "Searching for program" "Permission denied" "R/ne"))
(badarg (wrong-type-argument stringp 1))
(badprog (wrong-type-argument stringp 1))
(bad-dest (wrong-type-argument stringp 1.5))
(multibyte ("héllo 日本
" t))
(coding (4194243 4194217 10))
(coding2 (97 13 10 98))
(cp-narrow ("cZd" 5 "abcZdef"))
(region (0 "hello
world
hello"))
(region-delete (0 "
HELLO"))
(region-string (0 "str-input"))
(region-nil (0 "abcabc"))
(pfile (0 t))
(shell ("3
e
" "hi"))
(shellerr (127))
(penv "1
")
(penv-unset "unset
")
(penv-dup ("1" "1
"))
(setenv ("a b" "a b/x" nil nil t))
(exec-find ("sh" nil))
(proc-lines ("a" "b" "" "c"))
(proc-lines-ignore ("x"))
(proc-lines-err (error "/bin/sh exited with status 3"))
(async-basic ("abc
def" ("finished
") exit 0))
(async-buffer ("xy
Process p2 finished
" exit "p2" t ("printf" "xy")))
(async-default-sentinel ("z

Process p3 exited abnormally with code 2
" exit 2))
(async-signal (("terminated
") signal 15))
(async-kill (("killed
") signal 9 nil))
(async-interrupt (("interrupt
") signal 2))
((async-interrupt-at-once pty) ((signal 2)))
((async-interrupt-at-once pipe) ((signal 2)))
((async-send-large ("cat")) (t 320000 exit))
((async-send-large ("sh" "-c" "sleep 0.1; wc -c")) (t 7 exit))
(async-send-head ("xxxxxxxxxx" exit))
(async-send-after-exit (error exit))
(sigpipe-call-process "y
")
((sigpipe pipe) ("y
" 0))
((sigpipe pty) ("y
" 0))
(async-delete (("killed
") signal 9 nil))
(async-send ("hi
é日
" exit))
(async-send-region "abc")
(async-pty "tty")
(async-pipe-type "pipe")
(async-stderr ("o
" "e

Process p12 stderr finished
"))
(async-errors ((error ":name value not a string") (error "Missing :name keyword parameter") file-missing (wrong-type-argument stringp 1) (error "Process nope does not exist")))
(async-props (nil 1 nil real nil internal-default-process-filter internal-default-process-sentinel t "pp" run t t (utf-8-unix . utf-8-unix) nil))
(async-name-unique ("uni" "uni<1>"))
(async-exit-wait (exit 5))
(async-marker ("head
tail" 10 10))
