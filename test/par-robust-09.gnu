make-list 0 !wrong-number-of-arguments #<subr make-list> 0
make-list 1 !wrong-number-of-arguments #<subr make-list> 1
make-list 2 !wrong-number-of-arguments #<subr make-list> 3
make-list 3,31 !wrong-type-argument wholenump nil
make-list 4,32 !wrong-type-argument wholenump t
make-list 5,33 =nil
make-list 6 =(1)
make-list 7,9-30,34,36-57 !wrong-type-argument wholenump $1
make-list 58 =(nil)
make-list 59 =(t)
make-list 60 =(0)
make-list 61 =(-1)
make-list 62 =(2305843009213693951)
make-list 63 =(-2305843009213693952)
make-list 64 =(1208925819614629174706176)
make-list 65 =(-1208925819614629174706176)
make-list 66 =(1.5)
make-list 67 =(1.0e+INF)
make-list 68 =(0.0e+NaN)
make-list 69 =("")
make-list 70 =("abc")
make-list 71 =("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa...[100004]
make-list 72 =("\x65e5\x672c\x8a9e\x00e9")
make-list 73 =("\310\377\0")
make-list 74 =(rf-sym)
make-list 75 =(:rf-key)
make-list 76 =((1 2 3))
make-list 77 =(#1=(1 2 3 . #1#))
make-list 78 =((1 . 2))
make-list 79 =([1 2])
make-list 80 =([])
make-list 81 =(#<killed buffer>)
make-list 82 =(#<marker in no buffer>)
make-list 83 =(#s(hash-table))
make-list 84 =(#[(&rest _) (nil) (t)])
make-local-variable 2 !setting-constant nil
make-local-variable 3 !setting-constant t
make-local-variable 4 !wrong-type-argument symbolp 0
make-local-variable 5-18,21-29 !wrong-type-argument symbolp $1
make-local-variable 19 =$1
make-local-variable 20 !setting-constant $1
make-marker 0 =#<marker in no buffer>
make-marker 1 !wrong-number-of-arguments #<subr make-marker> 1
make-mutex 3 !wrong-type-argument stringp t
make-mutex 4 !wrong-type-argument stringp 0
make-mutex 5-13,19-29 !wrong-type-argument stringp $1
make-overlay 0 !wrong-number-of-arguments #<subr make-overlay> 0
make-overlay 1 !wrong-number-of-arguments #<subr make-overlay> 1
make-overlay 2 !wrong-number-of-arguments #<subr make-overlay> 6
make-overlay 3,31,58 !wrong-type-argument integer-or-marker-p nil
make-overlay 4,32,59 !wrong-type-argument integer-or-marker-p t
make-overlay 5-7,9,11,33-34,36,38,60-61,63,65,85 =#<overlay from 1 to 1 in rf-work>
make-overlay 8,10 =#<overlay from 15 to 15 in rf-work>
make-overlay 12-27,29-30,39-54,56-57 !wrong-type-argument integer-or-marker-p $1
make-overlay 28,55 !error "Marker points into wrong buffer" $1
make-overlay 35,37,62,64 =#<overlay from 1 to 15 in rf-work>
make-overlay 66-81,83-84 !wrong-type-argument integer-or-marker-p $2
make-overlay 82 !error "Marker points into wrong buffer" $2
make-overlay 86 !wrong-type-argument bufferp t
make-overlay 87 !wrong-type-argument bufferp 0
make-overlay 88 !wrong-type-argument bufferp $1
make-overlay 89-108,110-112 !wrong-type-argument bufferp $3
make-overlay 109 !error "Attempt to create overlay in a dead buffer"
make-pipe-process 0 =nil
make-pipe-process 1-28,84-111 !malformed-keyword-arg-list
make-pipe-process 29-83 !error "Missing :name keyword parameter"
make-process 0 =nil
make-process 1-28,84-111 !malformed-keyword-arg-list
make-process 29-83 !error "Missing :name keyword parameter"
make-record 0 !wrong-number-of-arguments #<subr make-record> 0
make-record 1 !wrong-number-of-arguments #<subr make-record> 2
make-record 2 !wrong-number-of-arguments #<subr make-record> 4
make-record 3,58 !wrong-type-argument wholenump nil
make-record 4,59 !wrong-type-argument wholenump t
make-record 5 =#s(0)
make-record 6 =#s(1 1)
make-record 7,9-15,20-21,26 !wrong-type-argument wholenump $1
make-record 8,62 !error "Attempt to allocate a record of 2305843009213693952 slots; max is 4095"
make-record 16-19,22-25,27-30,61,63-84 !wrong-type-argument wholenump $2
make-record 31 =#s(nil 1)
make-record 32 =#s(t 1)
make-record 33 =#s(0 1)
make-record 34 =#s(-1 1)
make-record 35 =#s(2305843009213693951 1)
make-record 36 =#s(-2305843009213693952 1)
make-record 37 =#s(1208925819614629174706176 1)
make-record 38 =#s(-1208925819614629174706176 1)
make-record 39 =#s(1.5 1)
make-record 40 =#s(1.0e+INF 1)
make-record 41 =#s(0.0e+NaN 1)
make-record 42 =#s("" 1)
make-record 43 =#s("abc" 1)
make-record 44 =#s("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa...[100008]
make-record 45 =#s("\x65e5\x672c\x8a9e\x00e9" 1)
make-record 46 =#s("\310\377\0" 1)
make-record 47 =#s(rf-sym 1)
make-record 48 =#s(:rf-key 1)
make-record 49 =#s((1 2 3) 1)
make-record 50 =#s(#1=(1 2 3 . #1#) 1)
make-record 51 =#s((1 . 2) 1)
make-record 52 =#s([1 2] 1)
make-record 53 =#s([] 1)
make-record 54 =#s(#<killed buffer> 1)
make-record 55 =#s(#<marker in no buffer> 1)
make-record 56 =#s(#s(hash-table) 1)
make-record 57 =#s(#[(&rest _) (nil) (t)] 1)
make-record 60 =#s(1)
make-record 85 =#s(1 nil)
make-record 86 =#s(1 t)
make-record 87 =#s(1 0)
make-record 88 =#s(1 -1)
make-record 89 =#s(1 2305843009213693951)
make-record 90 =#s(1 -2305843009213693952)
make-record 91 =#s(1 1208925819614629174706176)
make-record 92 =#s(1 -1208925819614629174706176)
make-record 93 =#s(1 1.5)
make-record 94 =#s(1 1.0e+INF)
make-record 95 =#s(1 0.0e+NaN)
make-record 96 =#s(1 "")
make-record 97 =#s(1 "abc")
make-record 98 =#s(1 "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa...[100008]
make-record 99 =#s(1 "\x65e5\x672c\x8a9e\x00e9")
make-record 100 =#s(1 "\310\377\0")
make-record 101 =#s(1 rf-sym)
make-record 102 =#s(1 :rf-key)
make-record 103 =#s(1 (1 2 3))
make-record 104 =#s(1 #1=(1 2 3 . #1#))
make-record 105 =#s(1 (1 . 2))
make-record 106 =#s(1 [1 2])
make-record 107 =#s(1 [])
make-record 108 =#s(1 #<killed buffer>)
make-record 109 =#s(1 #<marker in no buffer>)
make-record 110 =#s(1 #s(hash-table))
make-record 111 =#s(1 #[(&rest _) (nil) (t)])
make-serial-process 0 =nil
make-serial-process 1-28,84-111 !malformed-keyword-arg-list
make-serial-process 29-83 !error "No port specified"
make-sparse-keymap 0,2 =(keymap)
make-sparse-keymap 3 =(keymap t)
make-sparse-keymap 4 =(keymap 0)
make-sparse-keymap 5 =(keymap 1)
make-sparse-keymap 6 =(keymap -1)
make-sparse-keymap 7 =(keymap 2305843009213693951)
make-sparse-keymap 8 =(keymap -2305843009213693952)
make-sparse-keymap 9 =(keymap 1208925819614629174706176)
make-sparse-keymap 10 =(keymap -1208925819614629174706176)
make-sparse-keymap 11 =(keymap 1.5)
make-sparse-keymap 12 =(keymap 1.0e+INF)
make-sparse-keymap 13 =(keymap 0.0e+NaN)
make-sparse-keymap 14 =(keymap "")
make-sparse-keymap 15 =(keymap "abc")
make-sparse-keymap 16 =(keymap "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa...[100011]
make-sparse-keymap 17 =(keymap "\x65e5\x672c\x8a9e\x00e9")
make-sparse-keymap 18 =(keymap "\310\377\0")
make-sparse-keymap 19 =(keymap rf-sym)
make-sparse-keymap 20 =(keymap :rf-key)
make-sparse-keymap 21 =(keymap (1 2 3))
make-sparse-keymap 22 =(keymap #1=(1 2 3 . #1#))
make-sparse-keymap 23 =(keymap (1 . 2))
make-sparse-keymap 24 =(keymap [1 2])
make-sparse-keymap 25 =(keymap [])
make-sparse-keymap 26 =(keymap #<killed buffer>)
make-sparse-keymap 27 =(keymap #<marker in no buffer>)
make-sparse-keymap 28 =(keymap #s(hash-table))
make-sparse-keymap 29 =(keymap #[(&rest _) (nil) (t)])
make-string 0 !wrong-number-of-arguments #<subr make-string> 0
make-string 1 !wrong-number-of-arguments #<subr make-string> 1
make-string 2 !wrong-number-of-arguments #<subr make-string> 4
make-string 3,31 !wrong-type-argument wholenump nil
make-string 4,32 !wrong-type-argument wholenump t
make-string 5,33 =""
make-string 6,85-112 ="\1"
make-string 7,9-30,34,36-57 !wrong-type-argument wholenump $1
make-string 8 !wrong-type-argument characterp $1
make-string 58 !wrong-type-argument characterp nil
make-string 59 !wrong-type-argument characterp t
make-string 60 ="\0"
make-string 61-84 !wrong-type-argument characterp $2
make-symbol 0 !wrong-number-of-arguments #<subr make-symbol> 0
make-symbol 1 !wrong-number-of-arguments #<subr make-symbol> 2
make-symbol 2 !wrong-type-argument stringp nil
make-symbol 3 !wrong-type-argument stringp t
make-symbol 4 !wrong-type-argument stringp 0
make-symbol 5-13,19-29 !wrong-type-argument stringp $1
make-symbol 14 =##
make-symbol 15 =abc
make-symbol 16 =aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa...[100000]
make-symbol 17 =日本語é
make-symbolic-link 3,31 !wrong-type-argument stringp nil
make-symbolic-link 4,32 !wrong-type-argument stringp t
make-symbolic-link 5,33 !wrong-type-argument stringp 0
make-symbolic-link 6-14,20-30,34-41,47-112 !wrong-type-argument stringp $1
make-symbolic-link 15 !file-missing "Making symbolic link" "No such file or directory" $1 "/nonexistent-rf"
make-symbolic-link 16 !file-already-exists "File already exists" "/nonexistent-rf/abc"
make-symbolic-link 17 !file-error "Making symbolic link" "File name too long" $1 "/nonexistent-rf/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa...[100018]
make-symbolic-link 18 !file-already-exists "File already exists" "/nonexistent-rf/\x65e5\x672c\x8a9e\x00e9"
make-symbolic-link 19 !wrong-type-argument filenamep $2
make-symbolic-link 42-46 !wrong-type-argument stringp $2
make-temp-file-internal 3,31 !wrong-type-argument stringp nil
make-temp-file-internal 4,32 !wrong-type-argument stringp t
make-temp-file-internal 5,33 !wrong-type-argument stringp 0
make-temp-file-internal 6-14,20-30,34-41,47-111 !wrong-type-argument stringp $1
make-temp-file-internal 42-46 !wrong-type-argument stringp $2
make-temp-name 0 !wrong-number-of-arguments #<subr make-temp-name> 0
make-temp-name 1 !wrong-number-of-arguments #<subr make-temp-name> 2
make-temp-name 2 !wrong-type-argument stringp nil
make-temp-name 3 !wrong-type-argument stringp t
make-temp-name 4 !wrong-type-argument stringp 0
make-temp-name 5-13,19-29 !wrong-type-argument stringp $1
make-terminal-frame 2,21 !error "Unknown terminal type"
make-terminal-frame 3 !wrong-type-argument listp t
make-terminal-frame 4 !wrong-type-argument listp 0
make-terminal-frame 5-20,23-29 !wrong-type-argument listp $1
make-terminal-frame 22 !circular-list #1=(3 1 2 . #1#)
make-thread 58 !wrong-type-argument stringp t
make-thread 59 !wrong-type-argument stringp 0
make-thread 60 !wrong-type-argument stringp $1
make-thread 61-68,74-84 !wrong-type-argument stringp $2
make-variable-buffer-local 0 !wrong-number-of-arguments #<subr make-variable-buffer-local> 0
make-variable-buffer-local 1 !wrong-number-of-arguments #<subr make-variable-buffer-local> 2
make-variable-buffer-local 2 !setting-constant nil
make-variable-buffer-local 3 !setting-constant t
make-variable-buffer-local 4 !wrong-type-argument symbolp 0
make-variable-buffer-local 5-18,21-29 !wrong-type-argument symbolp $1
make-variable-buffer-local 19 =$1
make-variable-buffer-local 20 !setting-constant $1
make-vector 0 !wrong-number-of-arguments #<subr make-vector> 0
make-vector 1 !wrong-number-of-arguments #<subr make-vector> 1
make-vector 2 !wrong-number-of-arguments #<subr make-vector> 3
make-vector 3,31 !wrong-type-argument wholenump nil
make-vector 4,32 !wrong-type-argument wholenump t
make-vector 5,33 =[]
make-vector 6 =[1]
make-vector 7,9-30,34,36-57 !wrong-type-argument wholenump $1
make-vector 58 =[nil]
make-vector 59 =[t]
make-vector 60 =[0]
make-vector 61 =[-1]
make-vector 62 =[2305843009213693951]
make-vector 63 =[-2305843009213693952]
make-vector 64 =[1208925819614629174706176]
make-vector 65 =[-1208925819614629174706176]
make-vector 66 =[1.5]
make-vector 67 =[1.0e+INF]
make-vector 68 =[0.0e+NaN]
make-vector 69 =[""]
make-vector 70 =["abc"]
make-vector 71 =["aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa...[100004]
make-vector 72 =["\x65e5\x672c\x8a9e\x00e9"]
make-vector 73 =["\310\377\0"]
make-vector 74 =[rf-sym]
make-vector 75 =[:rf-key]
make-vector 76 =[(1 2 3)]
make-vector 77 =[#1=(1 2 3 . #1#)]
make-vector 78 =[(1 . 2)]
make-vector 79 =[[1 2]]
make-vector 80 =[[]]
make-vector 81 =[#<killed buffer>]
make-vector 82 =[#<marker in no buffer>]
make-vector 83 =[#s(hash-table)]
make-vector 84 =[#[(&rest _) (nil) (t)]]
makunbound 0 !wrong-number-of-arguments #<subr makunbound> 0
makunbound 1 !wrong-number-of-arguments #<subr makunbound> 2
makunbound 2 !setting-constant nil
makunbound 3 !setting-constant t
makunbound 4 !wrong-type-argument symbolp 0
makunbound 5-18,21-29 !wrong-type-argument symbolp $1
makunbound 19 =$1
makunbound 20 !setting-constant $1
malloc-info 0 =nil
malloc-trim 0 =t
malloc-trim 3 !wrong-type-argument wholenump t
malloc-trim 6,8,10-29 !wrong-type-argument wholenump $1
map-char-table 3,58 !wrong-type-argument char-table-p nil
map-char-table 4,59 !wrong-type-argument char-table-p t
map-char-table 5,60 !wrong-type-argument char-table-p 0
map-char-table 6-15,20-21,26 !wrong-type-argument char-table-p $1
map-char-table 16-19,22-25,27-57,61-84 !wrong-type-argument char-table-p $2
map-charset-chars 3,58 !wrong-type-argument charsetp nil
map-charset-chars 4,59 !wrong-type-argument charsetp t
map-charset-chars 5,60 !wrong-type-argument charsetp 0
map-charset-chars 6-15,20-21,26,85-112 !wrong-type-argument charsetp $1
map-charset-chars 16-19,22-25,27-57,61-84 !wrong-type-argument charsetp $2
map-keymap 3,58 !wrong-type-argument keymapp nil
map-keymap 4,59 !wrong-type-argument keymapp t
map-keymap 5,60 !wrong-type-argument keymapp 0
map-keymap 6-15,20-21,26,85-112 !wrong-type-argument keymapp $1
map-keymap 16-19,22-25,27-57,61-84 !wrong-type-argument keymapp $2
map-keymap-internal 3,58 !wrong-type-argument keymapp nil
map-keymap-internal 4,59 !wrong-type-argument keymapp t
map-keymap-internal 5,60 !wrong-type-argument keymapp 0
map-keymap-internal 6-15,20-21,26 !wrong-type-argument keymapp $1
map-keymap-internal 16-19,22-25,27-57,61-84 !wrong-type-argument keymapp $2
mapatoms 0 !wrong-number-of-arguments #<subr mapatoms> 0
mapatoms 1 !wrong-number-of-arguments #<subr mapatoms> 3
mapatoms 2,30 !void-function nil
mapatoms 3,31 !void-function t
mapatoms 4,32 !invalid-function 0
mapatoms 5-18,21-28,33-46,49-56 !invalid-function $1
mapatoms 19-20,47-48 !void-function $1
mapatoms 29,57 =nil
mapatoms 58 !wrong-type-argument obarrayp t
mapatoms 59 !wrong-type-argument obarrayp 0
mapatoms 60 !wrong-type-argument obarrayp $1
mapatoms 61-84 !wrong-type-argument obarrayp $2
mapbacktrace 0 !wrong-number-of-arguments #<subr mapbacktrace> 0
mapbacktrace 1 !wrong-number-of-arguments #<subr mapbacktrace> 3
mapbacktrace 2,30 !void-function nil
mapbacktrace 3,31 !void-function t
mapbacktrace 4,32 !invalid-function 0
mapbacktrace 5-18,21-28,33-46,49-56 !invalid-function $1
mapbacktrace 19-20,47-48 !void-function $1
mapbacktrace 29,57-84 =nil
mapc 0 !wrong-number-of-arguments #<subr mapc> 0
mapc 1 !wrong-number-of-arguments #<subr mapc> 1
mapc 2 !wrong-number-of-arguments #<subr mapc> 3
mapc 3,58 =nil
mapc 4,59 !wrong-type-argument sequencep t
mapc 5,60 !wrong-type-argument sequencep 0
mapc 6-14,20-21 !wrong-type-argument sequencep $1
mapc 15,26 =$1
mapc 16-19,22,25,70-73,76,79 !invalid-function $1
mapc 23,77 !circular-list #1=(3 1 2 . #1#)
mapc 24,78 !wrong-type-argument listp 2
mapc 27-29,31-57,61-68,74-75,81-83 !wrong-type-argument sequencep $2
mapc 69,80 =$2
mapcan 0 !wrong-number-of-arguments #<subr mapcan> 0
mapcan 1 !wrong-number-of-arguments #<subr mapcan> 1
mapcan 2 !wrong-number-of-arguments #<subr mapcan> 3
mapcan 3,15,26,58,69,80 =nil
mapcan 4,59 !wrong-type-argument sequencep t
mapcan 5,60 !wrong-type-argument sequencep 0
mapcan 6-14,20-21 !wrong-type-argument sequencep $1
mapcan 16-19,22,25,70-73,76,79 !invalid-function $1
mapcan 23,77 !circular-list #1=(3 1 2 . #1#)
mapcan 24,78 !wrong-type-argument listp 2
mapcan 27-29,31-57,61-68,74-75,81-83 !wrong-type-argument sequencep $2
mapcar 0 !wrong-number-of-arguments #<subr mapcar> 0
mapcar 1 !wrong-number-of-arguments #<subr mapcar> 1
mapcar 2 !wrong-number-of-arguments #<subr mapcar> 3
mapcar 3,15,26,58,69,80 =nil
mapcar 4,59 !wrong-type-argument sequencep t
mapcar 5,60 !wrong-type-argument sequencep 0
mapcar 6-14,20-21 !wrong-type-argument sequencep $1
mapcar 16-19,22,25,70-73,76,79 !invalid-function $1
mapcar 23,77 !circular-list #1=(3 1 2 . #1#)
mapcar 24,78 !wrong-type-argument listp 2
mapcar 27-29,31-57,61-68,74-75,81-83 !wrong-type-argument sequencep $2
mapconcat 0 !wrong-number-of-arguments #<subr mapconcat> 0
mapconcat 1 !wrong-number-of-arguments #<subr mapconcat> 1
mapconcat 2 !wrong-number-of-arguments #<subr mapconcat> 4
mapconcat 3,26,58,80 =""
mapconcat 4,59 !wrong-type-argument sequencep t
mapconcat 5,60 !wrong-type-argument sequencep 0
mapconcat 6-14,20-21,85-112 !wrong-type-argument sequencep $1
mapconcat 15 =$1
mapconcat 16-19,22,25,70-73,76,79 !invalid-function $1
mapconcat 23,77 !circular-list #1=(3 1 2 . #1#)
mapconcat 24,78 !wrong-type-argument listp 2
mapconcat 27-29,31-57,61-68,74-75,81-83 !wrong-type-argument sequencep $2
mapconcat 69 =$2
maphash 0 !wrong-number-of-arguments #<subr maphash> 0
maphash 1 !wrong-number-of-arguments #<subr maphash> 1
maphash 2 !wrong-number-of-arguments #<subr maphash> 3
maphash 3,58 !wrong-type-argument hash-table-p nil
maphash 4,59 !wrong-type-argument hash-table-p t
maphash 5,60 !wrong-type-argument hash-table-p 0
maphash 6-15,20-21,26 !wrong-type-argument hash-table-p $1
maphash 16-19,22-25,27-28,30-57,61-82,84 !wrong-type-argument hash-table-p $2
maphash 29,83 =nil
mark-marker 0 =#<marker in no buffer>
marker-buffer 0 !wrong-number-of-arguments #<subr marker-buffer> 0
marker-buffer 1 !wrong-number-of-arguments #<subr marker-buffer> 2
marker-buffer 2 !wrong-type-argument markerp nil
marker-buffer 3 !wrong-type-argument markerp t
marker-buffer 4 !wrong-type-argument markerp 0
marker-buffer 5-26,28-29 !wrong-type-argument markerp $1
marker-buffer 27 =nil
marker-insertion-type 0 !wrong-number-of-arguments #<subr marker-insertion-type> 0
marker-insertion-type 1 !wrong-number-of-arguments #<subr marker-insertion-type> 2
marker-insertion-type 2 !wrong-type-argument markerp nil
marker-insertion-type 3 !wrong-type-argument markerp t
marker-insertion-type 4 !wrong-type-argument markerp 0
marker-insertion-type 5-26,28-29 !wrong-type-argument markerp $1
marker-insertion-type 27 =nil
marker-last-position 2 !wrong-type-argument markerp nil
marker-last-position 3 !wrong-type-argument markerp t
marker-last-position 4 !wrong-type-argument markerp 0
marker-last-position 5-26,28-29 !wrong-type-argument markerp $1
marker-position 0 !wrong-number-of-arguments #<subr marker-position> 0
marker-position 1 !wrong-number-of-arguments #<subr marker-position> 2
marker-position 2 !wrong-type-argument markerp nil
marker-position 3 !wrong-type-argument markerp t
marker-position 4 !wrong-type-argument markerp 0
marker-position 5-26,28-29 !wrong-type-argument markerp $1
marker-position 27 =nil
markerp 0 !wrong-number-of-arguments #<subr markerp> 0
markerp 1 !wrong-number-of-arguments #<subr markerp> 2
markerp 2-26,28-29 =nil
markerp 27 =t
match-beginning 0 !wrong-number-of-arguments #<subr match-beginning> 0
match-beginning 1 !wrong-number-of-arguments #<subr match-beginning> 2
match-beginning 2 !wrong-type-argument fixnump nil
match-beginning 3 !wrong-type-argument fixnump t
match-beginning 4 =0
match-beginning 6,8 !args-out-of-range $1 0
match-beginning 7 =nil
match-beginning 9-29 !wrong-type-argument fixnump $1
match-data 1 !wrong-number-of-arguments #<subr match-data> 4
match-data 76,78 =$2
match-data--translate 2 !wrong-type-argument fixnump nil
match-data--translate 3 !wrong-type-argument fixnump t
match-data--translate 4-8 =nil
match-data--translate 9-29 !wrong-type-argument fixnump $1
match-end 0 !wrong-number-of-arguments #<subr match-end> 0
match-end 1 !wrong-number-of-arguments #<subr match-end> 2
match-end 2 !wrong-type-argument fixnump nil
match-end 3 !wrong-type-argument fixnump t
match-end 6,8 !args-out-of-range $1 0
match-end 7 =nil
match-end 9-29 !wrong-type-argument fixnump $1
matching-paren 0 !wrong-number-of-arguments #<subr matching-paren> 0
matching-paren 1 !wrong-number-of-arguments #<subr matching-paren> 2
matching-paren 2 !wrong-type-argument characterp nil
matching-paren 3 !wrong-type-argument characterp t
matching-paren 4-5 =nil
matching-paren 6-29 !wrong-type-argument characterp $1
max 0 !wrong-number-of-arguments #<subr max> 0
max 1,29,31-40,84-111 !wrong-type-argument number-or-marker-p nil
max 2,30,57 !wrong-type-argument number-or-marker-p t
max 3 =0
max 4-12,58-60,62,64 =$1
max 13-25,27-28,41-53,55-56 !wrong-type-argument number-or-marker-p $1
max 26,54,81 !error "Marker does not point anywhere"
max 61,63,65-67 =$2
max 68-80,82-83 !wrong-type-argument number-or-marker-p $2
max-char 0,2 =4194303
max-char 1 !wrong-number-of-arguments #<subr max-char> 2
max-char 3-29 =1114111
md5 0 !wrong-number-of-arguments #<subr md5> 0
md5 1 !wrong-number-of-arguments #<subr md5> 6
md5 2,30 !error "Invalid object argument" "nil"
md5 3,31 !error "Invalid object argument" t
md5 4,32 !error "Invalid object argument" 0
md5 5-13,19-20,22-25,27-29,33-41,47-48,50-53,55-112 !error "Invalid object argument" $1
md5 14,42 ="d41d8cd98f00b204e9800998ecf8427e"
md5 15,43 ="900150983cd24fb0d6963f7d28e17f72"
md5 16,44 ="1af6d6f2f682f76f80e606aeaaee1680"
md5 17,45 ="1557f7fa77c1b1d542d1450eb428f033"
md5 18,46 ="0713b5ca306e3b7f1012c23fe38678f0"
md5 26,54 !error "Selecting deleted buffer"
member 0 !wrong-number-of-arguments #<subr member> 0
member 1 !wrong-number-of-arguments #<subr member> 1
member 2 !wrong-number-of-arguments #<subr member> 3
member 3,22,58 =nil
member 4,59 !wrong-type-argument listp t
member 5,60 !wrong-type-argument listp 0
member 6-15,20-21,26 !wrong-type-argument listp $1
member 16-19,24-25,27-57,61-75,79-84 !wrong-type-argument listp $2
member 23 !circular-list #1=(3 1 2 . #1#)
member 76-78 =$2
memory-info 0 =cons
memory-use-counts 0 =cons
memq 0 !wrong-number-of-arguments #<subr memq> 0
memq 1 !wrong-number-of-arguments #<subr memq> 1
memq 2 !wrong-number-of-arguments #<subr memq> 3
memq 3,22,58 =nil
memq 4,59 !wrong-type-argument listp t
memq 5,60 !wrong-type-argument listp 0
memq 6-15,20-21,26 !wrong-type-argument listp $1
memq 16-19,24-25,27-57,61-75,79-84 !wrong-type-argument listp $2
memq 23 !circular-list #1=(3 1 2 . #1#)
memq 76-78 =$2
memql 0 !wrong-number-of-arguments #<subr memql> 0
memql 1 !wrong-number-of-arguments #<subr memql> 1
memql 2 !wrong-number-of-arguments #<subr memql> 3
memql 3,22,58 =nil
memql 4,59 !wrong-type-argument listp t
memql 5,60 !wrong-type-argument listp 0
memql 6-15,20-21,26 !wrong-type-argument listp $1
memql 16-19,24-25,27-57,61-75,79-84 !wrong-type-argument listp $2
memql 23 !circular-list #1=(3 1 2 . #1#)
memql 76-78 =$2
menu-bar-menu-at-x-y 4,6-8,10-57,59,61-62,64-85 =nil
merge-face-attribute 0 !wrong-number-of-arguments #<subr merge-face-attribute> 0
merge-face-attribute 1 !wrong-number-of-arguments #<subr merge-face-attribute> 2
merge-face-attribute 2 !wrong-number-of-arguments #<subr merge-face-attribute> 4
merge-face-attribute 3,58 =nil
merge-face-attribute 4,59 =t
merge-face-attribute 5,60 =0
merge-face-attribute 6-15,20-21,26,85-111 =$1
merge-face-attribute 16-19,22-25,27-57,61-84 =$2
message 0 !wrong-number-of-arguments #<subr message> 0
message 1,29 =nil
message 2,30 !wrong-type-argument stringp t
message 3,31 !wrong-type-argument stringp 0
message 4-12,18-28,32-40,46-111 !wrong-type-argument stringp $1
message 13-16,41-44 =$1
message-box 1,29 =nil
message-box 2,30 !wrong-type-argument stringp t
message-box 3,31 !wrong-type-argument stringp 0
message-box 4-12,18-28,32-40,46-111 !wrong-type-argument stringp $1
message-box 13-16,41-44 =$1
message-or-box 1,29 =nil
message-or-box 2,30 !wrong-type-argument stringp t
message-or-box 3,31 !wrong-type-argument stringp 0
message-or-box 4-12,18-28,32-40,46-111 !wrong-type-argument stringp $1
message-or-box 13-16,41-44 =$1
min 0 !wrong-number-of-arguments #<subr min> 0
min 1,29,31-40,84-111 !wrong-type-argument number-or-marker-p nil
min 2,30,57 !wrong-type-argument number-or-marker-p t
min 3,58 =0
min 4-12,59,61,63,65-66 =$1
min 13-25,27-28,41-53,55-56 !wrong-type-argument number-or-marker-p $1
min 26,54,81 !error "Marker does not point anywhere"
min 60,62,64,67 =$2
min 68-80,82-83 !wrong-type-argument number-or-marker-p $2
minibuffer-contents 0 ="one two\nthree\n"
minibuffer-contents-no-properties 0 ="one two\nthree\n"
minibuffer-depth 0 =0
minibuffer-innermost-command-loop-p 0,2-29 =nil
minibuffer-prompt 0 =nil
minibuffer-prompt-end 0 =1
minibuffer-selected-window 0 =nil
minibuffer-window 3 !wrong-type-argument frame-live-p t
minibuffer-window 4 !wrong-type-argument frame-live-p 0
minibuffer-window 5-29 !wrong-type-argument frame-live-p $1
minibufferp 0,2,14-18,26,30,42-46,54,58-84 =nil
minibufferp 3,31 !wrong-type-argument bufferp t
minibufferp 4,32 !wrong-type-argument bufferp 0
minibufferp 5-13,19-25,27-29,33-41,47-53,55-57 !wrong-type-argument bufferp $1
minor-mode-key-binding 2-84 =nil
mod 0 !wrong-number-of-arguments #<subr mod> 0
mod 1 !wrong-number-of-arguments #<subr mod> 1
mod 2 !wrong-number-of-arguments #<subr mod> 3
mod 3,31,58 !wrong-type-argument number-or-marker-p nil
mod 4,32,59 !wrong-type-argument number-or-marker-p t
mod 5,60 !arith-error
mod 6-11,33-38,61 =0
mod 12 =0.0
mod 13,40 =-0.0e+NaN
mod 14,41,62,64 =$1
mod 15-27,29-30,42-54,56-57 !wrong-type-argument number-or-marker-p $1
mod 28,55,82 !error "Marker does not point anywhere"
mod 39 =0.5
mod 63 =-2305843009213693951
mod 65 =-1208925819614629174706175
mod 66-67 =1.0
mod 68 =$2
mod 69-81,83-84 !wrong-type-argument number-or-marker-p $2
modify-category-entry 3,31 !wrong-type-argument consp nil
modify-category-entry 4,32 !wrong-type-argument consp t
modify-category-entry 5,60 !wrong-type-argument categoryp 0
modify-category-entry 6,85-112 !wrong-type-argument categoryp $1
modify-category-entry 7-9,34-36 !wrong-type-argument characterp $1
modify-category-entry 12-21,25-30,39-48,52-57 !wrong-type-argument consp $1
modify-category-entry 22,49 !wrong-type-argument characterp (2 3)
modify-category-entry 23,50 !wrong-type-argument characterp #1=(2 3 1 . #1#)
modify-category-entry 24,33,51,61-84 !wrong-type-argument categoryp $2
modify-category-entry 58 !wrong-type-argument categoryp nil
modify-category-entry 59 !wrong-type-argument categoryp t
modify-frame-parameters 3 =nil
modify-frame-parameters 4,32 !wrong-type-argument frame-live-p t
modify-frame-parameters 5,33 !wrong-type-argument frame-live-p 0
modify-frame-parameters 6-21,34-48,58-84 !wrong-type-argument frame-live-p $1
modify-frame-parameters 31 !wrong-type-argument listp $2
modify-syntax-entry 3,31 !wrong-type-argument characterp nil
modify-syntax-entry 4,32 !wrong-type-argument characterp t
modify-syntax-entry 5,60 !wrong-type-argument stringp 0
modify-syntax-entry 6,85 !wrong-type-argument stringp $1
modify-syntax-entry 7-21,25-30,34-48,52-57 !wrong-type-argument characterp $1
modify-syntax-entry 22,49 !wrong-type-argument characterp (2 3)
modify-syntax-entry 23,50 !wrong-type-argument characterp #1=(2 3 1 . #1#)
modify-syntax-entry 24,33,51,61-68,74-84 !wrong-type-argument stringp $2
modify-syntax-entry 58 !wrong-type-argument stringp nil
modify-syntax-entry 59 !wrong-type-argument stringp t
modify-syntax-entry 69 !error "Invalid syntax description letter: \0"
modify-syntax-entry 70-71 !error "Invalid syntax description letter: a"
modify-syntax-entry 86 !wrong-type-argument syntax-table-p t
modify-syntax-entry 87 !wrong-type-argument syntax-table-p 0
modify-syntax-entry 88 !wrong-type-argument syntax-table-p $1
modify-syntax-entry 89-112 !wrong-type-argument syntax-table-p $3
module-function-p 2-29 =nil
module-load 2 !wrong-type-argument stringp nil
module-load 3 !wrong-type-argument stringp t
module-load 4 !wrong-type-argument stringp 0
module-load 5-13,19-29 !wrong-type-argument stringp $1
module-load 14 !module-not-gpl-compatible $1
module-load 18 !module-open-failed $1 "\310\377: cannot open shared object file: No such file or directory"
mouse-position-in-root-frame 0 =(0 . 0)
move-overlay 0 !wrong-number-of-arguments #<subr move-overlay> 0
move-overlay 1 !wrong-number-of-arguments #<subr move-overlay> 2
move-overlay 2 !wrong-number-of-arguments #<subr move-overlay> 5
move-overlay 3,31 !wrong-type-argument overlayp nil
move-overlay 4,32 !wrong-type-argument overlayp t
move-overlay 5,33 !wrong-type-argument overlayp 0
move-overlay 6-30,34-111 !wrong-type-argument overlayp $1
