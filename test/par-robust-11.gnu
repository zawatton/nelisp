posix-string-match 3,31 !wrong-type-argument stringp nil
posix-string-match 4,32 !wrong-type-argument stringp t
posix-string-match 5,33 !wrong-type-argument stringp 0
posix-string-match 6-14,20-30,34-41,47-112 !wrong-type-argument stringp $1
posix-string-match 15-16,18-19 =0
posix-string-match 17 !invalid-regexp "Regular expression too big"
posix-string-match 42-46 !wrong-type-argument stringp $2
posn-at-point 0,2,4-10,30,32-38 =nil
posn-at-point 11-26,28-29,39-54,56-57 !wrong-type-argument integer-or-marker-p $1
posn-at-point 27,55 !error "Marker does not point anywhere"
posn-at-point 58 !wrong-type-argument window-live-p t
posn-at-point 59 !wrong-type-argument window-live-p 0
posn-at-point 60-84 !wrong-type-argument window-live-p $2
posn-at-x-y 3,31,58 !wrong-type-argument fixnump nil
posn-at-x-y 4,32,59 !wrong-type-argument fixnump t
posn-at-x-y 9,36 !wrong-type-argument wholenump $1
posn-at-x-y 10-30,37-57 !wrong-type-argument fixnump $1
posn-at-x-y 63 !wrong-type-argument wholenump $2
posn-at-x-y 64-84 !wrong-type-argument fixnump $2
posn-at-x-y 86 !wrong-type-argument frame-live-p t
posn-at-x-y 87 !wrong-type-argument frame-live-p 0
posn-at-x-y 88 !wrong-type-argument frame-live-p $1
posn-at-x-y 89-112 !wrong-type-argument frame-live-p $3
preceding-char 0 =110
preceding-char 1 !wrong-number-of-arguments #<subr preceding-char> 1
prefix-numeric-value 0 !wrong-number-of-arguments #<subr prefix-numeric-value> 0
prefix-numeric-value 1 !wrong-number-of-arguments #<subr prefix-numeric-value> 2
prefix-numeric-value 2-3,11-29 =1
prefix-numeric-value 4 =0
prefix-numeric-value 5-8 =$1
previous-char-property-change 2,30 !wrong-type-argument integer-or-marker-p nil
previous-char-property-change 3,31,58 !wrong-type-argument integer-or-marker-p t
previous-char-property-change 4,32 !args-out-of-range 0 0
previous-char-property-change 5,33,59-61,63,65 =$1
previous-char-property-change 6-10,34-38 !args-out-of-range $1 $1
previous-char-property-change 11-26,28-29,39-54,56-57 !wrong-type-argument integer-or-marker-p $1
previous-char-property-change 27,55,82 !error "Marker does not point anywhere"
previous-char-property-change 62 =$2
previous-char-property-change 66-81,83-84 !wrong-type-argument integer-or-marker-p $2
previous-frame 3,31 !wrong-type-argument frame-live-p t
previous-frame 4,32 !wrong-type-argument frame-live-p 0
previous-frame 5-29,33-57 !wrong-type-argument frame-live-p $1
previous-overlay-change 0 !wrong-number-of-arguments #<subr previous-overlay-change> 0
previous-overlay-change 1 !wrong-number-of-arguments #<subr previous-overlay-change> 2
previous-overlay-change 2 !wrong-type-argument integer-or-marker-p nil
previous-overlay-change 3 !wrong-type-argument integer-or-marker-p t
previous-overlay-change 4,6-10 =1
previous-overlay-change 5 =$1
previous-overlay-change 11-26,28-29 !wrong-type-argument integer-or-marker-p $1
previous-overlay-change 27 !error "Marker does not point anywhere"
previous-property-change 0 !wrong-number-of-arguments #<subr previous-property-change> 0
previous-property-change 1 !wrong-number-of-arguments #<subr previous-property-change> 4
previous-property-change 2,30 !wrong-type-argument integer-or-marker-p nil
previous-property-change 3,31,86 !wrong-type-argument integer-or-marker-p t
previous-property-change 4,32 !args-out-of-range 0 0
previous-property-change 5,33,70-73,81,85 =nil
previous-property-change 6-10,34-38,69 !args-out-of-range $1 $1
previous-property-change 11-26,28-29,39-54,56-57 !wrong-type-argument integer-or-marker-p $1
previous-property-change 27,55,110 !error "Marker does not point anywhere"
previous-property-change 58 !wrong-type-argument buffer-or-string-p t
previous-property-change 59 !wrong-type-argument buffer-or-string-p 0
previous-property-change 60 !wrong-type-argument buffer-or-string-p $1
previous-property-change 61-68,74-80,82-84 !wrong-type-argument buffer-or-string-p $2
previous-property-change 87 =0
previous-property-change 88 =$1
previous-property-change 89-91 =$3
previous-property-change 94-109,111-112 !wrong-type-argument integer-or-marker-p $3
previous-single-char-property-change 0 !wrong-number-of-arguments #<subr previous-single-char-property-change> 0
previous-single-char-property-change 1 !wrong-number-of-arguments #<subr previous-single-char-property-change> 1
previous-single-char-property-change 2 !wrong-number-of-arguments #<subr previous-single-char-property-change> 5
previous-single-char-property-change 3,31 !wrong-type-argument integer-or-marker-p nil
previous-single-char-property-change 4,32 !wrong-type-argument integer-or-marker-p t
previous-single-char-property-change 5,7,9,11 =1
previous-single-char-property-change 6,58-85 =$1
previous-single-char-property-change 8,35 !args-out-of-range 2305843009213693950
previous-single-char-property-change 12-27,29-30,39-54,56-57 !wrong-type-argument integer-or-marker-p $1
previous-single-char-property-change 28,55 !error "Marker does not point anywhere"
previous-single-char-property-change 33-34,36,38 =$2
previous-single-char-property-change 86 !wrong-type-argument bufferp t
previous-single-char-property-change 87 !wrong-type-argument bufferp 0
previous-single-char-property-change 88 !wrong-type-argument bufferp $1
previous-single-char-property-change 89-96,102-108,110-112 !wrong-type-argument bufferp $3
previous-single-char-property-change 97 !args-out-of-range $1 $1
previous-single-char-property-change 98-101 =0
previous-single-char-property-change 109 !error "Selecting deleted buffer"
previous-single-property-change 0 !wrong-number-of-arguments #<subr previous-single-property-change> 0
previous-single-property-change 1 !wrong-number-of-arguments #<subr previous-single-property-change> 1
previous-single-property-change 2 !wrong-number-of-arguments #<subr previous-single-property-change> 5
previous-single-property-change 3,31 !wrong-type-argument integer-or-marker-p nil
previous-single-property-change 4,32 !wrong-type-argument integer-or-marker-p t
previous-single-property-change 5,33 !args-out-of-range 0 0
previous-single-property-change 6,58-85,98-101,109 =nil
previous-single-property-change 7-11,34-38,97 !args-out-of-range $1 $1
previous-single-property-change 12-27,29-30,39-54,56-57 !wrong-type-argument integer-or-marker-p $1
previous-single-property-change 28,55 !error "Marker does not point anywhere"
previous-single-property-change 86 !wrong-type-argument buffer-or-string-p t
previous-single-property-change 87 !wrong-type-argument buffer-or-string-p 0
previous-single-property-change 88 !wrong-type-argument buffer-or-string-p $1
previous-single-property-change 89-96,102-108,110-112 !wrong-type-argument buffer-or-string-p $3
previous-window 3,31 !wrong-type-argument window-live-p t
previous-window 4,32 !wrong-type-argument window-live-p 0
previous-window 5-29,33-57 !wrong-type-argument window-live-p $1
1prin1 2,30 =nil
prin1 3,31 =t
prin1 4,32 =0
prin1 5-29,33-58,84-86 =$1
prin1 59 !invalid-function 0
prin1 60 !invalid-function $1
prin1 61-73,76-80,83 !invalid-function $2
prin1 74-75 !void-function $2
prin1 81 !error "Selecting deleted buffer"
prin1 82 !error "Marker does not point anywhere"
prin1 87 !wrong-type-argument consp 0
prin1 88,104-106 !wrong-type-argument consp $1
prin1 89-103,107-112 !wrong-type-argument consp $3
prin1-to-string 2,30 ="nil"
prin1-to-string 3,31 ="t"
prin1-to-string 4,32 ="0"
prin1-to-string 5,33,58-86 ="1"
prin1-to-string 6,34 ="-1"
prin1-to-string 7,35 ="2305843009213693951"
prin1-to-string 8,36 ="-2305843009213693952"
prin1-to-string 9,37 ="1208925819614629174706176"
prin1-to-string 10,38 ="-1208925819614629174706176"
prin1-to-string 11,39 ="1.5"
prin1-to-string 12,40 ="1.0e+INF"
prin1-to-string 13,41 ="0.0e+NaN"
prin1-to-string 14,42 ="\"\""
prin1-to-string 15,43 ="\"abc\""
prin1-to-string 16,44 ="\"aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa...[100006]
prin1-to-string 17,45 ="\"\x65e5\x672c\x8a9e\x00e9\""
prin1-to-string 18,46 ="\"\\310\\377\0\""
prin1-to-string 19,47 ="rf-sym"
prin1-to-string 20,48 =":rf-key"
prin1-to-string 21,49 ="(1 2 3)"
prin1-to-string 22,50 ="(1 2 3 1 2 . #2)"
prin1-to-string 23,51 ="(1 . 2)"
prin1-to-string 24,52 ="[1 2]"
prin1-to-string 25,53 ="[]"
prin1-to-string 26,54 ="#<killed buffer>"
prin1-to-string 27,55 ="#<marker in no buffer>"
prin1-to-string 28,56 ="#s(hash-table)"
prin1-to-string 29,57 ="#[(&rest _) (nil) (t)]"
prin1-to-string 87 !wrong-type-argument consp 0
prin1-to-string 88,104-106 !wrong-type-argument consp $1
prin1-to-string 89-103,107-112 !wrong-type-argument consp $3
1princ 2,30 =nil
princ 3,31 =t
princ 4,32 =0
princ 5-29,33-58,84 =$1
princ 59 !invalid-function 0
princ 60 !invalid-function $1
princ 61-73,76-80,83 !invalid-function $2
princ 74-75 !void-function $2
princ 81 !error "Selecting deleted buffer"
princ 82 !error "Marker does not point anywhere"

1
print 2,30 =nil
print 3,31 =t
print 4,32 =0
print 5-29,33-58,84 =$1
print 59 !invalid-function 0
print 60 !invalid-function $1
print 61-73,76-80,83 !invalid-function $2
print 74-75 !void-function $2
print 81 !error "Selecting deleted buffer"
print 82 !error "Marker does not point anywhere"
print--preprocess 2-29 =nil
process-attributes 2 !wrong-type-argument numberp nil
process-attributes 3 !wrong-type-argument numberp t
process-attributes 4,6 =symbol
process-attributes 5 =cons
process-attributes 7-13 !error "Not an in-range integer, integral float, or cons of integers"
process-attributes 14-29 !wrong-type-argument numberp $1
process-buffer 2 !wrong-type-argument processp nil
process-buffer 3 !wrong-type-argument processp t
process-buffer 4 !wrong-type-argument processp 0
process-buffer 5-29 !wrong-type-argument processp $1
process-coding-system 2 !wrong-type-argument processp nil
process-coding-system 3 !wrong-type-argument processp t
process-coding-system 4 !wrong-type-argument processp 0
process-coding-system 5-29 !wrong-type-argument processp $1
process-command 2 !wrong-type-argument processp nil
process-command 3 !wrong-type-argument processp t
process-command 4 !wrong-type-argument processp 0
process-command 5-29 !wrong-type-argument processp $1
process-contact 2,30 !wrong-type-argument processp nil
process-contact 3,31 !wrong-type-argument processp t
process-contact 4,32 !wrong-type-argument processp 0
process-contact 5-29,33-112 !wrong-type-argument processp $1
process-datagram-address 2 !wrong-type-argument processp nil
process-datagram-address 3 !wrong-type-argument processp t
process-datagram-address 4 !wrong-type-argument processp 0
process-datagram-address 5-29 !wrong-type-argument processp $1
process-exit-status 2 !wrong-type-argument processp nil
process-exit-status 3 !wrong-type-argument processp t
process-exit-status 4 !wrong-type-argument processp 0
process-exit-status 5-29 !wrong-type-argument processp $1
process-filter 2 !wrong-type-argument processp nil
process-filter 3 !wrong-type-argument processp t
process-filter 4 !wrong-type-argument processp 0
process-filter 5-29 !wrong-type-argument processp $1
process-id 2 !wrong-type-argument processp nil
process-id 3 !wrong-type-argument processp t
process-id 4 !wrong-type-argument processp 0
process-id 5-29 !wrong-type-argument processp $1
process-inherit-coding-system-flag 2 !wrong-type-argument processp nil
process-inherit-coding-system-flag 3 !wrong-type-argument processp t
process-inherit-coding-system-flag 4 !wrong-type-argument processp 0
process-inherit-coding-system-flag 5-29 !wrong-type-argument processp $1
process-list 0 =symbol
process-mark 2 !wrong-type-argument processp nil
process-mark 3 !wrong-type-argument processp t
process-mark 4 !wrong-type-argument processp 0
process-mark 5-29 !wrong-type-argument processp $1
process-name 2 !wrong-type-argument processp nil
process-name 3 !wrong-type-argument processp t
process-name 4 !wrong-type-argument processp 0
process-name 5-29 !wrong-type-argument processp $1
process-plist 2 !wrong-type-argument processp nil
process-plist 3 !wrong-type-argument processp t
process-plist 4 !wrong-type-argument processp 0
process-plist 5-29 !wrong-type-argument processp $1
process-query-on-exit-flag 2 !wrong-type-argument processp nil
process-query-on-exit-flag 3 !wrong-type-argument processp t
process-query-on-exit-flag 4 !wrong-type-argument processp 0
process-query-on-exit-flag 5-29 !wrong-type-argument processp $1
process-running-child-p 0,2 !error "Buffer rf-work has no process"
process-running-child-p 3 !wrong-type-argument processp t
process-running-child-p 4 !wrong-type-argument processp 0
process-running-child-p 5-13,19-25,27-29 !wrong-type-argument processp $1
process-running-child-p 14 !error "Process  does not exist"
process-running-child-p 15 !error "Process abc does not exist"
process-running-child-p 16 !error "Process aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa...[100025]
process-running-child-p 17 !error "Process \x65e5\x672c\x8a9e\x00e9 does not exist"
process-send-eof 0,2 !error "Buffer rf-work has no process"
process-send-eof 3 !wrong-type-argument processp t
process-send-eof 4 !wrong-type-argument processp 0
process-send-eof 5-13,19-25,27-29 !wrong-type-argument processp $1
process-send-eof 14 !error "Process  does not exist"
process-send-eof 15 !error "Process abc does not exist"
process-send-eof 16 !error "Process aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa...[100025]
process-send-eof 17 !error "Process \x65e5\x672c\x8a9e\x00e9 does not exist"
process-send-region 3,31 !error "Buffer rf-work has no process"
process-send-region 4,32 !wrong-type-argument processp t
process-send-region 5,33 !wrong-type-argument processp 0
process-send-region 6-14,20-26,28-30,34-41,47-53,55-111 !wrong-type-argument processp $1
process-send-region 15,42 !error "Process  does not exist"
process-send-region 16,43 !error "Process abc does not exist"
process-send-region 17,44 !error "Process aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa...[100025]
process-send-region 18,45 !error "Process \x65e5\x672c\x8a9e\x00e9 does not exist"
process-send-string 3,58 !wrong-type-argument stringp nil
process-send-string 4,59 !wrong-type-argument stringp t
process-send-string 5,60 !wrong-type-argument stringp 0
process-send-string 6-14,20-21,26 !wrong-type-argument stringp $1
process-send-string 15 !error "Process  does not exist"
process-send-string 16 !error "Process abc does not exist"
process-send-string 17 !error "Process aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa...[100025]
process-send-string 18 !error "Process \x65e5\x672c\x8a9e\x00e9 does not exist"
process-send-string 22-25,27-57,61-68,74-84 !wrong-type-argument stringp $2
process-send-string 69-73 !wrong-type-argument processp $1
process-sentinel 2 !wrong-type-argument processp nil
process-sentinel 3 !wrong-type-argument processp t
process-sentinel 4 !wrong-type-argument processp 0
process-sentinel 5-29 !wrong-type-argument processp $1
process-status 2 !error "Buffer rf-work has no process"
process-status 3 !wrong-type-argument processp t
process-status 4 !wrong-type-argument processp 0
process-status 5-13,19-25,27-29 !wrong-type-argument processp $1
process-status 14-18 =nil
process-thread 2 !wrong-type-argument processp nil
process-thread 3 !wrong-type-argument processp t
process-thread 4 !wrong-type-argument processp 0
process-thread 5-29 !wrong-type-argument processp $1
process-tty-name 2,30 !wrong-type-argument processp nil
process-tty-name 3,31 !wrong-type-argument processp t
process-tty-name 4,32 !wrong-type-argument processp 0
process-tty-name 5-29,33-84 !wrong-type-argument processp $1
process-type 2 !error "Buffer rf-work has no process"
process-type 3 !wrong-type-argument processp t
process-type 4 !wrong-type-argument processp 0
process-type 5-13,19-25,27-29 !wrong-type-argument processp $1
process-type 14 !error "Process  does not exist"
process-type 15 !error "Process abc does not exist"
process-type 16 !error "Process aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa...[100025]
process-type 17 !error "Process \x65e5\x672c\x8a9e\x00e9 does not exist"
processp 2-29 =nil
profiler-cpu-log 0 =nil
profiler-cpu-running-p 0 =nil
profiler-cpu-start 2-4 !error "Invalid sampling interval"
profiler-cpu-start 5 =t
profiler-cpu-start 7,9 !error "CPU profiler is already running"
profiler-cpu-stop 0 =t
profiler-memory-log 0 =nil
profiler-memory-running-p 0 =nil
profiler-memory-start 0 =t
profiler-memory-stop 0 =t
proper-list-p 2 =0
proper-list-p 3-20,22-29 =nil
proper-list-p 21 =3
propertize 1 !wrong-type-argument stringp nil
propertize 2 !wrong-type-argument stringp t
propertize 3 !wrong-type-argument stringp 0
propertize 4-12,18-28,84-111 !wrong-type-argument stringp $1
propertize 13 =$1
propertize 14 ="abc"
propertize 15 ="aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa...[100002]
propertize 16 ="\x65e5\x672c\x8a9e\x00e9"
propertize 17 ="\310\377\0"
propertize 29-83 !wrong-number-of-arguments propertize 2
provide 2,30 =nil
provide 3,31 =t
provide 4,32 !wrong-type-argument symbolp 0
provide 5-18,21-29,33-46,49-84 !wrong-type-argument symbolp $1
provide 19-20,47-48 =$1
put 0 !wrong-number-of-arguments #<subr put> 0
put 1 !wrong-number-of-arguments #<subr put> 2
put 2 !wrong-number-of-arguments #<subr put> 4
put 3 =nil
put 4 =t
put 5,33 !wrong-type-argument symbolp 0
put 6-19,22-30,34-46,49-111 !wrong-type-argument symbolp $1
put 20-21 =$1
put 31-32,47-48 =$2
put-text-property 0 !wrong-number-of-arguments #<subr put-text-property> 0
put-text-property 1 !wrong-number-of-arguments #<subr put-text-property> 3
put-text-property 2 !wrong-number-of-arguments #<subr put-text-property> 6
put-text-property 3,31,58 !wrong-type-argument integer-or-marker-p nil
put-text-property 4,32,59 !wrong-type-argument integer-or-marker-p t
put-text-property 5-11,85-111 =nil
put-text-property 12-27,29-30,39-54,56-57 !wrong-type-argument integer-or-marker-p $1
put-text-property 28,55,82 !error "Marker does not point anywhere"
put-text-property 33 !args-out-of-range 0 $2
put-text-property 34,36,38,62,64 !args-out-of-range $1 $2
put-text-property 66-81,83-84 !wrong-type-argument integer-or-marker-p $2
put-unicode-property-internal 3,31 !wrong-type-argument char-table-p nil
put-unicode-property-internal 4,32 !wrong-type-argument char-table-p t
put-unicode-property-internal 5,33 !wrong-type-argument char-table-p 0
put-unicode-property-internal 6-30,34-111 !wrong-type-argument char-table-p $1
puthash 0 !wrong-number-of-arguments #<subr puthash> 0
puthash 1 !wrong-number-of-arguments #<subr puthash> 2
puthash 2 !wrong-number-of-arguments #<subr puthash> 4
puthash 3,85 !wrong-type-argument hash-table-p nil
puthash 4,86 !wrong-type-argument hash-table-p t
puthash 5,87 !wrong-type-argument hash-table-p 0
puthash 6-15,20-21,26,58-84 !wrong-type-argument hash-table-p $1
puthash 16-19,22-25,27-28,30,88-109,111 !wrong-type-argument hash-table-p $3
puthash 29 =$2
puthash 31-57 !wrong-type-argument hash-table-p $2
puthash 110 =$1
query-font 2 !wrong-type-argument font-object nil
query-font 3 !wrong-type-argument font-object t
query-font 4 !wrong-type-argument font-object 0
query-font 5-29 !wrong-type-argument font-object $1
raise-frame 0,2 =nil
raise-frame 3 !wrong-type-argument frame-live-p t
raise-frame 4 !wrong-type-argument frame-live-p 0
raise-frame 5-20 !wrong-type-argument frame-live-p $1
random 0,2-3,5,7,9,11-29 =integer
random 1 !wrong-number-of-arguments #<subr random> 2
random 4 !args-out-of-range 0
random 6,8,10 !args-out-of-range $1
rassoc 0 !wrong-number-of-arguments #<subr rassoc> 0
rassoc 1 !wrong-number-of-arguments #<subr rassoc> 1
rassoc 2 !wrong-number-of-arguments #<subr rassoc> 3
rassoc 3,22,58,76 =nil
rassoc 4,59 !wrong-type-argument listp t
rassoc 5,60 !wrong-type-argument listp 0
rassoc 6-15,20-21,26 !wrong-type-argument listp $1
rassoc 16-19,24-25,27-57,61-75,78-84 !wrong-type-argument listp $2
rassoc 23,77 !circular-list #1=(3 1 2 . #1#)
rassq 0 !wrong-number-of-arguments #<subr rassq> 0
rassq 1 !wrong-number-of-arguments #<subr rassq> 1
rassq 2 !wrong-number-of-arguments #<subr rassq> 3
rassq 3,22,58,76 =nil
rassq 4,59 !wrong-type-argument listp t
rassq 5,60 !wrong-type-argument listp 0
rassq 6-15,20-21,26 !wrong-type-argument listp $1
rassq 16-19,24-25,27-57,61-75,78-84 !wrong-type-argument listp $2
rassq 23,77 !circular-list #1=(3 1 2 . #1#)
re--describe-compiled 2,30 !wrong-type-argument stringp nil
re--describe-compiled 3,31 !wrong-type-argument stringp t
re--describe-compiled 4,32 !wrong-type-argument stringp 0
re--describe-compiled 5-13,19-29,33-41,47-84 !wrong-type-argument stringp $1
re--describe-compiled 14-15,17-18,42-43,45-46 !error "Not available: rebuild with --enable-checking"
re-search-backward 0 !wrong-number-of-arguments #<subr re-search-backward> 0
re-search-backward 1 !wrong-number-of-arguments #<subr re-search-backward> 5
re-search-backward 4,32 !wrong-type-argument stringp 0
re-search-backward 5-13,21-29,33-41,49-57,59-61,63,65,85-112 !wrong-type-argument stringp $1
re-search-backward 14,42 =3
re-search-backward 15,17-18,43,45-46 !search-failed $1
re-search-forward 0 !wrong-number-of-arguments #<subr re-search-forward> 0
re-search-forward 1 !wrong-number-of-arguments #<subr re-search-forward> 5
re-search-forward 2,30 !wrong-type-argument stringp nil
re-search-forward 3,31 !wrong-type-argument stringp t
re-search-forward 4,32 !wrong-type-argument stringp 0
re-search-forward 5-13,19-29,33-41,47-81,83-112 !wrong-type-argument stringp $1
re-search-forward 14,42 =3
re-search-forward 15,17-18,43,45-46 !search-failed $1
read 0,2 =rf-input
read 1 !wrong-number-of-arguments #<subr read> 2
read 4 !invalid-function 0
read 5-13,21-25,28 !invalid-function $1
read 14,29 !end-of-file
read 15 =abc
read 16 =aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa...[100000]
read 17 =日本語é
read 19-20 !void-function $1
read 26 !end-of-file $1
read-from-string 0 !wrong-number-of-arguments #<subr read-from-string> 0
read-from-string 1 !wrong-number-of-arguments #<subr read-from-string> 4
read-from-string 2,30 !wrong-type-argument stringp nil
read-from-string 3,31 !wrong-type-argument stringp t
read-from-string 4,32 !wrong-type-argument stringp 0
read-from-string 5-13,19-29,33-41,47-112 !wrong-type-argument stringp $1
read-from-string 14,42 !end-of-file
read-from-string 15,43 =(abc . 3)
read-from-string 16,44 =(aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa...[100011]
read-from-string 17,45 =(日本語é . 4)
read-positioning-symbols 0,2 =#<symbol rf-input at 0>
read-positioning-symbols 1 !wrong-number-of-arguments #<subr read-positioning-symbols> 2
read-positioning-symbols 4 !invalid-function 0
read-positioning-symbols 5-13,21-25,28 !invalid-function $1
read-positioning-symbols 14,29 !end-of-file
read-positioning-symbols 15 =#<symbol abc at 0>
read-positioning-symbols 16 =#<symbol aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa...[100015]
read-positioning-symbols 17 =#<symbol 日本語é at 0>
read-positioning-symbols 19-20 !void-function $1
read-positioning-symbols 26 !end-of-file $1
recent-auto-save-p 0 =nil
recent-keys 0,2-29 =vector
recenter 0,2-84 !error "\x2018recenter\x2019ing a window that does not display current-buffer"
record 0 !wrong-number-of-arguments #<subr record> 0
record 1 =#s(nil)
record 2 =#s(t)
record 3 =#s(0)
record 4 =#s(1)
record 5 =#s(-1)
record 6 =#s(2305843009213693951)
record 7 =#s(-2305843009213693952)
record 8 =#s(1208925819614629174706176)
record 9 =#s(-1208925819614629174706176)
record 10 =#s(1.5)
record 11 =#s(1.0e+INF)
record 12 =#s(0.0e+NaN)
record 13 =#s("")
record 14 =#s("abc")
record 15 =#s("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa...[100006]
record 16 =#s("\x65e5\x672c\x8a9e\x00e9")
record 17 =#s("\310\377\0")
record 18 =#s(rf-sym)
record 19 =#s(:rf-key)
record 20 =#s((1 2 3))
record 21 =#s(#1=(1 2 3 . #1#))
record 22 =#s((1 . 2))
record 23 =#s([1 2])
record 24 =#s([])
record 25 =#s(#<killed buffer>)
record 26 =#s(#<marker in no buffer>)
record 27 =#s(#s(hash-table))
record 28 =#s(#[(&rest _) (nil) (t)])
record 29 =#s(nil nil)
record 30 =#s(t nil)
record 31 =#s(0 nil)
record 32 =#s(1 nil)
record 33 =#s(-1 nil)
record 34 =#s(2305843009213693951 nil)
record 35 =#s(-2305843009213693952 nil)
record 36 =#s(1208925819614629174706176 nil)
record 37 =#s(-1208925819614629174706176 nil)
record 38 =#s(1.5 nil)
record 39 =#s(1.0e+INF nil)
record 40 =#s(0.0e+NaN nil)
record 41 =#s("" nil)
record 42 =#s("abc" nil)
record 43 =#s("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa...[100010]
record 44 =#s("\x65e5\x672c\x8a9e\x00e9" nil)
record 45 =#s("\310\377\0" nil)
record 46 =#s(rf-sym nil)
record 47 =#s(:rf-key nil)
record 48 =#s((1 2 3) nil)
record 49 =#s(#1=(1 2 3 . #1#) nil)
record 50 =#s((1 . 2) nil)
record 51 =#s([1 2] nil)
record 52 =#s([] nil)
record 53 =#s(#<killed buffer> nil)
record 54 =#s(#<marker in no buffer> nil)
record 55 =#s(#s(hash-table) nil)
record 56 =#s(#[(&rest _) (nil) (t)] nil)
record 57 =#s(1 t)
record 58 =#s(1 0)
record 59 =#s(1 1)
record 60 =#s(1 -1)
record 61 =#s(1 2305843009213693951)
record 62 =#s(1 -2305843009213693952)
record 63 =#s(1 1208925819614629174706176)
record 64 =#s(1 -1208925819614629174706176)
record 65 =#s(1 1.5)
record 66 =#s(1 1.0e+INF)
record 67 =#s(1 0.0e+NaN)
record 68 =#s(1 "")
record 69 =#s(1 "abc")
record 70 =#s(1 "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa...[100008]
record 71 =#s(1 "\x65e5\x672c\x8a9e\x00e9")
record 72 =#s(1 "\310\377\0")
record 73 =#s(1 rf-sym)
record 74 =#s(1 :rf-key)
record 75 =#s(1 (1 2 3))
record 76 =#s(1 #1=(1 2 3 . #1#))
record 77 =#s(1 (1 . 2))
record 78 =#s(1 [1 2])
record 79 =#s(1 [])
record 80 =#s(1 #<killed buffer>)
record 81 =#s(1 #<marker in no buffer>)
record 82 =#s(1 #s(hash-table))
record 83 =#s(1 #[(&rest _) (nil) (t)])
record 84 =#s(1 nil nil)
record 85 =#s(1 nil t)
record 86 =#s(1 nil 0)
record 87 =#s(1 nil 1)
record 88 =#s(1 nil -1)
record 89 =#s(1 nil 2305843009213693951)
record 90 =#s(1 nil -2305843009213693952)
record 91 =#s(1 nil 1208925819614629174706176)
record 92 =#s(1 nil -1208925819614629174706176)
record 93 =#s(1 nil 1.5)
record 94 =#s(1 nil 1.0e+INF)
record 95 =#s(1 nil 0.0e+NaN)
record 96 =#s(1 nil "")
record 97 =#s(1 nil "abc")
record 98 =#s(1 nil "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa...[100012]
record 99 =#s(1 nil "\x65e5\x672c\x8a9e\x00e9")
record 100 =#s(1 nil "\310\377\0")
record 101 =#s(1 nil rf-sym)
record 102 =#s(1 nil :rf-key)
record 103 =#s(1 nil (1 2 3))
record 104 =#s(1 nil #1=(1 2 3 . #1#))
record 105 =#s(1 nil (1 . 2))
record 106 =#s(1 nil [1 2])
record 107 =#s(1 nil [])
record 108 =#s(1 nil #<killed buffer>)
record 109 =#s(1 nil #<marker in no buffer>)
record 110 =#s(1 nil #s(hash-table))
record 111 =#s(1 nil #[(&rest _) (nil) (t)])
recordp 0 !wrong-number-of-arguments #<subr recordp> 0
recordp 1 !wrong-number-of-arguments #<subr recordp> 2
recordp 2-25,28-29 =nil
recursion-depth 0 =0
redirect-debugging-output 2,30 =nil
redirect-debugging-output 3,31 !wrong-type-argument stringp t
redirect-debugging-output 4,32 !wrong-type-argument stringp 0
redirect-debugging-output 5-13,19-29,33-41,47-84 !wrong-type-argument stringp $1
redirect-frame-focus 2,30 =nil
redirect-frame-focus 3,31 !wrong-type-argument framep t
redirect-frame-focus 4,32 !wrong-type-argument framep 0
redirect-frame-focus 5-29,33-84 !wrong-type-argument framep $1
redisplay 0,2-29 =t
redraw-display 0 =nil
