thread-live-p 2 !wrong-type-argument threadp nil
thread-live-p 3 !wrong-type-argument threadp t
thread-live-p 4 !wrong-type-argument threadp 0
thread-live-p 5-29 !wrong-type-argument threadp $1
thread-name 2 !wrong-type-argument threadp nil
thread-name 3 !wrong-type-argument threadp t
thread-name 4 !wrong-type-argument threadp 0
thread-name 5-29 !wrong-type-argument threadp $1
thread-set-buffer-disposition 3,31 !wrong-type-argument threadp nil
thread-set-buffer-disposition 4,32 !wrong-type-argument threadp t
thread-set-buffer-disposition 5,33 !wrong-type-argument threadp 0
thread-set-buffer-disposition 6-30,34-84 !wrong-type-argument threadp $1
thread-signal 3,31 !wrong-type-argument threadp nil
thread-signal 4,32 !wrong-type-argument threadp t
thread-signal 5,33 !wrong-type-argument threadp 0
thread-signal 6-30,34-111 !wrong-type-argument threadp $1
thread-yield 0 =nil
threadp 2-29 =nil
throw 3 !no-catch nil nil
throw 4 !no-catch t t
throw 5 !no-catch 0 0
throw 6-15,20-21,26 !no-catch $1 $1
throw 16-19,22-25,27-30,34-57,61-84 !no-catch $1 $2
throw 31 !no-catch nil $2
throw 32 !no-catch t $2
throw 33 !no-catch 0 $2
throw 58 !no-catch $1 nil
throw 59 !no-catch $1 t
throw 60 !no-catch $1 0
time-add 4,14-21,25-30,32,41-48,52-57,59,68-75,79-84 !error "Invalid time specification"
time-add 5,34,61 =0
time-add 6 =2
time-add 7 =-2
time-add 8 =4611686018427387902
time-add 9 =-4611686018427387904
time-add 10 =2417851639229258349412352
time-add 11 =-2417851639229258349412352
time-add 12 =(13510798882111488 . 4503599627370496)
time-add 13,40,67 !error "Specified time is not representable"
time-add 22 =(2 4 6 0)
time-add 23 =(2 4 6 2)
time-add 24 =(2 . 2)
time-add 33 =$2
time-add 35,62 =2305843009213693952
time-add 36,63 =-2305843009213693951
time-add 37,64 =1208925819614629174706177
time-add 38,65 =-1208925819614629174706175
time-add 39,66 =(0 2 500000 0)
time-add 49,76 =(1 3 3 0)
time-add 50,77 =(1 3 3 1)
time-add 51,78 =(3 . 2)
time-add 60 =$1
time-convert 2,4-11,21-23,30,32-39,49-51,58,60,62,64 =cons
time-convert 3,13-20,24-29,31,41-48,52-57 !error "Invalid time specification"
time-convert 12,40 !error "Specified time is not representable"
time-convert 59 !error "Invalid time frequency" 0
time-convert 61,63,65-84 !error "Invalid time frequency" $2
time-equal-p 3-15,20-24,26 =t
time-equal-p 16-19,25,27-30,32,41-48,52-57,59,68-75,79-84 !error "Invalid time specification"
time-equal-p 31,33-39,49-51,58,60-66,76-78 =nil
time-equal-p 40,67 !error "Specified time is not representable"
time-less-p 3-15,20-24,26,31,35,37,39,49-50,60-61,63,65,78 =nil
time-less-p 16-19,25,27-30,32,41-48,52-57,59,68-75,79-84 !error "Invalid time specification"
time-less-p 33-34,36,38,51,58,62,64,66,76-77 =t
time-less-p 40,67 !error "Specified time is not representable"
time-subtract 3-9,15,20-23,26 =(0 0 0 0)
time-subtract 10-11 =0
time-subtract 16-19,25,27-30,32,41-48,52-57,59,68-75,79-84 !error "Invalid time specification"
time-subtract 24 =(0 . 2)
time-subtract 33 =-1
time-subtract 34 =-2
time-subtract 35 =2305843009213693950
time-subtract 36 =-2305843009213693953
time-subtract 37 =1208925819614629174706175
time-subtract 38 =-1208925819614629174706177
time-subtract 39 =(0 0 500000 0)
time-subtract 40,67 !error "Specified time is not representable"
time-subtract 49 =(1 1 3 0)
time-subtract 50 =(1 1 3 1)
time-subtract 51 =(-1 . 2)
time-subtract 60 =$1
time-subtract 61 =2
time-subtract 62 =-2305843009213693950
time-subtract 63 =2305843009213693953
time-subtract 64 =-1208925819614629174706175
time-subtract 65 =1208925819614629174706177
time-subtract 66 =(-1 65535 500000 0)
time-subtract 76 =(-2 65534 999997 0)
time-subtract 77 =(-2 65534 999996 999999)
time-subtract 78 =(1 . 2)
tool-bar-pixel-width 0,2-29 =0
translate-region-internal 3,31,58 !wrong-type-argument integer-or-marker-p nil
translate-region-internal 4,32,59 !wrong-type-argument integer-or-marker-p t
translate-region-internal 5 !args-out-of-range #<buffer rf-work> 0 0
translate-region-internal 6,85-95,101-111 !error "Not a translation table"
translate-region-internal 7-11 !args-out-of-range #<buffer rf-work> $1 $1
translate-region-internal 12-27,29-30,39-54,56-57 !wrong-type-argument integer-or-marker-p $1
translate-region-internal 33 !args-out-of-range #<buffer rf-work> 0 $2
translate-region-internal 34-38,61-65 !args-out-of-range #<buffer rf-work> $1 $2
translate-region-internal 60 !args-out-of-range #<buffer rf-work> $1 0
translate-region-internal 66-81,83-84 !wrong-type-argument integer-or-marker-p $2
translate-region-internal 96-100 =0
transpose-regions 5 !args-out-of-range #<buffer rf-work> 0 0
transpose-regions 6 =nil
transpose-regions 7-11 !args-out-of-range #<buffer rf-work> $1 $1
transpose-regions 12 !wrong-type-argument integer-or-marker-p $1
transpose-regions 28,55,82,109 !error "Marker does not point anywhere"
transpose-regions 33 !args-out-of-range #<buffer rf-work> 0 $2
transpose-regions 34,36,38,62,64 !args-out-of-range #<buffer rf-work> $1 $2
transpose-regions 87 !args-out-of-range #<buffer rf-work> 0 $1
transpose-regions 88,90,92 !args-out-of-range #<buffer rf-work> $3 $1
transpose-regions 93 !wrong-type-argument integer-or-marker-p $3
treesit-available-p 0 =nil
truncate 0 !wrong-number-of-arguments #<subr truncate> 0
truncate 1 !wrong-number-of-arguments #<subr truncate> 3
truncate 2,30 !wrong-type-argument numberp nil
truncate 3,31,58 !wrong-type-argument numberp t
truncate 4,32,62-67 =0
truncate 5-10,33-38,60 =$1
truncate 11,39 =1
truncate 12-13,40-41,68 !overflow-error
truncate 14-29,42-57 !wrong-type-argument numberp $1
truncate 59 !arith-error
truncate 61 =$2
truncate 69-84 !wrong-type-argument numberp $2
try-completion 3,31 !wrong-type-argument stringp nil
try-completion 4,32 !wrong-type-argument stringp t
try-completion 5,33 !wrong-type-argument stringp 0
try-completion 6-14,20-24,27-30,34-41,47-78,81-112 !wrong-type-argument stringp $1
try-completion 15 !invalid-function $1
try-completion 16-19,42-46 !invalid-function $2
tty--output-buffer-size 0,2 !error "Not a tty terminal"
tty--output-buffer-size 3 !wrong-type-argument terminal-live-p t
tty--output-buffer-size 4 !wrong-type-argument terminal-live-p 0
tty--output-buffer-size 5-29 !wrong-type-argument terminal-live-p $1
tty--set-output-buffer-size 2-3,6,8,10-31,34,36,38-57 !error "Invalid output buffer size"
tty--set-output-buffer-size 4-5,7,32-33,35 !error "Attempt to suspend a non-text terminal device"
tty--set-output-buffer-size 58 !wrong-type-argument terminal-live-p t
tty--set-output-buffer-size 59 !wrong-type-argument terminal-live-p 0
tty--set-output-buffer-size 60 !wrong-type-argument terminal-live-p $1
tty--set-output-buffer-size 61-84 !wrong-type-argument terminal-live-p $2
tty-display-color-cells 0,2 =0
tty-display-color-cells 3 !wrong-type-argument terminal-live-p t
tty-display-color-cells 4 !wrong-type-argument terminal-live-p 0
tty-display-color-cells 5-29 !wrong-type-argument terminal-live-p $1
tty-display-color-p 0,2 =nil
tty-display-color-p 1 !wrong-number-of-arguments #<subr tty-display-color-p> 2
tty-display-color-p 3 !wrong-type-argument terminal-live-p t
tty-display-color-p 4 !wrong-type-argument terminal-live-p 0
tty-display-color-p 5-29 !wrong-type-argument terminal-live-p $1
tty-frame-at 3-4,7-8,10-32,34-35,37-59,61-62,64-84 =nil
tty-frame-edges 0,2,30,58-84 =nil
tty-frame-edges 3,31 !wrong-type-argument frame-live-p t
tty-frame-edges 4,32 !wrong-type-argument frame-live-p 0
tty-frame-edges 5-29,33-57 !wrong-type-argument frame-live-p $1
tty-frame-geometry 0,2 =nil
tty-frame-geometry 3 !wrong-type-argument frame-live-p t
tty-frame-geometry 4 !wrong-type-argument frame-live-p 0
tty-frame-geometry 5-29 !wrong-type-argument frame-live-p $1
tty-frame-list-z-order 3 !wrong-type-argument frame-live-p t
tty-frame-list-z-order 4 !wrong-type-argument frame-live-p 0
tty-frame-list-z-order 5-29 !wrong-type-argument frame-live-p $1
tty-frame-restack 3-112 !error "tty-frame-restack is not implemented"
tty-no-underline 0,2 =nil
tty-no-underline 3 !wrong-type-argument terminal-live-p t
tty-no-underline 4 !wrong-type-argument terminal-live-p 0
tty-no-underline 5-29 !wrong-type-argument terminal-live-p $1
tty-suppress-bold-inverse-default-colors 2 =nil
tty-suppress-bold-inverse-default-colors 3 =t
tty-suppress-bold-inverse-default-colors 4 =0
tty-suppress-bold-inverse-default-colors 5-29 =$1
tty-top-frame 0,2 =nil
tty-top-frame 3 !wrong-type-argument terminal-live-p t
tty-top-frame 4 !wrong-type-argument terminal-live-p 0
tty-top-frame 5-29 !wrong-type-argument terminal-live-p $1
tty-type 0,2 =nil
tty-type 3 !wrong-type-argument terminal-live-p t
tty-type 4 !wrong-type-argument terminal-live-p 0
tty-type 5-29 !wrong-type-argument terminal-live-p $1
type-of 0 !wrong-number-of-arguments #<subr type-of> 0
type-of 1 !wrong-number-of-arguments #<subr type-of> 2
type-of 2-3,19-20 =symbol
type-of 4-10 =integer
type-of 11-13 =float
type-of 14-18 =string
type-of 21-23 =cons
type-of 24-25 =vector
type-of 26 =buffer
type-of 27 =marker
type-of 28 =hash-table
type-of 29 =interpreted-function
uncombine-window 3 !wrong-type-argument window-valid-p t
uncombine-window 4 !wrong-type-argument window-valid-p 0
uncombine-window 5-29 !wrong-type-argument window-valid-p $1
undo-boundary 0 =nil
unencodable-char-position 3 !wrong-type-argument integer-or-marker-p nil
unencodable-char-position 4,86 !coding-system-error t
unencodable-char-position 5,87 !wrong-type-argument symbolp 0
unencodable-char-position 6-15,26,58-84 !wrong-type-argument symbolp $1
unencodable-char-position 16-19,22-25,27-30,88-100,103-111 !wrong-type-argument symbolp $3
unencodable-char-position 20-21 !coding-system-error $1
unencodable-char-position 31-57 !wrong-type-argument symbolp $2
unencodable-char-position 85 =nil
unencodable-char-position 101-102 !coding-system-error $3
unhandled-file-name-directory 2 !wrong-type-argument stringp nil
unhandled-file-name-directory 3 !wrong-type-argument stringp t
unhandled-file-name-directory 4 !wrong-type-argument stringp 0
unhandled-file-name-directory 5-13,19-29 !wrong-type-argument stringp $1
unhandled-file-name-directory 14 ="./"
unhandled-file-name-directory 15 ="abc/"
unhandled-file-name-directory 16 ="aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa...[100003]
unhandled-file-name-directory 17 ="\x65e5\x672c\x8a9e\x00e9/"
unhandled-file-name-directory 18 ="\310\377\0/"
unibyte-char-to-multibyte 0 !wrong-number-of-arguments #<subr unibyte-char-to-multibyte> 0
unibyte-char-to-multibyte 1 !wrong-number-of-arguments #<subr unibyte-char-to-multibyte> 2
unibyte-char-to-multibyte 2 !wrong-type-argument characterp nil
unibyte-char-to-multibyte 3 !wrong-type-argument characterp t
unibyte-char-to-multibyte 4 =0
unibyte-char-to-multibyte 5 =$1
unibyte-char-to-multibyte 6-29 !wrong-type-argument characterp $1
unibyte-string 0 =""
unibyte-string 1,29,31-32,57-111 !wrong-type-argument integerp nil
unibyte-string 2,30 !wrong-type-argument integerp t
unibyte-string 3 ="\0"
unibyte-string 4 ="\1"
unibyte-string 5-7,33-35 !args-out-of-range $1 0 255
unibyte-string 10-28,38-56 !wrong-type-argument integerp $1
unicode-property-table-internal 2-29 =nil
unify-charset 2,30 !wrong-type-argument charsetp nil
unify-charset 3,31 !wrong-type-argument charsetp t
unify-charset 4,32 !wrong-type-argument charsetp 0
unify-charset 5-29,33-112 !wrong-type-argument charsetp $1
unintern 4,59 !wrong-type-argument obarrayp t
unintern 5,60 !wrong-type-argument obarrayp 0
unintern 6-15,20-21,26 !wrong-type-argument obarrayp $1
unintern 16-19,22-25,27-57,61-84 !wrong-type-argument obarrayp $2
unintern 58 !wrong-type-argument stringp $1
unix-sync 0 =nil
upcase 0 !wrong-number-of-arguments #<subr upcase> 0
upcase 1 !wrong-number-of-arguments #<subr upcase> 2
upcase 2 !wrong-type-argument char-or-string-p nil
upcase 3 !wrong-type-argument char-or-string-p t
upcase 4 =0
upcase 5,7,14 =$1
upcase 6,8-13,19-29 !wrong-type-argument char-or-string-p $1
upcase 15 ="ABC"
upcase 16 ="AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA...[100002]
upcase 17 ="\x65e5\x672c\x8a9e\x00c9"
upcase 18 ="\310\377\0"
upcase-initials 0 !wrong-number-of-arguments #<subr upcase-initials> 0
upcase-initials 1 !wrong-number-of-arguments #<subr upcase-initials> 2
upcase-initials 2 !wrong-type-argument char-or-string-p nil
upcase-initials 3 !wrong-type-argument char-or-string-p t
upcase-initials 4 =0
upcase-initials 5,7,14 =$1
upcase-initials 6,8-13,19-29 !wrong-type-argument char-or-string-p $1
upcase-initials 15 ="Abc"
upcase-initials 16 ="Aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa...[100002]
upcase-initials 17 ="\x65e5\x672c\x8a9e\x00e9"
upcase-initials 18 ="\310\377\0"
upcase-initials-region 2 !wrong-number-of-arguments #<subr upcase-initials-region> 4
upcase-initials-region 3,31,58 !wrong-type-argument integer-or-marker-p nil
upcase-initials-region 4,32,59 !wrong-type-argument integer-or-marker-p t
upcase-initials-region 5 !args-out-of-range #<buffer rf-work> 0 0
upcase-initials-region 6,85 =nil
upcase-initials-region 7-11 !args-out-of-range #<buffer rf-work> $1 $1
upcase-initials-region 12-27,29-30,39-54,56-57 !wrong-type-argument integer-or-marker-p $1
upcase-initials-region 28,55,82 !error "Marker does not point anywhere"
upcase-initials-region 33 !args-out-of-range #<buffer rf-work> 0 $2
upcase-initials-region 34-38,61-65 !args-out-of-range #<buffer rf-work> $1 $2
upcase-initials-region 60 !args-out-of-range #<buffer rf-work> $1 0
upcase-initials-region 66-81,83-84 !wrong-type-argument integer-or-marker-p $2
upcase-initials-region 86-112 !error "The mark is not set now, so there is no region"
upcase-region 2 !wrong-number-of-arguments #<subr upcase-region> 4
upcase-region 3,31,58 !wrong-type-argument integer-or-marker-p nil
upcase-region 4,32,59 !wrong-type-argument integer-or-marker-p t
upcase-region 5 !args-out-of-range #<buffer rf-work> 0 0
upcase-region 6,85 =nil
upcase-region 7-11 !args-out-of-range #<buffer rf-work> $1 $1
upcase-region 12-27,29-30,39-54,56-57 !wrong-type-argument integer-or-marker-p $1
upcase-region 28,55,82 !error "Marker does not point anywhere"
upcase-region 33 !args-out-of-range #<buffer rf-work> 0 $2
upcase-region 34-38,61-65 !args-out-of-range #<buffer rf-work> $1 $2
upcase-region 60 !args-out-of-range #<buffer rf-work> $1 0
upcase-region 66-81,83-84 !wrong-type-argument integer-or-marker-p $2
upcase-region 86-112 !error "The mark is not set now, so there is no region"
upcase-word 2 !wrong-type-argument fixnump nil
upcase-word 3 !wrong-type-argument fixnump t
upcase-word 4-8 =nil
upcase-word 9-29 !wrong-type-argument fixnump $1
use-global-map 2 !wrong-type-argument keymapp nil
use-global-map 3 !wrong-type-argument keymapp t
use-global-map 4 !wrong-type-argument keymapp 0
use-global-map 5-29 !wrong-type-argument keymapp $1
use-local-map 2 =nil
use-local-map 3 !wrong-type-argument keymapp t
use-local-map 4 !wrong-type-argument keymapp 0
use-local-map 5-29 !wrong-type-argument keymapp $1
user-full-name 0,2,4-5 =string
user-full-name 3,19-29 !error "Invalid UID specification"
user-full-name 6-13 !error "Not an in-range integer, integral float, or cons of integers"
user-full-name 14-18 =symbol
user-login-name 0,2,4-5 =string
user-login-name 3,6-20,24-29 !error "Not an in-range integer, integral float, or cons of integers"
user-login-name 21-23 =symbol
user-ptrp 2-29 =nil
user-real-login-name 0 =string
user-real-uid 0 =integer
user-uid 0 =integer
value< 3-22,24-30,35,37,39-41,60-61,63,65,68 =nil
value< 23 !circular-list #1=(3 1 2 . #1#)
value< 31 !type-mismatch nil $2
value< 32 !type-mismatch t $2
value< 33-34,36,38,62,64,66-67 =t
value< 42-57,69-84 !type-mismatch $1 $2
value< 58 !type-mismatch $1 nil
value< 59 !type-mismatch $1 t
variable-binding-locus 2-3,19-20 =nil
variable-binding-locus 4 !wrong-type-argument symbolp 0
variable-binding-locus 5-18,21-29 !wrong-type-argument symbolp $1
vconcat 0-1,13,29,41,68,84,96 =[]
vconcat 2,30,57,85 !wrong-type-argument sequencep t
vconcat 3,31,58,86 !wrong-type-argument sequencep 0
vconcat 4-12,18-19,25-27,32-40,46-47,53-55 !wrong-type-argument sequencep $1
vconcat 14,42,69,97 =[97 98 99]
vconcat 15,43,70,98 =[97 97 97 97 97 97 97 97 ...]
vconcat 16,44,71,99 =[26085 26412 35486 233]
vconcat 17,45,72,100 =[200 255 0]
vconcat 20,48,75,103 =[1 2 3]
vconcat 21,49,76,104 !circular-list #1=(3 1 2 . #1#)
vconcat 22,50,77,105 !wrong-type-argument listp 2
vconcat 23,51,78,106 =[1 2]
vconcat 24,52 =$1
vconcat 28,56,83,111 =[(&rest _) (nil) (t)]
vconcat 59-67,73-74,80-82 !wrong-type-argument sequencep $2
vconcat 79 =$2
vconcat 87-95,101-102,108-110 !wrong-type-argument sequencep $3
vconcat 107 =$3
vector 0 =[]
vector 1 =[nil]
vector 2 =[t]
vector 3 =[0]
vector 4 =[1]
vector 5 =[-1]
vector 6 =[2305843009213693951]
vector 7 =[-2305843009213693952]
vector 8 =[1208925819614629174706176]
vector 9 =[-1208925819614629174706176]
vector 10 =[1.5]
vector 11 =[1.0e+INF]
vector 12 =[0.0e+NaN]
vector 13 =[""]
vector 14 =["abc"]
vector 15 =["aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa...[100004]
vector 16 =["\x65e5\x672c\x8a9e\x00e9"]
vector 17 =["\310\377\0"]
vector 18 =[rf-sym]
vector 19 =[:rf-key]
vector 20 =[(1 2 3)]
vector 21 =[#1=(1 2 3 . #1#)]
vector 22 =[(1 . 2)]
vector 23 =[[1 2]]
vector 24 =[[]]
vector 25 =[#<killed buffer>]
vector 26 =[#<marker in no buffer>]
vector 27 =[#s(hash-table)]
vector 28 =[#[(&rest _) (nil) (t)]]
vector 29 =[nil nil]
vector 30 =[t nil]
vector 31 =[0 nil]
vector 32 =[1 nil]
vector 33 =[-1 nil]
vector 34 =[2305843009213693951 nil]
vector 35 =[-2305843009213693952 nil]
vector 36 =[1208925819614629174706176 nil]
vector 37 =[-1208925819614629174706176 nil]
vector 38 =[1.5 nil]
vector 39 =[1.0e+INF nil]
vector 40 =[0.0e+NaN nil]
vector 41 =["" nil]
vector 42 =["abc" nil]
vector 43 =["aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa...[100008]
vector 44 =["\x65e5\x672c\x8a9e\x00e9" nil]
vector 45 =["\310\377\0" nil]
vector 46 =[rf-sym nil]
vector 47 =[:rf-key nil]
vector 48 =[(1 2 3) nil]
vector 49 =[#1=(1 2 3 . #1#) nil]
vector 50 =[(1 . 2) nil]
vector 51 =[[1 2] nil]
vector 52 =[[] nil]
vector 53 =[#<killed buffer> nil]
vector 54 =[#<marker in no buffer> nil]
vector 55 =[#s(hash-table) nil]
vector 56 =[#[(&rest _) (nil) (t)] nil]
vector 57 =[nil t]
vector 58 =[nil 0]
vector 59 =[nil 1]
vector 60 =[nil -1]
vector 61 =[nil 2305843009213693951]
vector 62 =[nil -2305843009213693952]
vector 63 =[nil 1208925819614629174706176]
vector 64 =[nil -1208925819614629174706176]
vector 65 =[nil 1.5]
vector 66 =[nil 1.0e+INF]
vector 67 =[nil 0.0e+NaN]
vector 68 =[nil ""]
vector 69 =[nil "abc"]
vector 70 =[nil "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa...[100008]
vector 71 =[nil "\x65e5\x672c\x8a9e\x00e9"]
vector 72 =[nil "\310\377\0"]
vector 73 =[nil rf-sym]
vector 74 =[nil :rf-key]
vector 75 =[nil (1 2 3)]
vector 76 =[nil #1=(1 2 3 . #1#)]
vector 77 =[nil (1 . 2)]
vector 78 =[nil [1 2]]
vector 79 =[nil []]
vector 80 =[nil #<killed buffer>]
vector 81 =[nil #<marker in no buffer>]
vector 82 =[nil #s(hash-table)]
vector 83 =[nil #[(&rest _) (nil) (t)]]
vector 84 =[nil nil nil]
vector 85 =[nil nil t]
vector 86 =[nil nil 0]
vector 87 =[nil nil 1]
vector 88 =[nil nil -1]
vector 89 =[nil nil 2305843009213693951]
vector 90 =[nil nil -2305843009213693952]
vector 91 =[nil nil 1208925819614629174706176]
vector 92 =[nil nil -1208925819614629174706176]
vector 93 =[nil nil 1.5]
vector 94 =[nil nil 1.0e+INF]
vector 95 =[nil nil 0.0e+NaN]
vector 96 =[nil nil ""]
vector 97 =[nil nil "abc"]
vector 98 =[nil nil "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa...[100012]
vector 99 =[nil nil "\x65e5\x672c\x8a9e\x00e9"]
vector 100 =[nil nil "\310\377\0"]
vector 101 =[nil nil rf-sym]
vector 102 =[nil nil :rf-key]
vector 103 =[nil nil (1 2 3)]
vector 104 =[nil nil #1=(1 2 3 . #1#)]
vector 105 =[nil nil (1 . 2)]
vector 106 =[nil nil [1 2]]
vector 107 =[nil nil []]
vector 108 =[nil nil #<killed buffer>]
vector 109 =[nil nil #<marker in no buffer>]
vector 110 =[nil nil #s(hash-table)]
vector 111 =[nil nil #[(&rest _) (nil) (t)]]
vector-or-char-table-p 2-23,26-29 =nil
vector-or-char-table-p 24-25 =t
vectorp 0 !wrong-number-of-arguments #<subr vectorp> 0
vectorp 1 !wrong-number-of-arguments #<subr vectorp> 2
vectorp 2-23,26-29 =nil
vectorp 24-25 =t
verify-visited-file-modtime 0,2 =t
verify-visited-file-modtime 3 !wrong-type-argument bufferp t
verify-visited-file-modtime 4 !wrong-type-argument bufferp 0
verify-visited-file-modtime 5-25,27-29 !wrong-type-argument bufferp $1
vertical-motion 2,30 !wrong-type-argument fixnump nil
vertical-motion 3,31 !wrong-type-argument fixnump t
vertical-motion 4,6,8,32,34,36 =0
vertical-motion 5,33,85-112 =$1
vertical-motion 7,23,35,51 =2
vertical-motion 11-20,24-29,39-48,52-57 !wrong-type-argument fixnump $1
vertical-motion 21,49 !wrong-type-argument fixnump (2 3)
vertical-motion 22,50 !wrong-type-argument fixnump #1=(2 3 1 . #1#)
visited-file-modtime 0 =0
waiting-for-user-input-p 0 =nil
where-is-internal 2,30 =([menu-bar help-menu sep1] [menu-bar help-menu sep2] [menu-bar help-menu sep4] [menu-bar file separator-save] [menu-bar ...[241]
where-is-internal 3-29,31-57,85-112 =nil
where-is-internal 58 !wrong-type-argument keymapp t
where-is-internal 59 !wrong-type-argument keymapp 0
where-is-internal 60 !wrong-type-argument keymapp $1
where-is-internal 61-84 !wrong-type-argument keymapp $2
widen 0 =nil
widen 1 !wrong-number-of-arguments #<subr widen> 1
window-at 3,31,58 !wrong-type-argument integerp nil
window-at 4,32,59 !wrong-type-argument integerp t
window-at 7-11,34-38,61-65 =nil
window-at 12-30,39-57 !wrong-type-argument integerp $1
window-at 66-84 !wrong-type-argument integerp $2
window-at 86 !wrong-type-argument frame-live-p t
window-at 87 !wrong-type-argument frame-live-p 0
window-at 88 !wrong-type-argument frame-live-p $1
window-at 89-112 !wrong-type-argument frame-live-p $3
window-body-height 0,2,30,58-84 =23
window-body-height 3,31 !wrong-type-argument window-live-p t
window-body-height 4,32 !wrong-type-argument window-live-p 0
window-body-height 5-29,33-57 !wrong-type-argument window-live-p $1
window-body-width 0,2,30,58-84 =80
window-body-width 3,31 !wrong-type-argument window-live-p t
window-body-width 4,32 !wrong-type-argument window-live-p 0
window-body-width 5-29,33-57 !wrong-type-argument window-live-p $1
window-bottom-divider-width 0,2 =0
window-bottom-divider-width 3 !wrong-type-argument window-live-p t
window-bottom-divider-width 4 !wrong-type-argument window-live-p 0
window-bottom-divider-width 5-29 !wrong-type-argument window-live-p $1
window-buffer 0,2 =#<buffer *scratch*>
window-buffer 3 !wrong-type-argument windowp t
window-buffer 4 !wrong-type-argument windowp 0
window-buffer 5-29 !wrong-type-argument windowp $1
window-bump-use-time 0,2 =nil
window-bump-use-time 3 !wrong-type-argument window-live-p t
window-bump-use-time 4 !wrong-type-argument window-live-p 0
window-bump-use-time 5-29 !wrong-type-argument window-live-p $1
window-combination-limit 2 !wrong-type-argument window-valid-p nil
window-combination-limit 3 !wrong-type-argument window-valid-p t
window-combination-limit 4 !wrong-type-argument window-valid-p 0
window-combination-limit 5-29 !wrong-type-argument window-valid-p $1
window-configuration-equal-p 3,31 !wrong-type-argument window-configuration-p nil
window-configuration-equal-p 4,32 !wrong-type-argument window-configuration-p t
window-configuration-equal-p 5,33 !wrong-type-argument window-configuration-p 0
window-configuration-equal-p 6-30,34-84 !wrong-type-argument window-configuration-p $1
