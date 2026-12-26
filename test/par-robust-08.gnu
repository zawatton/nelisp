internal-subr-documentation 2-29 =t
interpreted-function-p 0 !wrong-number-of-arguments #<subr interpreted-function-p> 0
interpreted-function-p 1 !wrong-number-of-arguments #<subr interpreted-function-p> 2
interpreted-function-p 2-28 =nil
interpreted-function-p 29 =t
invisible-p 2,5 =nil
invisible-p 3,11-26,28-29 =t
invisible-p 4 !args-out-of-range 0
invisible-p 7 !args-out-of-range $1
isnan 0 !wrong-number-of-arguments #<subr isnan> 0
isnan 1 !wrong-number-of-arguments #<subr isnan> 2
isnan 2 !wrong-type-argument floatp nil
isnan 3 !wrong-type-argument floatp t
isnan 4 !wrong-type-argument floatp 0
isnan 5-10,14-29 !wrong-type-argument floatp $1
isnan 11-12 =nil
isnan 13 =t
iso-charset 3,31,58 !wrong-type-argument fixnump nil
iso-charset 4,32,59 !wrong-type-argument fixnump t
iso-charset 5,33 !error "Invalid DIMENSION 0, it should be 1, 2, or 3"
iso-charset 6,87 !error "Invalid CHARS 1, it should be 94 or 96"
iso-charset 7-9 !wrong-type-argument characterp $1
iso-charset 12-30,39-57 !wrong-type-argument fixnump $1
iso-charset 34 !error "Invalid DIMENSION -1, it should be 1, 2, or 3"
iso-charset 35 !error "Invalid DIMENSION 2305843009213693951, it should be 1, 2, or 3"
iso-charset 36 !error "Invalid DIMENSION -2305843009213693952, it should be 1, 2, or 3"
iso-charset 60 !error "Invalid CHARS 0, it should be 94 or 96"
iso-charset 61 !error "Invalid CHARS -1, it should be 94 or 96"
iso-charset 62 !error "Invalid CHARS 2305843009213693951, it should be 94 or 96"
iso-charset 63 !error "Invalid CHARS -2305843009213693952, it should be 94 or 96"
iso-charset 66-84 !wrong-type-argument fixnump $2
iso-charset 85 !wrong-type-argument characterp nil
iso-charset 86 !wrong-type-argument characterp t
iso-charset 88-111 !wrong-type-argument characterp $3
json-insert 1-10,13-16,23-24,27 =nil
json-insert 11-12 !error "JSON does not allow Inf or NaN" $1
json-insert 17-19,25-26,28 !wrong-type-argument json-value-p $1
json-insert 20-21 !wrong-type-argument symbolp 1
json-insert 22 !wrong-type-argument consp 2
json-insert 29-56 !wrong-type-argument plistp (nil)
json-insert 57 !wrong-type-argument plistp (t)
json-insert 58 !wrong-type-argument plistp (0)
json-insert 59 !wrong-type-argument plistp (1)
json-insert 60 !wrong-type-argument plistp (-1)
json-insert 61 !wrong-type-argument plistp (2305843009213693951)
json-insert 62 !wrong-type-argument plistp (-2305843009213693952)
json-insert 63 !wrong-type-argument plistp (1208925819614629174706176)
json-insert 64 !wrong-type-argument plistp (-1208925819614629174706176)
json-insert 65 !wrong-type-argument plistp (1.5)
json-insert 66 !wrong-type-argument plistp (1.0e+INF)
json-insert 67 !wrong-type-argument plistp (0.0e+NaN)
json-insert 68 !wrong-type-argument plistp ("")
json-insert 69 !wrong-type-argument plistp ("abc")
json-insert 70 !wrong-type-argument plistp ("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa...[100004]
json-insert 71 !wrong-type-argument plistp ("\x65e5\x672c\x8a9e\x00e9")
json-insert 72 !wrong-type-argument plistp ("\310\377\0")
json-insert 73 !wrong-type-argument plistp (rf-sym)
json-insert 74 !wrong-type-argument plistp (:rf-key)
json-insert 75 !wrong-type-argument plistp ((1 2 3))
json-insert 76 !wrong-type-argument plistp (#1=(1 2 3 . #1#))
json-insert 77 !wrong-type-argument plistp ((1 . 2))
json-insert 78 !wrong-type-argument plistp ([1 2])
json-insert 79 !wrong-type-argument plistp ([])
json-insert 80 !wrong-type-argument plistp (#<killed buffer>)
json-insert 81 !wrong-type-argument plistp (#<marker in no buffer>)
json-insert 82 !wrong-type-argument plistp (#s(hash-table))
json-insert 83 !wrong-type-argument plistp (#[(&rest _) (nil) (t)])
json-insert 84 !error "One of :null-object or :false-object should be specified" nil
json-insert 85 !error "One of :null-object or :false-object should be specified" t
json-insert 86 !error "One of :null-object or :false-object should be specified" 0
json-insert 87 !error "One of :null-object or :false-object should be specified" $1
json-insert 88-111 !error "One of :null-object or :false-object should be specified" $3
json-parse-buffer 0 !json-parse-error 1 nil 1
json-parse-buffer 1 !wrong-type-argument plistp (nil)
json-parse-buffer 2 !wrong-type-argument plistp (t)
json-parse-buffer 3 !wrong-type-argument plistp (0)
json-parse-buffer 4 !wrong-type-argument plistp (1)
json-parse-buffer 5 !wrong-type-argument plistp (-1)
json-parse-buffer 6 !wrong-type-argument plistp (2305843009213693951)
json-parse-buffer 7 !wrong-type-argument plistp (-2305843009213693952)
json-parse-buffer 8 !wrong-type-argument plistp (1208925819614629174706176)
json-parse-buffer 9 !wrong-type-argument plistp (-1208925819614629174706176)
json-parse-buffer 10 !wrong-type-argument plistp (1.5)
json-parse-buffer 11 !wrong-type-argument plistp (1.0e+INF)
json-parse-buffer 12 !wrong-type-argument plistp (0.0e+NaN)
json-parse-buffer 13 !wrong-type-argument plistp ("")
json-parse-buffer 14 !wrong-type-argument plistp ("abc")
json-parse-buffer 15 !wrong-type-argument plistp ("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa...[100004]
json-parse-buffer 16 !wrong-type-argument plistp ("\x65e5\x672c\x8a9e\x00e9")
json-parse-buffer 17 !wrong-type-argument plistp ("\310\377\0")
json-parse-buffer 18 !wrong-type-argument plistp (rf-sym)
json-parse-buffer 19 !wrong-type-argument plistp (:rf-key)
json-parse-buffer 20 !wrong-type-argument plistp ((1 2 3))
json-parse-buffer 21 !wrong-type-argument plistp (#1=(1 2 3 . #1#))
json-parse-buffer 22 !wrong-type-argument plistp ((1 . 2))
json-parse-buffer 23 !wrong-type-argument plistp ([1 2])
json-parse-buffer 24 !wrong-type-argument plistp ([])
json-parse-buffer 25 !wrong-type-argument plistp (#<killed buffer>)
json-parse-buffer 26 !wrong-type-argument plistp (#<marker in no buffer>)
json-parse-buffer 27 !wrong-type-argument plistp (#s(hash-table))
json-parse-buffer 28 !wrong-type-argument plistp (#[(&rest _) (nil) (t)])
json-parse-buffer 29-56 !error "One of :object-type, :array-type, :null-object or :false-object should be specified" nil
json-parse-buffer 57 !error "One of :object-type, :array-type, :null-object or :false-object should be specified" t
json-parse-buffer 58 !error "One of :object-type, :array-type, :null-object or :false-object should be specified" 0
json-parse-buffer 59-83 !error "One of :object-type, :array-type, :null-object or :false-object should be specified" $2
json-parse-buffer 84 !wrong-type-argument plistp (nil nil nil)
json-parse-buffer 85 !wrong-type-argument plistp (nil nil t)
json-parse-buffer 86 !wrong-type-argument plistp (nil nil 0)
json-parse-buffer 87 !wrong-type-argument plistp (nil nil 1)
json-parse-buffer 88 !wrong-type-argument plistp (nil nil -1)
json-parse-buffer 89 !wrong-type-argument plistp (nil nil 2305843009213693951)
json-parse-buffer 90 !wrong-type-argument plistp (nil nil -2305843009213693952)
json-parse-buffer 91 !wrong-type-argument plistp (nil nil 1208925819614629174706176)
json-parse-buffer 92 !wrong-type-argument plistp (nil nil -1208925819614629174706176)
json-parse-buffer 93 !wrong-type-argument plistp (nil nil 1.5)
json-parse-buffer 94 !wrong-type-argument plistp (nil nil 1.0e+INF)
json-parse-buffer 95 !wrong-type-argument plistp (nil nil 0.0e+NaN)
json-parse-buffer 96 !wrong-type-argument plistp (nil nil "")
json-parse-buffer 97 !wrong-type-argument plistp (nil nil "abc")
json-parse-buffer 98 !wrong-type-argument plistp (nil nil "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa...[100012]
json-parse-buffer 99 !wrong-type-argument plistp (nil nil "\x65e5\x672c\x8a9e\x00e9")
json-parse-buffer 100 !wrong-type-argument plistp (nil nil "\310\377\0")
json-parse-buffer 101 !wrong-type-argument plistp (nil nil rf-sym)
json-parse-buffer 102 !wrong-type-argument plistp (nil nil :rf-key)
json-parse-buffer 103 !wrong-type-argument plistp (nil nil (1 2 3))
json-parse-buffer 104 !wrong-type-argument plistp (nil nil #1=(1 2 3 . #1#))
json-parse-buffer 105 !wrong-type-argument plistp (nil nil (1 . 2))
json-parse-buffer 106 !wrong-type-argument plistp (nil nil [1 2])
json-parse-buffer 107 !wrong-type-argument plistp (nil nil [])
json-parse-buffer 108 !wrong-type-argument plistp (nil nil #<killed buffer>)
json-parse-buffer 109 !wrong-type-argument plistp (nil nil #<marker in no buffer>)
json-parse-buffer 110 !wrong-type-argument plistp (nil nil #s(hash-table))
json-parse-buffer 111 !wrong-type-argument plistp (nil nil #[(&rest _) (nil) (t)])
json-parse-string 0 !wrong-number-of-arguments #<subr json-parse-string> 0
json-parse-string 1,29 !wrong-type-argument stringp nil
json-parse-string 2,30 !wrong-type-argument stringp t
json-parse-string 3,31 !wrong-type-argument stringp 0
json-parse-string 4-12,18-28,32-40,46-111 !wrong-type-argument stringp $1
json-parse-string 13 !json-end-of-file 1 nil 0
json-parse-string 14-17 !json-parse-error 1 nil 1
json-parse-string 41-45 !wrong-type-argument plistp (nil)
json-serialize 0 !wrong-number-of-arguments #<subr json-serialize> 0
json-serialize 1,27 ="{}"
json-serialize 2 ="true"
json-serialize 3 ="0"
json-serialize 4 ="1"
json-serialize 5 ="-1"
json-serialize 6 ="2305843009213693951"
json-serialize 7 ="-2305843009213693952"
json-serialize 8 ="1208925819614629174706176"
json-serialize 9 ="-1208925819614629174706176"
json-serialize 10 ="1.5"
json-serialize 11-12 !error "JSON does not allow Inf or NaN" $1
json-serialize 13 ="\"\""
json-serialize 14 ="\"abc\""
json-serialize 15 ="\"aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa...[100006]
json-serialize 16 ="\"\346\227\245\346\234\254\350\252\236\303\251\""
json-serialize 17-19,25-26,28 !wrong-type-argument json-value-p $1
json-serialize 20-21 !wrong-type-argument symbolp 1
json-serialize 22 !wrong-type-argument consp 2
json-serialize 23 ="[1,2]"
json-serialize 24 ="[]"
json-serialize 29-56 !wrong-type-argument plistp (nil)
json-serialize 57 !wrong-type-argument plistp (t)
json-serialize 58 !wrong-type-argument plistp (0)
json-serialize 59 !wrong-type-argument plistp (1)
json-serialize 60 !wrong-type-argument plistp (-1)
json-serialize 61 !wrong-type-argument plistp (2305843009213693951)
json-serialize 62 !wrong-type-argument plistp (-2305843009213693952)
json-serialize 63 !wrong-type-argument plistp (1208925819614629174706176)
json-serialize 64 !wrong-type-argument plistp (-1208925819614629174706176)
json-serialize 65 !wrong-type-argument plistp (1.5)
json-serialize 66 !wrong-type-argument plistp (1.0e+INF)
json-serialize 67 !wrong-type-argument plistp (0.0e+NaN)
json-serialize 68 !wrong-type-argument plistp ("")
json-serialize 69 !wrong-type-argument plistp ("abc")
json-serialize 70 !wrong-type-argument plistp ("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa...[100004]
json-serialize 71 !wrong-type-argument plistp ("\x65e5\x672c\x8a9e\x00e9")
json-serialize 72 !wrong-type-argument plistp ("\310\377\0")
json-serialize 73 !wrong-type-argument plistp (rf-sym)
json-serialize 74 !wrong-type-argument plistp (:rf-key)
json-serialize 75 !wrong-type-argument plistp ((1 2 3))
json-serialize 76 !wrong-type-argument plistp (#1=(1 2 3 . #1#))
json-serialize 77 !wrong-type-argument plistp ((1 . 2))
json-serialize 78 !wrong-type-argument plistp ([1 2])
json-serialize 79 !wrong-type-argument plistp ([])
json-serialize 80 !wrong-type-argument plistp (#<killed buffer>)
json-serialize 81 !wrong-type-argument plistp (#<marker in no buffer>)
json-serialize 82 !wrong-type-argument plistp (#s(hash-table))
json-serialize 83 !wrong-type-argument plistp (#[(&rest _) (nil) (t)])
json-serialize 84 !error "One of :null-object or :false-object should be specified" nil
json-serialize 85 !error "One of :null-object or :false-object should be specified" t
json-serialize 86 !error "One of :null-object or :false-object should be specified" 0
json-serialize 87 !error "One of :null-object or :false-object should be specified" $1
json-serialize 88-111 !error "One of :null-object or :false-object should be specified" $3
key-binding 2,30 !wrong-type-argument arrayp nil
key-binding 3,31 !wrong-type-argument arrayp t
key-binding 4,32 !wrong-type-argument arrayp 0
key-binding 5-13,19-23,26-29,33-41,47-51,54-112 !wrong-type-argument arrayp $1
key-binding 15-18,24,43-46,52 =nil
key-description 2,25,30,53 =""
key-description 3,31 !wrong-type-argument sequencep t
key-description 4,32 !wrong-type-argument sequencep 0
key-description 5-13,19-20,26-28,33-41,47-48,54-56,60,69-73,76,79-80 !wrong-type-argument sequencep $1
key-description 14,42 =$1
key-description 15,43 ="a b c"
key-description 16,44 ="a a a a a a a a a a a a a a a a a a a a a a a a a a a a a a a a a a a a a a a a a a a a a a a a a a a a a a a a a a a a...[200001]
key-description 17,45 ="\x65e5 \x672c \x8a9e \x00e9"
key-description 18,46 ="M-H M-DEL C-@"
key-description 21,49 ="C-a C-b C-c"
key-description 22,50 !circular-list #1=(3 1 2 . #1#)
key-description 23,51 !wrong-type-argument listp 2
key-description 24,52 ="C-a C-b"
keyboard-coding-system 3 !wrong-type-argument terminal-live-p t
keyboard-coding-system 4 !wrong-type-argument terminal-live-p 0
keyboard-coding-system 5-29 !wrong-type-argument terminal-live-p $1
keymap--get-keyelt 3,31 =nil
keymap--get-keyelt 4,32 =t
keymap--get-keyelt 5,33 =0
keymap--get-keyelt 6-30,34-84 =$1
keymap-parent 2 !wrong-type-argument keymapp nil
keymap-parent 3 !wrong-type-argument keymapp t
keymap-parent 4 !wrong-type-argument keymapp 0
keymap-parent 5-29 !wrong-type-argument keymapp $1
keymap-prompt 2-29 =nil
keymapp 2-29 =nil
keywordp 0 !wrong-number-of-arguments #<subr keywordp> 0
keywordp 1 !wrong-number-of-arguments #<subr keywordp> 2
keywordp 2-19,21-29 =nil
keywordp 20 =t
kill-all-local-variables 0,2-29 =nil
kill-all-local-variables 1 !wrong-number-of-arguments #<subr kill-all-local-variables> 2
kill-buffer 0,2 =t
kill-buffer 3 !wrong-type-argument stringp t
kill-buffer 4 !wrong-type-argument stringp 0
kill-buffer 5-13,19-25,27-29 !wrong-type-argument stringp $1
kill-buffer 14 !error "No buffer named "
kill-buffer 15 !error "No buffer named abc"
kill-buffer 16 !error "No buffer named aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa...[100018]
kill-buffer 17 !error "No buffer named \x65e5\x672c\x8a9e\x00e9"
kill-buffer 26 =nil
kill-local-variable 2 =nil
kill-local-variable 3 =t
kill-local-variable 4 !wrong-type-argument symbolp 0
kill-local-variable 5-18,21-29 !wrong-type-argument symbolp $1
kill-local-variable 19-20 =$1
ldexp 5,33,63 =0.0
ldexp 6 =2.0
ldexp 7 =-0.5
ldexp 8,62 =1.0e+INF
ldexp 9 =-0.0
ldexp 12-14 !wrong-type-argument fixnump $1
ldexp 31 !wrong-type-argument numberp nil
ldexp 32 !wrong-type-argument numberp t
ldexp 34 =-2.0
ldexp 35 =4.611686018427388e+18
ldexp 36 =-4.611686018427388e+18
ldexp 37 =2.4178516392292583e+24
ldexp 38 =-2.4178516392292583e+24
ldexp 39 =3.0
ldexp 40-41 =$1
ldexp 42-57 !wrong-type-argument numberp $1
ldexp 58 !wrong-type-argument fixnump nil
ldexp 59 !wrong-type-argument fixnump t
ldexp 60 =1.0
ldexp 61 =0.5
ldexp 66-84 !wrong-type-argument fixnump $2
length 0 !wrong-number-of-arguments #<subr length> 0
length 1 !wrong-number-of-arguments #<subr length> 2
length 2,14,25 =0
length 3 !wrong-type-argument sequencep t
length 4 !wrong-type-argument sequencep 0
length 5-13,19-20,28 !wrong-type-argument sequencep $1
length 15,18,21,29 =3
length 16 =100000
length 17 =4
length 22 !circular-list #1=(3 1 2 . #1#)
length 23 !wrong-type-argument listp 2
length 24 =2
length< 0 !wrong-number-of-arguments #<subr length<> 0
length< 1 !wrong-number-of-arguments #<subr length<> 1
length< 2 !wrong-number-of-arguments #<subr length<> 3
length< 3,58 !wrong-type-argument fixnump nil
length< 4,59 !wrong-type-argument fixnump t
length< 5,33 !wrong-type-argument sequencep 0
length< 6-9,34-41,47-48,56,60-63 !wrong-type-argument sequencep $1
length< 10-15,20-21,26 !wrong-type-argument fixnump $1
length< 16-19,22-25,27-30,64-84 !wrong-type-argument fixnump $2
length< 31,42,53 =t
length< 32 !wrong-type-argument sequencep t
length< 43-46,49-52,57 =nil
length= 0 !wrong-number-of-arguments #<subr length=> 0
length= 1 !wrong-number-of-arguments #<subr length=> 1
length= 2 !wrong-number-of-arguments #<subr length=> 3
length= 3,58 !wrong-type-argument fixnump nil
length= 4,59 !wrong-type-argument fixnump t
length= 5,33 !wrong-type-argument sequencep 0
length= 6,8,34-41,47-48,56,60,62 !wrong-type-argument sequencep $1
length= 10-15,20-21,26 !wrong-type-argument fixnump $1
length= 16-19,22-25,27-30,64-84 !wrong-type-argument fixnump $2
length= 31,42-46,49-50,52-53,57 =nil
length= 32 !wrong-type-argument sequencep t
length= 51 =t
length> 0 !wrong-number-of-arguments #<subr length>> 0
length> 1 !wrong-number-of-arguments #<subr length>> 1
length> 2 !wrong-number-of-arguments #<subr length>> 3
length> 3,58 !wrong-type-argument fixnump nil
length> 4,59 !wrong-type-argument fixnump t
length> 5,33 !wrong-type-argument sequencep 0
length> 6-9,34-41,47-48,56,60-63 !wrong-type-argument sequencep $1
length> 10-15,20-21,26 !wrong-type-argument fixnump $1
length> 16-19,22-25,27-30,64-84 !wrong-type-argument fixnump $2
length> 31,42,51,53 =nil
length> 32 !wrong-type-argument sequencep t
length> 43-46,49-50,52,57 =t
libxml-parse-html-region 3,31,58 !wrong-type-argument integer-or-marker-p t
libxml-parse-html-region 4,32 !args-out-of-range #<buffer rf-work> 0 15
libxml-parse-html-region 6-10,34-38 !args-out-of-range #<buffer rf-work> $1 15
libxml-parse-html-region 11-26,28-29,39-54,56-57 !wrong-type-argument integer-or-marker-p $1
libxml-parse-html-region 27,55,82 !error "Marker does not point anywhere"
libxml-parse-html-region 59 !args-out-of-range #<buffer rf-work> 1 0
libxml-parse-html-region 60 =nil
libxml-parse-html-region 61-65 !args-out-of-range #<buffer rf-work> 1 $2
libxml-parse-html-region 66-81,83-84 !wrong-type-argument integer-or-marker-p $2
libxml-parse-html-region 86 !wrong-type-argument stringp t
libxml-parse-html-region 87 !wrong-type-argument stringp 0
libxml-parse-html-region 88-96,102-112 !wrong-type-argument stringp $3
libxml-parse-xml-region 0,2,5,30,33,60,85,97-101 =nil
libxml-parse-xml-region 3,31,58 !wrong-type-argument integer-or-marker-p t
libxml-parse-xml-region 4,32 !args-out-of-range #<buffer rf-work> 0 15
libxml-parse-xml-region 6-10,34-38 !args-out-of-range #<buffer rf-work> $1 15
libxml-parse-xml-region 11-26,28-29,39-54,56-57 !wrong-type-argument integer-or-marker-p $1
libxml-parse-xml-region 27,55,82 !error "Marker does not point anywhere"
libxml-parse-xml-region 59 !args-out-of-range #<buffer rf-work> 1 0
libxml-parse-xml-region 61-65 !args-out-of-range #<buffer rf-work> 1 $2
libxml-parse-xml-region 66-81,83-84 !wrong-type-argument integer-or-marker-p $2
libxml-parse-xml-region 86 !wrong-type-argument stringp t
libxml-parse-xml-region 87 !wrong-type-argument stringp 0
libxml-parse-xml-region 88-96,102-112 !wrong-type-argument stringp $3
line-beginning-position 0,2,4,6,8,10 =1
line-beginning-position 3 !wrong-type-argument integerp t
line-beginning-position 5 =$1
line-beginning-position 7,9 =15
line-beginning-position 11-29 !wrong-type-argument integerp $1
line-end-position 0,2,5 =8
line-end-position 3 !wrong-type-argument integerp t
line-end-position 4,6,8,10 =1
line-end-position 7,9 =15
line-end-position 11-29 !wrong-type-argument integerp $1
line-number-at-pos 0,2,30,58-59,61-84 =1
line-number-at-pos 1 !wrong-number-of-arguments #<subr line-number-at-pos> 3
line-number-at-pos 3,31 !wrong-type-argument fixnump t
line-number-at-pos 4,32 !args-out-of-range 0 1 15
line-number-at-pos 5,33 =$1
line-number-at-pos 6-8,34-36 !args-out-of-range $1 1 15
line-number-at-pos 11-26,28-29,39-54,56-57 !wrong-type-argument fixnump $1
line-number-at-pos 27,55 !error "Marker does not point anywhere"
line-number-at-pos 60 =$2
line-number-display-width 0,2-29 =0
line-pixel-height 0 =1
list 0 =nil
list 1 =(nil)
list 2 =(t)
list 3 =(0)
list 4 =(1)
list 5 =(-1)
list 6 =(2305843009213693951)
list 7 =(-2305843009213693952)
list 8 =(1208925819614629174706176)
list 9 =(-1208925819614629174706176)
list 10 =(1.5)
list 11 =(1.0e+INF)
list 12 =(0.0e+NaN)
list 13 =("")
list 14 =("abc")
list 15 =("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa...[100004]
list 16 =("\x65e5\x672c\x8a9e\x00e9")
list 17 =("\310\377\0")
list 18 =(rf-sym)
list 19 =(:rf-key)
list 20 =((1 2 3))
list 21 =(#1=(1 2 3 . #1#))
list 22 =((1 . 2))
list 23 =([1 2])
list 24 =([])
list 25 =(#<killed buffer>)
list 26 =(#<marker in no buffer>)
list 27 =(#s(hash-table))
list 28 =(#[(&rest _) (nil) (t)])
list 29 =(nil nil)
list 30 =(t nil)
list 31 =(0 nil)
list 32 =(1 nil)
list 33 =(-1 nil)
list 34 =(2305843009213693951 nil)
list 35 =(-2305843009213693952 nil)
list 36 =(1208925819614629174706176 nil)
list 37 =(-1208925819614629174706176 nil)
list 38 =(1.5 nil)
list 39 =(1.0e+INF nil)
list 40 =(0.0e+NaN nil)
list 41 =("" nil)
list 42 =("abc" nil)
list 43 =("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa...[100008]
list 44 =("\x65e5\x672c\x8a9e\x00e9" nil)
list 45 =("\310\377\0" nil)
list 46 =(rf-sym nil)
list 47 =(:rf-key nil)
list 48 =((1 2 3) nil)
list 49 =(#1=(1 2 3 . #1#) nil)
list 50 =((1 . 2) nil)
list 51 =([1 2] nil)
list 52 =([] nil)
list 53 =(#<killed buffer> nil)
list 54 =(#<marker in no buffer> nil)
list 55 =(#s(hash-table) nil)
list 56 =(#[(&rest _) (nil) (t)] nil)
list 57 =(nil t)
list 58 =(nil 0)
list 59 =(nil 1)
list 60 =(nil -1)
list 61 =(nil 2305843009213693951)
list 62 =(nil -2305843009213693952)
list 63 =(nil 1208925819614629174706176)
list 64 =(nil -1208925819614629174706176)
list 65 =(nil 1.5)
list 66 =(nil 1.0e+INF)
list 67 =(nil 0.0e+NaN)
list 68 =(nil "")
list 69 =(nil "abc")
list 70 =(nil "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa...[100008]
list 71 =(nil "\x65e5\x672c\x8a9e\x00e9")
list 72 =(nil "\310\377\0")
list 73 =(nil rf-sym)
list 74 =(nil :rf-key)
list 75 =(nil (1 2 3))
list 76 =(nil #1=(1 2 3 . #1#))
list 77 =(nil (1 . 2))
list 78 =(nil [1 2])
list 79 =(nil [])
list 80 =(nil #<killed buffer>)
list 81 =(nil #<marker in no buffer>)
list 82 =(nil #s(hash-table))
list 83 =(nil #[(&rest _) (nil) (t)])
list 84 =(nil nil nil)
list 85 =(nil nil t)
list 86 =(nil nil 0)
list 87 =(nil nil 1)
list 88 =(nil nil -1)
list 89 =(nil nil 2305843009213693951)
list 90 =(nil nil -2305843009213693952)
list 91 =(nil nil 1208925819614629174706176)
list 92 =(nil nil -1208925819614629174706176)
list 93 =(nil nil 1.5)
list 94 =(nil nil 1.0e+INF)
list 95 =(nil nil 0.0e+NaN)
list 96 =(nil nil "")
list 97 =(nil nil "abc")
list 98 =(nil nil "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa...[100012]
list 99 =(nil nil "\x65e5\x672c\x8a9e\x00e9")
list 100 =(nil nil "\310\377\0")
list 101 =(nil nil rf-sym)
list 102 =(nil nil :rf-key)
list 103 =(nil nil (1 2 3))
list 104 =(nil nil #1=(1 2 3 . #1#))
list 105 =(nil nil (1 . 2))
list 106 =(nil nil [1 2])
list 107 =(nil nil [])
list 108 =(nil nil #<killed buffer>)
list 109 =(nil nil #<marker in no buffer>)
list 110 =(nil nil #s(hash-table))
list 111 =(nil nil #[(&rest _) (nil) (t)])
list-fonts 2,30 !wrong-type-argument font-spec nil
list-fonts 3,31 !wrong-type-argument font-spec t
list-fonts 4,32 !wrong-type-argument font-spec 0
list-fonts 5-29,33-57,85-112 !wrong-type-argument font-spec $1
listp 0 !wrong-number-of-arguments #<subr listp> 0
listp 1 !wrong-number-of-arguments #<subr listp> 2
listp 2,21-23 =t
listp 3-20,24-29 =nil
load 2,30 !wrong-type-argument stringp nil
load 3,31 !wrong-type-argument stringp t
load 4,32 !wrong-type-argument stringp 0
load 5-13,19-29,33-41,47-112 !wrong-type-argument stringp $1
load 14-15,17,42-43,45 !file-missing "Cannot open load file" "No such file or directory" $1
load 18,46 !wrong-type-argument filenamep $1
load-average 0,2-29 =cons
local-variable-if-set-p 0 !wrong-number-of-arguments #<subr local-variable-if-set-p> 0
local-variable-if-set-p 1 !wrong-number-of-arguments #<subr local-variable-if-set-p> 3
local-variable-if-set-p 2-3,19-20,30-31,47-48 =nil
local-variable-if-set-p 4,32 !wrong-type-argument symbolp 0
local-variable-if-set-p 5-18,21-29,33-46,49-84 !wrong-type-argument symbolp $1
local-variable-p 2-3,19-20,30-31,47-48 =nil
local-variable-p 4,32 !wrong-type-argument symbolp 0
local-variable-p 5-18,21-29,33-46,49-57,81 !wrong-type-argument symbolp $1
locale-info 2-29 =nil
locate-file-internal 3,31 !wrong-type-argument stringp nil
locate-file-internal 4,32 !wrong-type-argument stringp t
locate-file-internal 5,33 !wrong-type-argument stringp 0
locate-file-internal 6-14,20-30,34-41,47-112 !wrong-type-argument stringp $1
locate-file-internal 15-19,42-46 =nil
lock-buffer 0,2,16 =nil
lock-buffer 3 !wrong-type-argument stringp t
lock-buffer 4 !wrong-type-argument stringp 0
lock-buffer 5-13,19-29 !wrong-type-argument stringp $1
lock-buffer 18 !wrong-type-argument filenamep $1
lock-file 0 !wrong-number-of-arguments #<subr lock-file> 0
lock-file 1 !wrong-number-of-arguments #<subr lock-file> 2
lock-file 2 !wrong-type-argument stringp nil
lock-file 3 !wrong-type-argument stringp t
lock-file 4 !wrong-type-argument stringp 0
lock-file 5-13,19-29 !wrong-type-argument stringp $1
lock-file 16 =nil
lock-file 18 !wrong-type-argument filenamep $1
log 0 !wrong-number-of-arguments #<subr log> 0
log 1 !wrong-number-of-arguments #<subr log> 3
log 2,30 !wrong-type-argument numberp nil
log 3,31,58 !wrong-type-argument numberp t
log 4,32 =-1.0e+INF
log 5,33,62,64,66-67 =0.0
log 6,8,10,34,36,38,60-61,63,65 =-0.0e+NaN
log 7,35 =42.281978014156664
log 9,37 =55.451774444795625
log 11,39 =0.4054651081081644
log 12-13,40-41 =$1
log 14-29,42-57 !wrong-type-argument numberp $1
log 59 =-0.0
log 68 =$2
log 69-84 !wrong-type-argument numberp $2
logand 0 =-1
logand 1,29,57-111 !wrong-type-argument integer-or-marker-p nil
logand 2,30 !wrong-type-argument integer-or-marker-p t
logand 3 =0
logand 4-9 =$1
logand 10-25,27-28,38-53,55-56 !wrong-type-argument integer-or-marker-p $1
logand 26,54 !error "Marker does not point anywhere"
logand 31-37 !wrong-type-argument number-or-marker-p nil
logb 0 !wrong-number-of-arguments #<subr logb> 0
logb 1 !wrong-number-of-arguments #<subr logb> 2
logb 2 !wrong-type-argument numberp nil
logb 3 !wrong-type-argument numberp t
logb 4 =-1.0e+INF
logb 5-6,11 =0
logb 7 =60
logb 8 =61
logb 9-10 =80
logb 12-13 =$1
logb 14-29 !wrong-type-argument numberp $1
logcount 2 !wrong-type-argument integerp nil
logcount 3 !wrong-type-argument integerp t
logcount 4,6 =0
logcount 5 =$1
logcount 7-8 =61
logcount 9 =1
logcount 10 =80
logcount 11-29 !wrong-type-argument integerp $1
logior 0,3 =0
logior 1,29,57-111 !wrong-type-argument integer-or-marker-p nil
logior 2,30 !wrong-type-argument integer-or-marker-p t
logior 4-9 =$1
logior 10-25,27-28,38-53,55-56 !wrong-type-argument integer-or-marker-p $1
logior 31-37 !wrong-type-argument number-or-marker-p nil
lognot 0 !wrong-number-of-arguments #<subr lognot> 0
lognot 1 !wrong-number-of-arguments #<subr lognot> 2
lognot 2 !wrong-type-argument integerp nil
lognot 3 !wrong-type-argument integerp t
lognot 4 =-1
lognot 5 =-2
lognot 6 =0
lognot 7 =-2305843009213693952
lognot 8 =2305843009213693951
lognot 9 =-1208925819614629174706177
lognot 10 =1208925819614629174706175
lognot 11-29 !wrong-type-argument integerp $1
logxor 0,3 =0
logxor 1,29,57-111 !wrong-type-argument integer-or-marker-p nil
logxor 2,30 !wrong-type-argument integer-or-marker-p t
logxor 4-9 =$1
logxor 10-25,27-28,38-53,55-56 !wrong-type-argument integer-or-marker-p $1
logxor 31-37 !wrong-type-argument number-or-marker-p nil
long-line-optimizations-p 0 =nil
looking-at 0 !wrong-number-of-arguments #<subr looking-at> 0
looking-at 1 !wrong-number-of-arguments #<subr looking-at> 3
looking-at 2,30 !wrong-type-argument stringp nil
looking-at 3,31 !wrong-type-argument stringp t
looking-at 4,32 !wrong-type-argument stringp 0
looking-at 5-13,19-29,33-41,47-84 !wrong-type-argument stringp $1
looking-at 14,42 =t
looking-at 15,17-18,43,45-46 =nil
looking-at 16,44 !invalid-regexp "Regular expression too big"
lookup-key 3 !wrong-type-argument arrayp nil
lookup-key 4,32 !wrong-type-argument keymapp t
lookup-key 5,33 !wrong-type-argument keymapp 0
lookup-key 6-21,25-30,34-48,52-112 !wrong-type-argument keymapp $1
lookup-key 22-24,31,49-51 !wrong-type-argument arrayp $2
lossage-size 0,2 =300
lossage-size 3,6,8,10-29 !user-error "Value must be a positive integer"
lossage-size 4-5 !user-error "Value must be >= 100"
lower-frame 0,2 =nil
lower-frame 3 !wrong-type-argument frame-live-p t
lower-frame 4 !wrong-type-argument frame-live-p 0
lower-frame 5-20 !wrong-type-argument frame-live-p $1
lread--substitute-object-in-subtree 3-21,26,29,31-48,58-111 =nil
macroexpand 2,30 =nil
macroexpand 3,31 =t
macroexpand 4,32 =0
macroexpand 5-29,33-84 =$1
make-bool-vector 0 !wrong-number-of-arguments #<subr make-bool-vector> 0
make-bool-vector 1 !wrong-number-of-arguments #<subr make-bool-vector> 1
make-bool-vector 2 !wrong-number-of-arguments #<subr make-bool-vector> 3
make-bool-vector 3,31 !wrong-type-argument wholenump nil
make-bool-vector 4,32 !wrong-type-argument wholenump t
make-bool-vector 5,33 =#&0""
make-bool-vector 6,59-84 =#&1"\1"
make-bool-vector 7,9-30,34,36-57 !wrong-type-argument wholenump $1
make-bool-vector 58 =#&1"\0"
make-byte-code 0 !wrong-number-of-arguments #<subr make-byte-code> 0
make-byte-code 1 !wrong-number-of-arguments #<subr make-byte-code> 3
make-category-set 2 !wrong-type-argument stringp nil
make-category-set 3 !wrong-type-argument stringp t
make-category-set 4 !wrong-type-argument stringp 0
make-category-set 5-13,19-29 !wrong-type-argument stringp $1
make-category-set 14-16 =#&128"\0\0\0\0\0\0\0\0 ..."
make-category-set 17 !error "Multibyte string in \x2018make-category-set\x2019"
make-category-set 18 !wrong-type-argument categoryp 0
make-char 2,30 !wrong-type-argument charsetp nil
make-char 3,31 !wrong-type-argument charsetp t
make-char 4,32 !wrong-type-argument charsetp 0
make-char 5-29,33-112 !wrong-type-argument charsetp $1
make-char-table 4,32 !wrong-type-argument symbolp 0
make-char-table 5-18,21-29,33-46,49-84 !wrong-type-argument symbolp $1
make-closure 0 !wrong-number-of-arguments #<subr make-closure> 0
make-closure 1,29 !wrong-type-argument byte-code-function-p nil
make-closure 2,30 !wrong-type-argument byte-code-function-p t
make-closure 3,31 !wrong-type-argument byte-code-function-p 0
make-closure 4-27,32-55,57-111 !wrong-type-argument byte-code-function-p $1
make-condition-variable 2,30 !wrong-type-argument mutexp nil
make-condition-variable 3,31 !wrong-type-argument mutexp t
make-condition-variable 4,32 !wrong-type-argument mutexp 0
make-condition-variable 5-29,33-84 !wrong-type-argument mutexp $1
make-directory-internal 2 !wrong-type-argument stringp nil
make-directory-internal 3 !wrong-type-argument stringp t
make-directory-internal 4 !wrong-type-argument stringp 0
make-directory-internal 5-13,19-29 !wrong-type-argument stringp $1
make-directory-internal 16 !file-error "Creating directory" "File name too long" "/nonexistent-rf/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa...[100018]
make-directory-internal 18 !wrong-type-argument filenamep $1
make-finalizer 2 !wrong-type-argument functionp nil
make-finalizer 3 !wrong-type-argument functionp t
make-finalizer 4 !wrong-type-argument functionp 0
make-finalizer 5-28 !wrong-type-argument functionp $1
make-frame-invisible 0,2,30 !error "Attempt to make invisible the sole visible or iconified frame"
make-frame-invisible 3,31 !wrong-type-argument frame-live-p t
make-frame-invisible 4,32 !wrong-type-argument frame-live-p 0
make-frame-invisible 5-20,33-48 !wrong-type-argument frame-live-p $1
make-frame-invisible 58-84 =nil
make-frame-visible 3 !wrong-type-argument frame-live-p t
make-frame-visible 4 !wrong-type-argument frame-live-p 0
make-frame-visible 5-20 !wrong-type-argument frame-live-p $1
make-hash-table 0 =#s(hash-table)
make-hash-table 1-28,84-111 !error "Odd number of arguments"
make-hash-table 29,57-83 !error "Invalid keyword argument"
make-hash-table 30 !error "Invalid keyword argument" t
make-hash-table 31 !error "Invalid keyword argument" 0
make-hash-table 32-47,49-56 !error "Invalid keyword argument" $1
make-hash-table 48 !error "Invalid keyword argument" 1 2 3
make-indirect-buffer 4 !wrong-type-argument stringp t
make-indirect-buffer 5 !wrong-type-argument stringp 0
make-indirect-buffer 6-14,20-21,26,69-73,85-112 !wrong-type-argument stringp $1
make-indirect-buffer 15 !error "No such buffer: \x2018\x2019"
make-indirect-buffer 16 !error "No such buffer: \x2018\ abc\x2019"
make-indirect-buffer 17 !error "No such buffer: \x2018\ aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa...[100032]
make-indirect-buffer 18 !error "No such buffer: \x2018\x65e5\x672c\x8a9e\x00e9\x2019"
make-indirect-buffer 27,54 !wrong-type-argument stringp $2
make-interpreted-closure 0 !wrong-number-of-arguments #<subr make-interpreted-closure> 0
make-interpreted-closure 1 !wrong-number-of-arguments #<subr make-interpreted-closure> 2
make-interpreted-closure 2 !wrong-number-of-arguments #<subr make-interpreted-closure> 6
make-interpreted-closure 3,58 !wrong-type-argument consp nil
make-interpreted-closure 4,59 !wrong-type-argument consp t
make-interpreted-closure 5,60 !wrong-type-argument consp 0
make-interpreted-closure 6-15,20-21,26,85-111 !wrong-type-argument consp $1
make-interpreted-closure 16-19,25,27-57,61-75,79-84 !wrong-type-argument consp $2
make-interpreted-closure 22 =#[(1 2 3) (1 2 3) (1 2 3)]
make-interpreted-closure 76-78 !wrong-type-argument listp $1
