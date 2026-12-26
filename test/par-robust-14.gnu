sqlite-transaction 2 !wrong-type-argument sqlitep nil
sqlite-transaction 3 !wrong-type-argument sqlitep t
sqlite-transaction 4 !wrong-type-argument sqlitep 0
sqlite-transaction 5-29 !wrong-type-argument sqlitep $1
sqlite-version 0 ="3.45.1"
sqlitep 2-29 =nil
sqrt 0 !wrong-number-of-arguments #<subr sqrt> 0
sqrt 1 !wrong-number-of-arguments #<subr sqrt> 2
sqrt 2 !wrong-type-argument numberp nil
sqrt 3 !wrong-type-argument numberp t
sqrt 4 =0.0
sqrt 5 =1.0
sqrt 6,8,10 =-0.0e+NaN
sqrt 7 =1518500249.988025
sqrt 9 =1099511627776.0
sqrt 11 =1.224744871391589
sqrt 12-13 =$1
sqrt 14-29 !wrong-type-argument numberp $1
standard-case-table 1 !wrong-number-of-arguments #<subr standard-case-table> 1
store-kbd-macro-event 2-29 =nil
string 0 =""
string 1,29,31-32,57-111 !wrong-type-argument characterp nil
string 2,30 !wrong-type-argument characterp t
string 3 ="\0"
string 4 ="\1"
string 5-28,33-56 !wrong-type-argument characterp $1
string-as-multibyte 2 !wrong-type-argument stringp nil
string-as-multibyte 3 !wrong-type-argument stringp t
string-as-multibyte 4 !wrong-type-argument stringp 0
string-as-multibyte 5-13,19-29 !wrong-type-argument stringp $1
string-as-multibyte 14 =""
string-as-multibyte 15 ="abc"
string-as-multibyte 16 ="aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa...[100002]
string-as-multibyte 17 =$1
string-as-multibyte 18 ="\310\377\0"
string-as-unibyte 0 !wrong-number-of-arguments #<subr string-as-unibyte> 0
string-as-unibyte 1 !wrong-number-of-arguments #<subr string-as-unibyte> 2
string-as-unibyte 2 !wrong-type-argument stringp nil
string-as-unibyte 3 !wrong-type-argument stringp t
string-as-unibyte 4 !wrong-type-argument stringp 0
string-as-unibyte 5-13,19-29 !wrong-type-argument stringp $1
string-as-unibyte 14-16,18 =$1
string-as-unibyte 17 ="\346\227\245\346\234\254\350\252\236\303\251"
string-bytes 0 !wrong-number-of-arguments #<subr string-bytes> 0
string-bytes 1 !wrong-number-of-arguments #<subr string-bytes> 2
string-bytes 2 !wrong-type-argument stringp nil
string-bytes 3 !wrong-type-argument stringp t
string-bytes 4 !wrong-type-argument stringp 0
string-bytes 5-13,19-29 !wrong-type-argument stringp $1
string-bytes 14 =0
string-bytes 15,18 =3
string-bytes 16 =100000
string-bytes 17 =11
string-collate-equalp 3-4,15-21 =t
string-collate-equalp 5,33 !wrong-type-argument stringp 0
string-collate-equalp 6-14,22-30,34-41,49-112 !wrong-type-argument stringp $1
string-collate-equalp 31-32,42-48 !wrong-type-argument stringp $2
string-collate-lessp 3-4,15-21 =nil
string-collate-lessp 5,33 !wrong-type-argument stringp 0
string-collate-lessp 6-14,22-30,34-41,49-112 !wrong-type-argument stringp $1
string-collate-lessp 31-32,42-48 !wrong-type-argument stringp $2
string-distance 0 !wrong-number-of-arguments #<subr string-distance> 0
string-distance 1 !wrong-number-of-arguments #<subr string-distance> 1
string-distance 2 !wrong-number-of-arguments #<subr string-distance> 4
string-distance 3,31 !wrong-type-argument stringp nil
string-distance 4,32 !wrong-type-argument stringp t
string-distance 5,33 !wrong-type-argument stringp 0
string-distance 6-14,20-30,34-41,47-112 !wrong-type-argument stringp $1
string-distance 15-16,18-19 =0
string-distance 42-46 !wrong-type-argument stringp $2
string-equal 0 !wrong-number-of-arguments #<subr string-equal> 0
string-equal 1 !wrong-number-of-arguments #<subr string-equal> 1
string-equal 2 !wrong-number-of-arguments #<subr string-equal> 3
string-equal 3-4,15-21 =t
string-equal 5,33 !wrong-type-argument stringp 0
string-equal 6-14,22-30,34-41,49-84 !wrong-type-argument stringp $1
string-equal 31-32,42-48 !wrong-type-argument stringp $2
string-lessp 0 !wrong-number-of-arguments #<subr string-lessp> 0
string-lessp 1 !wrong-number-of-arguments #<subr string-lessp> 1
string-lessp 2 !wrong-number-of-arguments #<subr string-lessp> 3
string-lessp 3-4,15-21 =nil
string-lessp 5,33 !wrong-type-argument stringp 0
string-lessp 6-14,22-30,34-41,49-84 !wrong-type-argument stringp $1
string-lessp 31-32,42-48 !wrong-type-argument stringp $2
string-make-multibyte 0 !wrong-number-of-arguments #<subr string-make-multibyte> 0
string-make-multibyte 1 !wrong-number-of-arguments #<subr string-make-multibyte> 2
string-make-multibyte 2 !wrong-type-argument stringp nil
string-make-multibyte 3 !wrong-type-argument stringp t
string-make-multibyte 4 !wrong-type-argument stringp 0
string-make-multibyte 5-13,19-29 !wrong-type-argument stringp $1
string-make-multibyte 17 =$1
string-make-multibyte 18 ="\310\377\0"
string-make-unibyte 2 !wrong-type-argument stringp nil
string-make-unibyte 3 !wrong-type-argument stringp t
string-make-unibyte 4 !wrong-type-argument stringp 0
string-make-unibyte 5-13,19-29 !wrong-type-argument stringp $1
string-make-unibyte 14-16,18 =$1
string-make-unibyte 17 ="\345,\236\351"
string-match 0 !wrong-number-of-arguments #<subr string-match> 0
string-match 1 !wrong-number-of-arguments #<subr string-match> 1
string-match 2 !wrong-number-of-arguments #<subr string-match> 5
string-match 3,31 !wrong-type-argument stringp nil
string-match 4,32 !wrong-type-argument stringp t
string-match 5,33 !wrong-type-argument stringp 0
string-match 6-14,20-30,34-41,47-112 !wrong-type-argument stringp $1
string-match 15-16,18-19 =0
string-match 17 !invalid-regexp "Regular expression too big"
string-match 42-46 !wrong-type-argument stringp $2
string-search 0 !wrong-number-of-arguments #<subr string-search> 0
string-search 1 !wrong-number-of-arguments #<subr string-search> 1
string-search 2 !wrong-number-of-arguments #<subr string-search> 4
string-search 3,31 !wrong-type-argument stringp nil
string-search 4,32 !wrong-type-argument stringp t
string-search 5,33 !wrong-type-argument stringp 0
string-search 6-14,20-30,34-41,47-112 !wrong-type-argument stringp $1
string-search 15-19 =0
string-search 42-46 !wrong-type-argument stringp $2
string-to-char 0 !wrong-number-of-arguments #<subr string-to-char> 0
string-to-char 1 !wrong-number-of-arguments #<subr string-to-char> 2
string-to-char 2 !wrong-type-argument stringp nil
string-to-char 3 !wrong-type-argument stringp t
string-to-char 4 !wrong-type-argument stringp 0
string-to-char 5-13,19-29 !wrong-type-argument stringp $1
string-to-char 14 =0
string-to-char 15-16 =97
string-to-char 17 =26085
string-to-char 18 =200
string-to-multibyte 0 !wrong-number-of-arguments #<subr string-to-multibyte> 0
string-to-multibyte 1 !wrong-number-of-arguments #<subr string-to-multibyte> 2
string-to-multibyte 2 !wrong-type-argument stringp nil
string-to-multibyte 3 !wrong-type-argument stringp t
string-to-multibyte 4 !wrong-type-argument stringp 0
string-to-multibyte 5-13,19-29 !wrong-type-argument stringp $1
string-to-multibyte 14 =""
string-to-multibyte 15 ="abc"
string-to-multibyte 16 ="aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa...[100002]
string-to-multibyte 17 =$1
string-to-multibyte 18 ="\310\377\0"
string-to-number 0 !wrong-number-of-arguments #<subr string-to-number> 0
string-to-number 1 !wrong-number-of-arguments #<subr string-to-number> 3
string-to-number 2,30 !wrong-type-argument stringp nil
string-to-number 3,31 !wrong-type-argument stringp t
string-to-number 4,32 !wrong-type-argument stringp 0
string-to-number 5-13,19-29,33-41,47-84 !wrong-type-argument stringp $1
string-to-number 14-18,42-46 =0
string-to-syntax 2 !wrong-type-argument stringp nil
string-to-syntax 3 !wrong-type-argument stringp t
string-to-syntax 4 !wrong-type-argument stringp 0
string-to-syntax 5-13,19-29 !wrong-type-argument stringp $1
string-to-syntax 14 !error "Invalid syntax description letter: \0"
string-to-syntax 15-16 !error "Invalid syntax description letter: a"
string-to-unibyte 2 !wrong-type-argument stringp nil
string-to-unibyte 3 !wrong-type-argument stringp t
string-to-unibyte 4 !wrong-type-argument stringp 0
string-to-unibyte 5-13,19-29 !wrong-type-argument stringp $1
string-to-unibyte 14-16,18 =$1
string-to-unibyte 17 !error "Cannot convert character at index 0 to unibyte"
string-version-lessp 0 !wrong-number-of-arguments #<subr string-version-lessp> 0
string-version-lessp 1 !wrong-number-of-arguments #<subr string-version-lessp> 1
string-version-lessp 2 !wrong-number-of-arguments #<subr string-version-lessp> 3
string-version-lessp 3-4,15-21 =nil
string-version-lessp 5,33 !wrong-type-argument stringp 0
string-version-lessp 6-14,22-30,34-41,49-84 !wrong-type-argument stringp $1
string-version-lessp 31-32,42-48 !wrong-type-argument stringp $2
string-width 0 !wrong-number-of-arguments #<subr string-width> 0
string-width 1 !wrong-number-of-arguments #<subr string-width> 4
string-width 2,30 !wrong-type-argument stringp nil
string-width 3,31 !wrong-type-argument stringp t
string-width 4,32 !wrong-type-argument stringp 0
string-width 5-13,19-29,33-41,47-112 !wrong-type-argument stringp $1
string-width 14,42 =0
string-width 15,43 =3
string-width 16,44 =100000
string-width 17,45 =7
string-width 18,46 =4
stringp 0 !wrong-number-of-arguments #<subr stringp> 0
stringp 1 !wrong-number-of-arguments #<subr stringp> 2
stringp 2-13,19-29 =nil
stringp 14-18 =t
subr-arity 0 !wrong-number-of-arguments #<subr subr-arity> 0
subr-arity 1 !wrong-number-of-arguments #<subr subr-arity> 2
subr-arity 2 !wrong-type-argument subrp nil
subr-arity 3 !wrong-type-argument subrp t
subr-arity 4 !wrong-type-argument subrp 0
subr-arity 5-29 !wrong-type-argument subrp $1
subr-name 0 !wrong-number-of-arguments #<subr subr-name> 0
subr-name 1 !wrong-number-of-arguments #<subr subr-name> 2
subr-name 2 !wrong-type-argument subrp nil
subr-name 3 !wrong-type-argument subrp t
subr-name 4 !wrong-type-argument subrp 0
subr-name 5-29 !wrong-type-argument subrp $1
subr-native-lambda-list 2 !wrong-type-argument subrp nil
subr-native-lambda-list 3 !wrong-type-argument subrp t
subr-native-lambda-list 4 !wrong-type-argument subrp 0
subr-native-lambda-list 5-29 !wrong-type-argument subrp $1
subr-type 2 !wrong-type-argument subrp nil
subr-type 3 !wrong-type-argument subrp t
subr-type 4 !wrong-type-argument subrp 0
subr-type 5-29 !wrong-type-argument subrp $1
subrp 0 !wrong-number-of-arguments #<subr subrp> 0
subrp 1 !wrong-number-of-arguments #<subr subrp> 2
subrp 2-29 =nil
subst-char-in-region 3,31,58 !wrong-type-argument integer-or-marker-p nil
subst-char-in-region 4,32,59 !wrong-type-argument integer-or-marker-p t
subst-char-in-region 5 !args-out-of-range #<buffer rf-work> 0 0
subst-char-in-region 6,87 =nil
subst-char-in-region 12-27,29-30,39-54,56-57 !wrong-type-argument integer-or-marker-p $1
subst-char-in-region 33 !args-out-of-range #<buffer rf-work> 0 $2
subst-char-in-region 34,36,38,62,64 !args-out-of-range #<buffer rf-work> $1 $2
subst-char-in-region 66-81,83-84 !wrong-type-argument integer-or-marker-p $2
subst-char-in-region 85 !wrong-type-argument characterp nil
subst-char-in-region 86 !wrong-type-argument characterp t
subst-char-in-region 88-111 !wrong-type-argument characterp $3
substitute-in-file-name 2 !wrong-type-argument stringp nil
substitute-in-file-name 3 !wrong-type-argument stringp t
substitute-in-file-name 4 !wrong-type-argument stringp 0
substitute-in-file-name 5-13,19-29 !wrong-type-argument stringp $1
substitute-in-file-name 14-18 =$1
substring 0 !wrong-number-of-arguments #<subr substring> 0
substring 1 !wrong-number-of-arguments #<subr substring> 4
substring 2,30 !wrong-type-argument arrayp nil
substring 3,31 !wrong-type-argument arrayp t
substring 4,32 !wrong-type-argument arrayp 0
substring 5-13,19-23,26-29,33-41,47-51,54-112 !wrong-type-argument arrayp $1
substring 14,25,42,53 =$1
substring 15,43 ="abc"
substring 16,44 ="aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa...[100002]
substring 17,45 ="\x65e5\x672c\x8a9e\x00e9"
substring 18,46 ="\310\377\0"
substring 24,52 =[1 2]
substring-no-properties 0 !wrong-number-of-arguments #<subr substring-no-properties> 0
substring-no-properties 1 !wrong-number-of-arguments #<subr substring-no-properties> 4
substring-no-properties 2,30 !wrong-type-argument stringp nil
substring-no-properties 3,31 !wrong-type-argument stringp t
substring-no-properties 4,32 !wrong-type-argument stringp 0
substring-no-properties 5-13,19-29,33-41,47-112 !wrong-type-argument stringp $1
substring-no-properties 14,42 =$1
substring-no-properties 15,43 ="abc"
substring-no-properties 16,44 ="aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa...[100002]
substring-no-properties 17,45 ="\x65e5\x672c\x8a9e\x00e9"
substring-no-properties 18,46 ="\310\377\0"
sxhash-eq 0 !wrong-number-of-arguments #<subr sxhash-eq> 0
sxhash-eq 1 !wrong-number-of-arguments #<subr sxhash-eq> 2
sxhash-eq 2-29 =integer
sxhash-eql 0 !wrong-number-of-arguments #<subr sxhash-eql> 0
sxhash-eql 1 !wrong-number-of-arguments #<subr sxhash-eql> 2
sxhash-eql 2-29 =integer
sxhash-equal 0 !wrong-number-of-arguments #<subr sxhash-equal> 0
sxhash-equal 1 !wrong-number-of-arguments #<subr sxhash-equal> 2
sxhash-equal 2-29 =integer
sxhash-equal-including-properties 2-29 =integer
symbol-function 0 !wrong-number-of-arguments #<subr symbol-function> 0
symbol-function 1 !wrong-number-of-arguments #<subr symbol-function> 2
symbol-function 2-3,19-20 =nil
symbol-function 4 !wrong-type-argument symbolp 0
symbol-function 5-18,21-29 !wrong-type-argument symbolp $1
symbol-name 0 !wrong-number-of-arguments #<subr symbol-name> 0
symbol-name 1 !wrong-number-of-arguments #<subr symbol-name> 2
symbol-name 2 ="nil"
symbol-name 3 ="t"
symbol-name 4 !wrong-type-argument symbolp 0
symbol-name 5-18,21-29 !wrong-type-argument symbolp $1
symbol-name 19 ="rf-sym"
symbol-name 20 =":rf-key"
symbol-plist 0 !wrong-number-of-arguments #<subr symbol-plist> 0
symbol-plist 1 !wrong-number-of-arguments #<subr symbol-plist> 2
symbol-plist 4 !wrong-type-argument symbolp 0
symbol-plist 5-18,21-29 !wrong-type-argument symbolp $1
symbol-plist 19-20 =nil
symbol-value 0 !wrong-number-of-arguments #<subr symbol-value> 0
symbol-value 1 !wrong-number-of-arguments #<subr symbol-value> 2
symbol-value 2 =nil
symbol-value 3 =t
symbol-value 4 !wrong-type-argument symbolp 0
symbol-value 5-18,21-29 !wrong-type-argument symbolp $1
symbol-value 19 !void-variable $1
symbol-value 20 =$1
symbol-with-pos-p 0 !wrong-number-of-arguments #<subr symbol-with-pos-p> 0
symbol-with-pos-p 1 !wrong-number-of-arguments #<subr symbol-with-pos-p> 2
symbol-with-pos-p 2-29 =nil
symbol-with-pos-pos 0 !wrong-number-of-arguments #<subr symbol-with-pos-pos> 0
symbol-with-pos-pos 1 !wrong-number-of-arguments #<subr symbol-with-pos-pos> 2
symbol-with-pos-pos 2 !wrong-type-argument symbol-with-pos-p nil
symbol-with-pos-pos 3 !wrong-type-argument symbol-with-pos-p t
symbol-with-pos-pos 4 !wrong-type-argument symbol-with-pos-p 0
symbol-with-pos-pos 5-29 !wrong-type-argument symbol-with-pos-p $1
symbolp 0 !wrong-number-of-arguments #<subr symbolp> 0
symbolp 1 !wrong-number-of-arguments #<subr symbolp> 2
symbolp 2-3,19-20 =t
symbolp 4-18,21-29 =nil
syntax-class-to-char 0 !wrong-number-of-arguments #<subr syntax-class-to-char> 0
syntax-class-to-char 1 !wrong-number-of-arguments #<subr syntax-class-to-char> 2
syntax-class-to-char 2 !wrong-type-argument fixnump nil
syntax-class-to-char 3 !wrong-type-argument fixnump t
syntax-class-to-char 4,8 =32
syntax-class-to-char 5 =46
syntax-class-to-char 6-7 !args-out-of-range 15 $1
syntax-class-to-char 9-29 !wrong-type-argument fixnump $1
syntax-table 1 !wrong-number-of-arguments #<subr syntax-table> 1
syntax-table-p 2-29 =nil
system-groups 0 =cons
system-name 0 =string
system-users 0 =cons
take 0 !wrong-number-of-arguments #<subr take> 0
take 1 !wrong-number-of-arguments #<subr take> 1
take 2 !wrong-number-of-arguments #<subr take> 3
take 3,31 !wrong-type-argument integerp nil
take 4,32 !wrong-type-argument integerp t
take 5,7,9,11,33-34,36,38,58 =nil
take 6,8,10 !wrong-type-argument listp $1
take 12-30,39-57 !wrong-type-argument integerp $1
take 35,37,61-75,79-84 !wrong-type-argument listp $2
take 59 !wrong-type-argument listp t
take 60 !wrong-type-argument listp 0
take 76-78 =(1)
tan 0 !wrong-number-of-arguments #<subr tan> 0
tan 1 !wrong-number-of-arguments #<subr tan> 2
tan 2 !wrong-type-argument numberp nil
tan 3 !wrong-type-argument numberp t
tan 4 =0.0
tan 5 =1.5574077246549023
tan 6 =-1.5574077246549023
tan 7 =-2.4345025806339504
tan 8 =2.4345025806339504
tan 9 =-1.6725822872016802
tan 10 =1.6725822872016802
tan 11 =14.101419947171719
tan 12 =-0.0e+NaN
tan 13 =$1
tan 14-29 !wrong-type-argument numberp $1
terminal-coding-system 0,2 =utf-8-unix
terminal-live-p 2 =t
terminal-live-p 3-29 =nil
terminal-name 0,2 ="initial_terminal"
terminal-name 3 !wrong-type-argument terminal-live-p t
terminal-name 4 !wrong-type-argument terminal-live-p 0
terminal-name 5-29 !wrong-type-argument terminal-live-p $1
terminal-parameter 3 =nil
terminal-parameter 4 !wrong-type-argument terminal-live-p t
terminal-parameter 20-21,58-59,74-75 !wrong-type-argument terminal-live-p $1
terminal-parameters 0,2 =((normal-erase-is-backspace . 0) (keyboard-coding-saved-meta-mode t))
terminal-parameters 3 !wrong-type-argument terminal-live-p t
terminal-parameters 4 !wrong-type-argument terminal-live-p 0
terminal-parameters 5-29 !wrong-type-argument terminal-live-p $1


terpri 0,2-3,29-31,57 =t
terpri 4,32 !invalid-function 0
terpri 5-18,21-25,28,33-46,49-53,56 !invalid-function $1
terpri 19-20,47-48 !void-function $1
terpri 58-84 =nil
test-completion 3,31 !wrong-type-argument stringp nil
test-completion 4,32 !wrong-type-argument stringp t
test-completion 5,33 !wrong-type-argument stringp 0
test-completion 6-14,20-30,34-41,47-112 !wrong-type-argument stringp $1
text-char-description 2 !wrong-type-argument characterp nil
text-char-description 3 !wrong-type-argument characterp t
text-char-description 4 ="^@"
text-char-description 5 ="^A"
text-char-description 6-29 !wrong-type-argument characterp $1
text-properties-at 2,30 !wrong-type-argument integer-or-marker-p nil
text-properties-at 3,31 !wrong-type-argument integer-or-marker-p t
text-properties-at 4,32 !args-out-of-range 0 0
text-properties-at 5,33,70-73,81 =nil
text-properties-at 6-10,34-38,69 !args-out-of-range $1 $1
text-properties-at 11-26,28-29,39-54,56-57 !wrong-type-argument integer-or-marker-p $1
text-properties-at 27,55 !error "Marker does not point anywhere"
text-properties-at 58 !wrong-type-argument buffer-or-string-p t
text-properties-at 59 !wrong-type-argument buffer-or-string-p 0
text-properties-at 60 !wrong-type-argument buffer-or-string-p $1
text-properties-at 61-68,74-80,82-84 !wrong-type-argument buffer-or-string-p $2
text-property-any 0 !wrong-number-of-arguments #<subr text-property-any> 0
text-property-any 1 !wrong-number-of-arguments #<subr text-property-any> 3
text-property-any 2 !wrong-number-of-arguments #<subr text-property-any> 6
text-property-any 3,31,58 !wrong-type-argument integer-or-marker-p nil
text-property-any 4,32,59 !wrong-type-argument integer-or-marker-p t
text-property-any 5-11,85-111 =nil
text-property-any 12-27,29-30,39-54,56-57 !wrong-type-argument integer-or-marker-p $1
text-property-any 28,55,82 !error "Marker does not point anywhere"
text-property-any 33 !args-out-of-range 0 $2
text-property-any 34-38,61-65 !args-out-of-range $1 $2
text-property-any 60 !args-out-of-range $1 0
text-property-any 66-81,83-84 !wrong-type-argument integer-or-marker-p $2
text-property-not-all 0 !wrong-number-of-arguments #<subr text-property-not-all> 0
text-property-not-all 1 !wrong-number-of-arguments #<subr text-property-not-all> 3
text-property-not-all 2 !wrong-number-of-arguments #<subr text-property-not-all> 6
text-property-not-all 3,31,58 !wrong-type-argument integer-or-marker-p nil
text-property-not-all 4,32,59 !wrong-type-argument integer-or-marker-p t
text-property-not-all 5-11,85-111 =nil
text-property-not-all 12-27,29-30,39-54,56-57 !wrong-type-argument integer-or-marker-p $1
text-property-not-all 28,55,82 !error "Marker does not point anywhere"
text-property-not-all 33 !args-out-of-range 0 $2
text-property-not-all 34-38,61-65 !args-out-of-range $1 $2
text-property-not-all 60 !args-out-of-range $1 0
text-property-not-all 66-81,83-84 !wrong-type-argument integer-or-marker-p $2
text-quoting-style 0 =curve
text-quoting-style 1 !wrong-number-of-arguments #<subr text-quoting-style> 1
this-command-keys 0 =string
this-command-keys-vector 0 =vector
this-single-command-keys 0 =vector
this-single-command-raw-keys 0 =vector
thread--blocker 2 !wrong-type-argument threadp nil
thread--blocker 3 !wrong-type-argument threadp t
thread--blocker 4 !wrong-type-argument threadp 0
thread--blocker 5-29 !wrong-type-argument threadp $1
thread-buffer-disposition 2 !wrong-type-argument threadp nil
thread-buffer-disposition 3 !wrong-type-argument threadp t
thread-buffer-disposition 4 !wrong-type-argument threadp 0
thread-buffer-disposition 5-29 !wrong-type-argument threadp $1
thread-last-error 0,2-29 =nil
