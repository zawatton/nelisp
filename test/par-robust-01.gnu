% 0 !wrong-number-of-arguments #<subr %> 0
% 1 !wrong-number-of-arguments #<subr %> 1
% 2 !wrong-number-of-arguments #<subr %> 3
% 3,31,58 !wrong-type-argument integer-or-marker-p nil
% 4,32,59 !wrong-type-argument integer-or-marker-p t
% 5,60 !arith-error
% 6-11,33-38,61 =0
% 12-27,29-30,39-54,56-57 !wrong-type-argument integer-or-marker-p $1
% 28,55,82 !error "Marker does not point anywhere"
% 62-65 =$1
% 66-81,83-84 !wrong-type-argument integer-or-marker-p $2
* 0 =1
* 1,29,31-40,57-111 !wrong-type-argument number-or-marker-p nil
* 2,30 !wrong-type-argument number-or-marker-p t
* 3 =0
* 4-12 =$1
* 13-25,27-28,41-53,55-56 !wrong-type-argument number-or-marker-p $1
* 26,54 !error "Marker does not point anywhere"
+ 0,3 =0
+ 1,29,31-40,57-111 !wrong-type-argument number-or-marker-p nil
+ 2,30 !wrong-type-argument number-or-marker-p t
+ 4-12 =$1
+ 13-25,27-28,41-53,55-56 !wrong-type-argument number-or-marker-p $1
+ 26,54 !error "Marker does not point anywhere"
- 0,3 =0
- 1,29,31-40,57-111 !wrong-type-argument number-or-marker-p nil
- 2,30 !wrong-type-argument number-or-marker-p t
- 4 =-1
- 5 =1
- 6 =-2305843009213693951
- 7 =2305843009213693952
- 8 =-1208925819614629174706176
- 9 =1208925819614629174706176
- 10 =-1.5
- 11 =-1.0e+INF
- 12 =-0.0e+NaN
- 13-25,27-28,41-53,55-56 !wrong-type-argument number-or-marker-p $1
- 26,54 !error "Marker does not point anywhere"
/ 0 !wrong-number-of-arguments #<subr /> 0
/ 1,29,31-40,84-111 !wrong-type-argument number-or-marker-p nil
/ 2,30,57 !wrong-type-argument number-or-marker-p t
/ 3,58 !arith-error
/ 4-5,12,59 =$1
/ 6-9,61-64 =0
/ 10,65 =0.6666666666666666
/ 11,66 =0.0
/ 13-25,27-28,41-53,55-56 !wrong-type-argument number-or-marker-p $1
/ 26,54,81 !error "Marker does not point anywhere"
/ 60,67 =$2
/ 68-80,82-83 !wrong-type-argument number-or-marker-p $2
/= 0 !wrong-number-of-arguments #<subr /=> 0
/= 1 !wrong-number-of-arguments #<subr /=> 1
/= 2 !wrong-number-of-arguments #<subr /=> 3
/= 3,31,58 !wrong-type-argument number-or-marker-p nil
/= 4,32,59 !wrong-type-argument number-or-marker-p t
/= 5-13 =nil
/= 14,33-41,60-68 =t
/= 15-27,29-30,42-54,56-57 !wrong-type-argument number-or-marker-p $1
/= 28,55,82 !error "Marker does not point anywhere"
/= 69-81,83-84 !wrong-type-argument number-or-marker-p $2
1+ 0 !wrong-number-of-arguments #<subr 1+> 0
1+ 1 !wrong-number-of-arguments #<subr 1+> 2
1+ 2 !wrong-type-argument number-or-marker-p nil
1+ 3 !wrong-type-argument number-or-marker-p t
1+ 4 =1
1+ 5 =2
1+ 6 =0
1+ 7 =2305843009213693952
1+ 8 =-2305843009213693951
1+ 9 =1208925819614629174706177
1+ 10 =-1208925819614629174706175
1+ 11 =2.5
1+ 12-13 =$1
1+ 14-26,28-29 !wrong-type-argument number-or-marker-p $1
1+ 27 !error "Marker does not point anywhere"
1- 0 !wrong-number-of-arguments #<subr 1-> 0
1- 1 !wrong-number-of-arguments #<subr 1-> 2
1- 2 !wrong-type-argument number-or-marker-p nil
1- 3 !wrong-type-argument number-or-marker-p t
1- 4 =-1
1- 5 =0
1- 6 =-2
1- 7 =2305843009213693950
1- 8 =-2305843009213693953
1- 9 =1208925819614629174706175
1- 10 =-1208925819614629174706177
1- 11 =0.5
1- 12-13 =$1
1- 14-26,28-29 !wrong-type-argument number-or-marker-p $1
1- 27 !error "Marker does not point anywhere"
< 0 !wrong-number-of-arguments #<subr <> 0
< 1-28,61,63,65-66 =t
< 29,31-35,38-40,84-111 !wrong-type-argument number-or-marker-p nil
< 30,57 !wrong-type-argument number-or-marker-p t
< 41-53,55-56 !wrong-type-argument number-or-marker-p $1
< 54,81 !error "Marker does not point anywhere"
< 58-60,62,64,67 =nil
< 68-80,82-83 !wrong-type-argument number-or-marker-p $2
<= 0 !wrong-number-of-arguments #<subr <=> 0
<= 1-28,59,61,63,65-66 =t
<= 29,31-35,38-40,84-111 !wrong-type-argument number-or-marker-p nil
<= 30,57 !wrong-type-argument number-or-marker-p t
<= 41-53,55-56 !wrong-type-argument number-or-marker-p $1
<= 54,81 !error "Marker does not point anywhere"
<= 58,60,62,64,67 =nil
<= 68-80,82-83 !wrong-type-argument number-or-marker-p $2
= 0 !wrong-number-of-arguments #<subr => 0
= 1-28,59 =t
= 29,31-35,38-40,84-111 !wrong-type-argument number-or-marker-p nil
= 30,57 !wrong-type-argument number-or-marker-p t
= 41-53,55-56 !wrong-type-argument number-or-marker-p $1
= 54,81 !error "Marker does not point anywhere"
= 58,60-67 =nil
= 68-80,82-83 !wrong-type-argument number-or-marker-p $2
> 0 !wrong-number-of-arguments #<subr >> 0
> 1-28,58,60,62,64 =t
> 29,31-35,38-40,84-111 !wrong-type-argument number-or-marker-p nil
> 30,57 !wrong-type-argument number-or-marker-p t
> 41-53,55-56 !wrong-type-argument number-or-marker-p $1
> 54,81 !error "Marker does not point anywhere"
> 59,61,63,65-67 =nil
> 68-80,82-83 !wrong-type-argument number-or-marker-p $2
>= 0 !wrong-number-of-arguments #<subr >=> 0
>= 1-28,58-60,62,64 =t
>= 29,31-35,38-40,84-111 !wrong-type-argument number-or-marker-p nil
>= 30,57 !wrong-type-argument number-or-marker-p t
>= 41-53,55-56 !wrong-type-argument number-or-marker-p $1
>= 54,81 !error "Marker does not point anywhere"
>= 61,63,65-67 =nil
>= 68-80,82-83 !wrong-type-argument number-or-marker-p $2
Snarf-documentation 2 !wrong-type-argument stringp nil
Snarf-documentation 3 !wrong-type-argument stringp t
Snarf-documentation 4 !wrong-type-argument stringp 0
Snarf-documentation 5-13,19-29 !wrong-type-argument stringp $1
abs 0 !wrong-number-of-arguments #<subr abs> 0
abs 1 !wrong-number-of-arguments #<subr abs> 2
abs 2 !wrong-type-argument numberp nil
abs 3 !wrong-type-argument numberp t
abs 4 =0
abs 5,7,9,11-13 =$1
abs 6 =1
abs 8 =2305843009213693952
abs 10 =1208925819614629174706176
abs 14-29 !wrong-type-argument numberp $1
access-file 3,31 !wrong-type-argument stringp nil
access-file 4,32 !wrong-type-argument stringp t
access-file 5,33 !wrong-type-argument stringp 0
access-file 6-14,20-30,34-41,47-84 !wrong-type-argument stringp $1
access-file 19,46 !wrong-type-argument filenamep $1
accessible-keymaps 2,30 !wrong-type-argument keymapp nil
accessible-keymaps 3,31 !wrong-type-argument keymapp t
accessible-keymaps 4,32 !wrong-type-argument keymapp 0
accessible-keymaps 5-29,33-57,69-73,76,79-80,84 !wrong-type-argument keymapp $1
acos 0 !wrong-number-of-arguments #<subr acos> 0
acos 1 !wrong-number-of-arguments #<subr acos> 2
acos 2 !wrong-type-argument numberp nil
acos 3 !wrong-type-argument numberp t
acos 4 =1.5707963267948966
acos 5 =0.0
acos 6 =3.141592653589793
acos 7-12 =0.0e+NaN
acos 13 =$1
acos 14-29 !wrong-type-argument numberp $1
active-minibuffer-window 0 =nil
add-face-text-property 3,31,58 !wrong-type-argument integer-or-marker-p nil
add-face-text-property 4,32,59 !wrong-type-argument integer-or-marker-p t
add-face-text-property 6,85-111 =nil
add-face-text-property 12-27,29-30,39-54,56-57 !wrong-type-argument integer-or-marker-p $1
add-face-text-property 28,55,82 !error "Marker does not point anywhere"
add-face-text-property 33 !args-out-of-range 0 $2
add-face-text-property 34-38,61-65 !args-out-of-range $1 $2
add-face-text-property 60 !args-out-of-range $1 0
add-face-text-property 66-81,83-84 !wrong-type-argument integer-or-marker-p $2
add-name-to-file 3,31 !wrong-type-argument stringp nil
add-name-to-file 4,32 !wrong-type-argument stringp t
add-name-to-file 5,33 !wrong-type-argument stringp 0
add-name-to-file 6-14,20-30,34-41,47-112 !wrong-type-argument stringp $1
add-name-to-file 17 !file-error "Adding new name" "File name too long" "/nonexistent-rf/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa...[100018] "/nonexistent-rf/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa...[100018]
add-name-to-file 19 !wrong-type-argument filenamep $1
add-name-to-file 42-45 !wrong-type-argument stringp $2
add-text-properties 0 !wrong-number-of-arguments #<subr add-text-properties> 0
add-text-properties 1 !wrong-number-of-arguments #<subr add-text-properties> 2
add-text-properties 2 !wrong-number-of-arguments #<subr add-text-properties> 5
add-text-properties 3,5-11,85-102,106-111 =nil
add-text-properties 4,32,59 !wrong-type-argument integer-or-marker-p t
add-text-properties 12-21,25-27,29-30,39-54,56-57 !wrong-type-argument integer-or-marker-p $1
add-text-properties 22,24,103,105 !error "Odd length text property list"
add-text-properties 28,55,82 !error "Marker does not point anywhere"
add-text-properties 31,58 !wrong-type-argument integer-or-marker-p nil
add-text-properties 33 !args-out-of-range 0 $2
add-text-properties 34,36,38,62,64 !args-out-of-range $1 $2
add-text-properties 66-81,83-84 !wrong-type-argument integer-or-marker-p $2
add-variable-watcher 0 !wrong-number-of-arguments #<subr add-variable-watcher> 0
add-variable-watcher 1 !wrong-number-of-arguments #<subr add-variable-watcher> 1
add-variable-watcher 2 !wrong-number-of-arguments #<subr add-variable-watcher> 3
add-variable-watcher 3,31 !trapping-constant nil
add-variable-watcher 4,32 !trapping-constant t
add-variable-watcher 5,33 !wrong-type-argument symbolp 0
add-variable-watcher 6-19,22-30,34-46,49-84 !wrong-type-argument symbolp $1
add-variable-watcher 20,47 =nil
add-variable-watcher 21,48 !trapping-constant $1
all-completions 3,31 !wrong-type-argument stringp nil
all-completions 4,32 !wrong-type-argument stringp t
all-completions 5,33 !wrong-type-argument stringp 0
all-completions 6-14,20-24,27-30,34-41,47-78,81-112 !wrong-type-argument stringp $1
all-completions 15 !invalid-function $1
all-completions 16-19,42-46 !invalid-function $2
append 0-1,29,41,52,84 =nil
append 2,57,85 =t
append 3,58,86 =0
append 4-28 =$1
append 30 !wrong-type-argument sequencep t
append 31 !wrong-type-argument sequencep 0
append 32-40,46-47,53-55 !wrong-type-argument sequencep $1
append 42 =(97 98 99)
append 43 =(97 97 97 97 97 97 97 97 ...)
append 44 =(26085 26412 35486 233)
append 45 =(200 255 0)
append 48 =(1 2 3)
append 50 !wrong-type-argument listp 2
append 51 =(1 2)
append 59-83 =$2
append 87-111 =$3
apply 0 !wrong-number-of-arguments #<subr apply> 0
apply 1,29 !void-function nil
apply 2,57,85 !wrong-type-argument listp t
apply 3,58,86 !wrong-type-argument listp 0
apply 4-19,23-28,59,87 !wrong-type-argument listp $1
apply 20 !invalid-function 1
apply 21,76,104 !circular-list #1=(3 1 2 . #1#)
apply 22,77,105 !wrong-type-argument listp 2
apply 30 !void-function t
apply 31 !invalid-function 0
apply 32-45,48-55,75,84,103 !invalid-function $1
apply 46-47 !void-function $1
apply 56 =nil
apply 60-74,78-83 !wrong-type-argument listp $2
apply 88-102,106-111 !wrong-type-argument listp $3
aref 0 !wrong-number-of-arguments #<subr aref> 0
aref 1 !wrong-number-of-arguments #<subr aref> 1
aref 2 !wrong-number-of-arguments #<subr aref> 3
aref 3,58 !wrong-type-argument fixnump nil
aref 4,59 !wrong-type-argument fixnump t
aref 5,33 !wrong-type-argument arrayp 0
aref 6-9,34-41,47-51,56,60-63 !wrong-type-argument arrayp $1
aref 10-15,20-21,26 !wrong-type-argument fixnump $1
aref 16-19,22-25,27-30,64-84 !wrong-type-argument fixnump $2
aref 31 !wrong-type-argument arrayp nil
aref 32 !wrong-type-argument arrayp t
aref 42,53 !args-out-of-range $1 $2
aref 43 =98
aref 44 =97
aref 45 =26412
aref 46 =255
aref 52 =2
aref 57 =(nil)
arrayp 0 !wrong-number-of-arguments #<subr arrayp> 0
arrayp 1 !wrong-number-of-arguments #<subr arrayp> 2
arrayp 2-13,19-23,26-29 =nil
arrayp 14-18,24-25 =t
aset 0 !wrong-number-of-arguments #<subr aset> 0
aset 1 !wrong-number-of-arguments #<subr aset> 2
aset 2 !wrong-number-of-arguments #<subr aset> 4
aset 3,58 !wrong-type-argument fixnump nil
aset 4,59 !wrong-type-argument fixnump t
aset 5,33 !wrong-type-argument arrayp 0
aset 6-9,34-41,47-51,56-57,60-63,85-111 !wrong-type-argument arrayp $1
aset 10-15,20-21,26 !wrong-type-argument fixnump $1
aset 16-19,22-25,27-30,64-84 !wrong-type-argument fixnump $2
aset 31 !wrong-type-argument arrayp nil
aset 32 !wrong-type-argument arrayp t
aset 42,53 !args-out-of-range $1 $2
aset 43-44,46,52 =$2
aset 45 !error "Attempt to replace non-ASCII char in multibyte string"
ash 0 !wrong-number-of-arguments #<subr ash> 0
ash 1 !wrong-number-of-arguments #<subr ash> 1
ash 2 !wrong-number-of-arguments #<subr ash> 3
ash 3,31,58 !wrong-type-argument integerp nil
ash 4,32,59 !wrong-type-argument integerp t
ash 5,33,61,63 =0
ash 6 =2
ash 7,60 =$1
ash 8,62 !overflow-error
ash 9 =-1
ash 12-30,39-57 !wrong-type-argument integerp $1
ash 34 =-2
ash 35 =4611686018427387902
ash 36 =-4611686018427387904
ash 37 =2417851639229258349412352
ash 38 =-2417851639229258349412352
ash 66-84 !wrong-type-argument integerp $2
asin 0 !wrong-number-of-arguments #<subr asin> 0
asin 1 !wrong-number-of-arguments #<subr asin> 2
asin 2 !wrong-type-argument numberp nil
asin 3 !wrong-type-argument numberp t
asin 4 =0.0
asin 5 =1.5707963267948966
asin 6 =-1.5707963267948966
asin 7-12 =0.0e+NaN
asin 13 =$1
asin 14-29 !wrong-type-argument numberp $1
assoc 0 !wrong-number-of-arguments #<subr assoc> 0
assoc 1 !wrong-number-of-arguments #<subr assoc> 1
assoc 2 !wrong-number-of-arguments #<subr assoc> 4
assoc 3,22,58,76 =nil
assoc 4,59 !wrong-type-argument listp t
assoc 5,60 !wrong-type-argument listp 0
assoc 6-15,20-21,26,85-112 !wrong-type-argument listp $1
assoc 16-19,24-25,27-57,61-75,78-84 !wrong-type-argument listp $2
assoc 23,77 !circular-list #1=(3 1 2 . #1#)
assoc-string 0 !wrong-number-of-arguments #<subr assoc-string> 0
assoc-string 1 !wrong-number-of-arguments #<subr assoc-string> 1
assoc-string 2 !wrong-number-of-arguments #<subr assoc-string> 4
assoc-string 3-22,24-76,78-112 =nil
assq 0 !wrong-number-of-arguments #<subr assq> 0
assq 1 !wrong-number-of-arguments #<subr assq> 1
assq 2 !wrong-number-of-arguments #<subr assq> 3
assq 3,22,58,76 =nil
assq 4,59 !wrong-type-argument listp t
assq 5,60 !wrong-type-argument listp 0
assq 6-15,20-21,26 !wrong-type-argument listp $1
assq 16-19,24-25,27-57,61-75,78-84 !wrong-type-argument listp $2
assq 23,77 !circular-list #1=(3 1 2 . #1#)
atan 0 !wrong-number-of-arguments #<subr atan> 0
atan 1 !wrong-number-of-arguments #<subr atan> 3
atan 2,30 !wrong-type-argument numberp nil
atan 3,31,58 !wrong-type-argument numberp t
atan 4,32,67 =0.0
atan 5,33,60 =0.7853981633974483
atan 6,34 =-0.7853981633974483
atan 7,9,12,35,37,40,59 =1.5707963267948966
atan 8,10,36,38 =-1.5707963267948966
atan 11,39 =0.982793723247329
atan 13,41 =$1
atan 14-29,42-57 !wrong-type-argument numberp $1
atan 61 =2.356194490192345
atan 62 =4.336808689942018e-19
atan 63,65 =3.141592653589793
atan 64 =8.271806125530277e-25
atan 66 =0.5880026035475675
atan 68 =$2
atan 69-84 !wrong-type-argument numberp $2
atom 0 !wrong-number-of-arguments #<subr atom> 0
atom 1 !wrong-number-of-arguments #<subr atom> 2
atom 2-20,24-29 =t
atom 21-23 =nil
autoload 0 !wrong-number-of-arguments #<subr autoload> 0
autoload 1 !wrong-number-of-arguments #<subr autoload> 1
autoload 2 !wrong-number-of-arguments #<subr autoload> 6
autoload 5,33 !wrong-type-argument symbolp 0
autoload 6-19,22-30,34-46,49-112 !wrong-type-argument symbolp $1
autoload-do-load 0 !wrong-number-of-arguments #<subr autoload-do-load> 0
autoload-do-load 1 !wrong-number-of-arguments #<subr autoload-do-load> 4
autoload-do-load 2,30 =nil
autoload-do-load 3,31 =t
autoload-do-load 4,32 =0
autoload-do-load 5-29,33-112 =$1
backtrace--frames-from-thread 0 !wrong-number-of-arguments #<subr backtrace--frames-from-thread> 0
backtrace--frames-from-thread 1 !wrong-number-of-arguments #<subr backtrace--frames-from-thread> 2
backtrace--frames-from-thread 2 !wrong-type-argument threadp nil
backtrace--frames-from-thread 3 !wrong-type-argument threadp t
backtrace--frames-from-thread 4 !wrong-type-argument threadp 0
backtrace--frames-from-thread 5-29 !wrong-type-argument threadp $1
backtrace--locals 0 !wrong-number-of-arguments #<subr backtrace--locals> 0
backtrace--locals 1 !wrong-number-of-arguments #<subr backtrace--locals> 3
backtrace--locals 2,30 !wrong-type-argument wholenump nil
backtrace--locals 3,31 !wrong-type-argument wholenump t
backtrace--locals 4,32 !wrong-type-argument wholenump -1
backtrace--locals 5,33 =nil
backtrace--locals 6,8-29,34,36-57 !wrong-type-argument wholenump $1
backtrace--locals 7,35,58-84 !error "Activation frame not found!"
backtrace-debug 0 !wrong-number-of-arguments #<subr backtrace-debug> 0
backtrace-debug 1 !wrong-number-of-arguments #<subr backtrace-debug> 1
backtrace-debug 2 !wrong-number-of-arguments #<subr backtrace-debug> 4
backtrace-debug 5,60 =0
backtrace-debug 6,8,85-112 =$1
backtrace-debug 7,9,34,36 !wrong-type-argument wholenump $1
backtrace-debug 33,35,61-84 =$2
backtrace-debug 58 =nil
backtrace-debug 59 =t
backtrace-eval 0 !wrong-number-of-arguments #<subr backtrace-eval> 0
backtrace-eval 1 !wrong-number-of-arguments #<subr backtrace-eval> 1
backtrace-eval 2 !wrong-number-of-arguments #<subr backtrace-eval> 4
backtrace-eval 3,58 !wrong-type-argument wholenump nil
backtrace-eval 4,59 !wrong-type-argument wholenump t
backtrace-eval 5,33 =0
backtrace-eval 6,34-46,48,52-57,60,85 =$1
backtrace-eval 7,9-15,20-21,26 !wrong-type-argument wholenump $1
backtrace-eval 8,62,86-112 !error "Activation frame not found!"
backtrace-eval 16-19,22-25,27-30,61,63-84 !wrong-type-argument wholenump $2
backtrace-eval 31 =nil
backtrace-eval 32 =t
backtrace-eval 47 !void-variable $1
backtrace-eval 49-50 !invalid-function $2
backtrace-frame--internal 0 !wrong-number-of-arguments #<subr backtrace-frame--internal> 0
backtrace-frame--internal 1 !wrong-number-of-arguments #<subr backtrace-frame--internal> 2
backtrace-frame--internal 2 !wrong-number-of-arguments #<subr backtrace-frame--internal> 4
backtrace-frame--internal 3,58 !wrong-type-argument wholenump nil
backtrace-frame--internal 4,59 !wrong-type-argument wholenump t
backtrace-frame--internal 5-6,8,31-57,60,62,86-111 =nil
backtrace-frame--internal 7,9-15,20-21,26 !wrong-type-argument wholenump $1
backtrace-frame--internal 16-19,22-25,27-30,61,63-84 !wrong-type-argument wholenump $2
backtrace-frame--internal 85 !invalid-function $1
backward-char 0,2,4-6 =nil
backward-char 1 !wrong-number-of-arguments #<subr backward-char> 2
backward-char 3 !wrong-type-argument fixnump t
backward-char 7 !beginning-of-buffer
backward-char 8 !end-of-buffer
backward-char 9-29 !wrong-type-argument fixnump $1
backward-prefix-chars 0 =nil
bare-symbol 0 !wrong-number-of-arguments #<subr bare-symbol> 0
bare-symbol 1 !wrong-number-of-arguments #<subr bare-symbol> 2
bare-symbol 2 =nil
bare-symbol 3 =t
bare-symbol 4 !wrong-type-argument (symbolp symbol-with-pos-p) 0
bare-symbol 5-18,21-29 !wrong-type-argument (symbolp symbol-with-pos-p) $1
bare-symbol 19-20 =$1
bare-symbol-p 2-3,19-20 =t
bare-symbol-p 4-18,21-29 =nil
barf-if-buffer-read-only 0,2,4-8 =nil
barf-if-buffer-read-only 3 !wrong-type-argument fixnump t
barf-if-buffer-read-only 9-29 !wrong-type-argument fixnump $1
base64-decode-region 3,31,58 !wrong-type-argument integer-or-marker-p nil
base64-decode-region 4,32,59 !wrong-type-argument integer-or-marker-p t
base64-decode-region 5 !args-out-of-range #<buffer rf-work> 0 0
base64-decode-region 6,85-112 =0
base64-decode-region 7-11 !args-out-of-range #<buffer rf-work> $1 $1
base64-decode-region 12-27,29-30,39-54,56-57 !wrong-type-argument integer-or-marker-p $1
base64-decode-region 33 !args-out-of-range #<buffer rf-work> 0 $2
base64-decode-region 34-38,61-65 !args-out-of-range #<buffer rf-work> $1 $2
base64-decode-region 60 !args-out-of-range #<buffer rf-work> $1 0
base64-decode-region 66-81,83-84 !wrong-type-argument integer-or-marker-p $2
base64-decode-string 0 !wrong-number-of-arguments #<subr base64-decode-string> 0
base64-decode-string 1 !wrong-number-of-arguments #<subr base64-decode-string> 4
base64-decode-string 2,30 !wrong-type-argument stringp nil
base64-decode-string 3,31 !wrong-type-argument stringp t
base64-decode-string 4,32 !wrong-type-argument stringp 0
base64-decode-string 5-13,19-29,33-41,47-112 !wrong-type-argument stringp $1
base64-decode-string 14,42 =$1
base64-decode-string 15,17-18,43,45-46 !error "Invalid base64 data"
base64-decode-string 16,44 ="i\246\232i\246\232i\246\232i\246\232i\246\232i\246\232i\246\232i\246\232i\246\232i\246\232i\246\232i\246\232i\246\232i\...[225002]
base64-encode-region 3,31,58 !wrong-type-argument integer-or-marker-p nil
base64-encode-region 4,32,59 !wrong-type-argument integer-or-marker-p t
base64-encode-region 5 !args-out-of-range #<buffer rf-work> 0 0
base64-encode-region 6,85-112 =0
base64-encode-region 7-11 !args-out-of-range #<buffer rf-work> $1 $1
base64-encode-region 12-27,29-30,39-54,56-57 !wrong-type-argument integer-or-marker-p $1
base64-encode-region 33 !args-out-of-range #<buffer rf-work> 0 $2
base64-encode-region 34-38,61-65 !args-out-of-range #<buffer rf-work> $1 $2
base64-encode-region 60 !args-out-of-range #<buffer rf-work> $1 0
base64-encode-region 66-81,83-84 !wrong-type-argument integer-or-marker-p $2
base64-encode-string 0 !wrong-number-of-arguments #<subr base64-encode-string> 0
base64-encode-string 1 !wrong-number-of-arguments #<subr base64-encode-string> 3
base64-encode-string 2,30 !wrong-type-argument stringp nil
base64-encode-string 3,31 !wrong-type-argument stringp t
base64-encode-string 4,32 !wrong-type-argument stringp 0
base64-encode-string 5-13,19-29,33-41,47-84 !wrong-type-argument stringp $1
base64-encode-string 14,42 =$1
base64-encode-string 15,43 ="YWJj"
base64-encode-string 16,44 ="YWFhYWFhYWFhYWFhYWFhYWFhYWFhYWFhYWFhYWFhYWFhYWFhYWFhYWFhYWFhYWFhYWFhYWFhYWFh\nYWFhYWFhYWFhYWFhYWFhYWFhYWFhYWFhYWFhYWFhY...[136846]
base64-encode-string 17,45 !error "Multibyte character in data for base64 encoding"
base64-encode-string 18,46 ="yP8A"
base64url-encode-region 3,31,58 !wrong-type-argument integer-or-marker-p nil
base64url-encode-region 4,32,59 !wrong-type-argument integer-or-marker-p t
base64url-encode-region 5 !args-out-of-range #<buffer rf-work> 0 0
base64url-encode-region 6,85-112 =0
base64url-encode-region 7-11 !args-out-of-range #<buffer rf-work> $1 $1
base64url-encode-region 12-27,29-30,39-54,56-57 !wrong-type-argument integer-or-marker-p $1
base64url-encode-region 33 !args-out-of-range #<buffer rf-work> 0 $2
base64url-encode-region 34-38,61-65 !args-out-of-range #<buffer rf-work> $1 $2
base64url-encode-region 60 !args-out-of-range #<buffer rf-work> $1 0
base64url-encode-region 66-81,83-84 !wrong-type-argument integer-or-marker-p $2
base64url-encode-string 0 !wrong-number-of-arguments #<subr base64url-encode-string> 0
base64url-encode-string 1 !wrong-number-of-arguments #<subr base64url-encode-string> 3
base64url-encode-string 2,30 !wrong-type-argument stringp nil
base64url-encode-string 3,31 !wrong-type-argument stringp t
base64url-encode-string 4,32 !wrong-type-argument stringp 0
base64url-encode-string 5-13,19-29,33-41,47-84 !wrong-type-argument stringp $1
base64url-encode-string 14,42 =$1
base64url-encode-string 15,43 ="YWJj"
base64url-encode-string 16,44 ="YWFhYWFhYWFhYWFhYWFhYWFhYWFhYWFhYWFhYWFhYWFhYWFhYWFhYWFhYWFhYWFhYWFhYWFhYWFhYWFhYWFhYWFhYWFhYWFhYWFhYWFhYWFhYWFhYWFhYWF...[133338]
base64url-encode-string 17,45 !error "Multibyte character in data for base64 encoding"
base64url-encode-string 18,46 ="yP8A"
beginning-of-line 0,2,4-8 =nil
bidi-find-overridden-directionality 3 !wrong-type-argument integer-or-marker-p nil
bidi-find-overridden-directionality 15-17,19,85,96-100 =nil
bidi-find-overridden-directionality 18 !wrong-type-argument integerp $1
bidi-resolved-levels 0,2,4-8 =nil
bidi-resolved-levels 3 !wrong-type-argument fixnump t
bidi-resolved-levels 9-29 !wrong-type-argument fixnump $1
bobp 0 =nil
bobp 1 !wrong-number-of-arguments #<subr bobp> 1
bolp 0 =nil
bolp 1 !wrong-number-of-arguments #<subr bolp> 1
bool-vector 0 =#&0""
bool-vector 1 =#&1"\0"
bool-vector 2-28 =#&1"\1"
bool-vector 29 =#&2"\0"
bool-vector 30-56 =#&2"\1"
bool-vector 57-83 =#&2"\2"
bool-vector 84 =#&3"\0"
bool-vector 85-111 =#&3"\4"
bool-vector-count-consecutive 0 !wrong-number-of-arguments #<subr bool-vector-count-consecutive> 0
bool-vector-count-consecutive 1 !wrong-number-of-arguments #<subr bool-vector-count-consecutive> 2
bool-vector-count-consecutive 2 !wrong-number-of-arguments #<subr bool-vector-count-consecutive> 4
bool-vector-count-consecutive 3,31 !wrong-type-argument bool-vector-p nil
bool-vector-count-consecutive 4,32 !wrong-type-argument bool-vector-p t
bool-vector-count-consecutive 5,33 !wrong-type-argument bool-vector-p 0
bool-vector-count-consecutive 6-30,34-111 !wrong-type-argument bool-vector-p $1
bool-vector-count-population 0 !wrong-number-of-arguments #<subr bool-vector-count-population> 0
bool-vector-count-population 1 !wrong-number-of-arguments #<subr bool-vector-count-population> 2
bool-vector-count-population 2 !wrong-type-argument bool-vector-p nil
bool-vector-count-population 3 !wrong-type-argument bool-vector-p t
bool-vector-count-population 4 !wrong-type-argument bool-vector-p 0
bool-vector-count-population 5-29 !wrong-type-argument bool-vector-p $1
bool-vector-exclusive-or 0 !wrong-number-of-arguments #<subr bool-vector-exclusive-or> 0
bool-vector-exclusive-or 1 !wrong-number-of-arguments #<subr bool-vector-exclusive-or> 1
bool-vector-exclusive-or 2 !wrong-number-of-arguments #<subr bool-vector-exclusive-or> 4
bool-vector-exclusive-or 3,31 !wrong-type-argument bool-vector-p nil
bool-vector-exclusive-or 4,32 !wrong-type-argument bool-vector-p t
bool-vector-exclusive-or 5,33 !wrong-type-argument bool-vector-p 0
bool-vector-exclusive-or 6-30,34-112 !wrong-type-argument bool-vector-p $1
bool-vector-intersection 0 !wrong-number-of-arguments #<subr bool-vector-intersection> 0
bool-vector-intersection 1 !wrong-number-of-arguments #<subr bool-vector-intersection> 1
bool-vector-intersection 2 !wrong-number-of-arguments #<subr bool-vector-intersection> 4
bool-vector-intersection 3,31 !wrong-type-argument bool-vector-p nil
bool-vector-intersection 4,32 !wrong-type-argument bool-vector-p t
bool-vector-intersection 5,33 !wrong-type-argument bool-vector-p 0
bool-vector-intersection 6-30,34-112 !wrong-type-argument bool-vector-p $1
bool-vector-not 0 !wrong-number-of-arguments #<subr bool-vector-not> 0
bool-vector-not 1 !wrong-number-of-arguments #<subr bool-vector-not> 3
bool-vector-not 2,30 !wrong-type-argument bool-vector-p nil
bool-vector-not 3,31 !wrong-type-argument bool-vector-p t
bool-vector-not 4,32 !wrong-type-argument bool-vector-p 0
bool-vector-not 5-29,33-84 !wrong-type-argument bool-vector-p $1
bool-vector-p 0 !wrong-number-of-arguments #<subr bool-vector-p> 0
bool-vector-p 1 !wrong-number-of-arguments #<subr bool-vector-p> 2
bool-vector-p 2-29 =nil
bool-vector-set-difference 0 !wrong-number-of-arguments #<subr bool-vector-set-difference> 0
bool-vector-set-difference 1 !wrong-number-of-arguments #<subr bool-vector-set-difference> 1
bool-vector-set-difference 2 !wrong-number-of-arguments #<subr bool-vector-set-difference> 4
bool-vector-set-difference 3,31 !wrong-type-argument bool-vector-p nil
bool-vector-set-difference 4,32 !wrong-type-argument bool-vector-p t
bool-vector-set-difference 5,33 !wrong-type-argument bool-vector-p 0
bool-vector-set-difference 6-30,34-112 !wrong-type-argument bool-vector-p $1
bool-vector-subsetp 0 !wrong-number-of-arguments #<subr bool-vector-subsetp> 0
bool-vector-subsetp 1 !wrong-number-of-arguments #<subr bool-vector-subsetp> 1
bool-vector-subsetp 2 !wrong-number-of-arguments #<subr bool-vector-subsetp> 3
bool-vector-subsetp 3,31 !wrong-type-argument bool-vector-p nil
bool-vector-subsetp 4,32 !wrong-type-argument bool-vector-p t
bool-vector-subsetp 5,33 !wrong-type-argument bool-vector-p 0
bool-vector-subsetp 6-30,34-84 !wrong-type-argument bool-vector-p $1
bool-vector-union 0 !wrong-number-of-arguments #<subr bool-vector-union> 0
bool-vector-union 1 !wrong-number-of-arguments #<subr bool-vector-union> 1
bool-vector-union 2 !wrong-number-of-arguments #<subr bool-vector-union> 4
bool-vector-union 3,31 !wrong-type-argument bool-vector-p nil
bool-vector-union 4,32 !wrong-type-argument bool-vector-p t
bool-vector-union 5,33 !wrong-type-argument bool-vector-p 0
bool-vector-union 6-30,34-112 !wrong-type-argument bool-vector-p $1
boundp 0 !wrong-number-of-arguments #<subr boundp> 0
boundp 1 !wrong-number-of-arguments #<subr boundp> 2
boundp 2-3,20 =t
boundp 4 !wrong-type-argument symbolp 0
boundp 5-18,21-29 !wrong-type-argument symbolp $1
boundp 19 =nil
buffer-base-buffer 0,2,26 =nil
buffer-base-buffer 3 !wrong-type-argument bufferp t
buffer-base-buffer 4 !wrong-type-argument bufferp 0
buffer-base-buffer 5-25,27-29 !wrong-type-argument bufferp $1
buffer-chars-modified-tick 0 =42389
buffer-chars-modified-tick 2 =42397
buffer-chars-modified-tick 3 !wrong-type-argument bufferp t
buffer-chars-modified-tick 4 !wrong-type-argument bufferp 0
buffer-chars-modified-tick 5-25,27-29 !wrong-type-argument bufferp $1
buffer-chars-modified-tick 26 =1
buffer-enable-undo 0,2,26 =nil
buffer-enable-undo 3 !wrong-type-argument stringp t
buffer-enable-undo 4 !wrong-type-argument stringp 0
buffer-enable-undo 5-13,19-25,27-29 !wrong-type-argument stringp $1
buffer-enable-undo 14 !error "No buffer named "
buffer-enable-undo 15 !error "No buffer named abc"
buffer-enable-undo 16 !error "No buffer named aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa...[100018]
buffer-enable-undo 17 !error "No buffer named \x65e5\x672c\x8a9e\x00e9"
buffer-file-name 0,2,26 =nil
buffer-file-name 3 !wrong-type-argument bufferp t
buffer-file-name 4 !wrong-type-argument bufferp 0
buffer-file-name 5-25,27-29 !wrong-type-argument bufferp $1
buffer-hash 0,2 =string
buffer-last-name 0,2 ="rf-work"
buffer-last-name 3 !wrong-type-argument bufferp t
buffer-last-name 4 !wrong-type-argument bufferp 0
buffer-last-name 5-25,27-29 !wrong-type-argument bufferp $1
buffer-line-statistics 0,2 =(2 7 6.0)
buffer-line-statistics 3 !wrong-type-argument stringp t
buffer-line-statistics 4 !wrong-type-argument stringp 0
buffer-line-statistics 5-13,19-25,27-29 !wrong-type-argument stringp $1
