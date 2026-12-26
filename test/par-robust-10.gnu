move-point-visually 2 !wrong-type-argument fixnump nil
move-point-visually 3 !wrong-type-argument fixnump t
move-point-visually 4-8 !args-out-of-range 3 3
move-point-visually 9-29 !wrong-type-argument fixnump $1
move-to-column 2,30 !wrong-type-argument wholenump nil
move-to-column 3,31 !wrong-type-argument wholenump t
move-to-column 4,32 =0
move-to-column 5,33,58-84 =$1
move-to-column 6,8,10-29,34,36,38-57 !wrong-type-argument wholenump $1
move-to-column 7,35 =7
multibyte-char-to-unibyte 2 !wrong-type-argument characterp nil
multibyte-char-to-unibyte 3 !wrong-type-argument characterp t
multibyte-char-to-unibyte 4 =0
multibyte-char-to-unibyte 5 =$1
multibyte-char-to-unibyte 6-29 !wrong-type-argument characterp $1
multibyte-string-p 0 !wrong-number-of-arguments #<subr multibyte-string-p> 0
multibyte-string-p 1 !wrong-number-of-arguments #<subr multibyte-string-p> 2
multibyte-string-p 2-16,18-29 =nil
multibyte-string-p 17 =t
mutex-lock 2 !wrong-type-argument mutexp nil
mutex-lock 3 !wrong-type-argument mutexp t
mutex-lock 4 !wrong-type-argument mutexp 0
mutex-lock 5-29 !wrong-type-argument mutexp $1
mutex-name 2 !wrong-type-argument mutexp nil
mutex-name 3 !wrong-type-argument mutexp t
mutex-name 4 !wrong-type-argument mutexp 0
mutex-name 5-29 !wrong-type-argument mutexp $1
mutex-unlock 2 !wrong-type-argument mutexp nil
mutex-unlock 3 !wrong-type-argument mutexp t
mutex-unlock 4 !wrong-type-argument mutexp 0
mutex-unlock 5-29 !wrong-type-argument mutexp $1
mutexp 2-29 =nil
narrow-to-region 0 !wrong-number-of-arguments #<subr narrow-to-region> 0
narrow-to-region 1 !wrong-number-of-arguments #<subr narrow-to-region> 1
narrow-to-region 2 !wrong-number-of-arguments #<subr narrow-to-region> 3
narrow-to-region 3,31,58 !wrong-type-argument integer-or-marker-p nil
narrow-to-region 4,32,59 !wrong-type-argument integer-or-marker-p t
narrow-to-region 5 !args-out-of-range 0 0
narrow-to-region 6 =nil
narrow-to-region 7-11 !args-out-of-range $1 $1
narrow-to-region 12-27,29-30,39-54,56-57 !wrong-type-argument integer-or-marker-p $1
narrow-to-region 28,55,82 !error "Marker does not point anywhere"
narrow-to-region 33 !args-out-of-range 0 $2
narrow-to-region 34-38,61-65 !args-out-of-range $1 $2
narrow-to-region 60 !args-out-of-range $1 0
narrow-to-region 66-81,83-84 !wrong-type-argument integer-or-marker-p $2
native-comp-available-p 1 !wrong-number-of-arguments #<subr native-comp-available-p> 1
native-comp-function-p 0 !wrong-number-of-arguments #<subr native-comp-function-p> 0
native-comp-function-p 1 !wrong-number-of-arguments #<subr native-comp-function-p> 2
native-comp-function-p 2-29 =nil
natnump 0 !wrong-number-of-arguments #<subr natnump> 0
natnump 1 !wrong-number-of-arguments #<subr natnump> 2
natnump 2-3,6,8,10-29 =nil
natnump 4-5,7,9 =t
nconc 0-1,29,84 =nil
nconc 2,57,85 =t
nconc 3,58,86 =0
nconc 4-28,48,50 =$1
nconc 30 !wrong-type-argument consp t
nconc 31 !wrong-type-argument consp 0
nconc 32-47,51-56 !wrong-type-argument consp $1
nconc 49 !circular-list #1=(3 1 2 . #1#)
nconc 59-83 =$2
nconc 87-111 =$3
network-interface-info 2 !wrong-type-argument stringp nil
network-interface-info 3 !wrong-type-argument stringp t
network-interface-info 4 !wrong-type-argument stringp 0
network-interface-info 5-13,19-29 !wrong-type-argument stringp $1
network-interface-info 14-15,17-18 =nil
network-interface-list 0,2-57 =nil
network-lookup-address-info 2,30 !wrong-type-argument stringp nil
network-lookup-address-info 3,31 !wrong-type-argument stringp t
network-lookup-address-info 4,32 !wrong-type-argument stringp 0
network-lookup-address-info 5-13,19-29,33-41,47-112 !wrong-type-argument stringp $1
network-lookup-address-info 14-16,18,42-44,46 =nil
newline-cache-check 3 !wrong-type-argument bufferp t
newline-cache-check 4 !wrong-type-argument bufferp 0
newline-cache-check 5-25,27-29 !wrong-type-argument bufferp $1
newline-cache-check 26 =nil
next-char-property-change 2,30 !wrong-type-argument integer-or-marker-p nil
next-char-property-change 3,31,58 !wrong-type-argument integer-or-marker-p t
next-char-property-change 4,32 !args-out-of-range 0 0
next-char-property-change 5,33,62,64 =15
next-char-property-change 6-10,34-38 !args-out-of-range $1 $1
next-char-property-change 11-26,28-29,39-54,56-57 !wrong-type-argument integer-or-marker-p $1
next-char-property-change 27,55,82 !error "Marker does not point anywhere"
next-char-property-change 59 =0
next-char-property-change 60 =$1
next-char-property-change 61,63 =$2
next-char-property-change 66-81,83-84 !wrong-type-argument integer-or-marker-p $2
next-frame 3,31 !wrong-type-argument frame-live-p t
next-frame 4,32 !wrong-type-argument frame-live-p 0
next-frame 5-29,33-57 !wrong-type-argument frame-live-p $1
next-overlay-change 0 !wrong-number-of-arguments #<subr next-overlay-change> 0
next-overlay-change 1 !wrong-number-of-arguments #<subr next-overlay-change> 2
next-overlay-change 2 !wrong-type-argument integer-or-marker-p nil
next-overlay-change 3 !wrong-type-argument integer-or-marker-p t
next-overlay-change 4-10 =15
next-overlay-change 11-26,28-29 !wrong-type-argument integer-or-marker-p $1
next-overlay-change 27 !error "Marker does not point anywhere"
next-property-change 0 !wrong-number-of-arguments #<subr next-property-change> 0
next-property-change 1 !wrong-number-of-arguments #<subr next-property-change> 4
next-property-change 2,30 !wrong-type-argument integer-or-marker-p nil
next-property-change 3,31 !wrong-type-argument integer-or-marker-p t
next-property-change 4,32 !args-out-of-range 0 0
next-property-change 5,33,70-73,81,85 =nil
next-property-change 6-10,34-38,69 !args-out-of-range $1 $1
next-property-change 11-26,28-29,39-54,56-57 !wrong-type-argument integer-or-marker-p $1
next-property-change 27,55,110 !error "Marker does not point anywhere"
next-property-change 58 !wrong-type-argument buffer-or-string-p t
next-property-change 59 !wrong-type-argument buffer-or-string-p 0
next-property-change 60 !wrong-type-argument buffer-or-string-p $1
next-property-change 61-68,74-80,82-84 !wrong-type-argument buffer-or-string-p $2
next-property-change 86 =15
next-property-change 87 =0
next-property-change 88 =$1
next-property-change 89-91 =$3
next-property-change 94-109,111-112 !wrong-type-argument integer-or-marker-p $3
next-read-file-uses-dialog-p 0 =nil
next-single-char-property-change 0 !wrong-number-of-arguments #<subr next-single-char-property-change> 0
next-single-char-property-change 1 !wrong-number-of-arguments #<subr next-single-char-property-change> 1
next-single-char-property-change 2 !wrong-number-of-arguments #<subr next-single-char-property-change> 5
next-single-char-property-change 3,31 !wrong-type-argument integer-or-marker-p nil
next-single-char-property-change 4,32 !wrong-type-argument integer-or-marker-p t
next-single-char-property-change 5,33 !args-out-of-range 0
next-single-char-property-change 6,58-85 =15
next-single-char-property-change 7-9,34-36 !args-out-of-range $1
next-single-char-property-change 12-27,29-30,39-54,56-57 !wrong-type-argument integer-or-marker-p $1
next-single-char-property-change 28,55 !error "Marker does not point anywhere"
next-single-char-property-change 86 !wrong-type-argument bufferp t
next-single-char-property-change 87 !wrong-type-argument bufferp 0
next-single-char-property-change 88 !wrong-type-argument bufferp $1
next-single-char-property-change 89-96,102-108,110-112 !wrong-type-argument bufferp $3
next-single-char-property-change 97 !args-out-of-range $1 $1
next-single-char-property-change 98,101 =3
next-single-char-property-change 99 =100000
next-single-char-property-change 100 =4
next-single-char-property-change 109 !error "Selecting deleted buffer"
next-single-property-change 0 !wrong-number-of-arguments #<subr next-single-property-change> 0
next-single-property-change 1 !wrong-number-of-arguments #<subr next-single-property-change> 1
next-single-property-change 2 !wrong-number-of-arguments #<subr next-single-property-change> 5
next-single-property-change 3,31 !wrong-type-argument integer-or-marker-p nil
next-single-property-change 4,32 !wrong-type-argument integer-or-marker-p t
next-single-property-change 5,33 !args-out-of-range 0 0
next-single-property-change 6,58-85,98-101,109 =nil
next-single-property-change 7-11,34-38,97 !args-out-of-range $1 $1
next-single-property-change 12-27,29-30,39-54,56-57 !wrong-type-argument integer-or-marker-p $1
next-single-property-change 28,55 !error "Marker does not point anywhere"
next-single-property-change 86 !wrong-type-argument buffer-or-string-p t
next-single-property-change 87 !wrong-type-argument buffer-or-string-p 0
next-single-property-change 88 !wrong-type-argument buffer-or-string-p $1
next-single-property-change 89-96,102-108,110-112 !wrong-type-argument buffer-or-string-p $3
next-window 3,31 !wrong-type-argument window-live-p t
next-window 4,32 !wrong-type-argument window-live-p 0
next-window 5-29,33-57 !wrong-type-argument window-live-p $1
ngettext 0 !wrong-number-of-arguments #<subr ngettext> 0
ngettext 1 !wrong-number-of-arguments #<subr ngettext> 2
ngettext 2 !wrong-number-of-arguments #<subr ngettext> 4
ngettext 3,31 !wrong-type-argument stringp nil
ngettext 4,32 !wrong-type-argument stringp t
ngettext 5,33 !wrong-type-argument stringp 0
ngettext 6-14,20-30,34-41,47-111 !wrong-type-argument stringp $1
ngettext 15 !wrong-type-argument integerp $1
ngettext 16-19 !wrong-type-argument integerp $3
ngettext 42-46 !wrong-type-argument stringp $2
nlistp 0 !wrong-number-of-arguments #<subr nlistp> 0
nlistp 1 !wrong-number-of-arguments #<subr nlistp> 2
nlistp 2,21-23 =nil
nlistp 3-20,24-29 =t
nreverse 0 !wrong-number-of-arguments #<subr nreverse> 0
nreverse 1 !wrong-number-of-arguments #<subr nreverse> 2
nreverse 2 =nil
nreverse 3 !wrong-type-argument arrayp t
nreverse 4 !wrong-type-argument arrayp 0
nreverse 5-13,19-20,26-29 !wrong-type-argument arrayp $1
nreverse 14,24-25 =$1
nreverse 15 ="cba"
nreverse 16 ="aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa...[100002]
nreverse 17 ="\x00e9\x8a9e\x672c\x65e5"
nreverse 18 ="\0\377\310"
nreverse 21 =(3 2 1)
nreverse 22 !circular-list $1
nreverse 23 !wrong-type-argument listp $1
ntake 0 !wrong-number-of-arguments #<subr ntake> 0
ntake 1 !wrong-number-of-arguments #<subr ntake> 1
ntake 2 !wrong-number-of-arguments #<subr ntake> 3
ntake 3,31 !wrong-type-argument integerp nil
ntake 4,32 !wrong-type-argument integerp t
ntake 5,7,9,11,33-34,36,38,58 =nil
ntake 6,8,10 !wrong-type-argument listp $1
ntake 12-30,39-57 !wrong-type-argument integerp $1
ntake 35,37,61-75,79-84 !wrong-type-argument listp $2
ntake 59 !wrong-type-argument listp t
ntake 60 !wrong-type-argument listp 0
nth 0 !wrong-number-of-arguments #<subr nth> 0
nth 1 !wrong-number-of-arguments #<subr nth> 1
nth 2 !wrong-number-of-arguments #<subr nth> 3
nth 3,31 !wrong-type-argument integerp nil
nth 4,32 !wrong-type-argument integerp t
nth 5,60 !wrong-type-argument listp 0
nth 6-11 !wrong-type-argument listp $1
nth 12-30,39-57 !wrong-type-argument integerp $1
nth 33-38,61-75,79-84 !wrong-type-argument listp $2
nth 58 =nil
nth 59 !wrong-type-argument listp t
nth 76-77 =2
nth 78 !wrong-type-argument listp 2
nthcdr 0 !wrong-number-of-arguments #<subr nthcdr> 0
nthcdr 1 !wrong-number-of-arguments #<subr nthcdr> 1
nthcdr 2 !wrong-number-of-arguments #<subr nthcdr> 3
nthcdr 3,31 !wrong-type-argument integerp nil
nthcdr 4,32 !wrong-type-argument integerp t
nthcdr 5 =0
nthcdr 6,8,10 !wrong-type-argument listp $1
nthcdr 7,9,11 =$1
nthcdr 12-30,39-57 !wrong-type-argument integerp $1
nthcdr 33-34,36,38 =$2
nthcdr 35,37,61-75,79-84 !wrong-type-argument listp $2
nthcdr 58 =nil
nthcdr 59 !wrong-type-argument listp t
nthcdr 60 !wrong-type-argument listp 0
nthcdr 76 =(2 3)
nthcdr 77 =#1=(2 3 1 . #1#)
nthcdr 78 =2
null 0 !wrong-number-of-arguments #<subr null> 0
null 1 !wrong-number-of-arguments #<subr null> 2
null 2 =t
null 3-29 =nil
num-processors 0,2-29 =integer
num-processors 1 !wrong-number-of-arguments #<subr num-processors> 2
number-or-marker-p 2-3,14-26,28-29 =nil
number-or-marker-p 4-13,27 =t
number-to-string 0 !wrong-number-of-arguments #<subr number-to-string> 0
number-to-string 1 !wrong-number-of-arguments #<subr number-to-string> 2
number-to-string 2 !wrong-type-argument numberp nil
number-to-string 3 !wrong-type-argument numberp t
number-to-string 4 ="0"
number-to-string 5 ="1"
number-to-string 6 ="-1"
number-to-string 7 ="2305843009213693951"
number-to-string 8 ="-2305843009213693952"
number-to-string 9 ="1208925819614629174706176"
number-to-string 10 ="-1208925819614629174706176"
number-to-string 11 ="1.5"
number-to-string 12 ="1.0e+INF"
number-to-string 13 ="0.0e+NaN"
number-to-string 14-29 !wrong-type-argument numberp $1
numberp 0 !wrong-number-of-arguments #<subr numberp> 0
numberp 1 !wrong-number-of-arguments #<subr numberp> 2
numberp 2-3,14-29 =nil
numberp 4-13 =t
obarray-clear 2 !wrong-type-argument obarrayp nil
obarray-clear 3 !wrong-type-argument obarrayp t
obarray-clear 4 !wrong-type-argument obarrayp 0
obarray-clear 5-29 !wrong-type-argument obarrayp $1
obarray-make 3 !wrong-type-argument wholenump t
obarray-make 6,8,10-29 !wrong-type-argument wholenump $1
obarray-make 7 !args-out-of-range . $1
obarrayp 2-29 =nil
object-intervals 2 !wrong-type-argument buffer-or-string-p nil
object-intervals 3 !wrong-type-argument buffer-or-string-p t
object-intervals 4 !wrong-type-argument buffer-or-string-p 0
object-intervals 5-13,19-25,27-29 !wrong-type-argument buffer-or-string-p $1
object-intervals 14-18,26 =nil
open-dribble-file 2 =nil
open-dribble-file 3 !wrong-type-argument stringp t
open-dribble-file 4 !wrong-type-argument stringp 0
open-dribble-file 5-13,19-29 !wrong-type-argument stringp $1
open-dribble-file 14 !file-error "Opening dribble" "Is a directory" "/nonexistent-rf"
open-dribble-file 15 !file-error "Opening dribble" "Is a directory" "/nonexistent-rf/abc"
open-dribble-file 16 !file-error "Opening dribble" "File name too long" "/nonexistent-rf/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa...[100018]
open-dribble-file 17 !file-error "Opening dribble" "Is a directory" "/nonexistent-rf/\x65e5\x672c\x8a9e\x00e9"
open-dribble-file 18 !wrong-type-argument filenamep $1
open-font 2,30 !wrong-type-argument font-entity nil
open-font 3,31 !wrong-type-argument font-entity t
open-font 4,32 !wrong-type-argument font-entity 0
open-font 5-29,33-85 !wrong-type-argument font-entity $1
optimize-char-table 0 !wrong-number-of-arguments #<subr optimize-char-table> 0
optimize-char-table 1 !wrong-number-of-arguments #<subr optimize-char-table> 3
optimize-char-table 2,30 !wrong-type-argument char-table-p nil
optimize-char-table 3,31 !wrong-type-argument char-table-p t
optimize-char-table 4,32 !wrong-type-argument char-table-p 0
optimize-char-table 5-29,33-84 !wrong-type-argument char-table-p $1
other-buffer 0,2-57,85 =#<buffer *Messages*>
other-buffer 1 !wrong-number-of-arguments #<subr other-buffer> 4
other-buffer 58-84 =#<buffer *scratch*>
other-window-for-scrolling 0 !error "There is no other window"
overlay-buffer 0 !wrong-number-of-arguments #<subr overlay-buffer> 0
overlay-buffer 1 !wrong-number-of-arguments #<subr overlay-buffer> 2
overlay-buffer 2 !wrong-type-argument overlayp nil
overlay-buffer 3 !wrong-type-argument overlayp t
overlay-buffer 4 !wrong-type-argument overlayp 0
overlay-buffer 5-29 !wrong-type-argument overlayp $1
overlay-end 0 !wrong-number-of-arguments #<subr overlay-end> 0
overlay-end 1 !wrong-number-of-arguments #<subr overlay-end> 2
overlay-end 2 !wrong-type-argument overlayp nil
overlay-end 3 !wrong-type-argument overlayp t
overlay-end 4 !wrong-type-argument overlayp 0
overlay-end 5-29 !wrong-type-argument overlayp $1
overlay-get 0 !wrong-number-of-arguments #<subr overlay-get> 0
overlay-get 1 !wrong-number-of-arguments #<subr overlay-get> 1
overlay-get 2 !wrong-number-of-arguments #<subr overlay-get> 3
overlay-get 3,31 !wrong-type-argument overlayp nil
overlay-get 4,32 !wrong-type-argument overlayp t
overlay-get 5,33 !wrong-type-argument overlayp 0
overlay-get 6-30,34-84 !wrong-type-argument overlayp $1
overlay-lists 0 =(nil)
overlay-lists 1 !wrong-number-of-arguments #<subr overlay-lists> 1
overlay-properties 0 !wrong-number-of-arguments #<subr overlay-properties> 0
overlay-properties 1 !wrong-number-of-arguments #<subr overlay-properties> 2
overlay-properties 2 !wrong-type-argument overlayp nil
overlay-properties 3 !wrong-type-argument overlayp t
overlay-properties 4 !wrong-type-argument overlayp 0
overlay-properties 5-29 !wrong-type-argument overlayp $1
overlay-put 0 !wrong-number-of-arguments #<subr overlay-put> 0
overlay-put 1 !wrong-number-of-arguments #<subr overlay-put> 2
overlay-put 2 !wrong-number-of-arguments #<subr overlay-put> 4
overlay-put 3,31 !wrong-type-argument overlayp nil
overlay-put 4,32 !wrong-type-argument overlayp t
overlay-put 5,33 !wrong-type-argument overlayp 0
overlay-put 6-30,34-111 !wrong-type-argument overlayp $1
overlay-recenter 0 !wrong-number-of-arguments #<subr overlay-recenter> 0
overlay-recenter 1 !wrong-number-of-arguments #<subr overlay-recenter> 2
overlay-recenter 2 !wrong-type-argument integer-or-marker-p nil
overlay-recenter 3 !wrong-type-argument integer-or-marker-p t
overlay-recenter 4-10 =nil
overlay-recenter 11-26,28-29 !wrong-type-argument integer-or-marker-p $1
overlay-recenter 27 !error "Marker does not point anywhere"
overlay-start 0 !wrong-number-of-arguments #<subr overlay-start> 0
overlay-start 1 !wrong-number-of-arguments #<subr overlay-start> 2
overlay-start 2 !wrong-type-argument overlayp nil
overlay-start 3 !wrong-type-argument overlayp t
overlay-start 4 !wrong-type-argument overlayp 0
overlay-start 5-29 !wrong-type-argument overlayp $1
overlayp 0 !wrong-number-of-arguments #<subr overlayp> 0
overlayp 1 !wrong-number-of-arguments #<subr overlayp> 2
overlayp 2-29 =nil
overlays-at 0 !wrong-number-of-arguments #<subr overlays-at> 0
overlays-at 1 !wrong-number-of-arguments #<subr overlays-at> 3
overlays-at 2,30 !wrong-type-argument integer-or-marker-p nil
overlays-at 3,31 !wrong-type-argument integer-or-marker-p t
overlays-at 4-10,32-38,58-84 =nil
overlays-at 11-26,28-29,39-54,56-57 !wrong-type-argument integer-or-marker-p $1
overlays-at 27,55 !error "Marker does not point anywhere"
overlays-in 0 !wrong-number-of-arguments #<subr overlays-in> 0
overlays-in 1 !wrong-number-of-arguments #<subr overlays-in> 1
overlays-in 2 !wrong-number-of-arguments #<subr overlays-in> 3
overlays-in 3,31,58 !wrong-type-argument integer-or-marker-p nil
overlays-in 4,32,59 !wrong-type-argument integer-or-marker-p t
overlays-in 5-11,33-38,60-65 =nil
overlays-in 12-27,29-30,39-54,56-57 !wrong-type-argument integer-or-marker-p $1
overlays-in 28,55,82 !error "Marker does not point anywhere"
overlays-in 66-81,83-84 !wrong-type-argument integer-or-marker-p $2
parse-partial-sexp 3,31,58 !wrong-type-argument integer-or-marker-p nil
parse-partial-sexp 4,32,59 !wrong-type-argument integer-or-marker-p t
parse-partial-sexp 5 !args-out-of-range #<buffer rf-work> 0 0
parse-partial-sexp 6,85,87-91 =(0 nil nil nil nil nil 0 nil ...)
parse-partial-sexp 7-11 !args-out-of-range #<buffer rf-work> $1 $1
parse-partial-sexp 12-15,20-21,26,39-54,56-57 !wrong-type-argument integer-or-marker-p $1
parse-partial-sexp 33 !args-out-of-range #<buffer rf-work> 0 $2
parse-partial-sexp 34,36,38,62,64 !args-out-of-range #<buffer rf-work> $1 $2
parse-partial-sexp 66-81,83-84 !wrong-type-argument integer-or-marker-p $2
parse-partial-sexp 86 !wrong-type-argument fixnump t
parse-partial-sexp 94-112 !wrong-type-argument fixnump $3
plist-get 0 !wrong-number-of-arguments #<subr plist-get> 0
plist-get 1 !wrong-number-of-arguments #<subr plist-get> 1
plist-get 2 !wrong-number-of-arguments #<subr plist-get> 4
plist-get 3-48,51-112 =nil
plist-get 49-50 =2
plist-member 0 !wrong-number-of-arguments #<subr plist-member> 0
plist-member 1 !wrong-number-of-arguments #<subr plist-member> 1
plist-member 2 !wrong-number-of-arguments #<subr plist-member> 4
plist-member 3,22,31 =nil
plist-member 4,32 !wrong-type-argument plistp t
plist-member 5,33 !wrong-type-argument plistp 0
plist-member 6-21,24-30,34-48,52-112 !wrong-type-argument plistp $1
plist-member 49-51 =$1
plist-put 0 !wrong-number-of-arguments #<subr plist-put> 0
plist-put 1 !wrong-number-of-arguments #<subr plist-put> 2
plist-put 2 !wrong-number-of-arguments #<subr plist-put> 5
plist-put 3 =(nil nil)
plist-put 4,32 !wrong-type-argument plistp t
plist-put 5,33 !wrong-type-argument plistp 0
plist-put 6-22,24-30,34-48,51-111 !wrong-type-argument plistp $1
plist-put 23 !circular-list #1=(2 3 1 . #1#)
plist-put 31 =(1 1)
plist-put 49-50 =$1
point 0 =3
point 1 !wrong-number-of-arguments #<subr point> 1
point-marker 0 =#<marker at 3 in rf-work>
point-marker 1 !wrong-number-of-arguments #<subr point-marker> 1
point-max 0 =15
point-max 1 !wrong-number-of-arguments #<subr point-max> 1
point-max-marker 0 =#<marker at 15 in rf-work>
point-max-marker 1 !wrong-number-of-arguments #<subr point-max-marker> 1
point-min 0 =1
point-min 1 !wrong-number-of-arguments #<subr point-min> 1
point-min-marker 0 =#<marker at 1 in rf-work>
point-min-marker 1 !wrong-number-of-arguments #<subr point-min-marker> 1
pos-bol 0,2,4,6,8,10 =1
pos-bol 1 !wrong-number-of-arguments #<subr pos-bol> 2
pos-bol 3 !wrong-type-argument integerp t
pos-bol 5 =$1
pos-bol 7,9 =15
pos-bol 11-29 !wrong-type-argument integerp $1
pos-eol 0,2,5 =8
pos-eol 1 !wrong-number-of-arguments #<subr pos-eol> 2
pos-eol 3 !wrong-type-argument integerp t
pos-eol 4,6,8,10 =1
pos-eol 7,9 =15
pos-eol 11-29 !wrong-type-argument integerp $1
pos-visible-in-window-p 0,2-10,30-38,85-112 =nil
pos-visible-in-window-p 11-26,28-29,39-54,56-57 !wrong-type-argument integer-or-marker-p $1
pos-visible-in-window-p 58 !wrong-type-argument window-live-p t
pos-visible-in-window-p 59 !wrong-type-argument window-live-p 0
pos-visible-in-window-p 60-84 !wrong-type-argument window-live-p $2
position-bytes 2 !wrong-type-argument integer-or-marker-p nil
position-bytes 3 !wrong-type-argument integer-or-marker-p t
position-bytes 4,6-10 =nil
position-bytes 5 =$1
position-bytes 11-26,28-29 !wrong-type-argument integer-or-marker-p $1
position-bytes 27 !error "Marker does not point anywhere"
position-symbol 0 !wrong-number-of-arguments #<subr position-symbol> 0
position-symbol 1 !wrong-number-of-arguments #<subr position-symbol> 1
position-symbol 2 !wrong-number-of-arguments #<subr position-symbol> 3
position-symbol 3 !wrong-type-argument fixnum-or-symbol-with-pos-p nil
position-symbol 4 !wrong-type-argument fixnum-or-symbol-with-pos-p t
position-symbol 5,33 !wrong-type-argument (symbolp symbol-with-pos-p) 0
position-symbol 6-19,22-30,34-46,49-84 !wrong-type-argument (symbolp symbol-with-pos-p) $1
position-symbol 20-21 !wrong-type-argument fixnum-or-symbol-with-pos-p $1
position-symbol 31 =#<symbol nil at 1>
position-symbol 32 =#<symbol t at 1>
position-symbol 47 =#<symbol rf-sym at 1>
position-symbol 48 =#<symbol :rf-key at 1>
posix-looking-at 2,30 !wrong-type-argument stringp nil
posix-looking-at 3,31 !wrong-type-argument stringp t
posix-looking-at 4,32 !wrong-type-argument stringp 0
posix-looking-at 5-13,19-29,33-41,47-84 !wrong-type-argument stringp $1
posix-looking-at 14,42 =t
posix-looking-at 15,17-18,43,45-46 =nil
posix-looking-at 16,44 !invalid-regexp "Regular expression too big"
posix-search-backward 4,32 !wrong-type-argument stringp 0
posix-search-backward 5-13,21-29,33-41,49-57,59-61,63,65,85-112 !wrong-type-argument stringp $1
posix-search-backward 14,42 =3
posix-search-backward 15,17-18,43,45-46 !search-failed $1
posix-search-forward 2,30 !wrong-type-argument stringp nil
posix-search-forward 3,31 !wrong-type-argument stringp t
posix-search-forward 4,32 !wrong-type-argument stringp 0
posix-search-forward 5-13,19-29,33-41,47-81,83-112 !wrong-type-argument stringp $1
posix-search-forward 14,42 =3
posix-search-forward 15,17-18,43,45-46 !search-failed $1
