define-charset-alias 3,58 !wrong-type-argument charsetp nil
define-charset-alias 4,59 !wrong-type-argument charsetp t
define-charset-alias 5,60 !wrong-type-argument charsetp 0
define-charset-alias 6-15,20-21,26 !wrong-type-argument charsetp $1
define-charset-alias 16-19,22-25,27-57,61-84 !wrong-type-argument charsetp $2
define-charset-internal 2 !wrong-type-argument arrayp nil
define-charset-internal 3 !wrong-type-argument arrayp t
define-charset-internal 4,32 !wrong-type-argument symbolp 0
define-charset-internal 5-18,21-29,33-45,48-110 !wrong-type-argument symbolp $1
define-charset-internal 19-20 !wrong-type-argument arrayp $1
define-charset-internal 30-31,46-47 !wrong-type-argument arrayp $2
define-coding-system-alias 3 !wrong-type-argument coding-system-p nil
define-coding-system-alias 4 !coding-system-error t
define-coding-system-alias 5,33 !wrong-type-argument symbolp 0
define-coding-system-alias 6-19,22-30,34-46,49-84 !wrong-type-argument symbolp $1
define-coding-system-alias 20-21 !coding-system-error $1
define-coding-system-alias 31-32,47-48 !wrong-type-argument symbolp $2
define-coding-system-internal 2 !wrong-type-argument characterp nil
define-coding-system-internal 3 !wrong-type-argument characterp t
define-coding-system-internal 4,32 !wrong-type-argument symbolp 0
define-coding-system-internal 5-18,21-29,33-45,48-110 !wrong-type-argument symbolp $1
define-coding-system-internal 19-20 !wrong-type-argument characterp $1
define-coding-system-internal 30-31,46-47 !wrong-type-argument symbolp $2
define-fringe-bitmap 0 !wrong-number-of-arguments (2 . 5) 0
define-fringe-bitmap 1 !wrong-number-of-arguments (2 . 5) 1
define-fringe-bitmap 2 !wrong-number-of-arguments (2 . 5) 6
define-hash-table-test 0 !wrong-number-of-arguments #<subr define-hash-table-test> 0
define-hash-table-test 1 !wrong-number-of-arguments #<subr define-hash-table-test> 2
define-hash-table-test 2 !wrong-number-of-arguments #<subr define-hash-table-test> 4
define-hash-table-test 3 =(nil nil)
define-hash-table-test 4 =(t t)
define-hash-table-test 5,33 !wrong-type-argument symbolp 0
define-hash-table-test 6-19,22-30,34-46,49-111 !wrong-type-argument symbolp $1
define-hash-table-test 20 =(rf-sym rf-sym)
define-hash-table-test 21 =(:rf-key :rf-key)
define-hash-table-test 31-32,47-48 =(1 1)
define-key 3,31 !wrong-type-argument keymapp nil
define-key 4,32 !wrong-type-argument keymapp t
define-key 5,33 !wrong-type-argument keymapp 0
define-key 6-30,34-111 !wrong-type-argument keymapp $1
defvar-1 0 !wrong-number-of-arguments #<subr defvar-1> 0
defvar-1 1 !wrong-number-of-arguments #<subr defvar-1> 1
defvar-1 2 !wrong-number-of-arguments #<subr defvar-1> 4
defvar-1 3,31 =nil
defvar-1 4,32 =t
defvar-1 5,33 !wrong-type-argument symbolp 0
defvar-1 6-19,22-30,34-46,49-112 !wrong-type-argument symbolp $1
defvar-1 20-21,47-48 =$1
defvaralias 3 !error "Cannot make a constant an alias: nil"
defvaralias 4 !error "Cannot make a constant an alias: t"
defvaralias 5,33 !wrong-type-argument symbolp 0
defvaralias 6-19,22-30,34-46,49-112 !wrong-type-argument symbolp $1
defvaralias 20 !cyclic-variable-indirection $1
defvaralias 21 !error "Cannot make a constant an alias: :rf-key"
defvaralias 31-32,47-48 !wrong-type-argument symbolp $2
delete 0 !wrong-number-of-arguments #<subr delete> 0
delete 1 !wrong-number-of-arguments #<subr delete> 1
delete 2 !wrong-number-of-arguments #<subr delete> 3
delete 3,58 =nil
delete 4,59 !wrong-type-argument sequencep t
delete 5,60 !wrong-type-argument sequencep 0
delete 6-14,20-21 !wrong-type-argument sequencep $1
delete 15,26 =$1
delete 22,69,80 =$2
delete 23 !circular-list #1=(3 1 2 . #1#)
delete 24 !wrong-type-argument listp $2
delete 27-57,61-68,74-75,81-84 !wrong-type-argument sequencep $2
delete 76 =(2 3)
delete 77 !circular-list #1=(3 2 . #1#)
delete 78 !wrong-type-argument listp 2
delete 79 =[2]
delete-all-overlays 0,2,26 =nil
delete-all-overlays 1 !wrong-number-of-arguments #<subr delete-all-overlays> 2
delete-all-overlays 3 !wrong-type-argument bufferp t
delete-all-overlays 4 !wrong-type-argument bufferp 0
delete-all-overlays 5-25,27-29 !wrong-type-argument bufferp $1
delete-and-extract-region 0 !wrong-number-of-arguments #<subr delete-and-extract-region> 0
delete-and-extract-region 1 !wrong-number-of-arguments #<subr delete-and-extract-region> 1
delete-and-extract-region 2 !wrong-number-of-arguments #<subr delete-and-extract-region> 3
delete-and-extract-region 3,31,58 !wrong-type-argument integer-or-marker-p nil
delete-and-extract-region 4,32,59 !wrong-type-argument integer-or-marker-p t
delete-and-extract-region 5 !args-out-of-range #<buffer rf-work> 0 0
delete-and-extract-region 6 =""
delete-and-extract-region 7-11 !args-out-of-range #<buffer rf-work> $1 $1
delete-and-extract-region 12-27,29-30,39-54,56-57 !wrong-type-argument integer-or-marker-p $1
delete-and-extract-region 28,55,82 !error "Marker does not point anywhere"
delete-and-extract-region 33 !args-out-of-range #<buffer rf-work> 0 $2
delete-and-extract-region 34,36,38,62,64 !args-out-of-range #<buffer rf-work> $1 $2
delete-and-extract-region 66-81,83-84 !wrong-type-argument integer-or-marker-p $2
delete-char 2,30 !wrong-type-argument fixnump nil
delete-char 3,31 !wrong-type-argument fixnump t
delete-char 4-6,32-34,58-84 =nil
delete-char 7,35 !end-of-buffer
delete-char 8,36 !beginning-of-buffer
delete-char 11-29,39-57 !wrong-type-argument fixnump $1
delete-field 0,2,5 =nil
delete-field 3 !wrong-type-argument integer-or-marker-p t
delete-field 4 !args-out-of-range 0
delete-field 6-8 !args-out-of-range $1
delete-field 11-26,28-29 !wrong-type-argument integer-or-marker-p $1
delete-field 27 !error "Marker does not point anywhere"
delete-frame 0,2,30 !error "Attempt to delete the sole visible or iconified frame"
delete-frame 3,31 !wrong-type-argument framep t
delete-frame 4,32 !wrong-type-argument framep 0
delete-frame 5-20,33-48 !wrong-type-argument framep $1
delete-other-windows-internal 0,2,30 =nil
delete-other-windows-internal 3,31 !wrong-type-argument window-valid-p t
delete-other-windows-internal 4,32 !wrong-type-argument window-valid-p 0
delete-other-windows-internal 5-29,33-57 !wrong-type-argument window-valid-p $1
delete-overlay 0 !wrong-number-of-arguments #<subr delete-overlay> 0
delete-overlay 1 !wrong-number-of-arguments #<subr delete-overlay> 2
delete-overlay 2 !wrong-type-argument overlayp nil
delete-overlay 3 !wrong-type-argument overlayp t
delete-overlay 4 !wrong-type-argument overlayp 0
delete-overlay 5-29 !wrong-type-argument overlayp $1
delete-process 0,2 !error "Buffer rf-work has no process"
delete-process 3 !wrong-type-argument processp t
delete-process 4 !wrong-type-argument processp 0
delete-process 5-13,19-25,27-29 !wrong-type-argument processp $1
delete-process 14 !error "Process  does not exist"
delete-process 15 !error "Process abc does not exist"
delete-process 16 !error "Process aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa...[100025]
delete-process 17 !error "Process \x65e5\x672c\x8a9e\x00e9 does not exist"
delete-region 3,31,58 !wrong-type-argument integer-or-marker-p nil
delete-region 4,32,59 !wrong-type-argument integer-or-marker-p t
delete-region 5 !args-out-of-range #<buffer rf-work> 0 0
delete-region 6 =nil
delete-region 7-11 !args-out-of-range #<buffer rf-work> $1 $1
delete-region 12-27,29-30,39-54,56-57 !wrong-type-argument integer-or-marker-p $1
delete-region 28,55,82 !error "Marker does not point anywhere"
delete-region 33 !args-out-of-range #<buffer rf-work> 0 $2
delete-region 34-38,61-65 !args-out-of-range #<buffer rf-work> $1 $2
delete-region 60 !args-out-of-range #<buffer rf-work> $1 0
delete-region 66-81,83-84 !wrong-type-argument integer-or-marker-p $2
delete-window-internal 2 !error "Attempt to delete minibuffer or sole ordinary window"
delete-window-internal 3 !wrong-type-argument windowp t
delete-window-internal 4 !wrong-type-argument windowp 0
delete-window-internal 5-29 !wrong-type-argument windowp $1
delq 0 !wrong-number-of-arguments #<subr delq> 0
delq 1 !wrong-number-of-arguments #<subr delq> 1
delq 2 !wrong-number-of-arguments #<subr delq> 3
delq 3,58 =nil
delq 4,59 !wrong-type-argument listp t
delq 5,60 !wrong-type-argument listp 0
delq 6-15,20-21,26 !wrong-type-argument listp $1
delq 16-19,24-25,27-57,61-75,79-84 !wrong-type-argument listp $2
delq 22 =$2
delq 23 !circular-list #1=(3 1 2 . #1#)
delq 76 =(2 3)
delq 77 !circular-list #1=(3 2 . #1#)
delq 78 !wrong-type-argument listp 2
describe-buffer-bindings 2,30 !wrong-type-argument bufferp nil
describe-buffer-bindings 3,31 !wrong-type-argument bufferp t
describe-buffer-bindings 4,32 !wrong-type-argument bufferp 0
describe-buffer-bindings 5-25,27-29,33-53,55-112 !wrong-type-argument bufferp $1
describe-buffer-bindings 26,54 !error "Selecting deleted buffer"
describe-vector 2,30 !wrong-type-argument vector-or-char-table-p nil
describe-vector 3,31 !wrong-type-argument vector-or-char-table-p t
describe-vector 4,32 !wrong-type-argument vector-or-char-table-p 0
describe-vector 5-23,26-29,33-51,54-84 !wrong-type-argument vector-or-char-table-p $1
describe-vector 24-25,52-53 =nil
detect-coding-region 3,31,58 !wrong-type-argument integer-or-marker-p nil
detect-coding-region 4,32,59 !wrong-type-argument integer-or-marker-p t
detect-coding-region 5 !args-out-of-range #<buffer rf-work> 0 0
detect-coding-region 6,85 =(undecided)
detect-coding-region 7-11 !args-out-of-range #<buffer rf-work> $1 $1
detect-coding-region 12-27,29-30,39-54,56-57 !wrong-type-argument integer-or-marker-p $1
detect-coding-region 28,55,82 !error "Marker does not point anywhere"
detect-coding-region 33 !args-out-of-range #<buffer rf-work> 0 $2
detect-coding-region 34-38,61-65 !args-out-of-range #<buffer rf-work> $1 $2
detect-coding-region 60 !args-out-of-range #<buffer rf-work> $1 0
detect-coding-region 66-81,83-84 !wrong-type-argument integer-or-marker-p $2
detect-coding-region 86-112 =undecided
detect-coding-string 2,30 !wrong-type-argument stringp nil
detect-coding-string 3,31 !wrong-type-argument stringp t
detect-coding-string 4,32 !wrong-type-argument stringp 0
detect-coding-string 5-13,19-29,33-41,47-84 !wrong-type-argument stringp $1
detect-coding-string 14-16,42-44 =(undecided)
detect-coding-string 17,45 =(utf-8 utf-8-auto iso-2022-7bit)
detect-coding-string 18,46 =(no-conversion)
directory-file-name 0 !wrong-number-of-arguments #<subr directory-file-name> 0
directory-file-name 1 !wrong-number-of-arguments #<subr directory-file-name> 2
directory-file-name 2 !wrong-type-argument stringp nil
directory-file-name 3 !wrong-type-argument stringp t
directory-file-name 4 !wrong-type-argument stringp 0
directory-file-name 5-13,19-29 !wrong-type-argument stringp $1
directory-file-name 14 =$1
directory-file-name 15 ="abc"
directory-file-name 16 ="aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa...[100002]
directory-file-name 17 ="\x65e5\x672c\x8a9e\x00e9"
directory-file-name 18 ="\310\377\0"
directory-files 0 !wrong-number-of-arguments #<subr directory-files> 0
directory-files 1 !wrong-number-of-arguments #<subr directory-files> 6
directory-files 2,30 !wrong-type-argument stringp nil
directory-files 3,31 !wrong-type-argument stringp t
directory-files 4,32 !wrong-type-argument stringp 0
directory-files 5-13,19-29,33-41,47-112 !wrong-type-argument stringp $1
directory-files 16,44 !file-error "Opening directory" "File name too long" "/nonexistent-rf/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa...[100018]
directory-files 18,46 !wrong-type-argument filenamep $1
directory-files-and-attributes 0 !wrong-number-of-arguments #<subr directory-files-and-attributes> 0
directory-files-and-attributes 1 !wrong-number-of-arguments #<subr directory-files-and-attributes> 7
directory-files-and-attributes 2,30 !wrong-type-argument stringp nil
directory-files-and-attributes 3,31 !wrong-type-argument stringp t
directory-files-and-attributes 4,32 !wrong-type-argument stringp 0
directory-files-and-attributes 5-13,19-29,33-41,47-112 !wrong-type-argument stringp $1
directory-files-and-attributes 16,44 !file-error "Opening directory" "File name too long" "/nonexistent-rf/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa...[100018]
directory-files-and-attributes 18,46 !wrong-type-argument filenamep $1
directory-name-p 2 !wrong-type-argument stringp nil
directory-name-p 3 !wrong-type-argument stringp t
directory-name-p 4 !wrong-type-argument stringp 0
directory-name-p 5-13,19-29 !wrong-type-argument stringp $1
directory-name-p 14-18 =nil
discard-input 0 =nil
display--line-is-continued-p 0 =nil
display--update-for-mouse-movement 3,31 !wrong-type-argument framep nil
display--update-for-mouse-movement 4,32 !wrong-type-argument framep t
display--update-for-mouse-movement 5,33 !wrong-type-argument framep 0
display--update-for-mouse-movement 6-30,34-111 !wrong-type-argument framep $1
display-supports-face-attributes-p 0 !wrong-number-of-arguments #<subr display-supports-face-attributes-p> 0
display-supports-face-attributes-p 1 !wrong-number-of-arguments #<subr display-supports-face-attributes-p> 3
display-supports-face-attributes-p 2-84 =nil
do-auto-save 0,2-84 =nil
documentation 2,30 !void-function nil
documentation 3,31 !void-function t
documentation 4,32 !invalid-function 0
documentation 5-13,21-23,26-28,33-41,49-51,54-56,58-84 !invalid-function $1
documentation 14-18,24-25,42-46,52-53 ="Keyboard macro."
documentation 19-20,47-48 !void-function $1
documentation 29,57 =nil
documentation-property 3-4,20-21,31-32,47-48 =nil
documentation-property 5,33 !wrong-type-argument symbolp 0
documentation-property 6-19,22-30,34-46,49-112 !wrong-type-argument symbolp $1
documentation-stringp 0 !wrong-number-of-arguments #<subr documentation-stringp> 0
documentation-stringp 1 !wrong-number-of-arguments #<subr documentation-stringp> 2
documentation-stringp 2-3,9-13,19-29 =nil
documentation-stringp 4-8,14-18 =t
downcase 0 !wrong-number-of-arguments #<subr downcase> 0
downcase 1 !wrong-number-of-arguments #<subr downcase> 2
downcase 2 !wrong-type-argument char-or-string-p nil
downcase 3 !wrong-type-argument char-or-string-p t
downcase 4 =0
downcase 5,7,14 =$1
downcase 6,8-13,19-29 !wrong-type-argument char-or-string-p $1
downcase 15 ="abc"
downcase 16 ="aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa...[100002]
downcase 17 ="\x65e5\x672c\x8a9e\x00e9"
downcase 18 ="\310\377\0"
downcase-region 2 !wrong-number-of-arguments #<subr downcase-region> 4
downcase-region 3,31,58 !wrong-type-argument integer-or-marker-p nil
downcase-region 4,32,59 !wrong-type-argument integer-or-marker-p t
downcase-region 5 !args-out-of-range #<buffer rf-work> 0 0
downcase-region 6,85 =nil
downcase-region 7-11 !args-out-of-range #<buffer rf-work> $1 $1
downcase-region 12-27,29-30,39-54,56-57 !wrong-type-argument integer-or-marker-p $1
downcase-region 28,55,82 !error "Marker does not point anywhere"
downcase-region 33 !args-out-of-range #<buffer rf-work> 0 $2
downcase-region 34-38,61-65 !args-out-of-range #<buffer rf-work> $1 $2
downcase-region 60 !args-out-of-range #<buffer rf-work> $1 0
downcase-region 66-81,83-84 !wrong-type-argument integer-or-marker-p $2
downcase-region 86-112 !error "The mark is not set now, so there is no region"
downcase-word 2 !wrong-type-argument fixnump nil
downcase-word 3 !wrong-type-argument fixnump t
downcase-word 4-8 =nil
downcase-word 9-29 !wrong-type-argument fixnump $1
elt 0 !wrong-number-of-arguments #<subr elt> 0
elt 1 !wrong-number-of-arguments #<subr elt> 1
elt 2 !wrong-number-of-arguments #<subr elt> 3
elt 3 !wrong-type-argument integerp nil
elt 4,32 !wrong-type-argument sequencep t
elt 5,33 !wrong-type-argument sequencep 0
elt 6-14,20-21,29-30,34-41,47-48,56-84 !wrong-type-argument sequencep $1
elt 15,26 !wrong-type-argument fixnump $1
elt 16-19,25 !wrong-type-argument fixnump $2
elt 22-24 !wrong-type-argument integerp $2
elt 31 =nil
elt 42,53 !args-out-of-range $1 $2
elt 43 =98
elt 44 =97
elt 45 =26412
elt 46 =255
elt 49-50,52 =2
elt 51 !wrong-type-argument listp 2
emacs-pid 0 =integer
emacs-pid 1 !wrong-number-of-arguments #<subr emacs-pid> 1
encode-big5-char 2 !wrong-type-argument characterp nil
encode-big5-char 3 !wrong-type-argument characterp t
encode-big5-char 4 =0
encode-big5-char 5 =$1
encode-big5-char 6-29 !wrong-type-argument characterp $1
encode-char 3,58 !wrong-type-argument charsetp nil
encode-char 4,59 !wrong-type-argument charsetp t
encode-char 5,60 !wrong-type-argument charsetp 0
encode-char 6-15,20-21,26 !wrong-type-argument charsetp $1
encode-char 16-19,22-25,27-57,61-84 !wrong-type-argument charsetp $2
encode-coding-region 0 !wrong-number-of-arguments #<subr encode-coding-region> 0
encode-coding-region 1 !wrong-number-of-arguments #<subr encode-coding-region> 2
encode-coding-region 2 !wrong-number-of-arguments #<subr encode-coding-region> 5
encode-coding-region 3 !wrong-type-argument integer-or-marker-p nil
encode-coding-region 4,86 !coding-system-error t
encode-coding-region 5,87 !wrong-type-argument symbolp 0
encode-coding-region 6-15,26,58-84 !wrong-type-argument symbolp $1
encode-coding-region 16-19,22-25,27-30,88-100,103-111 !wrong-type-argument symbolp $3
encode-coding-region 20-21 !coding-system-error $1
encode-coding-region 31-57 !wrong-type-argument symbolp $2
encode-coding-region 85 =0
encode-coding-region 101-102 !coding-system-error $3
encode-coding-string 3,31 !wrong-type-argument stringp nil
encode-coding-string 4,32 !wrong-type-argument stringp t
encode-coding-string 5,33 !wrong-type-argument stringp 0
encode-coding-string 6-14,20-30,34-41,47-112 !wrong-type-argument stringp $1
encode-coding-string 15 !wrong-type-argument symbolp $1
encode-coding-string 16-19,42-46 !wrong-type-argument symbolp $2
encode-sjis-char 2 !wrong-type-argument characterp nil
encode-sjis-char 3 !wrong-type-argument characterp t
encode-sjis-char 4 =0
encode-sjis-char 5 =$1
encode-sjis-char 6-29 !wrong-type-argument characterp $1
encode-time 1,20 !wrong-type-argument consp nil
encode-time 2 !wrong-type-argument consp t
encode-time 3 !wrong-type-argument consp 0
encode-time 4-19,23-28 !wrong-type-argument consp $1
encode-time 21 =(-947111 31014)
encode-time 22 !wrong-type-argument consp 2
encode-time 29-83 !wrong-number-of-arguments encode-time 2
encode-time 84-111 !wrong-number-of-arguments encode-time 3
end-kbd-macro 0,2-84 !error "Not defining kbd macro"
end-of-line 0,2,4-8 =nil
end-of-line 3 !wrong-type-argument fixnump t
end-of-line 11-29 !wrong-type-argument fixnump $1
eobp 0 =nil
eobp 1 !wrong-number-of-arguments #<subr eobp> 1
eolp 0 =nil
eolp 1 !wrong-number-of-arguments #<subr eolp> 1
eq 0 !wrong-number-of-arguments #<subr eq> 0
eq 1 !wrong-number-of-arguments #<subr eq> 1
eq 2 !wrong-number-of-arguments #<subr eq> 3
eq 3-9,12-15,20-21,26 =t
eq 10-11,16-19,22-25,27-84 =nil
eql 0 !wrong-number-of-arguments #<subr eql> 0
eql 1 !wrong-number-of-arguments #<subr eql> 1
eql 2 !wrong-number-of-arguments #<subr eql> 3
eql 3-15,20-21,26 =t
eql 16-19,22-25,27-84 =nil
equal 0 !wrong-number-of-arguments #<subr equal> 0
equal 1 !wrong-number-of-arguments #<subr equal> 1
equal 2 !wrong-number-of-arguments #<subr equal> 3
equal 3-26,28,30 =t
equal 29,31-84 =nil
equal-including-properties 0 !wrong-number-of-arguments #<subr equal-including-properties> 0
equal-including-properties 1 !wrong-number-of-arguments #<subr equal-including-properties> 1
equal-including-properties 2 !wrong-number-of-arguments #<subr equal-including-properties> 3
equal-including-properties 3-22,24-26,28,30 =t
equal-including-properties 29,31-84 =nil
erase-buffer 0 =nil
error-message-string 0 !wrong-number-of-arguments #<subr error-message-string> 0
error-message-string 1 !wrong-number-of-arguments #<subr error-message-string> 2
error-message-string 2 ="peculiar error"
error-message-string 3 !wrong-type-argument listp t
error-message-string 4 !wrong-type-argument listp 0
error-message-string 5-20,24-29 !wrong-type-argument listp $1
error-message-string 21-23 !wrong-type-argument symbolp 1
eval 0 !wrong-number-of-arguments #<subr eval> 0
eval 1 !wrong-number-of-arguments #<subr eval> 3
eval 2,30 =nil
eval 3,31 =t
eval 4,32 =0
eval 5-20,24-29,33-48,52-84 =$1
eval 21-22,49-50 !invalid-function 1
eval-buffer 0,2,30,58-85,97-101 !void-variable one
eval-buffer 3,31,86 !wrong-type-argument stringp t
eval-buffer 4,32,87 !wrong-type-argument stringp 0
eval-buffer 5-13,19-25,27-29,33-41,47-53,55-57 !wrong-type-argument stringp $1
eval-buffer 14-18,42-46 !error "No such buffer"
eval-buffer 88-96,102-112 !wrong-type-argument stringp $3
eval-region 3 !void-variable e
eval-region 4,32,59 !wrong-type-argument integer-or-marker-p t
eval-region 6,33-36,85-112 =nil
eval-region 12-27,29-30,39-54,56-57 !wrong-type-argument integer-or-marker-p $1
eval-region 58 !void-variable one
eval-region 60 !args-out-of-range $1 0
eval-region 61-65 !args-out-of-range $1 $2
eval-region 66-81,83-84 !wrong-type-argument integer-or-marker-p $2
event-convert-list 2-20,24-29 =nil
event-convert-list 21-22 !error "Two bases given in one event"
event-convert-list 23 =1
exp 0 !wrong-number-of-arguments #<subr exp> 0
exp 1 !wrong-number-of-arguments #<subr exp> 2
exp 2 !wrong-type-argument numberp nil
exp 3 !wrong-type-argument numberp t
exp 4 =1.0
exp 5 =2.718281828459045
exp 6 =0.36787944117144233
exp 7,9 =1.0e+INF
exp 8,10 =0.0
exp 11 =4.4816890703380645
exp 12-13 =$1
exp 14-29 !wrong-type-argument numberp $1
expand-file-name 0 !wrong-number-of-arguments #<subr expand-file-name> 0
expand-file-name 1 !wrong-number-of-arguments #<subr expand-file-name> 3
expand-file-name 2,30 !wrong-type-argument stringp nil
expand-file-name 3,31 !wrong-type-argument stringp t
expand-file-name 4,32 !wrong-type-argument stringp 0
expand-file-name 5-13,19-29,33-41,47-84 !wrong-type-argument stringp $1
expand-file-name 14,42 ="/nonexistent-rf"
expand-file-name 15,43 ="/nonexistent-rf/abc"
expand-file-name 16,44 ="/nonexistent-rf/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa...[100018]
expand-file-name 17,45 ="/nonexistent-rf/\x65e5\x672c\x8a9e\x00e9"
expand-file-name 18,46 !wrong-type-argument filenamep $1
expt 0 !wrong-number-of-arguments #<subr expt> 0
expt 1 !wrong-number-of-arguments #<subr expt> 1
expt 2 !wrong-number-of-arguments #<subr expt> 3
expt 3,31,58 !wrong-type-argument numberp nil
expt 4,32,59 !wrong-type-argument numberp t
expt 5 =1
expt 6,13-14,34-41,60,62,64 =$1
expt 7 =-1.0
expt 8,10 !overflow-error
expt 9,11 =0.0
expt 12 =1.8371173070873836
expt 15-30,42-57 !wrong-type-argument numberp $1
expt 33 =0
expt 61,63,65-68 =1.0
expt 69-84 !wrong-type-argument numberp $2
external-debugging-output 2 !wrong-type-argument fixnump nil
external-debugging-output 3 !wrong-type-argument fixnump t
external-debugging-output 4 =0
external-debugging-output 5,8 =$1
external-debugging-output 9-29 !wrong-type-argument fixnump $1
face-attribute-relative-p 0 !wrong-number-of-arguments #<subr face-attribute-relative-p> 0
face-attribute-relative-p 1 !wrong-number-of-arguments #<subr face-attribute-relative-p> 1
face-attribute-relative-p 2 !wrong-number-of-arguments #<subr face-attribute-relative-p> 3
face-attribute-relative-p 3-84 =nil
face-attributes-as-vector 2-21,23-29 =[unspecified unspecified unspecified unspecified unspecified unspecified unspecified unspecified ...]
face-font 2,30 !error "Invalid face"
face-font 3,31 !error "Invalid face" t
face-font 4,32 !error "Invalid face" 0
face-font 5-13,19-20,22-29,33-41,47-48,50-58,85-112 !error "Invalid face" $1
face-font 14,42 !error "Invalid face" ##
face-font 15,43 !error "Invalid face" abc
face-font 16,44 !error "Invalid face" aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa...[100000]
face-font 17,45 !error "Invalid face" 日本語é
face-font 59 !wrong-type-argument frame-live-p 0
face-font 60 !wrong-type-argument frame-live-p $1
face-font 61-84 !wrong-type-argument frame-live-p $2
fboundp 0 !wrong-number-of-arguments #<subr fboundp> 0
fboundp 1 !wrong-number-of-arguments #<subr fboundp> 2
fboundp 2-3,19-20 =nil
fboundp 4 !wrong-type-argument symbolp 0
fboundp 5-18,21-29 !wrong-type-argument symbolp $1
fceiling 0 !wrong-number-of-arguments #<subr fceiling> 0
fceiling 1 !wrong-number-of-arguments #<subr fceiling> 2
fceiling 2 !wrong-type-argument floatp nil
fceiling 3 !wrong-type-argument floatp t
fceiling 4 !wrong-type-argument floatp 0
fceiling 5-10,14-29 !wrong-type-argument floatp $1
fceiling 11 =2.0
fceiling 12-13 =$1
featurep 0 !wrong-number-of-arguments #<subr featurep> 0
featurep 1 !wrong-number-of-arguments #<subr featurep> 3
featurep 2-3,19-20,30-31,47-48 =nil
featurep 4,32 !wrong-type-argument symbolp 0
featurep 5-18,21-29,33-46,49-84 !wrong-type-argument symbolp $1
ffloor 0 !wrong-number-of-arguments #<subr ffloor> 0
ffloor 1 !wrong-number-of-arguments #<subr ffloor> 2
ffloor 2 !wrong-type-argument floatp nil
ffloor 3 !wrong-type-argument floatp t
ffloor 4 !wrong-type-argument floatp 0
ffloor 5-10,14-29 !wrong-type-argument floatp $1
ffloor 11 =1.0
ffloor 12-13 =$1
field-beginning 0,2,30,58-59,61-85 =1
field-beginning 3,31,86 !wrong-type-argument integer-or-marker-p t
field-beginning 4,32,87,89,91,93 !args-out-of-range 0
field-beginning 5,33 =$1
field-beginning 6-8,34-36 !args-out-of-range $1
field-beginning 11-26,28-29,39-54,56-57 !wrong-type-argument integer-or-marker-p $1
field-beginning 27,55,110 !error "Marker does not point anywhere"
field-beginning 60 =$2
field-beginning 88,90 =$3
field-beginning 94-109,111-112 !wrong-type-argument integer-or-marker-p $3
field-end 0,2,5,30,33,58-85,90,92 =15
field-end 3,31,86 !wrong-type-argument integer-or-marker-p t
field-end 4,32 !args-out-of-range 0
field-end 6-8,34-36 !args-out-of-range $1
field-end 11-26,28-29,39-54,56-57 !wrong-type-argument integer-or-marker-p $1
field-end 27,55,110 !error "Marker does not point anywhere"
field-end 87 =0
field-end 88-89,91 =$3
field-end 94-109,111-112 !wrong-type-argument integer-or-marker-p $3
field-string 0,2,5 ="one two\nthree\n"
field-string 3 !wrong-type-argument integer-or-marker-p t
field-string 4 !args-out-of-range 0
field-string 6-8 !args-out-of-range $1
field-string 11-26,28-29 !wrong-type-argument integer-or-marker-p $1
field-string 27 !error "Marker does not point anywhere"
field-string-no-properties 0,2,5 ="one two\nthree\n"
field-string-no-properties 3 !wrong-type-argument integer-or-marker-p t
field-string-no-properties 4 !args-out-of-range 0
field-string-no-properties 6-8 !args-out-of-range $1
field-string-no-properties 11-26,28-29 !wrong-type-argument integer-or-marker-p $1
field-string-no-properties 27 !error "Marker does not point anywhere"
file-accessible-directory-p 2 !wrong-type-argument stringp nil
file-accessible-directory-p 3 !wrong-type-argument stringp t
file-accessible-directory-p 4 !wrong-type-argument stringp 0
file-accessible-directory-p 5-13,19-29 !wrong-type-argument stringp $1
file-accessible-directory-p 16 =nil
file-accessible-directory-p 18 !wrong-type-argument filenamep $1
