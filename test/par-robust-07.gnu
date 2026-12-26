gnutls-hash-digest 3,58 !wrong-type-argument consp nil
gnutls-hash-digest 4,59 !wrong-type-argument consp t
gnutls-hash-digest 5,60 !wrong-type-argument consp 0
gnutls-hash-digest 6-14,20-21,26 !wrong-type-argument consp $1
gnutls-hash-digest 25,28-57,61-68,74-75,79-80,82-84 !wrong-type-argument consp $2
gnutls-hash-digest 69-73,81 !error "GnuTLS digest-method is invalid or not found" $1
gnutls-hash-mac 3 !wrong-type-argument consp nil
gnutls-hash-mac 4 !wrong-type-argument consp t
gnutls-hash-mac 5 !wrong-type-argument consp 0
gnutls-hash-mac 6-14,20-21,26,69-73,81,96-100,103-105,108 !wrong-type-argument consp $1
gnutls-hash-mac 31-57 !wrong-type-argument consp $2
gnutls-peer-status 2 !wrong-type-argument processp nil
gnutls-peer-status 3 !wrong-type-argument processp t
gnutls-peer-status 4 !wrong-type-argument processp 0
gnutls-peer-status 5-29 !wrong-type-argument processp $1
gnutls-peer-status-warning-describe 2-3,19-20 =nil
gnutls-peer-status-warning-describe 4 !wrong-type-argument symbolp 0
gnutls-peer-status-warning-describe 5-18,21-29 !wrong-type-argument symbolp $1
gnutls-symmetric-decrypt 3,58 !wrong-type-argument consp nil
gnutls-symmetric-decrypt 4,59 !wrong-type-argument consp t
gnutls-symmetric-decrypt 5,60 !wrong-type-argument consp 0
gnutls-symmetric-decrypt 6-14,20-21,26,85-111 !wrong-type-argument consp $1
gnutls-symmetric-decrypt 25,28-57,61-68,74-75,79-80,82-84 !wrong-type-argument consp $2
gnutls-symmetric-encrypt 3,58 !wrong-type-argument consp nil
gnutls-symmetric-encrypt 4,59 !wrong-type-argument consp t
gnutls-symmetric-encrypt 5,60 !wrong-type-argument consp 0
gnutls-symmetric-encrypt 6-14,20-21,26,85-111 !wrong-type-argument consp $1
gnutls-symmetric-encrypt 25,28-57,61-68,74-75,79-80,82-84 !wrong-type-argument consp $2
goto-char 0 !wrong-number-of-arguments #<subr goto-char> 0
goto-char 1 !wrong-number-of-arguments #<subr goto-char> 2
goto-char 2 !wrong-type-argument integer-or-marker-p nil
goto-char 3 !wrong-type-argument integer-or-marker-p t
goto-char 4 =0
goto-char 5-8 =$1
goto-char 9-26,28-29 !wrong-type-argument integer-or-marker-p $1
goto-char 27 !error "Marker does not point anywhere"
group-gid 0 =integer
group-name 2-3,14-20,24-29 !error "Invalid GID specification"
group-name 4 ="root"
group-name 5 ="daemon"
group-name 6,8,10 !error "Not an in-range integer, integral float, or cons of integers"
group-real-gid 0 =integer
handle-switch-frame 2 !wrong-type-argument framep nil
handle-switch-frame 3 !wrong-type-argument framep t
handle-switch-frame 4 !wrong-type-argument framep 0
handle-switch-frame 5-29 !wrong-type-argument framep $1
handler-bind-1 0 !wrong-number-of-arguments #<subr handler-bind-1> 0
handler-bind-1 1 !void-function nil
handler-bind-1 2 !void-function t
handler-bind-1 3 !invalid-function 0
handler-bind-1 4-17,20-27,84-111 !invalid-function $1
handler-bind-1 18-19 !void-function $1
handler-bind-1 28 =nil
handler-bind-1 29-83 !error "Trailing CONDITIONS without HANDLER in \x2018handler-bind\x2018"
hash-table-count 0 !wrong-number-of-arguments #<subr hash-table-count> 0
hash-table-count 1 !wrong-number-of-arguments #<subr hash-table-count> 2
hash-table-count 2 !wrong-type-argument hash-table-p nil
hash-table-count 3 !wrong-type-argument hash-table-p t
hash-table-count 4 !wrong-type-argument hash-table-p 0
hash-table-count 5-27,29 !wrong-type-argument hash-table-p $1
hash-table-count 28 =0
hash-table-p 0 !wrong-number-of-arguments #<subr hash-table-p> 0
hash-table-p 1 !wrong-number-of-arguments #<subr hash-table-p> 2
hash-table-p 2-27,29 =nil
hash-table-p 28 =t
hash-table-rehash-size 2 !wrong-type-argument hash-table-p nil
hash-table-rehash-size 3 !wrong-type-argument hash-table-p t
hash-table-rehash-size 4 !wrong-type-argument hash-table-p 0
hash-table-rehash-size 5-27,29 !wrong-type-argument hash-table-p $1
hash-table-rehash-size 28 =1.5
hash-table-rehash-threshold 2 !wrong-type-argument hash-table-p nil
hash-table-rehash-threshold 3 !wrong-type-argument hash-table-p t
hash-table-rehash-threshold 4 !wrong-type-argument hash-table-p 0
hash-table-rehash-threshold 5-27,29 !wrong-type-argument hash-table-p $1
hash-table-rehash-threshold 28 =0.8125
hash-table-size 0 !wrong-number-of-arguments #<subr hash-table-size> 0
hash-table-size 1 !wrong-number-of-arguments #<subr hash-table-size> 2
hash-table-size 2 !wrong-type-argument hash-table-p nil
hash-table-size 3 !wrong-type-argument hash-table-p t
hash-table-size 4 !wrong-type-argument hash-table-p 0
hash-table-size 5-27,29 !wrong-type-argument hash-table-p $1
hash-table-size 28 =0
hash-table-test 0 !wrong-number-of-arguments #<subr hash-table-test> 0
hash-table-test 1 !wrong-number-of-arguments #<subr hash-table-test> 2
hash-table-test 2 !wrong-type-argument hash-table-p nil
hash-table-test 3 !wrong-type-argument hash-table-p t
hash-table-test 4 !wrong-type-argument hash-table-p 0
hash-table-test 5-27,29 !wrong-type-argument hash-table-p $1
hash-table-test 28 =eql
hash-table-weakness 0 !wrong-number-of-arguments #<subr hash-table-weakness> 0
hash-table-weakness 1 !wrong-number-of-arguments #<subr hash-table-weakness> 2
hash-table-weakness 2 !wrong-type-argument hash-table-p nil
hash-table-weakness 3 !wrong-type-argument hash-table-p t
hash-table-weakness 4 !wrong-type-argument hash-table-p 0
hash-table-weakness 5-27,29 !wrong-type-argument hash-table-p $1
hash-table-weakness 28 =nil
help--describe-vector 3,31 !wrong-type-argument vector-or-char-table-p nil
help--describe-vector 4,32 !wrong-type-argument vector-or-char-table-p t
help--describe-vector 5,33 !wrong-type-argument vector-or-char-table-p 0
help--describe-vector 6-24,27-30,34-51,54-111 !wrong-type-argument vector-or-char-table-p $1
help--describe-vector 25 !wrong-type-argument keymapp $5
help--describe-vector 26,53 =nil
help--describe-vector 52 !wrong-type-argument keymapp $2
iconify-frame 0,2 =nil
identity 2 =nil
identity 3 =t
identity 4 =0
identity 5-29 =$1
indent-to 4-6,32-34,59 =2
indent-to 60 =3
indirect-function 2-3,19-20,30-31,47-48 =nil
indirect-function 4,32 =0
indirect-function 5-18,21-29,33-46,49-84 =$1
indirect-variable 2 =nil
indirect-variable 3 =t
indirect-variable 4 =0
indirect-variable 5-29 =$1
innermost-minibuffer-p 0,2-29 =nil
inotify-add-watch 3 !wrong-type-argument stringp nil
inotify-add-watch 4 !wrong-type-argument stringp t
inotify-add-watch 5,60 !file-notify-error "Unknown aspect" "Invalid argument" 0
inotify-add-watch 6-15,20-21,26,76-78,85-111 !file-notify-error "Unknown aspect" "Invalid argument" $1
inotify-add-watch 16-19,25,27-57,61-75,79-84 !file-notify-error "Unknown aspect" "Invalid argument" $2
inotify-add-watch 22-24 !file-notify-error "Unknown aspect" "Invalid argument" 1
inotify-add-watch 58-59 !wrong-type-argument stringp $1
inotify-valid-p 2-29 =nil
input-pending-p 0,2-29 =nil
insert 0,3-4,13-17 =nil
insert 1,29,31-32,41-45,57-111 !wrong-type-argument char-or-string-p nil
insert 2,30 !wrong-type-argument char-or-string-p t
insert 10-12,18-28,38-40,46-56 !wrong-type-argument char-or-string-p $1
insert-and-inherit 0,3-4,13-17 =nil
insert-and-inherit 1,29,31-32,41-45,57-111 !wrong-type-argument char-or-string-p nil
insert-and-inherit 2,30 !wrong-type-argument char-or-string-p t
insert-and-inherit 10-12,18-28,38-40,46-56 !wrong-type-argument char-or-string-p $1
insert-before-markers 0,3-4,13-17 =nil
insert-before-markers 1,29,31-32,41-45,57-111 !wrong-type-argument char-or-string-p nil
insert-before-markers 2,30 !wrong-type-argument char-or-string-p t
insert-before-markers 10-12,18-28,38-40,46-56 !wrong-type-argument char-or-string-p $1
insert-before-markers-and-inherit 0,3-4,13-17 =nil
insert-before-markers-and-inherit 1,29,31-32,41-45,57-111 !wrong-type-argument char-or-string-p nil
insert-before-markers-and-inherit 2,30 !wrong-type-argument char-or-string-p t
insert-before-markers-and-inherit 10-12,18-28,38-40,46-56 !wrong-type-argument char-or-string-p $1
insert-buffer-substring 0 !wrong-number-of-arguments #<subr insert-buffer-substring> 0
insert-buffer-substring 1 !wrong-number-of-arguments #<subr insert-buffer-substring> 4
insert-buffer-substring 2,30 !wrong-type-argument stringp nil
insert-buffer-substring 3,31 !wrong-type-argument stringp t
insert-buffer-substring 4,32 !wrong-type-argument stringp 0
insert-buffer-substring 5-13,19-25,27-29,33-41,47-53,55-112 !wrong-type-argument stringp $1
insert-buffer-substring 14,42 !error "No buffer named "
insert-buffer-substring 15,43 !error "No buffer named abc"
insert-buffer-substring 16,44 !error "No buffer named aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa...[100018]
insert-buffer-substring 17,45 !error "No buffer named \x65e5\x672c\x8a9e\x00e9"
insert-buffer-substring 26,54 !error "Selecting deleted buffer"
insert-byte 3,31 !wrong-type-argument fixnump nil
insert-byte 4,32,59 !wrong-type-argument fixnump t
insert-byte 5-6,33,58,60-61,63,85-112 =nil
insert-byte 7-9,34-36 !args-out-of-range $1 0 255
insert-byte 10-30,37-57 !wrong-type-argument fixnump $1
insert-byte 64-84 !wrong-type-argument fixnump $2
insert-char 2,30 !wrong-type-argument characterp nil
insert-char 3,31 !wrong-type-argument characterp t
insert-char 4-5,32-33,59-61,63,85-112 =nil
insert-char 6-29,34-57 !wrong-type-argument characterp $1
insert-char 58 !wrong-type-argument fixnump t
insert-char 64-84 !wrong-type-argument fixnump $2
insert-file-contents 2,30 !wrong-type-argument stringp nil
insert-file-contents 3,31 !wrong-type-argument stringp t
insert-file-contents 4,32 !wrong-type-argument stringp 0
insert-file-contents 5-13,19-29,33-41,47-112 !wrong-type-argument stringp $1
insert-file-contents 18,46 !wrong-type-argument filenamep $1
insert-special-event 2 !wrong-type-argument consp nil
insert-special-event 3 !wrong-type-argument consp t
insert-special-event 4 !wrong-type-argument consp 0
insert-special-event 5-20,24-29 !wrong-type-argument consp $1
insert-special-event 21-23 !error "Invalid special event kind" 1
integer-or-marker-p 2-3,11-26,28-29 =nil
integer-or-marker-p 4-10,27 =t
integerp 0 !wrong-number-of-arguments #<subr integerp> 0
integerp 1 !wrong-number-of-arguments #<subr integerp> 2
integerp 2-3,11-29 =nil
integerp 4-10 =t
interactive-form 0 !wrong-number-of-arguments #<subr interactive-form> 0
interactive-form 1 !wrong-number-of-arguments #<subr interactive-form> 2
interactive-form 2-29 =nil
intern 0 !wrong-number-of-arguments #<subr intern> 0
intern 1 !wrong-number-of-arguments #<subr intern> 3
intern 2,30 !wrong-type-argument stringp nil
intern 3,31 !wrong-type-argument stringp t
intern 4,32 !wrong-type-argument stringp 0
intern 5-13,19-29,33-41,47-57 !wrong-type-argument stringp $1
intern 14,42 =##
intern 15,43 =abc
intern 16,44 =aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa...[100000]
intern 17,45 =日本語é
intern 58 !wrong-type-argument obarrayp t
intern 59 !wrong-type-argument obarrayp 0
intern 60 !wrong-type-argument obarrayp $1
intern 61-78,80-84 !wrong-type-argument obarrayp $2
intern-soft 0 !wrong-number-of-arguments #<subr intern-soft> 0
intern-soft 1 !wrong-number-of-arguments #<subr intern-soft> 3
intern-soft 2,18,30,46 =nil
intern-soft 3,31 =t
intern-soft 4,32 !wrong-type-argument stringp 0
intern-soft 5-13,21-29,33-41,49-57 !wrong-type-argument stringp $1
intern-soft 14,42 =##
intern-soft 15,43 =abc
intern-soft 16,44 =aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa...[100000]
intern-soft 17,45 =日本語é
intern-soft 19-20,47-48 =$1
intern-soft 58 !wrong-type-argument obarrayp t
intern-soft 59 !wrong-type-argument obarrayp 0
intern-soft 60 !wrong-type-argument obarrayp $1
intern-soft 61-84 !wrong-type-argument obarrayp $2
internal--hash-table-buckets 2 !wrong-type-argument hash-table-p nil
internal--hash-table-buckets 3 !wrong-type-argument hash-table-p t
internal--hash-table-buckets 4 !wrong-type-argument hash-table-p 0
internal--hash-table-buckets 5-27,29 !wrong-type-argument hash-table-p $1
internal--hash-table-buckets 28 =nil
internal--hash-table-histogram 2 !wrong-type-argument hash-table-p nil
internal--hash-table-histogram 3 !wrong-type-argument hash-table-p t
internal--hash-table-histogram 4 !wrong-type-argument hash-table-p 0
internal--hash-table-histogram 5-27,29 !wrong-type-argument hash-table-p $1
internal--hash-table-histogram 28 =nil
internal--hash-table-index-size 0 !wrong-number-of-arguments #<subr internal--hash-table-index-size> 0
internal--hash-table-index-size 1 !wrong-number-of-arguments #<subr internal--hash-table-index-size> 2
internal--hash-table-index-size 2 !wrong-type-argument hash-table-p nil
internal--hash-table-index-size 3 !wrong-type-argument hash-table-p t
internal--hash-table-index-size 4 !wrong-type-argument hash-table-p 0
internal--hash-table-index-size 5-27,29 !wrong-type-argument hash-table-p $1
internal--hash-table-index-size 28 =1
internal--labeled-narrow-to-region 3,31,58 !wrong-type-argument integer-or-marker-p nil
internal--labeled-narrow-to-region 4,32,59 !wrong-type-argument integer-or-marker-p t
internal--labeled-narrow-to-region 5 !args-out-of-range 0 0
internal--labeled-narrow-to-region 6,85-111 =nil
internal--labeled-narrow-to-region 7-11 !args-out-of-range $1 $1
internal--labeled-narrow-to-region 12-27,29-30,39-54,56-57 !wrong-type-argument integer-or-marker-p $1
internal--labeled-narrow-to-region 28,55,82 !error "Marker does not point anywhere"
internal--labeled-narrow-to-region 33 !args-out-of-range 0 $2
internal--labeled-narrow-to-region 34-38,61-65 !args-out-of-range $1 $2
internal--labeled-narrow-to-region 60 !args-out-of-range $1 0
internal--labeled-narrow-to-region 66-81,83-84 !wrong-type-argument integer-or-marker-p $2
internal--labeled-widen 2-29 =nil
internal--obarray-buckets 2 !wrong-type-argument obarrayp nil
internal--obarray-buckets 3 !wrong-type-argument obarrayp t
internal--obarray-buckets 4 !wrong-type-argument obarrayp 0
internal--obarray-buckets 5-29 !wrong-type-argument obarrayp $1
internal--set-buffer-modified-tick 2,30 !wrong-type-argument fixnump nil
internal--set-buffer-modified-tick 3,31 !wrong-type-argument fixnump t
internal--set-buffer-modified-tick 9-29,37-57 !wrong-type-argument fixnump $1
internal--set-buffer-modified-tick 58 !wrong-type-argument bufferp t
internal--set-buffer-modified-tick 59 !wrong-type-argument bufferp 0
internal--set-buffer-modified-tick 60 !wrong-type-argument bufferp $1
internal--set-buffer-modified-tick 61-80,82-84 !wrong-type-argument bufferp $2
internal--track-mouse 2 !void-function nil
internal--track-mouse 3 !void-function t
internal--track-mouse 4 !invalid-function 0
internal--track-mouse 5-18,21-28 !invalid-function $1
internal--track-mouse 19-20 !void-function $1
internal--track-mouse 29 =nil
internal-char-font 2,30 !wrong-type-argument characterp nil
internal-char-font 3,31 !wrong-type-argument integer-or-marker-p t
internal-char-font 4,32 !args-out-of-range 0 1 15
internal-char-font 5,33,59-60,62 =nil
internal-char-font 6-10,34-38 !args-out-of-range $1 1 15
internal-char-font 11-26,28-29,39-54,56-57 !wrong-type-argument integer-or-marker-p $1
internal-char-font 27,55 !error "Marker does not point anywhere"
internal-char-font 58 !wrong-type-argument wholenump t
internal-char-font 61,63-84 !wrong-type-argument wholenump $2
internal-complete-buffer 3 !wrong-type-argument stringp nil
internal-complete-buffer 4 !wrong-type-argument stringp t
internal-complete-buffer 5-84,87-111 =nil
internal-complete-buffer 85-86 !wrong-type-argument stringp $1
internal-copy-lisp-face 3 !wrong-type-argument frame-live-p nil
internal-copy-lisp-face 4 !error "Invalid face" t
internal-copy-lisp-face 5,33 !wrong-type-argument symbolp 0
internal-copy-lisp-face 6-19,22-30,34-46,49-111 !wrong-type-argument symbolp $1
internal-copy-lisp-face 20-21 !wrong-type-argument frame-live-p $1
internal-copy-lisp-face 31-32,47-48 !wrong-type-argument symbolp $2
internal-default-process-filter 3,31 !wrong-type-argument processp nil
internal-default-process-filter 4,32 !wrong-type-argument processp t
internal-default-process-filter 5,33 !wrong-type-argument processp 0
internal-default-process-filter 6-30,34-84 !wrong-type-argument processp $1
internal-default-process-sentinel 3,31 !wrong-type-argument processp nil
internal-default-process-sentinel 4,32 !wrong-type-argument processp t
internal-default-process-sentinel 5,33 !wrong-type-argument processp 0
internal-default-process-sentinel 6-30,34-84 !wrong-type-argument processp $1
internal-delete-indirect-variable 2 !error "Cannot undeclare a variable that is not an alias" nil
internal-delete-indirect-variable 3 !error "Cannot undeclare a variable that is not an alias" t
internal-delete-indirect-variable 4 !wrong-type-argument symbolp 0
internal-delete-indirect-variable 5-18,21-29 !wrong-type-argument symbolp $1
internal-delete-indirect-variable 19-20 !error "Cannot undeclare a variable that is not an alias" $1
internal-describe-syntax-value 2 =nil
internal-event-symbol-parse-modifiers 2 =(nil)
internal-event-symbol-parse-modifiers 3 =(t)
internal-event-symbol-parse-modifiers 4 !wrong-type-argument symbolp 0
internal-event-symbol-parse-modifiers 5-18,21-29 !wrong-type-argument symbolp $1
internal-event-symbol-parse-modifiers 19 =(rf-sym)
internal-event-symbol-parse-modifiers 20 =(:rf-key)
internal-get-lisp-face-attribute 4,32 !error "Invalid face" t
internal-get-lisp-face-attribute 5,33 !error "Invalid face" 0
internal-get-lisp-face-attribute 6-14,20-21,23-30,34-41,47-48,50-86 !error "Invalid face" $1
internal-get-lisp-face-attribute 15,42 !error "Invalid face" ##
internal-get-lisp-face-attribute 16,43 !error "Invalid face" abc
internal-get-lisp-face-attribute 17,44 !error "Invalid face" aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa...[100000]
internal-get-lisp-face-attribute 18,45 !error "Invalid face" 日本語é
internal-handle-focus-in 2-29 !error "Invalid focus-in event"
internal-lisp-face-attribute-values 0 !wrong-number-of-arguments #<subr internal-lisp-face-attribute-values> 0
internal-lisp-face-attribute-values 1 !wrong-number-of-arguments #<subr internal-lisp-face-attribute-values> 2
internal-lisp-face-attribute-values 2-3,19-20 =nil
internal-lisp-face-attribute-values 4 !wrong-type-argument symbolp 0
internal-lisp-face-attribute-values 5-18,21-29 !wrong-type-argument symbolp $1
internal-lisp-face-empty-p 3,31 !error "Invalid face" t
internal-lisp-face-empty-p 4,32 !error "Invalid face" 0
internal-lisp-face-empty-p 5-13,19-20,22-29,33-41,47-48,50-58 !error "Invalid face" $1
internal-lisp-face-empty-p 14,42 !error "Invalid face" ##
internal-lisp-face-empty-p 15,43 !error "Invalid face" abc
internal-lisp-face-empty-p 16,44 !error "Invalid face" aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa...[100000]
internal-lisp-face-empty-p 17,45 !error "Invalid face" 日本語é
internal-lisp-face-empty-p 59 !wrong-type-argument frame-live-p 0
internal-lisp-face-empty-p 60 !wrong-type-argument frame-live-p $1
internal-lisp-face-empty-p 61-84 !wrong-type-argument frame-live-p $2
internal-lisp-face-equal-p 4,32 !error "Invalid face" t
internal-lisp-face-equal-p 5,33 !error "Invalid face" 0
internal-lisp-face-equal-p 6-14,20-21,23-30,34-41,47-48,50-86 !error "Invalid face" $1
internal-lisp-face-equal-p 15,42 !error "Invalid face" ##
internal-lisp-face-equal-p 16,43 !error "Invalid face" abc
internal-lisp-face-equal-p 17,44 !error "Invalid face" aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa...[100000]
internal-lisp-face-equal-p 18,45 !error "Invalid face" 日本語é
internal-lisp-face-equal-p 87 !wrong-type-argument frame-live-p 0
internal-lisp-face-equal-p 88 !wrong-type-argument frame-live-p $1
internal-lisp-face-equal-p 89-112 !wrong-type-argument frame-live-p $3
internal-lisp-face-p 2-57 =nil
internal-lisp-face-p 58 !wrong-type-argument frame-live-p t
internal-lisp-face-p 59 !wrong-type-argument frame-live-p 0
internal-lisp-face-p 60 !wrong-type-argument frame-live-p $1
internal-lisp-face-p 61-84 !wrong-type-argument frame-live-p $2
internal-make-lisp-face 2-3,19-20,30-31,47-48 =[face unspecified unspecified unspecified unspecified unspecified unspecified unspecified ...]
internal-make-lisp-face 4,32 !wrong-type-argument symbolp 0
internal-make-lisp-face 5-18,21-29,33-46,49-84 !wrong-type-argument symbolp $1
internal-make-var-non-special 0 !wrong-number-of-arguments #<subr internal-make-var-non-special> 0
internal-make-var-non-special 1 !wrong-number-of-arguments #<subr internal-make-var-non-special> 2
internal-make-var-non-special 2-3,19-20 =nil
internal-make-var-non-special 4 !wrong-type-argument symbolp 0
internal-make-var-non-special 5-18,21-29 !wrong-type-argument symbolp $1
internal-merge-in-global-face 0 !wrong-number-of-arguments #<subr internal-merge-in-global-face> 0
internal-merge-in-global-face 1 !wrong-number-of-arguments #<subr internal-merge-in-global-face> 1
internal-merge-in-global-face 2 !wrong-number-of-arguments #<subr internal-merge-in-global-face> 3
internal-merge-in-global-face 3,58 !wrong-type-argument frame-live-p nil
internal-merge-in-global-face 4,59 !wrong-type-argument frame-live-p t
internal-merge-in-global-face 5,60 !wrong-type-argument frame-live-p 0
internal-merge-in-global-face 6-15,20-21,26 !wrong-type-argument frame-live-p $1
internal-merge-in-global-face 16-19,22-25,27-57,61-84 !wrong-type-argument frame-live-p $2
internal-set-alternative-font-family-alist 2 =nil
internal-set-alternative-font-family-alist 3 !wrong-type-argument listp t
internal-set-alternative-font-family-alist 4 !wrong-type-argument listp 0
internal-set-alternative-font-family-alist 5-20,24-29 !wrong-type-argument listp $1
internal-set-alternative-font-family-alist 21 !wrong-type-argument listp 1
internal-set-alternative-font-family-alist 23 !wrong-type-argument listp 2
internal-set-alternative-font-registry-alist 2 =nil
internal-set-alternative-font-registry-alist 3 !wrong-type-argument listp t
internal-set-alternative-font-registry-alist 4 !wrong-type-argument listp 0
internal-set-alternative-font-registry-alist 5-20,24-29 !wrong-type-argument listp $1
internal-set-alternative-font-registry-alist 21 !wrong-type-argument listp 1
internal-set-alternative-font-registry-alist 23 !wrong-type-argument listp 2
internal-set-font-selection-order 2 !error "Invalid font sort order"
internal-set-lisp-face-attribute 4 !error "Invalid face attribute name" t
internal-set-lisp-face-attribute 5,33 !wrong-type-argument symbolp 0
internal-set-lisp-face-attribute 6-19,22-30,34-46,49-111 !wrong-type-argument symbolp $1
internal-set-lisp-face-attribute 20-21 !error "Invalid face attribute name" $1
internal-set-lisp-face-attribute 31-32,47-48 !wrong-type-argument symbolp $2
internal-show-cursor 3,31 =nil
internal-show-cursor 4,32 !wrong-type-argument windowp t
internal-show-cursor 5,33 !wrong-type-argument windowp 0
internal-show-cursor 6-30,34-84 !wrong-type-argument windowp $1
internal-show-cursor-p 0,2 =t
internal-show-cursor-p 3 !wrong-type-argument windowp t
internal-show-cursor-p 4 !wrong-type-argument windowp 0
internal-show-cursor-p 5-29 !wrong-type-argument windowp $1
internal-stack-stats 0 =nil
