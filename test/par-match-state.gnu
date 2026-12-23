set-nil (nil nil nil (nil nil nil nil nil nil)) nil 1
set-one (nil (1 5) (1 5) (1 5 nil nil nil nil)) (1 5) 1
set-three (nil (1 9 2 4 5 8) (1 9 2 4 5 8) (1 9 2 4 5 8)) (1 9 2 4 5 8) 1
set-five (nil (1 9 2 3 3 4 4 5 5 6) (1 9 2 3 3 4 4 5 5 6) (1 9 2 3 3 4)) (1 9 2 3 3 4 4 5 5 6) 1
set-many (nil (1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18 19 20 21 22 23 24) (1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18 19 20 21 22 23 24) (1 2 3 4 5 6)) (1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18 19 20 21 22 23 24) 1
set-odd-1 (nil nil (1) (nil nil nil nil nil nil)) nil 1
set-odd-3 (nil (1 5) (1 5 7) (1 5 nil nil nil nil)) (1 5) 1
set-odd-5 (nil (1 5 2 3) (1 5 2 3 4) (1 5 2 3 nil nil)) (1 5 2 3) 1
set-nil-pair (nil (1 5 nil nil 2 3) (1 5 nil nil 2 3) (1 5 nil nil 2 3)) (1 5 nil nil 2 3) 1
set-all-nil (nil nil (nil nil nil nil) (nil nil nil nil nil nil)) nil 1
set-nil-single (nil (1 5) (1 5 nil 2 3) (1 5 nil nil nil nil)) (1 5) 1
set-nil-first (nil nil (nil 2 3) (nil nil nil nil nil nil)) nil 1
set-nil-second (ERROR wrong-type-argument integer-or-marker-p nil) nil 1
set-nil-end (nil (1 5) (1 5 nil) (1 5 nil nil nil nil)) (1 5) 1
set-reversed (nil (9 2 7 1) (9 2 7 1) (9 2 7 1 nil nil)) (9 2 7 1) 1
set-zero-negative (nil (0 0) (0 0 -3 -1) (0 0 nil nil nil nil)) (0 0) 1
set-negative-start (nil (nil nil 2 3) (-1 4 2 3) (nil nil 2 3 nil nil)) (nil nil 2 3) 1
set-past-end (nil (50 60) (50 60) (50 60 nil nil nil nil)) (50 60) 1
err-not-list (ERROR wrong-type-argument listp 5) nil 1
err-string (ERROR wrong-type-argument listp "ab") nil 1
err-vector (ERROR wrong-type-argument listp [1 2]) nil 1
err-dotted (ERROR wrong-type-argument listp 2) nil 1
err-dotted-pair (ERROR wrong-type-argument listp 3) nil 1
err-dotted-three (ERROR wrong-type-argument listp 4) nil 1
err-symbol (ERROR wrong-type-argument integer-or-marker-p a) nil 1
err-second-symbol (ERROR wrong-type-argument integer-or-marker-p b) nil 1
err-string-elt (ERROR wrong-type-argument integer-or-marker-p "x") nil 1
err-second-string (ERROR wrong-type-argument integer-or-marker-p "x") nil 1
err-float (ERROR wrong-type-argument integer-or-marker-p 1.5) nil 1
err-late (ERROR wrong-type-argument integer-or-marker-p x) (1 2 3 4) 1
err-t (ERROR wrong-type-argument integer-or-marker-p t) nil 1
err-keeps ((ERROR wrong-type-argument integer-or-marker-p x) (5 6 2 3)) (5 6 2 3) 1
set-buffer (nil (1 5 2 3 buffer-a) (1 5 2 3 buffer-a) (1 5 2 3 nil nil)) (1 5 2 3 buffer-a) 1
set-other-buffer (nil (1 5 buffer-b) (1 5 buffer-b) (1 5 nil nil nil nil)) (1 5 buffer-b) 1
set-buffer-only (nil (buffer-b) (buffer-b) (nil nil nil nil nil nil)) (buffer-b) 1
set-buffer-mid (nil (1 5 buffer-b) (1 5 buffer-b 2 3) (1 5 nil nil nil nil)) (1 5 buffer-b) 1
set-buffer-odd (ERROR wrong-type-argument integer-or-marker-p buffer-b) nil 1
set-buffer-nil-pair (nil (1 5 buffer-b) (1 5 nil nil buffer-b) (1 5 nil nil nil nil)) (1 5 buffer-b) 1
set-dead-buffer (nil (1 5 dead-buffer) (1 5 dead-buffer) (1 5 nil nil nil nil)) (1 5 dead-buffer) 1
set-markers (nil (2 7 3 4 buffer-a) ((marker 2 buffer-a) (marker 7 buffer-a) (marker 3 buffer-a) (marker 4 buffer-a)) (2 7 3 4 nil nil)) (2 7 3 4 buffer-a) 1
set-markers-mixed (nil (1 7 3 4 buffer-a) (1 (marker 7 buffer-a) (marker 3 buffer-a) 4) (1 7 3 4 nil nil)) (1 7 3 4 buffer-a) 1
set-markers-two-buffers (nil (2 7 buffer-a) ((marker 2 buffer-a) (marker 7 buffer-b)) (2 7 nil nil nil nil)) (2 7 buffer-a) 1
set-markers-other-buffer (nil (2 7 buffer-b) ((marker 2 buffer-b) (marker 7 buffer-b)) (2 7 nil nil nil nil)) (2 7 buffer-b) 1
set-markers-dead (nil (0 0 2 3) ((marker nil nil) (marker nil nil) 2 3) (0 0 2 3 nil nil)) (0 0 2 3) 1
set-markers-dead-end (nil (2 0) (2 (marker nil nil)) (2 0 nil nil nil nil)) (2 0) 1
set-markers-dead-start (nil (0 5) ((marker nil nil) 5) (0 5 nil nil nil nil)) (0 5) 1
set-markers-killed-buffer (nil (0 3) ((marker nil nil) 3) (0 3 nil nil nil nil)) (0 3) 1
set-markers-then-buffer (nil (2 7 buffer-b) ((marker 2 buffer-a) (marker 7 buffer-a) buffer-b) (2 7 nil nil nil nil)) (2 7 buffer-b) 1
reseat-t (nil (2 7 3 4 buffer-a) (nil nil nil 4) (2 7 3 4 nil nil)) (2 7 3 4 buffer-a) 1
reseat-nil (nil (2 7 buffer-a) ((marker 2 buffer-a) (marker 7 buffer-a)) (2 7 nil nil nil nil)) (2 7 buffer-a) 1
reseat-evaporate (nil (2 7 buffer-a) (nil nil) (2 7 nil nil nil nil)) (2 7 buffer-a) 1
reseat-buffer (nil (2 7 buffer-b) (nil nil buffer-b) (2 7 nil nil nil nil)) (2 7 buffer-b) 1
reseat-integers (nil (1 2 3 4) (1 2 3 4) (1 2 3 4 nil nil)) (1 2 3 4) 1
reseat-nil-pairs (nil (nil nil 7 9 buffer-a) (nil nil nil 9) (nil nil 7 9 nil nil)) (nil nil 7 9 buffer-a) 1
reseat-dead (nil (0 3) (nil 3) (0 3 nil nil nil nil)) (0 3) 1
reseat-marker-after (nil nil nil nil (2 7 buffer-a)) (2 7 buffer-a) 3
set-markers-same-twice (nil (3 3 buffer-a) ((marker 3 buffer-a) (marker 3 buffer-a)) (3 3 nil nil nil nil)) (3 3 buffer-a) 1
reseat-same-twice (nil (3 0 buffer-a) (nil nil) (3 0 nil nil nil nil)) (3 0 buffer-a) 1
reseat-shared-pairs (nil (2 7 0 0 buffer-a) (nil nil nil nil) (2 7 0 0 nil nil)) (2 7 0 0 buffer-a) 1
reseat-other-buffer (nil (2 7 buffer-b) (nil nil) (2 7 nil nil nil nil)) (2 7 buffer-b) 1
reseat-nil-buffer-pairs (nil (2 0 nil nil 0 9 buffer-a) (nil nil nil nil nil 9) (2 0 nil nil 0 9)) (2 0 nil nil 0 9 buffer-a) 1
reseat-objects ((nil nil) nil nil 7 (2 7 buffer-a)) (2 7 buffer-a) 3
set-markers-after-kill ((0 0)) (0 0) other-buffer
set-then-insert (2 4) (2 4) 3
search-then-replace-md ((5 8 6 8 buffer-a) ((marker 5 buffer-a) (marker 8 buffer-a) (marker 6 buffer-a) (marker 8 buffer-a))) (5 8 6 8 buffer-a) 3
md-integers (2 6 3 5 5 6 buffer-a) (2 6 3 5 5 6 buffer-a) 6
md-markers ((marker 2 buffer-a) (marker 6 buffer-a) (marker 3 buffer-a) (marker 5 buffer-a) (marker 5 buffer-a) (marker 6 buffer-a)) (2 6 3 5 5 6 buffer-a) 6
md-nil-integers nil nil 1
md-nil-markers nil nil 1
md-fresh-markers (nil t) (2 6 3 5 5 6 buffer-a) 6
md-markers-move (((marker 4 buffer-a) (marker 8 buffer-a) (marker 5 buffer-a) (marker 7 buffer-a) (marker 7 buffer-a) (marker 8 buffer-a)) (2 6 3 5 5 6 buffer-a)) (2 6 3 5 5 6 buffer-a) 3
md-string ((1 3 2 3) (1 3 2 3)) (1 3 2 3) 1
md-string-nil-group ((0 3 nil nil 2 3)) (0 3 nil nil 2 3) 1
md-string-trailing-nil ((0 2)) (0 2) 1
md-reuse-short-nil (t ((marker 2 buffer-a) (marker 6 buffer-a) (marker 3 buffer-a) (marker 5 buffer-a) (marker 5 buffer-a) (marker 6 buffer-a)) ((marker 2 buffer-a) (marker 6 buffer-a) (marker 3 buffer-a) (marker 5 buffer-a) (marker 5 buffer-a) (marker 6 buffer-a))) (2 6 3 5 5 6 buffer-a) 6
md-reuse-equal-nil (t ((marker 2 buffer-a) (marker 6 buffer-a) (marker 3 buffer-a) (marker 5 buffer-a) (marker 5 buffer-a) (marker 6 buffer-a) nil nil nil) ((marker 2 buffer-a) (marker 6 buffer-a) (marker 3 buffer-a) (marker 5 buffer-a) (marker 5 buffer-a) (marker 6 buffer-a) nil nil nil)) (2 6 3 5 5 6 buffer-a) 6
md-reuse-long-nil (t ((marker 2 buffer-a) (marker 6 buffer-a) (marker 3 buffer-a) (marker 5 buffer-a) (marker 5 buffer-a) (marker 6 buffer-a) nil nil nil nil nil nil nil) ((marker 2 buffer-a) (marker 6 buffer-a) (marker 3 buffer-a) (marker 5 buffer-a) (marker 5 buffer-a) (marker 6 buffer-a) nil nil nil nil nil nil nil)) (2 6 3 5 5 6 buffer-a) 6
md-reuse-empty-nil (nil ((marker 2 buffer-a) (marker 6 buffer-a) (marker 3 buffer-a) (marker 5 buffer-a) (marker 5 buffer-a) (marker 6 buffer-a)) nil) (2 6 3 5 5 6 buffer-a) 6
md-reuse-symbols-nil (t ((marker 2 buffer-a) (marker 6 buffer-a) (marker 3 buffer-a) (marker 5 buffer-a) (marker 5 buffer-a) (marker 6 buffer-a)) ((marker 2 buffer-a) (marker 6 buffer-a) (marker 3 buffer-a) (marker 5 buffer-a) (marker 5 buffer-a) (marker 6 buffer-a))) (2 6 3 5 5 6 buffer-a) 6
md-reuse-short-t (t (2 6 3 5 5 6 buffer-a) (2 6 3 5 5 6 buffer-a)) (2 6 3 5 5 6 buffer-a) 6
md-reuse-equal-t (t (2 6 3 5 5 6 buffer-a nil nil) (2 6 3 5 5 6 buffer-a nil nil)) (2 6 3 5 5 6 buffer-a) 6
md-reuse-long-t (t (2 6 3 5 5 6 buffer-a nil nil nil nil nil nil) (2 6 3 5 5 6 buffer-a nil nil nil nil nil nil)) (2 6 3 5 5 6 buffer-a) 6
md-reuse-empty-t (nil (2 6 3 5 5 6 buffer-a) nil) (2 6 3 5 5 6 buffer-a) 6
md-reuse-symbols-t (t (2 6 3 5 5 6 buffer-a) (2 6 3 5 5 6 buffer-a)) (2 6 3 5 5 6 buffer-a) 6
md-reuse-markers (nil ((marker 2 buffer-a) (marker 6 buffer-a) (marker 3 buffer-a) (marker 5 buffer-a) (marker 5 buffer-a) (marker 6 buffer-a) nil nil nil) (marker 9 buffer-a)) (2 6 3 5 5 6 buffer-a) 6
md-reuse-markers-reseat ((2 6 3 5 5 6 buffer-a) nil nil nil) (2 6 3 5 5 6 buffer-a) 6
md-reuse-markers-no-reseat ((2 6 3 5 5 6 buffer-a nil nil nil) 9) (2 6 3 5 5 6 buffer-a) 6
md-reuse-not-list (2 6 3 5 5 6 buffer-a) (2 6 3 5 5 6 buffer-a) 6
md-reuse-dotted (2 6 3 5 5 6 buffer-a) (2 6 3 5 5 6 buffer-a) 6
md-other-buffer ((2 6 3 5 5 6 buffer-a) ((marker 2 buffer-a) (marker 6 buffer-a) (marker 3 buffer-a) (marker 5 buffer-a) (marker 5 buffer-a) (marker 6 buffer-a))) (2 6 3 5 5 6 buffer-a) 6
md-killed-buffer ((3 5 dead-buffer) ((marker nil nil) (marker nil nil))) (3 5 dead-buffer) 1
md-arity ((0 . 3) (1 . 2)) nil 1
save-empty (nil "abcdefghij" (2 6 3 5 5 6 buffer-a)) (2 6 3 5 5 6 buffer-a) 6
save-search (1 "abcdefghij" (2 6 3 5 5 6 buffer-a)) (2 6 3 5 5 6 buffer-a) 9
save-insert-before ((2 6 3 5 5 6 buffer-a) "XXabcdefghij" (4 8 5 7 7 8 buffer-a)) (4 8 5 7 7 8 buffer-a) 3
save-insert-at-start (nil "aXXbcdefghij" (2 8 5 7 7 8 buffer-a)) (2 8 5 7 7 8 buffer-a) 4
save-insert-inside (nil "abXXcdefghij" (2 8 3 7 7 8 buffer-a)) (2 8 3 7 7 8 buffer-a) 5
save-insert-at-end (nil "abcdeXXfghij" (2 6 3 5 5 6 buffer-a)) (2 6 3 5 5 6 buffer-a) 8
save-insert-after (nil "abcdefghXXij" (2 6 3 5 5 6 buffer-a)) (2 6 3 5 5 6 buffer-a) 11
save-delete-before (nil "bcdefghij" (1 5 2 4 4 5 buffer-a)) (1 5 2 4 4 5 buffer-a) 5
save-delete-over (nil "j" (1 1 1 1 1 1 buffer-a)) (1 1 1 1 1 1 buffer-a) 1
save-delete-inside (nil "abdefghij" (2 5 3 4 4 5 buffer-a)) (2 5 3 4 4 5 buffer-a) 5
save-nil-match (nil "abcdefghij" nil) nil 1
save-string-match ((0 1) "abcdefghij" (1 3 2 3)) (1 3 2 3) 1
save-string-match-insert (nil "XXabcdefghij" (1 3 2 3)) (1 3 2 3) 3
save-nil-group (nil "XXabcdefghij" (4 8 5 7 7 8 buffer-a)) (4 8 5 7 7 8 buffer-a) 3
save-empty-match (nil "abXXcdefghij" (3 3 buffer-a)) (3 3 buffer-a) 5
save-throw (thrown "Xabcdefghij" (3 7 4 6 6 7 buffer-a)) (3 7 4 6 6 7 buffer-a) 2
save-error ((ERROR error "boom") "Xabcdefghij" (3 7 4 6 6 7 buffer-a)) (3 7 4 6 6 7 buffer-a) 2
save-kill-buffer (killed dead (0 0 0 0 0 0)) (0 0 0 0 0 0) other-buffer
save-switch-buffer (2 "abcdefghij" (2 6 3 5 5 6 buffer-a)) (2 6 3 5 5 6 buffer-a) other-buffer
save-nested ((6 8 buffer-a) "YXabcdefghij" (4 8 5 7 7 8 buffer-a)) (4 8 5 7 7 8 buffer-a) 11
save-value ((1 2) "abcdefghij" (2 6 3 5 5 6 buffer-a)) (2 6 3 5 5 6 buffer-a) 6
save-macro-value (b 9) (2 6 3 5 5 6 buffer-a) 9
save-narrowed (nil "XXabcdefghij" (4 7 5 7 buffer-a)) (4 7 5 7 buffer-a) 3
save-multibyte ((4 6 5 6 buffer-a) "う") (4 6 5 6 buffer-a) 3
save-other-buffer-match (nil "Xabcdefghij" (2 4 3 4 buffer-b)) (2 4 3 4 buffer-b) 2
save-gc (nil "YXXabcdefghij" (5 9 6 8 8 9 buffer-a)) (5 9 6 8 8 9 buffer-a) 2
save-many ((2 6 3 5 5 6 buffer-a) "Zabcdefghij" (3 7 4 6 6 7 buffer-a)) (3 7 4 6 6 7 buffer-a) 2
md-markers-edit-at-marker (((marker 1 buffer-a) (marker 6 buffer-a) (marker 3 buffer-a) (marker 5 buffer-a) (marker 5 buffer-a) (marker 6 buffer-a)) (nil nil nil nil nil nil) (t t t t t t) (marker marker marker marker marker marker)) (2 6 3 5 5 6 buffer-a) 2
md-markers-past-end (((marker 1 buffer-a) (marker 11 buffer-a) (marker 1 buffer-a) (marker 3 buffer-a)) (1 40 0 3 buffer-a)) (1 40 0 3 buffer-a) 1
md-after-erase (((marker 1 buffer-a) (marker 1 buffer-a) (marker 1 buffer-a) (marker 1 buffer-a) (marker 1 buffer-a) (marker 1 buffer-a))) (2 6 3 5 5 6 buffer-a) 1
md-reuse-markers-exact ((t 6 ((marker 2 buffer-a) (marker 6 buffer-a) (marker 3 buffer-a) (marker 5 buffer-a) (marker 5 buffer-a) (marker 6 buffer-a)) (x x x x x x) nil) (t 6 ((marker 2 buffer-a) (marker 6 buffer-a) (marker 3 buffer-a) (marker 5 buffer-a) (marker 5 buffer-a) (marker 6 buffer-a)) ((marker 2 buffer-a) (marker 6 buffer-a) (marker 3 buffer-a) (marker 5 buffer-a) (marker 5 buffer-a) (marker 6 buffer-a)) nil)) (2 6 3 5 5 6 buffer-a) 6
md-reuse-markers-short ((t 6 ((marker 2 buffer-a) (marker 6 buffer-a) (marker 3 buffer-a) (marker 5 buffer-a) (marker 5 buffer-a) (marker 6 buffer-a)) (x x) nil) (t 6 ((marker 2 buffer-a) (marker 6 buffer-a) (marker 3 buffer-a) (marker 5 buffer-a) (marker 5 buffer-a) (marker 6 buffer-a)) ((marker 2 buffer-a) (marker 6 buffer-a) (marker 3 buffer-a) (marker 5 buffer-a) (marker 5 buffer-a) (marker 6 buffer-a)) nil)) (2 6 3 5 5 6 buffer-a) 6
md-reuse-markers-long ((t 9 ((marker 2 buffer-a) (marker 6 buffer-a) (marker 3 buffer-a) (marker 5 buffer-a) (marker 5 buffer-a) (marker 6 buffer-a) nil nil nil) (x x x x x x x x x) nil) (t 6 ((marker 2 buffer-a) (marker 6 buffer-a) (marker 3 buffer-a) (marker 5 buffer-a) (marker 5 buffer-a) (marker 6 buffer-a)) ((marker 2 buffer-a) (marker 6 buffer-a) (marker 3 buffer-a) (marker 5 buffer-a) (marker 5 buffer-a) (marker 6 buffer-a)) nil)) (2 6 3 5 5 6 buffer-a) 6
md-reuse-integers ((t 7 (2 6 3 5 5 6 buffer-a) (x x x x) nil) (t 7 (2 6 3 5 5 6 buffer-a) ((marker 2 buffer-a) (marker 6 buffer-a) (marker 3 buffer-a) (marker 5 buffer-a) (marker 5 buffer-a) (marker 6 buffer-a)) nil)) (2 6 3 5 5 6 buffer-a) 6
md-reseat-exact ((t 6 ((marker 2 buffer-a) (marker 6 buffer-a) (marker 3 buffer-a) (marker 5 buffer-a) (marker 5 buffer-a) (marker 6 buffer-a)) (x x x x x x) nil) (t 6 ((marker 2 buffer-a) (marker 6 buffer-a) (marker 3 buffer-a) (marker 5 buffer-a) (marker 5 buffer-a) (marker 6 buffer-a)) ((marker nil nil) (marker nil nil) (marker nil nil) (marker nil nil) (marker nil nil) (marker nil nil)) nil)) (2 6 3 5 5 6 buffer-a) 6
md-reseat-short ((t 6 ((marker 2 buffer-a) (marker 6 buffer-a) (marker 3 buffer-a) (marker 5 buffer-a) (marker 5 buffer-a) (marker 6 buffer-a)) (x x) nil) (t 6 ((marker 2 buffer-a) (marker 6 buffer-a) (marker 3 buffer-a) (marker 5 buffer-a) (marker 5 buffer-a) (marker 6 buffer-a)) ((marker nil nil) (marker nil nil) (marker nil nil) (marker nil nil) (marker nil nil) (marker nil nil)) nil)) (2 6 3 5 5 6 buffer-a) 6
md-reseat-long ((t 9 ((marker 2 buffer-a) (marker 6 buffer-a) (marker 3 buffer-a) (marker 5 buffer-a) (marker 5 buffer-a) (marker 6 buffer-a) nil nil nil) (x x x x x x x x x) nil) (t 6 ((marker 2 buffer-a) (marker 6 buffer-a) (marker 3 buffer-a) (marker 5 buffer-a) (marker 5 buffer-a) (marker 6 buffer-a)) ((marker nil nil) (marker nil nil) (marker nil nil) (marker nil nil) (marker nil nil) (marker nil nil)) nil)) (2 6 3 5 5 6 buffer-a) 6
md-reseat-integers ((t 7 (2 6 3 5 5 6 buffer-a) (x x x x) nil) (t 7 (2 6 3 5 5 6 buffer-a) ((marker nil nil) (marker nil nil) (marker nil nil) (marker nil nil) (marker nil nil) (marker nil nil)) nil)) (2 6 3 5 5 6 buffer-a) 6
md-reseat-moves (((marker nil nil) (marker nil nil) (marker nil nil) (marker nil nil) (marker nil nil) (marker nil nil)) ((marker 4 buffer-a) (marker 8 buffer-a) (marker 5 buffer-a) (marker 7 buffer-a) (marker 7 buffer-a) (marker 8 buffer-a))) (2 6 3 5 5 6 buffer-a) 3
md-reuse-no-reseat-old-moves (((marker 4 buffer-a) (marker 8 buffer-a) (marker 5 buffer-a) (marker 7 buffer-a) (marker 7 buffer-a) (marker 8 buffer-a)) ((marker 4 buffer-a) (marker 8 buffer-a) (marker 5 buffer-a) (marker 7 buffer-a) (marker 7 buffer-a) (marker 8 buffer-a))) (2 6 3 5 5 6 buffer-a) 3
md-reseat-string ((1 3 2 3 nil nil) ((marker nil nil) (marker nil nil) (marker nil nil) (marker nil nil) (marker nil nil) (marker nil nil))) (1 3 2 3) 6
md-reseat-foreign-buffer (((marker 2 buffer-a) (marker 6 buffer-a) (marker 3 buffer-a) (marker 5 buffer-a) (marker 5 buffer-a) (marker 6 buffer-a)) ((marker nil nil) (marker nil nil) (marker nil nil) 7 nil)) (2 6 3 5 5 6 buffer-a) 6
md-reseat-nothing-searched ((nil nil) 2) nil 1
look-hit (t (1 4 buffer-a)) (1 4 buffer-a) 1
look-miss (nil nil) nil 1
look-middle (t (3 6 4 5 buffer-a)) (3 6 4 5 buffer-a) 3
look-end (t (6 7 buffer-a)) (6 7 buffer-a) 6
look-at-eob (t (7 7 buffer-a)) (7 7 buffer-a) 7
look-empty-buffer (t (1 1 buffer-a)) (1 1 buffer-a) 1
look-bol (t (4 6 buffer-a)) (4 6 buffer-a) 4
look-eol (t (2 3 buffer-a)) (2 3 buffer-a) 2
look-groups (t (1 10 1 4 5 10 buffer-a)) (1 10 1 4 5 10 buffer-a) 1
look-unmatched-group (t (1 3 nil nil 2 3 buffer-a)) (1 3 nil nil 2 3 buffer-a) 1
look-many-groups (t (1 11 1 2 2 3 3 4 4 5 5 6 6 7 7 8 8 9 9 10 10 11 buffer-a)) (1 11 1 2 2 3 3 4 4 5 5 6 6 7 7 8 8 9 9 10 10 11 buffer-a) 1
look-org (t (1 23 1 2 3 7 8 12 13 23 buffer-a)) (1 23 1 2 3 7 8 12 13 23 buffer-a) 1
look-narrow-end (nil nil) nil 1
look-narrow-eob (t (1 4 buffer-a)) (1 4 buffer-a) 1
look-narrow-bob (t (4 7 buffer-a)) (4 7 buffer-a) 4
look-narrow-caret (t (4 7 buffer-a)) (4 7 buffer-a) 4
look-narrow-word (t (4 7 buffer-a)) (4 7 buffer-a) 4
look-fold-on (t (1 7 buffer-a)) (1 7 buffer-a) 1
look-fold-off (nil nil) nil 1
look-fold-upper-pattern (t (1 4 buffer-a)) (1 4 buffer-a) 1
look-fold-class (t (1 4 buffer-a)) (1 4 buffer-a) 1
look-nofold-class (nil nil) nil 1
look-multibyte (t (2 5 3 4 buffer-a)) (2 5 3 4 buffer-a) 2
look-multibyte-class (t (1 6 3 6 buffer-a)) (1 6 3 6 buffer-a) 1
look-multibyte-before (t (7 12 8 9 buffer-a)) (7 12 8 9 buffer-a) 7
look-multibyte-fold (t (1 3 buffer-a)) (1 3 buffer-a) 1
look-multibyte-dot (t (1 4 buffer-a)) (1 4 buffer-a) 1
look-eight-bit (t (1 4 2 3 buffer-a)) (1 4 2 3 buffer-a) 1
look-syntax-word (t (1 4 buffer-a)) (1 4 buffer-a) 1
look-syntax-symbol (t (1 8 buffer-a)) (1 8 buffer-a) 1
look-syntax-space (t (1 4 buffer-a)) (1 4 buffer-a) 1
look-syntax-not (t (1 4 buffer-a)) (1 4 buffer-a) 1
look-word-bound (t (1 4 buffer-a)) (1 4 buffer-a) 1
look-symbol-bound (t (1 8 buffer-a)) (1 8 buffer-a) 1
look-not-symbol-bound (nil nil) nil 1
look-category (t (1 4 buffer-a)) (1 4 buffer-a) 1
look-class-named (t (1 5 buffer-a)) (1 5 buffer-a) 1
look-class-word (t (1 3 buffer-a)) (1 3 buffer-a) 1
look-point-hit (t (1 4 buffer-a)) (1 4 buffer-a) 1
look-point-mid (nil nil) nil 2
look-point-after (nil nil) nil 1
look-backref (t (1 5 1 3 buffer-a)) (1 5 1 3 buffer-a) 1
look-interval (t (1 4 buffer-a)) (1 4 buffer-a) 1
look-lazy (t (1 2 buffer-a)) (1 2 buffer-a) 1
look-newline (t (1 5 buffer-a)) (1 5 buffer-a) 1
look-inhibit (t (2 3)) (2 3) 1
look-inhibit-nil (t (1 4 1 4 buffer-a)) (1 4 1 4 buffer-a) 1
look-inhibit-var (t nil (2 3)) (2 3) 1
look-miss-keeps (nil (2 3)) (2 3) 1
look-arity ((1 . 2) (1 . 1)) nil 1
look-p (t nil (2 3)) (2 3) 1
look-repeat (t (1 4 2 4 buffer-a) t (4 7 5 7 buffer-a) nil (4 7 5 7 buffer-a)) (4 7 5 7 buffer-a) 2
look-repeat-mutated (t nil t) (1 4 buffer-a) 1
look-repeat-fold-toggle (t nil t) (1 4 buffer-a) 1
look-repeat-syntax-change (2 4 2) (1 2 buffer-a) 1
look-repeat-other-buffer (t (1 4 3 4 buffer-a) (t (1 4 3 4 buffer-b)) (1 4 3 4 buffer-b)) (1 4 3 4 buffer-b) 1
look-equal-regexps (t t nil) (1 3 buffer-a) 1
look-propertized-regexp (t (1 4 buffer-a)) (1 4 buffer-a) 1
look-text-properties (t (1 4 buffer-a)) (1 4 buffer-a) 1
look-syntax-property (4 2) (1 2 buffer-a) 1
look-translate-table (t t) (1 4 buffer-a) 1
look-gap (t (1 10 buffer-a)) (1 10 buffer-a) 1
look-unibyte (t (1 4 2 3 buffer-a)) (1 4 2 3 buffer-a) 1
look-killed-gap (t (1 1 buffer-a)) (1 1 buffer-a) 1
err-look-number (ERROR wrong-type-argument stringp 5) (2 3) 1
err-look-open-group (ERROR invalid-regexp "Unmatched ( or \\(") (2 3) 1
err-look-close-group (ERROR invalid-regexp "Unmatched ) or \\)") (2 3) 1
err-look-open-set (ERROR invalid-regexp "Unmatched [ or [^") (2 3) 1
err-look-trailing (ERROR invalid-regexp "Trailing backslash") (2 3) 1
look-after-error (t (1 3 buffer-a)) (1 3 buffer-a) 1
