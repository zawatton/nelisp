R plain insert1              mod +1 chars +1 rel 0
R plain insert7              mod +3 chars +3 rel 0
R plain insert70             mod +7 chars +7 rel 0
R plain delete-char          mod +1 chars +1 rel 0
R plain delete-region1       mod +1 chars +1 rel 0
R plain delete-region3       mod +2 chars +2 rel 0
R plain insert end           mod +1 chars +1 rel 0
R plain replace prop         mod +3 chars +3 rel 0
R undo (("fgh" . -6) (9 . 12) 17)
R prop insert1               mod +1 chars +2 rel 0
R prop insert7               mod +3 chars +4 rel 0
R prop insert70              mod +7 chars +8 rel 0
R prop delete-char           mod +1 chars +2 rel 0
R prop delete-region1        mod +1 chars +2 rel 0
R prop delete-region3        mod +2 chars +3 rel 0
R prop insert end            mod +1 chars +2 rel 0
R prop replace prop          mod +3 chars +4 rel 0
R undo ((#("fgh" 0 3 (face bold)) . -6) (9 . 12) 17)
R hook insert1               mod +1 chars +1 rel 0
R hook insert7               mod +3 chars +3 rel 0
R hook insert70              mod +7 chars +7 rel 0
R hook delete-char           mod +1 chars +1 rel 0
R hook delete-region1        mod +1 chars +1 rel 0
R hook delete-region3        mod +2 chars +2 rel 0
R hook insert end            mod +1 chars +1 rel 0
R hook replace prop          mod +3 chars +3 rel 0
R undo (("fgh" . -6) (9 . 12) 17)
R undo insert1               mod +1 chars +1 rel 0
R undo insert7               mod +3 chars +3 rel 0
R undo insert70              mod +7 chars +7 rel 0
R undo delete-char           mod +1 chars +1 rel 0
R undo delete-region1        mod +1 chars +1 rel 0
R undo delete-region3        mod +2 chars +2 rel 0
R undo insert end            mod +1 chars +1 rel 0
R undo replace prop          mod +3 chars +3 rel 0
R undo (("fgh" . -6) (9 . 12) 17)
R all insert1                mod +1 chars +2 rel 0
R all insert7                mod +3 chars +4 rel 0
R all insert70               mod +7 chars +8 rel 0
R all delete-char            mod +1 chars +2 rel 0
R all delete-region1         mod +1 chars +2 rel 0
R all delete-region3         mod +2 chars +3 rel 0
R all insert end             mod +1 chars +2 rel 0
R all replace prop           mod +3 chars +4 rel 0
R undo (("fgh" . -6) (9 . 12) 17)
T nil (insert "ab" "cdefg") mod +5 chars +5
T nil (insert "" "xy") mod +2 chars +2
T nil (insert "") mod +0 chars +0
T nil (insert-char 97 1) mod +1 chars +1
T nil (insert-char 97 7) mod +3 chars +3
T nil (insert-char 97 70) mod +7 chars +7
T nil (delete-region 3 3) mod +0 chars +0
T nil (insert-and-inherit "1234") mod +3 chars +3
T nil (insert-before-markers "1234") mod +3 chars +3
T nil (delete-region 1 16) mod +4 chars +4
T nil (erase-buffer) mod +5 chars +5
T t (insert "ab" "cdefg") mod +5 chars +6
T t (insert "" "xy") mod +2 chars +3
T t (insert "") mod +0 chars +0
T t (insert-char 97 1) mod +1 chars +2
T t (insert-char 97 7) mod +3 chars +4
T t (insert-char 97 70) mod +7 chars +8
T t (delete-region 3 3) mod +0 chars +0
T t (insert-and-inherit "1234") mod +3 chars +4
T t (insert-before-markers "1234") mod +3 chars +4
T t (delete-region 1 16) mod +4 chars +5
T t (erase-buffer) mod +5 chars +6
U "one bar two" ((nil face bold 5 . 8) (#("foo" 0 3 (face bold)) . -5) (8 . 11))
U "one bar two" ((#("foo" 0 3 (face bold)) . -5) (8 . 11))
U "one a\\b two" ((nil face bold 5 . 8) (#("foo" 0 3 (face bold)) . -5) (8 . 11))
U "one a\\b two" ((#("foo" 0 3 (face bold)) . -5) (8 . 11))
U "one bar two" ((#("foo" 0 3 (face bold)) . -5) (8 . 11))
U "one  two" ((#("foo" 0 3 (face bold)) . -5) (8 . 8))
U "one barbarbar two" ((nil face bold 11 . 14) (#("foo" 0 3 (face bold)) . -5) (8 . 17))
M (1 1) +2 +2 "bzzz"
M (1 0) +1 +1 "zzz"
M (2 2) +3 +3 "bbzzz"
M (3 3) +3 +3 "bbbzzz"
M (4 1) +3 +3 "bzzz"
M (1 4) +3 +3 "bbbbzzz"
M (7 1) +4 +4 "bzzz"
M (3 0) +2 +2 "zzz"
M (0 3) +2 +2 "bbbzzz"
M (8 8) +5 +5 "bbbbbbbbzzz"
M (16 2) +5 +5 "bbzzz"
