LIVE (20 23 t tail (read1-id tail))
SHIFTED (23 26 t tail (read1-id tail)) read-only=t
MOVED (8 12 t tail (read1-id tail))
DELETED (nil nil nil tail (read1-id tail))
(wrong-type-argument overlayp 42)
(wrong-type-argument overlayp a)
(wrong-type-argument overlayp nil)
(wrong-type-argument overlayp "x")
(wrong-type-argument overlayp (1 2))
TIES (first second) (second first) second empty
IN (3 3) (first empty)
IN (2 3) (first)
IN (3 4) (first empty second)
IN (6 7) (trailing)
IN (7 7) (trailing)
IN (8 7) nil
CHANGES 0 2 1
CHANGES 1 2 1
CHANGES 2 3 1
CHANGES 3 5 2
CHANGES 4 5 3
CHANGES 6 7 5
CHANGES 7 7 6
CHANGES 8 7 7
ADVANCE ((2 7 t first (read1-id first)) (4 8 t second (read1-id second)) (3 4 t empty (priority 10 read1-id empty)))
NIL CATEGORY inherited inherited inherited
EMPTY CHANGES 0 1 1
EMPTY CHANGES 1 4 1
EMPTY CHANGES 2 4 1
EMPTY CHANGES 4 7 1
EMPTY CHANGES 5 7 4
EMPTY CHANGES 7 7 4
EMPTY CHANGES 8 7 7
WINDOW (narrow wide) (wide) (narrow wide)
WINDOW POS PROPERTY wide wide
WINDOW CHAR PROPERTY wide narrow
DEAD WINDOW nil nil window-live-p
