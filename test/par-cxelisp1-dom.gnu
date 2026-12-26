tag html
attributes ((id . "p1") (class . "lead"))
children ((p ((id . "p1") (class . "lead")) "Hello" (b nil "world")) (p ((id . "p2") (class . "lead next")) "Again") "tail")
non-text ((p ((id . "p1") (class . "lead")) "Hello" (b nil "world")) (p ((id . "p2") (class . "lead next")) "Again"))
attr "lead"
missing attr nil
child-by-tag p
by-tag (p p)
by-id (p)
by-class 2
elements 1
text "Hello"
texts sep "Hello/world/Again/tail"
inner-text "HelloworldAgaintail"
strings ("Hello" "world" "Again" "tail")
search (b)
parent nil
previous sibling t
new node (x ((id . "x")) "y")
append child x
set remove attr ("T" nil)
