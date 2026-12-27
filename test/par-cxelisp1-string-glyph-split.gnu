("" (ok nil))
("abc" (ok ("a" "b" "c")))
("a b" (ok ("a" " " "b")))
("λé" (ok ("λ" "é")))
("é" (ok ("é")))
("👍🏽" (ok ("👍🏽")))
("🇺🇸" (ok ("🇺🇸")))
("👨‍👩‍👧" (ok ("👨‍👩‍👧")))
("a
b" (ok ("a" "
" "b")))
("
" (ok ("" "
")))
("각" (ok ("각")))
("1️⃣" (ok ("1️⃣")))
((unibyte-string 65 66) (ok ("A" "B")))
(17 (error wrong-type-argument (sequencep 17)))
(nil (ok nil))
