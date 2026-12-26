("two\\ words" "''" (wrong-number-of-arguments ((1 . 2) 0)))
(("echo" "two words") nil (wrong-number-of-arguments ((1 . 1) 0)))
(("one" "'two" "words'") nil (wrong-number-of-arguments ((1 . 2) 0)) (wrong-number-of-arguments ((1 . 2) 3)))
