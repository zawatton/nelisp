("two\\ words" "''" (wrong-number-of-arguments (0)))
(("echo" "two words") nil (wrong-number-of-arguments (0)))
(("one" "'two" "words'") nil (wrong-number-of-arguments (0)) (wrong-number-of-arguments (3)))
