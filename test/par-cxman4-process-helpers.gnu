("two\\ words" "''" (wrong-number-of-arguments (shell-quote-argument 0)))
(("echo" "two words") nil (wrong-number-of-arguments ((1 . 1) 0)))
(("one" "'two" "words'") nil (wrong-number-of-arguments (split-string-and-unquote 0)) (wrong-number-of-arguments (split-string-and-unquote 3)))
