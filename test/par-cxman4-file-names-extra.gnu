("/tmp/a/b" "a" (wrong-number-of-arguments (file-name-concat 0)))
("name" "plain" (wrong-number-of-arguments (file-name-sans-versions 0)))
("/tmp/a" "plain" (wrong-number-of-arguments (file-name-sans-extension 0)))
("a.new" "plain.new" (wrong-number-of-arguments (file-name-with-extension 1)))
