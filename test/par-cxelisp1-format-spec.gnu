simple "user list"
empty ""
literal "hello"
space-width "    x"
left-width "x    "
zero-width "00012"
precision "ab"
upper "ABC"
lower "abc"
truncate-left "def"
truncate-right "abc"
unknown-error (error error "Invalid format character: ‘%z’")
unknown-keep "%z"
unknown-delete "ab"
unknown-inherit "a%zb"
bad-percent (error error "Invalid format string")
split ("abc" "-" "42")
multibyte "λx"
unibyte "ab"
wrong-spec (error wrong-type-argument 42)
nonnumeric "12"
