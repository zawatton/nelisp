trim-empty ""
trim-all ""
trim-basic "abc"
trim-none "abc"
left "abc  "
right "  abc"
custom-left "abc"
custom-right "abc"
custom-both "abc"
custom-no-match "abc"
unicode " abc "
unibyte "abc"
left-nil (error wrong-type-argument (stringp nil))
wrong-regexp (error invalid-regexp ("Unmatched [ or [^"))
