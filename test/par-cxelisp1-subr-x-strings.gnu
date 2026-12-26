trim-default "abc"
trim-empty ""
trim-spaces ""
trim-tabs "abc"
trim-newlines "abc"
trim-custom "abcxx"
trim-left-only "xxabc"
trim-right-only "abcxx"
trim-multibyte "λ"
trim-unibyte "abc"
trim-wrong-string (error wrong-type-argument (stringp 12))
trim-wrong-regexp (error wrong-type-argument (sequencep 12))
prefix-hit "fix"
prefix-exact ""
prefix-empty "abc"
prefix-miss "abc"
prefix-short "pre"
prefix-case "abc"
prefix-multibyte "x"
prefix-unibyte "bc"
prefix-wrong1 (error wrong-type-argument (sequencep 1))
prefix-wrong2 (error wrong-type-argument (sequencep 1))
prefix-nil nil
suffix-hit "pre"
suffix-exact ""
suffix-empty "abc"
suffix-miss "abc"
suffix-long "pre"
suffix-case "abc"
suffix-multibyte "x"
suffix-unibyte "bc"
suffix-wrong1 (error wrong-type-argument (sequencep 1))
suffix-wrong2 (error wrong-type-argument (sequencep 1))
suffix-nil nil
