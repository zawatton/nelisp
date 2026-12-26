("\\(?:bar\\|food?\\)" "\\(bar\\|foo\\)" 1 (error wrong-type-argument (list-or-vector-p "abc")) (error type-mismatch (7 "a")))
