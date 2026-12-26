cl-the-int 42
cl-the-error (error wrong-type-argument (integer "abc" "abc"))
cl-the-side-effect (1 1)
cl-function-keywords (42 :a)
cl-function-defaults (3 nil)
cl-function-unknown-key (error error ("Keyword argument :b not one of nil"))
cl-function-allow-other 2
cl-function-rest (error error ("Keyword argument :z not one of (:y)"))
cl-return 4
cl-return-from 3
interpreted-compiled (5 5)
interpreted-compiled-key (7 7)
