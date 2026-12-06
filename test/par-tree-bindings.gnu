dynamic binding visible to bytecode ((20 21) 10)
throw restores binding after cleanup (30 30 10)
condition-case handler sees restored binding ((wrong-type-argument integerp invalid) 40 10)
explicit lexical alist and escaping closure ((51 50) 102 53 53)
