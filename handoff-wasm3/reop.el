(let ((nelisp-aot-compiler--arch 'x86_64) (nelisp-aot-compiler--abi 'sysv) (nelisp-aot-compiler--allow-external-user-calls t))
  (puthash "reader-float.o" (nelisp-aot-compiler--collect-defuns (nelisp-aot-compiler--parse nelisp-wasm-unit-operations nil)) nelisp-wasm-build--defuns))
