(kill-and-yank nil "alpha beta
" 11 ("alpha beta") (1 2 1 2) nil)
(filter nil "ALPHA BETA
" 11 ("ALPHA BETA") (1 2 1 2) ((filter 1 11 delete)))
(reverse "alpha" " beta
" 1 nil (1 2 1 2) nil)
(marker "alpha" " beta
" 1 nil (1 2 1 2) nil)
(read-only buffer-read-only "alpha beta
" 1 nil (1 2 1 2) nil)
(properties (nil bold t) "WORDalpha beta
" 5 nil (1 2 1 2) ((handler 7 1 5)))
(exclude-all nil "WORDalpha beta
" 5 nil (1 2 1 2) nil)
(transform nil "ALPHAalpha beta
" 6 ("ALPHA") (1 2 1 2) (transform))
(drop nil "alpha beta
" 1 nil (1 2 1 2) nil)
(yank-transform nil "WORDalpha beta
" 5 nil (1 2 1 2) (transform))
(kill-new-advice nil "ALPHA BETA
" 11 ("ALPHA BETA") (1 2 1 2) (kill-new-advice))
(insert-for-yank-redefinition nil "WORDalpha beta
" 5 ("word") (1 2 1 2) nil)
