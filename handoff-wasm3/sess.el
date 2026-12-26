(setq load-prefer-newer t)
(dolist (d '("scripts" "src" "lisp")) (add-to-list 'load-path (expand-file-name d "/home/user/nelisp")))
(setq default-directory "/home/user/nelisp/")
(load "nelisp-wasm-build")
