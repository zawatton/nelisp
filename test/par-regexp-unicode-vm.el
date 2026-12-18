;;; par-regexp-unicode-vm.el --- Direct native Unicode VM parity -*- lexical-binding: t; -*-
(let ((process-environment (copy-sequence process-environment)))
  (when (fboundp 'nelisp--rx-exec) (setenv "RX_MB_NATIVE" "1"))
  (load (expand-file-name "../tools/ai/rxnative/test-multibyte.el"
                          (file-name-directory load-file-name)) nil t))
