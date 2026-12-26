(setq load-prefer-newer t max-lisp-eval-depth 100000)
(load "nelisp-standalone-build" nil t)
(let* ((print-length nil) (print-level nil) (print-gensym nil) (out (pop command-line-args-left))
  (low (if (fboundp 'nelisp-value-layout-lower) #'nelisp-value-layout-lower #'identity))
  (src (nelisp-standalone--applyfn-source)) (sp (nelisp-standalone--applyfn-split-units src)))
  (with-temp-file out
    (insert (format "%S\n" (nelisp-cc-fxir-native--closed-scalar-helpers)))
    (insert (format "%S\n" (nelisp-cc-fxir-native--closed-scalar-helpers (cdr nelisp-cc-fxir-native--source))))
    (dolist (u sp) (insert "UNIT\n") (dolist (f (cdr (nelisp-standalone--abi-box-split-source u))) (insert (format "%S\n" f))))))
