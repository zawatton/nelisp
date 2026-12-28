;;; par-cfn-spurious-errors.el --- arguments GNU accepts, and what it checks -*- lexical-binding: t; -*-

;; frame-font-cache and tool-bar-pixel-width are left out: GNU's answer
;; depends on its display support.
;; Each form is one cause found by test/robust-fuzz.py: a check GNU does not
;; make, one it makes and we did not, or checks made in another order.
(dolist (form '((internal-complete-buffer 0 0 0) (internal-complete-buffer "x" nil 0)
                (lread--substitute-object-in-subtree nil nil nil)
               
                (make-thread nil 1) (make-mutex t) (make-mutex 1)
                (check-coding-systems-region 1 1 1) (check-coding-systems-region "a" nil 1)
                (check-coding-systems-region 0 0 0) (check-coding-systems-region t t t)
                (window-line-height t) (window-line-height) (window-line-height 1 0)
               
               
                ;; get-variable-watchers of a non-symbol is left out: GNU segfaults.
                (barf-if-buffer-read-only t) (barf-if-buffer-read-only 1)
                (with-temp-buffer (insert "abc") (zlib-decompress-region 1 1))
                (with-temp-buffer (insert "abc") (compose-region-internal 1 1 t))
                (with-temp-buffer (insert "abc") (compose-region-internal 1 2 1.5))))
  (prin1 (cons form (condition-case err (list 'ok (eval form t)) (error err))))
  (terpri))
