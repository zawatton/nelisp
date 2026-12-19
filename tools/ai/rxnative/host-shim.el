;;; host-shim.el --- run the Lisp side of rxnative in GNU Emacs against refvm  -*- lexical-binding: t; -*-
;; Defines `nelisp--rx-exec' on top of the Lisp reference VM, then loads the
;; regexp library so `nlre-string-match' takes the native route.
(defun rxn--backward (prog string start lower capvec)
  "Reference backward search via anchored attempts bounded by START."
  (let ((cursor start) result)
    (while (and (>= cursor lower) (not result))
      (setq result (rxn-exec prog string cursor start t capvec))
      (setq cursor (1- cursor)))
    result))

(let ((root (expand-file-name "../../.." (file-name-directory load-file-name))))
  (load (expand-file-name "tools/ai/rxnative/refvm.el" root) nil t)
  (defvar nelisp-casetab--epoch 0)
  (defvar nelisp--current-buffer (current-buffer))
  (defvar nelisp-casetab--epoch-owner nil)
  (defun nelisp--rx-exec (prog string start limit flags capvec _scratch)
    (let* ((prepared (< flags 0))
           (flags (if (< flags 0) (- -1 flags) flags))
           (ng (aref prog 4))
           (r (cond ((and (/= 0 (logand (aref prog 9) 64)) (not prepared)) t)
                    ((< limit 0) (rxn--backward prog string start (- -1 limit) capvec))
                    (t (rxn-exec prog string start limit (= (mod flags 2) 1) capvec)))))
      (cond ((eq r t) t) ((null r) nil) ((null capvec) (car r))
            (t (let ((g 0) (caps (cdr r)))
                 (while (< g ng)
                   (let ((c (nth g caps)))
                     (aset capvec (* 2 g) (if c (car c) -1))
                     (aset capvec (1+ (* 2 g)) (if c (cdr c) -1)))
                   (setq g (1+ g)))
                 (+ (* (car r) 2147483648) (cdr (car (cdr r))))))))) 
  ;; The prelude builder evaluates this fragment lexically. Reproduce that
  ;; discipline on GNU too, including the syntax-cache setter closure.
  (let ((path (expand-file-name "lisp/nelisp-stdlib-regexp.el" root)))
    (with-temp-buffer
      (insert ";;; -*- lexical-binding: t; -*-\n")
      (insert-file-contents path)
      (let ((lexical-binding t)) (eval-buffer nil nil path))))
  ;; host: the canon memo is trivially the built-in one
  (setq nlre--translate-memo-buffer (current-buffer) nlre--translate-memo-epoch 0 nlre--translate-memo nil)
  (setq nelisp-casetab--epoch-owner (symbol-function 'set-case-table)))
(provide 'host-shim)
