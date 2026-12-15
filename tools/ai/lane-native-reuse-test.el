;;; lane-native-reuse-test.el --- changed pinned body with old native rows -*- lexical-binding: t; -*-
;; Run with GNU and with the actual standalone binary (bare and baked).
;; string-empty-p is pinned in compall2-pin.txt. Never regenerate its row here.
(defun lane-native-reuse--record ()
  (let ((fn (nelisp-nc--closure-list (symbol-function 'string-empty-p))))
    (gethash (nthcdr 3 fn) nelisp--fx-table)))
(let ((native (boundp 'nelisp-nc--table))
      (original (symbol-function 'string-empty-p)))
  (unwind-protect
      (progn
        (when native
          (unless (nelisp-nc--row 'string-empty-p) (error "Missing pinned row"))
          (nelisp--fx-register 'string-empty-p)
          (unless (and (vectorp (lane-native-reuse--record)) (< (aref (lane-native-reuse--record) 1) -16))
            (error "Control function did not run native")))
        ;; Same IR with a different constant: native code must read the live
        ;; operand, rather than treating the old row's empty string as frozen.
        (eval '(defun string-empty-p (string) (string= string "iteration-native")) t)
        (when native (nelisp--fx-register 'string-empty-p))
        (let ((a (string-empty-p "iteration-native")) (b (string-empty-p "")))
          (unless (and a (not b)) (error "Stale constant in native row"))
          (when native
            (unless (< (aref (lane-native-reuse--record) 1) -16)
              (error "Same-shape control did not exercise native reuse")))
          (princ "constant-change: (t nil)\n"))
        ;; Different IR: the old row must be rejected. The FX word VM runs
        ;; this definition; it is not necessarily a GNU byte-code function.
        (eval '(defun string-empty-p (string)
                 (if (stringp string) (+ (length string) 73) -9)) t)
        (when native
          (nelisp--fx-register 'string-empty-p)
          (unless (and (vectorp (lane-native-reuse--record)) (>= (aref (lane-native-reuse--record) 1) 0))
            (error "Changed body kept stale native row")))
        (unless (and (= (string-empty-p "abc") 76) (= (string-empty-p nil) -9))
          (error "Changed pinned body did not run"))
        (princ "shape-change: (76 -9)\n")
        (princ "NATIVE-REUSE-PASS\n"))
    (fset 'string-empty-p original)))
(kill-emacs 0)
