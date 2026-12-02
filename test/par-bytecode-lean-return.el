;;; par-bytecode-lean-return.el --- Threaded return and debug exit -*- lexical-binding: t; -*-

(defvar par-lean-return-binding :outside)

;; Build real bytecode in both versions of the fixture, including the
;; source-loaded row. The middle frame owns no bindings or handlers.
(let* ((thrower (make-byte-code 0 (unibyte-string 192 193 194 34 135)
                                '[throw par-lean-return :escaped] 3))
       (middle (make-byte-code 0 (unibyte-string 192 32 135)
                               (vector thrower) 1))
       (binding-log nil))
  (prin1
   (list (catch 'par-lean-return
           (let ((par-lean-return-binding :inside))
             (unwind-protect (funcall middle)
               (setq binding-log par-lean-return-binding))))
         binding-log par-lean-return-binding))
  (terpri))

(let* ((leaf (make-byte-code 0 (unibyte-string 192 193 194 195 35 136 196 135)
                             '[backtrace-debug 0 t par-lean-return-leaf :value] 4))
       (middle (make-byte-code 0 (unibyte-string 192 32 193 68 135)
                               '[par-lean-return-leaf :middle] 2))
       (caller (make-byte-code 0 (unibyte-string 192 32 193 68 135)
                               (vector middle :caller) 2))
       (debugger (lambda (event value) (list event value))))
  (unwind-protect
      (progn
        (fset 'par-lean-return-leaf leaf)
        (prin1 (funcall caller))
        (terpri))
    (fmakunbound 'par-lean-return-leaf)))

;; A deep return consumes the saved continuation. The following call
;; must publish a fresh continuation before the middle frame returns.
(let* ((leaf (make-byte-code 0 (unibyte-string 192 135) '[:leaf] 1))
       (middle (make-byte-code 0 (unibyte-string 192 32 193 32 68 135)
                               (vector leaf leaf) 2))
       (caller (make-byte-code 0 (unibyte-string 192 32 193 32 68 135)
                               (vector middle middle) 2)))
  (prin1 (funcall caller))
  (terpri))
