;;; nelisp-bytecode-verify-audit.el --- read-only audit of the byte-code checker -*- lexical-binding: t; -*-
;; Runs `nelisp--byte-code-verify' over every byte-code object reachable from the symbols of the
;; running image (function, value and plist cells, conses, vectors, records, hash tables, and the
;; constants of other byte-code objects: closures, macros, advice).  Prints the count passed and each
;; reject with its reason.  Needs a binary built with NELISP_BCVERIFY=1.  Changes nothing.
;;   ./target/nelisp --cold-load-from build/nemacs-runtime.dump --eval '(progn (nemacs-runtime-dump-reinit) (load "tools/nelisp-bytecode-verify-audit.el" nil t t))'
(defconst nelisp-bcv-audit--reasons
  '((1 . not-bytecode) (2 . template-not-fixnum) (3 . template-invalid) (4 . stack-size-invalid)
    (5 . code-not-string) (6 . empty-code) (7 . constants-not-vector) (8 . invalid-opcode)
    (9 . operand-outside-string) (10 . constant-index) (11 . jump-outside) (12 . jump-not-start)
    (13 . initial-depth) (14 . underflow) (15 . overflow) (16 . depth-mismatch) (17 . falls-off-end)
    (18 . switch-no-constant) (19 . switch-table-unreadable) (21 . switch-entered-by-jump)
    (22 . switch-budget) (23 . scratch-unavailable)))
(defun nelisp-bcv-audit ()
  (let ((seen (make-hash-table :test 'eq)) (stack nil) (nbc 0) (npass 0) (rejects nil)
        (bytes 0) (visited 0) (owner nil))
    (cl-flet ((push-obj (o where)
                (when (and o (not (symbolp o)) (not (numberp o)) (not (stringp o)) (not (gethash o seen)))
                  (puthash o t seen) (push (cons o where) stack))))
      (mapatoms (lambda (s)
                  (when (boundp s) (push-obj (symbol-value s) s))
                  (when (fboundp s) (push-obj (symbol-function s) s))
                  (push-obj (symbol-plist s) s)))
      (while stack
        (let* ((e (pop stack)) (o (car e)) (where (cdr e)))
          (setq visited (1+ visited))
          (cond ((byte-code-function-p o)
                 (setq nbc (1+ nbc))
                 (when (stringp (aref o 1)) (setq bytes (+ bytes (length (aref o 1)))))
                 (let ((r (nelisp--byte-code-verify o)))
                   (if (eq r 0) (setq npass (1+ npass))
                     (push (list where (logand r 255) (/ r 256)) rejects)))
                 (push-obj (aref o 2) where) (push-obj (aref o 0) where))
                ((consp o) (push-obj (car o) where) (push-obj (cdr o) where))
                ((vectorp o) (dotimes (i (length o)) (push-obj (aref o i) where)))
                ((hash-table-p o) (maphash (lambda (k v) (push-obj k where) (push-obj v where)) o))
                ((recordp o) (dotimes (i (length o)) (push-obj (aref o i) where)))))))
    (ignore owner)
    (princ (format "objects visited %d, byte-code objects %d (%d code bytes), passed %d, rejected %d\n"
                   visited nbc bytes npass (length rejects)))
    (dolist (r (nreverse rejects))
      (princ (format "REJECT %S reason=%s pc=%d\n" (nth 0 r)
                     (or (cdr (assq (nth 1 r) nelisp-bcv-audit--reasons)) (nth 1 r)) (nth 2 r))))
    (list nbc npass (length rejects))))
(nelisp-bcv-audit)
