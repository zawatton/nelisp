;;; nelisp-gcmark-hash-collision-test.el --- GC image layout collision checks -*- lexical-binding: t; -*-

(require 'ert)
(require 'cl-lib)
(require 'nelisp-hashfast-test)
(require 'nelisp-test-word-ops)

(defun gcmark-hash--find (mode hash stored-hash key other eq-result match-result)
  "Execute the production lookup with a forced one-bucket collision."
  (hf--install '(nl_ht_fast_find))
  (let ((memory (list (cons 1096 4006) (cons 1104 5006) (cons 1120 6006)
                      (cons 2016 3006) (cons 3000 264) (cons 3008 1)
                      (cons 4008 other) (cons 5008 (+ 1 (* 4 stored-hash)))
                      (cons 6008 -3)))
        (comparisons 0) (hash-reads 0))
    (cl-letf (((symbol-function 'ptr-read-u64)
               (lambda (p off)
                 (when (= (+ p off) 5008) (cl-incf hash-reads))
                 (let ((slot (assq (+ p off) memory)))
                   (unless slot (error "Unexpected memory read %s+%s" p off))
                   (cdr slot))))
              ((symbol-function 'nl_ht_identity_key_hash) (lambda (&rest _) hash))
              ((symbol-function 'nl_ht_key_hash) (lambda (&rest _) hash))
              ((symbol-function 'nl_ht_hash_index) (lambda (&rest _) 0))
              ((symbol-function 'bf_eq2)
               (lambda (&rest _)
                 (cl-incf comparisons)
                 (when (eq eq-result 'forbidden) (error "Unexpected eq comparison"))
                 eq-result))
              ((symbol-function 'nl_ht_key_match)
               (lambda (&rest _)
                 (when (eq match-result 'forbidden) (error "Unexpected key comparison"))
                 match-result)))
      (list (nl_ht_fast_find 1000 2006 key mode) comparisons hash-reads))))

(ert-deftest gcmark-hash-identity-collision-rejects-before-equality ()
  (dolist (mode '(1 2))
    (should (equal (gcmark-hash--find mode 17 9 4096 8192 'forbidden 'forbidden)
                   '(-1 0 1)))))

(ert-deftest gcmark-hash-equal-mutated-key-alias-retains-identity-check ()
  ;; Equal-table content hashes can be stale after mutation; the aliased
  ;; legacy views must still compare by identity before checking that hash.
  (should (equal (gcmark-hash--find 0 17 9 4096 8192 1 'forbidden) '(0 1 0))))

(ert-deftest gcmark-hash-identical-word-hit-does-not-read-stored-hash ()
  (dolist (mode '(0 1 2))
    (should (equal (gcmark-hash--find mode 17 9 4096 4096 'forbidden 'forbidden)
                   '(0 0 0)))))

(ert-deftest gcmark-hash-same-hash-keeps-alias-and-eql-value-comparison ()
  (should (= (car (gcmark-hash--find 1 17 17 4096 8192 1 'forbidden)) 0))
  (should (= (car (gcmark-hash--find 2 17 17 4096 8192 0 1)) 0))
  (should (= (car (gcmark-hash--find 1 17 17 4096 8192 0 0)) -1)))

(provide 'nelisp-gcmark-hash-collision-test)
