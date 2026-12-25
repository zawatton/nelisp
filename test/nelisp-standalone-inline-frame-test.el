;;; nelisp-standalone-inline-frame-test.el --- Private frame scratch inlining -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
(require 'nelisp-standalone-inline-hygiene-test)

(ert-deftest nelisp-inline-frame/bounded-private-literal-blocks ()
  (dolist (size '(8 16 32 64))
    (should (nelisp-standalone--inline-body-ok-p
             `(let* ((cell (frame-alloc-or-heap ,size)))
                (seq (ptr-write-u64 cell 0 7) (ptr-read-u64 cell 0))) 'nif_small)))
  (dolist (body '((frame-alloc-or-heap 0) (frame-alloc-or-heap 65)
                  (frame-alloc-or-heap n) (frame-alloc-or-heap 8 9)
                  (frame-alloc-or-heap 8.0) (frame-alloc 8)
                  (alloc-bytes 8 8)))
    (should-not (nelisp-standalone--inline-body-ok-p body 'nif_reject)))
  (let ((nelisp-aot-compiler--arch 'aarch64))
    (should-not (nelisp-standalone--inline-body-ok-p '(frame-alloc-or-heap 8) 'nif_arch)))
  (let ((nelisp-aot-compiler--checked-arith t))
    (should-not (nelisp-standalone--inline-body-ok-p '(frame-alloc-or-heap 8) 'nif_checked)))
  (let ((nelisp-aot-compiler--runtime-entry-params '(word)))
    (should-not (nelisp-standalone--inline-body-ok-p '(frame-alloc-or-heap 8) 'nif_entry))))

(ert-deftest nelisp-inline-frame/word-annotation-keeps-inline-policy ()
  (let ((raw '(let* ((cell (frame-alloc-or-heap 8)))
                (seq (ptr-write-u64 cell 0 7) (ptr-read-u64 cell 0))))
        (word '(let* ((cell (frame-alloc-or-heap 8 :word)))
                 (seq (ptr-write-u64 cell 0 7) (ptr-read-u64 cell 0)))))
    (should (nelisp-standalone--inline-body-ok-p word 'nif_word))
    (dolist (limit '(1 2 3 4 5 6 7 8))
      (let ((nelisp-standalone--inline-max-nodes limit))
        (should (eq (nelisp-standalone--inline-body-ok-p raw 'nif_word)
                    (nelisp-standalone--inline-body-ok-p word 'nif_word))))))
  (dolist (form '((frame-alloc-or-heap 16 :word) (frame-alloc-or-heap 8 :unknown)))
    (should-not (nelisp-standalone--inline-body-ok-p form 'nif_bad_word))))

(defconst nelisp-inline-frame-test--helpers
  '((defun nif_nested (destination x)
      (let* ((cell (frame-alloc-or-heap 8)))
        (seq (ptr-write-u64 cell 0 (+ x 1))
             (ptr-write-u64 destination 0
                            (+ (ptr-read-u64 destination 0) (ptr-read-u64 cell 0)))
             (ptr-read-u64 cell 0))))
    (defun nif_outer (x)
      (let* ((cell (frame-alloc-or-heap 8)))
        (seq (ptr-write-u64 cell 0 x)
             (nif_nested cell 5)
             (ptr-read-u64 cell 0))))))

(ert-deftest nelisp-inline-frame/native-distinct-blocks-fullword-and-effects ()
  (skip-unless (and (eq system-type 'gnu/linux)
                    (string-match-p "x86_64" system-configuration)))
  (let ((count 0))
    (dolist (mode '(local imported cross))
      (dolist (value '(0 2 7 -1 4294967296 9223372036854775807
                        -9223372036854775808 18446744073709551615))
        (let* ((expected (logand #xffffffffffffffff (+ value 6)))
               (owner
                `(defun nif_owner (q)
                   (let* ((cell__i1 (frame-alloc-or-heap 8)) (state 0) (answer 0))
                     (seq
                      (ptr-write-u64 cell__i1 0 55)
                      (setq answer (nif_outer (seq (setq state (+ state 1)) q)))
                      (if (/= answer ,expected) 92
                        (seq
                         (setq answer (nif_outer (seq (setq state (+ state 2)) q)))
                         (if (and (= answer ,expected) (= state 3)
                                  (= (ptr-read-u64 cell__i1 0) 55)) 0 93)))))))
               (source `(seq ,@(and (eq mode 'local) nelisp-inline-frame-test--helpers) ,owner))
               (expanded source)
               (process-environment (copy-sequence process-environment)))
          (setenv "NELISP_INLINE" "2")
          (dotimes (_ 3)
            (setq expanded
                  (pcase mode
                    ('local (nelisp-inline-init-test--expand expanded nil))
                    ('cross (nelisp-inline-init-test--expand expanded nelisp-inline-frame-test--helpers))
                    ('imported
                     (nelisp-standalone--inline-small-defuns-imports
                      expanded (list (cons 'seq nelisp-inline-frame-test--helpers)))))))
          (let ((definition (cl-find 'nif_owner (cdr expanded) :key #'cadr)))
            (should definition)
            (should (= 0 (nelisp-inline-init-test--calls (nth 3 definition) 'nif_outer)))
            (should (= 0 (nelisp-inline-init-test--calls (nth 3 definition) 'nif_nested))))
          (nelisp-inline-init-test--run
           `(seq ,@(unless (eq mode 'local) nelisp-inline-frame-test--helpers)
                 ,@(cdr expanded) (exit (nif_owner ,value))))
          (cl-incf count))))
    (should (= count 24))))

(provide 'nelisp-standalone-inline-frame-test)
