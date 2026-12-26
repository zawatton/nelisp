;;; nelisp-standalone-watcher-safe-test.el --- tests -*- lexical-binding: t; -*-

(require 'ert)
(require 'nelisp-standalone-watcher-safe)

(defun nelisp-watcher-safe-test--safe-p (helper)
  "Analyse a leaf calling a helper whose body is HELPER."
  (let ((result (nelisp-watcher-safe-analyze
                 `((seq (defun leaf (a) (let* ((x (middle a))) x)))
                   (seq (defun middle (a) (helper a))
                        (defun helper (a) ,helper))))))
    (not (gethash 'leaf (car result)))))

(ert-deftest nelisp-watcher-safe-plain-reads-are-safe ()
  (should (nelisp-watcher-safe-test--safe-p '(ptr-read-u64 a 0))))

(ert-deftest nelisp-watcher-safe-planted-cell-write-is-unsafe ()
  (should-not (nelisp-watcher-safe-test--safe-p '(nl_cell_set_value a a)))
  (should-not (nelisp-watcher-safe-test--safe-p '(cell-set-value a a)))
  (should-not (nelisp-watcher-safe-test--safe-p '(extern-call nl_sym_set_w a a a)))
  (should-not (nelisp-watcher-safe-test--safe-p '(nl_ent_set a 0 a))))

(ert-deftest nelisp-watcher-safe-fails-closed ()
  (should-not (nelisp-watcher-safe-test--safe-p '(call-ptr a 0)))
  (should-not (nelisp-watcher-safe-test--safe-p '(nobody_defines_this a)))
  (should-not (nelisp-watcher-safe-test--safe-p '(extern-call getenv a)))
  (should-not (nelisp-watcher-safe-test--safe-p '(nl_apply_builtin_sid_w a))))

(ert-deftest nelisp-watcher-safe-evaluator-entry-is-not-a-write ()
  (should (nelisp-watcher-safe-test--safe-p '(nl_apply_function_w a a a 0))))

(ert-deftest nelisp-watcher-safe-reason-names-the-chain ()
  (should (equal (gethash 'leaf (car (nelisp-watcher-safe-analyze
                                      '((defun leaf () (middle))
                                        (defun middle () (call-ptr 0))))))
                 '(indirect call-ptr middle))))

;;; nelisp-standalone-watcher-safe-test.el ends here
