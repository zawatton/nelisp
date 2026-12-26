;;; ns-refresh-test.el --- test of ns-refresh.el -*- lexical-binding: t; -*-

;; emacs --batch -Q -l tools/ai/ns-refresh.el -l tools/ai/ns-refresh-test.el -f ert-run-tests-batch-and-exit

(require 'ert)

(defconst ns-refresh-test--a "ns-collision-divergent\tfoo\ta.el b.el\t111111111111")

(ert-deftest ns-refresh-test/digest-only-is-refreshed ()
  (let ((new "ns-collision-divergent\tfoo\ta.el b.el\t222222222222"))
    (should (equal (ns-refresh-plan (list ns-refresh-test--a) (list new) t)
                   (cons (list (cons ns-refresh-test--a new)) nil)))))

(ert-deftest ns-refresh-test/other-changes-are-refused ()
  ;; other files
  (should (cdr (ns-refresh-plan (list ns-refresh-test--a) '("ns-collision-divergent\tfoo\ta.el c.el\t222222222222") nil)))
  ;; one more collision
  (should (cdr (ns-refresh-plan (list ns-refresh-test--a) (list ns-refresh-test--a "ns-collision\tbar\ta.el b.el") t)))
  ;; one fewer: a problem for the gate, not for a pin of the inventory
  (should (cdr (ns-refresh-plan (list ns-refresh-test--a) nil t)))
  (should-not (cdr (ns-refresh-plan (list ns-refresh-test--a) nil nil))))
