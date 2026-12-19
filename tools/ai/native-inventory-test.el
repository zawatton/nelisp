;;; native-inventory-test.el --- Census false-positive controls -*- lexical-binding: t; -*-
;; ulimit -v 8388608
;; taskset -c CPU emacs -Q --batch -l tools/ai/native-inventory-test.el -f ert-run-tests-batch-and-exit
(require 'ert)
(load (expand-file-name "native-inventory.el" (file-name-directory (or load-file-name buffer-file-name))) nil t)

(ert-deftest nk-inventory-reader-controls ()
  ;; Use a checkout-local fixture, never the shared system temporary directory.
  (let* ((dir (expand-file-name "target/native-inventory-test" nk-inventory-root))
         (file (expand-file-name "fixture.el" dir))
         (nk-inventory-outside nil)
         (nk-inventory-templates nil))
    (make-directory dir t)
    (unwind-protect
        (progn
          (with-temp-file file
            (insert ";; (defun nl_comment () 1)\n"
                    "(defconst host-example \"(defun nl_string () 2)\")\n"
                    "(defconst host-forms '((defun nl_first (a) (nl_later a))\n"
                    ";; HEADER: first identity.\n"
                    "(defun nl_identity (a) a)\n"
                    "(defun nl_other (b) b)\n"
                    "(defun nl_constant () 9)\n"
                    "(defun nl_later (z) (+ z 1))))\n"
                    "(defconst host-arm '(nl_first 4))\n"
                    "(defconst host-template `((defun ,name (v) (nl_later v))))\n"))
          (let* ((rows (nk-inventory-scan file))
                 (names (mapcar (lambda (r) (plist-get r :name)) rows))
                 (text (nk-inventory-render rows)))
            (should (equal names '("nl_first" "nl_identity" "nl_other" "nl_constant" "nl_later")))
            (should (equal (plist-get (nth 0 rows) :calls) '("nl_later")))
            (should (equal (plist-get (nth 1 rows) :hash) (plist-get (nth 2 rows) :hash)))
            (should-not (equal (plist-get (nth 1 rows) :hash) (plist-get (nth 3 rows) :hash)))
            (should (string-match-p "HEADER: first identity" (plist-get (nth 1 rows) :comment)))
            (should (string-match-p "<form>@.*fixture.el:9" text))
            (should (string-match-p "nl_first@.*fixture.el:3" text))
            (should-not (string-match-p "nl_comment\\|nl_string" text))
            (should (string-match-p "arg-normalized-body-equal:" text))
            (should (= 1 (length nk-inventory-templates)))
            (should (equal "nl_later" (nth 5 (car nk-inventory-templates))))
            (dolist (r rows)
              (should (< 0 (plist-get r :bytes)))
              (should (<= (plist-get r :line) (plist-get r :end-line))))))
      (when (file-exists-p file) (delete-file file)))))

(ert-deftest nk-inventory-owner-boundaries ()
  (should (equal (nk-inventory-class "m5_rx_byte")
                 '("subsystem-specific" "regexp" "regexp lane owns contract")))
  (should (equal (car (nk-inventory-class "nl_gc_mark_hash_meta")) "subsystem-specific"))
  (should (equal (cadr (nk-inventory-class "nl_bignum_mag_cmp")) "nk-value"))
  (should (equal (cadr (nk-inventory-class "nl_align_up")) "nk-mem")))

(ert-deftest nk-inventory-generation-staleness ()
  (let* ((base (expand-file-name "target/native-inventory-test" nk-inventory-root))
         (_ (make-directory base t))
         (nk-inventory-root (make-temp-file (expand-file-name "e2e-" base) t))
         (command-line-args-left nil))
    (unwind-protect
        (progn
          (dolist (dir '("scripts" "lisp" "src" "docs" "tools/ai"))
            (make-directory (expand-file-name dir nk-inventory-root) t))
          (with-temp-file (expand-file-name "scripts/fixture.el" nk-inventory-root)
            (insert "'((defun nl_align_up (n a) (logand (+ n (- a 1)) (- 0 a))))\n"))
          (nk-inventory-main)
          (setq command-line-args-left '("--check"))
          (nk-inventory-main)
          (with-temp-file (expand-file-name "scripts/fixture.el" nk-inventory-root)
            (insert "'((defun nl_align_up (n a) (+ n a)))\n"))
          (setq command-line-args-left '("--check"))
          (should-error (nk-inventory-main)))
      ;; Delete only this test's newly allocated fixture directory.
      (delete-directory nk-inventory-root t))))

;;; native-inventory-test.el ends here
