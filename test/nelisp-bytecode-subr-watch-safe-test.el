;;; nelisp-bytecode-subr-watch-safe-test.el --- Watcher-safe Subr metadata -*- lexical-binding: t; -*-
(require 'ert)
(require 'nelisp-standalone-build)

(ert-deftest bytecode-watch-safe/variable-cell-safe-argv-entries-are-marked-once ()
  ;; The bytecode caller must not compare a list of entry addresses per call.
  (dolist (name '("+" "-" "*" "/" "1+" "1-" "=" "<" ">" "<=" ">="
                  "max" "min" "%" "substring" "string-bytes" "boundp" "logand"
                  "intern" "intern-soft"))
    (should (/= 0 (logand (ash 1 24) (nelisp-standalone--subr-desc name))))))

(ert-deftest bytecode-watch-safe/variable-mutators-and-custom-tests-are-not-marked ()
  ;; plist-get's third argument can call Lisp; its existing two-argument
  ;; admission remains separate. Never turn a variable setter into raw argv.
  (dolist (name '("set" "fset" "set-default" "plist-get" "alist-get" "make-hash-table"))
    (let ((desc (nelisp-standalone--subr-desc name)))
      (when desc (should (= 0 (logand (ash 1 24) desc)))))))
