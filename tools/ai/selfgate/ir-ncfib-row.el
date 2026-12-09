;;; ir-ncfib-row.el --- Native Fibonacci workload -*- lexical-binding: t; -*-

(setq selfgate-native-comp-fixture
      (expand-file-name "ir-native-comp-workload.el"
                        (file-name-directory load-file-name)))

(defun selfgate-ncfib (n)
  "Run fib(25) from a native compilation unit."
  (selfgate-native-comp-workload n 'nelisp-comp-bench-fib 25 75025))
