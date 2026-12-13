;;; ir-nccc-row.el --- Native condition-case workload -*- lexical-binding: t; -*-

(setq selfgate-native-comp-fixture
      (expand-file-name "nccc-fixture.el" (file-name-directory load-file-name)))

(defun selfgate-nccc (n)
  (selfgate-native-comp-workload n 'nelisp-comp-bench-condition-loop 1000 500500)
  (princ "IR-ROW-COMPLETE\n"))
