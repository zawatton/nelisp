;;; ir-nclst-row.el --- Native list-sum workload -*- lexical-binding: t; -*-

(setq selfgate-native-comp-fixture
      (expand-file-name "ir-native-comp-workload.el"
                        (file-name-directory load-file-name)))

(defun selfgate-nclst (n)
  "Sum a 10,000-element list from a native compilation unit."
  (selfgate-native-comp-workload
   n 'nelisp-comp-bench-sum (number-sequence 1 10000) 50005000))
