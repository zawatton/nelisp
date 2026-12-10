;;; ir-jml-row.el --- Synthetic mode-line dispatch after JIT -*- lexical-binding: t; -*-

(load (expand-file-name "../../../test/native-comp-mode-line-workload.el"
                        (file-name-directory load-file-name)) nil t t)

(defun selfgate-jml (n)
  (nc-mode-line-run n (if (equal (getenv "SELFGATE_JML_TIER") "bytecode") 'bytecode 'jit))
  (princ "IR-ROW-COMPLETE\n"))
