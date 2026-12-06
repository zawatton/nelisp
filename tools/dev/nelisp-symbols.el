;;; nelisp-symbols.el --- Emit standalone profile symbols -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'nelisp-cc-fxir-native)

(defun nelisp-symbols--insert (symbol name tier)
  (when (string-match-p "[\t\n\r]" name)
    (error "Invalid profile symbol name: %S" name))
  (insert (format "%s\t%s\t%s\n" symbol name tier)))

(defun nelisp-symbols-write ()
  "Write the native install table's names and dispatch symbols to a TSV."
  (let* ((output (getenv "NELISP_SYMBOLS_OUTPUT"))
         (definition (read (nelisp-cc-fxir-native-install-table-source)))
         (rows (cadr (nth 2 definition)))
         (names (make-hash-table :test 'eql))
         (temp (make-temp-file (concat output ".")))
         (coding-system-for-write 'utf-8-unix))
    (unwind-protect
        (progn
          (with-temp-file temp
            (insert "symbol\tlisp-name\ttier\n")
            (dolist (row (sort rows (lambda (a b) (< (cadr a) (cadr b)))))
              (let ((id (cadr row))
                    (name (symbol-name (car row))))
                (puthash id name names)
                (nelisp-symbols--insert (format "nc_%d" id) name "native-row")))
            (dolist (wrapper nelisp-cc-fxir-native--wrapper-names)
              (let* ((symbol (symbol-name wrapper))
                     (id (string-to-number (substring symbol (length "nc_d_")))))
                (nelisp-symbols--insert symbol (gethash id names) "dispatch-thunk")))
            (when rows
              (dolist (form nelisp-cc-fxir-native--shared-source)
                (let ((symbol (symbol-name (cadr form))))
                  (when (string-match-p "\\`nc_call[0-9]*\\'" symbol)
                    (nelisp-symbols--insert symbol "" "dispatch-thunk"))))))
          (rename-file temp output t))
      (when (file-exists-p temp)
        (delete-file temp)))))

;;; nelisp-symbols.el ends here
