;;; ir-pind-edit-row.el --- Indent a Python fixture that requires edits -*- lexical-binding: t; -*-
(load (expand-file-name "syntax-entry-fixtures.el" (file-name-directory load-file-name)) nil t t)

(defun selfgate-pind-edit (n)
  (require 'python)
  (setq selfgate-syntax-entry-text
        (with-temp-buffer
          (dotimes (i 32)
            (insert (format "def func_%04d(items):\n" i)
                    "    value = (\n  1 + 2\n    )\n    return value\n\n"))
          (buffer-string)))
  (selfgate-syntax-entry-run
   n '(with-temp-buffer
        (python-mode)
        (insert selfgate-syntax-entry-text)
        (indent-region (point-min) (point-max))
        (unless (equal (md5 (buffer-string)) "d8c4a12c48a16e36230f1498b6b6720a")
          (error "Python indentation output differs from GNU"))
        0)))
