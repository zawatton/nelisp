;;; nelisp-native-install-packing-test.el --- Native row text packing -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
(require 'ert)
(require 'cl-lib)
(require 'nelisp-cc-fxir-native)
(defvar nelisp-nc--install-tokens)

(defun nelisp-native-install-packing-test--decoder ()
  "Read the production unpacker without installing runtime definitions."
  (with-temp-buffer
    (insert-file-contents
     (expand-file-name "../scripts/nelisp-fxir-native-install.el"
                       (file-name-directory (or load-file-name buffer-file-name))))
    (goto-char (point-min))
    (let (form found)
      (while (not found)
        (setq form (read (current-buffer)))
        (when (and (eq (car-safe form) 'defun)
                   (eq (cadr form) 'nelisp-nc--unpack-row-text))
          (setq found (eval (cons 'lambda (cddr form)) t))))
      found)))

(defconst nelisp-native-install-packing-test--decoder
  (nelisp-native-install-packing-test--decoder))

(ert-deftest nelisp-native-install-packing-medium-roundtrip ()
  (let* ((text (apply #'concat (make-list 70 "(:slot (:const (:call ")))
         (row (list 'packing-probe 0 0 nil (list :fn (list :const text)) '(0 0 -1)))
         (expected (list (nth 3 row) (nth 4 row) (nth 5 row)))
         (raw (prin1-to-string expected))
         (packed (nelisp-cc-fxir-native--install-row-text row))
         (nelisp-nc--install-tokens nelisp-cc-fxir-native--install-tokens))
    (should (<= 1000 (length raw)))
    (should (< (length raw) 3000))
    (should (eq (aref packed 0) ?~))
    (should (< (length packed) (length raw)))
    (should (equal expected (car (read-from-string
                                 (funcall nelisp-native-install-packing-test--decoder packed)))))))

(ert-deftest nelisp-native-install-packing-literal-tilde-stays-readable ()
  (let* ((text (apply #'concat (make-list 100 "literal ~a (:slot ")))
         (row (list 'packing-tilde 0 0 nil (list :fn (list :const text)) '(0 0 -1)))
         (expected (list (nth 3 row) (nth 4 row) (nth 5 row))))
    (should (equal (prin1-to-string expected)
                   (nelisp-cc-fxir-native--install-row-text row)))))

(provide 'nelisp-native-install-packing-test)
