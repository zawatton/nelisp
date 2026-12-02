;;; par-bytecode-buffer-edit-undo.el --- Undo for fixed bytecode edits -*- lexical-binding: t; -*-

(defmacro pbbue-row (name &rest body)
  `(princ (format "%s %S\n" ,name
                  (condition-case err
                      (progn ,@body)
                    (error (list 'error (car err)))))))

(defun pbbue-observe (setup function)
  (with-temp-buffer
    (when setup (insert setup))
    (buffer-enable-undo)
    (funcall function)
    buffer-undo-list))

(pbbue-row "fixed insert opcode records undo"
  (pbbue-observe nil (byte-compile (lambda () (insert "xyz")))))

(pbbue-row "fixed delete-region opcode records undo"
  (pbbue-observe "abcd" (byte-compile (lambda () (delete-region 2 4)))))

(pbbue-row "fixed indent-to opcode records undo"
  (pbbue-observe nil (byte-compile (lambda () (indent-to 4)))))

(pbbue-row "funcall insert from bytecode records undo"
  (pbbue-observe nil (byte-compile (lambda () (funcall #'insert "xyz")))))

(pbbue-row "apply insert from bytecode records undo"
  (pbbue-observe nil (byte-compile (lambda () (apply #'insert '("xyz"))))))

;;; par-bytecode-buffer-edit-undo.el ends here
