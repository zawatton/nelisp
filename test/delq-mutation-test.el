;;; delq-mutation-test.el --- coverage -*- lexical-binding: t; -*-

(require 'ert)

(defun cxman1-delq-find-definition (form name)
  (cond ((and (consp form) (eq (car form) 'defun) (eq (cadr form) name)) form)
        ((consp form) (or (cxman1-delq-find-definition (car form) name)
                          (cxman1-delq-find-definition (cdr form) name)))))

(let ((source (expand-file-name "../scripts/nelisp-stdlib-prelude.el"
                                (file-name-directory (or load-file-name buffer-file-name)))))
  (with-temp-buffer
    (insert-file-contents source)
    (let (form found)
      (condition-case nil
          (while (not found)
            (setq form (read (current-buffer)))
            (setq found (cxman1-delq-find-definition form 'delq)))
        (end-of-file nil))
      (unless found (error "delq definition not found"))
      (eval found))))

(ert-deftest delq-mutates-remaining-shared-tail ()
  (let ((items (list 'a 'b 'c)))
    (should (equal (delq 'b items) '(a c)))
    (should (equal items '(a c)))))

(ert-deftest delq-empty-and-invalid-input ()
  (should-not (delq 'missing nil))
  (should-error (delq 'a 7) :type 'wrong-type-argument))

(provide 'delq-mutation-test)
