;;; seq-group-by-test.el --- coverage -*- lexical-binding: t; -*-

(require 'ert)

(defun nelisp-seq--to-list (seq) (append seq nil))

(defun cxman1-seqgroup-find-definition (form name)
  (cond ((and (consp form) (eq (car form) 'defun) (eq (cadr form) name)) form)
        ((consp form) (or (cxman1-seqgroup-find-definition (car form) name)
                          (cxman1-seqgroup-find-definition (cdr form) name)))))

(let ((source (expand-file-name "../scripts/nelisp-stdlib-prelude.el"
                                (file-name-directory (or load-file-name buffer-file-name)))))
  (with-temp-buffer
    (insert-file-contents source)
    (let (form found)
      (condition-case nil
          (while (not found)
            (setq form (read (current-buffer)))
            (setq found (cxman1-seqgroup-find-definition form 'seq-group-by)))
        (end-of-file nil))
      (unless found (error "seq-group-by definition not found"))
      (eval found))))

(ert-deftest seq-group-by-reverses-key-encounter-order ()
  (should (equal (seq-group-by #'car '((a . 1) (b . 2) (a . 3)))
                 '((b (b . 2)) (a (a . 1) (a . 3))))))

(ert-deftest seq-group-by-empty-and-invalid-function ()
  (should-not (seq-group-by #'identity nil))
  (should-error (seq-group-by 7 '(a)) :type 'invalid-function))

(provide 'seq-group-by-test)
