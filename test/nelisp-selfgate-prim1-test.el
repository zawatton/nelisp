;;; nelisp-selfgate-prim1-test.el --- Warm the measured site -*- lexical-binding: t; -*-

(require 'ert)
(require 'cl-lib)

(defvar selfgate-sink)
(defvar nelisp-selfgate-prim1-test--calls 0)

(let* ((root (expand-file-name ".." (file-name-directory load-file-name)))
       (source (or (getenv "SELFGATE_PRIM1_TEST_SOURCE")
                   (expand-file-name "tools/ai/selfgate/ir-rows.el" root)))
       definitions)
  ;; Load only this macro, without installing the benchmark's other rows.
  (cl-labels ((visit (form)
                (when (consp form)
                  (if (and (eq (car form) 'defmacro)
                           (eq (cadr form) 'selfgate-prim1-repeat))
                      (push form definitions)
                    (visit (car form))
                    (visit (cdr form))))))
    (with-temp-buffer
      (insert-file-contents source)
      (emacs-lisp-mode)
      (goto-char (point-min))
      (while (progn (skip-chars-forward " \t\r\n") (not (eobp)))
        (forward-comment (point-max))
        (unless (eobp) (visit (read (current-buffer)))))))
  (unless (= (length definitions) 1)
    (error "Expected exactly one primitive repeat macro"))
  (eval (cons 'defmacro
              (cons 'nelisp-selfgate-prim1-test--repeat
                    (cddr (car definitions)))) t))

(ert-deftest nelisp-selfgate-prim1-one-callsite ()
  (let ((expansion (macroexpand
                    '(nelisp-selfgate-prim1-test--repeat
                      4 t (nelisp-selfgate-prim1-test--body))))
        (sites 0))
    (cl-labels ((visit (form)
                  (when (consp form)
                    (when (eq (car form) 'nelisp-selfgate-prim1-test--body)
                      (setq sites (1+ sites)))
                    (visit (car form))
                    (visit (cdr form)))))
      (visit expansion))
    (should (= sites 1))))

(ert-deftest nelisp-selfgate-prim1-exact-work-and-sink ()
  (dolist (n '(0 1 7))
    (let ((nelisp-selfgate-prim1-test--calls 0)
          (selfgate-sink 'unset))
      (with-temp-buffer
        (let ((standard-output (current-buffer)))
          (eval `(nelisp-selfgate-prim1-test--repeat ,n t
                   (progn
                     (setq nelisp-selfgate-prim1-test--calls
                           (1+ nelisp-selfgate-prim1-test--calls))
                     t)) t))
        (should (equal (buffer-string) "IR-ROW-COMPLETE\n")))
      (should (= nelisp-selfgate-prim1-test--calls (1+ n)))
      (should (eq selfgate-sink t)))))

(ert-deftest nelisp-selfgate-prim1-rejects-wrong-result ()
  (should-error
   (eval '(nelisp-selfgate-prim1-test--repeat 3 t nil) t)
   :type 'error))

(provide 'nelisp-selfgate-prim1-test)
