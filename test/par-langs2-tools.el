;;; par-langs2-tools.el --- checkdoc, byte-compiler warnings, edebug and ERT -*- lexical-binding: t; -*-
(load (expand-file-name "par-langs2-common" (file-name-directory load-file-name)) nil t)

(require 'checkdoc)
(require 'bytecomp)
(require 'edebug)
(require 'testcover)
(require 'ert)

(defvar pl2-bad-source
  ";;; pl2bad.el --- sample -*- lexical-binding: t -*-
;;; Commentary:
;;; Code:

(defvar pl2bad-var 1 \"doc without period\")

(defun pl2bad-one (arg unused)
  \"return the ARG\"
  (let ((y 2))
    (setq free-thing arg))
  (pl2bad-missing)
  (car arg arg))

(defun pl2bad-two ()
  (interactive)
  (next-line)
  (flet ((f () 1)) (f))
  (if 1 (progn 2) 3)
  (let (x) (setq x 1)))

(defun pl2bad-three (list)
  \"Do something with LIST and `car'.  \"
  (mapcar #'1+ list)
  nil)

(provide 'pl2bad)
;;; pl2bad.el ends here
")

(defmacro pl2-in-file (name text &rest body)
  `(let* ((dir (make-temp-file "pl2" t))
          (file (expand-file-name ,name dir)))
     (unwind-protect
         (progn
           (with-temp-file file (insert ,text))
           ,@body)
       (delete-directory dir t))))

(pl2-say "== checkdoc")
(pl2-try "checkdoc"
  (dolist (name '("elisp.el"))
    (with-temp-buffer
      (insert-file-contents (expand-file-name name pl2-dir))
      (emacs-lisp-mode)
      (let ((checkdoc-create-error-function
             (lambda (text start _end &optional _unfixable)
               (pl2-say "%s %s %s" name (and start (pl2-line start))
                        (substring-no-properties text))
               nil))
            (checkdoc-autofix-flag 'never)
            (inhibit-message t))
        (checkdoc-current-buffer t))))
  (with-temp-buffer
    (insert pl2-bad-source)
    (emacs-lisp-mode)
    (let ((checkdoc-create-error-function
           (lambda (text start end &optional _unfixable)
             (pl2-say "bad %s %s %s" (and start (pl2-line start))
                      (and end (pl2-line end)) (substring-no-properties text))
             nil))
          (checkdoc-autofix-flag 'never)
          (inhibit-message t))
      (checkdoc-current-buffer t))))

(pl2-say "== byte-compile")
(pl2-try "byte-compile"
  (pl2-in-file "pl2bad.el" pl2-bad-source
    (let ((inhibit-message t))
      (when (get-buffer byte-compile-log-buffer)
        (kill-buffer byte-compile-log-buffer))
      (byte-compile-file file))
    (with-current-buffer byte-compile-log-buffer
      (pl2-say "%s" (replace-regexp-in-string
                     (regexp-quote (file-name-directory file)) "DIR/"
                     (replace-regexp-in-string
                      "Compiling file .* at .*" "Compiling"
                      (buffer-substring-no-properties (point-min) (point-max))))))))

(defvar pl2-debug-source
  "(defun pl2e-fact (n)
  (if (< n 2)
      1
    (* n (pl2e-fact (1- n)))))

(defun pl2e-walk (list)
  (let (out)
    (dolist (x list (nreverse out))
      (push (cond ((numberp x) (pl2e-fact x))
                  ((stringp x) (upcase x))
                  (t x))
            out))))
")

(pl2-say "== edebug")
(pl2-try "edebug"
  (with-temp-buffer
    (insert pl2-debug-source)
    (emacs-lisp-mode)
    (let ((edebug-all-defs t)
          (edebug-initial-mode 'Go-nonstop)
          (inhibit-message t))
      (eval-buffer (current-buffer)))
    (pl2-say "instrumented %S %S"
             (and (get 'pl2e-fact 'edebug) t) (and (get 'pl2e-walk 'edebug) t))
    (let ((edebug-initial-mode 'Go-nonstop)
          (edebug-global-break-condition nil)
          (inhibit-message t))
      (let ((value (pl2e-walk '(1 3 "a" sym))))
        (pl2-say "call %S" value)))))

(pl2-say "== testcover")
(pl2-try "testcover"
  (pl2-in-file "pl2cov.el" pl2-debug-source
    (let ((inhibit-message t))
      (testcover-start file))
    (pl2-say "call %S" (pl2e-walk '(2 "b")))
    (dolist (sym '(pl2e-fact pl2e-walk))
      (pl2-say "%S points %S" sym (get sym 'edebug-coverage))
      (pl2-say "%S offsets %S" sym (nth 2 (get sym 'edebug))))))

(pl2-say "== ert")
(ert-deftest pl2t-pass () "Doc." (should (= (+ 1 1) 2)))
(ert-deftest pl2t-fail () (let ((x 3)) (should (equal x (+ 2 2)))))
(ert-deftest pl2t-error () (car 3))
(ert-deftest pl2t-skip () (skip-unless (featurep 'pl2-no-such)))
(ert-deftest pl2t-should-error ()
  (should-error (signal 'arith-error nil) :type 'arith-error)
  (should-not (memq 3 '(1 2))))
(ert-deftest pl2t-expected-fail () :expected-result :failed (should nil))
(ert-deftest pl2t-info () (ert-info ("context") (should (string= "a" "b"))))
(defun pl2-ert-listener (event &rest args)
  (when (eq event 'test-ended)
    (let ((test (nth 1 args))
          (result (nth 2 args)))
      (pl2-say "%S %S %S" (ert-test-name test) (type-of result)
               (and (ert-test-result-with-condition-p result)
                    (ert-test-result-with-condition-condition result)))
      (when (ert-test-result-with-condition-p result)
        (pl2-say "infos %S" (ert-test-result-with-condition-infos result))))))

(pl2-try "ert"
  (let* ((inhibit-message t)
         (stats (ert-run-tests "^pl2t-" #'pl2-ert-listener)))
    (pl2-say "total %d expected %d unexpected %d skipped %d"
             (ert-stats-total stats) (ert-stats-completed-expected stats)
             (ert-stats-completed-unexpected stats) (ert-stats-skipped stats))))
(pl2-try "explain"
  (pl2-say "%S" (ert--explain-equal '(1 2 (3 . 4)) '(1 2 (3 . 5))))
  (pl2-say "%S" (ert--explain-equal "abc" "abd"))
  (with-temp-buffer
    (ert--pp-with-indentation-and-newline '(should (equal (list 1 2 3) '(1 2 4))))
    (pl2-say "%s" (buffer-string))))
