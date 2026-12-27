;;; gnu-test-run.el --- Run one GNU test file and report per test -*- lexical-binding: t -*-

;; Loaded by tools/ai/gnu-test-run.py into GNU batch and into the NeLisp
;; runtime alike; both sides use GNU's own ert.el.
;;
;; Environment:
;;   GTR_FILE  absolute path of the test file
;;   GTR_SKIP  optional file of test names (one per line) already reported
;;   GTR_GNU_LISP  runtime side only: GNU's lisp/ tree, searched after
;;             everything else for libraries vendor/emacs-lisp leaves out
;;             (GNU finds them in its installed lisp directory)
;;
;; Protocol, one line each on stdout:
;;   GT|LOAD-ERROR|SEXP     loading signalled
;;   GT|LOADED|N            number of tests the selector picked
;;   GT|START|NAME
;;   GT|R|STATUS|NAME       passed failed skipped xfail xpass quit
;;   GT|WHY|NAME|SEXP       condition of an unexpected result (truncated)
;;   GT|DONE

(require 'ert)
(require 'ert-x)

;; The selector of `make check' in GNU's test/Makefile.
(defconst gtr-selector
  '(not (or (tag :expensive-test) (tag :unstable) (tag :nativecomp))))

(defun gtr-emit (&rest parts)
  (princ (concat "\nGT|" (mapconcat #'identity parts "|") "\n")))

(defun gtr-short (object)
  (let ((s (condition-case err
               (let ((print-level 6) (print-length 12)
                     (print-escape-newlines t) (print-circle t))
                 (prin1-to-string object))
             (error (format "<unprintable %S>" (car err))))))
    (if (> (length s) 600) (substring s 0 600) s)))

(defun gtr-status (test result)
  (cond ((ert-test-skipped-p result) "skipped")
        ((ert-test-quit-p result) "quit")
        ((ert-test-result-expected-p test result)
         (if (ert-test-passed-p result) "passed" "xfail"))
        ((ert-test-passed-p result) "xpass")
        (t "failed")))

(defun gtr-run ()
  (let* ((file (getenv "GTR_FILE"))
         (skip-file (getenv "GTR_SKIP"))
         (skip nil)
         (names nil)
         (gnu-lisp (getenv "GTR_GNU_LISP"))
         (orig-set (symbol-function 'ert-set-test)))
    (when (and skip-file (file-readable-p skip-file))
      (with-temp-buffer
        (insert-file-contents skip-file)
        (setq skip (mapcar #'intern (split-string (buffer-string) "\n" t)))))
    (fset 'ert-set-test
          (lambda (name definition)
            (unless (memq name names) (push name names))
            (funcall orig-set name definition)))
    ;; test/Makefile: -L ":$(srcdir)", so test/ is last on `load-path'.
    (setq load-path
          (append load-path
                  (list (substring (getenv "EMACS_TEST_DIRECTORY") 0))))
    (when (and gnu-lisp (file-directory-p gnu-lisp))
      (setq load-path
            (append load-path
                    (list gnu-lisp)
                    (let (dirs)
                      (dolist (f (directory-files gnu-lisp t "\\`[^.]"))
                        (when (file-directory-p f) (push f dirs)))
                      (nreverse dirs)))))
    (condition-case err
        (load file nil t)
      (error (gtr-emit "LOAD-ERROR" (gtr-short err))))
    (fset 'ert-set-test orig-set)
    (let ((selected nil))
      (dolist (n (reverse names))
        (when (ert-select-tests (list 'and (list 'member n) gtr-selector) t)
          (push n selected)))
      (setq selected (nreverse selected))
      (gtr-emit "LOADED" (number-to-string (length selected)))
      (dolist (n skip) (setq selected (delq n selected)))
      (when selected
        (ert-run-tests
         (cons 'member selected)
         (lambda (event &rest args)
           (cond
            ((eq event 'test-started)
             (gtr-emit "START" (symbol-name (ert-test-name (nth 1 args)))))
            ((eq event 'test-ended)
             (let* ((test (nth 1 args))
                    (result (nth 2 args))
                    (status (gtr-status test result))
                    (name (symbol-name (ert-test-name test))))
               (when (and (member status '("failed" "quit"))
                          (ert-test-result-with-condition-p result))
                 (gtr-emit "WHY" name
                           (gtr-short
                            (ert-test-result-with-condition-condition result))))
               (gtr-emit "R" status name)))))
         nil)))
    (gtr-emit "DONE")))

;;; gnu-test-run.el ends here
