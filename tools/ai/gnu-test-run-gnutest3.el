;;; gnu-test-run.el --- Run one GNU test file under GNU's ert.el -*- lexical-binding: t -*-

;; Loaded by tools/ai/gnu-test-run.py, on GNU batch and on the runtime, with
;; GNUTEST_FILE naming the test file, GNUTEST_SKIP the tests (one name per
;; line) that crashed or hung an earlier process of the same file, and, when
;; working on one failure, GNUTEST_ONLY a regexp of the names to run.  Records
;; go to stderr, one per line, so that a test's own output cannot hide them:
;;   @@L MESSAGE      the file did not load
;;   @@T NAME         a selected test
;;   @@S NAME         the test started
;;   @@R NAME STATUS DETAIL   P passed, F failed, X expected failure,
;;                            K skipped, U passed although expected to fail
;;   @@E              the run finished

(require 'ert)

(defun gnutest--emit (&rest parts)
  (let ((print-escape-newlines t)
        (print-level 6)
        (print-length 30))
    (princ (concat "\n" (mapconcat (lambda (p) (format "%s" p)) parts " ") "\n")
           #'external-debugging-output)))

(defun gnutest--short (object)
  (let* ((print-escape-newlines t)
         (print-level 6)
         (print-length 30)
         (s (condition-case nil (prin1-to-string object) (error "#<unprintable>"))))
    (if (> (length s) 600) (substring s 0 600) s)))

(defun gnutest--status (test result)
  (cond ((ert-test-skipped-p result) "K")
        ((ert-test-result-expected-p test result)
         (if (ert-test-passed-p result) "P" "X"))
        ((ert-test-passed-p result) "U")
        (t "F")))

(defun gnutest--listener (event &rest args)
  (cond
   ((eq event 'test-started)
    (gnutest--emit "@@S" (ert-test-name (nth 1 args))))
   ((eq event 'test-ended)
    (let* ((test (nth 1 args))
           (result (nth 2 args)))
      (gnutest--emit "@@R" (ert-test-name test) (gnutest--status test result)
                     (cond ((ert-test-result-with-condition-p result)
                            (gnutest--short
                             (ert-test-result-with-condition-condition result)))
                           (t "")))))))

(defun gnutest-main ()
  (let* ((file (getenv "GNUTEST_FILE"))
         (skip (mapcar #'intern (split-string (or (getenv "GNUTEST_SKIP") "")
                                              "\n" t)))
         (selector '(not (or (tag :expensive-test) (tag :unstable)
                             (tag :nativecomp)))))
    (condition-case err
        (load file nil t t)
      (error (gnutest--emit "@@L" (gnutest--short err))))
    (let ((tests (ert-select-tests selector t))
          (only (getenv "GNUTEST_ONLY")))
      (when only
        (setq tests (ert-select-tests only tests)))
      (dolist (test tests)
        (gnutest--emit "@@T" (ert-test-name test)))
      (dolist (test tests)
        (when (memq (ert-test-name test) skip)
          (setq tests (delq test tests))))
      (when tests
        (ert-run-tests `(member ,@tests) #'gnutest--listener)))
    (gnutest--emit "@@E")))

(gnutest-main)

;;; gnu-test-run.el ends here
