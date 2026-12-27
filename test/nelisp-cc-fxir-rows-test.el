;;; nelisp-cc-fxir-rows-test.el --- shared FXIR row registry tests -*- lexical-binding: t; -*-

(require 'ert)
(require 'nelisp-test-fresh-emacs)
(require 'nelisp-cc-fxir-rows)

(ert-deftest nelisp-cc-fxir-rows-baseline-and-mutant-are-stable ()
  (nelisp-test-fresh-emacs-unless (not (featurep 'nelisp-cc-fxir-native))
    (let* ((rows (nelisp-cc-fxir-native-all-rows))
           (print-length nil) (print-level nil) (print-circle nil)
           (print-quoted t) (print-gensym t) (print-escape-nonascii t))
      ;; Pins of the registry as of 93f21d63c ("Regenerate native rows"); it
      ;; grew with the rows added since bc08e6b03, e.g. 0e8687415 and e219b516a.
      ;; Re-pinned at 0bb76edfa: since 116a22cf9 (1313 rows), 67 rows were
      ;; added and 10 removed, the JSON helpers and `string-match-p' now being
      ;; reader builtins (64a75c8e8, e43cfc4a4); ids are reassigned.
      ;; The native editing merge retired three hook runners and added the four
      ;; Lisp references of the hook builtins and three editing helpers.
      ;; The forward-word gate reader added one row: 1387.  The regeneration
      ;; at ac5d5d6a9 added the command loop's macro and requeue tests and the
      ;; redisplay escape test, among others, and retired `delete-region': 1390.
      ;; Written by repin-fxir-test.sh after each regeneration.
      (should (= (length rows) 1797))
      (should (= (length (delete-dups (mapcar #'cadr rows))) 1797))
      (should (eq (nth 6 (car (last rows))) :mutant))
      (should (= (cadr (car (last rows)))
                 (1+ (apply #'max (mapcar #'cadr (butlast rows))))))
      (should (equal (secure-hash 'sha256 (prin1-to-string rows))
                     "71a44efa8251d802f4dd8fad4400727c10b64944bbd24f9192d985ff04e9a58c")))
    (should-not (fboundp 'nelisp-cc-fxir-native-source))))

(ert-deftest nelisp-cc-fxir-rows-win64-retains-word-vm-path ()
  (let ((nelisp-cc-fxir-native-windows t))
    (should-not (nelisp-cc-fxir-native--rows))
    (should-not (nelisp-cc-fxir-native-all-rows))))

(ert-deftest nelisp-cc-fxir-rows-require-validator-for-additional-snapshot ()
  (let ((baseline (nelisp-cc-fxir-native--rows))
        (nelisp-cc-fxir-native--additional-rows 'snapshot)
        (validator-was-called nil)
        (old (and (fboundp 'nelisp-cc-fxir-admission-rows)
                  (symbol-function 'nelisp-cc-fxir-admission-rows))))
    (unwind-protect
        (progn
          (fmakunbound 'nelisp-cc-fxir-admission-rows)
          (should-error (nelisp-cc-fxir-native--rows) :type 'error)
          (fset 'nelisp-cc-fxir-admission-rows
                (lambda (snapshot)
                  (setq validator-was-called snapshot)
                  '((extra 900 0 nil (:const 1) 0))))
          (should (equal (nelisp-cc-fxir-native--rows)
                         (append baseline '((extra 900 0 nil (:const 1) 0)))))
          (should (eq validator-was-called 'snapshot)))
      (if old
          (fset 'nelisp-cc-fxir-admission-rows old)
        (fmakunbound 'nelisp-cc-fxir-admission-rows)))))

(provide 'nelisp-cc-fxir-rows-test)

;;; nelisp-cc-fxir-rows-test.el ends here
