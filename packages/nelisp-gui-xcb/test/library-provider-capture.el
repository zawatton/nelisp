;;; library-provider-capture.el --- Capture of shared definitions -*- lexical-binding: t; -*-

;; Run from the top of the tree with a plain runtime:
;;   NELISP_NO_RUNTIME_DUMP=1 target/nelisp-dynamic -Q --batch -l THIS
;; Interpreted functions are lists or function objects, depending on the
;; runtime; the GUI image captures both.  Exits with 1 on a failure.

(defvar library-provider-capture-failed nil)
(defvar library-provider-capture-unset)

(let ((name 'nelisp-gui-packages-capture-library-provider))
  (with-temp-buffer
    (insert-file-contents "packages/nelisp-gui-xcb/fixtures/packages.el")
    (goto-char (point-min))
    (search-forward (format "(defun %s " name))
    (goto-char (match-beginning 0))
    (eval (read (current-buffer)) t)))

(defun library-provider-capture-try (env args body)
  "Capture a function made of ENV, ARGS and BODY; return its form or `error'."
  (fset 'library-provider-capture-sample
        (if (fboundp 'make-interpreted-closure)
            (make-interpreted-closure args body env)
          (cons 'closure (cons env (cons args body)))))
  (condition-case nil
      (nth 3 (nelisp-gui-packages-capture-library-provider
              'library-provider-capture-sample))
    (error 'error)))

(dolist (row '((plain (t) (defun library-provider-capture-sample (x) (1+ x)))
               (marker (other-variable t)
                       (defun library-provider-capture-sample (x) (1+ x)))
               (binding ((y . 1) t) error)
               (used-marker (x t) error)))
  (let ((got (library-provider-capture-try (nth 1 row) '(x) '((1+ x)))))
    (unless (equal got (nth 2 row))
      (setq library-provider-capture-failed t)
      (princ (format "FAIL %s: %S\n" (car row) got)))))

(dolist (name '(cl-typep cl-symbol-macrolet))
  (condition-case err
      (unless (eq name (nth 1 (nth 3 (nelisp-gui-packages-capture-library-provider name))))
        (error "wrong name"))
    (error (setq library-provider-capture-failed t)
           (princ (format "FAIL %s: %S\n" name err)))))

(princ (if library-provider-capture-failed "library-provider-capture: FAIL\n"
         "library-provider-capture: PASS\n"))
(kill-emacs (if library-provider-capture-failed 1 0))
;;; library-provider-capture.el ends here
