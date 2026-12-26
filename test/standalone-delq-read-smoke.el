;;; standalone-delq-read-smoke.el --- destructive delq, linear large read -*- lexical-binding: t; -*-
;; Expected delq rows were executed on GNU Emacs, not computed by this runtime.

(let ((failures 0))
  (dolist (row (list
                (list "middle" (list 1 2 3) 2 '((1 3) (1 3)))
                (list "head" (list 1 2 1 3 1) 1 '((2 3) (1 2 3)))
                (list "absent" (list 1 2) 9 '((1 2) (1 2)))
                (list "dotted" (cons 1 (cons 2 (cons 3 4))) 2
                      '((wrong-type-argument listp (1 3 . 4)) (1 3 . 4)))))
    (let* ((list (nth 1 row))
           (result (condition-case err (delq (nth 2 row) list) (error err))))
      (unless (equal (list result list) (nth 3 row))
        (setq failures (1+ failures))
        (princ (format "DELQ-MISMATCH %s %S\n" (car row) (list result list))))))
  ;; About 190,000 multibyte and ASCII characters.  A linear reader needs a
  ;; fraction of a second; the limit only catches a superlinear one.
  (dolist (char (list #x3042 ?a))
    (let* ((row (concat "(:id \"0123456789\" :text \"" (make-string 60 char)
                        "\" :at 1234567890)"))
           (source (concat "(" (mapconcat #'identity (make-list 2000 row) "\n") ")"))
           (start (float-time))
           (value (read-from-string source))
           (seconds (- (float-time) start)))
      (unless (and (= (length (car value)) 2000) (< seconds 8.0))
        (setq failures (1+ failures))
        (princ (format "READ-MISMATCH char %d chars %d seconds %.2f\n"
                       char (length source) seconds)))))
  (princ (format "DELQ-READ-SMOKE mismatches=%d\n" failures)))
