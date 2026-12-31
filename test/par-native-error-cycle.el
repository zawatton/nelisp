;;; -*- lexical-binding: t; -*-
;; Test the uncaught-error path in a child, since it exits the evaluator.
(let* ((local (fboundp 'nelisp--syscall-readlink))
       (program (if local (nelisp--syscall-readlink "/proc/self/exe")
                  (expand-file-name invocation-name invocation-directory)))
       (arguments (when local
                    (split-string (nelisp--syscall-read-file "/proc/self/cmdline" t)
                                  "\0" t)))
       (dump (cadr (member "--cold-load-from" arguments)))
       (prefix (append (when local (if dump (list "--cold-load-from" dump)
                                     '("--no-runtime-dump")))
                       '("-Q" "--batch"))))
  (dolist (case '(((let ((x (vector 1 nil))) (aset x 1 x) (signal 'error (list x))) "[1 #1]")
                  ((let ((x (list nil))) (setcar x x) (signal 'error (list x))) "(#1)")
                  ((let ((x (list 1 2))) (setcdr (cdr x) x) (signal 'error (list x))) "1 2 1 2 . #2")
                  ((let ((x (record 'par-record nil))) (aset x 1 x) (signal 'error (list x))) "#s(par-record #1)")
                  ((let* ((v (vector nil)) (x (make-byte-code 0 "\300\207" v 1))) (aset v 0 x) (signal 'error (list x))) "[#1]")
                  ((let ((x (vector 7))) (signal 'error (list x x))) "[7] [7]")
                  ((let ((x nil)) (dotimes (_ 220) (setq x (vector x))) (signal 'error (list x)))
                   "Apparently circular structure being printed" "...")
                  ;; The error data is acyclic; the generated lambda on the
                  ;; backtrace contains a circular constant.
                  ((let* ((v (vector nil))
                          (f (list 'lambda nil (list 'quote v) '(error "backtrace"))))
                     (aset v 0 v) (eval (list f))) "backtrace")))
    (with-temp-buffer
      (let ((status (apply #'call-process program nil '(t t) nil
                           (append prefix (list "--eval" (prin1-to-string (car case)))))))
        (prin1 (list (and (integerp status) (> status 0))
                     (and (or (string-match-p (regexp-quote (cadr case)) (buffer-string))
                              (and (nth 2 case)
                                   (string-match-p (regexp-quote (nth 2 case)) (buffer-string)))) t)))
        (terpri)))))
