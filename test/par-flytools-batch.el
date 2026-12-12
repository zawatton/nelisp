;;; par-flytools-batch.el --- Self-invoked Lisp checkers -*- lexical-binding: t; -*-

;; Supply configuration and work as separate actions, then consume the
;; file argument like an external checker.  Keep stdout separate from
;; stderr so a misplaced diagnostic cannot pass.
(let ((program (expand-file-name invocation-name invocation-directory))
      (stderr (make-temp-file "checker-stderr"))
      (file (make-temp-file "checker-" nil ".el"
                            ";;; -*- lexical-binding: t; -*-\n(defun sample (x) (+ x missing-variable))\n")))
  (unwind-protect
      (dolist (checker '(bytecomp checkdoc))
        (let* ((compile-p (eq checker 'bytecomp))
               (action (if compile-p '(require 'bytecomp)
                         '(progn (require 'elisp-mode) (require 'checkdoc))))
               (work
                (if compile-p
                    '(byte-compile-file source)
                  '(with-temp-buffer
                     (insert-file-contents source 'visit)
                     (delay-mode-hooks (emacs-lisp-mode))
                     (checkdoc-current-buffer t)
                     (with-current-buffer checkdoc-diagnostic-buffer
                       (princ (buffer-string))))))
               (form `(unwind-protect
                          (progn
                            (when (equal (car command-line-args-left) "--")
                              (pop command-line-args-left))
                            (let ((source (car command-line-args-left))) ,work))
                        (setq command-line-args-left nil))))
          (with-temp-buffer
            (let* ((status (call-process program nil (list t stderr) nil
                                         "-Q" "--batch" "--eval" (prin1-to-string action)
                                         "--eval" (prin1-to-string form) "--" file))
                   (out (buffer-string))
                   (err (with-temp-buffer
                          (insert-file-contents stderr)
                          (buffer-string))))
              (prin1 (list checker status
                           (if compile-p (equal out "") (equal err ""))
                           (and (if compile-p
                                    (string-match-p ":2:24: Warning: reference to free variable" err)
                                  (string-match-p ":2: All variables and subroutines" out))
                                t)))
              (terpri)))))
    (delete-file file)
    (delete-file stderr)
    (when (file-exists-p (concat file "c")) (delete-file (concat file "c")))))
