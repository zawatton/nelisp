;;; par-insert-file-ranged.el --- BEG, END, VISIT, REPLACE and errors -*- lexical-binding: t; -*-

(defvar par-insert-file-ranged--dir (make-temp-file "par-ifr" t))
(defun par-insert-file-ranged--try (function name &rest args)
  (with-temp-buffer
    (insert "XY")
    (goto-char 2)
    (let* ((file (expand-file-name name par-insert-file-ranged--dir))
           (result (condition-case err
                       (cadr (apply function file args))
                     (error (list (car err) (cadr err))))))
      (prin1 (list function name args result (buffer-string)))
      (terpri))))

(unwind-protect
    (let ((file (expand-file-name "f" par-insert-file-ranged--dir))
          (closed (expand-file-name "closed" par-insert-file-ranged--dir)))
      (write-region "abcdefghij" nil file nil 'silent)
      (write-region "x" nil closed nil 'silent)
      (set-file-modes closed 0)
      (dolist (function '(insert-file-contents insert-file-contents-literally))
        (dolist (args '((nil 2 5) (nil 20) (nil 20 30) (nil 5 2) (nil nil 100)
                        (nil -1) (nil 1.5) (nil "1") (nil 2 5 t)
                        (nil nil nil t) (nil 20 nil t) (t) (t 1)))
          (apply #'par-insert-file-ranged--try function "f" args))
        (dolist (name '("closed" "none" "." "/dev/null"))
          (par-insert-file-ranged--try function name nil 0 1))
        (par-insert-file-ranged--try function "/dev/null" nil)
        (par-insert-file-ranged--try function "/dev/zero" nil nil 4)))
  (delete-directory par-insert-file-ranged--dir t))
