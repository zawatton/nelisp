;;; -*- lexical-binding: t; -*-
(defvar view-mode nil)
(let ((view-read-only nil) (view-mode nil))
  (with-temp-buffer
    (let ((on (progn (read-only-mode 1) buffer-read-only))
          (off (progn (read-only-mode -1) buffer-read-only)))
      (prin1 (list on off
                   (condition-case e (read-only-mode "bad")
                     (error (cons 'error (if (eq (car e) 'wrong-number-of-arguments) (list (car e) (nth 2 e)) e))))
                   (condition-case e (read-only-mode 1 2)
                     (error (cons 'error (if (eq (car e) 'wrong-number-of-arguments) (list (car e) (nth 2 e)) e))))))
      (terpri))))
