;;; ir-fps-row.el --- Forward scan of 100,000 ASCII bytes -*- lexical-binding: t; -*-

(defun selfgate-fps (n)
  (with-temp-buffer
    (let ((line "(defun sample (x) (list x \"text\")) ;; example"))
      (insert (apply #'concat
                     (make-list 2000 (concat line (make-string (- 49 (length line)) 32) "\n")))))
    (emacs-lisp-mode)
    (syntax-propertize (point-max))
    (dotimes (_ n)
      (unless (and (zerop (car (parse-partial-sexp 1 100001)))
                   (= (point) (point-max)))
        (error "Incomplete forward scan")))
    (princ "IR-ROW-COMPLETE\n")))
