;;; par-upcase-region-fast.el --- case conversion comparison row -*- lexical-binding: t; -*-

(defun par-upcase-region-fast--summary (text line-count command)
  (with-temp-buffer
    (dotimes (_ line-count) (insert text "\n"))
    (funcall command (point-min) (point-max))
    (secure-hash 'sha256 (buffer-string))))

(dolist (shape '(short long multibyte))
  (let ((text (pcase shape
                ('short "abc XYZ")
                ('long (make-string 64 ?a))
                ('multibyte (concat "ßΣé中" (make-string 200 ?ä))))))
    (dolist (count '(1 10000))
      (dolist (command '(upcase-region downcase-region capitalize-region upcase-initials-region))
        (prin1 (list shape count command
                     (par-upcase-region-fast--summary text count command)))
        (terpri)))))

(dolist (case '(range read-only))
  (with-temp-buffer
    (insert "abc")
    (let ((result
           (condition-case err
               (progn
                 (if (eq case 'range)
                     (upcase-region 0 4)
                   (put-text-property 1 3 'read-only t)
                   (upcase-region 1 4))
                 'no-error)
             (error (cons (car err)
                          (mapcar (lambda (arg) (if (bufferp arg) 'buffer arg))
                                  (cdr err)))))))
      (prin1 (list 'error case result))
      (terpri))))
