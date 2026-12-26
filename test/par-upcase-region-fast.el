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
                ('multibyte (concat "Σé中" (make-string 200 ?ä))))))
    (dolist (count '(1 10000))
      (dolist (command '(upcase-region downcase-region))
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
(dolist (text '("ß" "éA" "ΟΣ" "ΟΣ "))
  (dolist (command '(upcase-region downcase-region))
    (with-temp-buffer
      (insert text)
      (when (equal text "éA") (put-text-property 1 2 'face 'bold))
      (funcall command (point-min) (point-max))
      (prin1 (list 'unicode text command (buffer-string)
                   (get-text-property 1 'face)))
      (terpri))))

(dolist (case '(range read-only))
  (dolist (command '(upcase-region downcase-region))
    (with-temp-buffer
      (insert "abc")
      (let ((result
             (condition-case err
                 (progn
                   (if (eq case 'range)
                       (funcall command 0 4)
                     (put-text-property 1 3 'read-only t)
                     (funcall command 1 4))
                   'no-error)
               (error (cons (car err)
                            (mapcar (lambda (arg) (if (bufferp arg) 'buffer arg))
                                    (cdr err)))))))
        (prin1 (list 'error case command result))
        (terpri)))))
