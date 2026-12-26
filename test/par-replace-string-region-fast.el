;;; par-replace-string-region-fast.el --- literal region replacement rows -*- lexical-binding: t; -*-

(defun par-replace-string-region-fast--run (text from replacement start)
  (with-temp-buffer
    (insert text)
    (goto-char start)
    (let ((count (replace-string-in-region from replacement start (point-max))))
      (list count (point) (secure-hash 'sha256 (buffer-string))
            (match-data t)))))

(dolist (shape '(short long multibyte))
  (let* ((from (pcase shape
                 ('short "a")
                 ('long (make-string 64 ?a))
                 ('multibyte "é")))
         (replacement (pcase shape
                        ('short "z")
                        ('long "x")
                        ('multibyte "Ω")))
         (line (pcase shape
                 ('short "a-a")
                 ('long (concat (make-string 64 ?a) "x"))
                 ('multibyte "éaé")))
         (many (mapconcat (lambda (n) (if (zerop (% n 100)) line "unmatched"))
                          (number-sequence 1 10000) "\n")))
    (dolist (pair (list (cons 1 line) (cons 10000 many)))
      (prin1 (list shape (car pair)
                   (par-replace-string-region-fast--run
                    (cdr pair) from replacement 1)))
      (terpri))))

(with-temp-buffer
  (insert "none")
  (prin1 (list 'no-match (replace-string-in-region "z" "x")))
  (terpri))

(with-temp-buffer
  (insert "abc")
  (put-text-property 1 2 'face 'bold)
  (prin1 (list 'properties
               (replace-string-in-region "a" (propertize "z" 'face 'italic))
               (buffer-string) (get-text-property 1 'face)))
  (terpri))

(dolist (case '(start end read-only))
  (with-temp-buffer
    (insert "abc")
    (let ((result
           (condition-case err
               (progn
                 (pcase case
                   ('start (replace-string-in-region "a" "z" 0 3))
                   ('end (replace-string-in-region "a" "z" 1 4))
                   ('read-only
                    (put-text-property 1 2 'read-only t)
                    (replace-string-in-region "a" "z" 1 3)))
                 'no-error)
             (error (cons (car err)
                          (mapcar (lambda (arg) (if (bufferp arg) 'buffer arg))
                                  (cdr err)))))))
      (prin1 (list 'error case result))
      (terpri))))
