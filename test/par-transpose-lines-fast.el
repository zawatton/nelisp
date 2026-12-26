;;; par-transpose-lines-fast.el --- transpose-lines comparison rows -*- lexical-binding: t; -*-

(defun par-transpose-lines-fast--run (text line arg &optional error-mode)
  (with-temp-buffer
    (insert text)
    (goto-char (point-min))
    (forward-line (1- line))
    (let ((left (copy-marker (point) nil))
          (right (copy-marker (min (point-max) (+ (point) 2)) t))
          (result (condition-case err
                      (progn (transpose-lines arg) 'ok)
                    (error (cons (car err)
                                 (mapcar (lambda (value)
                                           (if (bufferp value) 'buffer value))
                                         (cdr err)))))))
      (list result (point) (marker-position left) (marker-position right)
            (buffer-size) (secure-hash 'sha256 (buffer-string))))))

(dolist (shape '(short long multibyte))
  (let* ((line (pcase shape
                 ('short "z")
                 ('long (concat (make-string 64 ?a) "z"))
                 ('multibyte (concat "é中" (make-string 64 ?ä)))))
         (unit (concat line "\na\n"))
         (many (mapconcat #'identity (make-list 5000 unit) "")))
    (dolist (pair (list (cons 2 unit) (cons 5000 many)))
      (prin1 (list shape (car pair)
                   (par-transpose-lines-fast--run (cdr pair) (car pair) 1)))
      (terpri))))

(dolist (case '(no-previous too-far read-only))
  (let* ((text (if (eq case 'no-previous) "one\n" "one\ntwo\n"))
         (line (if (eq case 'no-previous) 1 2))
         (arg (if (eq case 'too-far) 100 (if (eq case 'no-previous) 1 1)))
         (result
          (with-temp-buffer
            (insert text)
            (when (eq case 'read-only) (setq buffer-read-only t))
            (goto-char (point-min))
            (forward-line (1- line))
            (let ((out (condition-case err
                           (progn (transpose-lines arg) 'ok)
                         (error (cons (car err)
                                      (mapcar (lambda (value)
                                                (if (bufferp value) 'buffer value))
                                              (cdr err)))))))
              (list out (buffer-size) (secure-hash 'sha256 (buffer-string)))))))
    (prin1 (list 'case case result))
    (terpri)))
