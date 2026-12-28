;;; par-file-big-read.el --- Reads past 8 MiB -*- lexical-binding: t; -*-

;; An old runtime capped every file read at 8 MiB.  The files here are
;; larger, and their bytes depend on the position: each 64 KiB block starts
;; with its own number, so a shifted or repeated block changes the output.

(defconst par-bigread--blocks 144)
(defconst par-bigread--size (* par-bigread--blocks 65536))

(defun par-bigread--write (file first range)
  (let ((body (make-string 65528 first)))
    (dotimes (i 65528)
      (aset body i (+ first (% (+ (* i 7) (/ i 251)) range))))
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (dotimes (n par-bigread--blocks)
        (insert (format "%08d" n) body))
      (let ((coding-system-for-write 'no-conversion))
        (write-region (point-min) (point-max) file nil 'silent)))))

(defun par-bigread--read (reader file beg end)
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (let ((result (funcall reader file nil beg end)))
      (list (cadr result) (buffer-size) (md5 (current-buffer))))))

(let ((binary (make-temp-file "par-bigread-bin"))
      (text (make-temp-file "par-bigread-text"))
      (edge (* 8 1024 1024))
      (size par-bigread--size))
  (unwind-protect
      (progn
        ;; All byte values for the literal reader; printable ASCII for the
        ;; decoding reader, so that no coding detection is involved.
        (par-bigread--write binary 0 256)
        (par-bigread--write text ?! 90)
        (dolist (case `((insert-file-contents-literally . ,binary)
                        (insert-file-contents . ,text)))
          (dolist (range `((nil nil)
                           (,(+ edge 65536) ,(+ edge 65636))
                           (,(- edge 100) ,(+ edge 100))
                           (,(- size 50) ,size)
                           (,(- size 50) ,(+ size 1000))
                           (,(+ size 10) ,(+ size 20))
                           (0 ,(1+ edge))
                           (,(1- edge) nil)))
            (prin1 (list (car case) range
                         (condition-case err
                             (apply #'par-bigread--read (car case) (cdr case) range)
                           (error (car err)))))
            (terpri))))
    (delete-file binary)
    (delete-file text)))
