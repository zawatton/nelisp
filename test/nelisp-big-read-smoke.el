;;; nelisp-big-read-smoke.el --- Reads past 8 MiB, bare binary -*- lexical-binding: t; -*-

;; An old runtime capped every file read at 8 MiB.  This runs on the reader
;; without a runtime image, on every target including Windows.  The value of
;; the last form is "bigread-ok", or the list of the reads that differ.
;; `insert-file-contents-literally' gets all 256 byte values, the decoding
;; reader printable ASCII.  Each 64 KiB block starts with its own number, so
;; a shifted or repeated block is noticed.

(let ((file (make-temp-file "nelisp-big-read"))
      (edge (* 8 1024 1024))
      (failed nil))
  (unwind-protect
      (dolist (case '((insert-file-contents-literally 0 256)
                      (insert-file-contents 33 90)))
        (let ((reader (car case))
              (body (make-string 65528 0))
              (parts nil)
              content size)
          (dotimes (i 65528)
            (aset body i (+ (nth 1 case) (% (+ (* i 7) (/ i 251)) (nth 2 case)))))
          (dotimes (n 144)
            (setq parts (cons (format "%08d" (- 143 n)) (cons body parts))))
          (setq content (apply #'concat parts)
                size (length content))
          (let ((coding-system-for-write 'no-conversion))
            (write-region content nil file nil 'silent))
          (dolist (range (list (list nil nil)
                               (list (+ edge 65536) (+ edge 65636))
                               (list (- edge 100) (+ edge 100))
                               (list (- size 50) (+ size 1000))
                               (list (+ size 10) (+ size 20))))
            (let ((beg (car range))
                  (end (car (cdr range))))
              (with-temp-buffer
                (set-buffer-multibyte nil)
                (funcall reader file nil beg end)
                (unless (string= (buffer-string)
                                 (substring content
                                            (min (or beg 0) size)
                                            (min (or end size) size)))
                  (setq failed (cons (list reader beg end (buffer-size))
                                     failed))))))))
    (delete-file file))
  (if failed (prin1-to-string failed) "bigread-ok"))
