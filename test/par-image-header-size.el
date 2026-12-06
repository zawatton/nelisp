;;; -*- lexical-binding: t; -*-
;; Synthetic headers intentionally omit pixel payloads.
(let* ((png (unibyte-string 137 80 78 71 13 10 26 10 0 0 0 13 73 72 68 82
                            0 0 1 0 0 0 0 128 8 6 0 0 0 0 0 0 0))
       (gif (concat "GIF89a" (unibyte-string 0 1 128 0 0 0 0)))
       (jpeg (unibyte-string 255 216 255 224 0 4 12 34 255 255 192
                             0 11 8 0 128 1 0 1 1 17 0))
       (svg "<?xml version='1.0'?><!-- test --><svg width='256' viewBox='0 0 4 2'/>")
       (xpm "/* XPM */\nstatic char *x[] = {\n\"256 128 2 1\",\n};")
       (xbm "#define x_width 256\n#define x_height 128\n")
       (pbm "P4\n# test\n256 128\n"))
  (dolist (entry (list (cons 'png png) (cons 'gif gif) (cons 'jpeg jpeg)
                       (cons 'svg svg) (cons 'xpm xpm) (cons 'xbm xbm)
                       (cons 'pbm pbm)))
    (let* ((spec (list 'image :type (car entry) :data (cdr entry)))
           (scaled (append spec '(:scale 2 :max-width 300 :max-height 120)))
           (cells (image-size scaled)))
      (princ (format "%s %S %S %S\n" (car entry)
                     (image-size spec t) (image-size scaled t)
                     (and (= (car cells) (/ 240.0 (frame-char-width)))
                          (= (cdr cells) (/ 120.0 (frame-char-height))))))))
  (let ((path (make-temp-file "nelisp-image-header")))
    (unwind-protect
        (progn
          (let ((coding-system-for-write 'no-conversion))
            (write-region (concat (make-string 160 ?\n) xbm) nil path nil 'silent))
          (princ (format "file %S\n" (image-size (list 'image :type 'xbm :file path) t))))
      (delete-file path)))
  (princ (format "truncated %S\n"
                 (condition-case err
                     (image-size (list 'image :type 'png :data (substring png 0 24)) t)
                   (error (car err))))))
