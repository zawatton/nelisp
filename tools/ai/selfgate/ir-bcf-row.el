;;; ir-bcf-row.el --- First file compilation -*- lexical-binding: t; -*-

(defun selfgate-bcf (n)
  "Compile a synthetic 150-function lexical Lisp file once in a fresh process."
  (let* ((dir (make-temp-file "selfgate-bcf-" t))
         (source (expand-file-name "small.el" dir))
         (output (concat source "c")))
    (unwind-protect
        (progn
          (with-temp-file source
            (insert ";;; -*- lexical-binding: t; -*-\n")
            (dotimes (i 150)
              (insert (format "(defun load1-f%d (x) (+ x %d))\n" (1+ i) (1+ i)))))
          (when (= n 1)
            (unless (and (byte-compile-file source)
                         (file-readable-p output)
                         (> (file-attribute-size (file-attributes output)) 0))
              (error "Failed to compile %s" source)))
          (princ "IR-ROW-COMPLETE\n"))
      (delete-directory dir t))))
