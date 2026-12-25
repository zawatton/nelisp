;;; small-fixture.el --- Shared byte-compilation workload -*- lexical-binding: t; -*-

(defun nelisp-test-write-small-el (file)
  "Write the 150-defun byte-compiler workload to FILE."
  (let ((coding-system-for-write 'utf-8-unix))
    (with-temp-file file
      (insert ";;; small.el --- fixture  -*- lexical-binding: t -*-\n")
      (dotimes (index 150)
        (insert (format "(defun small-fn-%d (x y)\n  \"Doc %d.\"\n"
                        index index)
                (format "  (let ((z (+ x y %d)))\n" index)
                "    (if (> z 10) (list z x) (mapcar #'1+ (list x y z)))))\n\n"))
      (insert "(provide 'small)\n;;; small.el ends here\n"))))
