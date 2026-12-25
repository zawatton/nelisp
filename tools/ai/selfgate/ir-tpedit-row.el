;;; ir-tpedit-row.el --- typing in fontified text -*- lexical-binding: t; -*-

(defun selfgate-tpedit (n)
  "Insert one character inside a fontified interval and delete it, N times."
  (with-temp-buffer
    (let ((k 0))
      (while (< k 200)
        (insert (propertize "keyword" 'face 'font-lock-keyword-face) " name = "
                (propertize "\"str\"" 'face 'font-lock-string-face) ";\n")
        (setq k (1+ k))))
    (let ((i 0) (size (buffer-size)))
      (goto-char 103)
      (insert-and-inherit "a")
      (delete-char -1)
      (pcf-ir-request 0)
      (while (< i n)
        (goto-char 103)
        (insert-and-inherit "a")
        (delete-char -1)
        (setq i (1+ i)))
      (pcf-ir-request 1)
      (unless (= size (buffer-size))
        (error "Buffer size changed: %d to %d" size (buffer-size)))))
  (princ "IR-ROW-COMPLETE\n"))
