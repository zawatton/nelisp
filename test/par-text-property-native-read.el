;;; par-text-property-native-read.el --- buffer property readers use native intervals -*- lexical-binding: t; -*-
;; get-text-property and text-properties-at read a native buffer's own
;; intervals: values, category inheritance, GNU plist order (newest first),
;; inherited insertion, deletion, explicit buffer objects and strings.
(defun ptnr-row (name form)
  (princ (format "%-26s %S\n" name (condition-case e (funcall form) (error (list 'ERR (car e)))))))
(put 'ptnr-cat 'face 'bold)
(put 'ptnr-cat 'help-echo "cat")
(ptnr-row "plist order" (lambda ()
  (with-temp-buffer
    (insert "abcdefghij")
    (add-text-properties 1 5 '(a 1 b 2))
    (put-text-property 1 3 'c 3)
    (add-text-properties 2 4 '(d 4 a 9))
    (set-text-properties 8 9 '(x 1 y 2))
    (list (text-properties-at 1) (text-properties-at 2) (text-properties-at 4)
          (text-properties-at 8) (text-properties-at 10)))))
(ptnr-row "values" (lambda ()
  (with-temp-buffer
    (insert "abcdefghij")
    (put-text-property 3 6 'face 'italic)
    (list (get-text-property 2 'face) (get-text-property 3 'face) (get-text-property 5 'face)
          (get-text-property 6 'face) (get-char-property 4 'face)))))
(ptnr-row "category" (lambda ()
  (with-temp-buffer
    (insert "abcdef")
    (put-text-property 2 4 'category 'ptnr-cat)
    (put-text-property 3 4 'face 'underline)
    (list (get-text-property 2 'face) (get-text-property 3 'face)
          (get-text-property 2 'help-echo) (get-char-property 2 'help-echo)))))
(ptnr-row "insert and delete" (lambda ()
  (with-temp-buffer
    (insert "abcdef")
    (put-text-property 2 5 'p 1)
    (goto-char 3) (insert "XY")
    (goto-char 4) (insert-and-inherit "Z")
    (goto-char 1) (delete-char 2)
    (list (buffer-string) (text-properties-at 1) (text-properties-at 2)
          (get-text-property 3 'p) (get-text-property 6 'p)))))
(ptnr-row "explicit buffer object" (lambda ()
  (let ((b (generate-new-buffer " ptnr")))
    (unwind-protect
        (progn
          (with-current-buffer b (insert "hello") (put-text-property 2 4 'q 'v))
          (with-temp-buffer
            (list (get-text-property 2 'q b) (text-properties-at 3 b)
                  (get-text-property 4 'q b))))
      (kill-buffer b)))))
(ptnr-row "strings" (lambda ()
  (let ((s (concat "ab" (propertize "cd" 'k 1 'j 2) "ef")))
    (list (get-text-property 2 'k s) (text-properties-at 3 s) (get-text-property 4 'k s)))))
(ptnr-row "errors" (lambda ()
  (with-temp-buffer
    (insert "abc")
    (list (condition-case e (get-text-property 0 'p) (error (car e)))
          (condition-case e (text-properties-at 9) (error (car e)))
          (get-text-property 4 'p)))))
(ptnr-row "indirect buffer" (lambda ()
  (let* ((base (generate-new-buffer " ptnr-base"))
         (ind nil))
    (unwind-protect
        (progn
          (with-current-buffer base (insert "abcdefgh") (put-text-property 2 4 'r 1))
          (setq ind (make-indirect-buffer base " ptnr-ind"))
          (with-current-buffer ind
            (put-text-property 5 7 's 2)
            (let ((in-ind (list (get-text-property 2 'r) (text-properties-at 5) (get-text-property 6 's))))
              (with-current-buffer base
                (list in-ind (get-text-property 5 's) (text-properties-at 2))))))
      (when (buffer-live-p ind) (kill-buffer ind))
      (kill-buffer base)))))
