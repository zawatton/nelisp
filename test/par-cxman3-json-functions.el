;;; -*- lexical-binding: t; -*-
(let ((parsed (json-parse-string "[1,2]" :array-type 'list))
      (null-parsed (json-parse-string "null"))
      (buffer-parsed (with-temp-buffer
                       (insert "[1,2]")
                       (goto-char (point-min))
                       (json-parse-buffer :array-type 'list)))
      (serialized (json-serialize '((a . 1))))
      (inserted (with-temp-buffer
                  (json-insert '((a . 1)))
                  (buffer-string)))
      (empty-serialized (json-serialize nil))
      (empty-inserted (with-temp-buffer (json-insert nil) (buffer-string))))
  (prin1 (list parsed null-parsed buffer-parsed serialized inserted empty-serialized empty-inserted
               (condition-case e (json-parse-string nil) (error (cons 'error e)))
               (condition-case e (json-parse-buffer nil) (error (cons 'error e)))
               (condition-case e (json-serialize 'bad) (error (cons 'error e)))
               (condition-case e (json-insert 'bad) (error (cons 'error e)))))
  (terpri))
