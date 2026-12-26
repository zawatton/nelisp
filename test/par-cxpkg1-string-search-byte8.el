;;; -*- lexical-binding: t; -*-
(when (null (string-search "\377" "a\377ø"))
  (let ((source (expand-file-name "../lisp/nelisp-stdlib-plist-str.el"
                                  (file-name-directory load-file-name)))
        found)
    (with-temp-buffer
      (insert-file-contents source)
      (condition-case nil
          (while t
            (let ((form (read (current-buffer))))
              (when (and (eq (car-safe form) 'defun)
                         (eq (cadr form) 'string-search))
                (eval form)
                (setq found t))))
        (end-of-file nil)))
    (unless found (error "string-search definition not found"))))
(prin1 (list (string-search "\377" "a\377ø")
             (string-search "\200" "x\200ø")
             (string-search "ø" "aø")))
(terpri)
