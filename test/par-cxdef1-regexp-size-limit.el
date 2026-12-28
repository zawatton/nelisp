;;; par-cxdef1-regexp-size-limit.el --- GNU regexp compiled buffer limit -*- lexical-binding: t; -*-
(when (and (fboundp 'nlre--string-match-entry) load-file-name)
  (load (expand-file-name "../lisp/nelisp-stdlib-regexp.el"
                          (file-name-directory load-file-name)) nil t t))
(defun cxdef1-size-match (length)
  (condition-case err
      (if (fboundp 'nlre--string-match-entry)
          (nlre--string-match-entry (make-string length ?a) "")
        (string-match (make-string length ?a) ""))
    (error (list 'error (car err) (cdr err)))))
(prin1 (list (cxdef1-size-match 32504)
             (cxdef1-size-match 32505)
             (cxdef1-size-match 32506)
             (cxdef1-size-match 40000)
             (condition-case err (if (fboundp 'nlre--string-match-entry)
                                     (nlre--string-match-entry 7 "")
                                   (string-match 7 ""))
               (error (list 'error (car err) (cdr err))))))
(terpri)
