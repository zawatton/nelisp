;;; par-query-replace-search.el --- buffer search comparison rows -*- lexical-binding: t; -*-

(load (expand-file-name "../packages/emacs-lib-core/src/emacs-replace.el"
                        (file-name-directory load-file-name)) nil t)

(defun par-query-replace-search--run (text regexp replacement)
  (with-temp-buffer
    (insert text)
    (goto-char (point-min))
    (let ((count (emacs-query-replace-region
                  regexp replacement
                  (lambda (_match _beg _end) 'act-all))))
      (list count (secure-hash 'sha256 (buffer-string))))))

(dolist (shape '(short long multibyte))
  (let* ((line (pcase shape
                 ('short "a a")
                 ('long (concat (make-string 32 ?a) " b"))
                 ('multibyte "éaé ß")))
         (literal (if (eq shape 'multibyte) "é" "a"))
         (regexp (if (eq shape 'multibyte) "é+" "a+"))
         (ten-thousand (mapconcat (lambda (n)
                                    (if (zerop (% n 100)) line "unmatched"))
                                  (number-sequence 1 10000) "\n")))
    (dolist (pair (list (cons 1 line) (cons 10000 ten-thousand)))
      (dolist (pattern (list literal regexp))
        (prin1 (list shape (car pair) pattern
                     (par-query-replace-search--run (cdr pair) pattern "z")))
        (terpri)))))

(dolist (regexp '("[" "a+"))
  (with-temp-buffer
    (insert "aaa")
    (goto-char (point-min))
    (let ((result
           (condition-case err
               (list 'ok (emacs-query-replace-region
                         regexp "z" (lambda (_m _b _e) 'act-all)))
             (error (cons (car err) (cdr err))))))
      (prin1 (list 'error regexp result))
      (terpri))))
