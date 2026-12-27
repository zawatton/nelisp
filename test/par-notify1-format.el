;; -*- lexical-binding: t -*-
(require 'enriched)
(setq inhibit-message t create-lockfiles nil)
(defvar f-root (file-name-as-directory (make-temp-file "fm2" t)))
(setq default-directory f-root)
(defmacro f (label &rest body)
  `(let ((v (condition-case e (progn ,@body) (error (list 'ERR (car e) (cdr e))))))
     (princ (format "%s: %s\n" ,label (replace-regexp-in-string (regexp-quote (directory-file-name f-root)) "ROOT" (prin1-to-string v) t t)))))
(defun f-bytes (name)
  (with-temp-buffer (insert-file-contents-literally name) (buffer-string)))
(defun f-text () (buffer-substring-no-properties (point-min) (point-max)))

(f "library" (list (fboundp 'format-decode) (fboundp 'format-annotate-function)
                   (and (assq 'text/enriched format-alist) t)))
(define-key global-map [f-none] nil)
(f "hello"
   (let ((b (find-file-noselect (expand-file-name "HELLO" data-directory))))
     (with-current-buffer b
       (list buffer-file-format (buffer-modified-p)
             (buffer-substring-no-properties 1 60)
             (and (search-forward "Japanese" nil t) t)
             (and (search-forward "<x-charset>" nil t) t)))))
(f "hello-insert"
   (with-temp-buffer
     (let ((r (insert-file-contents (expand-file-name "HELLO" data-directory))))
       (list (= (cadr r) (buffer-size)) (point) buffer-file-format
             (buffer-substring-no-properties 1 60)))))

(write-region "Content-Type: text/enriched\nText-Width: 70\n\n<bold>Hi</bold> <italic>there</italic>\n\n\nEnd << x\n" nil "e.txt" nil 'silent)
(f "decode"
   (with-current-buffer (find-file-noselect "e.txt")
     (list buffer-file-format major-mode (bound-and-true-p enriched-mode) (f-text)
           (get-text-property 1 'face) (buffer-modified-p) (null buffer-undo-list))))
(f "literally"
   (with-temp-buffer (insert-file-contents-literally "e.txt") (list buffer-file-format (buffer-size))))
(f "encode"
   (with-current-buffer (find-file-noselect "e.txt")
     (goto-char (point-max))
     (insert "more\n")
     (save-buffer)
     (list (f-bytes "e.txt") (f-text) (buffer-modified-p))))
(f "write-region-format"
   (with-temp-buffer
     (insert (propertize "bold" 'face 'bold) " plain\n")
     (setq buffer-file-format '(text/enriched))
     (write-region nil nil "w.txt" nil 'silent)
     (list (f-bytes "w.txt") (f-text))))
(f "auto-save-format"
   (with-current-buffer (find-file-noselect "e.txt")
     (insert "z")
     (auto-save-mode 1)
     (do-auto-save t t)
     (f-bytes buffer-auto-save-file-name)))
(defun f-rot (from to &optional _buffer)
  (save-excursion (rot13-region from to))
  to)
(add-to-list 'format-alist '(f-rot "rot13 test" "\\`ROT13\n" f-rot f-rot t nil))
(write-region "ROT13\nuryyb\n" nil "r.txt" nil 'silent)
(f "custom-decode"
   (with-temp-buffer
     (let ((r (insert-file-contents "r.txt")))
       (list (cadr r) (f-text)))))
(f "explicit"
   (with-temp-buffer
     (insert "abc\n")
     (list (format-encode-buffer 'f-rot) (f-text) buffer-file-format)))
(f "annotations"
   (with-temp-buffer
     (insert "abcdef")
     (add-to-list 'format-alist '(f-ann "annotate test" nil nil f-ann-to nil nil))
     (defun f-ann-to (from to _buffer) (list (cons from "<") (cons to ">")))
     (setq buffer-file-format '(f-ann))
     (write-region 2 5 "n.txt" nil 'silent)
     (f-bytes "n.txt")))
(f "unknown" (with-temp-buffer (format-decode 'no-such 0)))
