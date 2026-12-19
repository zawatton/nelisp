;;; regexp-native-harvest.el --- Read-only source regexp census -*- lexical-binding: t; -*-
;; Run in GNU: ROOT and RX_CORPUS environment variables select input/output.
(require 'cl-lib)
(defvar rxh-patterns (make-hash-table :test 'equal))
(defun rxh-add (pattern file)
  (when (stringp pattern)
    (puthash pattern (cons file (gethash pattern rxh-patterns)) rxh-patterns)))
(defun rxh-strings (form file)
  (let ((stack (list form)) (seen (make-hash-table :test 'eq)))
    (while stack
      (let ((item (pop stack)))
        (cond ((and (or (consp item) (vectorp item)) (gethash item seen)) nil)
              ((stringp item) (rxh-add item file))
              ((consp item) (puthash item t seen)
               (push (cdr item) stack) (push (car item) stack))
              ((vectorp item)
               (puthash item t seen)
               (let ((i (length item)))
                 (while (> i 0) (setq i (1- i)) (push (aref item i) stack)))))))))
(defun rxh-walk (form file)
  ;; A work stack avoids exhausting GNU's evaluator on long quoted lists.
  ;; Dotted metadata is data, not a call with a literal first argument.
  (let ((stack (list form)) (seen (make-hash-table :test 'eq)))
    (while stack
      (let ((item (pop stack)))
        (cond
         ((and (or (consp item) (vectorp item)) (gethash item seen)) nil)
         ((consp item)
          (puthash item t seen)
          (when (consp (cdr item))
            (when (memq (car item) '(re-search-forward re-search-backward looking-at looking-at-p
                                    string-match string-match-p posix-string-match))
              (rxh-add (cadr item) file))
            ;; Keyword forms may contain non-regexp strings. Preserve their
            ;; provenance; GNU validates their regexp syntax independently.
            (when (or (eq (car item) 'syntax-propertize-rules)
                      (and (memq (car item) '(defvar defconst))
                           (symbolp (cadr item))
                           (string-match-p "font-lock.*keywords" (symbol-name (cadr item)))))
              (rxh-strings (cddr item) file)))
          (push (cdr item) stack) (push (car item) stack))
         ((vectorp item)
          (puthash item t seen)
          (let ((i (length item)))
            (while (> i 0) (setq i (1- i)) (push (aref item i) stack)))))))))
(let* ((root (getenv "RX_ROOT"))
       (files (append (directory-files-recursively (expand-file-name "vendor" root) "\\.el\\'")
                      (directory-files-recursively (expand-file-name "packages" root) "\\.el\\'")
                      (directory-files (expand-file-name "test" root) t "\\`par-.*\\.el\\'")
                      (list (expand-file-name "bench/census/regexp-parity1.el" root))))
       (read-errors 0) (invalid 0) rows)
  (dolist (file files)
    (with-temp-buffer
      (insert-file-contents file)
      (goto-char 1)
      (condition-case err
          (while t (rxh-walk (read (current-buffer)) (file-relative-name file root)))
        (end-of-file nil)
        (error (setq read-errors (1+ read-errors))
               (princ (format "READ-ERROR %s %S\n" (file-relative-name file root) err))))))
  (maphash (lambda (pattern sources)
             (condition-case nil
                 (progn (string-match-p pattern "")
                        (push (cons pattern (delete-dups sources)) rows))
               (invalid-regexp (setq invalid (1+ invalid))))) rxh-patterns)
  (let ((coding-system-for-write 'utf-8-emacs))
    (with-temp-file (getenv "RX_CORPUS") (prin1 rows (current-buffer))))
  (princ (format "files=%d unique=%d valid=%d invalid=%d read-errors=%d\n"
                 (length files) (hash-table-count rxh-patterns) (length rows) invalid read-errors)))
