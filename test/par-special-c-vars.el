;;; par-special-c-vars.el --- C DEFVARs and Custom options are special -*- lexical-binding: t; -*-

;; GNU marks every C DEFVAR and every defcustom special, so a lexical-binding
;; `let' of one binds it dynamically and called functions see the binding.

(defun psc-out (x) (prin1 x) (terpri))
(defun psc-read-undo () buffer-undo-list)
(defun psc-read-truncate () truncate-lines)
(defun psc-read-gc () gc-cons-threshold)

(psc-out (list 'special
               (mapcar #'special-variable-p
                       '(buffer-undo-list truncate-lines word-wrap left-margin
                         gc-cons-threshold invocation-name key-translation-map
                         buffer-file-truename local-abbrev-table
                         called-interactively-p-functions abbrev-all-caps
                         only-global-abbrevs jka-compr-verbose))))

(with-temp-buffer
  (buffer-enable-undo)
  (psc-out (list 'callee
                 (let ((buffer-undo-list t)) (psc-read-undo))
                 (let* ((buffer-undo-list t)) (psc-read-undo))
                 (eval '(let ((buffer-undo-list t)) (psc-read-undo)) t)
                 (let ((truncate-lines 'bound)) (psc-read-truncate))
                 (let ((gc-cons-threshold 12345)) (psc-read-gc))))
  ;; Recording is suppressed inside the binding and resumes after it.
  (let ((buffer-undo-list t)) (insert "abc"))
  (psc-out (list 'after-let buffer-undo-list))
  (insert "d")
  (psc-out (list 'after-insert (length buffer-undo-list)))
  ;; Text properties under `with-silent-modifications' leave no record.
  (let ((before buffer-undo-list))
    (with-silent-modifications (put-text-property 1 3 'face 'bold))
    (psc-out (list 'silent (eq before buffer-undo-list) (buffer-modified-p)))))

;; The binding is unwound in its own buffer after `set-buffer' and on a signal.
(let ((a (generate-new-buffer "psc-a")) (b (generate-new-buffer "psc-b")))
  (unwind-protect
      (progn
        (with-current-buffer a (buffer-enable-undo))
        (with-current-buffer b (buffer-enable-undo))
        (set-buffer a)
        (let ((buffer-undo-list t))
          (set-buffer b)
          (psc-out (list 'other-buffer (psc-read-undo))))
        (psc-out (list 'restored
                       (buffer-local-value 'buffer-undo-list a)
                       (buffer-local-value 'buffer-undo-list b)))
        (set-buffer a)
        (condition-case err
            (let ((buffer-undo-list t)) (signal 'error '("boom")))
          (error (psc-out (list 'signal (cadr err) buffer-undo-list)))))
    (kill-buffer a) (kill-buffer b)))
