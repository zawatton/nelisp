;;; par-elc-load-scope.el --- Compiled load scope and callbacks -*- lexical-binding: t; -*-

(defvar par-elc-load-scope--during nil)

(let* ((directory (file-name-as-directory (make-temp-file "par-elc-load-scope-" t)))
       ;; Use a non-.elc suffix to exercise header detection as well.
       (file (expand-file-name "compiled.data" directory))
       (bad-file (expand-file-name "bad.elc" directory))
       (coding-system-for-write 'no-conversion)
       (parent load-file-name)
       (regexp (concat "\\`" (regexp-quote file) "\\'"))
       events)
  (unwind-protect
      (progn
        (write-region (concat ";ELC\037\0\0\0\n;;; Compiled\n;;; in Emacs version 31.1\n"
                              "(defvar par-elc-load-scope--value 26)\n"
                              "(setq par-elc-load-scope--during\n"
                              " (list load-file-name load-true-file-name load-in-progress\n"
                              "       lexical-binding (copy-sequence current-load-list)))\n")
                      nil file nil 'silent)
        (write-region "(setq par-elc-load-scope--during 'unexpected)\n"
                      nil bad-file nil 'silent)
        (let ((after-load-alist
               (list (list regexp (lambda () (push 'after-file events)))))
              (after-load-functions
               (list (lambda (loaded)
                       (when (equal file loaded)
                         (push (list 'after-hook (equal load-file-name parent)
                                     (cdr (assoc file load-history)))
                               events))))))
          (load file nil t t)
          (prin1 (list 'scope
                       (equal (nth 0 par-elc-load-scope--during) file)
                       (equal (nth 1 par-elc-load-scope--during) file)
                       (nth 2 par-elc-load-scope--during)
                       (nth 3 par-elc-load-scope--during)
                       (car (nth 4 par-elc-load-scope--during))
                       (equal (symbol-file 'par-elc-load-scope--value 'defvar) file)
                       (nreverse events)))
          (terpri))
        (prin1 (list 'failures
                     (condition-case err (load bad-file t t t) (error (car err)))
                     (load (expand-file-name "missing.elc" directory) t t t)
                     (assoc bad-file load-history)))
        (terpri))
    (delete-directory directory t)))
