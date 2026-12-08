;;; par-native-comp-async-unwritable.el --- Async output directory -*- lexical-binding: t; -*-

(let* ((directory (make-temp-file "par-native-unwritable-" t))
       (source (expand-file-name "leaf.el" directory))
       (cache (expand-file-name "cache" directory))
       (native-comp-eln-load-path (list cache))
       (text-quoting-style 'grave)
       (local (fboundp 'nelisp--native-subr-create))
       hashed
       (observe (lambda (&rest _) (setq hashed t))))
  (unwind-protect
      (progn
        (with-temp-file source (insert "(defun par-unwritable-leaf () 17)\n"))
        (make-directory cache)
        (set-file-modes cache #o555)
        (when (file-writable-p cache)
          (error "Fixture requires an unwritable cache directory"))
        (when local
          (advice-add 'comp-el-to-eln-rel-filename :before observe))
        (prin1 (condition-case err
                   (native-compile-async source)
                 (error err)))
        (terpri)
        (prin1 comp-files-queue)
        (terpri)
        (when hashed
          (error "An unwritable cache triggered source hashing")))
    (when local
      (advice-remove 'comp-el-to-eln-rel-filename observe))
    (when (file-directory-p cache)
      (set-file-modes cache #o755))
    (delete-directory directory t)))
