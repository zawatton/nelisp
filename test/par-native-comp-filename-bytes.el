;;; par-native-comp-filename-bytes.el --- ELN names from source bytes -*- lexical-binding: t; -*-

(let* ((root (make-temp-file "par-eln-bytes-" t))
       (file (expand-file-name "leaf.el" root))
       (gzip (concat file ".gz"))
       (coding-system-for-write 'no-conversion)
       (file-name-handler-alist nil)
       path-hash)
  (unwind-protect
      (progn
        (write-region "(defun par-eln-leaf () 17)\n" nil file nil 'silent)
        (setq path-hash (substring (secure-hash 'md5 (file-truename file)) 0 8))
        (let ((prefix (concat "leaf-" path-hash "-")))
          (dolist (case '(ordinary no-exec-path bad-path missing-directory
                          utf8 invalid-utf8 gzip-members gzip-stored gzip-dynamic zlib))
            (let ((exec-path (cond ((eq case 'no-exec-path) nil)
                                   ((eq case 'bad-path) '("/nonexistent"))
                                   (t exec-path)))
                  (process-environment (if (eq case 'bad-path)
                                           (cons "PATH=/nonexistent" process-environment)
                                         process-environment))
                  (default-directory (if (eq case 'missing-directory)
                                         (expand-file-name "missing/" root)
                                       default-directory))
                  (source file))
              (pcase case
                ('utf8 (write-region (encode-coding-string "é漢\n" 'utf-8) nil file nil 'silent))
                ('invalid-utf8 (write-region (unibyte-string 255 192 128 0 13 10)
                                            nil file nil 'silent))
                ((or 'gzip-members 'gzip-stored 'gzip-dynamic 'zlib)
                 (setq source gzip)
                 (write-region
                  (base64-decode-string
                   (pcase case
                     ('gzip-members "H4sIAAAAAAACAzu88tmeRf8PNDDwcgEAN0EzqwsAAAAfiwgAAAAAAAIDy0zPyy9KTQEATkHU1gcAAAA=")
                     ('gzip-stored "H4sIAAAAAAAEAwELAPT/w6nmvKL/wIAADQo3QTOrCwAAAA==")
                     ('gzip-dynamic "H4sIAAAAAAACA+3LsQmAMBSEYeuAO2QCtzpRCHkQgmLnLHbuYCG4i2vocwi7v7mDOz7LinW2WIciRSVNyj4oTd+uXBe/xuLVm2cXrv0+tudcmzYYFovFYrFYLBaLxWKxWCwW+7N9Ab4mVenAEgAA")
                     ('zlib "eJzty7EJgDAUhGHrgDtkArc6UQh5EIJi5yx27mAhuItr6HMIu7+5gzs+y4p1tliHIkUlTco+KE3frlwXv8bi1ZtnF679PrbnXJs2GBaLxWKxWCwWi8VisVgsFvuzfQFUaaHa")))
                  nil gzip nil 'silent)
                 (setq exec-path nil)))
              (let ((name (condition-case err (comp-el-to-eln-rel-filename source)
                            (error (car err)))))
                (prin1 (list case
                             (if (and (stringp name) (string-prefix-p prefix name))
                                 (substring name (length prefix))
                               name)))
                (terpri))))))
    (delete-directory root t)))
