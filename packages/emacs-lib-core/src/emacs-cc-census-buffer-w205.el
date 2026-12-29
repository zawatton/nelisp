;;; emacs-cc-census-buffer-w205.el --- Decompression availability  -*- lexical-binding: t; -*-

(unless (fboundp 'zlib-available-p)
  (defun zlib-available-p ()
    "Return t if zlib decompression is available in this runtime."
    ;; Windows loads libz-1.dll; elsewhere the gzip program is used.
    (and (fboundp 'zlib-decompress-region)
         (if (eq system-type 'windows-nt)
             (condition-case nil
                 (and (emacs-cc-decompress-1--zlib-functions) t)
               (error nil))
           (and (fboundp 'call-process-region)
                (fboundp 'executable-find)
                (executable-find "gzip")
                t)))))

(provide 'emacs-cc-census-buffer-w205)
