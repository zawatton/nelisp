;;; ir-md5l-row.el --- In-process MD5 benchmark -*- lexical-binding: t; -*-

(defvar nelisp--secure-hash-helper-cache)

(defun selfgate-md5l (n)
  "Hash a synthetic 338,196-byte buffer N times without external helpers."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert (make-string 338196 ?x))
    (let ((exec-path nil)
          (nelisp--secure-hash-helper-cache '((md5 . nil))))
      (dotimes (_ n)
        (setq selfgate-sink (md5 (current-buffer)))))
    (when (and (> n 0) (not (equal selfgate-sink "e4f4d4c8f1edfbe1ea2237612211d84a")))
      (error "Unexpected MD5 digest"))))
