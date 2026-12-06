;;; par-bytecomp-positioned-hash.el --- Jump table key identity -*- lexical-binding: t; -*-

(dolist (enabled '(nil t))
  (let* ((symbols-with-pos-enabled enabled)
         (name 'par-bytecomp-jump)
         (key (position-symbol name 10)))
    (dolist (test '(eq eql equal))
      (let ((table (make-hash-table :test test :size 1024)))
        (puthash key 42 table)
        (prin1 (list enabled test
                     (eq key name)
                     (gethash name table)
                     (gethash key table)
                     (gethash 'par-bytecomp-other table)
                     (= (sxhash-eq key) (sxhash-eq name))
                     (= (sxhash-eql key) (sxhash-eql name))
                     (= (sxhash-equal key) (sxhash-equal name))))
        (terpri)
        (remhash name table)
        (prin1 (hash-table-count table))
        (terpri)))))

;; Distinct interned symbol objects must stay distinct during bucket probes.
(let ((keys (mapcar (lambda (i) (intern (format "par-bytecomp-probe-%d" i)))
                    (number-sequence 0 31))))
  (dolist (test '(eq eql equal))
    (let ((table (make-hash-table :test test :size 32))
          (verified 0))
      (dolist (key keys)
        (puthash key (symbol-name key) table))
      (dolist (key keys)
        (when (equal (gethash key table) (symbol-name key))
          (setq verified (1+ verified))))
      (prin1 (list test
                   (hash-table-count table)
                   verified
                   (gethash (make-symbol (symbol-name (car keys))) table)))
      (terpri))))
