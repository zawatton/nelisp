;;; ir-ld400-row.el --- First compiled function definitions -*- lexical-binding: t; -*-

(defun selfgate-ld400 (n)
  "Load a fresh file of 400 compiled functions once per process."
  (unless (<= 0 n 1) (error "ld400 requires a fresh process per load"))
  (let ((file (selfgate-fixture-path 'file "ld400" "selfgate-load-" ".elc"))
        (coding-system-for-write 'no-conversion))
    (unwind-protect
        (progn
          (with-temp-buffer
            (insert ";ELC\037\0\0\0\n;;; Compiled\n;;; in Emacs version 31.1\n")
            ;; Emit the byte compiler's definition and doc reference
            ;; without interning the functions during fixture setup.
            (dotimes (index 400)
              (let ((doc (format "Doc %d.\n\n(fn X)\037" index)))
                (insert (format "\n#@%d " (1+ (length doc))))
                (let ((offset (1- (point))))
                  (insert doc
                          (format "\n(defalias 'selfgate-ld400-f%d #[257 \"\\211\\300\\\\\\207\" [%d] 3 (#$ . %d)])\n"
                                  index index offset)))))
            (write-region (point-min) (point-max) file nil 'silent))
          (when (= n 1)
            (unless (load file nil t t) (error "Could not load %s" file))
            (let ((name (intern-soft "selfgate-ld400-f399")))
              (unless (and name (byte-code-function-p (symbol-function name))
                           (= (funcall name 2) 401))
                (error "Missing compiled definition from %s" file)))))
      (delete-file file)))
  (princ "LD400-COMPLETE\n"))
