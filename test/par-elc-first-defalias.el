;;; par-elc-first-defalias.el --- First compiled definitions -*- lexical-binding: t; -*-

(let* ((file (make-temp-file "par-elc-first-defalias-" nil ".elc"))
       (header ";ELC\037\0\0\0\n;;; Compiled\n;;; in Emacs version 31.1\n")
       (doc "Original.\n\n(fn)\037")
       (skip (format "\n#@%d " (1+ (length doc))))
       (offset (+ (length header) (length skip)))
       (contents
        (concat header skip doc
                (format "\n(defalias 'par-elc-first-plain #[0 \"\\300\\207\" [41] 1 (#$ . %d)])\n"
                        offset)
                "(defalias 'par-elc-first-advised #[0 \"\\300\\207\" [42] 1])\n"))
       (coding-system-for-write 'no-conversion)
       (original-fset (symbol-function 'fset))
       fset-called hook-seen)
  (unwind-protect
      (progn
        (write-region contents nil file nil 'silent)
        (put 'par-elc-first-advised 'defalias-fset-function
             (lambda (name definition)
               (setq hook-seen (list (byte-code-function-p definition)
                                     (car current-load-list)))
               (funcall original-fset name definition)))
        (funcall original-fset 'fset
                 (lambda (name definition)
                   (when (eq name 'par-elc-first-plain)
                     (setq fset-called t))
                   (funcall original-fset name definition)))
        (unwind-protect (load file nil t t)
          (funcall original-fset 'fset original-fset))
        (prin1 (list 'first-definitions fset-called hook-seen
                     (par-elc-first-plain) (par-elc-first-advised)
                     (cdr (assoc file load-history))
                     (equal (symbol-file 'par-elc-first-plain 'defun) file)))
        (terpri)
        (let ((docref (aref (symbol-function 'par-elc-first-plain) 4)))
          (write-region (concat (substring contents 0 offset)
                                "Replaced." (substring contents (+ offset 9)))
                        nil file nil 'silent)
          (prin1 (list 'lazy-doc (consp docref)
                       (equal (car-safe docref) file) (cdr-safe docref)
                       (documentation 'par-elc-first-plain))))
        (terpri))
    (put 'par-elc-first-advised 'defalias-fset-function nil)
    (delete-file file)))
