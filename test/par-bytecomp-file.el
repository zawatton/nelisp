;;; par-bytecomp-file.el --- File compilation and dynamic docs -*- lexical-binding: t; -*-

(require 'bytecomp)

(defun par-bytecomp--report (&rest values)
  (prin1 values)
  (terpri))

(let* ((fixtures (expand-file-name "fixtures/bytecomp/"
                                   (file-name-directory
                                    (or load-file-name buffer-file-name))))
       (dir (make-temp-file "par-bytecomp-" t))
       (doc (expand-file-name "a.el" dir))
       (skip (expand-file-name "skip.el" dir))
       (big (expand-file-name "big.el" dir))
       (coding-system-for-write 'utf-8-unix)
       (documentation-dynamic-reload nil))
  (unwind-protect
      (progn
        (copy-file (expand-file-name "a.el" fixtures) doc)
        (copy-file (expand-file-name "skip.el" fixtures) skip)
        (with-temp-file big
          (insert ";;; big.el --- Alist fixture -*- lexical-binding: t; -*-\n"
                  "(defvar bc-big-alist '(\n")
          (dotimes (i 7000)
            (insert (format "(\"nf-md-icon-name-%d\" . \"%c\")\n" i #xf0000)))
          (insert "))\n"))
        (let ((result (byte-compile-file doc)))
          (par-bytecomp--report 'doc result
            (and result
                 (with-temp-buffer
                   (insert-file-contents-literally (concat doc "c"))
                   (let ((count 0))
                     (while (search-forward "(#$ . " nil t)
                       (setq count (1+ count)))
                     count))))
          (when result
            (load (concat doc "c") nil t t)
            (par-bytecomp--report 'loaded-doc (bc-doc-function)
                                  (documentation 'bc-doc-function t)
                                  (documentation-property 'bc-doc-variable
                                                          'variable-documentation t))))
        (par-bytecomp--report 'skip (byte-compile-file skip)
                             (file-exists-p (concat skip "c")))
        (with-temp-file skip
          (insert ";;; skip.el -*- lexical-binding: t; no-byte-compile: nil -*-\n"
                  "(defconst bc-skip-value 42)\n"))
        (par-bytecomp--report 'compile (byte-compile-file skip)
                             (file-exists-p (concat skip "c")))
        (let ((result (byte-compile-file big)))
          (when result (load (concat big "c") nil t t))
          (par-bytecomp--report 'big result
                               (and result (length bc-big-alist))
                               (and result (cdar (last bc-big-alist))))))
    (delete-directory dir t)))
