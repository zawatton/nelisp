;;; par-bytecomp-closure-doc.el --- Literal docs in emitted closure constants -*- lexical-binding: t; -*-

(require 'bytecomp)
(defmacro par-bytecomp-instantiate (value)
  (list 'make-closure (symbol-function 'par-bytecomp-template) value))

(let* ((directory (make-temp-file "par-bytecomp-closure-doc-" t))
       (provider (expand-file-name "provider.el" directory))
       (consumer (expand-file-name "consumer.el" directory)))
  (unwind-protect
      (progn
        (with-temp-file provider
          (insert ";;; -*- lexical-binding: t; -*-\n"
                  "(defun par-bytecomp-template (k _) \"\\n\\n(fn K _)\" k)\n"))
        (byte-compile-file provider)
        (let ((load-force-doc-strings t))
          (load (concat provider "c") nil t t))
        (with-temp-file consumer
          (insert ";;; -*- lexical-binding: t; -*-\n"
                  "(defun par-bytecomp-emit (value) \"Doc for this file.\"\n"
                  "  (par-bytecomp-instantiate value))\n"))
        (byte-compile-file consumer)
        (with-temp-buffer
          (insert-file-contents-literally (concat consumer "c"))
          (prin1 (list (and (search-forward "\\n\\n(fn K _)" nil t) t)
                       (progn (goto-char (point-min))
                              (and (search-forward (concat provider "c") nil t) t))
                       (progn (goto-char (point-min))
                              (and (search-forward "(#$ . " nil t) t)))))
        (terpri))
    (delete-directory directory t)))
