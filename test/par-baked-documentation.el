;;; par-baked-documentation.el --- GNU function docs after image restore -*- lexical-binding: t; -*-

(require 'seq)
(require 'gv)

(dolist (name '(seq-filter when gv-deref string-match-p
                font-lock-default-function))
  (prin1 (list name (documentation name t)))
  (terpri))

;; Use GNU's file-offset representation without needing a compiler at run time.
(let* ((file (make-temp-file "par-baked-doc-" nil ".elc"))
       (doc "External documentation, λ.")
       (block (concat " " doc "\037"))
       (prefix (format ";ELC\037\0\0\0\n;;; in Emacs version 31.1\n#@%d"
                       (string-bytes block)))
       (position (1+ (string-bytes prefix)))
       (coding-system-for-write 'no-conversion)
       (documentation-dynamic-reload nil))
  (unwind-protect
      (progn
        (write-region
         (encode-coding-string
          (concat prefix block
                  (format "\n(defalias 'par-baked-doc--external #[257 \"\\207\" [] 2 (#$ . %d)])\n"
                          position))
          'utf-8)
         nil file nil 'silent)
        (load file nil t t)
        (when (fboundp 'nemacs-runtime-image-materialize-documentation)
          (nemacs-runtime-image-materialize-documentation))
        (when (fboundp 'nelisp--write-stdout-bytes)
          (delete-file file))
        (prin1 (list 'external-doc
                     (documentation (symbol-function 'par-baked-doc--external) t)))
        (terpri))
    (when (file-exists-p file)
      (delete-file file))))
