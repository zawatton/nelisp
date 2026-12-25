;;; par-elc-defvar-history.el --- Compiled defvar load history -*- lexical-binding: t; -*-

(defvar par-eld-history--during nil)

(let ((file (make-temp-file "par-eld-history-" nil ".elc"))
      (coding-system-for-write 'no-conversion))
  (unwind-protect
      (progn
        (write-region
         (concat ";ELC\037\0\0\0\n;;; Compiled\n;;; in Emacs version 31.1\n"
                 "(defvar par-eld-history--before 10)\n"
                 "(let ((load-file-name nil))\n"
                 "  (defvar par-eld-history--inside 20)\n"
                 "  (setq par-eld-history--during (copy-sequence current-load-list)))\n"
                 "(defvar par-eld-history--after 30)\n")
         nil file nil 'silent)
        (load file nil t t)
        (prin1
         (list 'compiled-defvar-history
               (mapcar (lambda (entry) (if (equal entry file) :file entry))
                       par-eld-history--during)
               (cdr (assoc file load-history))))
        (terpri))
    (delete-file file)))
