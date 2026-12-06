;;; par-load-exact.el --- Exact loads, fallback resolution and file references -*- lexical-binding: t; -*-

(defvar load-path-filter-function)

(let* ((dir (make-temp-file "par-load-exact-" t))
       (plain (expand-file-name "ordinary.el" dir))
       (link (expand-file-name "link.el" dir))
       (compiled (expand-file-name "named.elc" dir))
       (empty (expand-file-name "empty.elc" dir))
       (absent (expand-file-name "absent.el" dir))
       (process-environment (copy-sequence process-environment))
       (after-load-functions nil)
       (events nil))
  (unwind-protect
      (progn
        (with-temp-file plain
          (insert ";;; -*- lexical-binding: t; -*-\n"
                  "(defvar par-load-exact-name nil)\n"
                  "(setq par-load-exact-name (file-name-nondirectory load-file-name))\n"
                  "(progn (d\\efalias 'par-load-exact-function (lambda () 17)))\n"))
        (make-symbolic-link plain link)
        (write-region "" nil empty nil 'silent)
        (setenv "PAR_LOAD_EXACT_DIRECTORY" dir)
        (let ((after-load-functions
               (list (lambda (file) (push (file-name-nondirectory file) events)))))
          (prin1 (list (load link nil t t)
                       (symbol-value 'par-load-exact-name)
                       (funcall 'par-load-exact-function)
                       (load "$PAR_LOAD_EXACT_DIRECTORY/ordinary.el" nil t t)
                       (symbol-value 'par-load-exact-name)
                       (load empty nil t t)
                       (load absent t t t)
                       (load dir t t t)
                       (nreverse events)))
          (terpri))
        (let* ((load-path (list dir))
               (calls nil)
               (load-path-filter-function
                (lambda (path file suffixes)
                  (push (list (equal path load-path) (equal file plain) suffixes) calls)
                  path)))
          (load plain nil t t)
          (prin1 (list 'path-filter calls))
          (terpri))
        (let ((coding-system-for-write 'no-conversion))
          (write-region
           (concat ";ELC\037\000\000\000\n;;; Compiled\n;;; in Emacs version 31.1\n"
                   "(setq par-load-exact-first (file-name-nondirectory #$))\n"
                   "(setq load-file-name \"changed.elc\")\n"
                   "(setq par-load-exact-second #$)\n")
           nil compiled nil 'silent))
        (load compiled nil t t)
        (prin1 (list 'reader-reference (symbol-value 'par-load-exact-first)
                     (symbol-value 'par-load-exact-second)))
        (terpri))
    (delete-directory dir t)))
