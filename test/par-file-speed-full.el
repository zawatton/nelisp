;;; par-file-speed-full.el --- Names emitted by the directory reader -*- lexical-binding: t; -*-

(let* ((root (make-temp-file "par-file-speed-full-" t))
       (default-directory (file-name-as-directory root))
       (file-name-handler-alist nil))
  (unwind-protect
      (progn
        (dolist (name '("accent-é" "first" "last"))
          (make-directory (concat default-directory name)))
        (let* ((names (directory-files root))
               (nosort (directory-files root nil nil t))
               (full (directory-files root t))
               (full-nosort (directory-files root t nil t))
               (match "^[fl]")
               (count (directory-files root nil match t 1)))
          (prin1 (list names
                       (equal full (mapcar (lambda (name) (concat default-directory name))
                                           names))
                       (equal full-nosort
                              (mapcar (lambda (name) (concat default-directory name)) nosort))
                       (directory-files root nil match)
                       (equal count (last (directory-files root nil match t)))
                       (file-directory-p (concat default-directory "first"))
                       (file-exists-p (concat default-directory "missing"))
                       (file-attributes (concat default-directory "missing"))))
          (terpri))
        (let* ((root (string-to-multibyte root))
               (default-directory (string-to-multibyte default-directory))
               (names (directory-files root t)))
          (prin1 (mapcar #'multibyte-string-p names))
          (terpri)))
    (delete-directory root t)))
