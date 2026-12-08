;;; par-native-comp-startup-cache.el --- ELN cache startup paths -*- lexical-binding: t; -*-

(let* ((home (file-name-as-directory (expand-file-name "~")))
       (cache (expand-file-name "eln-cache/" user-emacs-directory))
       (system-cache (cadr native-comp-eln-load-path))
       (local (fboundp 'nelisp--native-subr-create)))
  (prin1 (list (equal (car native-comp-eln-load-path) cache)
               (string-prefix-p home cache)
               (and system-cache
                    (file-name-absolute-p system-cache)
                    (equal (file-name-nondirectory (directory-file-name system-cache))
                           "native-lisp")
                    (or (not local)
                        (equal system-cache
                               (expand-file-name "../vendor/native-lisp/"
                                                 invocation-directory))))))
  (terpri))
