;;; par-native-comp-calls.el --- Native compilation configuration and cache names -*- lexical-binding: t; -*-

(defun par-native-comp-row (name call)
  (let ((text-quoting-style 'grave))
    (prin1 (list name (condition-case err (funcall call) (error err))))
    (terpri)))

(defconst par-native-comp-nelisp (fboundp 'nelisp--native-subr-create))

(par-native-comp-row 'native-comp-eln-load-path
                     (lambda ()
                       (equal (mapcar (lambda (path)
                                        (file-name-nondirectory (directory-file-name path)))
                                      native-comp-eln-load-path)
                              (list (if par-native-comp-nelisp "nelisp-eln-cache" "eln-cache")
                                    "native-lisp"))))
(par-native-comp-row 'comp-native-version-dir
                     (lambda ()
                       (and (stringp comp-native-version-dir)
                            (string-prefix-p "31.1-" comp-native-version-dir))))
(par-native-comp-row 'native-comp-function-p
                     (lambda () (native-comp-function-p (lambda () nil))))

(require 'comp)
(require 'comp-run)

(dolist (name '(native-comp-async-jobs-number native-comp-speed
                native-comp-jit-compilation native-comp-deferred-compilation
                no-native-compile native-comp-enable-subr-trampolines))
  (par-native-comp-row name
                       (lambda ()
                         (let ((value (default-value name)))
                           (if (memq name '(native-comp-jit-compilation
                                            native-comp-deferred-compilation))
                               (eq value (not par-native-comp-nelisp))
                             value)))))
(par-native-comp-row 'deferred-alias
                     (lambda () (indirect-variable 'native-comp-deferred-compilation)))

(let* ((root (make-temp-file "par-native-comp-" t))
       (default-directory (file-name-as-directory root))
       (source (expand-file-name "sample.el"))
       (missing (expand-file-name "missing.el"))
       (cache (expand-file-name "cache"))
       (native-comp-eln-load-path (list cache)))
  (unwind-protect
      (progn
        (write-region ";;; -*- lexical-binding: t; -*-\n(defun par-native-comp-fixture () 17)\n"
                      nil source nil 'silent)
        (let* ((contents (with-temp-buffer
                           (insert-file-contents-literally source)
                           (secure-hash 'md5 (current-buffer))))
               (expected (concat "sample-" (substring (secure-hash 'md5 (file-truename source)) 0 8)
                                 "-" (substring contents 0 8) ".eln")))
          (par-native-comp-row 'comp-el-to-eln-rel-filename
                               (lambda ()
                                 (equal (comp-el-to-eln-rel-filename source) expected)))
          (par-native-comp-row 'comp-el-to-eln-filename
                               (lambda ()
                                 (equal (comp-el-to-eln-filename source cache)
                                        (expand-file-name expected
                                                          (expand-file-name comp-native-version-dir cache)))))
          (par-native-comp-row 'comp-el-to-eln-filename-default
                               (lambda ()
                                 (equal (comp-el-to-eln-filename source)
                                        (comp-el-to-eln-filename source cache))))
          (par-native-comp-row 'comp-el-to-eln-filename-preloaded
                               (lambda ()
                                 (let ((comp-file-preloaded-p t))
                                   (equal (file-name-nondirectory
                                           (directory-file-name
                                            (file-name-directory
                                             (comp-el-to-eln-filename source cache))))
                                          "preloaded")))))
        (par-native-comp-row 'comp-el-to-eln-filename-missing
                             (lambda ()
                               (condition-case err
                                   (comp-el-to-eln-filename missing cache)
                                 (file-missing (list (car err)
                                                     (file-name-nondirectory (cadr err))))))))
    (delete-directory root t)))
