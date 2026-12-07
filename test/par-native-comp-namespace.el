;;; par-native-comp-namespace.el --- ELN ABI namespace -*- lexical-binding: t; -*-

(let* ((root (make-temp-file "par-native-comp-namespace-" t))
       (source (expand-file-name "leaf.el" root))
       (runtime (fboundp 'nelisp--native-subr-create))
       (source-text "(defun par-native-comp-namespace-leaf () 17)\n"))
  (unwind-protect
      (progn
        (write-region source-text nil source nil 'silent)
        (when runtime
          (when (member comp-native-version-dir '("31.1-ba35c031" "31.1-1efb1107"))
            (error "NeLisp's ELN directory aliases a GNU 31.1 build"))
          (unless (string-suffix-p "/nelisp/eln-cache/"
                                   (file-name-as-directory (car native-comp-eln-load-path)))
            (error "NeLisp's default cache must survive GNU cache pruning"))
          (unless (equal comp-native-version-dir (concat "31.1-" nelisp--eln-abi-hash))
            (error "NeLisp's cache directory does not use its producer ABI")))
        (let* ((name (comp-el-to-eln-rel-filename source))
               (path-hash (substring (md5 (file-truename source)) 0 8))
               (source-hash (substring (md5 source-text) 0 8)))
          (prin1 (list (and (string-match-p "\\`31\\.1-[0-9a-f]\\{8\\}\\'" comp-native-version-dir) t)
                       (equal name (concat "leaf-" path-hash "-" source-hash ".eln"))))
          (terpri)))
    (delete-directory root t)))
