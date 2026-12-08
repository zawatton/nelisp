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
          (unless (and (equal comp-native-version-dir
                              (concat emacs-version "-" comp-abi-hash))
                       (equal comp-abi-hash nelisp--eln-abi-hash)
                       (consp (nth 6 nelisp--eln-abi-inputs))
                       (equal comp-native-version-dir
                              (apply #'nelisp--eln-version-directory
                                     (copy-tree nelisp--eln-abi-inputs))))
            (error "NeLisp's cache directory does not reproduce its producer ABI"))
          (dotimes (index (length nelisp--eln-abi-inputs))
            (let* ((inputs (copy-tree nelisp--eln-abi-inputs))
                   (value (nth index inputs)))
              (setcar (nthcdr index inputs)
                      (if (listp value)
                          (cons "changed(0 . 0)" value)
                        (concat value "-changed")))
              (when (equal comp-native-version-dir
                           (apply #'nelisp--eln-version-directory inputs))
                (error "ABI input %d did not invalidate the cache" index))))
          (let ((inputs (copy-tree nelisp--eln-abi-inputs)))
            (setcar (nthcdr 6 inputs) (reverse (nth 6 inputs)))
            (when (equal comp-native-version-dir
                         (apply #'nelisp--eln-version-directory inputs))
              (error "Primitive signature order did not invalidate the cache"))))
        (let* ((name (comp-el-to-eln-rel-filename source))
               (path-hash (substring (md5 (file-truename source)) 0 8))
               (source-hash (substring (md5 source-text) 0 8)))
          (prin1 (list (and (string-prefix-p (concat emacs-version "-") comp-native-version-dir)
                            (= (+ (length emacs-version) 9) (length comp-native-version-dir))
                            (string-match-p "[0-9a-f]\\{8\\}\\'" comp-native-version-dir)
                            t)
                       (equal name (concat "leaf-" path-hash "-" source-hash ".eln"))))
          (terpri)))
    (delete-directory root t)))
