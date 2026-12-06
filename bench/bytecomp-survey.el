;;; bytecomp-survey.el --- Compile the pinned package survey -*- lexical-binding: t; -*-

(require 'bytecomp)

(let* ((packages (file-name-as-directory (getenv "BYTECOMP_PACKAGES")))
       (output (file-name-as-directory (getenv "BYTECOMP_OUTPUT")))
       (specs '(("dash.el-2.20.0" "dash.el" "dash-functional.el")
                ("s.el-1.13.1" "s.el")
                ("f.el-v0.21.0" "f.el")
                ("compat-31.1.0.0" "compat-macs.el" "compat-26.el" "compat-27.el"
                 "compat-28.el" "compat-29.el" "compat-30.el" "compat-31.el"
                 "compat.el" "compat-tests.el")
                ("shrink-path.el-v0.3.1" "shrink-path.el")
                ("nerd-icons.el-0.1.0" "nerd-icons-data.el" "nerd-icons-faces.el"
                 "data/nerd-icons-data-codicon.el" "data/nerd-icons-data-devicon.el"
                 "data/nerd-icons-data-faicon.el" "data/nerd-icons-data-flicon.el"
                 "data/nerd-icons-data-ipsicon.el" "data/nerd-icons-data-mdicon.el"
                 "data/nerd-icons-data-octicon.el" "data/nerd-icons-data-pomicon.el"
                 "data/nerd-icons-data-powerline.el" "data/nerd-icons-data-sucicon.el"
                 "data/nerd-icons-data-wicon.el" "nerd-icons.el")
                ("anzu-0.67" "anzu.el")
                ("minions-v1.2.2" "minions.el")
                ("doom-modeline-v4.3.0" "doom-modeline-core.el" "doom-modeline-env.el"
                 "doom-modeline-segments.el" "doom-modeline.el")))
       (load-path (append (mapcar (lambda (spec) (expand-file-name (car spec) packages))
                                 specs)
                          (list (expand-file-name "nerd-icons.el-0.1.0/data" packages))
                          load-path))
       ;; Keep fontification and other editor change hooks out of the batch
       ;; compiler's input and output buffers in both runtimes.
       (inhibit-modification-hooks t)
       (byte-compile-dest-file-function
        (lambda (file) (expand-file-name (concat (file-name-nondirectory file) "c")
                                         output))))
  (dolist (spec specs)
    (dolist (file (cdr spec))
      (let* ((source (expand-file-name file (expand-file-name (car spec) packages)))
             (result (byte-compile-file source)))
        (princ (format "%S %s\n" result (file-name-nondirectory file)))
        (unless (memq result '(t no-byte-compile))
          (when-let* ((log (get-buffer byte-compile-log-buffer)))
            (with-current-buffer log
              (princ (buffer-string))))
          (error "Could not compile %s" source))))))
