;;; par-file-string-representations.el --- Filename inputs and startup -*- lexical-binding: t; -*-

(defvar par-file-string-loaded nil)
(defvar par-file-string-evaluated nil)

(defun par-file-string-result (thunk)
  (condition-case err
      (funcall thunk)
    (error (car err))))

(let* ((file-name-handler-alist nil)
       (root (make-temp-file "par-file-string-representations-" t))
       (default-directory (file-name-as-directory root))
       (path (concat default-directory "m0.el"))
       (mutated (copy-sequence (concat default-directory "x0.el")))
       (par-file-string-loaded nil)
       (par-file-string-evaluated nil))
  (unwind-protect
      (progn
        (write-region ";;; -*- lexical-binding: t; -*-\n(setq par-file-string-loaded t)\n" nil path nil 'silent)
        (aset mutated (length default-directory) ?m)
        (dolist (entry
                 (list (cons 'multibyte (string-to-multibyte path))
                       (cons 'decoded (decode-coding-string
                                       (encode-coding-string path 'utf-8) 'utf-8))
                       (cons 'mutated mutated)
                       (cons 'concat (concat default-directory "m0" ".el"))
                       (cons 'substring (substring (concat "!" path "!") 1 -1))
                       (cons 'properties (propertize (copy-sequence path) 'face 'bold))
                       (cons 'truename (par-file-string-result
                                        (lambda () (file-truename path))))
                       (cons 'expanded (expand-file-name "m0.el"))))
          (let ((name (cdr entry)))
            (prin1
             (cons (car entry)
                   (mapcar
                    (lambda (probe)
                      (par-file-string-result
                       (lambda () (equal (funcall (car probe) name) (cdr probe)))))
                    (list (cons #'file-name-directory default-directory)
                          (cons #'file-name-nondirectory "m0.el")
                          (cons #'expand-file-name path)
                          (cons #'file-truename path)
                          (cons #'directory-file-name path)
                          (cons #'file-name-as-directory (concat path "/"))
                          (cons #'file-exists-p t)
                          (cons (lambda (file) (integerp (file-attribute-size
                                                         (file-attributes file))))
                                t))))))
          (terpri))
        (let ((noninteractive t)
              (initial-buffer-choice nil)
              (inhibit-startup-screen t))
          (prin1
           (list 'command-line
                 (par-file-string-result
                  (lambda ()
                    (command-line-1
                     (mapcar #'string-to-multibyte
                             (list "-l" path "--eval" "(setq par-file-string-evaluated t)")))
                    'ok))
                 par-file-string-loaded par-file-string-evaluated))
          (terpri)
          (setq par-file-string-evaluated nil)
          (prin1
           (list 'eval-only
                 (par-file-string-result
                  (lambda ()
                    (command-line-1
                     (mapcar #'string-to-multibyte
                             '("--eval" "(setq par-file-string-evaluated t)")))
                    'ok))
                 par-file-string-evaluated))
          (terpri)))
    (delete-directory root t)))
