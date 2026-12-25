;;; par-file-name-local.el --- Local file-name return values and errors -*- lexical-binding: t; -*-

(defun par-file-name-local-handler (operation name)
  (cond ((eq operation 'file-name-as-directory)
         (if (equal name "/virtual:invalid") t "/handled/"))
        ((eq operation 'file-symlink-p) "relative-target")
        ((eq operation 'directory-file-name) "/dev/null/nonexistent")))

(defun par-file-name-local-result (name thunk)
  (prin1 (list name (condition-case err (funcall thunk) (error err))))
  (terpri))

(let ((file-name-handler-alist '(("\\`/virtual:" . par-file-name-local-handler))))
  (put 'par-file-name-local-handler 'operations
       '(file-name-as-directory file-symlink-p directory-file-name))
  (par-file-name-local-result
   'directory-handler (lambda () (file-name-as-directory "/virtual:dir")))
  (par-file-name-local-result
   'readlink-handler (lambda () (file-symlink-p "/virtual:link")))
  (par-file-name-local-result
   'directory-open-handler (lambda () (directory-files "/virtual:dir")))
  (par-file-name-local-result
   'invalid-directory-handler (lambda () (file-name-as-directory "/virtual:invalid"))))

(let ((file-name-handler-alist nil))
  (par-file-name-local-result
   'double-root (lambda () (directory-file-name "//")))
  (par-file-name-local-result
   'directory-string
   (lambda ()
     (let ((name (propertize "/local/" 'face 'bold)))
       (let ((result (file-name-as-directory name)))
         (list result (eq name result) (text-properties-at 0 result))))))
  (par-file-name-local-result
   'empty-multibyte-directory
   (lambda ()
     (let ((result (file-name-as-directory (string-as-multibyte ""))))
       (list result (multibyte-string-p result)))))
  (par-file-name-local-result
   'directory-nondirectory-component
   (lambda () (directory-files "/dev/null/nonexistent/")))
  (par-file-name-local-result
   'directory-overlong-component
   (lambda ()
     (let ((path (concat "/" (make-string 256 ?x))))
       (condition-case err
           (directory-files path)
         (file-error (list (car err) (nth 1 err) (nth 2 err)
                           (equal (nth 3 err) path))))))))
