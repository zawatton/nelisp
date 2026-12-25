;;; par-file-speed2.el --- GNU filename handler return values -*- lexical-binding: t; -*-

(defun par-file-speed2-handler (operation _path)
  (if (eq operation 'file-name-directory) 'invalid "handled"))

(let ((file-name-handler-alist '(("\\`/par-file-speed2:" . par-file-speed2-handler))))
  (prin1 (list (file-name-directory "/par-file-speed2:leaf")
               (file-name-nondirectory "/par-file-speed2:leaf")))
  (terpri))

(defun par-file-speed2-bad-handler (&rest _arguments)
  'invalid)

(let ((file-name-handler-alist '(("\\`/par-file-speed2:" . par-file-speed2-bad-handler))))
  (prin1 (condition-case err
             (file-name-nondirectory "/par-file-speed2:leaf")
           (error err)))
  (terpri))

(let ((path (make-temp-file "par-file-speed2-")))
  (unwind-protect
      (let ((file-name-handler-alist nil))
        (let ((numeric (file-attributes path 'integer))
              (named (file-attributes path 'string)))
          (prin1 (list (integerp (nth 2 numeric))
                       (integerp (nth 3 numeric))
                       (equal (nth 2 named) (user-login-name (nth 2 numeric)))
                       (stringp (nth 3 named))
                       (file-attributes (concat path "/missing") 'string)))
          (terpri)))
    (delete-file path)))
