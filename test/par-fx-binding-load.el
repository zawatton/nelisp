;;; par-fx-binding-load.el --- Local search order and source load state -*- lexical-binding: t; -*-

(defun par-fx-binding-path (root result)
  (and result (substring result (length root))))

(defvar par-fx-binding-load-value nil)

(let* ((root (file-name-as-directory (make-temp-file "par-fx-binding-load-" t)))
       (first (concat root "first/"))
       (second (concat root "second/"))
       (wide (concat root "café/"))
       (directories (list first second wide))
       (file-name-handler-alist nil))
  (unwind-protect
      (progn
        (make-directory first)
        (make-directory second)
        (make-directory wide)
        (make-directory (concat first "probe.directory"))
        (with-temp-file (concat first "probe.el")
          (insert ";; -*- lexical-binding: t; -*-\n"
                  "(setq par-fx-binding-load-value (let ((x (list 3)))"
                  " (garbage-collect) (car x)))\n"
                  "(provide 'par-fx-binding-loaded)\n"))
        (with-temp-file (concat second "probe.el")
          (insert "(error \"wrong search directory\")\n"))
        (with-temp-file (concat wide "probe.λ"))
        (prin1 (list 'ordered
                     (par-fx-binding-path
                      root (locate-file "probe" directories '(".missing" ".directory" ".el")))
                     (par-fx-binding-path
                      root (locate-file "probe" directories '(".λ")))
                     (locate-file "probe" directories '(".missing"))))
        (terpri)
        (let ((load-path directories)
              (load-suffixes '(".missing" ".el"))
              (load-file-rep-suffixes '("")))
          (load "probe" nil t)
          (prin1 (list 'published
                       par-fx-binding-load-value
                       (featurep 'par-fx-binding-loaded)
                       (and (assoc (concat first "probe.el") load-history) t))))
        (terpri)
        (delete-file (concat first "probe.el"))
        (prin1 (list 'after-unlink
                     (par-fx-binding-path
                      root (locate-file "probe" directories '(".el")))))
        (terpri))
    (delete-directory root t)))
