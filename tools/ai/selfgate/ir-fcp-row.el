;;; ir-fcp-row.el --- Prefixed file completion -*- lexical-binding: t; -*-

(defun selfgate-fcp (n)
  (let* ((root (make-temp-file "fcp" t))
         (default-directory (file-name-as-directory root))
         (completion-lazy-hilit nil)
         raw styled)
    (unwind-protect
        (progn
          (make-directory "d500")
          (dotimes (i 500)
            (write-region "" nil (format "d500/file-%03d" i) nil 'silent))
          (pcf-ir-request 0)
          (dotimes (_ n)
            (setq raw (file-name-all-completions "file-1" "d500")
                  styled (completion-all-completions
                          "d500/fi" #'read-file-name-internal nil 7)))
          (pcf-ir-request 1)
          (when (> n 0)
            (unless (and (= 100 (length raw))
                         (= 5 (cdr (last styled)))
                         (get-text-property 0 'face (car styled)))
              (error "Missing prefix matches or highlighting"))
            (setcdr (last styled) nil)
            (unless (= 500 (length styled)) (error "Incomplete file list"))))
      (delete-directory root t)))
  (princ "IR-ROW-COMPLETE\n"))
