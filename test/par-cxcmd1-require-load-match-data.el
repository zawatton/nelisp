;; -*- lexical-binding: t; -*-
(when (fboundp 'nelisp-ec-buffer-p)
  (load-file (expand-file-name "cxcmd1-require-current-owner.el"
                               (file-name-directory load-file-name))))
(let* ((feature 'cxcmd1-require-match-data)
       (base (make-temp-file "cxcmd1-require"))
       (file (concat base ".el")))
  (delete-file base)
  (unwind-protect
      (progn
        (with-temp-file file
          (insert ";; -*- lexical-binding: t; -*-\n"
                  "(string-match \"A\" \"Ab\")\n"
                  "(provide 'cxcmd1-require-match-data)\n"))
        (set-match-data nil)
        (require feature file)
        (princ (format "require-match-data=%S\n" (match-data))))
    (when (file-exists-p file) (delete-file file))))
