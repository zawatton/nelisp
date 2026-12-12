;;; par-lazy-ange-ftp.el --- FTP stays lazy until requested -*- lexical-binding: t; -*-

(prin1 (list 'startup (featurep 'ange-ftp)
             (and (autoloadp (symbol-function 'ange-ftp-hook-function)) t)
             (commandp 'ange-ftp-re-read-dir)
             (eq (indirect-function 'ange-ftp-re-read-dir)
                 (indirect-function 'ange-ftp-reread-dir))
             (get 'ange-ftp-re-read-dir 'byte-obsolete-info)))
(terpri)

(require 'term)
(prin1 (list 'term-loaded (featurep 'term) (featurep 'ange-ftp)
             (fboundp 'term-mode)))
(terpri)

(require 'eshell)
(prin1 (list 'eshell-loaded (featurep 'eshell) (featurep 'esh-util)
             (featurep 'ange-ftp)))
(terpri)

;; Negative control: ordinary local visits still use the normal file path.
(let* ((file (make-temp-file "par-lazy-ange-ftp-"))
       (buffer nil))
  (unwind-protect
      (progn
        (with-temp-file file (insert "local-open-control"))
        (setq buffer (find-file-noselect file))
        (prin1 (list 'local-open
                     (featurep 'ange-ftp)
                     (with-current-buffer buffer (buffer-string))))
        (terpri))
    (when (buffer-live-p buffer) (kill-buffer buffer))
    (delete-file file)))

(require 'ange-ftp)
(prin1 (list 'ftp-loaded (featurep 'ange-ftp)
             (fboundp 'ange-ftp-ftp-name)
             (ange-ftp-ftp-name "ordinary-local-name")))
(terpri)
