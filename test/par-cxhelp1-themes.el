;;; par-cxhelp1-themes.el --- Shipped theme parity sweep -*- lexical-binding: t; -*-

(require 'custom)
(load-file (expand-file-name "cxhelp1-theme-cases.el" (file-name-directory load-file-name)))
(let ((theme-dir (expand-file-name "etc/themes" (getenv "GNU_SRC"))))
  (add-to-list 'custom-theme-load-path theme-dir)
  (dolist (theme cxhelp1-theme-cases)
    (condition-case err
        (progn (load-theme theme t)
               (princ (format "%s=loaded\n" theme)))
      (error (princ (format "%s=error:%s\n" theme (car err)))))
    (mapc #'disable-theme custom-enabled-themes)))
