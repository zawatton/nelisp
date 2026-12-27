;;; gnus.el --- Tier 3 Gnus facade loader  -*- lexical-binding: t; -*-

;;; Commentary:

;; vendor/ ships only part of Gnus, so `gnus' has a facade here.  It must
;; not hide a real GNU gnus.el that is also on `load-path': gnus-group and
;; friends need its definitions.

;;; Code:

(let ((real (and (fboundp 'nelisp--write-stdout-bytes)
                 (locate-file
                  "gnus"
                  (delq nil
                        (mapcar (lambda (dir)
                                  (and dir
                                       (not (string-suffix-p
                                             "emacs-lib-core/src"
                                             (directory-file-name dir)))
                                       dir))
                                load-path))
                  '(".elc" ".el")))))
  (if real
      (load real nil t t)
    (require 'emacs-tier3-facades)
    (provide 'gnus)))

;;; gnus.el ends here
