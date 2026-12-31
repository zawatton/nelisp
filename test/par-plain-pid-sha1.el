;;; par-plain-pid-sha1.el --- Plain process ID and SHA-1 -*- lexical-binding: t; -*-
(prin1 (and (integerp (emacs-pid)) (> (emacs-pid) 0)))
(terpri)
(dolist (text (list "" "abc" "日本語" (unibyte-string 0 178 195 169 255)
                   (make-string 65 ?a)))
  (prin1 (list (secure-hash 'sha1 text)
               (append (secure-hash 'sha1 text nil nil t) nil)))
  (terpri))
