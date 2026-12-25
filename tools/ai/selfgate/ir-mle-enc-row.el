;;; ir-mle-enc-row.el --- Six-kana emacs-mule encode workload -*- lexical-binding: t; -*-

(defun selfgate-mle-enc (n)
  "Encode a six-character SKK key N times."
  (set-language-environment "Japanese")
  (let* ((key "にほんごかな")
         (expected (unibyte-string #x92 #xA4 #xCB #x92 #xA4 #xDB #x92 #xA4 #xF3
                                   #x92 #xA4 #xB4 #x92 #xA4 #xAB #x92 #xA4 #xCA))
         (step (byte-compile '(lambda (s) (encode-coding-string s 'emacs-mule))))
         (bytes (funcall step key)))
    (dotimes (_ n)
      (setq bytes (funcall step key)))
    (unless (and (not (multibyte-string-p bytes)) (equal bytes expected))
      (error "Unexpected emacs-mule key bytes")))
  (princ "IR-ROW-COMPLETE\n"))
