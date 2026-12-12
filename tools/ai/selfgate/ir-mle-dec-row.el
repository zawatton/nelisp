;;; ir-mle-dec-row.el --- Six-kana emacs-mule decode workload -*- lexical-binding: t; -*-

(defun selfgate-mle-dec (n)
  "Decode a six-character SKK key N times."
  (set-language-environment "Japanese")
  (let* ((bytes (unibyte-string #x92 #xA4 #xCB #x92 #xA4 #xDB #x92 #xA4 #xF3
                                #x92 #xA4 #xB4 #x92 #xA4 #xAB #x92 #xA4 #xCA))
         (step (byte-compile '(lambda (s) (decode-coding-string s 'emacs-mule))))
         (text (funcall step bytes)))
    (dotimes (_ n)
      (setq text (funcall step bytes)))
    (unless (and (multibyte-string-p text) (equal text "にほんごかな")
                 (eq (get-text-property 5 'charset text) 'japanese-jisx0208))
      (error "Unexpected emacs-mule key text")))
  (princ "IR-ROW-COMPLETE\n"))
