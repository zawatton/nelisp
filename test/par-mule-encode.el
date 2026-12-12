;;; par-mule-encode.el --- GNU emacs-mule encoding -*- lexical-binding: t; -*-

(let ((mixed (concat "Aかんじ漢é한汉😀𠀀"
                     (string (unibyte-char-to-multibyte #x80)
                             (unibyte-char-to-multibyte #xff)))))
  (dolist (language '("English" "Japanese" "English"))
    (set-language-environment language)
    (let ((bytes (encode-coding-string mixed 'emacs-mule)))
      (prin1 (list language (multibyte-string-p bytes) (string-to-list bytes)))
      (terpri)))
  (dolist (coding '(emacs-mule emacs-mule-unix emacs-mule-dos emacs-mule-mac))
    (prin1 (list coding (coding-system-type coding)
                 (coding-system-get coding :mime-charset)
                 (coding-system-eol-type coding)
                 (string-to-list (encode-coding-string "か\na" coding))
                 (with-temp-buffer
                   (setq-local inhibit-eol-conversion t)
                   (string-to-list (encode-coding-string "か\na" coding)))))
    (terpri))
  (dolist (text (list "ASCII" "かんじ" mixed (unibyte-string 195 169)
                     (string (unibyte-char-to-multibyte #xff))))
    (prin1 (list (string-to-list (encode-coding-string text 'emacs-mule))
                 (find-coding-systems-string text)))
    (terpri)))

;; A cached result must neither alias the user's strings nor survive a coding
;; or charset change that alters its bytes.
(let* ((key (copy-sequence "aかんじ"))
       (encoded (encode-coding-string key 'emacs-mule)))
  (aset encoded 0 0)
  (prin1 (list (string-to-list (encode-coding-string key 'emacs-mule))
               (progn (aset key 0 ?b)
                      (string-to-list (encode-coding-string key 'emacs-mule)))))
  (terpri))
(let ((old (coding-system-get 'emacs-mule :default-char)))
  (unwind-protect
      (progn
        (encode-coding-string "😀" 'emacs-mule)
        (coding-system-put 'emacs-mule :default-char ??)
        (prin1 (list (string-to-list (encode-coding-string "😀" 'emacs-mule))
                     last-coding-system-used))
        (terpri))
    (coding-system-put 'emacs-mule :default-char old)))
