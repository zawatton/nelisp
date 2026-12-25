;;; par-mule-decode.el --- GNU emacs-mule decoding -*- lexical-binding: t; -*-

(defun par-mule-decode-row (input coding)
  (let ((text (decode-coding-string input coding)))
    (prin1 (list (string-to-list text)
                 (mapcar (lambda (i) (get-text-property i 'charset text))
                         (number-sequence 0 (1- (length text))))
                 (multibyte-string-p text) last-coding-system-used))
    (terpri)))

;; A, kana, kanji, latin-1, Hangul, Hanzi, the emoji replacement, CJK Ext B,
;; and two eight-bit raw bytes.  Decode uses fixed input independent of encode.
(par-mule-decode-row
 (unibyte-string 65 146 164 171 146 164 243 146 164 184 146 180 193
                 129 233 147 199 209 145 186 186 32 157 248 161 165 254 255)
 'emacs-mule)
(dolist (bytes '((154 160 161 155 160 161 156 146 164 171 157 248 161 165)
                 (130 161 141 221 140 176 138 182 148 171 177 151 164 162
                  152 164 164 153 161 161 129 233)
                 (227 129 139 227 130 147 227 129 152)
                 (146 164 32 129 233 146 164)
                 (158 159 32 154 248 161 128)))
  (par-mule-decode-row (apply #'unibyte-string bytes) 'emacs-mule))
(dolist (coding '(emacs-mule emacs-mule-unix emacs-mule-dos emacs-mule-mac))
  (par-mule-decode-row (unibyte-string 146 164 171 13 10 129 233 13) coding))
(par-mule-decode-row "éか" 'emacs-mule)
(par-mule-decode-row (encode-coding-string "ASCII かなé한汉𠀀" 'emacs-mule) 'emacs-mule)
