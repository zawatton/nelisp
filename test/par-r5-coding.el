;;; -*- lexical-binding: t; -*-

(defun par-r5-coding-row (name thunk)
  (prin1 (cons name (condition-case err (list (funcall thunk))
                      (error (list 'error (car err))))))
  (terpri))

(dolist (base '(euc-jis-2004 utf-16 utf-16le))
  (dolist (eol '(nil unix dos mac))
    (let* ((coding (if eol (coding-system-change-eol-conversion base eol) base))
           (sample (if (eq base 'euc-jis-2004) "あ𠮟\nｶ" "A𠮟\né")))
      (par-r5-coding-row coding
        (lambda ()
          (let* ((bytes (encode-coding-string sample coding))
                 (encode-used last-coding-system-used)
                 (decoded (decode-coding-string bytes coding)))
            (list (coding-system-p coding) (string-to-list bytes)
                  encode-used last-coding-system-used
                  (equal sample decoded)
                  (get-text-property 0 'charset decoded)
                  (detect-coding-string bytes))))))))

(dolist (entry '((utf-16 (254 255 0 65 216 66 223 159))
                 (utf-16 (255 254 65 0 66 216 159 223))
                 (utf-16le (65 0 66 216 159 223))
                 (euc-jis-2004 (143 161 161))))
  (par-r5-coding-row 'decode-bytes
    (lambda ()
      (let ((decoded (decode-coding-string (apply #'unibyte-string (cadr entry))
                                           (car entry))))
        (list (string-to-list decoded) last-coding-system-used
              (get-text-property 0 'charset decoded))))))

(dolist (coding '(euc-jp euc-jis-2004 nonexistent-r5-coding))
  (par-r5-coding-row coding
    (lambda ()
      (let ((decoded (decode-coding-string (unibyte-string 65 164 162 142 182) coding)))
        (list (substring-no-properties decoded)
              (mapcar (lambda (i) (get-text-property i 'charset decoded)) '(0 1 2)))))))

(dolist (bytes '("cafe" "caf\351" "caf\351\r\n" "caf\351\r"))
  (par-r5-coding-row 'detect
    (lambda () (list (detect-coding-string bytes)
                     (detect-coding-string bytes t)))))

;; A public synthetic SKK dictionary with one kana key and two candidates.
(par-r5-coding-row 'skk-lookup
  (lambda ()
    (let ((file (make-temp-file "par-r5-skk-"))
          (coding-system-for-read 'euc-jis-2004)
          (coding-system-for-write 'no-conversion))
      (unwind-protect
          (progn
            (with-temp-buffer
              (set-buffer-multibyte nil)
              (insert (unibyte-string 164 162 32 47 176 161 47 176 162 47 10))
              (write-region (point-min) (point-max) file nil 'silent))
            (with-temp-buffer
              (insert-file-contents file)
              (goto-char (point-min))
              (when (looking-at "あ /\\(.*\\)/$")
                (split-string (match-string-no-properties 1) "/"))))
        (delete-file file)))))
