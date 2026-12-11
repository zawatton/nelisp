;;; ir-rcjb-row.el --- Japanese category runs -*- lexical-binding: t; -*-

(defun selfgate-rcjb (n)
  "Find category runs on 128 lines of mixed ASCII and Japanese text."
  (with-temp-buffer
    (dotimes (_ 128)
      (insert "abc日本語テキストdef\n"))
    (let ((step (byte-compile
                 '(lambda ()
                    (goto-char (point-min))
                    (let ((count 0))
                      (while (re-search-forward "\\cj+" nil t)
                        (setq count (1+ count)))
                      count)))))
      (unless (byte-code-function-p step)
        (error "The category benchmark step must be byte-compiled"))
      (dotimes (_ n)
        (unless (= (funcall step) 128)
          (error "Expected one Japanese category run per line")))))
  (princ "IR-ROW-COMPLETE\n"))
