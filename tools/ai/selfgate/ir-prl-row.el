;;; ir-prl-row.el --- Windowed replace-loop instruction count  -*- lexical-binding: t; -*-

(defun selfgate-prl (n)
  "Run N fresh-buffer search, anchor, and replace loops over subr.el."
  (let ((fixture (with-temp-buffer
                   (insert-file-contents "vendor/emacs-lisp/subr.el")
                   (buffer-string)))
        (step
         (byte-compile
          '(lambda (fixture)
             (with-temp-buffer
               (insert fixture)
               (goto-char (point-min))
               (let ((count 0)
                     (regexp "\\(def\\)un"))
                 (while (re-search-forward regexp nil t)
                   (goto-char (match-beginning 0))
                   (unless (looking-at regexp)
                     (error "Recheck did not match at point"))
                   (replace-match "\\1UN")
                   (setq count (1+ count)))
                 count))))))
    (dotimes (_ n)
      (unless (= (funcall step fixture) 298)
        (error "Unexpected replacement count")))
    (princ "IR-ROW-COMPLETE\n")))
