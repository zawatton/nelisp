;;; ir-ppj-row.el --- Forward syntax scan of mixed Japanese text -*- lexical-binding: t; -*-

;; The counterpart of row fps for text that is not ASCII: 400 lines of
;; Japanese words, ASCII words, brackets and strings, 16,400 characters.  Each
;; scan must end at point-max with every list and string closed.

(defun selfgate-ppj (n)
  "Scan the fixture N times with `parse-partial-sexp'."
  (with-temp-buffer
    (dotimes (_ 400)
      (insert "日本語 text の本文 (with 括弧 inside) \"文字列 x\" です\n"))
    (let ((table (make-syntax-table)) (end (point-max)))
      (modify-syntax-entry '(#x3041 . #x9fff) "w" table)
      (modify-syntax-entry ?\" "\"" table)
      (with-syntax-table table
        (parse-partial-sexp 1 end)
        (pcf-ir-request 0)
        (unwind-protect
            (dotimes (_ n)
              (let ((state (parse-partial-sexp 1 end)))
                (unless (and (= (point) end) (zerop (car state))
                             (null (nth 3 state)))
                  (error "Incomplete mixed-text scan"))))
          (pcf-ir-request 1)))))
  (princ "IR-ROW-COMPLETE\n"))
