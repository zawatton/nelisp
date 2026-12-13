;;; ir-rcjl-row.el --- Japanese category runs across a large buffer -*- lexical-binding: t; -*-

(load (expand-file-name "ir-rjp-row.el" (file-name-directory load-file-name))
      nil t t)

(defun selfgate-rcjl (n)
  "Find Japanese category runs over the full prose fixture."
  (with-temp-buffer
    (selfgate-rjp-insert 210)
    (let ((step (selfgate-rjp-step)))
      (unless (byte-code-function-p step)
        (error "The category search step must be byte-compiled"))
      (dotimes (_ n)
        (unless (and (= 3150 (funcall step "\\cj+"))
                     (= (match-beginning 0) 187892)
                     (= (match-end 0) (point) 187950))
          (error "Unexpected Japanese category run results")))))
  (princ "IR-ROW-COMPLETE\n"))
