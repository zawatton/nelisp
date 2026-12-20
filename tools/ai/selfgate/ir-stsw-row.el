;;; ir-stsw-row.el --- Word search that switches between two syntax tables -*- lexical-binding: t; -*-

(defvar selfgate-sink)

(defun selfgate-stsw (iterations)
  "Measure ITERATIONS searches, each under the other of two syntax tables."
  (with-temp-buffer
    (insert "alpha_beta gamma\n")
    (let* ((plain (copy-syntax-table))
           (under (copy-syntax-table))
           (step nil))
      (modify-syntax-entry ?_ "w" under)
      (setq step (byte-compile
                  (lambda (table)
                    (with-syntax-table table
                      (goto-char (point-min))
                      (looking-at "\\sw+")
                      (match-end 0)))))
      (unless (byte-code-function-p step)
        (error "Expected a byte-compiled search step"))
      (dotimes (i iterations)
        (setq selfgate-sink (funcall step (if (= 0 (% i 2)) plain under)))
        (unless (= selfgate-sink (if (= 0 (% i 2)) 6 11))
          (error "Unexpected word end: %S" selfgate-sink)))
      (princ "IR-ROW-COMPLETE\n"))))
