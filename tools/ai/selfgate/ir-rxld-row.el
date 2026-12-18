;;; ir-rxld-row.el --- Font-lock looking-at entry -*- lexical-binding: t; -*-
(defun selfgate-rxld (n)
  (with-temp-buffer
    (insert "(defun foo (a b)\n  (+ a b))\n")
    (goto-char 1)
    (let ((run (byte-compile '(lambda (n)
                               (dotimes (_ n)
                                 (setq selfgate-sink
                                       (looking-at "(\\(def\\(un\\|var\\)\\)\\s-+")))))))
      (funcall run 20)
      (funcall run n)
      (unless (and selfgate-sink (= (match-end 0) 8))
        (error "Unexpected defun match"))))
  (princ "IR-ROW-COMPLETE\n"))
