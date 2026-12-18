;;; ir-rxpb-row.el --- Disjoint POSIX runs on Unicode -*- lexical-binding: t; -*-
(defun selfgate-rxpb (n)
  (let ((text "The quick brown fox jumps over the lazy dog 12345 漢字かな交じり文 end")
        (run (byte-compile '(lambda (n text)
                             (dotimes (_ n)
                               (setq selfgate-sink
                                     (string-match "[[:alnum:]]+ [[:alpha:]]+$" text)))))))
    (funcall run 20 text)
    (funcall run n text)
    (unless (= selfgate-sink 50) (error "Unexpected POSIX match")))
  (princ "IR-ROW-COMPLETE\n"))
