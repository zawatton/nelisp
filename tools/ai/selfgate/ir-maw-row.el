;;; ir-maw-row.el --- Full obarray walk census -*- lexical-binding: t; -*-

(defvar selfgate-sink)

(defun selfgate-maw (n)
  "Count the symbols in the initial obarray N times."
  (let ((step (byte-compile
               (lambda ()
                 (let ((count 0))
                   (mapatoms (lambda (_symbol) (setq count (1+ count))))
                   count)))))
    (dotimes (_ n)
      (setq selfgate-sink (funcall step)))
    (when (and (> n 0) (not (> selfgate-sink 0)))
      (error "mapatoms visited no symbols"))))
