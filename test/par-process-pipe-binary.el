;;; par-process-pipe-binary.el --- Bytes through a pipe with binary coding -*- lexical-binding: t; -*-
(defvar par-process-pipe-binary--out nil)

(defun par-process-pipe-binary--trip (p string)
  "Send STRING to P and return what comes back, as a list."
  (setq par-process-pipe-binary--out "")
  (process-send-string p string)
  (let ((n 0))
    (while (and (< (length par-process-pipe-binary--out) (string-bytes string)) (< n 50))
      (accept-process-output p 0.2)
      (setq n (1+ n))))
  (list (multibyte-string-p par-process-pipe-binary--out)
        (append par-process-pipe-binary--out nil)
        last-coding-system-used))

(dolist (coding '(binary no-conversion raw-text-unix))
  (let ((p (make-process :name "par-bin" :command (list "cat") :connection-type 'pipe
                         :noquery t :coding coding
                         :filter (lambda (_ s)
                                   (setq par-process-pipe-binary--out
                                         (concat par-process-pipe-binary--out s))))))
    (unwind-protect
        (dolist (string (list "abc\n" (unibyte-string 13 10 0 27 195 169 255) "a\r" "\nb"
                              (string 233 12354 10)))
          (prin1 (list coding (append string nil)
                       (par-process-pipe-binary--trip p string)))
          (terpri))
      (delete-process p))))
