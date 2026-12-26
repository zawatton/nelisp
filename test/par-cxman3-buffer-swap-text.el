;;; -*- lexical-binding: t; -*-
(defun cxman3-bswap-capture (fn)
  (condition-case err (funcall fn)
    (error (list 'error (car err) (cdr err)))))
(let ((a (get-buffer-create "*cxman3-swap-a*"))
      (b (get-buffer-create "*cxman3-swap-b*")))
  (unwind-protect
      (progn
        (with-current-buffer a (erase-buffer) (insert "A"))
        (with-current-buffer b (erase-buffer) (insert "B"))
        (prin1 (with-current-buffer a
                 (list (buffer-swap-text b)
                       (buffer-string)
                       (with-current-buffer b (buffer-string)))))
        (terpri)
        (prin1 (with-current-buffer a (buffer-swap-text a)))
        (terpri))
    (when (buffer-live-p a) (kill-buffer a))
    (when (buffer-live-p b) (kill-buffer b))))
(prin1 (cxman3-bswap-capture (lambda () (buffer-swap-text "bad"))))
(terpri)
(let ((base (get-buffer-create "*cxman3-swap-base*")))
  (let ((child (make-indirect-buffer base "*cxman3-swap-child*" t)))
    (unwind-protect
        (prin1 (cxman3-bswap-capture
                (lambda () (with-current-buffer base (buffer-swap-text child)))))
      (when (buffer-live-p child) (kill-buffer child))
      (when (buffer-live-p base) (kill-buffer base)))))
(terpri)
(let ((base (get-buffer-create "*cxman3-swap-parent*"))
      (peer (get-buffer-create "*cxman3-swap-peer*")))
  (let ((child (make-indirect-buffer base "*cxman3-swap-parent-child*" t)))
    (unwind-protect
        (prin1 (cxman3-bswap-capture
                (lambda () (with-current-buffer peer (buffer-swap-text base)))))
      (when (buffer-live-p child) (kill-buffer child))
      (when (buffer-live-p base) (kill-buffer base))
      (when (buffer-live-p peer) (kill-buffer peer)))))
(terpri)
