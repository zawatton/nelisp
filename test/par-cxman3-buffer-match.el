;;; -*- lexical-binding: t; -*-
(let ((a (get-buffer-create "*cxman3-match-a*"))
      (b (get-buffer-create "*cxman3-match-b*")))
  (unwind-protect
      (prin1 (list (buffer-match-p "cxman3-match-a" a)
                   (buffer-match-p '(and "cxman3-match" (not "other")) b)
                   (buffer-match-p nil b)
                   (buffer-match-p (lambda (buf prefix) (string-prefix-p prefix (buffer-name buf))) b "*cxman3")
                   (mapcar #'buffer-name (match-buffers "cxman3-match" (list a b)))
                   (match-buffers "not-present" (list a b))
                   ))
    (when (buffer-live-p a) (kill-buffer a))
    (when (buffer-live-p b) (kill-buffer b))))
(terpri)
