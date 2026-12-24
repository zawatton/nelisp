;;; nelisp-rxentry-looking-at-test.el --- Anchored entry checks -*- lexical-binding: t; -*-

(defun nlre-test--expect-looking-at (expected actual)
  (unless (equal expected actual)
    (error "Expected %S from the anchored regexp entry, got %S" expected actual)))

(with-temp-buffer
  (insert "😀x\n")
  (goto-char 2)
  (insert "y")
  (delete-region 2 3)
  (goto-char 1)
  (let ((named (byte-compile '(lambda (regexp) (looking-at regexp))))
        (predicate (byte-compile '(lambda (function regexp) (funcall function regexp))))
        (regexp "[^\n]*"))
    (dotimes (_ 2)
      (nlre-test--expect-looking-at t (funcall named regexp))
      (nlre-test--expect-looking-at '(1 3) (list (match-beginning 0) (match-end 0))))
    (set-match-data '(1 2))
    (nlre-test--expect-looking-at t (funcall predicate #'looking-at-p regexp))
    (nlre-test--expect-looking-at '(1 2) (match-data t))
    (let ((advice (lambda (&rest _) nil)))
      (unwind-protect
          (progn
            (advice-add 'looking-at :override advice)
            (nlre-test--expect-looking-at nil (funcall predicate #'looking-at-p regexp)))
        (advice-remove 'looking-at advice)))
    (goto-char 3)
    (nlre-test--expect-looking-at t (funcall named regexp))
    (nlre-test--expect-looking-at '(3 3) (list (match-beginning 0) (match-end 0)))))

(princ "RXENTRY-LOOKING-AT-PASS\n")
