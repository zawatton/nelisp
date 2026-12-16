;;; -*- lexical-binding: t; -*-

(defun selfgate-bcall (n operation check)
  "Run the byte-compiled OPERATION loop N times, then verify with CHECK."
  (let ((step (byte-compile operation)))
    (unless (byte-code-function-p step)
      (error "Expected a byte-compiled bcall loop"))
    (with-temp-buffer
      (insert "abc def\n(foo bar)\nghi\n")
      (goto-char 2)
      (funcall step n)
      (unless (funcall check n)
        (error "Unexpected bcall result"))
      (princ "IR-ROW-COMPLETE\n"))))

(defun selfgate-bci (n)
  (selfgate-bcall n '(lambda (count) (dotimes (_ count) (insert "x")))
                  (lambda (count) (and (= (point) (+ 2 count))
                                       (= (buffer-size) (+ 22 count))))))

(defun selfgate-bclep (n)
  (selfgate-bcall n '(lambda (count) (dotimes (_ count) (line-end-position)))
                  (lambda (_) (= (line-end-position) 8))))

(defun selfgate-bcgtp (n)
  (selfgate-bcall n '(lambda (count) (dotimes (_ count) (get-text-property 2 'face)))
                  (lambda (_) (null (get-text-property 2 'face)))))
