;;; par-cxpkg2-completing-read-function.el --- custom reader dispatch -*- lexical-binding: t; -*-
(let ((completing-read-function
       (lambda (&rest args) (cons 'custom-reader args))))
  (prin1 (completing-read "Prompt: " '("one") nil nil nil))
  (terpri))
