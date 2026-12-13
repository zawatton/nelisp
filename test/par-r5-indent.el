;;; -*- lexical-binding: t; -*-
(dolist (text '("(defun greet (name)\n(let ((prefix \"Hello\"))\n(message \"%s, %s\" prefix name)))\n"
                "(pcase input\n(`(,key . ,value)\n(cons key value))\n(_\nnil))\n"
                "(defun wrap ()\n;; First line.\n(list :a (list 1\n2)\n:b 3))\n"
                "(let* ((s \"\\\"a; (b)\"))\n(if s\n(progn\n(message \"yes\")\ns)\nnil))\n"))
  (with-temp-buffer
    (emacs-lisp-mode)
    (let ((indent-tabs-mode nil))
      (insert text)
      (indent-region (point-min) (point-max))
      (let ((print-escape-newlines t))
        (prin1 (list (buffer-substring-no-properties (point-min) (point-max)))))
      (terpri))))

(with-temp-buffer
  (emacs-lisp-mode)
  (dolist (sample '("`(" "\\`(" "ab("))
    (erase-buffer)
    (insert sample)
    (backward-char)
    (backward-prefix-chars)
    (prin1 (list sample (point)))
    (terpri)))
