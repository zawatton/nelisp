;;; par-parse-indent.el --- Region indentation result -*- lexical-binding: t; -*-

(with-temp-buffer
  (emacs-lisp-mode)
  (dotimes (_ 300)
    (insert "(defun sample (items)\n"
            "(let ((total 0))\n"
            ";; Preserve text inside strings and comments.\n"
            "(setq total (+ total\n"
            "(* 2 (car items))\n"
            "(length items)))\n"
            "(list \"value (units)\"\n"
            "total\n"
            "(length items))))\n\n"))
  (let ((inhibit-message t))
    (indent-region (point-min) (point-max)))
  (prin1 (list 'indent-result (buffer-size) (md5 (buffer-string))))
  (terpri))
