;;; par-major-mode-indent.el --- One-line indentation and controls  -*- lexical-binding: t; -*-

(require 'python)
(require 'js)
(require 'cc-mode)

(defun par-major-mode-indent (mode indent header body nested top-level)
  (with-temp-buffer
    (let ((python-indent-guess-indent-offset nil)
          (c-default-style "gnu"))
      (funcall mode))
    (setq indent-tabs-mode nil)
    (insert header body)
    (let ((target (point)))
      (insert nested)
      (goto-char target)
      (let ((before (current-indentation)))
        (funcall indent)
        (goto-char target)
        (let ((after (current-indentation)))
          (funcall indent)
          (prin1 (list mode before after (current-indentation)
                       (buffer-substring-no-properties
                        target (line-end-position))))
          (terpri))))
    (goto-char (point-max))
    (insert top-level)
    (forward-line -1)
    (let ((before (current-indentation)))
      (funcall indent)
      (prin1 (list mode 'top-level before (current-indentation)))
      (terpri))))

(par-major-mode-indent #'python-mode #'python-indent-line
                       "def sample():\n" "    value = call(1)  # sample\n"
                       "return value\n" "\ndef other():\n")
(par-major-mode-indent #'js-mode #'js-indent-line
                       "function sample() {\n" "    value = call(1); // sample\n"
                       "return value;\n" "}\nfunction other() {}\n")
(par-major-mode-indent #'c-mode #'c-indent-line
                       "int sample(void) {\n" "  value = call(1); /* sample */\n"
                       "return value;\n" "}\nint other(void);\n")
