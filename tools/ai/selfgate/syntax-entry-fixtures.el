;;; syntax-entry-fixtures.el --- Inputs for syntax entry gate rows  -*- lexical-binding: t; -*-

(defconst selfgate-syntax-entry-root
  (expand-file-name "../../.." (file-name-directory load-file-name)))
(defvar selfgate-syntax-entry-buffer)
(defvar selfgate-syntax-entry-text)

(defun selfgate-syntax-entry-elisp ()
  (setq selfgate-syntax-entry-buffer (get-buffer-create " *selfgate-syntax-entry*"))
  (with-current-buffer selfgate-syntax-entry-buffer
    (insert-file-contents (expand-file-name "vendor/emacs-lisp/subr.el"
                                           selfgate-syntax-entry-root))
    (emacs-lisp-mode)
    (setq selfgate-syntax-entry-text (buffer-string))))

(defun selfgate-syntax-entry-python ()
  "Generate 80 lines of Python with docstrings, comments and continuations."
  (with-temp-buffer
    (dotimes (i 8)
      (insert (format "def func_%04d(items):\n" i)
              "    \"\"\"Return a summary of items.\n"
              "\n"
              "    Empty sequences produce zero.\n"
              "    \"\"\"\n"
              "    # Sum only positive items.\n"
              "    return sum(item for item in items\n"
              "               if item > 0)\n"
              "\n"
              "\n"))
    (buffer-string)))

(defun selfgate-syntax-entry-run (n form)
  (let ((step (byte-compile `(lambda (i) ,form)))
        (inhibit-message t))
    (unless (byte-code-function-p step)
      (error "Syntax row did not compile to bytecode"))
    (dotimes (i n)
      (setq selfgate-sink (funcall step i))))
  (princ "IR-ROW-COMPLETE\n"))
