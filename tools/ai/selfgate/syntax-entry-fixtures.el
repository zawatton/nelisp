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

(defun selfgate-syntax-entry-subr-slice (strip-indent)
  "Return the first 400 lines of GNU subr.el, optionally left-aligned."
  (with-temp-buffer
    (insert-file-contents (expand-file-name "vendor/emacs-lisp/subr.el"
                                           selfgate-syntax-entry-root))
    (goto-char (point-min))
    (forward-line 400)
    (delete-region (point) (point-max))
    (if strip-indent
        (replace-regexp-in-string "^[ \t]+" "" (buffer-string))
      (buffer-string))))

(defun selfgate-syntax-entry-python-classes ()
  "Make a smaller Python fixture with classes, docstrings and f-strings."
  (with-temp-buffer
    (dotimes (i 12)
      (insert (format "class Reader%03d:\n" i)
              "    \"\"\"Read and format a saved value.\n\n"
              "    The caller supplies the value.\n"
              "    \"\"\"\n\n"
              "    def format_value(self, value):\n"
              "        # Preserve the representation for logging.\n"
              "        return f\"value is {value!r}\"\n\n"))
    (buffer-string)))

(defun selfgate-syntax-entry-run (n form)
  (let ((step (byte-compile `(lambda (i) ,form)))
        (inhibit-message t))
    (unless (byte-code-function-p step)
      (error "Syntax row did not compile to bytecode"))
    (dotimes (i n)
      (setq selfgate-sink (funcall step i))))
  (princ "IR-ROW-COMPLETE\n"))
