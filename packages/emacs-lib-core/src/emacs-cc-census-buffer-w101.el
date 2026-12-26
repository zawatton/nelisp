;;; emacs-cc-census-buffer-w101.el --- Local values and word capitalization  -*- lexical-binding: t; -*-

(defun emacs-cc-census-buffer-w101--buffer (buffer)
  "Return BUFFER or the current buffer, checking its type."
  (setq buffer (or buffer (current-buffer)))
  (unless (bufferp buffer)
    (signal 'wrong-type-argument (list 'bufferp buffer)))
  buffer)

(defun emacs-cc-census-buffer-w101--locals (buffer)
  "Return the buffer-local cells stored for BUFFER."
  (let ((state (gethash buffer emacs-buffer--state)))
    (and state (emacs-buffer--ext-locals state))))

(unless (fboundp 'buffer-local-toplevel-value)
  (defun buffer-local-toplevel-value (symbol &optional buffer)
    "Return SYMBOL's local value in BUFFER outside any let binding.
BUFFER defaults to the current buffer.  Signal `void-variable' if
SYMBOL has no local binding or its local binding has no value."
    (unless (symbolp symbol)
      (signal 'wrong-type-argument (list 'symbolp symbol)))
    (let* ((buffer (emacs-cc-census-buffer-w101--buffer buffer))
           (cell (assq symbol (emacs-cc-census-buffer-w101--locals buffer))))
      (cond
       ((and (local-variable-p symbol buffer)
             (fboundp 'emacs-buffer-buffer-local-toplevel-value))
        (let ((native (emacs-buffer-buffer-local-toplevel-value
                       symbol buffer)))
          (if native
              (cdr native)
            (if cell (cdr cell)
              (signal 'void-variable (list symbol))))))
       (cell (cdr cell))
       ;; Core buffer primitives can create local bindings without an
       ;; extended sidecar cell.  Use their top-level accessor in that case.
       ((local-variable-p symbol buffer)
        (buffer-local-value symbol buffer))
       (t (signal 'void-variable (list symbol)))))))

(progn
  (defconst emacs-cc-census-buffer-w101--standard-local-symbols
  '(buffer-auto-save-file-format buffer-auto-save-file-name buffer-backed-up
    buffer-display-count buffer-display-time buffer-file-format buffer-file-name
    buffer-file-truename buffer-invisibility-spec buffer-read-only buffer-saved-size
    buffer-undo-list default-directory enable-multibyte-characters local-minor-modes
    major-mode mark-active mode-name point-before-scroll))

(defconst emacs-cc-census-buffer-w101--standard-local-symbols
  '(buffer-auto-save-file-format buffer-auto-save-file-name buffer-backed-up
    buffer-display-count buffer-display-time buffer-file-format buffer-file-name
    buffer-file-truename buffer-invisibility-spec buffer-read-only buffer-saved-size
    buffer-undo-list default-directory enable-multibyte-characters local-minor-modes
    major-mode mark-active mode-name point-before-scroll))

(defun buffer-local-variables (&rest arguments)
  "Return a fresh alist of BUFFER's buffer-local variables.
A locally unbound variable appears as a symbol rather than a cons.
BUFFER defaults to the current buffer.  Changing the returned conses
does not change any variable value."
  (when (> (length arguments) 1)
    (signal 'wrong-number-of-arguments
            (list 'buffer-local-variables (length arguments))))
  (let ((buffer (emacs-cc-census-buffer-w101--buffer (car arguments)))
        symbols result)
    (mapatoms (lambda (symbol)
                (when (local-variable-p symbol buffer)
                  (push symbol symbols))))
    (dolist (symbol emacs-cc-census-buffer-w101--standard-local-symbols)
      (cl-pushnew symbol symbols))
    (dolist (symbol symbols)
      (push (condition-case nil
                (cons symbol (buffer-local-value symbol buffer))
              (void-variable symbol))
            result))
    result)))

(unless (fboundp 'capitalize-word)
  (defun capitalize-word (arg)
    "Capitalize ARG words from point, advancing over them.
If point is within a word, change only the portion after point.
With negative ARG, capitalize preceding words and leave point at
its original location relative to the text.  Return nil."
    (interactive "p")
    (emacs-buffer-builtins--casify-word #'capitalize-region arg)))

(provide 'emacs-cc-census-buffer-w101)
;;; emacs-cc-census-buffer-w101.el ends here
