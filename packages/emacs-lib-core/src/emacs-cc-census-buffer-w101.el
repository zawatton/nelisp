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

(defvar emacs-cc-census-buffer-w101--native-buffer-local-variables
  (and (fboundp 'buffer-local-variables)
       (symbol-function 'buffer-local-variables)))

(defun emacs-cc-census-buffer-w101--buffer-local-variables (&optional buffer)
  "Return a fresh alist of BUFFER's buffer-local variables.
A locally unbound variable appears as a symbol rather than a cons.
BUFFER defaults to the current buffer.  Changing the returned conses
does not change any variable value."
  (let* ((buffer (emacs-cc-census-buffer-w101--buffer buffer))
         (current (eq buffer (current-buffer)))
         (native (and (functionp emacs-cc-census-buffer-w101--native-buffer-local-variables)
                      (funcall emacs-cc-census-buffer-w101--native-buffer-local-variables
                               buffer)))
         (internal '(emacs-keymap-local-map emacs-syntax-table--buffer-local
                     emacs-cc-search-1--newline-cache
                     emacs-cc-census-files-w301--visited-time))
         (result (delq nil
                       (mapcar (lambda (entry)
                                 (let ((symbol (if (consp entry) (car entry) entry)))
                                   (unless (memq symbol internal)
                                     (if (consp entry) (cons symbol (cdr entry)) entry))))
                               native)))
         (seen (mapcar (lambda (entry) (if (consp entry) (car entry) entry)) result))
         (cells (emacs-cc-census-buffer-w101--locals buffer))
         (always-local '(buffer-undo-list buffer-display-time buffer-display-count buffer-invisibility-spec buffer-file-truename point-before-scroll buffer-auto-save-file-format
             buffer-file-format enable-multibyte-characters mark-active mode-name local-minor-modes major-mode buffer-read-only
             buffer-auto-save-file-name buffer-saved-size buffer-backed-up default-directory buffer-file-name)))
    (dolist (cell cells)
      (let ((symbol (car cell)))
        (unless (or (memq symbol seen) (memq symbol internal))
          (push symbol seen)
          (push (if current
                    (if (boundp symbol) (cons symbol (symbol-value symbol)) symbol)
                  (cons symbol (cdr cell)))
                result))))
    ;; Some native local bindings are absent from its list API.  Discover
    ;; them from the same buffer-local predicate used by callers.
    (mapatoms
     (lambda (symbol)
       (when (and (not (memq symbol seen))
                  (not (memq symbol internal))
                  (local-variable-p symbol buffer)
                  (or (not (fboundp 'indirect-variable))
                      (eq symbol (indirect-variable symbol))))
         (push symbol seen)
         (push (condition-case nil
                   (cons symbol (buffer-local-value symbol buffer))
                 (void-variable symbol))
               result))))
    ;; The native runtime omits several special slots that GNU lists in every
    ;; fresh buffer.  Supplement only those built-in fresh-buffer locals.
    (dolist (symbol always-local)
      (unless (memq symbol seen)
        (push symbol seen)
        (push (if current
                  (if (boundp symbol) (cons symbol (symbol-value symbol)) symbol)
                (cons symbol (buffer-local-value symbol buffer)))
              result)))
    result))

(defun emacs-cc-census-buffer-w101--buffer-local-variables-around
    (original &optional buffer)
  "Use the census implementation for BUFFER's local variables.
ORIGINAL is retained for the native snapshot used by that implementation."
  (ignore original)
  (emacs-cc-census-buffer-w101--buffer-local-variables buffer))

;; Not advice: GNU's primitive keeps its own arglist and arity errors.
(fset 'buffer-local-variables
      (lambda (&optional buffer)
        (emacs-cc-census-buffer-w101--buffer-local-variables buffer)))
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
