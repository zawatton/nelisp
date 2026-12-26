(unless (fboundp 'files--lock-for-modified)
  (defun files--lock-for-modified (&rest _args) nil))
(defvar files--buffer-autosaved-ticks (make-hash-table :test 'eq :weakness 'key))
(defun buffer-modified-p (&rest arguments)
  "Return BUFFER's fallback modified flag, defaulting to the current buffer."
  (when (> (length arguments) 1)
    (signal 'wrong-number-of-arguments
            (list 'buffer-modified-p (length arguments))))
  (let* ((buffer (car arguments))
         (current (and (not buffer) files--buffer-initial-tick
                       (not files--native-buffer-modified-p)
                       (eq (symbol-function 'buffer-modified-tick)
                           'emacs-buffer-builtins-bridge-buffer-modified-tick)
                       emacs-buffer-builtins--native-buffer-modified-tick
                       (current-buffer)))
         (modified
          (if (not (and current (nelisp-buffer-p current)))
              (files--buffer-modified-value buffer)
            (let ((ext (gethash current emacs-buffer--state)))
              (if (and ext (aref ext 7))
                  (files--buffer-modified-value buffer)
                (< (or (cdr (assq current files--buffer-save-ticks))
                       files--buffer-initial-tick)
                   (+ 1 (nelisp-buffer-tick current)
                      (if ext (aref ext 9) 0)))))))
         (target (or buffer (current-buffer)))
         (saved (and modified
                     (gethash target files--buffer-autosaved-ticks))))
    (if (and saved (fboundp 'buffer-modified-tick)
             (= saved (buffer-modified-tick target)))
        'autosaved
      modified)))
(defun restore-buffer-modified-p (&rest arguments)
  "Restore the fallback modified flag to FLAG without modification hooks."
  (unless (= (length arguments) 1)
    (signal 'wrong-number-of-arguments
            (list 'restore-buffer-modified-p (length arguments))))
  (let ((flag (car arguments)))
    (files--lock-for-modified flag)
    (files--set-buffer-modified-value flag)
    (if (eq flag 'autosaved)
        (puthash (current-buffer) (buffer-modified-tick)
                 files--buffer-autosaved-ticks)
      (remhash (current-buffer) files--buffer-autosaved-ticks))
    flag))
