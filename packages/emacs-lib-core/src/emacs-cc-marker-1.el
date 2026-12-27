;;; emacs-cc-marker-1.el --- marker.c primitives -*- lexical-binding: t; -*-

(unless (fboundp 'marker-last-position)
  (defun marker-last-position (marker)
    "Return last position of MARKER in its buffer.
This is like `marker-position' with one exception: If the buffer of
MARKER is dead, it returns the last position of MARKER in that buffer
before it was killed."
    (cond
     ((and (fboundp 'markerp) (markerp marker))
      (or (marker-position marker) 0))
     ((and (fboundp 'nelisp-ec-marker-p) (nelisp-ec-marker-p marker))
      (or (nelisp-ec-marker-position marker) 0))
     (t (signal 'wrong-type-argument (list 'markerp marker))))))


;; Preserve marker positions before the standalone buffer killer detaches them.
(defvar emacs-cc-marker-1--last-positions (make-hash-table :test 'eq :weakness 'key))
(defvar emacs-cc-marker-1--raw-set-marker (symbol-function 'set-marker))

(defun emacs-cc-marker-1--remember-buffer-markers ()
  (maphash (lambda (marker _last)
             (when (eq (marker-buffer marker) (current-buffer))
               (puthash marker (or (marker-position marker) 0)
                        emacs-cc-marker-1--last-positions)))
           emacs-cc-marker-1--last-positions))

(add-hook 'kill-buffer-hook #'emacs-cc-marker-1--remember-buffer-markers)

(defun set-marker (&rest arguments)
  (let* ((marker (car arguments))
         (result (apply emacs-cc-marker-1--raw-set-marker arguments)))
    (when (markerp marker)
      (puthash marker (or (marker-position marker) 0)
               emacs-cc-marker-1--last-positions))
    result))

(defun marker-last-position (marker)
  (unless (markerp marker)
    (signal 'wrong-type-argument (list 'markerp marker)))
  (or (marker-position marker)
      (gethash marker emacs-cc-marker-1--last-positions 0)))

(defvar emacs-cc-marker-1--raw-copy-marker (symbol-function 'copy-marker))
(defvar emacs-cc-marker-1--raw-move-marker (symbol-function 'move-marker))

(defun copy-marker (&rest arguments)
  (let ((marker (apply emacs-cc-marker-1--raw-copy-marker arguments)))
    (puthash marker (or (marker-position marker) 0)
             emacs-cc-marker-1--last-positions)
    marker))

(defun move-marker (&rest arguments)
  (let* ((marker (car arguments))
         (result (apply emacs-cc-marker-1--raw-move-marker arguments)))
    (when (markerp marker)
      (puthash marker (or (marker-position marker) 0)
               emacs-cc-marker-1--last-positions))
    result))
(provide 'emacs-cc-marker-1)
