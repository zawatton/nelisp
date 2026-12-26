;;; par-print-stream.el --- Output stream parity -*- lexical-binding: t; -*-
(when (boundp 'nelisp--current-buffer) (require 'emacs-buffer-builtins))

(defun par-print-stream--case (name printer object)
  (let ((origin (current-buffer)))
    (dolist (stream '(buffer marker function))
      (with-temp-buffer
        (insert "LR")
        (goto-char 2)
        (let* ((buffer (current-buffer))
               (marker (copy-marker 1))
               (characters nil)
               (destination (pcase stream
                              ('buffer buffer)
                              ('marker marker)
                              ('function
                               (lambda (char) (push char characters)))))
               (result nil))
          (with-current-buffer origin
            (let ((standard-output destination))
              (setq result (eq object (funcall printer object)))))
          (let ((print-length nil) (print-level nil) (print-circle nil))
            (prin1 (list name printer stream result
                         (append (buffer-string) nil)
                         (point) (marker-position marker)
                         (nreverse characters))))
          (terpri))))))

(dolist (printer '(prin1 princ print))
  (par-print-stream--case 'plain printer '(a b 1 "s" (c . d)))
  (let ((print-length 2) (print-level 2))
    (par-print-stream--case 'limits printer '((a (b c) d) e f)))
  (let ((print-circle t)
        (shared (list "s")))
    (par-print-stream--case 'shared printer (list shared shared)))
  (let ((print-escape-newlines t)
        (print-escape-control-characters t)
        (print-escape-multibyte t)
        (print-escape-nonascii t)
        (float-output-format "%.2f"))
    (par-print-stream--case 'escapes printer '("éa\n\t" 2.756))))

(dolist (printer '(prin1 princ print))
  (par-print-stream--case 'properties printer (list (propertize "s" 'face 'bold))))

(dolist (stream '(buffer marker))
  (with-temp-buffer
    (insert "xy")
    (goto-char 2)
    (let ((changes nil)
          (destination (if (eq stream 'buffer) (current-buffer) (point-marker))))
      (add-hook 'after-change-functions
                (lambda (beg end old) (push (list beg end old) changes)) nil t)
      (print '(a b) destination)
      (prin1 (list 'change stream changes))
      (terpri))))

;; The initial newline is delivered before the object is rendered.
(let ((print-length nil)
      (characters nil))
  (print '(a b c)
         (lambda (char)
           (unless characters (setq print-length 1))
           (push char characters)))
  (let ((print-length nil))
    (prin1 (list 'callback-order (nreverse characters))))
  (terpri))

(dolist (printer '(prin1 princ print))
  (with-temp-buffer
    (insert "xy")
    (let ((marker (copy-marker 1)))
      (narrow-to-region 2 3)
      (prin1 (list 'inaccessible-marker printer
                   (condition-case err
                       (funcall printer '(a b) marker)
                     (error (cadr err)))
                   (point) (marker-position marker)))
      (terpri))))
