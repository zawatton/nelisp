;; -*- lexical-binding: t; -*-
(when (fboundp 'nelisp-ec-match-data)
  (load (expand-file-name "../packages/emacs-lib-core/src/emacs-command-loop.el"
                          (file-name-directory load-file-name)) nil t)
  (defun nelisp--coding-region-emit (converted start end destination)
    (if destination converted
      (let* ((saved-point (copy-marker (point) (>= (point) end)))
             (saved-mark (and (mark t)
                              (copy-marker (mark t) (>= (mark t) end))))
             (saved-mark-active mark-active))
        (unwind-protect
            (progn
              (delete-region start end)
              (goto-char start)
              (insert converted)
              (goto-char saved-point)
              (when saved-mark (set-mark saved-mark))
              (setq mark-active saved-mark-active)
              (length converted))
          (set-marker saved-point nil)
          (when saved-mark (set-marker saved-mark nil))))))
  (defun encode-coding-region (start end coding-system &optional destination)
    (interactive "r\nzCoding system: ")
    (nelisp--coding-region-emit
     (encode-coding-string (buffer-substring start end) coding-system)
     start end destination))
  (defun decode-coding-region (start end coding-system &optional destination)
    (interactive "r\nzCoding system: ")
    (nelisp--coding-region-emit
     (decode-coding-string (buffer-substring start end) coding-system)
     start end destination)))
(require 'cl-lib)
(defun cxcmd1-coding-region-row (command)
  (with-temp-buffer
    (insert "alpha")
    (goto-char (point-min))
    (set-mark (point-max))
    (setq mark-active t)
    (cl-letf (((symbol-function 'read-from-minibuffer)
               (lambda (&rest _args) "utf-8"))
              ((symbol-function 'read-string)
               (lambda (&rest _args) "utf-8"))
              ((symbol-function 'completing-read)
               (lambda (&rest _args) "utf-8")))
      (call-interactively command))
    (princ (format "%s text=%S point=%S mark=%S\n"
                   command (buffer-string) (point) (mark t)))))
(cxcmd1-coding-region-row 'encode-coding-region)
(cxcmd1-coding-region-row 'decode-coding-region)
