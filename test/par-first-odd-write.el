;;; par-first-odd-write.el --- First writes which need no charset map -*- lexical-binding: t; coding: utf-8-unix -*-

(defun par-first-odd-write (text coding)
  ;; Reading the charset maps took more than a second and none of these
  ;; writes needs one, so NeLisp gets no directory to read them from.
  (let ((file (make-temp-file "par-odd"))
        (charset-map-path (unless (fboundp 'emacs-cc-charset--map-file)
                            charset-map-path)))
    (unwind-protect
        (with-temp-buffer
          (insert text)
          (setq buffer-file-coding-system coding)
          (condition-case err
              (progn
                (write-region (point-min) (point-max) file nil 'quiet)
                last-coding-system-used)
            (error (car err))))
      (delete-file file))))

(prin1 (list (par-first-odd-write "coding ¡\n" 'utf-8-unix)
             (par-first-odd-write "unibyte 日本語 😀\n" nil)
             (par-first-odd-write ";; -*- coding: utf-8 -*-\n¡\n" 'utf-8-unix)
             (par-first-odd-write "coding ¡\n" 'undecided)))
(terpri)
