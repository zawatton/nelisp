;;; nelisp-project-payload-start.el --- Application overlay entry -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

(defun nelisp-project-payload--range (path start end)
  "Read a byte range from the running application."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally path nil start end)
    (unless (= (buffer-size) (- end start))
      (error "Truncated NeLisp application payload"))
    (buffer-string)))

(defun nelisp-project-payload-start ()
  "Validate the version, bounds and digest before evaluating any application code."
  (let* ((windows (eq system-type 'windows-nt))
         (path (if windows (car nelisp-standalone-argv) "/proc/self/exe"))
         (size (if windows (file-attribute-size (file-attributes path))
                 (nelisp--syscall-stat-field path 48)))
         (footer-start (- size 160)))
    (unless (> footer-start 0)
      (error "Missing NeLisp application payload"))
    (let* ((footer (nelisp-project-payload--range path footer-start size))
           (prefix (substring footer 0 96))
           (length-text (substring footer 16 32))
           (length (string-to-number length-text 16))
           (start (- footer-start length)))
      (unless (and (string= (substring footer 0 16) "NLAPP01\n00000001")
                   (string= length-text (format "%016x" length))
                   (> length 0) (<= length 16777216) (> start 0))
        (error "Invalid or unsupported NeLisp application payload"))
      (let ((bytes (nelisp-project-payload--range path start footer-start)))
        (unless (string= (substring footer 96)
                         (secure-hash 'sha256 (concat prefix bytes)))
          (error "NeLisp application payload checksum mismatch"))
        (eval (read (decode-coding-string bytes 'utf-8-unix)) t)))))

;;; nelisp-project-payload-start.el ends here
