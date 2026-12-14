;;; par-bytecomp-small.el --- Exact byte compiler payload -*- lexical-binding: t; -*-

(require 'bytecomp)
(load (expand-file-name "fixtures/bytecomp/small-fixture.el"
                        (file-name-directory load-file-name))
      nil t t)

(let* ((directory (make-temp-file "par-bytecomp-small-" t))
       (source (expand-file-name "small.el" directory))
       (compiled (byte-compile-dest-file source))
       (byte-compile-verbose nil)
       (inhibit-message t))
  (unwind-protect
      (progn
        (nelisp-test-write-small-el source)
        (unless (eq (byte-compile-file source) t)
          (error "Compilation of small.el failed"))
        (with-temp-buffer
          (insert-file-contents-literally compiled)
          ;; The version in the header differs between executables.
          (search-forward "\n\n")
          (prin1 (list 'bytecomp-payload (secure-hash 'sha256 (current-buffer)
                                                    (point) (point-max))))
          (terpri)))
    (delete-directory directory t)))

(with-temp-buffer
  (insert "é!あ!x")
  (goto-char 4)
  (insert "b")
  (narrow-to-region 3 7)
  (let ((case-fold-search nil))
    (goto-char 3)
    (let ((miss (search-forward "!" (copy-marker 5) t))
          (hit (search-forward "!" (copy-marker 6) t)))
      (prin1 (list 'positions
                   (mapcar #'position-bytes (list 0 1 3 (copy-marker 5) 7 8))
                   miss hit (match-beginning 0) (match-end 0)))
      (terpri))))
