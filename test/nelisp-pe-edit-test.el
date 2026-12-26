;;; nelisp-pe-edit-test.el --- Resources for a finished program -*- lexical-binding: t; -*-

(require 'ert)
(require 'nelisp-library-windows)
(require 'nelisp-pe-edit)

(defun nelisp-pe-edit-test--bytes (file)
  "Return the bytes of FILE."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally file)
    (buffer-string)))

(defun nelisp-pe-edit-test--program (resources)
  "Return the bytes of a small console program with RESOURCES."
  (let ((file (make-temp-file "nelisp-pe-edit-" nil ".exe"))
        (unit (nelisp-aot-compile-to-link-unit
               '(seq (data-blob word (1 2 3 4 5 6 7 8) data) (defun start () (ptr-read-u64 (data-addr word) 0)))
               :format 'coff)))
    (unwind-protect
        (progn (nelisp-link-units-pe32 file (list (nelisp-link-unit-from-aot "small" unit)) "start" nil
                                       (append (list :subsystem 'console)
                                               (and resources (list :resources resources))))
               (nelisp-pe-edit-test--bytes file))
      (delete-file file))))

(defun nelisp-pe-edit-test--header (bytes)
  "Return the first 4096 of BYTES, with zeros after a shorter program."
  (substring (concat bytes (make-string 4096 0)) 0 4096))

(defun nelisp-pe-edit-test--sections (bytes)
  "Return (NAME VIRTUAL-SIZE RVA RAW-SIZE CONTENTS) for each section of BYTES."
  (let* ((get (lambda (at width) (nelisp-pe-edit--get bytes at width)))
         (pe (funcall get 60 4)))
    (cl-loop for index below (funcall get (+ pe 6) 2)
             for at = (+ pe 264 (* 40 index))
             for size = (funcall get (+ at 16) 4)
             for raw = (funcall get (+ at 20) 4)
             collect (list (string-trim-right (substring bytes at (+ at 8)) "\0+")
                           (funcall get (+ at 8) 4) (funcall get (+ at 12) 4) size
                           (and (> size 0) (substring bytes raw (+ raw size)))))))

(ert-deftest nelisp-pe-edit/adds-one-section-and-keeps-the-others ()
  (let* ((old (nelisp-pe-edit-test--program nil))
         (resources (list (nelisp-pe-resource-manifest '(:name "small" :version "1.0"))))
         (parts (nelisp-pe-edit-add-resources (nelisp-pe-edit-test--header old) (length old)
                                              resources 'gui))
         (new (concat (nth 0 parts) (substring old (nth 1 parts))))
         (new (concat new (make-string (mod (- (length new)) 512) 0)))
         (new (concat new (nth 2 parts)))
         (before (nelisp-pe-edit-test--sections old))
         (after (nelisp-pe-edit-test--sections new))
         (added (car (last after)))
         (optional (+ 24 (nelisp-pe-edit--get new 60 4))))
    (should (equal before (butlast after)))
    (should (equal (car added) ".rsrc"))
    (should (string-prefix-p (nelisp-pe-resource-section resources (nth 2 added)) (nth 4 added)))
    (should (= 2 (nelisp-pe-edit--get new (+ optional 68) 2)))
    (should (= (nth 2 added) (nelisp-pe-edit--get new (+ optional 128) 4)))
    (should (= 0 (% (nelisp-pe-edit--get new (+ optional 60) 4) 512)))))

(ert-deftest nelisp-pe-edit/refuses-other-files ()
  (let ((old (nelisp-pe-edit-test--program (list (nelisp-pe-resource-manifest nil)))))
    (should-error (nelisp-pe-edit-add-resources (nelisp-pe-edit-test--header old) (length old) nil nil)))
  (should-error (nelisp-pe-edit-add-resources (make-string 4096 0) 4096 nil nil)))

;;; nelisp-pe-edit-test.el ends here
