;;; nelisp-pe-resource-test.el --- Windows resource tests -*- lexical-binding: t; -*-

(require 'ert)
(require 'nelisp-library)
(require 'nelisp-pe-resource)
(require 'nelisp-pe-write)

(defun nelisp-pe-resource-test--walk (bytes base)
  "Return the resources in the section BYTES loaded at BASE."
  (let ((u (lambda (at width)
             (let ((value 0))
               (dotimes (index width value)
                 (setq value (+ value (ash (aref bytes (+ at index)) (* 8 index)))))))))
    (cl-labels
        ((walk (at path)
           (cl-loop for index below (funcall u (+ at 14) 2)
                    for entry = (+ at 16 (* 8 index))
                    for id = (funcall u entry 4)
                    for target = (funcall u (+ entry 4) 4)
                    append (if (>= target #x80000000)
                               (walk (- target #x80000000) (cons id path))
                             (let ((start (- (funcall u target 4) base)))
                               (list (reverse
                                      (cons (substring bytes start
                                                       (+ start (funcall u (+ target 4) 4)))
                                            (cons id path)))))))))
      (walk 0 nil))))

(ert-deftest nelisp-pe-resource/directory-is-sorted-and-complete ()
  (let ((resources '((24 1 1033 "xml") (3 2 1033 "b") (3 1 1041 "ja") (3 1 1033 "en"))))
    (should (equal (nelisp-pe-resource-test--walk
                    (nelisp-pe-resource-section resources #x5000) #x5000)
                   '((3 1 1033 "en") (3 1 1041 "ja") (3 2 1033 "b") (24 1 1033 "xml"))))))

(ert-deftest nelisp-pe-resource/dll-numbers ()
  (should (= 2 (nth 1 (nelisp-pe-resource-manifest nil t))))
  (should (= 1 (nth 1 (nelisp-pe-resource-manifest nil))))
  ;; VS_FIXEDFILEINFO starts at 40, and dwFileType is its tenth field.
  (should (= 2 (aref (nth 3 (nelisp-pe-resource-version nil t)) 76)))
  (should (= 1 (aref (nth 3 (nelisp-pe-resource-version nil)) 76))))

(ert-deftest nelisp-pe-resource/rejects-nul ()
  (should-error (nelisp-pe-resource-version (list :company "a\0b"))))

(ert-deftest nelisp-pe-resource/version-numbers ()
  (dolist (case '(("1.2.3" 1 2 3 0) ("1.2.3.4.5" 1 2 3 4) ("7-rc1" 7 0 0 0) ("dev" 0 0 0 0)))
    (should (equal (nelisp-pe-resource--version-numbers (car case)) (cdr case)))))

(ert-deftest nelisp-pe-resource/library-keys ()
  (let ((source (make-temp-file "nelisp-pe-resource-" nil ".el" "(defun main () 0)\n")))
    (unwind-protect
        (let ((spec (list :name "p" :kind 'executable :target 'windows-x86_64
                          :sources (list source) :output "p.exe" :entry 'main)))
          (should (nelisp-library--prepare spec))
          (dolist (change '((:entry absent) (:entry nil) (:target linux-x86_64) (:subsystem tui)
                            (:exports ((:name main :args () :return i32)))
                            (:kind shared) (:kind object)))
            (should-error (nelisp-library--prepare
                           (append change (cl-loop for (key value) on spec by #'cddr
                                                   unless (eq key (car change))
                                                   append (list key value)))))))
      (delete-file source))))

(ert-deftest nelisp-pe-resource/invalid-subsystem ()
  (should-error (nelisp-pe-write-exe-binary
                 (expand-file-name "unused.exe" temporary-file-directory)
                 (list :text (unibyte-string #xc3) :subsystem 'tui))))

(provide 'nelisp-pe-resource-test)
;;; nelisp-pe-resource-test.el ends here
