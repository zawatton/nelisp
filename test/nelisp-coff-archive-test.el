;;; nelisp-coff-archive-test.el --- COFF archive tests -*- lexical-binding: t; -*-

(require 'ert)
(require 'nelisp-coff-archive)

(defun nelisp-coff-archive-test--members (bytes)
  "Return the members of the archive BYTES as (HEADER-NAME OFFSET BODY)."
  (should (equal (substring bytes 0 8) "!<arch>\n"))
  (let ((offset 8) members)
    (while (< offset (length bytes))
      (let ((size (string-to-number (substring bytes (+ offset 48) (+ offset 58)))))
        (should (zerop (% offset 2)))
        (should (equal (substring bytes (+ offset 58) (+ offset 60)) "`\n"))
        (push (list (string-trim-right (substring bytes offset (+ offset 16))) offset
                    (substring bytes (+ offset 60) (+ offset 60 size)))
              members)
        (setq offset (+ offset 60 size (% size 2)))))
    (nreverse members)))

(ert-deftest nelisp-coff-archive/linker-members ()
  (let* ((long "a-member-with-a-long-name.obj")
         (members (nelisp-coff-archive-test--members
                   (nelisp-coff-archive-bytes
                    (list (list "one.obj" "odd" "zeta" "beta") (list long "even" "alpha"))))))
    (should (equal (mapcar #'car members) '("/" "/" "//" "one.obj/" "/0")))
    (pcase-let ((`(,first ,second ,names ,one ,two) members))
      (should (equal (nth 2 names) (concat long "\0")))
      (should (equal (nth 2 first)
                     (concat (mapconcat #'nelisp-coff--be32
                                        (list 3 (nth 1 one) (nth 1 one) (nth 1 two)) "")
                             "zeta\0beta\0alpha\0")))
      (should (equal (nth 2 second)
                     (concat (nelisp-coff--le 4 (list 2 (nth 1 one) (nth 1 two) 3))
                             (nelisp-coff--le 2 '(2 1 1)) "alpha\0beta\0zeta\0"))))))

(ert-deftest nelisp-coff-archive/rejects-bad-members ()
  (should-error (nelisp-coff-archive-bytes nil))
  (should-error (nelisp-coff-archive-bytes '(("a/b.obj" "x"))))
  (should-error (nelisp-coff-archive-bytes '(("a.obj" "x" "same") ("b.obj" "y" "same"))))
  (should-error (nelisp-coff-import-library-bytes "a.dll" '("same" "same")))
  (should-error (nelisp-coff-import-library-bytes "a.dll" nil)))

(ert-deftest nelisp-coff-archive/import-hints-follow-the-sorted-name-table ()
  (let ((members (nelisp-coff-archive-test--members
                  (nelisp-coff-import-library-bytes "x.dll" '("zeta" "alpha")))))
    (should (equal (nth 2 (nth 5 members))
                   (concat (unibyte-string 0 0 255 255 0 0 #x64 #x86 0 0 0 0 11 0 0 0 1 0 4 0)
                           "zeta\0x.dll\0")))
    (should (= 0 (aref (nth 2 (nth 6 members)) 16)))))

(provide 'nelisp-coff-archive-test)
;;; nelisp-coff-archive-test.el ends here
