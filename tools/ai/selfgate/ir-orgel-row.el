;;; ir-orgel-row.el --- Repeated Org element parse parity row -*- lexical-binding: t; -*-
(require 'org)
(require 'org-element)

(defconst orgel-ir--expected-md5 "17cfa6daba1e386bf61e8f7cd73eb036"
  "MD5 of the exact unchanged-buffer parse signature from GNU Emacs 31.1.")

(defun orgel-ir--fixture ()
  (with-temp-buffer
    (dotimes (i 300)
      (insert (format "* Heading %03d\nBody %03d with *literal* text.\n" i i)))
    (buffer-string)))

(defun selfgate-orgel (n)
  "Parse the unchanged 300-heading Org buffer N times and check the GNU oracle."
  (let ((fixture (orgel-ir--fixture)) tree)
    (with-temp-buffer
          (insert fixture)
          (org-mode)
          (setq tree (org-element-parse-buffer))
          (let ((signature (format "(%d %S)" (length tree)
                                   (md5 (format "%S" tree)))))
            (unless (equal (md5 signature) orgel-ir--expected-md5)
              (error "Org element parse differs from GNU 31.1 oracle")))
          (pcf-ir-request 0)
          (unwind-protect
              (dotimes (_ n) (setq tree (org-element-parse-buffer)))
            (pcf-ir-request 1))
          (let ((signature (format "(%d %S)" (length tree)
                                   (md5 (format "%S" tree)))))
            (unless (equal (md5 signature) orgel-ir--expected-md5)
              (error "Timed Org element parse differs from GNU 31.1 oracle")))
          (princ "IR-ROW-COMPLETE\n"))))

(provide 'ir-orgel-row)
;;; ir-orgel-row.el ends here
