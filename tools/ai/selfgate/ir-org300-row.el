;;; ir-org300-row.el --- Org parse  -*- lexical-binding: t; -*-

(require 'org)
(require 'org-element)

(defun selfgate-org300 (n)
  "Parse the 300-heading fixture used in the tier1 workload."
  (with-temp-buffer
    (dotimes (i 300)
      (insert (format "* TODO Heading %d :tag:\n  Some *bold* text and [[file:note.org][a link]].\n\n"
                      i)))
    (org-mode)
    (dotimes (_ n)
      (let ((headlines
             (org-element-map (org-element-parse-buffer) 'headline
               (lambda (node) (org-element-property :raw-value node)))))
        (unless (and (= (length headlines) 300)
                     (equal (car headlines) "Heading 0")
                     (equal (car (last headlines)) "Heading 299"))
          (error "Unexpected Org headlines"))))
    (princ "IR-ROW-COMPLETE\n")))
