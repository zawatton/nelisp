;;; par-org-element-reduced.el --- Warm parse and syntax node parity -*- lexical-binding: t; -*-

(require 'org)
(require 'org-element)

(defun par-org-reduced-type (node)
  (funcall 'org-element-type node t))

(let ((fixture (expand-file-name "../tools/ai/selfgate/ir-oep-fixture.org"
                                 (file-name-directory load-file-name)))
      (read-type (byte-compile #'par-org-reduced-type)))
  (with-temp-buffer
    (insert-file-contents fixture)
    (org-mode)
    (let* ((tree (org-element-parse-buffer))
           (warm (org-element-parse-buffer))
           (outline (lambda (root)
                      (org-element-map root 'headline
                        (lambda (node)
                          (list (funcall read-type node)
                                (org-element-property :raw-value node)
                                (org-element-property :level node))))))
           (headlines (funcall outline tree))
           (links (org-element-map warm 'link
                    (lambda (node) (org-element-property :raw-link node)))))
      (goto-char (point-max))
      (insert "\n* Added by parity control\n")
      (let ((changed (funcall outline (org-element-parse-buffer)))
            (owner (symbol-function 'org-element-type)))
        (prin1
         (list (funcall read-type tree) (funcall read-type "plain")
               (funcall read-type (cons (car (org-element-contents tree)) nil))
               (funcall read-type 42)
               (equal headlines (funcall outline warm))
               (length headlines) (car headlines) (car (last headlines))
               (length links) (car links) (car (last links))
               (equal changed headlines) (car (last changed))
               (unwind-protect
                   (progn
                     (fset 'org-element-type (lambda (&rest _) 'rebound))
                     (funcall read-type tree))
                 (fset 'org-element-type owner)))))
        (terpri))))
