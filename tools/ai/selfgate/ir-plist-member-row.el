;;; ir-plist-member-row.el --- EQ property-list lookup -*- lexical-binding: t; -*-

(defun selfgate-plist-member (n)
  "Measure a hit and a miss through the default plist lookup."
  (let* ((tail (list 'syntax-table 3))
         (plist (cons 'face (cons 1 tail))))
    (unless (and (eq (plist-member plist 'syntax-table) tail)
                 (null (plist-member plist 'category)))
      (error "Unexpected plist-member warm-up result"))
    (pcf-ir-request 0)
    (dotimes (_ n)
      (setq selfgate-sink (plist-member plist 'syntax-table))
      (setq selfgate-sink (plist-member plist 'category)))
    (pcf-ir-request 1)
    (when selfgate-sink
      (error "plist-member unexpectedly found category")))
  (princ "IR-ROW-COMPLETE\n"))
