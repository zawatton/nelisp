;;; orgmb1-tree.el --- Portable Org parse-tree comparison -*- lexical-binding: t; -*-

(require 'org)
(require 'org-element)

(defun orgmb1-tree--property-less-p (left right)
  (string< (symbol-name (car left)) (symbol-name (car right))))

(defun orgmb1-tree--string (text)
  (let ((position 0) runs previous)
    (while (< position (length text))
      (let ((plist (text-properties-at position text)) properties)
        (while plist
          (let ((key (pop plist)) (value (pop plist)))
            (unless (memq key '(:parent :buffer))
              (push (cons key (orgmb1-tree-normalize value)) properties))))
        (setq properties (sort properties #'orgmb1-tree--property-less-p))
        (unless (equal properties previous)
          (push (cons position properties) runs)
          (setq previous properties))
        (setq position (or (next-property-change position text) (length text)))))
    (list 'text (substring-no-properties text) (nreverse runs))))

(defun orgmb1-tree-normalize (value)
  "Return VALUE in printable form, omitting live buffers and parent links."
  (cond
   ((stringp value) (orgmb1-tree--string value))
   ((bufferp value) 'buffer)
   ((and (consp value)
         (or (eq (car value) 'org-data)
             (memq (car value) org-element-all-elements)
             (memq (car value) org-element-all-objects)))
    (let (properties)
      (org-element-properties-mapc
       (lambda (key item)
         (unless (memq key '(:parent :buffer))
           (push (cons key (orgmb1-tree-normalize item)) properties)))
       value t)
      (list (car value)
            (sort properties #'orgmb1-tree--property-less-p)
            (mapcar #'orgmb1-tree-normalize (org-element-contents value)))))
   ((consp value)
    (cons (orgmb1-tree-normalize (car value))
          (orgmb1-tree-normalize (cdr value))))
   (t value)))

(provide 'orgmb1-tree)
