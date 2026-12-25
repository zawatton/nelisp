;;; par-charprop-direct.el --- Unicode lookup and case conversion -*- lexical-binding: t; -*-

(defun par-charprop-direct-report (label value)
  (prin1 (list label value))
  (terpri))

(par-charprop-direct-report
 'categories
 (mapcar (lambda (char) (get-char-code-property char 'general-category))
         '(?a ?A #x301 #x378 #x4e00 #xff41 #x1f600)))

;; Keep the registrations local so both queries must resolve the file name.
(let ((char-code-property-alist
       (list (cons 'general-category "uni-category.el")
             (cons 'lowercase "uni-lowercase.el"))))
  (par-charprop-direct-report
   'lazy-tables
   (list (get-char-code-property #xff41 'general-category)
         (char-uppercase-p #xff21)
         (mapcar (lambda (entry) (char-table-p (cdr entry)))
                 char-code-property-alist))))

(par-charprop-direct-report
 'uppercase
 (mapcar (lambda (char) (and (char-uppercase-p char) t))
         '(?A ?a ?0 #x1c5 #x3a3 #x3c2 #xff21 #xff41 #x1f600)))

(let* ((property 'par-charprop-control)
       (char-code-property-alist nil)
       (parent (make-char-table 'char-code-property-table 1))
       (table (make-char-table 'char-code-property-table)))
  (set-char-table-extra-slot table 0 property)
  (set-char-table-extra-slot table 1 0)
  (set-char-table-extra-slot table 2 1)
  (set-char-table-extra-slot table 4 [nil inherited updated])
  (set-char-table-parent table parent)
  (define-char-code-property property table)
  (par-charprop-direct-report
   'decoded-property
   (list (get-char-code-property #x400 property)
         (put-char-code-property #x400 property 'updated)
         (get-char-code-property #x400 property)
         (get-char-code-property #x401 property)
         (get-unicode-property-internal table #x400)))
  (set-char-table-extra-slot table 1
                            (lambda (char raw source)
                              (list char raw (eq source table))))
  (par-charprop-direct-report
   'callback-property (get-char-code-property #x400 property)))

(let ((char-code-property-table (make-char-table 'char-code-property-table)))
  (put-char-code-property ?a 'par-charprop-unregistered 'present)
  (par-charprop-direct-report
   'plist-property
   (list (get-char-code-property ?a 'par-charprop-unregistered)
         (get-char-code-property ?b 'par-charprop-unregistered))))

(par-charprop-direct-report
 'invalid-input
 (condition-case error
     (get-unicode-property-internal
      (unicode-property-table-internal 'general-category) -1)
   (wrong-type-argument (cdr error))))

(let ((subtype (intern "char-code-property-table" (obarray-make))))
  (put subtype 'char-table-extra-slots 5)
  (par-charprop-direct-report
   'foreign-subtype
   (condition-case error
       (get-unicode-property-internal (make-char-table subtype) ?a)
     (error (car error)))))
