;;; par-widget-convert-native.el --- Widget conversion and its baked providers -*- lexical-binding: t; -*-

(require 'wid-edit)

(let* ((type (list 'choice :tag "original"
                   (list 'string :value "text")
                   (list 'integer :value 3)))
       (saved (copy-tree type))
       (widget (widget-convert type :tag "converted")))
  (prin1 (list 'conversion
               (widget-get widget :tag)
               (mapcar (lambda (child) (widget-get child :value))
                       (widget-get widget :args))
               (equal saved type)))
  (terpri))

;; GNU loads a compiled widget library. NeLisp's bake installs native
;; records on the current GNU source closures. Inspect the live record so
;; a replaced function cell cannot pass using an earlier conversion.
(let* ((names '(widget-convert widget-types-convert-widget
                 widget-value-convert-widget widget-apply widget-member
                 widget-put widget-get))
       (providers
        (mapcar
         (lambda (name)
           (let ((fn (symbol-function name)))
             (if (boundp 'nelisp-nc--converted)
                 (let* ((closure (and (interpreted-function-p fn)
                                      (nelisp-nc--closure-list fn)))
                        (record (and closure
                                     (gethash (nthcdr 3 closure) nelisp--fx-table))))
                   (and (vectorp record) (<= (aref record 1) -16)))
               (compiled-function-p fn))))
         names)))
  (prin1 (list 'compiled-providers providers))
  (terpri))
