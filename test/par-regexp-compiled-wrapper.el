;;; par-regexp-compiled-wrapper.el --- GNU no-data wrapper and its documentation -*- lexical-binding: t; -*-
(string-match "\\(fox\\)" "a fox")
(let* ((before (match-data t))
       (match (funcall (symbol-function 'string-match-p) "foo" "a foo"))
       (doc (documentation 'string-match-p)))
  (prin1
   (list match
         (equal before (match-data t))
         (and (stringp doc)
              (string-match-p "does not change the match data" doc)
              t)
         (or (not (boundp 'nelisp-nc--converted))
             (and (fboundp 'nelisp--string-match-p-words)
                  (eq (symbol-function 'string-match-p)
                      (symbol-function 'nelisp--string-match-p-words)))
             ;; Conversion can share the compiled record with the private
             ;; entry. Inspect the record held by the public function cell.
             (let* ((closure (nelisp-nc--closure-list
                              (symbol-function 'string-match-p)))
                    (record (gethash (nthcdr 3 closure) nelisp--fx-table)))
               (and (vectorp record) (< (aref record 1) -16)
                    (nelisp-nc--row 'string-match-p) t)))))
  (terpri))
(let ((saved (get 'string-match-p 'function-documentation)))
  (unwind-protect
      (progn
        (put 'string-match-p 'function-documentation "Temporary wrapper documentation")
        (prin1 (equal (documentation 'string-match-p t)
                      "Temporary wrapper documentation"))
        (terpri))
    (put 'string-match-p 'function-documentation saved)))
