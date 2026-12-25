;;; par-call-edge-retired-native.el --- Recompile retired native bodies by name -*- lexical-binding: t; -*-

(let ((values (list 1 2 3)))
  (if (fboundp 'nelisp-nc--convert)
      (let* ((fn (symbol-function 'nreverse))
             (body (nthcdr 3 (nelisp--closure-cons fn)))
             (dependency 'par-call-edge-retired-native-dependency)
             (users (make-hash-table :test 'eq :weakness 'key)))
        (unless (nelisp-nc--convert 'nreverse fn)
          (error "Unable to prime the native nreverse row"))
        ;; This is the registration state of a body initially compiled as
        ;; anonymous and later promoted to a named native row.
        (puthash body t users)
        (puthash dependency users nelisp--fx-anon-callees)
        (nelisp--fx-retire-anon-callers dependency)
        (prin1 (nreverse values))
        (let ((record (gethash body nelisp--fx-table)))
          (unless (and (vectorp record) (<= (aref record 1) -16))
            (error "Retired nreverse lost its native row"))))
    (prin1 (nreverse values)))
  (terpri))
