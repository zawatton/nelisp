;;; par-sqlite-cursor.el --- SQLite ABI and cursor parity -*- lexical-binding: t; -*-

(let ((db (sqlite-open nil)))
  (unwind-protect
      (let* ((set (sqlite-select db "select 1 union all select 2" nil 'set))
             (empty (sqlite-select db "select 1 where 0" nil 'set)))
        (prin1 (list 'initial (sqlitep db) (sqlitep set)
                     (sqlite-columns set) (sqlite-more-p set)))
        (terpri)
        (prin1 (list 'true-bind (sqlite-select db "select ?" '(t))
                     'empty-query (sqlite-select db "")
                     'empty-full (sqlite-select db "" nil 'full)))
        (terpri)
        (prin1 (list 'empty-with-values
                     (condition-case err (sqlite-select db "" '(1)) (error err))
                     (condition-case err (sqlite-select db "" '(1) 'set) (error err))))
        (terpri)
        (prin1 (list 'first (sqlite-next set) (sqlite-more-p set)))
        (terpri)
        (prin1 (list 'last-returned (sqlite-next set) (sqlite-more-p set)))
        (terpri)
        (prin1 (list 'done (sqlite-next set) (sqlite-more-p set)
                     (sqlite-next set)))
        (terpri)
        (prin1 (list 'finalize-after-eof (sqlite-finalize set)))
        (terpri)
        (prin1 (list 'after-finalize
                     (condition-case err (sqlite-next set) (error err))))
        (terpri)
        (prin1 (list 'empty-initial (sqlite-more-p empty)
                     'empty-next (sqlite-next empty)
                     'empty-after (sqlite-more-p empty)
                     'empty-finalize (sqlite-finalize empty)))
        (terpri)
        (prin1 (list 'invalid-set
                     (condition-case err (sqlite-more-p db) (error err))
                     'invalid-type
                     (condition-case err (sqlite-more-p nil) (error err))))
        (terpri))
    (sqlite-close db)))

(let ((db (sqlite-open nil)))
  (unwind-protect
      (let ((set (sqlite-select db "" nil 'set)))
        (prin1 (list 'empty-set (sqlitep set) (sqlite-columns set)
                     (sqlite-more-p set)
                     (condition-case err (sqlite-next set) (error err))
                     (sqlite-more-p set) (sqlite-finalize set)))
        (terpri))
    (sqlite-close db)))

(let ((db (sqlite-open nil)))
  (let ((set (sqlite-select db "select 9" nil 'set)))
    (prin1 (list 'close-db-with-live-set (sqlite-close db)
                 'cursor-after-db-close (sqlite-next set)
                 'finalize (sqlite-finalize set)))
    (terpri)))

(let ((db (sqlite-open nil)))
  (unwind-protect
      (let ((set (sqlite-select db "select abs(-9223372036854775808)" nil 'set)))
        (prin1 (list 'step-error (condition-case err (sqlite-next set) (error err))
                     'more-after-error (sqlite-more-p set)
                     'finalize (sqlite-finalize set)))
        (terpri))
    (sqlite-close db)))

;;; par-sqlite-cursor.el ends here
