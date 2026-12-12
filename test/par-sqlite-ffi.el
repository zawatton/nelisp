;;; par-sqlite-ffi.el --- SQLite scalar ABI parity -*- lexical-binding: t; -*-

(let ((db (sqlite-open nil)))
  (unwind-protect
      (progn
        (prin1 (list 'bound-values
                     (sqlite-select
                      db "select ? as nullable, ? as integer_value, ? as real_value, ? as text_value, 3.25 as literal_real"
                      [nil 42 2.5 "日本語"] 'full)))
        (terpri)
        (sqlite-execute db "create virtual table fts using fts5(body)")
        (sqlite-execute db "insert into fts values (?)" ["日本語 zzqprobe 日本語"])
        (let ((row (car
                    (sqlite-select
                     db "select snippet(fts, 0, '<<', '>>', '...', 10), rank, length(snippet(fts, 0, '<<', '>>', '...', 10)), hex(snippet(fts, 0, '<<', '>>', '...', 10)) from fts where fts match ?"
                     ["zzqprobe"]))))
          (prin1 (list 'fts (car row) (cadr row) (nth 2 row) (nth 3 row)
                       (string-bytes (car row))))
          (terpri)))
    (sqlite-close db)))

;;; par-sqlite-ffi.el ends here
