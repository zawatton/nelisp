;;; par-sqlite-returning.el --- execute of a statement with rows -*- lexical-binding: t -*-

;;; Code:

(let ((db (sqlite-open)))
  (dolist (query '("CREATE TABLE p (id INTEGER PRIMARY KEY, name TEXT)"
                   "INSERT INTO p (name) VALUES ('a') RETURNING id, name"
                   "INSERT INTO p (name) VALUES ('b')"
                   "UPDATE p SET name = 'c' WHERE id > 99 RETURNING id"
                   "SELECT name FROM p ORDER BY id"
                   "SELECT name FROM p WHERE id > 99"))
    (prin1 (sqlite-execute db query))
    (terpri)))

;;; par-sqlite-returning.el ends here
