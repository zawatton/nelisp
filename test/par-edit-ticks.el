;; -*- lexical-binding: t -*-
;; Modification ticks of edits and the undo record of `replace-match' (GNU 31.1).
(defmacro tk (name setup op) `(with-temp-buffer (insert "abcdefghijklmnop") ,setup (let ((a (buffer-modified-tick)) (c (buffer-chars-modified-tick))) ,op (let ((a1 (buffer-modified-tick)) (c1 (buffer-chars-modified-tick))) (princ (format "R %-26s mod +%d chars +%d rel %d\n" ,name (- a1 a) (- c1 c) (- a1 c1)))))))
(dolist (k '(plain prop hook undo all))
 (let ((s (lambda () (when (memq k '(prop all)) (put-text-property 3 9 'face 'bold)) (when (memq k '(hook all)) (add-hook 'after-change-functions #'ignore nil t)) (when (memq k '(undo all)) (buffer-enable-undo)) (goto-char 5))))
  (tk (format "%s insert1" k) (funcall s) (insert "x")) (tk (format "%s insert7" k) (funcall s) (insert "1234567")) (tk (format "%s insert70" k) (funcall s) (insert (make-string 70 ?a)))
  (tk (format "%s delete-char" k) (funcall s) (delete-char 1)) (tk (format "%s delete-region1" k) (funcall s) (delete-region 5 6)) (tk (format "%s delete-region3" k) (funcall s) (delete-region 5 8)) (tk (format "%s insert end" k) (progn (funcall s) (goto-char (point-max))) (insert "x"))
  (tk (format "%s replace prop" k) (progn (funcall s) (goto-char 1) (search-forward "fg")) (replace-match (propertize "zz" 'face 'bold)))
  (princ (format "R undo %S\n" (with-temp-buffer (buffer-enable-undo) (insert "abcdefghijklmnop") (when (eq k 'prop) (put-text-property 3 9 'face 'bold)) (undo-boundary) (goto-char 1) (search-forward "fgh") (replace-match (propertize "zzz" 'face 'bold)) (let ((l nil) (u buffer-undo-list)) (while (and u (car u)) (push (car u) l) (setq u (cdr u))) (nreverse l)))))))

;; One increment for each string, none for an empty one; `insert-char' counts.
(dolist (prop '(nil t))
  (dolist (op '((insert "ab" "cdefg") (insert "" "xy") (insert "") (insert-char ?a 1)
                (insert-char ?a 7) (insert-char ?a 70) (delete-region 3 3)
                (insert-and-inherit "1234") (insert-before-markers "1234")
                (delete-region 1 16) (erase-buffer)))
    (with-temp-buffer
      (insert "abcdefghijklmnop")
      (when prop (put-text-property 3 9 'face 'bold))
      (goto-char 5)
      (let ((m (buffer-modified-tick)) (c (buffer-chars-modified-tick)))
        (eval op t)
        (princ (format "T %S %S mod +%d chars +%d\n" prop op (- (buffer-modified-tick) m)
                       (- (buffer-chars-modified-tick) c)))))))

;; replace_range records cleared properties only for a replacement that has
;; no intervals of its own.
(dolist (args (list (list "bar" t t) (list (propertize "bar" 'help "h") t t)
                    (list (propertize "a\\\\b" 'help "h") t)
                    (list (propertize "a\\b" 'help "h") t t)
                    (list (concat "b" (propertize "ar" 'help "h")) t t)
                    (list (propertize "" 'help "h") t t) (list "barbarbar" t t)))
  (with-temp-buffer
    (buffer-enable-undo)
    (insert "one foo two")
    (put-text-property 5 8 'face 'bold)
    (setq buffer-undo-list nil)
    (goto-char 1)
    (search-forward "foo")
    (apply #'replace-match args)
    (princ (format "U %S %S\n" (substring-no-properties (buffer-string)) buffer-undo-list))))

;; One increment for the deleted and the inserted characters of a replacement.
(dolist (c '((1 1) (1 0) (2 2) (3 3) (4 1) (1 4) (7 1) (3 0) (0 3) (8 8) (16 2)))
  (with-temp-buffer
    (insert (make-string (car c) ?a) "zzz")
    (goto-char 1)
    (re-search-forward (format "a\\{%d\\}" (car c)))
    (let ((m (buffer-modified-tick)) (k (buffer-chars-modified-tick)))
      (replace-match (make-string (nth 1 c) ?b) t t)
      (princ (format "M %S +%d +%d %S\n" c (- (buffer-modified-tick) m)
                     (- (buffer-chars-modified-tick) k) (buffer-string))))))
