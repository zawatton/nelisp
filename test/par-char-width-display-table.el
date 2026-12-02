;;; par-char-width-display-table.el --- char-width under display tables of different shapes -*- lexical-binding: t; -*-
;; NeLisp recognizes a display table by its subtype and its count of extra slots (18).  The count is
;; cached per table since 2026-12-02 (geo168: counting cost about 80 us per char-width call).  These
;; rows switch between tables with different extra-slot counts so a stale cache would show.  GNU 31.1
;; is the spec; expected output in the .gnu file.
(defun pcwd-row (name form)
  (princ (format "%-34s %S\n" name (condition-case e (funcall form) (error (list 'ERR e))))))
(defun pcwd-glyphs (n) (vconcat (make-list n ?x)))
(pcwd-row "no table: a / tab / CJK"
          (lambda () (let ((buffer-display-table nil) (standard-display-table nil))
                       (list (char-width ?a) (char-width ?\t) (char-width ?漢)))))
(pcwd-row "display table maps a to 3 glyphs"
          (lambda () (let* ((dt (make-display-table)) (buffer-display-table dt))
                       (aset dt ?a (pcwd-glyphs 3))
                       (list (char-width ?a) (char-width ?b) (string-width "ab")))))
(pcwd-row "display-subtype table, 2 extras"
          (lambda () (let* ((saved (progn (make-display-table)
                                          (get 'display-table 'char-table-extra-slots)))
                            (ct (progn (put 'display-table 'char-table-extra-slots 2)
                                       (prog1 (make-char-table 'display-table)
                                         (put 'display-table 'char-table-extra-slots saved)))))
                       (aset ct ?a (pcwd-glyphs 4))
                       (let ((buffer-display-table ct)) (list (char-width ?a) (string-width "a"))))))
(pcwd-row "back to a real display table"
          (lambda () (let* ((dt (make-display-table)) (buffer-display-table dt))
                       (aset dt ?a (pcwd-glyphs 2))
                       (list (char-width ?a) (string-width "aa")))))
(pcwd-row "move-to-column with display table"
          (lambda () (with-temp-buffer
                       (insert "aaaa bbbb")
                       (let* ((dt (make-display-table)))
                         (setq buffer-display-table dt)
                         (aset dt ?a (pcwd-glyphs 2))
                         (beginning-of-line)
                         (list (move-to-column 4) (point))))))
