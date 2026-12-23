;;; par-symbol-hash.el --- symbol keys hash by name, not by arena position -*- lexical-binding: t; -*-
;; Names of length 0, 1, 7, 8, 9 and 40 and non-ASCII names, in eq, eql and
;; equal tables, across unintern/re-intern and uninterned namesakes.
(defvar par-sh-names
  (list "" "a" "abcdefg" "abcdefgh" "abcdefghi"
        "par-sh-0123456789012345678901234567890"
        "par-sh-日本語のシンボル" "par-sh-é"))

(defun par-sh--line (&rest x) (prin1 x) (terpri))

(dolist (test '(eq eql equal))
  (let* ((ob (obarray-make 7))
         (syms (mapcar (lambda (n) (intern n ob)) par-sh-names))
         (tab (make-hash-table :test test :size 2))
         (i 0))
    (dolist (s syms) (puthash s (setq i (1+ i)) tab))
    (par-sh--line test (hash-table-count tab)
                  (mapcar (lambda (n) (gethash (intern-soft n ob) tab)) par-sh-names)
                  (mapcar (lambda (s) (gethash s tab)) syms))
    ;; maphash order is insertion order; growth keeps every entry.
    (dotimes (k 200)
      (puthash (intern (format "par-sh-grow-%d" k) ob) k tab))
    (let (order)
      (maphash (lambda (k _v) (push (symbol-name k) order)) tab)
      (par-sh--line 'order (hash-table-count tab)
                    (equal (butlast (nreverse order) 200) par-sh-names)))
    (dotimes (k 200)
      (remhash (intern-soft (format "par-sh-grow-%d" k) ob) tab))
    (par-sh--line 'removed (hash-table-count tab))
    ;; A name uninterned and interned again is a new symbol.
    (dolist (n par-sh-names)
      (let ((old (intern-soft n ob)))
        (unintern n ob)
        (let ((new (intern n ob)))
          (par-sh--line 'reintern n (eq old new) (gethash new tab 'absent)
                        (not (null (gethash old tab)))))))
    (par-sh--line 'after (hash-table-count tab)
                  (mapcar (lambda (s) (gethash s tab)) syms))))

;; Uninterned symbols of one name are different keys.
(dolist (test '(eq eql equal))
  (let ((a (make-symbol "par-sh-twin")) (b (make-symbol "par-sh-twin"))
        (tab (make-hash-table :test test)))
    (puthash a 'a tab) (puthash b 'b tab) (puthash 'par-sh-twin 'c tab)
    (par-sh--line 'twins test (hash-table-count tab)
                  (gethash a tab) (gethash b tab) (gethash 'par-sh-twin tab))))

;; sxhash values agree with themselves inside one session.
(dolist (n par-sh-names)
  (let ((s (intern n)))
    (par-sh--line 'sx n
                  (= (sxhash-eq s) (sxhash-eq (intern n)))
                  (= (sxhash-eql s) (sxhash-eql (intern n)))
                  (= (sxhash-equal s) (sxhash-equal (intern n)))
                  (= (sxhash-equal (list s 1 [x])) (sxhash-equal (list (intern n) 1 [x])))
                  (= (sxhash-equal (vector s s)) (sxhash-equal (vector (intern n) (intern n)))))))

;; Weak tables keep the entries whose keys are still referenced.
(let* ((keys (mapcar #'intern par-sh-names))
       (tab (make-hash-table :test 'eq :weakness 'key)))
  (dolist (k keys) (puthash k t tab))
  (garbage-collect)
  (par-sh--line 'weak (hash-table-count tab)
                (mapcar (lambda (k) (gethash k tab)) keys)))

;; Jump tables made before the load (dumped functions) still find their keys.
(let ((seen (make-hash-table :test 'eq)) (tables 0) (keys 0) (bad 0))
  (mapatoms
   (lambda (s)
     (when (and (fboundp s) (byte-code-function-p (symbol-function s))
                (vectorp (aref (symbol-function s) 2)))
       (mapc (lambda (c)
               (when (and (hash-table-p c) (not (gethash c seen)))
                 (puthash c t seen)
                 (setq tables (1+ tables))
                 (let (ks)
                   (maphash (lambda (k v) (push (cons k v) ks)) c)
                   (dolist (kv ks)
                     (setq keys (1+ keys))
                     (unless (equal (gethash (car kv) c 'missing) (cdr kv))
                       (setq bad (1+ bad)))
                     (when (symbolp (car kv))
                       (unless (equal (gethash (intern-soft (symbol-name (car kv))) c 'missing)
                                      (if (eq (intern-soft (symbol-name (car kv))) (car kv))
                                          (cdr kv)
                                        'missing))
                         (setq bad (1+ bad))))))))
             (aref (symbol-function s) 2)))))
  (par-sh--line 'jump-tables (> tables 0) (> keys 0) bad))
