;;; standalone-match-state-markers.el --- marker chain after the native match leaves -*- lexical-binding: t; -*-
;; NeLisp only: it counts the buffer's marker chain.

(defun sm-count () (length (nelisp-buffer--marker-list (current-buffer))))
(defun sm-size ()
  (let ((table (nelisp-buffer-markers (current-buffer))))
    (if table (hash-table-size table) 0)))
(defmacro sm-check (form what)
  `(unless ,form (error "standalone-match-state-markers: %s" ,what)))

(with-temp-buffer
  (insert "abcdefghij")
  (let ((keep (copy-marker 5)))
    ;; RESEAT detaches exactly the markers of the list.
    (let ((a (copy-marker 2)) (b (copy-marker 7)))
      (sm-check (= (sm-count) 3) "chain count before RESEAT")
      (set-match-data (list a b) t)
      (sm-check (= (sm-count) 1) "RESEAT left a marker chained")
      (sm-check (and (null (marker-buffer a)) (null (marker-buffer b)))
                "RESEAT left a marker buffer"))
    ;; A marker list without RESEAT stays chained and still moves.
    (let ((a (copy-marker 2)) (b (copy-marker 7)))
      (set-match-data (list a b))
      (goto-char 1) (insert "XX")
      (sm-check (and (= (marker-position a) 4) (= (marker-position b) 9)
                     (= (marker-position keep) 7))
                "insertion did not move the markers")
      (set-marker a nil) (set-marker b nil))
    (sm-check (= (sm-count) 1) "chain count after the lists")))
(princ "MATCH-STATE-MARKERS-PASS\n")
;;; standalone-match-state-markers.el ends here
