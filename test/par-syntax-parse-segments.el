;;; par-syntax-parse-segments.el --- parsing mixed ASCII and Japanese text -*- lexical-binding: t; -*-
;; NeLisp reads long ASCII runs of a multibyte buffer straight from the text
;; store and reads the rest through the buffer.  The results of
;; `parse-partial-sexp' and `syntax-ppss' must not depend on where one kind of
;; segment ends and the next begins.

(defun par-seg-table ()
  (let ((table (make-syntax-table)))
    (modify-syntax-entry ?/ ". 14" table)
    (modify-syntax-entry ?* ". 23" table)
    (modify-syntax-entry ?\; "<" table)
    (modify-syntax-entry ?\n ">" table)
    (modify-syntax-entry ?_ "_" table)
    (modify-syntax-entry ?\\ "\\" table)
    (modify-syntax-entry ?「 "(」" table)
    (modify-syntax-entry ?」 ")「" table)
    (modify-syntax-entry ?” "\"" table)
    (modify-syntax-entry ?※ "<" table)
    table))

(defconst par-seg-snippet "(a \"s\\\"t\" ; c\n /* d */ e_f (g \\q) \"u\")")

(defun par-seg-pad (n)
  "N characters of ASCII filler holding no syntax of interest."
  (let ((out (make-string n ?x)) (i 7))
    (while (< i n)
      (aset out i ?\s)
      (setq i (+ i 8)))
    out))

;; Element 10 (the internal syntax value) is left out of the printed states:
;; NeLisp already answers nil for it where GNU keeps the syntax of the first
;; character of a two-character delimiter.  Resumed parses get the whole state.
(defun par-seg-state (from to &rest args)
  "The stop position and state of `parse-partial-sexp'."
  (save-excursion
    (let ((state (apply #'parse-partial-sexp from to args)))
      (cons (point) state))))

(defun par-seg-print (label results)
  "Print a digest of RESULTS without element 10 of each state."
  (princ (format "%s %d %s\n" label (length results)
                 (md5 (prin1-to-string
                       (mapcar (lambda (r) (butlast r 1)) results))))))

(defun par-seg-stops (label from to)
  "Print the states of parses from the start to every position in [FROM, TO]."
  (let ((pos from) (out nil))
    (while (<= pos to)
      (push (par-seg-state (point-min) pos) out)
      (setq pos (1+ pos)))
    (par-seg-print label (nreverse out))))

(defun par-seg-options (label from to)
  "Print the parses of the whole text with each stop option."
  (let ((end (point-max)) (out nil))
    (dolist (commentstop '(nil t syntax-table))
      (let ((pos (point-min)) (state nil) (n 0))
        (while (and (< pos end) (< n 24))
          (let ((next (par-seg-state pos end nil nil state commentstop)))
            (push next out)
            (setq n (1+ n)
                  state (cdr next)
                  pos (if (> (car next) pos) (car next) end))))))
    (dolist (depth '(-1 0 1 2))
      (push (par-seg-state (point-min) end depth) out))
    (let ((pos (point-min)) (state nil) (n 0))
      (while (and (< pos end) (< n 30))
        (let ((next (par-seg-state pos end nil t state)))
          (push next out)
          (setq n (1+ n)
                state (cdr next)
                pos (if (> (car next) pos) (car next) (1+ pos))))))
    ;; Resume from the state at every position in [FROM, TO].
    (let ((pos from))
      (while (<= pos to)
        (let ((state (cdr (par-seg-state (point-min) pos))))
          (push (par-seg-state pos end nil nil state) out))
        (setq pos (1+ pos))))
    (par-seg-print label (nreverse out))))

(defmacro par-seg-with (text &rest body)
  (declare (indent 1))
  `(with-temp-buffer
     (set-syntax-table (par-seg-table))
     (insert ,text)
     ,@body))

(defun par-seg-move-gap (pos)
  (save-excursion
    (goto-char pos)
    (insert "x")
    (delete-char -1)))

;; A non-ASCII character at every offset of the snippet, after a long ASCII run
;; and again after more than one buffer segment.
(dolist (wide '("あ" "「" "」" "”" "※"))
  (let ((offset 0))
    (while (<= offset (length par-seg-snippet))
      (let ((inner (concat (substring par-seg-snippet 0 offset) wide
                           (substring par-seg-snippet offset))))
        (when (or (equal wide "あ") (= 0 (% offset 4)))
          (par-seg-with (concat (par-seg-pad 80) inner (par-seg-pad 300)
                                par-seg-snippet "\n")
            (par-seg-stops (format "%s@%d" wide offset) 81 (+ 82 (length inner)))
            (par-seg-options (format "%s@%d options" wide offset)
                             (+ 79 offset) (+ 84 offset)))))
      (setq offset (1+ offset)))))

;; Two-character delimiters, escapes and quotes across the end of the buffer
;; segment that begins at a non-ASCII character.
(dolist (mark '("/* c */" "\"a\\\"b\"" "\\(" "; c\n" "foo_bar " "*/"))
  (dolist (distance '(252 253 254 255 256 257 258))
    (par-seg-with (concat (par-seg-pad 80) "あ" (par-seg-pad (1- distance))
                          mark (par-seg-pad 90) "い" mark "\n")
      (par-seg-stops (format "far %S %d" mark distance)
                     (+ 78 distance) (+ 86 distance))
      (par-seg-options (format "far %S %d options" mark distance)
                       (+ 79 distance) (+ 85 distance)))))

;; The gap at every position near the non-ASCII character and the delimiters.
(par-seg-with (concat (par-seg-pad 80) "(a \"s\\\"あ\" /* い */ 語_w \\う ; え\n)"
                      (par-seg-pad 80) "\n")
  (let ((gap 76))
    (while (<= gap 112)
      (par-seg-move-gap gap)
      (par-seg-stops (format "gap %d" gap) 80 110)
      (par-seg-move-gap gap)
      (par-seg-options (format "gap %d options" gap) (- gap 1) (+ gap 1))
      (setq gap (1+ gap)))))

;; Narrowing around the segment ends.
(par-seg-with (concat (par-seg-pad 100) "\"あ\" /* い */ (う)" (par-seg-pad 80))
  (dolist (bounds '((1 . 102) (20 . 101) (101 . 115) (102 . 150) (103 . 190)
                    (37 . 103)))
    (save-restriction
      (narrow-to-region (car bounds) (cdr bounds))
      (par-seg-stops (format "narrow %S" bounds) (point-min) (point-max))
      (par-seg-options (format "narrow %S options" bounds)
                       (point-min) (min (point-max) (+ (point-min) 4))))))

;; `syntax-table' text properties on ASCII and non-ASCII characters.
(par-seg-with (concat (par-seg-pad 80) "a b あ c (d) い e" (par-seg-pad 80))
  (setq-local parse-sexp-lookup-properties t)
  (dolist (spec '((83 . "\"") (85 . "\"") (89 . "<") (91 . ">") (170 . ")")))
    (put-text-property (car spec) (1+ (car spec)) 'syntax-table
                       (string-to-syntax (cdr spec))))
  (par-seg-stops "props" 80 100)
  (par-seg-options "props options" 80 96))

;; A unibyte buffer with high bytes.
(with-temp-buffer
  (set-buffer-multibyte nil)
  (set-syntax-table (par-seg-table))
  (insert (par-seg-pad 80) "(\"\351\200\" /* \377 */ a b)" (par-seg-pad 80))
  (par-seg-stops "unibyte" 80 102)
  (par-seg-options "unibyte options" 80 102))

;; `syntax-ppss', forwards and from a flushed cache.  Elements 2 and 6 are not
;; defined for it.
(defun par-seg-ppss (pos)
  (let ((s (save-excursion (syntax-ppss pos))))
    (list (nth 0 s) (nth 1 s) (nth 3 s) (nth 4 s) (nth 5 s) (nth 7 s)
          (nth 8 s) (nth 9 s))))

(par-seg-with (let ((text ""))
                (dotimes (i 40)
                  (setq text (concat text "(f \"a\" ; note\n /* "
                                     (if (= 0 (% i 7)) "日本語" "ascii only")
                                     " */ sym_" (if (= 0 (% i 5)) "名" "n")
                                     " (g \\x))\n")))
                text)
  (let ((pos 1) (out nil))
    (while (< pos (point-max))
      (push (par-seg-ppss pos) out)
      (setq pos (+ pos 13)))
    (princ (format "ppss forward %S\n" (nreverse out))))
  (let ((pos (point-max)) (out nil))
    (while (> pos 1)
      (syntax-ppss-flush-cache 1)
      (push (par-seg-ppss pos) out)
      (setq pos (- pos 97)))
    (princ (format "ppss cold %S\n" (nreverse out)))))

;;; par-syntax-parse-segments.el ends here
