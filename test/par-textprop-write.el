;;; par-textprop-write.el --- 5,000 seeded text-property write sequences -*- lexical-binding: t; -*-

;; Each sequence writes properties to a fresh buffer or string and records
;; every return value or error, the plist of every position, the undo list and
;; the modified tick.  Settings vary per sequence: undo, narrowing, read-only
;; text, change hooks, markers, `inhibit-read-only', silent changes.  A digest
;; of each 100 sequences is printed, so a mismatch names its block; set
;; PAR_TEXTPROP_WRITE_DUMP to a block number to print its records.
;;
;; Two things are left out because the runtime already differed from GNU there
;; before the native write path: adjacent undo records of one property and old
;; value are joined (the runtime splits its intervals in other places), and
;; `set-text-properties' gets no repeated key (GNU removes only some of the
;; copies of a key that a plist holds twice).

(defvar pw-seed 20260926)
(defvar pw-hook-log nil)

(defun pw-rnd (m)
  (setq pw-seed (% (+ (* pw-seed 1103515245) 12345) 2147483648))
  (% (/ pw-seed 65536) m))

(defun pw-pick (vector) (aref vector (pw-rnd (length vector))))

(defun pw-key () (pw-pick [face face fontified p q help-echo invisible mouse-face]))
(defun pw-val () (pw-pick [nil t bold italic 1 2 (a b) (:foreground "red") "s"]))

(defun pw-plist ()
  (let (out)
    (dotimes (_ (pw-rnd 4)) (setq out (cons (pw-key) (cons (pw-val) out))))
    out))

(defun pw-special-plist ()
  (pw-pick [(category pw-cat) (syntax-table nil) (field f) (read-only t)
            (read-only nil) (modification-hooks (pw-mod-hook))]))

(defun pw-mod-hook (beg end) (push (list 'mod beg end) pw-hook-log))
(defun pw-before (beg end) (push (list 'before beg end) pw-hook-log))
(defun pw-after (beg end len) (push (list 'after beg end len) pw-hook-log))

(defun pw-state (object)
  (let ((pos (if (stringp object) 0 (point-min)))
        (end (if (stringp object) (length object) (point-max)))
        out last (first t))
    (while (< pos end)
      (let ((plist (text-properties-at pos object)))
        (when (or first (not (equal plist last)))
          (push (cons pos (copy-tree plist)) out)
          (setq last plist first nil)))
      (setq pos (1+ pos)))
    (nreverse out)))

;; Join the property record ENTRY into one of BLOCK that it continues.
(defun pw-join (entry block)
  (let ((tail block) done)
    (while (and tail (not done))
      (let* ((r (car tail)) (old (nthcdr 3 r)) (new (nthcdr 3 entry)))
        (when (and (eq (nth 1 r) (nth 1 entry)) (equal (nth 2 r) (nth 2 entry)))
          (cond ((= (car old) (cdr new)) (setcar old (car new)) (setq done t))
                ((= (cdr old) (car new)) (setcdr old (cdr new)) (setq done t)))))
      (setq tail (cdr tail)))
    done))

(defun pw-canonical (entries)
  "ENTRIES with each run of property records joined."
  (let (out block)
    (dolist (entry entries)
      (if (and (consp entry) (null (car entry)) (consp (cdr entry)))
          (unless (pw-join entry block)
            (setq block (cons entry block)))
        (setq out (cons entry (append block out)) block nil)))
    (reverse (append block out))))

(defun pw-undo ()
  (if (eq buffer-undo-list t) t
    (let (out (tail buffer-undo-list))
      (while tail
        (let ((entry (car tail)))
          (push (cond ((and (consp entry) (markerp (car entry)))
                       (list 'marker (marker-position (car entry)) (cdr entry)))
                      (t (copy-tree entry)))
                out))
        (setq tail (cdr tail)))
      (pw-canonical (nreverse out)))))

(defun pw-unique (plist)
  (let (out)
    (while plist
      (setq out (plist-put out (car plist) (cadr plist))
            plist (cddr plist)))
    out))

(defun pw-op (object len)
  "Run one random write on OBJECT of LEN characters; return what it did."
  (let* ((base (if (stringp object) 0 1))
         (outside (if (= (pw-rnd 25) 0) 3 0))
         (s (+ base (- (pw-rnd (1+ len)) outside)))
         (e (+ base (pw-rnd (1+ len)) outside))
         (object (if (and (not (stringp object)) (= (pw-rnd 2) 0)) nil object))
         (kind (pw-rnd 14))
         (key (pw-key))
         (val (pw-val))
         (plist (if (= (pw-rnd 12) 0) (copy-sequence (pw-special-plist)) (pw-plist))))
    (list
     kind s e
     (condition-case err
         (cond
          ((< kind 3) (put-text-property s e key val object))
          ((= kind 3) (put-text-property s e (car (pw-special-plist)) val object))
          ((< kind 6) (add-text-properties s e plist object))
          ((< kind 8) (set-text-properties s e (pw-unique plist) object))
          ((= kind 8) (remove-text-properties s e plist object))
          ((= kind 9) (remove-list-of-text-properties s e (list key (pw-key)) object))
          ((< kind 12) (add-face-text-property s e (pw-pick [bold italic (:weight bold) (bold)])
                                               (= (pw-rnd 2) 0) object))
          ((= kind 12) (put-text-property s e 'face val object))
          (t (with-silent-modifications
               (remove-list-of-text-properties s e '(face) object)
               (put-text-property s e 'face 'bold object)
               (put-text-property s e 'fontified t object))))
       (error (list (car err) (if (eq (car err) 'text-read-only) nil (cdr err))))))))

(defun pw-string-sequence ()
  (let* ((len (+ 1 (pw-rnd 30)))
         (string (make-string len ?a))
         records)
    (put-text-property 0 (min len 3) 'p 1 string)
    (dotimes (_ (+ 2 (pw-rnd 8)))
      (push (pw-op string len) records)
      (push (pw-state string) records))
    (nreverse records)))

(defun pw-buffer-sequence ()
  (let ((buffer (generate-new-buffer " pw"))
        records markers
        (undo (< (pw-rnd 3) 2))
        (hooks (= (pw-rnd 6) 0))
        (narrow (= (pw-rnd 6) 0))
        (silent (= (pw-rnd 5) 0))
        (ignore-ro (= (pw-rnd 5) 0))
        (buffer-ro (= (pw-rnd 15) 0))
        (unmodified (= (pw-rnd 8) 0))
        (len (+ 1 (pw-rnd 40))))
    (with-current-buffer buffer
      (buffer-disable-undo)
      (insert (make-string len ?b))
      (put-text-property 1 (1+ (min len 5)) 'q 0)
      (when (= (pw-rnd 3) 0) (push (copy-marker (1+ (pw-rnd len))) markers))
      (when undo (buffer-enable-undo))
      (when unmodified (set-buffer-modified-p nil))
      (when narrow (narrow-to-region (min 3 (1+ len)) (1+ (max (min 2 len) (- len 2)))))
      (when hooks
        (add-hook 'before-change-functions #'pw-before nil t)
        (add-hook 'after-change-functions #'pw-after nil t))
      (let ((inhibit-modification-hooks silent)
            (inhibit-read-only ignore-ro)
            (buffer-read-only buffer-ro))
        (dotimes (_ (+ 2 (pw-rnd 8)))
          (setq pw-hook-log nil)
          (let ((tick (buffer-modified-tick))
                (chars (buffer-chars-modified-tick))
                (done (pw-op buffer (- (point-max) (point-min)))))
            (push done records)
            (push (list (- (buffer-modified-tick) tick)
                        (- (buffer-chars-modified-tick) chars)
                        (buffer-modified-p)
                        (reverse pw-hook-log)
                        (pw-state nil)
                        (pw-undo))
                  records))
          (when (and undo (= (pw-rnd 5) 0)) (undo-boundary)))))
    (kill-buffer buffer)
    (nreverse records)))

(put 'pw-cat 'face 'category-face)

(let ((dump (getenv "PAR_TEXTPROP_WRITE_DUMP"))
      (print-circle nil)
      block)
  (dotimes (i 5000)
    (push (if (= (pw-rnd 3) 0) (pw-string-sequence) (pw-buffer-sequence)) block)
    (when (= (% i 100) 99)
      (let* ((records (nreverse block))
             (text (prin1-to-string records)))
        (when (equal dump (number-to-string (/ i 100)))
          (dolist (r records) (prin1 r) (terpri)))
        (princ (format "%d %d %s\n" (/ i 100) (length text) (secure-hash 'sha1 text)))
        (setq block nil)))))
