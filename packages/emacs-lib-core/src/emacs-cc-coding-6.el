;;; emacs-cc-coding-6.el --- coding.c detection and encodability -*- lexical-binding: t; -*-

;; Port of the detectors of GNU Emacs 31.1 src/coding.c (detect_coding_XXX),
;; of the two functions that ask them in the order of
;; `coding-system-priority-list' (detect_coding_system for
;; `detect-coding-string' and detect_coding for decoding with `undecided'),
;; and of the functions that say which characters a coding system can encode.
;;
;; A category is its number in enum coding_category, and a set of them a bit
;; mask.  See emacs-cc-coding-5.el for the units of a source.

;;; Code:

(defvar coding-system-list)
(defvar emacs-cc-charset--id-ascii)
(defvar emacs-cc-charset--iso)
(defvar emacs-cc-charset--mule-list)
(defvar emacs-cc-charset--tick)
(defvar emacs-cc-coding--category-systems)
(defvar emacs-cc-coding--priorities)
(defvar inhibit-eol-conversion)
(defvar inhibit-iso-escape-detection)
(defvar inhibit-null-byte-detection)
(defvar latin-extra-code-table)

(declare-function emacs-cc-charset--from-id "emacs-cc-charset-1")
(declare-function emacs-cc-charset--iso-index "emacs-cc-charset-1")
(declare-function emacs-cc-coding--get-spec "emacs-cc-coding-1")
(declare-function emacs-cc-coding-4--attr "emacs-cc-coding-4")
(declare-function emacs-cc-coding-4--charset-valids "emacs-cc-coding-4")
(declare-function emacs-cc-coding-4--cs "emacs-cc-coding-4")
(declare-function emacs-cc-coding-4--eol "emacs-cc-coding-4")
(declare-function emacs-cc-coding-4--eol-name "emacs-cc-coding-4")
(declare-function emacs-cc-coding-5--lookup "emacs-cc-coding-5")
(declare-function emacs-cc-coding-5--source "emacs-cc-coding-5")
(declare-function emacs-cc-coding-5--state "emacs-cc-coding-5")
(declare-function emacs-cc-coding-5--translation "emacs-cc-coding-5")

(eval-and-compile
  (defconst emacs-cc-coding-6--masks
    '((iso-7 . #x1) (iso-7-tight . #x2) (iso-8-1 . #x4) (iso-8-2 . #x8)
      (iso-7-else . #x10) (iso-8-else . #x20)
      (iso-7bit . #x3) (iso-8bit . #xC) (iso-escape . #x33) (iso . #x3F)
      (utf-8-auto . #x40) (utf-8-nosig . #x80) (utf-8-sig . #x100)
      (utf-8 . #x1C0)
      (utf-16-auto . #x200) (utf-16-be . #x400) (utf-16-le . #x800)
      (utf-16-be-nosig . #x1000) (utf-16-le-nosig . #x2000)
      (utf-16 . #x3E00)
      (charset . #x4000) (sjis . #x8000) (big5 . #x10000)
      (emacs-mule . #x40000) (raw-text . #x80000) (any . #x7FFFF)
      (all . #x1FFFFF))
    "The CATEGORY_MASK_XXX of coding.c.")
  (defmacro emacs-cc-coding-6--mask (&rest names)
    "Return the union of the category masks NAMES."
    (apply #'logior (mapcar (lambda (name)
                              (cdr (assq name emacs-cc-coding-6--masks)))
                            names)))
  ;; struct coding_detection_info and what the detectors read of the
  ;; coding system.
  (defconst emacs-cc-coding-6--slots
    '((checked . 0) (found . 1) (rejected . 2) (head . 3) (src . 4)
      (string . 5) (last . 6) (sjis-attrs . 7) (null . 8) (eight . 9))
    "What the elements of a detection state are.")
  (defmacro emacs-cc-coding-6--get (info name)
    "Return the slot NAME of the detection state INFO."
    (list 'aref info (cdr (assq name emacs-cc-coding-6--slots))))
  (defmacro emacs-cc-coding-6--put (info name value)
    "Set the slot NAME of the detection state INFO to VALUE."
    (list 'aset info (cdr (assq name emacs-cc-coding-6--slots)) value))
  (defmacro emacs-cc-coding-6--add (info name mask)
    "Add MASK to the set in the slot NAME of the detection state INFO."
    (let ((index (cdr (assq name emacs-cc-coding-6--slots))))
      (list 'aset info index (list 'logior (list 'aref info index) mask)))))

(defun emacs-cc-coding-6--category-attrs (category)
  "Return the attributes of the coding system of CATEGORY, or nil."
  (let ((name (aref emacs-cc-coding--category-systems category)))
    (and name (aref (emacs-cc-coding--get-spec name) 0))))

;;;; --- detectors ------------------------------------------------------------

(defun emacs-cc-coding-6--utf-8 (info)
  "detect_coding_utf_8: look for UTF-8 in the source of INFO."
  (let* ((src (emacs-cc-coding-6--get info src))
         (string (emacs-cc-coding-6--get info string))
         (n (length src)) (i (emacs-cc-coding-6--get info head))
         (start i) (bom nil) (wide (vectorp src)) (cut nil) (ok t))
    (emacs-cc-coding-6--add info checked (emacs-cc-coding-6--mask utf-8))
    (cond
     ((/= i 0))
     (wide
      (when (and (= (aref src 0) (- #xFEFF)) (> (string-bytes string) 3))
        (setq bom t i 1)))
     ((and (> n 3) (= (aref src 0) #xEF) (= (aref src 1) #xBB)
           (= (aref src 2) #xBF))
      (setq bom t i 3 wide t)))
    ;; A long text that the native decoder takes needs no loop here.
    (unless (and (stringp src) (> (- n i) 64)
                 (not (string-match-p "[^\0-\x10FFFF]"
                                      (string-as-multibyte src)))
                 (setq i n wide t))
      (while (and ok (< i n))
        (let ((c (aref src i)) (more 0) (k 1))
          (cond ((< c #x80))
                ((< c #xC0) (setq more 5))
                ((< c #xE0) (setq more 1))
                ((< c #xF0) (setq more 2))
                ((< c #xF8) (setq more 3))
                ;; MAX_MULTIBYTE_LEADING_CODE is #xF8.
                (t (setq more 5)))
          (while (and ok (<= k more))
            (cond ((>= (+ i k) n) (setq cut t ok nil))
                  ((or (= k 5) (not (= (logand (aref src (+ i k)) -64) #x80)))
                   (setq ok nil)))
            (setq k (1+ k)))
          (when (> more 0) (setq wide t))
          (setq i (+ i more 1)))))
    (cond
     ((and (not ok) (or (not cut) (emacs-cc-coding-6--get info last)))
      (emacs-cc-coding-6--add info rejected (emacs-cc-coding-6--mask utf-8))
      nil)
     (bom
      (emacs-cc-coding-6--add info found (emacs-cc-coding-6--mask utf-8))
      t)
     (t
      (emacs-cc-coding-6--add info rejected (emacs-cc-coding-6--mask utf-8-sig))
      (when (and wide (< start n))
        (emacs-cc-coding-6--add
         info found (emacs-cc-coding-6--mask utf-8-auto utf-8-nosig)))
      t))))

(defun emacs-cc-coding-6--utf-16 (info)
  "detect_coding_utf_16: look for UTF-16 in the source of INFO."
  (let* ((src (emacs-cc-coding-6--get info src)) (n (length src))
         (first (if (> n 0) (aref src 0) -1))
         (second (if (and (> n 1) (>= first 0)) (aref src 1) -1)))
    (emacs-cc-coding-6--add info checked (emacs-cc-coding-6--mask utf-16))
    (cond
     ((or (and (emacs-cc-coding-6--get info last) (= (logand n 1) 1))
          (and (> n 0) (< second 0)))
      (emacs-cc-coding-6--add info rejected (emacs-cc-coding-6--mask utf-16))
      nil)
     ((= n 0) t)
     ((and (= first #xFF) (= second #xFE))
      (emacs-cc-coding-6--add info found
                              (emacs-cc-coding-6--mask utf-16-le utf-16-auto))
      (emacs-cc-coding-6--add
       info rejected
       (emacs-cc-coding-6--mask utf-16-be utf-16-be-nosig utf-16-le-nosig))
      t)
     ((and (= first #xFE) (= second #xFF))
      (emacs-cc-coding-6--add info found
                              (emacs-cc-coding-6--mask utf-16-be utf-16-auto))
      (emacs-cc-coding-6--add
       info rejected
       (emacs-cc-coding-6--mask utf-16-le utf-16-be-nosig utf-16-le-nosig))
      t)
     (t
      ;; Many different bytes in both the even and the odd places are taken
      ;; for binary data.
      (let ((even (make-vector 256 nil)) (odd (make-vector 256 nil))
            (evens 1) (odds 1) (i 2))
        (aset even first t)
        (aset odd second t)
        (emacs-cc-coding-6--add
         info rejected
         (emacs-cc-coding-6--mask utf-16-auto utf-16-be utf-16-le))
        (while (< i n)
          (setq first (aref src i)
                second (if (and (>= first 0) (< (1+ i) n)) (aref src (1+ i)) -1))
          (cond
           ((< second 0) (setq i n))
           (t
            (unless (aref even first)
              (aset even first t)
              (setq evens (1+ evens))
              (when (>= evens 128)
                (emacs-cc-coding-6--add
                 info rejected (emacs-cc-coding-6--mask utf-16-be-nosig))))
            (unless (aref odd second)
              (aset odd second t)
              (setq odds (1+ odds))
              (when (>= odds 128)
                (emacs-cc-coding-6--add
                 info rejected (emacs-cc-coding-6--mask utf-16-le-nosig))))
            (setq i (if (and (>= evens 128) (>= odds 128)) n (+ i 2))))))
        nil)))))

(defvar emacs-cc-coding-6--mule-widths nil
  "Cons of a charset tick and the vector emacs_mule_bytes.")

(defun emacs-cc-coding-6--mule-widths ()
  "Return the vector of how long the character is that starts with a byte."
  (unless (eq (car emacs-cc-coding-6--mule-widths) emacs-cc-charset--tick)
    (let ((widths (make-vector 256 1)))
      (aset widths #x9A 3) (aset widths #x9B 3)
      (aset widths #x9C 4) (aset widths #x9D 4)
      (dolist (id emacs-cc-charset--mule-list)
        (let* ((cs (emacs-cc-charset--from-id id))
               (lead (emacs-cc-coding-4--cs cs 'mule-id)))
          (when (<= #x80 lead #xFF)
            (aset widths lead (+ (emacs-cc-coding-4--cs cs 'dimension)
                                 (if (< lead #xA0) 1 2))))))
      (setq emacs-cc-coding-6--mule-widths
            (cons emacs-cc-charset--tick widths))))
  (cdr emacs-cc-coding-6--mule-widths))

(defun emacs-cc-coding-6--emacs-mule (info)
  "detect_coding_emacs_mule: look for that code in the source of INFO."
  (let* ((src (emacs-cc-coding-6--get info src)) (n (length src))
         (widths (emacs-cc-coding-6--mule-widths))
         (i (emacs-cc-coding-6--get info head))
         (found 0) (ok t) (cut nil))
    (emacs-cc-coding-6--add info checked (emacs-cc-coding-6--mask emacs-mule))
    (while (and ok (not cut) (< i n))
      (let ((c (aref src i)))
        (setq i (1+ i))
        ;; An old composition: at least four bytes from #xA0 on.
        (while (and ok (not cut) (= c #x80))
          (let ((start i))
            (while (and (< i n) (>= (aref src i) #xA0)) (setq i (1+ i)))
            (cond ((>= i n) (setq cut t))
                  ((< (- i start) 4) (setq ok nil))
                  (t (setq c (aref src i) i (1+ i)
                           found (emacs-cc-coding-6--mask emacs-mule))))))
        (cond
         ((or cut (not ok)))
         ((< c #x80) (when (memq c '(14 15 27)) (setq ok nil)))
         (t
          (let ((more (1- (aref widths c))))
            (while (and ok (not cut) (> more 0))
              (cond ((>= i n) (setq cut t))
                    ((< (aref src i) #xA0) (setq ok nil))
                    (t (setq i (1+ i) more (1- more)))))
            (when (= more 0)
              (setq found (emacs-cc-coding-6--mask emacs-mule))))))))
    (if (and ok (not (and cut (emacs-cc-coding-6--get info last))))
        (progn (emacs-cc-coding-6--add info found found) t)
      (emacs-cc-coding-6--add info rejected
                              (emacs-cc-coding-6--mask emacs-mule))
      nil)))

(defun emacs-cc-coding-6--sjis (info)
  "detect_coding_sjis: look for Shift-JIS in the source of INFO."
  (let* ((src (emacs-cc-coding-6--get info src)) (n (length src))
         (attrs (emacs-cc-coding-6--get info sjis-attrs))
         (max-lead (if (and attrs
                            (> (length (emacs-cc-coding-4--attr
                                        attrs 'charset-list))
                               3))
                       #xFC
                     #xEF))
         (i (emacs-cc-coding-6--get info head)) (found 0) (ok t) (cut nil))
    (emacs-cc-coding-6--add info checked (emacs-cc-coding-6--mask sjis))
    (while (and ok (< i n))
      (let ((c (aref src i)))
        (setq i (1+ i))
        (cond
         ((< c #x80))
         ((or (<= #x81 c #x9F) (<= #xE0 c max-lead))
          (if (>= i n)
              (setq cut t)
            (setq c (aref src i) i (1+ i))
            (if (or (< c #x40) (= c #x7F) (> c #xFC))
                (setq ok nil)
              (setq found (emacs-cc-coding-6--mask sjis)))))
         ((and (>= c #xA0) (< c #xE0))
          (setq found (emacs-cc-coding-6--mask sjis)))
         (t (setq ok nil)))))
    (if (and ok (not (and cut (emacs-cc-coding-6--get info last))))
        (progn (emacs-cc-coding-6--add info found found) t)
      (emacs-cc-coding-6--add info rejected (emacs-cc-coding-6--mask sjis))
      nil)))

(defun emacs-cc-coding-6--big5 (info)
  "detect_coding_big5: look for Big5 in the source of INFO.
As in coding.c a wrong second byte does not reject it."
  (let* ((src (emacs-cc-coding-6--get info src)) (n (length src))
         (i (emacs-cc-coding-6--get info head))
         (found 0) (state 'ok))
    (emacs-cc-coding-6--add info checked (emacs-cc-coding-6--mask big5))
    (while (and (eq state 'ok) (< i n))
      (let ((c (aref src i)))
        (setq i (1+ i))
        (cond
         ((< c #x80))
         ((< c #xA1) (setq state 'bad))
         ((>= i n) (when (emacs-cc-coding-6--get info last) (setq state 'bad)))
         (t
          (setq c (aref src i) i (1+ i))
          (if (or (< c #x40) (<= #x7F c #xA0))
              (setq state 'unknown)
            (setq found (emacs-cc-coding-6--mask big5)))))))
    (cond ((eq state 'ok) (emacs-cc-coding-6--add info found found) t)
          ((eq state 'bad)
           (emacs-cc-coding-6--add info rejected (emacs-cc-coding-6--mask big5))
           nil))))

(defun emacs-cc-coding-6--charset (info)
  "detect_coding_charset: see if the system of that category can be INFO's."
  (let* ((src (emacs-cc-coding-6--get info src)) (n (length src))
         (name (aref emacs-cc-coding--category-systems 14))
         (attrs (emacs-cc-coding-6--category-attrs 14))
         (valids (emacs-cc-coding-4--charset-valids attrs))
         (check-extra (string-match-p "\\`iso-\\(?:8859\\|latin\\)-"
                                      (symbol-name name)))
         (extra (and (vectorp latin-extra-code-table) latin-extra-code-table))
         (i (if (emacs-cc-coding-4--attr attrs 'ascii-compat)
                (emacs-cc-coding-6--get info head)
              0))
         (found 0) (ok t))
    (emacs-cc-coding-6--add info checked (emacs-cc-coding-6--mask charset))
    (while (and ok (< i n))
      (let* ((c (aref src i)) (val (and (>= c 0) (aref valids c))))
        (setq i (1+ i))
        (cond
         ((< c 0))
         ((or (null val)
              (and (<= #x80 c #x9F) check-extra
                   (not (and extra (aref extra c)))))
          (setq ok nil))
         (t
          (when (>= c #x80) (setq found (emacs-cc-coding-6--mask charset)))
          (let ((index 1) (fits nil))
            (dolist (id (if (integerp val) (list val) val))
              (unless (or fits (not ok))
                (let* ((cs (emacs-cc-charset--from-id id))
                       (dim (emacs-cc-coding-4--cs cs 'dimension))
                       (space (emacs-cc-coding-4--cs cs 'code-space))
                       (wrong nil))
                  (while (and ok (not wrong) (< index dim))
                    (if (>= i n)
                        (setq ok nil)
                      (setq c (aref src i) i (1+ i))
                      (if (<= (aref space (* 4 (- dim 1 index)))
                              c
                              (aref space (1+ (* 4 (- dim 1 index)))))
                          (setq index (1+ index))
                        (setq wrong t))))
                  (when (= index dim) (setq fits t)))))
            (unless fits (setq ok nil)))))))
    (if ok
        (progn (emacs-cc-coding-6--add info found found) t)
      (emacs-cc-coding-6--add info rejected (emacs-cc-coding-6--mask charset))
      nil)))

(defun emacs-cc-coding-6--designated (src i)
  "Read the designation whose first byte after ESC is at I of SRC.
Return (ID . NEXT); ID is nil for an invalid one, `eight' if that is for a
byte above 127, and `cut' if SRC ends in it."
  (let* ((n (length src)) (c (aref src i)) (dimension 1) (reg c))
    (setq i (1+ i))
    (when (= c ?$)
      (if (>= i n) (setq reg 'cut)
        (setq dimension 2 reg (aref src i) i (1+ i))))
    (cond
     ((eq reg 'cut) (cons 'cut i))
     ((and (= dimension 2) (<= ?@ reg ?B))
      (cons (aref emacs-cc-charset--iso (emacs-cc-charset--iso-index 2 0 reg))
            i))
     ((not (<= ?\( reg ?/)) (cons (and (>= reg #x80) 'eight) i))
     ((>= i n) (cons 'cut i))
     (t
      (let* ((final (aref src i))
             (id (if (<= ?\s final #x7F)
                     (aref emacs-cc-charset--iso
                           (emacs-cc-charset--iso-index
                            dimension (if (>= reg ?,) 1 0) final))
                   -1)))
        (cons (cond ((>= id 0) id) ((>= final #x80) 'eight)) (1+ i)))))))

(defun emacs-cc-coding-6--iso-2022 (info)
  "detect_coding_iso_2022: look for ISO-2022 in the source of INFO."
  (let* ((src (emacs-cc-coding-6--get info src)) (n (length src))
         (i (emacs-cc-coding-6--get info head))
         (inhibit inhibit-iso-escape-detection)
         (extra (and (vectorp latin-extra-code-table) latin-extra-code-table))
         (attrs (vconcat (mapcar #'emacs-cc-coding-6--category-attrs
                                 '(0 1 2 3 4 5))))
         (flags (vconcat (mapcar (lambda (each)
                                   (if each
                                       (emacs-cc-coding-4--attr each 'iso-flags)
                                     0))
                                 attrs)))
         (safe (vconcat (mapcar (lambda (each)
                                  (and each
                                       (aref (emacs-cc-coding-5--state each) 2)))
                                attrs)))
         (rejected 0) (found 0) (composition -1) (single nil) (done nil))
    (emacs-cc-coding-6--add info checked (emacs-cc-coding-6--mask iso))
    (while (and (not done) (< i n) (/= rejected (emacs-cc-coding-6--mask iso)))
      (let ((c (aref src i)) (extra-check nil))
        (setq i (1+ i))
        (cond
         ((< c 0))
         ((and (< c #x80) (/= c 27) (/= c 14) (/= c 15))
          (when (>= composition 0) (setq composition (1+ composition)))
          (setq single nil))
         ((= c 27)
          (unless inhibit
            (setq single nil)
            (if (>= i n)
                (setq done t)
              (setq c (aref src i))
              (cond
               ((memq c '(?N ?O))
                (setq single t i (1+ i)
                      rejected (logior rejected (emacs-cc-coding-6--mask
                                                 iso-7bit iso-8bit))))
               ((= c ?1)
                (setq i (1+ i))
                (when (<= 0 composition 16)
                  (setq composition -1
                        found (logior found (emacs-cc-coding-6--mask iso)))))
               ((<= ?0 c ?4) (setq i (1+ i) composition 0))
               (t
                (let* ((designated (emacs-cc-coding-6--designated src i))
                       (id (car designated)))
                  (setq i (cdr designated))
                  (cond
                   ((eq id 'cut) (setq done t))
                   ((eq id 'eight)
                    (setq rejected (logior rejected (emacs-cc-coding-6--mask
                                                     iso-7bit iso-7-else))))
                   (id
                    (setq rejected (logior rejected
                                           (emacs-cc-coding-6--mask iso-8bit)))
                    (dolist (category '(0 1 4 5))
                      (let ((registers (aref safe category)))
                        (if (and registers (>= id 0) (aref registers id))
                            (setq found (logior found (ash 1 category)))
                          (setq rejected
                                (logior rejected (ash 1 category)))))))))))))
         )
         ((< c #x80)
          ;; Locking shift.
          (unless inhibit
            (setq single nil
                  rejected (logior rejected (emacs-cc-coding-6--mask
                                             iso-7bit iso-8bit)))))
         ((= c #x9B)
          (setq single nil extra-check t
                rejected (logior rejected (emacs-cc-coding-6--mask
                                           iso-7bit iso-7-else))
                found (logior found (emacs-cc-coding-6--mask iso-8-else))))
         ((or (= c #x8E) (= c #x8F))
          (unless inhibit
            (setq single nil
                  rejected (logior rejected (emacs-cc-coding-6--mask
                                             iso-7bit iso-7-else)))
            (dolist (category '(2 3))
              (when (/= 0 (logand (aref flags category) #x20))
                (setq found (logior found (ash 1 category)) single t)))
            (setq extra-check (not single))))
         (t
          (setq rejected (logior rejected (emacs-cc-coding-6--mask
                                           iso-7bit iso-7-else)))
          (if (< c #xA0)
              (setq extra-check t)
            (setq found (logior found (emacs-cc-coding-6--mask iso-8-1)))
            ;; An even number of such bytes can be two-byte characters.
            (when (and (not single)
                       (= 0 (logand rejected (emacs-cc-coding-6--mask iso-8-2))))
              (let ((width 1))
                (while (and (< i n) (>= (aref src i) #xA0))
                  (setq i (1+ i) width (1+ width)))
                (if (and (= (logand width 1) 1) (< i n))
                    (setq rejected (logior rejected
                                           (emacs-cc-coding-6--mask iso-8-2)))
                  (setq found (logior found (emacs-cc-coding-6--mask iso-8-2))
                        width (/ width 2)))
                (when (>= composition 0)
                  (setq composition (+ composition width))))))))
        (when extra-check
          (if (not (and extra (aref extra c)))
              (setq rejected (emacs-cc-coding-6--mask iso))
            (if (/= 0 (logand (aref flags 2) #x1000))
                (setq found (logior found (emacs-cc-coding-6--mask iso-8-1)))
              (setq rejected (logior rejected
                                     (emacs-cc-coding-6--mask iso-8-1))))
            (setq rejected (logior rejected
                                   (emacs-cc-coding-6--mask iso-8-2)))))))
    (cond
     ((and (not done) (= rejected (emacs-cc-coding-6--mask iso)))
      (emacs-cc-coding-6--add info rejected (emacs-cc-coding-6--mask iso))
      nil)
     (t
      (emacs-cc-coding-6--add info rejected rejected)
      (emacs-cc-coding-6--add info found
                              (- found (logand found rejected)))
      t))))

(defun emacs-cc-coding-6--detector (category info)
  "Run the detector of CATEGORY on INFO."
  (cond ((<= category 5) (emacs-cc-coding-6--iso-2022 info))
        ((<= category 8) (emacs-cc-coding-6--utf-8 info))
        ((<= category 13) (emacs-cc-coding-6--utf-16 info))
        ((= category 14) (emacs-cc-coding-6--charset info))
        ((= category 15) (emacs-cc-coding-6--sjis info))
        ((= category 16) (emacs-cc-coding-6--big5 info))
        ((= category 18) (emacs-cc-coding-6--emacs-mule info))))

;;;; --- asking the detectors ------------------------------------------------

(defun emacs-cc-coding-6--inhibit (flag variable)
  "inhibit_flag: FLAG of a coding system, where 0 asks for VARIABLE."
  (if (eql flag 0) variable flag))

(defun emacs-cc-coding-6--scan (string attrs last)
  "Look at the bytes of STRING as detection with ATTRS starts to.
LAST is nil if more text may follow.  Return the detection state."
  (let* ((src (emacs-cc-coding-5--source string))
         (info (vector 0 0 0 0 src string last nil nil nil))
         (inhibit-null (emacs-cc-coding-6--inhibit
                        (emacs-cc-coding-4--attr attrs 'undecided-null)
                        inhibit-null-byte-detection))
         (inhibit-iso (emacs-cc-coding-6--inhibit
                       (emacs-cc-coding-4--attr attrs 'undecided-iso)
                       inhibit-iso-escape-detection))
         (n (length string)) (i 0) (done nil))
    (while (not done)
      (setq i (string-match-p (if (emacs-cc-coding-6--get info eight)
                                  (if (emacs-cc-coding-6--get info null)
                                      "[^[:ascii:]]"
                                    "[\0\e\016\017]")
                                "[\0\e\016\017]\\|[^[:ascii:]]")
                              string i))
      (if (null i)
          (setq done t)
        (let ((c (aref string i)))
          (cond
           ((>= c #x80)
            (unless (emacs-cc-coding-6--get info eight)
              (emacs-cc-coding-6--put info eight t)
              (emacs-cc-coding-6--put info head i))
            (when (emacs-cc-coding-6--get info null) (setq done t)))
           ((= c 0)
            (unless inhibit-null
              (emacs-cc-coding-6--put info null t)
              (when (emacs-cc-coding-6--get info eight) (setq done t))))
           ((or inhibit-iso (/= 0 (emacs-cc-coding-6--get info checked))))
           (t
            (unless (emacs-cc-coding-6--get info eight)
              (emacs-cc-coding-6--put info head i))
            (when (emacs-cc-coding-6--iso-2022 info)
              (when (= 0 (logand (emacs-cc-coding-6--get info rejected)
                                 (emacs-cc-coding-6--mask iso-7-else)))
                (emacs-cc-coding-6--put info head n))
              (emacs-cc-coding-6--add
               info rejected (- (emacs-cc-coding-6--mask all)
                                (emacs-cc-coding-6--mask iso-escape)))
              (setq done 'iso)))))
        (setq i (1+ i))))
    (unless (or (eq done 'iso) (emacs-cc-coding-6--get info eight))
      (emacs-cc-coding-6--put info head n))
    info))

(defun emacs-cc-coding-6--priorities ()
  "Return the categories to look at, highest priority first.
Like coding.c leave out the last two of the list, whatever they are."
  (butlast emacs-cc-coding--priorities 2))

(defun emacs-cc-coding-6--ask (info attrs highest decoding)
  "Ask the detectors about INFO in the order of the priorities.
ATTRS are those of the undecided coding system.  With non-nil HIGHEST stop at
the first category found, and return it or nil.  Non-nil DECODING says that
this is for decoding."
  (let ((n (length (emacs-cc-coding-6--get info src)))
        (tail (emacs-cc-coding-6--priorities)) (category nil))
    (when (or (emacs-cc-coding-6--get info null)
              (emacs-cc-coding-6--get info eight)
              (< (emacs-cc-coding-6--get info head) n)
              (/= 0 (emacs-cc-coding-6--get info found)))
      (if (= (emacs-cc-coding-6--get info head) n)
          ;; Without a byte above 127 only ISO-2022 is possible.
          (while (and tail (not category))
            (when (/= 0 (logand (emacs-cc-coding-6--get info found)
                                (ash 1 (car tail))))
              (setq category (car tail)))
            (setq tail (cdr tail)))
        (let ((only (cond
                     ((emacs-cc-coding-6--get info null)
                      (emacs-cc-coding-6--mask utf-16))
                     ((and (emacs-cc-coding-4--attr
                            attrs 'undecided-prefer-utf-8)
                           (emacs-cc-coding-6--utf-8 info))
                      (emacs-cc-coding-6--mask utf-8)))))
          (when only
            (setq only (- (emacs-cc-coding-6--mask all) only))
            (emacs-cc-coding-6--add info checked only)
            (emacs-cc-coding-6--add info rejected only)))
        (while (and tail (not category))
          (let* ((this (car tail)) (mask (ash 1 this)))
            (cond
             ((null (aref emacs-cc-coding--category-systems this))
              (emacs-cc-coding-6--add info rejected mask))
             ((>= this 19))
             (t
              (let ((asked (/= 0 (logand (emacs-cc-coding-6--get info checked)
                                         mask))))
                (when decoding
                  (emacs-cc-coding-6--put
                   info sjis-attrs (emacs-cc-coding-6--category-attrs this)))
                (when (and (or asked (emacs-cc-coding-6--detector this info))
                           highest
                           (/= 0 (logand (emacs-cc-coding-6--get info found)
                                         mask)))
                  (setq category this))))))
          (setq tail (cdr tail)))))
    category))

(defun emacs-cc-coding-6--first-possible (info)
  "Return the first category that INFO does not reject, or nil."
  (let ((tail (emacs-cc-coding-6--priorities)) (category nil)
        (rejected (emacs-cc-coding-6--get info rejected)))
    (while (and tail (not category))
      (when (= 0 (logand rejected (ash 1 (car tail))))
        (setq category (car tail)))
      (setq tail (cdr tail)))
    category))

(defun emacs-cc-coding-6--detect-eol (info utf-16)
  "detect_eol: the line-end type of the first three lines of INFO, or nil.
UTF-16 says that a line end is a zero byte and the character; coding.c looks
for that order in little-endian text too."
  (let* ((src (emacs-cc-coding-6--get info src)) (n (length src))
         (i 0) (seen nil) (total 0) (step (if utf-16 2 1)))
    (unless (string-match-p (if utf-16 "\0" "[\n\r]")
                            (emacs-cc-coding-6--get info string))
      (setq i n))
    (while (< (+ i step -1) n)
      (let ((c (aref src (+ i step -1))) (this nil))
        (when (and (or (= c ?\n) (= c ?\r))
                   (or (not utf-16) (= (aref src i) 0)))
          (cond ((= c ?\n) (setq this 'unix))
                ((and (< (+ i step step -1) n)
                      (= (aref src (+ i step step -1)) ?\n)
                      (or (not utf-16) (= (aref src (+ i 2)) 0)))
                 (setq this 'dos i (+ i step)))
                (t (setq this 'mac)))
          (setq total (1+ total))
          (cond ((or (null seen) (eq seen this)) (setq seen this))
                ;; Stray CRs do not count against CR LF.
                ((and (memq seen '(dos mac)) (memq this '(dos mac)))
                 (setq seen 'dos))
                (t (setq seen 'unix total 3)))
          (when (= total 3) (setq i n)))
        (setq i (+ i step))))
    seen))

(defun emacs-cc-coding-6--detect-string (string highest)
  "detect_coding_system: see `detect-coding-string' for STRING and HIGHEST."
  (let* ((attrs (aref (emacs-cc-coding--get-spec 'undecided) 0))
         (info (emacs-cc-coding-6--scan string attrs t))
         (category (emacs-cc-coding-6--ask info attrs highest nil))
         (found (emacs-cc-coding-6--get info found))
         (rejected (emacs-cc-coding-6--get info rejected))
         (null (emacs-cc-coding-6--get info null))
         (systems nil))
    (cond
     ((or null (= (logand rejected (emacs-cc-coding-6--mask any))
                  (emacs-cc-coding-6--mask any)))
      (setq found (emacs-cc-coding-6--mask raw-text)
            systems (list 'no-conversion)))
     ((and (= rejected 0) (= found 0))
      (setq found (emacs-cc-coding-6--mask any) systems (list 'undecided)))
     (highest
      (when (= found 0) (setq category (emacs-cc-coding-6--first-possible info)))
      (when category
        (setq systems (list (aref emacs-cc-coding--category-systems category)))
        ;; The byte order counts for the line ends.
        (when (= category 9)
          (setq category
                (if (/= 0 (logand found (emacs-cc-coding-6--mask utf-16-le)))
                    11
                  10)))
        (setq found (ash 1 category))))
     (t
      (let ((possible 0) (last nil))
        (dolist (this (emacs-cc-coding-6--priorities))
          (let ((mask (ash 1 this))
                (name (aref emacs-cc-coding--category-systems this)))
            (if (/= 0 (logand found mask))
                (push name systems)
              (when (= 0 (logand rejected mask))
                (setq possible (logior possible mask))
                ;; Only the first of these is listed.
                (when (and name (not last)) (setq last name))))))
        (setq systems (nconc (nreverse systems) (and last (list last)))
              found (logior found possible)))))
    (let ((normal (if null 'unix
                    (and (/= 0 (- found
                                  (logand found
                                          (emacs-cc-coding-6--mask utf-16))))
                         (emacs-cc-coding-6--detect-eol info nil))))
          (big (and (/= 0 (logand found (emacs-cc-coding-6--mask
                                         utf-16-be utf-16-be-nosig)))
                    (emacs-cc-coding-6--detect-eol info t)))
          (little (and (/= 0 (logand found (emacs-cc-coding-6--mask
                                            utf-16-le utf-16-le-nosig)))
                       (emacs-cc-coding-6--detect-eol info t))))
      (setq systems
            ;; detect_coding_system reports line ends in any case.
            (let ((inhibit-eol-conversion nil))
             (mapcar (lambda (name)
                      (let ((this (emacs-cc-coding-4--attr
                                   (aref (emacs-cc-coding--get-spec name) 0)
                                   'category)))
                        (emacs-cc-coding-4--eol-name
                         name (cond ((memq this '(10 12)) big)
                                    ((memq this '(11 13)) little)
                                    (t normal)))))
                    systems))))
    (if highest (car systems) systems)))

(defun emacs-cc-coding-6--detect-for-decoding (string coding &optional more)
  "detect_coding: return the coding system to decode STRING with.
CODING is of type `undecided' or finds out about a byte order mark; the
result is CODING if nothing is found.  Non-nil MORE says that STRING may not
be the whole text."
  (let* ((attrs (aref (emacs-cc-coding--get-spec coding) 0))
         (type (emacs-cc-coding-4--attr attrs 'type))
         (systems (emacs-cc-coding-4--attr attrs 'utf-bom))
         (found nil))
    (cond
     ((eq type 'undecided)
      (let* ((info (emacs-cc-coding-6--scan string attrs (not more)))
             (category (emacs-cc-coding-6--ask info attrs t t))
             (mask (emacs-cc-coding-6--get info found))
             (rejected (emacs-cc-coding-6--get info rejected)))
        (when (or (emacs-cc-coding-6--get info null)
                  (emacs-cc-coding-6--get info eight)
                  (< (emacs-cc-coding-6--get info head) (length string))
                  (/= 0 mask))
          (cond
           (category
            (let ((pair (and (memq category '(6 9))
                             (emacs-cc-coding-4--attr
                              (emacs-cc-coding-6--category-attrs category)
                              'utf-bom))))
              (setq found
                    (cond
                     ((not (consp pair))
                      (aref emacs-cc-coding--category-systems category))
                     ((/= 0 (logand mask (emacs-cc-coding-6--mask
                                          utf-8-sig utf-16-le)))
                      (car pair))
                     (t (cdr pair))))))
           ((emacs-cc-coding-6--get info null) (setq found 'no-conversion))
           ((= (logand rejected (emacs-cc-coding-6--mask any))
               (emacs-cc-coding-6--mask any))
            (setq found 'raw-text))
           ((/= rejected 0)
            (setq found
                  (let ((this (emacs-cc-coding-6--first-possible info)))
                    (and this
                         (aref emacs-cc-coding--category-systems this)))))))))
     ((and (eq type 'utf-8) (consp systems))
      (if (not (string-match-p "[^[:ascii:]]" string))
          (setq found (cdr systems))
        (let ((info (vector 0 0 0 0 (emacs-cc-coding-5--source string)
                            string (not more) nil nil nil)))
          (when (emacs-cc-coding-6--utf-8 info)
            (setq found (if (/= 0 (logand (emacs-cc-coding-6--get info found)
                                          (emacs-cc-coding-6--mask utf-8-sig)))
                            (car systems)
                          (cdr systems)))))))
     ((and (eq type 'utf-16) (consp systems) (> (length string) 1)
           (or more (= 0 (logand (length string) 1))))
      (let ((first (aref string 0)) (second (aref string 1)))
        (cond ((and (= first #xFF) (= second #xFE)) (setq found (car systems)))
              ((and (= first #xFE) (= second #xFF))
               (setq found (cdr systems)))))))
    (if found
        ;; A suffix of CODING is kept in any case.
        (let ((inhibit-eol-conversion nil))
          (emacs-cc-coding-4--eol-name found (emacs-cc-coding-4--eol coding)))
      coding)))

(defun detect-coding-string (string &optional highest)
  "Detect coding system of the text in STRING.
Return a list of possible coding systems ordered by priority.
The coding systems to try and their priorities follows what
the function `coding-system-priority-list' (which see) returns.

If only ASCII characters are found (except for such ISO-2022 control
characters as ESC), it returns a list of single element `undecided'
or its subsidiary coding system according to a detected end-of-line
format.

If optional argument HIGHEST is non-nil, return the coding system of
highest priority."
  (unless (stringp string)
    (signal 'wrong-type-argument (list 'stringp string)))
  (emacs-cc-coding-6--detect-string string highest))

(defun detect-coding-region (start end &optional highest)
  "Detect coding system of the text in the region between START and END.
Return a list of possible coding systems ordered by priority.
The coding systems to try and their priorities follows what
the function `coding-system-priority-list' (which see) returns.

If only ASCII characters are found (except for such ISO-2022 control
characters as ESC), it returns a list of single element `undecided'
or its subsidiary coding system according to a detected end-of-line
format.

If optional argument HIGHEST is non-nil, return the coding system of
highest priority."
  (emacs-cc-coding-6--detect-string
   (buffer-substring-no-properties start end) highest))

;;;; --- encodability ---------------------------------------------------------

(defun emacs-cc-coding-6--encoder (attrs)
  "Return what `emacs-cc-coding-6--encodable-p' needs of the coding ATTRS."
  (cons (emacs-cc-coding-5--translation attrs t)
        (emacs-cc-coding-5--state attrs)))

(defun emacs-cc-coding-6--encodable-p (char encoder)
  "char_encodable_p: say if CHAR has a code in the system of ENCODER."
  (dolist (table (car encoder))
    (let ((to (aref table char)))
      (when (characterp to) (setq char to))))
  (emacs-cc-coding-5--lookup char (cdr encoder)))

(defun emacs-cc-coding-6--region (start end)
  "Return (TEXT . POSITION) of the characters that START and END say.
START may be a string.  Return nil if there is nothing but ASCII or bytes."
  (let ((text start) (position 0))
    (unless (stringp start)
      (let ((from (if (markerp start) (+ start 0) start))
            (to (if (markerp end) (+ end 0) end)))
        (unless (integerp from)
          (signal 'wrong-type-argument (list 'integer-or-marker-p from)))
        (unless (integerp to)
          (signal 'wrong-type-argument (list 'integer-or-marker-p to)))
        (unless (<= 1 from to (1+ (buffer-size)))
          (signal 'args-out-of-range (list start end)))
        (setq text (and enable-multibyte-characters
                        (save-restriction
                          (widen)
                          (buffer-substring-no-properties from to)))
              position from)))
    (and text (multibyte-string-p text)
         (/= (length text) (string-bytes text))
         (cons text position))))

(defun check-coding-systems-region (start end coding-system-list)
  "Check if text between START and END is encodable by CODING-SYSTEM-LIST.

START and END are buffer positions specifying the region.
CODING-SYSTEM-LIST is a list of coding systems to check.

If all coding systems in CODING-SYSTEM-LIST can encode the region, the
function returns nil.

If some of the coding systems cannot encode the whole region, value is
an alist, each element of which has the form (CODING-SYSTEM POS1 POS2 ...),
which means that CODING-SYSTEM cannot encode the text at buffer positions
POS1, POS2, ...

START may be a string.  In that case, check if the string is
encodable, and the value contains character indices into the string
instead of buffer positions.  END is ignored in this case.

If the current buffer (or START if it is a string) is unibyte, the value
is nil."
  (let ((region (emacs-cc-coding-6--region start end)) (result nil))
    (when region
      (let ((encoders
             (mapcar (lambda (coding)
                       (let ((spec (emacs-cc-coding--get-spec coding)))
                         ;; coding.c signals the bare name.
                         (unless spec (signal 'coding-system-error coding))
                         (emacs-cc-coding-6--encoder (aref spec 0))))
                     coding-system-list))
            (chars (string-to-list (car region))))
        (dolist (coding coding-system-list)
          (let ((encoder (pop encoders)) (position (cdr region)) (bad nil))
            (dolist (char chars)
              (unless (or (< char #x80)
                          (emacs-cc-coding-6--encodable-p char encoder))
                (push position bad))
              (setq position (1+ position)))
            (when bad (push (cons coding (nreverse bad)) result))))))
    (nreverse result)))

(defvar emacs-cc-coding-6--only nil
  "If non-nil, the only coding systems `find-coding-systems-region-internal' tries.
`emacs-cc-coding-6-select-safe' binds it to the ones whose membership
`select-safe-coding-system' asks about, so no other charset map is read.")

(defun emacs-cc-coding-6-select-safe (safe from to coding file)
  "Call SAFE, `select-safe-coding-system', for FROM, TO, CODING and FILE.
It tries the region against every coding system, which reads every charset
map, but then only looks up its defaults in the answer.  When the default
it takes first can encode the region, nothing else is asked about, and it
is run with just the defaults to try; otherwise it needs the whole list."
  (let ((only (and (eq safe 'select-safe-coding-system)
                   (not select-safe-coding-system-accept-default-p)
                   (emacs-cc-coding-6--defaults from to coding file))))
    (unless (and only
                 (let* ((emacs-cc-coding-6--only only)
                        (codings (find-coding-systems-region-internal from to)))
                   (or (eq codings t) (memq (car only) codings))))
      (setq only nil))
    (let ((emacs-cc-coding-6--only only))
      (funcall safe from to coding nil file))))

(defun emacs-cc-coding-6--defaults (from to coding file)
  "Return the base systems `select-safe-coding-system' may look up, or nil.
The first is one it surely has among its defaults, and before the others.
FROM, TO, CODING and FILE are as for that function."
  (let ((cookie (and (not (stringp from))
                     (not (bound-and-true-p find-file-literally))
                     (save-excursion
                       (save-restriction
                         (widen)
                         (goto-char from)
                         (car (find-auto-coding (or file buffer-file-name "")
                                                (- to from))))))))
    (cond
     ;; It warns and asks about an unknown one, then uses other defaults.
     ((and cookie (not (coding-system-p cookie))) nil)
     ((and cookie (not (memq (coding-system-base cookie) '(nil undecided))))
      ;; The cookie is then the only default.
      (list (if (eq (coding-system-base cookie) 'no-conversion-multibyte)
                'no-conversion
              (coding-system-base cookie))))
     (t
      (let ((bases nil) (preferred (coding-system-priority-list t)))
        (dolist (system (list coding buffer-file-coding-system
                              (default-value 'buffer-file-coding-system)
                              preferred))
          (when (and system (coding-system-p system))
            (let ((base (coding-system-base system)))
              (unless (or (eq base 'undecided) (memq base bases))
                (push base bases)))))
        (nreverse bases))))))

(defun find-coding-systems-region-internal (start end &optional exclude)
  "Internal use only."
  (let ((region (emacs-cc-coding-6--region start end)) (chars nil) (safe nil))
    (if (null region)
        t
      (let ((seen (make-hash-table :test 'eql)))
        (dolist (char (string-to-list (car region)))
          (unless (or (< char #x80) (gethash char seen))
            (puthash char t seen)
            (push char chars))))
      (dolist (coding (or emacs-cc-coding-6--only coding-system-list))
        (unless (memq coding exclude)
          (let ((attrs (aref (emacs-cc-coding--get-spec coding) 0)))
            (when (eq coding (emacs-cc-coding-4--attr attrs 'base-name))
              (let ((encoder (emacs-cc-coding-6--encoder attrs)) (tail chars))
                (while (and tail (emacs-cc-coding-6--encodable-p
                                  (car tail) encoder))
                  (setq tail (cdr tail)))
                (unless tail (push coding safe)))))))
      (nconc (nreverse safe) (list 'raw-text 'no-conversion)))))

(defun unencodable-char-position (start end coding-system
                                        &optional count string)
  "Return position of first un-encodable character in a region.
START and END specify the region and CODING-SYSTEM specifies the
encoding to check.  Return nil if CODING-SYSTEM does encode the region.

If optional 4th argument COUNT is non-nil, it specifies at most how
many un-encodable characters to search.  In this case, the value is a
list of positions.

If optional 5th argument STRING is non-nil, it is a string to search
for un-encodable characters.  In that case, START and END are indexes
to the string and treated as in `substring'."
  (let* ((attrs (aref (emacs-cc-coding--get-spec
                       (or (check-coding-system coding-system) 'undecided))
                      0))
         (ascii (emacs-cc-coding-4--attr attrs 'ascii-compat)))
    (unless (eq (emacs-cc-coding-4--attr attrs 'type) 'raw-text)
      (when (and string (not (stringp string)))
        (signal 'wrong-type-argument (list 'stringp string)))
      (let* ((text (if string (substring-no-properties string start end)
                     (buffer-substring-no-properties start end)))
             (from (cond (string (cond ((null start) 0)
                                       ((< start 0) (+ (length string) start))
                                       (t start)))
                         (t (min (if (markerp start) (marker-position start)
                                   start)
                                 (if (markerp end) (marker-position end)
                                   end)))))
             (n (or count 1)) (positions nil) (encoder nil) (i 0)
             (size (length text)))
        (when (and (or string enable-multibyte-characters)
                   (multibyte-string-p text)
                   (not (and ascii (= size (string-bytes text)))))
          (unless (natnump n)
            (signal 'wrong-type-argument (list 'wholenump n)))
          (setq encoder (emacs-cc-coding-6--encoder attrs))
          (while (< i size)
            (let ((char (aref text i)))
              (unless (or (and ascii (< char #x80))
                          (emacs-cc-coding-6--encodable-p char encoder))
                (push (+ from i) positions)
                (setq n (1- n))
                (when (= n 0) (setq i size))))
            (setq i (1+ i))))
        (if count (nreverse positions) (car positions))))))

(provide 'emacs-cc-coding-6)
;;; emacs-cc-coding-6.el ends here
