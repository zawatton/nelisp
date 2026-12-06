;;; emacs-cc-coding-4.el --- coding.c charset-type converters -*- lexical-binding: t; -*-

;; Port of GNU Emacs 31.1 src/coding.c for coding systems of type
;; `charset' (iso-8859-N, windows-125x, koi8, ...): the `charset-valids'
;; dispatch vector Fdefine_coding_system_internal builds, decode_coding_charset
;; with its charset annotations (produce_charset: the `charset' text
;; property), encode_coding_charset, and the EOL handling of
;; decode_coding / encode_coding for these systems.  The registry is
;; emacs-cc-coding-1.el; the charsets are emacs-cc-charset-*.el.

;;; Code:

(defvar emacs-cc-charset--id-ascii)
(defvar emacs-cc-charset--slots)
(defvar emacs-cc-coding--hash)
(defvar emacs-cc-coding--attr-slots)
(defvar inhibit-eol-conversion)
(declare-function emacs-cc-charset--from-id "emacs-cc-charset-1")
(declare-function emacs-cc-charset--decode "emacs-cc-charset-1")
(declare-function emacs-cc-charset--encode "emacs-cc-charset-1")
(declare-function emacs-cc-charset--name "emacs-cc-charset-1")
(declare-function emacs-cc-charset--char-charset "emacs-cc-charset-3")

;; Function forms of the struct accessor macros of emacs-cc-charset-1.el and
;; emacs-cc-coding-1.el, so this file compiles without loading them.
(defun emacs-cc-coding-4--attr (attrs slot)
  (aref attrs (cdr (assq slot emacs-cc-coding--attr-slots))))
(defun emacs-cc-coding-4--cs (cs slot)
  (aref cs (cdr (assq slot emacs-cc-charset--slots))))

(defvar emacs-cc-coding-4--valids (make-hash-table :test 'eq)
  "Coding attribute vector -> its 256-entry `charset-valids' vector.")

(defun emacs-cc-coding-4--attrs (coding)
  "Return the registered attribute vector of CODING, or nil."
  (and (symbolp coding) coding
       (boundp 'emacs-cc-coding--hash)
       (let ((spec (gethash coding emacs-cc-coding--hash)))
         (and spec
              (let ((attrs (aref spec 0)))
                attrs)))))

(defun emacs-cc-coding-4--dim (id)
  (emacs-cc-coding-4--cs (emacs-cc-charset--from-id id) 'dimension))

(defun emacs-cc-coding-4--charset-valids (attrs)
  "coding.c Fdefine_coding_system_internal: the `charset-valids' vector.
Element N is nil (byte N cannot start a character), a charset ID, or a
list of IDs sorted by dimension (smaller first)."
  (or (gethash attrs emacs-cc-coding-4--valids)
      (let ((val (make-vector 256 nil)))
        (dolist (id (emacs-cc-coding-4--attr attrs 'charset-list))
          (let* ((cs (emacs-cc-charset--from-id id))
                 (dim (emacs-cc-coding-4--cs cs 'dimension))
                 (sp (emacs-cc-coding-4--cs cs 'code-space))
                 (idx (* (1- dim) 4))
                 (i (aref sp idx)))
            (while (<= i (aref sp (1+ idx)))
              (let ((tmp (aref val i)))
                (setq tmp
                      (cond
                       ((null tmp) id)
                       ((integerp tmp)
                        (if (< dim (emacs-cc-coding-4--dim tmp))
                            (list id tmp)
                          (list tmp id)))
                       (t
                        (let ((tail tmp))
                          (while (and tail (>= dim (emacs-cc-coding-4--dim (car tail))))
                            (setq tail (cdr tail)))
                          (if (null tail)
                              (nconc tmp (list id))
                            (setcdr tail (cons (car tail) (cdr tail)))
                            (setcar tail id)
                            tmp)))))
                (aset val i tmp))
              (setq i (1+ i)))))
        (puthash attrs val emacs-cc-coding-4--valids))))

(defun emacs-cc-coding-4--eol (coding)
  "Return the requested EOL type, or nil for detection."
  (let ((eol (coding-system-eol-type coding)))
    (cond ((or inhibit-eol-conversion (eq eol 0)) 'unix)
          ((eq eol 1) 'dos)
          ((eq eol 2) 'mac))))

(defun emacs-cc-coding-4--detect-eol (chars)
  "Detect EOL in decoded CHARS as coding.c decode_eol does."
  (let ((eol nil))
    (while (and chars (not (eq eol 'unix)))
      (cond ((= (car chars) ?\n) (setq eol 'unix))
            ((= (car chars) ?\r)
             (if (eq (cadr chars) ?\n)
                 (setq eol 'dos chars (cdr chars))
               (unless eol (setq eol 'mac)))))
      (setq chars (cdr chars)))
    eol))

(defun emacs-cc-coding-4--decode-bytes (bytes attrs dos)
  "decode_coding_charset over the unibyte string BYTES.
Return (CHARS . RUNS): the decoded characters and the charset runs
\\((FROM TO . CHARSET-ID) ...) produce_charset turns into properties.
DOS enables the decoder's lookahead after a source CR byte."
  (let* ((valids (emacs-cc-coding-4--charset-valids attrs))
         (n (length bytes)) (i 0) (pending nil) (chars nil) (runs nil)
         (offset 0) (last-id emacs-cc-charset--id-ascii) (last-offset 0)
         (big5 (eq (emacs-cc-coding-4--attr attrs 'type) 'big5)))
    (while (or pending (< i n))
      (let* ((start i)
             (b (or pending (prog1 (aref bytes i) (setq i (1+ i)))))
             (val (aref valids b)) (c -1) (charset nil) (len 1)
             (trailing-cr nil))
        (cond
         (pending (setq pending nil))
         ((and dos (= b ?\r))
          (if (= i n)
              ;; The final CR is flushed as raw text after the annotation.
              (setq val nil trailing-cr t)
            (setq pending (aref bytes i) i (1+ i)))))
        (dolist (id (if (integerp val) (list val) val))
          (when (< c 0)
            (let* ((cs (emacs-cc-charset--from-id id))
                   (dim (emacs-cc-coding-4--cs cs 'dimension)))
              (when (and (<= (+ i (1- dim)) n)
                         (or (not big5) (= dim 1)
                             (let ((trail (aref bytes i)))
                               (or (<= #x40 trail #x7e) (<= #xa1 trail #xfe)))))
                (let ((code b) (k 0))
                  (while (< k (1- dim))
                    (setq code (logior (ash code 8) (aref bytes (+ i k))) k (1+ k)))
                  (setq c (emacs-cc-charset--decode cs code))
                  (when (>= c 0) (setq charset cs len dim)))))))
        (cond
         ((>= c 0)
          (let ((id (emacs-cc-coding-4--cs charset 'id)))
            (when (and (/= id emacs-cc-charset--id-ascii) (/= last-id id))
              (unless (= last-id emacs-cc-charset--id-ascii)
                (push (cons last-offset (cons offset last-id)) runs))
              (setq last-id id last-offset offset)))
          (push c chars)
          (setq i (+ i (1- len)) offset (1+ offset)))
         ((< start n)
          ;; invalid_code rewinds the source cursor and reads a raw byte.
          (setq b (aref bytes start) i (1+ start))
          (push (if (< b 128) b (+ b #x3FFF00)) chars)
          (unless trailing-cr (setq offset (1+ offset)))))))
    (unless (= last-id emacs-cc-charset--id-ascii)
      (push (cons last-offset (cons offset last-id)) runs))
    (cons (nreverse chars) (nreverse runs))))

(defun emacs-cc-coding-4--ascii-p (bytes)
  "Return non-nil when the unibyte string BYTES has no byte above 127."
  (let ((i 0) (n (length bytes)) (ok t))
    (while (and ok (< i n))
      (when (> (aref bytes i) 127) (setq ok nil))
      (setq i (1+ i)))
    ok))

(defconst emacs-cc-coding-4--iso-designations
  '((japanese-jisx0208 . "\e$B") (japanese-jisx0208-1978 . "\e$@")
    (japanese-jisx0212 . "\e$(D") (chinese-gb2312 . "\e$A")
    (korean-ksc5601 . "\e$(C") (latin-jisx0201 . "\e(J")
    (katakana-jisx0201 . "\e(I") (japanese-jisx0213-1 . "\e$(O")
    (japanese-jisx0213-2 . "\e$(P") (japanese-jisx0213.2004-1 . "\e$(Q")
    (latin-iso8859-1 . "\e.A") (greek-iso8859-7 . "\e.F")
    (latin-iso8859-1 . "\e,A") (greek-iso8859-7 . "\e,F")
    (ascii . "\e(B")))

(defun emacs-cc-coding-4--legacy-family (base)
  (cond ((memq base '(iso-2022-7bit iso-2022-7bit-ss2 iso-2022-jp iso-2022-jp-2)) 'iso)
        ((memq base '(euc-jis-2004 japanese-iso-8bit korean-iso-8bit chinese-iso-8bit)) 'euc)
        ((eq base 'japanese-shift-jis) 'sjis)))

(defun emacs-cc-coding-4--legacy-decode (bytes attrs family)
  "Return decoded characters and charset runs for the ISO and JIS families."
  (let ((size (length bytes)) (i 0) (offset 0) chars runs
        (g0 'ascii) g2 last from
        (initial (emacs-cc-coding-4--attr attrs 'iso-initial)))
    (while (< i size)
      (let* ((b (aref bytes i))
             (next (and (< (1+ i) size) (aref bytes (1+ i))))
             (count 1) (code b) (charset nil) (designation nil)
             (emit t))
        (cond
         ((eq family 'iso)
          (cond
           ((= b 27)
            (setq designation
                  (seq-find (lambda (entry)
                              (let ((end (+ i (length (cdr entry)))))
                                (and (<= end size)
                                     (equal (substring bytes i end) (cdr entry)))))
                            emacs-cc-coding-4--iso-designations))
            (cond
             (designation
              (let ((escape (cdr designation)))
                (setq count (length escape) emit nil)
                (if (= (aref escape 1) ?.)
                    (setq g2 (car designation))
                  (setq g0 (car designation)))))
             ((and g2 (eq next ?N) (< (+ i 2) size))
              (setq charset g2 count 3 code (aref bytes (+ i 2))))))
           ((and (memq g0 '(latin-iso8859-1 greek-iso8859-7)) (<= #x20 b #x7f))
            (setq charset g0))
           ((and (memq g0 '(latin-jisx0201 katakana-jisx0201)) (<= #x21 b #x7e))
            (setq charset g0))
           ((and (not (memq g0 '(ascii latin-jisx0201 katakana-jisx0201
                                      latin-iso8859-1 greek-iso8859-7)))
                 (<= #x21 b #x7e) next (<= #x21 next #x7e))
            (setq charset g0 count 2 code (+ (ash b 8) next)))))
         ((eq family 'euc)
          (when (>= b #x80)
            (let* ((reg (cond ((= b #x8e) 2) ((= b #x8f) 3) (t 1)))
                   (id (aref initial reg))
                   (start (if (= reg 1) i (1+ i))))
              (when (and (>= id 0) (< start size))
                (let* ((cs (emacs-cc-charset--from-id id))
                       (dim (emacs-cc-coding-4--cs cs 'dimension))
                       (first (aref bytes start)))
                  (cond
                   ((and (= dim 1) (<= #xa1 first #xdf))
                    (setq charset (emacs-cc-charset--name cs)
                          code (logand first #x7f) count (+ (- start i) 1)))
                   ((and (= dim 2) (< (1+ start) size)
                         (<= #xa1 first #xfe)
                         (<= #xa1 (aref bytes (1+ start)) #xfe))
                    (setq charset (emacs-cc-charset--name cs)
                          code (+ (ash (logand first #x7f) 8)
                                  (logand (aref bytes (1+ start)) #x7f))
                          count (+ (- start i) 2)))))))))
         ((<= #xa1 b #xdf)
          (setq charset 'katakana-jisx0201 code (- b #x80)))
         ((and (or (<= #x81 b #x9f) (<= #xe0 b #xef))
               next (<= #x40 next #xfc) (/= next #x7f))
          (let ((row (+ #x21 (* 2 (- b (if (< b #xa0) #x81 #xc1))))))
            (setq charset 'japanese-jisx0208 count 2
                  code (if (>= next #x9f)
                           (+ (ash (1+ row) 8) (- next #x7e))
                         (+ (ash row 8) (- next (if (< next #x7f) #x1f #x20))))))))
        (when emit
          (let ((ch (and charset (decode-char charset code))))
            (when (and ch (not (memq charset (list 'ascii last))))
              (when last (push (list from offset last) runs))
              (setq last charset from offset))
            (unless ch (setq count 1))
            (push (or ch (if (< b 128) b (+ b #x3fff00))) chars)
            (setq offset (1+ offset))))
        (setq i (+ i count))))
    (when last (push (list from offset last) runs))
    (cons (nreverse chars) (nreverse runs))))

(defun emacs-cc-coding-4--legacy-encode (text attrs family)
  "Encode TEXT using the charsets configured for the legacy FAMILY."
  (let* ((initial (emacs-cc-coding-4--attr attrs 'iso-initial))
         (ids (if (eq family 'euc) (cdr (append initial nil))
                (emacs-cc-coding-4--attr attrs 'charset-list)))
         (charsets (mapcar (lambda (id)
                             (and (>= id 0)
                                  (emacs-cc-charset--from-id id)))
                           ids))
         (jp2 (eq (emacs-cc-coding-4--attr attrs 'base-name) 'iso-2022-jp-2))
         (g0 'ascii) g2 out)
    (dolist (ch (string-to-list text))
      (let ((rest charsets) (reg 1) code cs)
        (when (<= 128 ch #x3fff7f)
          (while (and rest (not code))
            (setq cs (pop rest)
                  code (and cs
                            (or (not (eq family 'iso))
                                (assq (emacs-cc-charset--name cs)
                                      emacs-cc-coding-4--iso-designations))
                            (encode-char ch (emacs-cc-charset--name cs))))
            (unless code (setq reg (1+ reg)))))
        (cond
         ((and code (eq family 'euc))
          (when (> reg 1) (push (+ #x8c reg) out))
          (when (= (emacs-cc-coding-4--cs cs 'dimension) 2)
            (push (logior #x80 (ash code -8)) out))
          (push (logior #x80 (logand code #x7f)) out))
         ((and code (eq family 'sjis))
          (if (= (emacs-cc-coding-4--cs cs 'dimension) 1)
              (push (logior #x80 code) out)
            (let* ((row (- (ash code -8) #x21))
                   (col (logand code #xff))
                   (lead (+ #x81 (ash row -1))))
              (push (if (> lead #x9f) (+ lead #x40) lead) out)
              (push (if (= (logand row 1) 1) (+ col #x7e)
                      (+ col (if (< col #x60) #x1f #x20))) out))))
         ((eq family 'iso)
          (let* ((name (if code (emacs-cc-charset--name cs) 'ascii))
                 (escape (cdr (assq name emacs-cc-coding-4--iso-designations))))
            (when (and jp2 (memq name '(latin-iso8859-1 greek-iso8859-7)))
              (setq escape (string 27 ?, (aref escape 2))))
            (if (and (not jp2) (memq name '(latin-iso8859-1 greek-iso8859-7)))
                (progn
                  (unless (eq name g2)
                    (dolist (byte (string-to-list escape)) (push byte out))
                    (setq g2 name))
                  (push 27 out) (push ?N out) (push (logand code #x7f) out))
              (unless (eq name g0)
                (dolist (byte (string-to-list escape)) (push byte out))
                (setq g0 name))
              (when (and code (> code 255)) (push (ash code -8) out))
              (push (if code (logand code #xff)
                      (cond ((< ch 128) ch) ((>= ch #x3fff80) (- ch #x3fff00))
                            (t 32))) out))
            (when (= ch ?\n) (setq g2 nil))))
         (t (push (cond ((< ch 128) ch) ((>= ch #x3fff80) (- ch #x3fff00))
                        (t 32)) out)))))
    (unless (eq g0 'ascii)
      (push 27 out) (push ?\( out) (push ?B out))
    (apply #'unibyte-string (nreverse out))))

(defun emacs-cc-coding-4--utf16-unit (bytes pos little)
  (let ((a (aref bytes pos)) (b (aref bytes (1+ pos))))
    (if little (+ a (ash b 8)) (+ (ash a 8) b))))

(defun emacs-cc-coding-4--decode-utf16 (bytes start little)
  (let ((size (length bytes)) surrogate chars)
    (while (< (1+ start) size)
      (let ((unit (emacs-cc-coding-4--utf16-unit bytes start little)))
        (cond
         ((and surrogate (<= #xdc00 unit #xdfff))
          (push (+ #x10000 (ash (- surrogate #xd800) 10) (- unit #xdc00)) chars)
          (setq surrogate nil))
         (t
          (when surrogate
            (let ((hi (ash surrogate -8)) (lo (logand surrogate #xff)))
              (push (if little lo hi) chars)
              (push (if little hi lo) chars)))
          (if (<= #xd800 unit #xdbff)
              (setq surrogate unit)
            (push unit chars)))))
      (setq start (+ start 2)))
    (when (< start size)
      (let ((b (aref bytes start)))
        (push (if (< b 128) b (+ #x3fff00 b)) chars)))
    (string-to-multibyte (apply #'string (nreverse chars)))))

(defun emacs-cc-coding-4--encode-utf16 (text little bom)
  (let ((units (and bom (list #xfeff))) bytes)
    (dolist (ch (string-to-list text))
      (cond ((<= ch #xffff) (push ch units))
            ((<= ch #x10ffff)
             (let ((extra (- ch #x10000)))
               (push (+ #xd800 (ash extra -10)) units)
               (push (+ #xdc00 (logand extra #x3ff)) units)))
            (t (push 32 units))))
    (dolist (unit units)
      (let ((lo (logand unit #xff)) (hi (ash unit -8)))
        (push (if little hi lo) bytes)
        (push (if little lo hi) bytes)))
    (apply #'unibyte-string bytes)))

(defun emacs-cc-coding-4--decode (string coding attrs nocopy buffer)
  "Decode STRING with charset-type CODING and return (TEXT . EOL-USED)."
  (let* ((bytes (if (multibyte-string-p string)
                    (encode-coding-string string 'raw-text)
                  string))
         (fixed-eol (emacs-cc-coding-4--eol coding)))
    (if (and (not buffer)
             (emacs-cc-coding-4--attr attrs 'ascii-compat)
             (emacs-cc-coding-4--ascii-p bytes)
             (or (eq fixed-eol 'unix) (not (string-match-p "\r" bytes))))
        ;; code_convert_string's ASCII identity path bypasses annotations
        ;; and EOL detection.
        (cons (if nocopy string (string-to-multibyte bytes)) nil)
      (let* ((family (emacs-cc-coding-4--legacy-family
                      (emacs-cc-coding-4--attr attrs 'base-name)))
             (res (if family
                      (emacs-cc-coding-4--legacy-decode bytes attrs family)
                    (emacs-cc-coding-4--decode-bytes bytes attrs (eq fixed-eol 'dos))))
             (chars (car res))
             (runs (cdr res))
             (eol (or fixed-eol (emacs-cc-coding-4--detect-eol chars)))
             (text nil)
             (removed nil))
        ;; decode_eol edits the annotated output.  Track the removed CR
        ;; positions so annotation boundaries follow the surviving chars.
        (cond
         ((eq eol 'mac)
          (setq chars (mapcar (lambda (c) (if (= c ?\r) ?\n c)) chars)))
         ((eq eol 'dos)
          (let ((i 0) (out nil))
            (while chars
              (if (and (= (car chars) ?\r) (eq (cadr chars) ?\n))
                  (push i removed)
                (push (car chars) out))
              (setq i (1+ i) chars (cdr chars)))
            (setq chars (nreverse out) removed (nreverse removed)))))
        (setq text (string-to-multibyte (apply #'string chars)))
        (let ((shift 0))
          (dolist (run runs)
            (let ((from (car run)) (to (cadr run)))
              (while (and removed (< (car removed) from))
                (setq removed (cdr removed) shift (1+ shift)))
              (setq from (- from shift))
              (while (and removed (< (car removed) to))
                (setq removed (cdr removed) shift (1+ shift)))
              (put-text-property from (- to shift) 'charset
                                 (if family (nth 2 run)
                                   (emacs-cc-charset--name
                                    (emacs-cc-charset--from-id (cddr run))))
                                 text))))
        (cons text eol)))))

(defun emacs-cc-coding-4--encode (string coding attrs)
  "encode_coding_charset: encode STRING with charset-type CODING."
  (let* ((eol (emacs-cc-coding-4--eol coding))
         (text (cond ((eq eol 'dos) (replace-regexp-in-string "\n" "\r\n" string t t))
                     ((eq eol 'mac) (replace-regexp-in-string "\n" "\r" string t t))
                     (t string)))
         (ascii-compat (emacs-cc-coding-4--attr attrs 'ascii-compat))
         (clist (emacs-cc-coding-4--attr attrs 'charset-list))
         (default (emacs-cc-coding-4--attr attrs 'default-char))
         (out nil))
    (dolist (c (string-to-list (string-to-multibyte text)))
      (cond
       ((and ascii-compat (< c 128)) (push c out))
       ((>= c #x3FFF80) (push (- c #x3FFF00) out))
       (t
        (let ((cs (emacs-cc-charset--char-charset c clist)))
          (if (null cs)
              (push default out)
            (let ((code (emacs-cc-charset--encode cs c))
                  (dim (emacs-cc-coding-4--cs cs 'dimension)))
              (while (> dim 0)
                (setq dim (1- dim))
                (push (logand (ash code (- (* 8 dim))) 255) out))))))))
    (apply #'unibyte-string (nreverse out))))

(defun emacs-cc-coding-4--eol-name (coding eol)
  "CODING's subsidiary for EOL, as `last-coding-system-used' reports it."
  (let ((type (coding-system-eol-type coding)))
    (if (and eol (vectorp type))
        (aref type (cond ((eq eol 'dos) 1) ((eq eol 'mac) 2) (t 0)))
      coding)))

(defun emacs-cc-coding-4--raw (text)
  "Return the external bytes of TEXT, collapsing eight-bit characters."
  (string-as-unibyte text))

(defun emacs-cc-coding-4--decode-unicode (string coding attrs buffer)
  "Return (TEXT . USED-CODING) for UTF or raw-text decoding."
  (let* ((bytes (emacs-cc-coding-4--raw string))
         (type (emacs-cc-coding-4--attr attrs 'type))
         (bom (emacs-cc-coding-4--attr attrs 'utf-bom))
         (little (eq (emacs-cc-coding-4--attr attrs 'utf-16-endian) 'little))
         (start 0)
         (actual coding)
         (fixed (emacs-cc-coding-4--eol coding))
         (text
          (cond
           ((eq type 'raw-text) bytes)
           ((eq type 'utf-16)
            (when (and bom (>= (length bytes) 2))
              (let ((signature (emacs-cc-coding-4--utf16-unit bytes 0 nil)))
                (when (or (and (= signature #xfffe) (or little (consp bom)))
                          (and (= signature #xfeff) (or (not little) (consp bom))))
                  (setq start 2 little (= signature #xfffe))
                  (when (consp bom) (setq actual (if little (car bom) (cdr bom)))))))
            (emacs-cc-coding-4--decode-utf16 bytes start little))
           (t
            (let ((signature (and bom
                                  (string-prefix-p (unibyte-string #xef #xbb #xbf) bytes))))
              (when (consp bom) (setq actual (if signature (car bom) (cdr bom))))
              (string-as-multibyte (if signature (substring bytes 3) bytes))))))
         (eol (or fixed (emacs-cc-coding--eol-in-string text))))
    (let ((ascii-shortcut
           (and (not buffer) (not bom) (not (eq type 'utf-16))
                (or (eq fixed 'unix) (not (string-search (unibyte-string 13) bytes)))
                (emacs-cc-coding-4--ascii-p bytes))))
      (setq text (emacs-cc-coding-3--eol-decode text eol))
      (when (eq type 'raw-text)
        (setq text (if ascii-shortcut (string-to-multibyte text)
                     (string-as-unibyte text))))
      (cons text (emacs-cc-coding-4--eol-name actual (unless ascii-shortcut eol))))))

(defun emacs-cc-coding-4--encode-by-type (string coding attrs type family)
  "Encode STRING using the registered converter for TYPE or FAMILY."
  (let* ((text (emacs-cc-coding-3--eol-encode string (emacs-cc-coding-4--eol coding)))
         (bom (emacs-cc-coding-4--attr attrs 'utf-bom)))
    (cond
     (family (emacs-cc-coding-4--legacy-encode (string-to-multibyte text) attrs family))
     ((eq type 'utf-16)
      (emacs-cc-coding-4--encode-utf16
       (string-to-multibyte text)
       (eq (emacs-cc-coding-4--attr attrs 'utf-16-endian) 'little) bom))
     ((and (eq type 'utf-8) (eq bom t))
      (concat (unibyte-string #xef #xbb #xbf) (emacs-cc-coding-4--raw text)))
     (t (emacs-cc-coding-4--raw text)))))

(defun emacs-cc-coding-4--result (text buffer)
  (if (not buffer)
      text
    (with-current-buffer buffer
      (save-excursion (insert text)))
    (length text)))

(when (and (fboundp 'nelisp--repr) (fboundp 'decode-coding-string))
  (unless (fboundp 'emacs-cc-coding-4--decode-next)
    (defalias 'emacs-cc-coding-4--decode-next
      (symbol-function 'decode-coding-string))
    (defalias 'emacs-cc-coding-4--encode-next
      (symbol-function 'encode-coding-string)))
  (defun emacs-cc-coding-4--decode-coding-string (string coding-system &rest rest)
    "Decode STRING using registered coding-system converters."
    (let* ((attrs (and (stringp string) (emacs-cc-coding-4--attrs coding-system)))
           (type (and attrs (emacs-cc-coding-4--attr attrs 'type)))
           (buffer (nth 1 rest)))
      (cond
       ((or (memq type '(charset big5))
            (and attrs (emacs-cc-coding-4--legacy-family
                        (emacs-cc-coding-4--attr attrs 'base-name))))
        (let ((res (emacs-cc-coding-4--decode string coding-system attrs (car rest) buffer)))
          (setq last-coding-system-used
                (emacs-cc-coding-4--eol-name coding-system (cdr res)))
          (emacs-cc-coding-4--result (car res) buffer)))
       ((memq type '(utf-8 utf-16 raw-text))
        (let ((res (emacs-cc-coding-4--decode-unicode string coding-system attrs buffer)))
          (setq last-coding-system-used (cdr res))
          (emacs-cc-coding-4--result (car res) buffer)))
       ((eq type 'undecided)
        (let ((detected (emacs-cc-coding--detect-bytes (string-as-unibyte string))))
          (when (eq detected 'undecided) (setq detected 'utf-8))
          (apply #'decode-coding-string string
                 (emacs-cc-coding-4--eol-name detected (emacs-cc-coding-4--eol coding-system))
                 rest)))
       (t (apply #'emacs-cc-coding-4--decode-next string coding-system rest)))))
  (defun emacs-cc-coding-4--encode-coding-string (string coding-system &rest rest)
    "Encode STRING using registered coding-system converters."
    (let* ((attrs (and (stringp string) (emacs-cc-coding-4--attrs coding-system)))
           (type (and attrs (emacs-cc-coding-4--attr attrs 'type)))
           (family (and attrs (emacs-cc-coding-4--legacy-family
                               (emacs-cc-coding-4--attr attrs 'base-name))))
           (buffer (nth 1 rest))
           (bytes
            (cond
             ((memq type '(charset big5)) (emacs-cc-coding-4--encode string coding-system attrs))
             ((or family (memq type '(utf-8 utf-16 raw-text)))
              (emacs-cc-coding-4--encode-by-type string coding-system attrs type family)))))
      (if bytes
          (progn
            (setq last-coding-system-used coding-system)
            (emacs-cc-coding-4--result bytes buffer))
        (apply #'emacs-cc-coding-4--encode-next string coding-system rest))))
  ;; emacs-stub.el's Latin-1 shortcut advises both names for a reader without
  ;; charset-type systems.  A `defalias' keeps that advice, which would then
  ;; answer Latin-1 itself, without `last-coding-system-used' or the
  ;; `charset' property.  This file decodes Latin-1 the coding.c way.
  (when (fboundp 'emacs-stub--decode-latin-1)
    (advice-remove 'decode-coding-string #'emacs-stub--decode-latin-1))
  (when (fboundp 'emacs-stub--encode-latin-1)
    (advice-remove 'encode-coding-string #'emacs-stub--encode-latin-1))
  (defalias 'decode-coding-string #'emacs-cc-coding-4--decode-coding-string)
  (defalias 'encode-coding-string #'emacs-cc-coding-4--encode-coding-string))

(provide 'emacs-cc-coding-4)
;;; emacs-cc-coding-4.el ends here
