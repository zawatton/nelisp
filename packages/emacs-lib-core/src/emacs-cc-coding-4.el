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
(defvar emacs-cc-charset--mule-list)
(defvar emacs-cc-charset--tick)
(defvar emacs-cc-charset--mule)
(defvar emacs-cc-charset--id-eight-bit)
(defvar emacs-cc-charset--slots)
(defvar emacs-cc-coding--hash)
(defvar emacs-cc-coding--tick)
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
  "Return the attribute vector of CODING if this file handles its conversion."
  (and (symbolp coding) coding
       (boundp 'emacs-cc-coding--hash)
       (let ((spec (gethash coding emacs-cc-coding--hash)))
         (and spec
              (let ((attrs (aref spec 0)))
                (and (memq (emacs-cc-coding-4--attr attrs 'type)
                           '(charset utf-16 emacs-mule))
                     attrs))))))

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
         (offset 0) (last-id emacs-cc-charset--id-ascii) (last-offset 0))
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
              (when (<= (+ i (1- dim)) n)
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
      (let* ((res (emacs-cc-coding-4--decode-bytes bytes attrs (eq fixed-eol 'dos)))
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
                                 (emacs-cc-charset--name
                                  (emacs-cc-charset--from-id (cddr run)))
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
    (dolist (c (string-to-list text))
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

(defvar emacs-cc-coding-4--mule-encode-cache nil)
(defvar emacs-cc-coding-4--mule-encode-tick nil)
(defvar emacs-cc-coding-4--mule-recent nil
  "Recent short emacs-mule encodings for repeated dictionary comparisons.")

(defun emacs-cc-coding-4--mule-code (char)
  "Pack CHAR's emacs-mule bytes, or return zero if CHAR is unencodable.
Use the ordered charsets defined by GNU's mule-conf.el."
  (let ((ids emacs-cc-charset--mule-list)
        (packed 0))
    (while (and ids (= packed 0))
      (let* ((cs (emacs-cc-charset--from-id (pop ids)))
             (code (emacs-cc-charset--encode cs char)))
        (unless (= code (emacs-cc-coding-4--cs cs 'invalid))
          (let* ((id (emacs-cc-coding-4--cs cs 'mule-id))
                 ;; EMACS_MULE_LEADING_CODES in GNU coding.c.
                 (lead (cond ((< id #xA0) id)
                             ((< id #xE0) (+ #x9A00 id))
                             ((< id #xF0) (+ #x9B00 id))
                             ((< id #xF5) (+ #x9C00 id))
                             (t (+ #x9D00 id)))))
            (setq packed (if (= (emacs-cc-coding-4--cs cs 'dimension) 1)
                             (logior (ash lead 8) code #x80)
                           (logior (ash lead 16) code #x8080)))))))
    packed))

(defun emacs-cc-coding-4--mule-encode (string coding attrs)
  "Encode STRING using GNU's old internal format."
  (unless (eql emacs-cc-coding-4--mule-encode-tick emacs-cc-charset--tick)
    (setq emacs-cc-coding-4--mule-encode-cache (make-char-table nil)
          emacs-cc-coding-4--mule-encode-tick emacs-cc-charset--tick))
  (let* ((text (string-as-multibyte string))
         (size (length text))
         (bytes (make-string (* 4 size) 0))
         (start 0)
         (end 0)
         (eol (emacs-cc-coding-4--eol coding))
         (cache emacs-cc-coding-4--mule-encode-cache))
    (while (< start size)
      (let* ((char (aref text start))
             (code (cond
                    ((< char #x80)
                     (if (= char ?\n)
                         (cond ((eq eol 'dos) #x0D0A)
                               ((eq eol 'mac) ?\r)
                               (t char))
                       char))
                    ((>= char #x3FFF80) (- char #x3FFF00))
                    (t
                     (let ((packed (or (aref cache char)
                                       (aset cache char
                                             (emacs-cc-coding-4--mule-code char)))))
                       (if (/= packed 0)
                           packed
                         (let ((default (emacs-cc-coding-4--attr attrs 'default-char)))
                           (if (< default #x80) default
                             (emacs-cc-coding-4--mule-code default)))))))))
        (when (> code #xFFFFFF)
          (aset bytes end (ash code -24))
          (setq end (1+ end)))
        (when (> code #xFFFF)
          (aset bytes end (logand (ash code -16) #xFF))
          (setq end (1+ end)))
        (when (> code #xFF)
          (aset bytes end (logand (ash code -8) #xFF))
          (setq end (1+ end)))
        (aset bytes end (logand code #xFF))
        (setq end (1+ end) start (1+ start))))
    (substring bytes 0 end)))

(defun emacs-cc-coding-4--mule-remember (string bytes)
  (let ((state emacs-cc-coding-4--mule-recent))
    ;; Keep private copies: both the user's key and the returned byte string
    ;; can be mutated independently of subsequent encodes.
    (setq emacs-cc-coding-4--mule-recent
          (vector emacs-cc-charset--tick emacs-cc-coding--tick
                  (cons (substring-no-properties string) (substring bytes 0))
                  (and state
                       (eq (aref state 0) emacs-cc-charset--tick)
                       (eq (aref state 1) emacs-cc-coding--tick)
                       (aref state 2))))))

(defun emacs-cc-coding-4--mule-decode-char (lead rest)
  "Read one emacs-mule character using LEAD and the remaining bytes REST.
Return (CHAR CHARSET-ID . REST), nil for invalid data, or t for a short tail."
  (let* ((private (<= #x9A lead #x9D))
         (id (if private
                 (if (and rest (<= 0 (car rest) #xFF))
                     (aref emacs-cc-charset--mule (car rest))
                   -1)
               (aref emacs-cc-charset--mule lead)))
         (cs (and (>= id 0) (emacs-cc-charset--from-id id))))
    (cond
     ((and private (not rest)) t)
     ((and private (< lead #x9C) (< (car rest) #xA0)) nil)
     ((and private (not cs)) nil)
     ((not cs)
      (unless (= lead #x80)
        (cons (+ lead #x3FFF00) (cons emacs-cc-charset--id-eight-bit rest))))
     (t
      (let* ((trail (if private (cdr rest) rest))
             (dim (if private (if (< lead #x9C) 1 2)
                    (emacs-cc-coding-4--cs cs 'dimension)))
             (first (car trail))
             (second (cadr trail)))
        (cond
         ((not first) t)
         ((not (<= #xA0 first #xFF)) nil)
         ((and (= dim 2) (not second)) t)
         ((and (= dim 2) (not (<= #xA0 second #xFF))) nil)
         (t
          (let* ((code (if (= dim 1)
                           (logand first #x7F)
                         (logand (logior (ash first 8) second) #x7F7F)))
                 (char (emacs-cc-charset--decode cs code)))
            (when (>= char 0)
              (cons char (cons id (if (= dim 1) (cdr trail) (cddr trail)))))))))))))

(defun emacs-cc-coding-4--mule-decode (string coding nocopy buffer)
  "Decode STRING in GNU's old internal format."
  (let* ((bytes (string-to-list string))
         (fixed-eol (emacs-cc-coding-4--eol coding))
         (eol (or fixed-eol (emacs-cc-coding-4--detect-eol bytes)))
         (ascii emacs-cc-charset--id-ascii)
         (id ascii)
         (offset 0)
         (run-start 0)
         (chars nil)
         (runs nil))
    (when (multibyte-string-p string)
      ;; ONE_MORE_BYTE reads byte8 characters as bytes, but passes through
      ;; the other multibyte characters.
      (setq bytes (mapcar (lambda (char)
                            (cond ((>= char #x3FFF80) (- char #x3FFF00))
                                  ((>= char #x80) (- char))
                                  (t char)))
                          bytes)))
    (while bytes
      (let* ((lead (pop bytes))
             (seq (and (<= #x80 lead #x9F)
                       (emacs-cc-coding-4--mule-decode-char lead bytes)))
             (next-id id)
             char)
        (cond
         ((< lead 0) (setq char (- lead)))
         ((< lead #x80)
          (setq next-id ascii char lead)
          (when (= lead ?\r)
            (cond ((eq eol 'mac) (setq char ?\n))
                  ((and (eq eol 'dos) (eq (car bytes) ?\n))
                   (setq char (pop bytes))))))
         ((consp seq)
          (setq char (car seq) next-id (cadr seq) bytes (cddr seq)))
         (t
          (setq char (+ lead #x3FFF00))
          ;; An incomplete final sequence is copied after the last charset run.
          (when (eq seq t) (setq next-id ascii))))
        (unless (= next-id id)
          (unless (= id ascii) (push (list run-start offset id) runs))
          (setq id next-id run-start offset))
        (push char chars)
        (setq offset (1+ offset))))
    (unless (= id ascii) (push (list run-start offset id) runs))
    (setq last-coding-system-used (emacs-cc-coding-4--eol-name coding eol))
    (if (and nocopy (not buffer) (not runs)
             (equal chars (reverse (string-to-list string))))
        string
      (let ((text (string-to-multibyte (apply #'string (nreverse chars)))))
        (dolist (run runs)
          (put-text-property (nth 0 run) (nth 1 run) 'charset
                             (emacs-cc-charset--name
                              (emacs-cc-charset--from-id (nth 2 run)))
                             text))
        text))))

(defun emacs-cc-coding-4--utf-16-unit (first second little)
  (if little (+ first (ash second 8)) (+ (ash first 8) second)))

(defun emacs-cc-coding-4--utf-16-decode (string coding attrs)
  (let* ((bytes (string-as-unibyte string))
         (size (length bytes))
         (bom (emacs-cc-coding-4--attr attrs 'utf-bom))
         (little (eq (emacs-cc-coding-4--attr attrs 'utf-16-endian) 'little))
         (index 0)
         chars)
    (when (and bom (>= size 2))
      (let ((signature (emacs-cc-coding-4--utf-16-unit
                        (aref bytes 0) (aref bytes 1) nil)))
        (when (consp bom)
          (cond ((= signature #xFFFE)
                 (setq little t coding (car bom)))
                ((= signature #xFEFF)
                 (setq little nil coding (cdr bom)))))
        (when (= signature (if little #xFFFE #xFEFF))
          (setq index 2))))
    (while (< (1+ index) size)
      (let* ((first (aref bytes index))
             (second (aref bytes (1+ index)))
             (unit (emacs-cc-coding-4--utf-16-unit first second little))
             (low (and (<= #xD800 unit #xDBFF) (< (+ index 3) size)
                       (emacs-cc-coding-4--utf-16-unit
                        (aref bytes (+ index 2)) (aref bytes (+ index 3)) little))))
        (setq index (+ index 2))
        (cond ((and low (<= #xDC00 low #xDFFF))
               (push (+ #x10000 (ash (- unit #xD800) 10) (- low #xDC00)) chars)
               (setq index (+ index 2)))
              ((<= #xD800 unit #xDFFF)
               (push (+ #x3FFF00 first) chars)
               (push (+ #x3FFF00 second) chars))
              (t (push unit chars)))))
    (when (< index size)
      (push (+ #x3FFF00 (aref bytes index)) chars))
    (cons coding (nreverse chars))))

(defun emacs-cc-coding-4--utf-16-encode (string coding attrs)
  (let* ((little (eq (emacs-cc-coding-4--attr attrs 'utf-16-endian) 'little))
         (eol (emacs-cc-coding-4--eol coding))
         (text (emacs-cc-coding-3--eol-encode string eol))
         (bytes nil))
    (when (emacs-cc-coding-4--attr attrs 'utf-bom)
      (setq bytes (if little (list #xFE #xFF) (list #xFF #xFE))))
    (dolist (char (string-to-list text))
      (if (>= char #x3FFF80)
          (push (- char #x3FFF00) bytes)
        (dolist (unit (cond ((< char #x10000) (list char))
                            ((<= char #x10FFFF)
                             (let ((offset (- char #x10000)))
                               (list (+ #xD800 (ash offset -10))
                                     (+ #xDC00 (logand offset #x3FF)))))
                            (t (list #xFFFD))))
          (let ((low (logand unit 255)) (high (ash unit -8)))
            (push (if little low high) bytes)
            (push (if little high low) bytes)))))
    (apply #'unibyte-string (nreverse bytes))))

(defun emacs-cc-coding-4--decode-registered (string coding attrs nocopy buffer)
  (pcase (emacs-cc-coding-4--attr attrs 'type)
    ('charset
     (let ((result (emacs-cc-coding-4--decode string coding attrs nocopy buffer)))
       (setq last-coding-system-used
             (emacs-cc-coding-4--eol-name coding (cdr result)))
       (car result)))
    ('emacs-mule (emacs-cc-coding-4--mule-decode string coding nocopy buffer))
    (_
     (let* ((result (emacs-cc-coding-4--utf-16-decode string coding attrs))
            (chars (cdr result))
            (eol (or (emacs-cc-coding-4--eol coding)
                     (emacs-cc-coding-4--detect-eol chars))))
       (setq last-coding-system-used (emacs-cc-coding-4--eol-name (car result) eol))
       (emacs-cc-coding-3--eol-decode
        (string-to-multibyte (apply #'string chars)) eol)))))

(when (and (fboundp 'nelisp--repr) (fboundp 'decode-coding-string))
  (unless (fboundp 'emacs-cc-coding-4--decode-next)
    (defalias 'emacs-cc-coding-4--decode-next
      (symbol-function 'decode-coding-string))
    (defalias 'emacs-cc-coding-4--encode-next
      (symbol-function 'encode-coding-string)))
  (defun emacs-cc-coding-4--decode-coding-string (string coding-system &rest rest)
    "`decode-coding-string' with the charset-type systems of coding.c."
    (let ((attrs (and (stringp string) (emacs-cc-coding-4--attrs coding-system))))
      (if (not attrs)
          (apply #'emacs-cc-coding-4--decode-next string coding-system rest)
        (let* ((buffer (nth 1 rest))
               (text (emacs-cc-coding-4--decode-registered
                      string coding-system attrs (car rest) buffer)))
          (if (not buffer)
              text
            (with-current-buffer buffer
              (save-excursion (insert text)))
            (length text))))))
  (defun emacs-cc-coding-4--encode-coding-string (string coding-system &optional nocopy buffer)
    "`encode-coding-string' with the charset-type systems of coding.c."
    (let* ((state (and (eq coding-system 'emacs-mule)
                       (not nocopy) (not buffer) emacs-cc-coding-4--mule-recent))
           (hit (and state
                     (eq (aref state 0) emacs-cc-charset--tick)
                     (eq (aref state 1) emacs-cc-coding--tick)
                     (cond ((equal string (car (aref state 2))) (cdr (aref state 2)))
                           ((equal string (car (aref state 3))) (cdr (aref state 3)))))))
      (if hit
          (progn
            (setq last-coding-system-used coding-system)
            (substring hit 0))
        (let ((attrs (and (stringp string) (emacs-cc-coding-4--attrs coding-system))))
          (if (not attrs)
              (cond (buffer (emacs-cc-coding-4--encode-next string coding-system nocopy buffer))
                    (nocopy (emacs-cc-coding-4--encode-next string coding-system nocopy))
                    (t (emacs-cc-coding-4--encode-next string coding-system)))
            (let ((bytes (pcase (emacs-cc-coding-4--attr attrs 'type)
                           ('utf-16 (emacs-cc-coding-4--utf-16-encode string coding-system attrs))
                           ('emacs-mule
                            (let ((result (emacs-cc-coding-4--mule-encode
                                           string coding-system attrs)))
                              (when (and (eq coding-system 'emacs-mule)
                                         (not nocopy) (not buffer)
                                         (<= (length string) 32))
                                (emacs-cc-coding-4--mule-remember string result))
                              result))
                           (_ (emacs-cc-coding-4--encode string coding-system attrs)))))
              (setq last-coding-system-used coding-system)
              (if (not buffer)
                  bytes
                (with-current-buffer buffer
                  (save-excursion (insert bytes)))
                (length bytes))))))))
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
