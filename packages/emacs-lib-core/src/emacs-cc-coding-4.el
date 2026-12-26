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
  "Return CODING's attributes if this file handles its conversion."
  (and (symbolp coding) coding
       (boundp 'emacs-cc-coding--hash)
       (let ((spec (gethash coding emacs-cc-coding--hash)))
         (and spec
              (let ((attrs (aref spec 0)))
                (and (memq (emacs-cc-coding-4--attr attrs 'type) '(charset utf-16 emacs-mule)) attrs))))))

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

(defun emacs-cc-coding-4--eol-encode (string coding)
  "STRING with the line ends of CODING applied, as unibyte bytes."
  (let ((eol (emacs-cc-coding-4--eol coding)))
    (string-as-unibyte
     (cond ((eq eol 'dos) (replace-regexp-in-string "\n" "\r\n" string t t))
           ((eq eol 'mac) (replace-regexp-in-string "\n" "\r" string t t))
           (t (copy-sequence string))))))

(defun emacs-cc-coding-4--utf-16-unit (first second little)
  (if little (+ first (ash second 8)) (+ (ash first 8) second)))

(defun emacs-cc-coding-4--utf-16-decode (string coding attrs)
  (let* ((bytes (string-as-unibyte string))
         (size (length bytes))
         (bom (emacs-cc-coding-4--attr attrs 'utf-bom))
         (little (eq (emacs-cc-coding-4--attr attrs 'utf-16-endian) 'little))
         (index 0)
         chars)
    ;; detect_coding_utf_16 rejects an odd number of bytes, so the
    ;; signature of a detecting system then stays in the text.
    (when (and bom (>= size 2) (not (and (consp bom) (= 1 (logand size 1)))))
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
              ;; A high surrogate without its pair comes out as the two
              ;; byte values (decode_coding_utf_16); a lone low surrogate
              ;; is an ordinary unit.
              ((and low (<= #xD800 unit #xDBFF))
               (push first chars)
               (push second chars))
              ((<= #xD800 unit #xDBFF)
               (push (+ #x3FFF00 first) chars)
               (push (+ #x3FFF00 second) chars))
              (t (push unit chars)))))
    (when (< index size)
      (let ((last (aref bytes index)))
        (push (if (< last 128) last (+ #x3FFF00 last)) chars)))
    (cons coding (nreverse chars))))

(defun emacs-cc-coding-4--utf-16-encode (string coding attrs)
  (let* ((little (eq (emacs-cc-coding-4--attr attrs 'utf-16-endian) 'little))
         (eol (emacs-cc-coding-4--eol coding))
         (text (emacs-cc-coding-3--eol-encode string eol))
         (bytes nil))
    (when (emacs-cc-coding-4--attr attrs 'utf-bom)
      (setq bytes (if little (list #xFE #xFF) (list #xFF #xFE))))
    (dolist (char (string-to-list text))
      ;; encode_coding_utf_16: what is beyond Unicode, raw bytes included,
      ;; becomes the default character.
      (when (> char #x10FFFF)
        (setq char (emacs-cc-coding-4--attr attrs 'default-char)))
      (dolist (unit (if (< char #x10000) (list char)
                      (let ((offset (- char #x10000)))
                        (list (+ #xD800 (ash offset -10))
                              (+ #xDC00 (logand offset #x3FF))))))
        (let ((low (logand unit 255)) (high (ash unit -8)))
          (push (if little low high) bytes)
          (push (if little high low) bytes))))
    (apply #'unibyte-string (nreverse bytes))))

;; Keep the legacy codec outside the eager C-core unit list.
(autoload 'emacs-coding-mule--encode "emacs-coding-mule")
(autoload 'emacs-coding-mule--decode "emacs-coding-mule")

(defun emacs-cc-coding-4--decode-registered (string coding attrs nocopy buffer)
  (let ((type (emacs-cc-coding-4--attr attrs 'type)))
    (cond
     ((eq type 'charset)
      (let ((result (emacs-cc-coding-4--decode string coding attrs nocopy buffer)))
        (setq last-coding-system-used
              (emacs-cc-coding-4--eol-name coding (cdr result)))
        (car result)))
     ((eq type 'utf-16)
      (let* ((result (emacs-cc-coding-4--utf-16-decode string coding attrs))
             (chars (cdr result))
             (eol (or (emacs-cc-coding-4--eol coding)
                      (emacs-cc-coding-4--detect-eol chars))))
        (setq last-coding-system-used (emacs-cc-coding-4--eol-name (car result) eol))
        (emacs-cc-coding-3--eol-decode
         (string-to-multibyte (apply #'string chars)) eol)))
     (t (emacs-coding-mule--decode string coding nocopy buffer)))))

(when (and (fboundp 'nelisp--repr) (fboundp 'decode-coding-string))
  (unless (fboundp 'emacs-cc-coding-4--decode-next)
    (let ((next (symbol-function 'decode-coding-string)))
      ;; The Japanese provider already retains the Latin-1 fallback.
      ;; Capturing its outer advice too would repeat that dispatch.
      (when (and (fboundp 'advice--p) (advice--p next)
                 (eq (advice--car next) 'emacs-stub--decode-latin-1)
                 (eq (advice--cdr next) 'emacs-cc-coding-3--decode-coding-string))
        (setq next (advice--cdr next)))
      (defalias 'emacs-cc-coding-4--decode-next next))
    (defalias 'emacs-cc-coding-4--encode-next
      (symbol-function 'encode-coding-string)))
  (defun emacs-cc-coding-4--detected-eol (string)
    "The line-end type `detect_eol' sees in the bytes STRING, or nil."
    (and (string-match "[\n\r]" string)
         (files-detect-eol string)))
  (defun emacs-cc-coding-4--decode-plain (string coding base)
    "Decode STRING by CODING of BASE, a UTF-8 or raw-bytes system."
    (let* ((raw (memq base '(raw-text no-conversion)))
           (eol (or (emacs-cc-coding-4--eol coding)
                    (and (vectorp (coding-system-eol-type coding))
                         (emacs-cc-coding-4--detected-eol string))))
           (bytes string)
           text)
      (when (and (memq base '(utf-8-with-signature utf-8-auto))
                 ;; `utf-8-auto' keeps a BOM that is all there is.
                 (> (length bytes) (if (eq base 'utf-8-auto) 3 2))
                 (equal (substring (string-as-unibyte bytes) 0 3)
                        "\xef\xbb\xbf"))
        (setq bytes (substring (string-as-unibyte bytes) 3)))
      (setq text (cond
                  ((not raw)
                   (emacs-cc-coding-4--decode-next bytes 'utf-8-unix))
                  ;; Raw bytes stay unibyte; pure ASCII comes back multibyte.
                  ((string-match-p "[^[:ascii:]]\\|[\n\r]" bytes)
                   (string-as-unibyte (copy-sequence bytes)))
                  (t (string-to-multibyte (string-as-unibyte bytes)))))
      (cond ((eq eol 'dos)
             (setq text (replace-regexp-in-string "\r\n" "\n" text t t)))
            ((eq eol 'mac)
             (setq text (replace-regexp-in-string "\r" "\n" text t t))))
      ;; `utf-8-auto' reports which of the two UTF-8 forms it read.
      (setq last-coding-system-used
            (emacs-cc-coding-4--eol-name
             (cond ((not (eq base 'utf-8-auto)) coding)
                   ;; detect_coding keeps `utf-8-auto' for bytes that
                   ;; are not UTF-8.
                   ((not (car (emacs-cc-coding-2--utf-8
                               (string-to-list (string-as-unibyte string)) 0
                               (length (string-as-unibyte string)))))
                    coding)
                   ((not (eq bytes string)) 'utf-8-with-signature)
                   (t 'utf-8))
             eol))
      text))
  (defun emacs-cc-coding-4--decode-detected (string coding)
    "Decode STRING as CODING (`undecided' or `prefer-utf-8') detects it."
    (let* ((found (let ((bytes (string-as-unibyte string)))
                    ;; `detect_coding' still looks for UTF-16 in text with
                    ;; NUL bytes, where `detect-coding-string' does not.
                    (cond ((not (and (= (% (length bytes) 2) 0)
                                     (string-search "\0" bytes)))
                           (detect-coding-string bytes t))
                          ((string-prefix-p (unibyte-string #xff #xfe) bytes)
                           'utf-16le-with-signature)
                          ((string-prefix-p (unibyte-string #xfe #xff) bytes)
                           'utf-16be-with-signature)
                          (t (detect-coding-string bytes t)))))
           (base (coding-system-base found))
           (eol (or (emacs-cc-coding-4--eol coding)
                    ;; UTF-16 sees its line ends once it is decoded.
                    (and (vectorp (coding-system-eol-type coding))
                         (not (eq (coding-system-type base) 'utf-16))
                         (emacs-cc-coding-4--detected-eol string)))))
      (if (or (memq base '(undecided prefer-utf-8))
              ;; Seven-bit text in which ISO-2022 sees nothing stays
              ;; `undecided', though `detect-coding-string' names one.
              (and (not (string-match-p "[^[:ascii:]]\\|\0" string))
                   (= 0 (car (cdr (emacs-cc-coding-2--iso-2022
                                   (string-to-list string) 0)))))
              ;; NUL in ASCII text: coding.c reports `undecided' here.
              (and (eq base 'no-conversion)
                   (not (string-match-p "[^[:ascii:]]" string))))
          (let ((text (emacs-cc-coding-4--decode-next string 'utf-8-unix)))
            (cond ((eq eol 'dos)
                   (setq text (replace-regexp-in-string "\r\n" "\n" text t t)))
                  ((eq eol 'mac)
                   (setq text (replace-regexp-in-string "\r" "\n" text t t))))
            (setq last-coding-system-used
                  (emacs-cc-coding-4--eol-name coding eol))
            text)
        ;; The detected system may belong to any coding unit.
        (decode-coding-string
         string (emacs-cc-coding-4--eol-name base eol)))))
  (defun emacs-cc-coding-4--identity (string result nocopy)
    "RESULT of converting STRING, shared with it only as NOCOPY allows."
    (cond ((and nocopy (not (eq result string)) (equal result string)) string)
          ((and (not nocopy) (eq result string)) (copy-sequence result))
          (t result)))
  (defun emacs-cc-coding-4--decode-coding-string (string coding-system &rest rest)
    "`decode-coding-string' with the charset-type systems of coding.c."
    (let* ((known (and (stringp string) coding-system (symbolp coding-system)
                       (coding-system-p coding-system)))
           (base (and known (coding-system-base coding-system)))
           (attrs (and known (emacs-cc-coding-4--attrs coding-system))))
      (cond
       ;; code_convert_string: ASCII bytes without CR in an
       ;; ASCII-compatible system are the result, under the name given.
       ((and known (not (nth 1 rest))
             (memq base '(utf-8 utf-8-emacs raw-text emacs-mule
                                undecided))
             (not (string-match-p "[^[:ascii:]]" string))
             (or (eq (emacs-cc-coding-4--eol coding-system) 'unix)
                 (not (string-search "\r" string))))
        (setq last-coding-system-used coding-system)
        (emacs-cc-coding-4--identity string (string-to-multibyte string)
                                     (car rest)))
       ((not attrs)
          (if (memq base '(utf-8 utf-8-emacs utf-8-with-signature utf-8-auto
                                 raw-text no-conversion undecided prefer-utf-8))
              (let ((text (emacs-cc-coding-4--identity
                           string
                           (if (memq base '(undecided prefer-utf-8))
                               (emacs-cc-coding-4--decode-detected
                                string coding-system)
                             (emacs-cc-coding-4--decode-plain
                              string coding-system base))
                           (car rest)))
                    (buffer (nth 1 rest)))
                (if (not buffer)
                    text
                  (with-current-buffer buffer (save-excursion (insert text)))
                  (length text)))
            (let ((text (apply #'emacs-cc-coding-4--decode-next
                               string coding-system rest)))
              (when (memq (and known (coding-system-type base))
                          '(shift-jis iso-2022))
                (let ((eol (emacs-cc-coding-4--detected-eol string)))
                  ;; The Japanese decoder leaves CR line ends alone.
                  (when (and (eq eol 'mac) (stringp text)
                             (string-search "\r" text))
                    ;; Leaves a converted string and its properties alone.
                    (setq text (subst-char-in-string ?\r ?\n text)))
                  (setq last-coding-system-used
                        (emacs-cc-coding-4--eol-name coding-system eol))))
              text)))
       (t
        (let* ((buffer (nth 1 rest))
               (text (emacs-cc-coding-4--decode-registered
                      string coding-system attrs (car rest) buffer)))
          ;; The decoder can attach intervals through a temporary string
          ;; view. Mark the returned string for the native copy and printer
          ;; paths once its Lisp interval tree is in place.
          (when (and (boundp 'nelisp--tp-string-properties)
                     (gethash text nelisp--tp-string-properties))
            (nelisp--string-mark-intervals text t))
          (if (not buffer)
              text
            (with-current-buffer buffer
              (save-excursion (insert text)))
            (length text)))))))
  (defun emacs-cc-coding-4--encode-coding-string (string coding-system &rest rest)
    "`encode-coding-string' with the charset-type systems of coding.c."
    (let* ((known (and (stringp string) coding-system (symbolp coding-system)
                       (coding-system-p coding-system)))
           (base (and known (coding-system-base coding-system)))
           (attrs (and known (emacs-cc-coding-4--attrs coding-system)))
           (buffer (nth 1 rest))
           (bytes
            (cond
             ((and (null coding-system) (stringp string))
              (if (car rest) string (copy-sequence string)))
             ((not known) 'next)
             ((memq base '(raw-text no-conversion))
              (emacs-cc-coding-4--eol-encode (string-as-unibyte string)
                                             coding-system))
             ;; A unibyte source holds raw bytes, which pass through an
             ;; ASCII-compatible system.
             ((and (not (multibyte-string-p string))
                   (coding-system-get coding-system :ascii-compatible-p)
                   (not (memq (coding-system-type base)
                              '(utf-16 utf-8 iso-2022 emacs-mule))))
              (emacs-cc-coding-4--eol-encode string coding-system))
             ;; Encoding with a system that only says how to detect writes
             ;; UTF-8 with its line ends.
             ((memq base '(undecided prefer-utf-8))
              (let ((eol (emacs-cc-coding-4--eol coding-system)))
                (apply #'emacs-cc-coding-4--encode-next
                       string (cond ((eq eol 'dos) 'utf-8-dos)
                                    ((eq eol 'mac) 'utf-8-mac)
                                    (t 'utf-8-unix))
                       (and rest (list (car rest))))))
             ;; The older encoder knows only the canonical names, not
             ;; aliases such as `mule-utf-8'.
             ((eq base 'utf-8)
              (let ((eol (emacs-cc-coding-4--eol coding-system)))
                (apply #'emacs-cc-coding-4--encode-next
                       string (cond ((eq eol 'dos) 'utf-8-dos)
                                    ((eq eol 'mac) 'utf-8-mac)
                                    (t 'utf-8-unix))
                       (and rest (list (car rest))))))
             ((memq base '(utf-8-with-signature utf-8-auto utf-8-emacs))
              (concat (if (eq base 'utf-8-emacs) ""
                        (unibyte-string #xEF #xBB #xBF))
                      (apply #'emacs-cc-coding-4--encode-next
                             string
                             (let ((eol (emacs-cc-coding-4--eol coding-system)))
                               (cond ((eq eol 'dos) 'utf-8-dos)
                                     ((eq eol 'mac) 'utf-8-mac)
                                     (t 'utf-8-unix)))
                             nil)))
             (attrs
              (let ((type (emacs-cc-coding-4--attr attrs 'type)))
                (cond
                 ((eq type 'utf-16)
                  (emacs-cc-coding-4--utf-16-encode string coding-system attrs))
                 ((eq type 'charset)
                  (emacs-cc-coding-4--encode string coding-system attrs))
                 (t (emacs-coding-mule--encode string coding-system attrs
                                               (car rest) buffer)))))
             (t 'next))))
      (when (eq bytes 'next)
        ;; The next encoder records `last-coding-system-used' itself.
        (setq known nil)
        (setq bytes (apply #'emacs-cc-coding-4--encode-next
                           string coding-system (and rest (list (car rest)))))
        (when (stringp string)
          (setq bytes (emacs-cc-coding-4--identity string bytes (car rest)))))
      (when known
        (setq last-coding-system-used
              ;; coding.c reports the name as given.
              coding-system))
      (when (and (stringp bytes) (stringp string))
        (setq bytes (emacs-cc-coding-4--identity string bytes (car rest))))
      (if (not (and buffer (stringp bytes)))
          bytes
        (with-current-buffer buffer
          (save-excursion (insert bytes)))
        (length bytes))))
  ;; emacs-stub.el's Latin-1 shortcut advises both names for a reader without
  ;; charset-type systems.  A `defalias' keeps that advice, which would then
  ;; answer Latin-1 itself, without `last-coding-system-used' or the
  ;; `charset' property.  This file decodes Latin-1 the coding.c way.
  (when (fboundp 'emacs-stub--decode-latin-1)
    (advice-remove 'decode-coding-string #'emacs-stub--decode-latin-1))
  (when (fboundp 'emacs-stub--encode-latin-1)
    (advice-remove 'encode-coding-string #'emacs-stub--encode-latin-1))
  ;; Region conversion delegates to the registered string converters.
  (unless (memq 'emacs-mule nelisp--coding-region-systems)
    (setq nelisp--coding-region-systems
          (append nelisp--coding-region-systems
                  '(emacs-mule emacs-mule-unix emacs-mule-dos emacs-mule-mac))))
  (defalias 'decode-coding-string #'emacs-cc-coding-4--decode-coding-string)
  (defalias 'encode-coding-string #'emacs-cc-coding-4--encode-coding-string))

(provide 'emacs-cc-coding-4)
;;; emacs-cc-coding-4.el ends here
