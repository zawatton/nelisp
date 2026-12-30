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
(defvar emacs-cc-coding-5--carry)
(declare-function emacs-cc-coding-5--tail "emacs-cc-coding-5" (src i))
(declare-function emacs-cc-charset--from-id "emacs-cc-charset-1")
(declare-function emacs-cc-charset--decode "emacs-cc-charset-1")
(declare-function emacs-cc-charset--encode "emacs-cc-charset-1")
(declare-function emacs-cc-charset--name "emacs-cc-charset-1")
(declare-function emacs-cc-charset--char-charset "emacs-cc-charset-3")

;; The other coding.c converters and the conversion functions around them.
(declare-function emacs-cc-coding-5--decode "emacs-cc-coding-5")
(declare-function emacs-cc-coding-5--encode "emacs-cc-coding-5")
(declare-function emacs-cc-coding-5--post-read "emacs-cc-coding-5")
(declare-function emacs-cc-coding-5--pre-write "emacs-cc-coding-5")
(declare-function emacs-cc-coding-5--raw "emacs-cc-coding-5")
(declare-function emacs-cc-coding-5--source "emacs-cc-coding-5")
(declare-function emacs-cc-coding-6--detect-for-decoding "emacs-cc-coding-6")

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
                (and (memq (emacs-cc-coding-4--attr attrs 'type)
                           '(charset utf-16 emacs-mule iso-2022 shift-jis big5))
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

(defun emacs-cc-coding-4--decode-bytes (bytes attrs dos &optional size)
  "decode_coding_charset over the units BYTES (see emacs-cc-coding-5.el).
Return (CHARS . RUNS): the decoded characters and the charset runs
\\((FROM TO . CHARSET-ID) ...) produce_charset turns into properties.
DOS enables the decoder's lookahead after a source CR byte.  SIZE is the
number of source bytes, more than the units for multibyte text."
  (let* ((valids (emacs-cc-coding-4--charset-valids attrs))
         (n (length bytes)) (i 0) (pending nil) (chars nil) (runs nil)
         (offset 0) (last-id emacs-cc-charset--id-ascii) (last-offset 0)
         ;; The decoder works through a buffer of this many entries, and ends
         ;; an annotation where the buffer is full.
         (limit (- (min (+ (or size n) 16) #x4000) 10)) (used 0))
    (while (or pending (< i n))
      (when (>= used limit)
        (unless (= last-id emacs-cc-charset--id-ascii)
          (push (cons last-offset (cons offset last-id)) runs))
        (when pending (setq i (1- i) pending nil))
        (setq used 0 last-offset offset last-id emacs-cc-charset--id-ascii))
      (let* ((start i)
             (b (or pending (prog1 (aref bytes i) (setq i (1+ i)))))
             (val (and (>= b 0) (aref valids b))) (c -1) (charset nil) (len 1)
             ;; Set if the source ends in the character, whose bytes are
             ;; then raw text after the annotation.
             (short nil))
        (cond
         (pending (setq pending nil))
         ((and dos (= b ?\r))
          (if (= i n)
              (setq val nil short t)
            (setq pending (aref bytes i) i (1+ i)))))
        (dolist (id (if (integerp val) (list val) val))
          (when (and (< c 0) (not short))
            (let* ((cs (emacs-cc-charset--from-id id))
                   (dim (emacs-cc-coding-4--cs cs 'dimension)))
              (if (> (+ i (1- dim)) n)
                  (setq short t)
                (let ((code b) (k 0))
                  (while (and code (< k (1- dim)))
                    (let ((next (aref bytes (+ i k))))
                      (setq code (and (>= next 0) (logior (ash code 8) next))
                            k (1+ k))))
                  (setq c (if code (emacs-cc-charset--decode cs code) -1))
                  (when (>= c 0) (setq charset cs len dim)))))))
        (cond
         ;; The next chunk of a process completes the character.
         ((and short (< c 0) emacs-cc-coding-5--carry)
          (emacs-cc-coding-5--tail bytes start)
          (setq i n pending nil))
         ((>= c 0)
          (let ((id (emacs-cc-coding-4--cs charset 'id)))
            (when (and (/= id emacs-cc-charset--id-ascii) (/= last-id id))
              (unless (= last-id emacs-cc-charset--id-ascii)
                (push (cons last-offset (cons offset last-id)) runs)
                (setq used (+ used 4)))
              (setq last-id id last-offset offset)))
          (push c chars)
          (setq i (+ i (1- len)) offset (1+ offset) used (1+ used)))
         ((< start n)
          ;; invalid_code rewinds the source cursor and reads a raw byte.
          (setq b (aref bytes start) i (1+ start))
          (push (emacs-cc-coding-5--raw b) chars)
          (setq used (1+ used))
          (unless short (setq offset (1+ offset)))))))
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
  (let* ((bytes (emacs-cc-coding-5--source string))
         (fixed-eol (emacs-cc-coding-4--eol coding)))
    (if (and (not buffer)
             (emacs-cc-coding-4--attr attrs 'ascii-compat)
             (stringp bytes)
             (emacs-cc-coding-4--ascii-p bytes)
             (or (eq fixed-eol 'unix) (not (string-search "\r" bytes))))
        ;; code_convert_string's ASCII identity path bypasses annotations
        ;; and EOL detection.
        (cons (if nocopy string (string-to-multibyte bytes)) nil)
      (let* ((res (emacs-cc-coding-4--decode-bytes bytes attrs (eq fixed-eol 'dos)
                                                    (string-bytes string)))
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
         (string (if (multibyte-string-p string) string
                   (string-as-multibyte string)))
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
    (if (and eol (vectorp type) (not inhibit-eol-conversion))
        (aref type (cond ((eq eol 'dos) 1) ((eq eol 'mac) 2) (t 0)))
      coding)))

(defun emacs-cc-coding-4--eol-encode (string coding)
  "STRING with the line ends of CODING applied, as unibyte bytes."
  (let ((eol (emacs-cc-coding-4--eol coding)))
    (string-as-unibyte
     (cond ((eq eol 'dos) (replace-regexp-in-string "\n" "\r\n" string t t))
           ((eq eol 'mac) (replace-regexp-in-string "\n" "\r" string t t))
           (t (copy-sequence string))))))

(defun emacs-cc-coding-4--base (coding)
  "Return the name that says how to convert CODING, or nil if unknown.
That is its base, or for a system defined on top of UTF-8, `raw-text' or
`undecided' (such as `utf-7' and `chinese-hz') the name of that type."
  (when (and coding (symbolp coding) (coding-system-p coding))
    (let ((base (coding-system-base coding)))
      (if (memq base '(utf-8 utf-8-emacs utf-8-with-signature utf-8-auto
                             raw-text no-conversion undecided prefer-utf-8))
          base
        (let ((type (coding-system-type base)))
          (if (memq type '(utf-8 raw-text undecided)) type base))))))

(defun emacs-cc-coding-4--identity-p (coding string encode whole)
  "Return non-nil if code_convert_string does not convert STRING at all.
That is so for ASCII text without line ends to convert by an
ASCII-compatible CODING.  ENCODE says which way.  A non-nil WHOLE, for a
region or a result that is inserted, turns this off."
  (and (not whole)
       (let ((spec (gethash coding emacs-cc-coding--hash)))
         (and spec (emacs-cc-coding-4--attr (aref spec 0) 'ascii-compat)))
       (not (string-match-p "[^[:ascii:]]" string))
       (or (eq (emacs-cc-coding-4--eol coding) 'unix)
           (not (string-search (if encode "\n" "\r") string)))))

(defun emacs-cc-coding-4--destination (string coding buffer)
  "Return the buffer to insert the conversion of STRING by CODING into.
BUFFER is nil or t for none."
  (cond ((memq buffer '(nil t)) nil)
        ((bufferp buffer) buffer)
        (t (unless (stringp string)
             (signal 'wrong-type-argument (list 'stringp string)))
           (check-coding-system coding)
           (signal 'wrong-type-argument (list 'bufferp buffer)))))

(defun emacs-cc-coding-4--conversion (coding slot)
  "Return the function in SLOT of CODING, `post-read' or `pre-write'."
  (let ((spec (gethash coding emacs-cc-coding--hash)))
    (and spec (emacs-cc-coding-4--attr (aref spec 0) slot))))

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
     ((memq type '(iso-2022 shift-jis big5 utf-16))
      (let ((result (emacs-cc-coding-5--decode string coding attrs)))
        (setq last-coding-system-used (cdr result))
        (car result)))
     (t (emacs-coding-mule--decode string coding nocopy buffer)))))

(when (and (fboundp 'nelisp--repr) (fboundp 'decode-coding-string))
  (unless (fboundp 'emacs-cc-coding-4--decode-next)
    (let ((next (symbol-function 'decode-coding-string)))
      ;; Latin-1 is converted here, not by the advice of emacs-stub.el.
      (when (and (fboundp 'advice--p) (advice--p next)
                 (eq (advice--car next) 'emacs-stub--decode-latin-1))
        (setq next (advice--cdr next)))
      (defalias 'emacs-cc-coding-4--decode-next next))
    (defalias 'emacs-cc-coding-4--encode-next
      (symbol-function 'encode-coding-string)))
  (defun emacs-cc-coding-4--detected-eol (string)
    "The line-end type decode_eol sees in STRING, or nil without line ends."
    (cond ((not (string-search "\r" string))
           (and (string-search "\n" string) 'unix))
          ((string-match-p "\\(?:\\`\\|[^\r]\\)\n" string) 'unix)
          ((string-search "\r\n" string) 'dos)
          (t 'mac)))
  (defun emacs-cc-coding-4--decode-utf-8 (bytes)
    "Decode the unibyte BYTES as UTF-8.
The native decoder makes characters of surrogates, which stay bytes in GNU."
    (let ((start (if (string-search "\355" bytes) 0 (length bytes)))
          (parts nil) end)
      (while (setq end (string-match-p "\355[\240-\277][\200-\277]" bytes start))
        (push (emacs-cc-coding-4--decode-next
               (substring bytes start end) 'utf-8-unix)
              parts)
        (push (string-to-multibyte (substring bytes end (+ end 3))) parts)
        (setq start (+ end 3)))
      (let ((rest (emacs-cc-coding-4--decode-next
                   (if parts (substring bytes start) bytes)
                   'utf-8-unix)))
        (if parts (apply #'concat (nreverse (cons rest parts))) rest))))
  (defun emacs-cc-coding-4--decode-plain (string coding base &optional whole)
    "Decode STRING by CODING of BASE, a UTF-8 or raw-bytes system.
WHOLE is as for `emacs-cc-coding-4--decode-text'."
    (let* ((raw (memq base '(raw-text no-conversion)))
           (eol (or (emacs-cc-coding-4--eol coding)
                    (and (vectorp (coding-system-eol-type coding))
                         (emacs-cc-coding-4--detected-eol string))))
           (bytes string)
           text)
      (when (and (eq base 'utf-8-with-signature)
                 (> (length bytes) 2)
                 (equal (substring (string-as-unibyte bytes) 0 3)
                        "\xef\xbb\xbf"))
        (setq bytes (substring (string-as-unibyte bytes) 3)))
      (setq text (cond
                  ((not raw)
                   ;; Characters are kept and bytes are decoded.
                   (emacs-cc-coding-4--decode-utf-8
                    (if (and (multibyte-string-p bytes)
                             (string-match-p "[^[:ascii:]]" bytes))
                        (string-as-unibyte bytes)
                      bytes)))
                  ;; Characters inserted into a multibyte buffer stay.
                  ;; Otherwise the result is unibyte, and
                  ;; decode_coding_raw_text keeps only the low byte of a
                  ;; character it passes on negated; a raw byte is that byte.
                  ((and (multibyte-string-p bytes)
                        (string-match-p "[^[:ascii:]]" bytes))
                   (if (and (bufferp whole)
                            (buffer-local-value 'enable-multibyte-characters
                                                whole))
                       (copy-sequence bytes)
                     (apply #'unibyte-string
                          (mapcar (lambda (c)
                                    (cond ((< c 128) c)
                                          ((>= c #x3fff80) (- c #x3fff00))
                                          (t (logand (- c) 255))))
                                  bytes))))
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
                   ((not (eq bytes string)) 'utf-8-with-signature)
                   ;; Bytes that are not UTF-8 are not detected as it.
                   ((string-match-p "[\x3fff80-\x3fffff]" text) coding)
                   (t 'utf-8))
             eol))
      text))
  (defun emacs-cc-coding-4--decode-detected (string coding whole)
    "Decode STRING as CODING, such as `undecided', detects it.
WHOLE is as for `emacs-cc-coding-4--decode-text'."
    (let ((found (emacs-cc-coding-6--detect-for-decoding string coding)))
      (cond
       ((not (eq found coding))
        (emacs-cc-coding-4--decode-text string found nil (or whole t)))
       ;; Nothing but ASCII, or no UTF-8 signature to look for.
       (t (emacs-cc-coding-4--decode-plain
           string coding (if (eq (emacs-cc-coding-4--base coding) 'utf-8-auto)
                             'utf-8-with-signature 'utf-8))))))
  (defun emacs-cc-coding-4--identity (string result nocopy)
    "RESULT of converting STRING, shared with it only as NOCOPY allows."
    (cond ((and nocopy (not (eq result string)) (equal result string)) string)
          ((and (not nocopy) (eq result string)) (copy-sequence result))
          (t result)))
  (defun emacs-cc-coding-4--decode-text (string coding nocopy whole)
    "Decode STRING by CODING; return nil for a system not handled here.
With non-nil NOCOPY the result may share STRING.  WHOLE says to convert ASCII
text too, as for a region (see `emacs-cc-coding-4--identity-p')."
    (let* ((base (emacs-cc-coding-4--base coding))
           (attrs (and base (emacs-cc-coding-4--attrs coding)))
           (same (and base (emacs-cc-coding-4--identity-p
                            coding string nil whole)))
           (post-read (and base (not same)
                           (emacs-cc-coding-4--conversion coding 'post-read)))
           (text
            (cond
             (same
              (setq last-coding-system-used coding)
              (if nocopy string (string-to-multibyte string)))
             ;; `no-conversion' that keeps the text multibyte: the bytes come
             ;; back as characters (raw bytes above 127), line ends untouched.
             ((eq (and base (coding-system-base coding)) 'no-conversion-multibyte)
              (setq last-coding-system-used coding)
              (string-to-multibyte (string-as-unibyte string)))
             (attrs (emacs-cc-coding-4--decode-registered
                     string coding attrs nocopy whole))
             ((memq base '(undecided prefer-utf-8 utf-8-auto))
              (emacs-cc-coding-4--identity
               string (emacs-cc-coding-4--decode-detected string coding whole)
               nocopy))
             ((memq base '(utf-8 utf-8-emacs utf-8-with-signature
                                 raw-text no-conversion))
              (emacs-cc-coding-4--identity
               string (emacs-cc-coding-4--decode-plain string coding base whole)
               nocopy)))))
      (when post-read
        (let ((used last-coding-system-used))
          (setq text (emacs-cc-coding-5--post-read post-read text)
                last-coding-system-used used)))
      ;; The decoder can attach intervals through a temporary string view.
      ;; Mark the returned string for the native copy and printer paths once
      ;; its Lisp interval tree is in place.
      (when (and (or attrs post-read)
                 (boundp 'nelisp--tp-string-properties)
                 (gethash text nelisp--tp-string-properties))
        (nelisp--string-mark-intervals text t))
      text))
  (defun emacs-cc-coding-4--decode-coding-string
      (string coding-system &optional nocopy buffer)
    "Decode STRING which is encoded in CODING-SYSTEM, and return the result.
See `decode-coding-string'; NOCOPY and BUFFER are its optional arguments."
    (if (and (not nocopy) (not buffer) (stringp string)
             (or (eq coding-system 'utf-8-unix)
                 (and (eq coding-system 'utf-8)
                      (not (string-search "\n" string))
                      (not (string-search "\r" string)))))
        ;; The common case: no line end to detect or to convert.
        (let ((text (emacs-cc-coding-4--decode-next
                     ;; A multibyte string is decoded from its internal
                     ;; bytes, so raw bytes in it form characters again.
                     (if (multibyte-string-p string)
                         (string-as-unibyte string)
                       string)
                     'utf-8-unix)))
          (setq last-coding-system-used coding-system)
          (if (eq text string) (copy-sequence text) text))
    (setq buffer (emacs-cc-coding-4--destination string coding-system buffer))
    ;; The decoders of coding.c read an eight-bit character of a multibyte
    ;; string as its byte.
    (when (and coding-system (stringp string) (multibyte-string-p string)
               (string-match-p "[^[:ascii:]]" string)
               (eq (length string) (length (string-as-unibyte string))))
      (setq string (string-as-unibyte string)))
    (let ((text
           (cond ((not (stringp string)) nil)
                 ;; The common case: no line end to detect or to convert.  The
                 ;; process drain passes NOCOPY for every output chunk.
                 ((and (not buffer)
                       (or (eq coding-system 'utf-8-unix)
                           (and (eq coding-system 'utf-8)
                                (not (string-search "\n" string))
                                (not (string-search "\r" string)))))
                  (let ((text (emacs-cc-coding-4--decode-next
                     ;; A multibyte string is decoded from its internal
                     ;; bytes, so raw bytes in it form characters again.
                     (if (multibyte-string-p string)
                         (string-as-unibyte string)
                       string)
                     'utf-8-unix)))
                    (setq last-coding-system-used coding-system)
                    (cond (nocopy (emacs-cc-coding-4--identity string text t))
                          ((eq text string)
                           (string-to-multibyte (copy-sequence text)))
                          (t text))))
                 (coding-system
                  (emacs-cc-coding-4--decode-text
                   string coding-system nocopy buffer))
                 (t (setq last-coding-system-used 'no-conversion)
                    (if nocopy string (copy-sequence string))))))
      (cond ((null text)
             (emacs-cc-coding-4--decode-next string coding-system nocopy))
            ((not buffer) text)
            (t (with-current-buffer buffer (save-excursion (insert text)))
               (length text))))))
  (defun emacs-cc-coding-4--encode-text (string coding nocopy whole)
    "Encode STRING by CODING; return nil for a system not handled here.
NOCOPY and WHOLE are as for `emacs-cc-coding-4--decode-text'."
    (let* ((base (emacs-cc-coding-4--base coding))
           (attrs (and base (emacs-cc-coding-4--attrs coding)))
           (type (and attrs (emacs-cc-coding-4--attr attrs 'type)))
           (same (and base (emacs-cc-coding-4--identity-p
                            coding string t whole)))
           (pre-write (and base (not same)
                           (emacs-cc-coding-4--conversion coding 'pre-write)))
           (source (if pre-write
                       (emacs-cc-coding-5--pre-write pre-write string)
                     string))
           (bytes
            (cond
             (same (if nocopy string (string-as-unibyte (copy-sequence string))))
             ((eq type 'charset)
              (emacs-cc-coding-4--encode source coding attrs))
             ((eq type 'emacs-mule)
              (emacs-coding-mule--encode source coding attrs nocopy whole))
             (attrs (emacs-cc-coding-5--encode source coding attrs))
             ((or (memq base '(raw-text no-conversion))
                  (eq (and base (coding-system-base coding)) 'no-conversion-multibyte))
              (emacs-cc-coding-4--eol-encode (string-as-unibyte source) coding))
             ;; Encoding with a system that only says how to detect writes
             ;; UTF-8 with its line ends.
             (base
              (concat (if (memq base '(utf-8-with-signature utf-8-auto))
                          (unibyte-string #xEF #xBB #xBF)
                        "")
                      (emacs-cc-coding-4--encode-next
                       (emacs-cc-coding-3--eol-encode
                        source (emacs-cc-coding-4--eol coding))
                       'utf-8-unix t))))))
      ;; The encoders report the name as given.
      (when bytes (setq last-coding-system-used coding))
      (cond ((or (null bytes) (eq bytes string)) bytes)
            ((and nocopy (equal bytes string)) string)
            ((text-properties-at 0 bytes) (substring-no-properties bytes))
            (t bytes))))
  (defun emacs-cc-coding-4--encode-coding-string
      (string coding-system &optional nocopy buffer)
    "Encode STRING to CODING-SYSTEM, and return the result.
See `encode-coding-string'; NOCOPY and BUFFER are its optional arguments."
    (setq buffer (emacs-cc-coding-4--destination string coding-system buffer))
    (let ((bytes
           (cond ((not (stringp string)) nil)
                 (coding-system
                  (emacs-cc-coding-4--encode-text
                   string coding-system nocopy buffer))
                 (t (setq last-coding-system-used 'no-conversion)
                    (if nocopy string (copy-sequence string))))))
      (cond ((null bytes)
             (emacs-cc-coding-4--encode-next string coding-system nocopy))
            ((not buffer) bytes)
            (t (with-current-buffer buffer (save-excursion (insert bytes)))
               (length bytes)))))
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
