;;; emacs-cc-coding-5.el --- coding.c converters for ISO-2022, SJIS, Big5, UTF-16 -*- lexical-binding: t; -*-

;; Port of GNU Emacs 31.1 src/coding.c: the converters for coding systems of
;; type `iso-2022', `shift-jis', `big5' and `utf-16' (decode_coding_XXX with its charset
;; and composition annotations, encode_coding_XXX with designation and
;; invocation), translation tables, and the pre-write and post-read
;; conversion functions.  The registry is emacs-cc-coding-1.el, the
;; `charset' converters are emacs-cc-coding-4.el, detection is
;; emacs-cc-coding-6.el, and the charsets are emacs-cc-charset-*.el.
;;
;; The source of a decoder is a unibyte string, or a vector for a multibyte
;; string that holds more than ASCII: a byte stands for itself and a
;; character that is not a byte for its negated code (ONE_MORE_BYTE).

;;; Code:

(defvar emacs-cc-charset--id-ascii)
(defvar emacs-cc-charset--id-jisx0201-roman)
(defvar emacs-cc-charset--id-jisx0208)
(defvar emacs-cc-charset--id-jisx0208-1978)
(defvar emacs-cc-charset--iso)
(defvar emacs-cc-charset--iso-2022-list)
(defvar emacs-cc-charset--table)
(defvar emacs-cc-charset--tick)
(defvar emacs-cc-coding--attr-slots)
(defvar emacs-cc-coding--big5-system)
(defvar emacs-cc-coding--sjis-system)
(defvar emacs-cc-coding--tick)
(defvar enable-character-translation)
(defvar inhibit-eol-conversion)

(defvar emacs-cc-coding-5--more nil
  "Non-nil if the text converted now may go on (no CODING_MODE_LAST_BLOCK).
`write-region' never says that its text ends, so the file does not end with
an ISO-2022 reset sequence.")

(defvar emacs-cc-coding-5--carry nil
  "Non-nil while decoding one chunk of a process's output.
It is then a vector [TAIL ISO-STATE STARTED]: the decoders leave in TAIL the bytes
of a character the chunk ends inside, and keep in ISO-STATE the ISO-2022
designations and invocation for the next chunk (read_process_output).")

(defun emacs-cc-coding-5--tail (src i)
  "Keep the units of SRC from I on for the next chunk."
  (let ((bytes nil) (n (length src)))
    (while (< i n)
      (push (logand (abs (aref src i)) 255) bytes)
      (setq i (1+ i)))
    (aset emacs-cc-coding-5--carry 0
          (apply #'unibyte-string (nreverse bytes)))))
(defvar nelisp--tp-string-properties)
(defvar standard-translation-table-for-decode)
(defvar standard-translation-table-for-encode)

(declare-function emacs-cc-charset--decode "emacs-cc-charset-2")
(declare-function emacs-cc-charset--encode "emacs-cc-charset-2")
(declare-function emacs-cc-charset--from-id "emacs-cc-charset-1")
(declare-function emacs-cc-charset--iso-index "emacs-cc-charset-1")
(declare-function emacs-cc-charset--name "emacs-cc-charset-1")
(declare-function emacs-cc-coding--get-spec "emacs-cc-coding-1")
(declare-function emacs-cc-coding-4--attr "emacs-cc-coding-4")
(declare-function emacs-cc-coding-4--cs "emacs-cc-coding-4")
(declare-function emacs-cc-coding-4--detect-eol "emacs-cc-coding-4")
(declare-function emacs-cc-coding-4--decode-text "emacs-cc-coding-4")
(declare-function emacs-cc-coding-4--encode-text "emacs-cc-coding-4")
(declare-function emacs-cc-coding-4--eol "emacs-cc-coding-4")
(declare-function emacs-cc-coding-4--eol-name "emacs-cc-coding-4")

;; CODING_ISO_FLAG_XXX.
(eval-and-compile
  (defconst emacs-cc-coding-5--flags
    '((long-form . #x1) (reset-at-eol . #x2) (reset-at-cntl . #x4)
      (seven-bits . #x8) (locking-shift . #x10) (single-shift . #x20)
      (designation . #x40) (revision . #x80) (direction . #x100)
      (init-at-bol . #x200) (designate-at-bol . #x400) (safe . #x800)
      (composition . #x2000) (use-roman . #x8000) (use-oldjis . #x10000)
      (level-4 . #x20000) (full-support . #x100000))
    "The ISO-2022 flag bits of coding.c.")
  (defmacro emacs-cc-coding-5--flag (flags name)
    "Return non-nil if FLAGS has the bit NAME."
    (list '/= 0 (list 'logand flags
                      (cdr (assq name emacs-cc-coding-5--flags))))))

;;;; --- charset information ----------------------------------------------

(defvar emacs-cc-coding-5--infos nil
  "Cons of a charset tick and a vector, by charset ID, of information vectors.
See `emacs-cc-coding-5--info'.")

(defun emacs-cc-coding-5--info (id)
  "Return what the converters need of the charset ID, as a vector.
Its elements are ID, dimension, whether it has 96 characters a row, the ISO
final byte, the ISO revision, the charset and a cache of decoded codes."
  (unless (eq (car emacs-cc-coding-5--infos) emacs-cc-charset--tick)
    (setq emacs-cc-coding-5--infos
          (cons emacs-cc-charset--tick
                (make-vector (length emacs-cc-charset--table) nil))))
  (or (aref (cdr emacs-cc-coding-5--infos) id)
      (let ((cs (emacs-cc-charset--from-id id)))
        (aset (cdr emacs-cc-coding-5--infos) id
              (vector id
                      (emacs-cc-coding-4--cs cs 'dimension)
                      (let ((value (emacs-cc-coding-4--cs cs 'chars-96)))
                        (and value (not (eql value 0))))
                      (emacs-cc-coding-4--cs cs 'iso-final)
                      (emacs-cc-coding-4--cs cs 'iso-rev)
                      cs
                      (make-hash-table :test 'eql))))))

(defun emacs-cc-coding-5--decode-char (info code)
  "DECODE_CHAR: the character of CODE in the charset of INFO, or -1."
  (or (gethash code (aref info 6))
      (puthash code (emacs-cc-charset--decode (aref info 5) code)
               (aref info 6))))

(defun emacs-cc-coding-5--char-info (char ids)
  "char_charset: return (INFO . CODE) of CHAR in the first charset of IDS."
  (let ((found nil))
    (while (and ids (not found))
      (let* ((cs (emacs-cc-charset--from-id (car ids)))
             (code (emacs-cc-charset--encode cs char)))
        (unless (= code (emacs-cc-coding-4--cs cs 'invalid))
          (setq found (cons (emacs-cc-coding-5--info (car ids)) code)))
        (setq ids (cdr ids))))
    found))

(defun emacs-cc-coding-5--set-attr (attrs slot value)
  "Set SLOT of the coding ATTRS to VALUE."
  (aset attrs (cdr (assq slot emacs-cc-coding--attr-slots)) value))

(defvar emacs-cc-coding-5--states (make-hash-table :test 'eq)
  "Coding attributes -> [TICKS CHARSET-IDS REGISTERS CHAR-CACHE].")

(defun emacs-cc-coding-5--state (attrs)
  "Return what depends only on the coding ATTRS and the charsets, as a vector.
Its elements are the charset tick, the charset IDs, the graphic register
requested for each ID (nil for an ID that is not safe), and a cache from a
character to its (INFO . CODE), or to t if it has none."
  (let ((state (gethash attrs emacs-cc-coding-5--states)))
    (if (and state (eq (aref state 0) emacs-cc-charset--tick))
        state
      ;; setup_iso_safe_charsets.  The table made with the coding system says
      ;; register 0 for each charset, whatever `:designation' asks for; only
      ;; a system for all ISO-2022 charsets gets a new one, when that list of
      ;; charsets has changed.
      (when (and (eq (emacs-cc-coding-4--attr attrs 'type) 'iso-2022)
                 (emacs-cc-coding-5--flag
                  (emacs-cc-coding-4--attr attrs 'iso-flags) full-support)
                 (not (eq (emacs-cc-coding-4--attr attrs 'charset-list)
                          emacs-cc-charset--iso-2022-list)))
        (let ((request (emacs-cc-coding-4--attr attrs 'iso-request))
              (usage (emacs-cc-coding-4--attr attrs 'iso-usage))
              (safe (make-vector (length emacs-cc-charset--table) 255)))
          (dolist (id emacs-cc-charset--iso-2022-list)
            (let ((reg (or (cdr (assq id request))
                           (if (aref (emacs-cc-coding-5--info id) 2)
                               (cdr usage)
                             (car usage)))))
              (when (< reg 4) (aset safe id reg))))
          (emacs-cc-coding-5--set-attr attrs 'charset-list
                                       emacs-cc-charset--iso-2022-list)
          (emacs-cc-coding-5--set-attr attrs 'safe-charsets safe)))
      (let ((safe (emacs-cc-coding-4--attr attrs 'safe-charsets))
            (registers (make-vector (length emacs-cc-charset--table) nil)))
        (dotimes (id (length safe))
          (unless (= (aref safe id) 255) (aset registers id (aref safe id))))
        (puthash attrs
                 (vector emacs-cc-charset--tick
                         (emacs-cc-coding-4--attr attrs 'charset-list)
                         registers
                         (make-hash-table :test 'eql))
                 emacs-cc-coding-5--states)))))

(defun emacs-cc-coding-5--lookup (char state)
  "Return the cached (INFO . CODE) of CHAR for the coding STATE, or nil."
  (let ((found (gethash char (aref state 3))))
    (unless found
      (setq found (or (emacs-cc-coding-5--char-info char (aref state 1)) t))
      (puthash char found (aref state 3)))
    (if (eq found t) nil found)))

;;;; --- translation tables ------------------------------------------------

(defun emacs-cc-coding-5--translation (attrs encode)
  "get_translation_table: the char-tables for ATTRS, as a list.
ENCODE says which direction to look at."
  (when (or (not (boundp 'enable-character-translation))
            enable-character-translation)
    (let* ((table (emacs-cc-coding-4--attr
                   attrs (if encode 'encode-tbl 'decode-tbl)))
           (standard (if encode
                         (bound-and-true-p standard-translation-table-for-encode)
                       (bound-and-true-p standard-translation-table-for-decode)))
           (tables (cond ((null table) nil)
                         ((consp table) table)
                         (t (list table))))
           (result nil))
      (dolist (each (append tables (list standard)))
        (when (and each (symbolp each))
          (setq each (get each 'translation-table)))
        (when (char-table-p each) (push each result)))
      (nreverse result))))

(defun emacs-cc-coding-5--match-translation (rules chars)
  "get_translation: apply the first of RULES that matches the list CHARS.
Each rule is (FROM-VECTOR . TO).  Return (TO . LENGTH-OF-FROM) or nil."
  (let ((found nil))
    (while (and rules (not found))
      (let* ((from (append (car (car rules)) nil))
             (tail chars) (n 0))
        (while (and from tail (eql (car from) (car tail)))
          (setq from (cdr from) tail (cdr tail) n (1+ n)))
        (unless from (setq found (cons (cdr (car rules)) n))))
      (setq rules (cdr rules)))
    found))

(defun emacs-cc-coding-5--translate (chars tables)
  "Translate the list CHARS through the char-tables TABLES."
  (if (null tables)
      chars
    (let ((out nil))
      (while chars
        (let ((char (car chars)) (trans nil) (rest tables) (n 1))
          (while rest
            (setq trans (aref (car rest) char) rest (cdr rest))
            (cond ((characterp trans) (setq char trans trans nil))
                  (trans (setq rest nil))))
          (when (consp trans)
            (let ((match (emacs-cc-coding-5--match-translation trans chars)))
              (setq trans (car match) n (or (cdr match) 1))))
          (cond ((vectorp trans)
                 (mapc (lambda (each) (push each out)) trans))
                (t (push (if (integerp trans) trans char) out)))
          (setq chars (nthcdr n chars))))
      (nreverse out))))

;;;; --- decoding -----------------------------------------------------------

(defun emacs-cc-coding-5--source (string)
  "Return the units of STRING for a decoder: STRING itself or a vector."
  (if (or (not (multibyte-string-p string))
          (= (length string) (string-bytes string)))
      string
    (vconcat (mapcar (lambda (char)
                       (cond ((< char #x80) char)
                             ((>= char #x3FFF80) (- char #x3FFF00))
                             (t (- char))))
                     string))))

(defun emacs-cc-coding-5--raw (unit)
  "Return the character that stands for the source UNIT kept as it is."
  (cond ((< unit 0) (- unit))
        ((< unit #x80) unit)
        (t (+ unit #x3FFF00))))

(defun emacs-cc-coding-5--sjis-to-jis (code)
  "SJIS_TO_JIS."
  (let ((s1 (ash code -8)) (s2 (logand code 255)))
    (if (>= s2 #x9F)
        (logior (ash (- (* 2 s1) (if (>= s1 #xE0) #x160 #xE0)) 8) (- s2 #x7E))
      (logior (ash (- (* 2 s1) (if (>= s1 #xE0) #x161 #xE1)) 8)
              (- s2 (if (>= s2 #x7F) #x20 #x1F))))))

(defun emacs-cc-coding-5--sjis-to-jis2 (code)
  "SJIS_TO_JIS2, for the second plane of JIS X 0213."
  (let ((s1 (ash code -8)) (s2 (logand code 255)))
    (if (>= s2 #x9F)
        (logior (ash (cond ((= s1 #xF0) #x28) ((= s1 #xF1) #x24)
                           ((= s1 #xF2) #x2C) ((= s1 #xF3) #x2E)
                           (t (+ #x6E (* 2 (- s1 #xF4)))))
                     8)
                (- s2 #x7E))
      (logior (ash (cond ((<= s1 #xF2) (+ #x21 (* 2 (- s1 #xF0))))
                         ((<= s1 #xF4) (+ #x2D (* 2 (- s1 #xF3))))
                         (t (+ #x6F (* 2 (- s1 #xF5)))))
                   8)
              (- s2 (if (>= s2 #x7F) #x20 #x1F))))))

(defun emacs-cc-coding-5--jis-to-sjis (code)
  "JIS_TO_SJIS."
  (let ((j1 (ash code -8)) (j2 (logand code 255)))
    (if (= (logand j1 1) 1)
        (logior (ash (+ (/ j1 2) (if (< j1 #x5F) #x71 #xB1)) 8)
                (+ j2 (if (>= j2 #x60) #x20 #x1F)))
      (logior (ash (+ (/ j1 2) (if (< j1 #x5F) #x70 #xB0)) 8)
              (+ j2 #x7E)))))

(defun emacs-cc-coding-5--jis-to-sjis2 (code)
  "JIS_TO_SJIS2, for the second plane of JIS X 0213."
  (let ((j1 (ash code -8)) (j2 (logand code 255)))
    (if (= (logand j1 1) 1)
        (logior (ash (cond ((<= j1 #x25) (+ #xF0 (/ (- j1 #x21) 2)))
                           ((<= j1 #x2F) (+ #xF3 (/ (- j1 #x2D) 2)))
                           (t (+ #xF5 (/ (- j1 #x6F) 2))))
                     8)
                (+ j2 (if (>= j2 #x60) #x20 #x1F)))
      (logior (ash (cond ((= j1 #x28) #xF0) ((= j1 #x24) #xF1)
                         ((= j1 #x2C) #xF2) ((= j1 #x2E) #xF3)
                         (t (+ #xF4 (/ (- j1 #x6E) 2))))
                   8)
              (+ j2 #x7E)))))

(defun emacs-cc-coding-5--decode-pairs (src size attrs dos)
  "decode_coding_sjis and decode_coding_big5 over the units SRC.
SIZE is the number of source bytes, ATTRS the coding attributes; DOS says
that the coding system ends lines with CR LF.
Return (CHARS RUNS), where a run (FROM TO . CHARSET-ID) is a `charset'
annotation."
  (let* ((big5 (eq (emacs-cc-coding-4--attr attrs 'type) 'big5))
         (infos (mapcar #'emacs-cc-coding-5--info
                        (emacs-cc-coding-4--attr attrs 'charset-list)))
         (roman (nth 0 infos))
         (kana (and (not big5) (nth 1 infos)))
         (kanji (nth (if big5 1 2) infos))
         (kanji2 (and (not big5) (nth 3 infos)))
         (ascii emacs-cc-charset--id-ascii)
         (n (length src)) (i 0) (base 0) (pending nil) (done nil)
         ;; The decoders work through a buffer of this many entries, and end
         ;; an annotation where the buffer is full.
         (limit (- (min (+ size 16) #x4000) 10))
         (used 0) (emitted 0) (offset 0) (last-id ascii) (last-offset 0)
         (out nil) (runs nil))
    (while (not done)
      (when (>= used limit)
        (unless (= last-id ascii)
          (push (cons (- emitted (- offset last-offset)) (cons emitted last-id))
                runs))
        (when pending (setq i (1- i) pending nil))
        (setq used 0 offset emitted last-offset emitted last-id ascii))
      (setq base i)
      (let ((c nil) (trail nil) (info nil))
        (cond (pending (setq c pending pending nil))
              ((< i n) (setq c (aref src i) i (1+ i))))
        (cond
         ((null c) (setq done t))
         ((< c 0))
         ((< c #x80)
          (setq info roman)
          (when (and dos (= c ?\r))
            (if (< i n)
                (setq pending (aref src i) i (1+ i))
              (setq done t))))
         ((if big5 (<= #xA1 c #xFE)
            (or (<= #x81 c #x9F) (<= #xE0 c #xEF)
                (and kanji2 (<= #xF0 c #xFC))))
          (if (>= i n)
              (setq done t)
            (setq trail (aref src i) i (1+ i))
            (when (and (<= #x40 trail)
                       (if big5 (or (<= trail #x7E) (<= #xA1 trail #xFE))
                         (and (/= trail #x7F) (<= trail #xFC))))
              (setq trail (logior (ash c 8) trail))
              (cond (big5 (setq info kanji c trail))
                    ((<= c #xEF)
                     (setq info kanji c (emacs-cc-coding-5--sjis-to-jis trail)))
                    (t
                     (setq info kanji2
                           c (emacs-cc-coding-5--sjis-to-jis2 trail)))))))
         ((and kana (<= #xA1 c #xDF))
          (setq info kana c (logand c #x7F))))
        (cond
         (done (setq i base))
         (info
          (let ((id (aref info 0)))
            (unless (or (= id ascii) (= id last-id))
              (unless (= last-id ascii)
                (push (cons (- emitted (- offset last-offset))
                            (cons emitted last-id))
                      runs)
                (setq used (+ used 4)))
              (setq last-id id last-offset offset))
            (unless (and (= id ascii) (< c #x80))
              (setq c (emacs-cc-coding-5--decode-char info c))))
          ;; A code without a character leaves an empty annotation.
          (when (>= c 0) (push c out) (setq emitted (1+ emitted)))
          (setq used (1+ used) offset (1+ offset)))
         ;; invalid_code
         ((>= base n) (setq done t i base))
         (t
          (setq c (aref src base) i (1+ base))
          ;; BYTE8_TO_CHAR even for ASCII.
          (push (if (< c 0) (- c) (+ c #x3FFF00)) out)
          (setq emitted (1+ emitted) used (1+ used) offset (1+ offset))))))
    (unless (= last-id ascii)
      (push (cons (- emitted (- offset last-offset)) (cons emitted last-id))
            runs))
    (when (and emacs-cc-coding-5--carry (< i n))
      (emacs-cc-coding-5--tail src i)
      (setq i n))
    (while (< i n)
      (push (emacs-cc-coding-5--raw (aref src i)) out)
      (setq i (1+ i)))
    (list (nreverse out) runs)))

(defun emacs-cc-coding-5--designate (st reg dimension chars-96 final)
  "DECODE_DESIGNATION: put the charset FINAL into register REG of ST.
Return nil, or `bad' if the escape sequence is to be kept."
  (let ((id (if (and (<= ?0 final) (< final 128))
                (aref emacs-cc-charset--iso
                      (emacs-cc-charset--iso-index
                       dimension (if chars-96 1 0) final))
              -1))
        (flags (aref st 11)))
    (aset st 5 reg)
    (if (or (< id 0) (null (aref (aref st 10) id)))
        (progn (aset st reg -2) 'bad)
      (let ((prev (aref st reg)))
        (cond ((and (= id emacs-cc-charset--id-jisx0201-roman)
                    (emacs-cc-coding-5--flag flags use-roman))
               (setq id emacs-cc-charset--id-ascii))
              ((and (= id emacs-cc-charset--id-jisx0208-1978)
                    (emacs-cc-coding-5--flag flags use-oldjis))
               (setq id emacs-cc-charset--id-jisx0208)))
        (aset st reg id)
        (and (= prev -2) (= id emacs-cc-charset--id-ascii) 'bad)))))

(defun emacs-cc-coding-5--escape (st src c)
  "Interpret the escape sequence whose byte after ESC is C.
ST holds the decoder's state; its element 6 is the index of the next unit of
SRC.  Return nil if the sequence is done, `short' if SRC ends in it, `bad' if
it is invalid, a list of characters to keep, or the information vector of the
charset of the byte left in element 7."
  (catch 'emacs-cc-coding-5--escape
    (let* ((n (length src))
           (flags (aref st 11))
           (next (lambda ()
                   (let ((i (aref st 6)))
                     (when (>= i n)
                       (throw 'emacs-cc-coding-5--escape 'short))
                     (aset st 6 (1+ i))
                     (aref src i))))
           (bad (lambda () (throw 'emacs-cc-coding-5--escape 'bad))))
      ;; The revision of the following charset.
      (while (= c ?&)
        (setq c (funcall next))
        (unless (<= ?@ c ?~) (funcall bad))
        (unless (= (funcall next) 27) (funcall bad))
        (setq c (funcall next)))
      (cond
       ((memq c '(?n ?o))
        (let ((reg (if (= c ?n) 2 3)))
          (if (or (not (emacs-cc-coding-5--flag flags locking-shift))
                  (< (aref st reg) 0))
              'bad
            (aset st 4 reg)
            (aset st 5 0)
            nil)))
       ((memq c '(?N ?O))
        (let ((id (aref st (if (= c ?N) 2 3))))
          (when (or (not (emacs-cc-coding-5--flag flags single-shift))
                    (< id 0))
            (funcall bad))
          (setq c (funcall next))
          (when (or (< c #x20) (and (>= c #x80) (< c #xA0))
                    (and (not (emacs-cc-coding-5--flag flags seven-bits))
                         (if (emacs-cc-coding-5--flag flags level-4)
                             (>= c #x80)
                           (< c #x80))))
            (funcall bad))
          (aset st 7 c)
          (emacs-cc-coding-5--info id)))
       ((= c ?\[)
        ;; The direction itself has no effect on the decoded text.
        (unless (emacs-cc-coding-5--flag flags direction) (funcall bad))
        (setq c (funcall next))
        (unless (= c ?\])
          (unless (and (memq c '(?0 ?1 ?2)) (= (funcall next) ?\]))
            (funcall bad)))
        nil)
       ((= c ?%)
        (setq c (funcall next))
        (cond
         ((= c ?/)
          (let* ((dim (funcall next))
                 (m (if (<= ?0 dim ?4) (funcall next) (funcall bad)))
                 (l (if (>= m 128) (funcall next) (funcall bad))))
            (when (< l 128) (funcall bad))
            (aset st 8 (+ (* 128 (- m 128)) (- l 128)))
            (list 27 ?% ?/ dim (+ m #x3FFF00) (+ l #x3FFF00))))
         ((= c ?G) (aset st 9 t) (list 27 ?% ?G))
         (t 'bad)))
       ((not (emacs-cc-coding-5--flag flags designation)) 'bad)
       ((= c ?$)
        (setq c (funcall next))
        (cond ((<= ?@ c ?B) (emacs-cc-coding-5--designate st 0 2 nil c))
              ((<= #x28 c #x2B)
               (emacs-cc-coding-5--designate st (- c #x28) 2 nil (funcall next)))
              ((<= #x2C c #x2F)
               (emacs-cc-coding-5--designate st (- c #x2C) 2 t (funcall next)))
              (t 'bad)))
       ((<= #x28 c #x2B)
        (emacs-cc-coding-5--designate st (- c #x28) 1 nil (funcall next)))
       ((<= #x2C c #x2F)
        (emacs-cc-coding-5--designate st (- c #x2C) 1 t (funcall next)))
       (t 'bad)))))

;; A composition being read is a vector: the byte that started it, the state
;; (1 = a character is due, 2 = a rule, 3 = a component character, 4 = a
;; component rule), the reversed items, the number of characters and of
;; component characters.  An item is a character, a rule (CODE . BYTES), or t
;; between the components and the characters.

(defun emacs-cc-coding-5--composition-source (cmp)
  "finish_composition: the characters CMP was read from, as a list."
  (let ((out (list (aref cmp 0) 27)))
    (dolist (item (reverse (aref cmp 2)))
      (cond ((consp item)
             (dolist (byte (cdr item)) (push byte out)))
            ((eq item t) (push 27 out) (push ?0 out))
            (t (push item out))))
    (nreverse out)))

(defun emacs-cc-coding-5--composition-extra (cmp)
  "Return how many characters finish_composition says CMP is long."
  (let ((count (aref cmp 3)))
    (dolist (item (aref cmp 2))
      (cond ((consp item) (setq count (+ count (length (cdr item)))))
            ((eq item t) (setq count (+ count 2)))))
    count))

(defun emacs-cc-coding-5--composition-components (cmp)
  "produce_composition: the COMPONENTS of the finished composition CMP."
  (unless (= (aref cmp 0) ?0)
    (let ((items (reverse (aref cmp 2))) (out nil) (rules nil))
      (while (and items (not (eq (car items) t)))
        (let ((item (pop items)))
          (when (consp item) (setq rules t))
          (push (if (consp item) (logand (car item) #xFF) item) out)))
      (setq out (nreverse out))
      (if rules (vconcat out) (apply #'string out)))))

(defun emacs-cc-coding-5--composition-text (cmp)
  "Return the reversed characters that the composition CMP covers."
  (let ((items (aref cmp 2)) (out nil))
    (while (and items (not (eq (car items) t)))
      (unless (consp (car items)) (push (car items) out))
      (setq items (cdr items)))
    (nreverse out)))

(defun emacs-cc-coding-5--composition-rule (st src c)
  "DECODE_COMPOSITION_RULE: return (RULE . BYTES) for the byte C.
Return `bad' for an invalid rule and `short' if SRC ends in it.  ST is the
decoder's state."
  (let ((rule (- c 32)))
    (cond
     ((< rule 0) 'bad)
     ((< rule 81)
      (let ((gref (/ rule 9)) (nref (% rule 9)))
        (cons (+ (* 12 (if (= gref 4) 10 gref)) (if (= nref 4) 10 nref))
              (list c))))
     ((>= (aref st 6) (length src)) 'short)
     (t
      (let* ((b (aref src (aref st 6)))
             (gref (- rule 81)) (nref (- b 32)))
        (aset st 6 (1+ (aref st 6)))
        (if (and (< gref 12) (<= 0 nref) (< nref 12))
            (cons (+ #x100 (* 12 gref) nref) (list c b))
          'bad))))))

(defun emacs-cc-coding-5--decode-iso (src size attrs dos)
  "decode_coding_iso_2022 over the units SRC, SIZE bytes long.
ATTRS are the coding attributes; DOS says that lines end with CR LF.
Return (CHARS RUNS COMPOSITIONS): the characters, the `charset' annotations
\(FROM TO . CHARSET-ID) and the compositions (FROM TO . COMPONENTS)."
  (let* ((initial (emacs-cc-coding-4--attr attrs 'iso-initial))
         (flags (emacs-cc-coding-4--attr attrs 'iso-flags))
         (seven (emacs-cc-coding-5--flag flags seven-bits))
         (ascii emacs-cc-charset--id-ascii)
         (ascii-info (emacs-cc-coding-5--info ascii))
         ;; 0-3: designations; 4: the register invoked to plane 0; 5: the
         ;; register whose designation or invocation changed; 6: index;
         ;; 7: byte of a single-shifted character; 8: length left of an
         ;; extended segment; 9: in embedded UTF-8; 10: safe charsets.
         (st (vector (aref initial 0) (aref initial 1)
                     (aref initial 2) (aref initial 3)
                     0 nil 0 0 0 nil
                     (aref (emacs-cc-coding-5--state attrs) 2) flags))
         (info0 nil) (info1 nil)
         (n (length src)) (i 0) (base 0) (pending nil) (done nil)
         (limit (- (min (+ size 16) #x4000) 15))
         (used 0) (emitted 0) (offset 0) (last-id ascii) (last-offset 0)
         (cmp nil) (out nil) (runs nil) (comps nil))
    (let ((kept (and emacs-cc-coding-5--carry
                     (aref emacs-cc-coding-5--carry 1))))
      (when kept
        (dotimes (k 5) (aset st k (aref kept k)))))
    ;; The charsets in the planes for the bytes below and above 128.
    (let ((id0 (if (>= (aref st 4) 0) (aref st (aref st 4)) -1)))
      (when (>= id0 0) (setq info0 (emacs-cc-coding-5--info id0))))
    (when (and (not seven) (>= (aref st 1) 0))
      (setq info1 (emacs-cc-coding-5--info (aref st 1))))
    (while (not done)
      (when (>= used limit)
        ;; The buffer is full: produce_chars and produce_annotation.
        (cond (cmp
               (dolist (char (emacs-cc-coding-5--composition-source cmp))
                 (push char out) (setq emitted (1+ emitted)))
               (setq cmp nil))
              ((/= last-id ascii)
               (push (cons (- emitted (- offset last-offset))
                           (cons emitted last-id))
                     runs)))
        (when pending (setq i (1- i) pending nil))
        (setq used 0 offset emitted last-offset emitted last-id ascii))
      (setq base i)
      (let ((c nil)
            ;; nil: nothing more to do; `bad', `short', or the information
            ;; vector of the charset of C.
            (act nil))
        (cond (pending (setq c pending pending nil))
              ((< i n) (setq c (aref src i) i (1+ i)))
              (t (setq act 'short)))
        (cond
         ((eq act 'short))
         ((< c 0) (setq act 'bad))
         ((> (aref st 8) 0)
          (push (emacs-cc-coding-5--raw c) out)
          (setq emitted (1+ emitted) offset (1+ offset) used (1+ used))
          (aset st 8 (1- (aref st 8))))
         ((aref st 9)
          (if (and (= c 27) (>= (1+ i) n))
              (setq act 'short)
            (push (emacs-cc-coding-5--raw c) out)
            (setq emitted (1+ emitted) offset (1+ offset) used (1+ used))
            (when (and (= c 27) (eql (aref src i) ?%)
                       (eql (aref src (1+ i)) ?@))
              (push ?% out) (push ?@ out)
              (setq i (+ i 2) emitted (+ emitted 2) offset (+ offset 2)
                    used (+ used 2))
              (aset st 9 nil))))
         ((and cmp (/= c 27) (memq (aref cmp 1) '(2 4)))
          (aset st 6 i)
          (let ((rule (emacs-cc-coding-5--composition-rule st src c)))
            (setq i (aref st 6))
            (if (symbolp rule)
                (setq act rule)
              (aset cmp 2 (cons rule (aref cmp 2)))
              (aset cmp 1 (1- (aref cmp 1)))
              (setq used (+ used 2)))))
         ((and (< #x20 c) (< c #x7F)) (setq act (or info0 ascii-info)))
         ((>= c #xA0)
          (setq act (cond ((null info1) 'bad)
                          ((and (or (= c #xA0) (= c #xFF))
                                (not (aref info1 2)))
                           'bad)
                          (t info1))))
         ((or (= c #x20) (= c #x7F))
          (setq act (if (and info0 (aref info0 2)) info0 ascii-info)))
         ((memq c '(27 #x8E #x8F #x9B #x19))
          (let ((kind c))
            (cond
             ((= c 27)
              (if (< i n)
                  (setq c (aref src i) i (1+ i))
                (setq act 'short)))
             ((= c #x9B) (setq c ?\[))
             ((not (emacs-cc-coding-5--flag flags single-shift))
              (setq act 'bad))
             ((and (= c #x19) (not seven)) (setq act 'bad))
             (t (setq c (if (= c #x8F) ?O ?N))))
            (cond
             (act)
             ((and (= kind 27) (memq c '(?0 ?1 ?2 ?3 ?4)))
              (cond
               ((not (emacs-cc-coding-5--flag flags composition))
                (setq act 'bad))
               ((= c ?1)
                (cond
                 ((null cmp) (setq act 'bad))
                 ((or (= (aref cmp 3) 0)
                      (eq (= (aref cmp 1) 1) (= (aref cmp 0) ?2)))
                  (setq act 'bad))
                 (t
                  (let ((from emitted))
                    (dolist (char (emacs-cc-coding-5--composition-text cmp))
                      (push char out) (setq emitted (1+ emitted)))
                    (push (cons from
                                (cons emitted
                                      (emacs-cc-coding-5--composition-components
                                       cmp)))
                          comps))
                  (setq offset (+ offset (aref cmp 3)) cmp nil))))
               (t
                (unless (= last-id ascii)
                  (push (cons (- emitted (- offset last-offset))
                              (cons emitted last-id))
                        runs)
                  (setq used (+ used 4) last-id ascii last-offset offset))
                (if (and (= c ?0) cmp
                         (or (and (= (aref cmp 1) 3) (= (aref cmp 0) ?3))
                             (and (= (aref cmp 1) 4) (= (aref cmp 0) ?4))))
                    (progn (aset cmp 2 (cons t (aref cmp 2)))
                           (aset cmp 1 1)
                           (setq used (+ used 2)))
                  (when cmp
                    (setq offset
                          (+ offset (emacs-cc-coding-5--composition-extra cmp)))
                    (dolist (char (emacs-cc-coding-5--composition-source cmp))
                      (push char out) (setq emitted (1+ emitted))))
                  (setq cmp (vector c (if (<= c ?2) 1 3) nil 0 0)
                        used (+ used 5))))))
             (t
              (aset st 6 i)
              (aset st 5 nil)
              (setq act (emacs-cc-coding-5--escape st src c)
                    i (aref st 6)
                    c (aref st 7))
              (when (consp act)
                (dolist (char act)
                  (push char out)
                  (setq emitted (1+ emitted) used (1+ used)))
                (setq act nil))
              ;; coding.c looks at plane 0 again for a designation to register
              ;; 0, even if another register is the one invoked to it.
              (cond
               ((eql (aref st 5) 0)
                (let ((id (aref st (aref st 4))))
                  (setq info0 (and (>= id 0) (emacs-cc-coding-5--info id)))))
               ((and (eql (aref st 5) 1) (not seven))
                (let ((id (aref st 1)))
                  (setq info1 (and (>= id 0)
                                   (emacs-cc-coding-5--info id))))))))))
         ((or (= c 14) (= c 15))
          (if (or (not (emacs-cc-coding-5--flag flags locking-shift))
                  (and (= c 14) (< (aref st 1) 0)))
              (setq act 'bad)
            (aset st 4 (if (= c 14) 1 0))
            (let ((id0 (aref st (aref st 4))))
              (setq info0 (and (>= id0 0) (emacs-cc-coding-5--info id0))))))
         ((< c #x20)
          (setq act ascii-info)
          (when (and dos (= c ?\r))
            (if (< i n)
                (setq pending (aref src i) i (1+ i))
              (setq act 'short)))
          (when (and cmp (not (eq act 'short)))
            (setq offset (+ offset (emacs-cc-coding-5--composition-extra cmp)))
            (dolist (char (emacs-cc-coding-5--composition-source cmp))
              (push char out) (setq emitted (1+ emitted)))
            (setq cmp nil)))
         (t (setq act 'bad)))
        ;; ACT is a charset: read the rest of the character.
        (when (vectorp act)
          (let ((id (aref act 0)) (dimension (aref act 1)))
            (unless (or cmp (= id ascii) (= id last-id))
              (unless (= last-id ascii)
                (push (cons (- emitted (- offset last-offset))
                            (cons emitted last-id))
                      runs)
                (setq used (+ used 4)))
              (setq last-id id last-offset offset))
            (when (> dimension 1)
              (let ((high (logand c #x80)) (c2 nil) (k 1))
                (while (and (< k dimension) (vectorp act))
                  (if (>= i n)
                      (setq act 'short)
                    (setq c2 (aref src i) i (1+ i))
                    (cond ((or (< c2 #x20) (and (>= c2 #x80) (< c2 #xA0))
                               (/= high (logand c2 #x80)))
                           (setq act 'bad))
                          (t (setq c (logior (ash c 8) c2)))))
                  (setq k (1+ k)))
                ;; coding.c takes the second byte again for the third one.
                (when (and (vectorp act) (= dimension 3))
                  (let ((second (logand (ash c -8) 255)))
                    (setq c (logior (logand c #xFFFF00) second))))))
            (when (vectorp act)
              (unless (and (= id ascii) (< c #x80))
                (setq c (emacs-cc-coding-5--decode-char
                         act (logand c #x7F7F7F))))
              (cond
               ((or (< c 0)
                    (and cmp (>= (aref cmp (if (= (aref cmp 1) 1) 3 4)) 16)))
                (when cmp
                  (setq offset
                        (+ offset (emacs-cc-coding-5--composition-extra cmp)))
                  (dolist (char (emacs-cc-coding-5--composition-source cmp))
                    (push char out) (setq emitted (1+ emitted)))
                  (setq cmp nil))
                (if (>= c 0)
                    (progn
                      (push c out)
                      (setq emitted (1+ emitted) offset (1+ offset)
                            used (1+ used)))
                  (while (< base i)
                    (push (emacs-cc-coding-5--raw (aref src base)) out)
                    (setq base (1+ base) emitted (1+ emitted)
                          offset (1+ offset) used (1+ used)))))
               (cmp
                ;; STORE_COMPOSITION_CHAR
                (aset cmp 2 (cons c (aref cmp 2)))
                (setq used (1+ used))
                (if (= (aref cmp 1) 1)
                    (aset cmp 3 (1+ (aref cmp 3)))
                  (aset cmp 4 (1+ (aref cmp 4))))
                (when (or (= (aref cmp 0) ?2)
                          (and (= (aref cmp 0) ?4) (= (aref cmp 1) 3)))
                  (aset cmp 1 (1+ (aref cmp 1)))))
               (t
                (push c out)
                (setq emitted (1+ emitted) offset (1+ offset)
                      used (1+ used)))))))
        (cond
         ((eq act 'short) (setq done t i base))
         ((eq act 'bad)
          (when cmp
            (setq offset (+ offset (emacs-cc-coding-5--composition-extra cmp)))
            (dolist (char (emacs-cc-coding-5--composition-source cmp))
              (push char out) (setq emitted (1+ emitted)))
            (setq cmp nil))
          (if (>= base n)
              (setq done t i base)
            (push (emacs-cc-coding-5--raw (aref src base)) out)
            (setq i (1+ base) emitted (1+ emitted) offset (1+ offset)
                  used (1+ used))
            (aset st 4 0)
            (aset st 0 ascii)
            (setq info0 ascii-info))))))
    (cond (cmp
           (dolist (char (emacs-cc-coding-5--composition-source cmp))
             (push char out)))
          ((/= last-id ascii)
           (push (cons (- emitted (- offset last-offset)) (cons emitted last-id))
                 runs)))
    (when emacs-cc-coding-5--carry
      (aset emacs-cc-coding-5--carry 1
            (vector (aref st 0) (aref st 1) (aref st 2) (aref st 3)
                    (aref st 4)))
      (when (< i n)
        (emacs-cc-coding-5--tail src i)
        (setq i n)))
    (while (< i n)
      (push (emacs-cc-coding-5--raw (aref src i)) out)
      (setq i (1+ i)))
    (list (nreverse out) runs comps)))

(defun emacs-cc-coding-5--utf-16-signature (src)
  "Return `little' or `big' for the byte order mark SRC starts with, or nil.
Like detect_coding_utf_16, see none in an odd number of units."
  (and (> (length src) 1) (= (logand (length src) 1) 0)
       (let ((first (aref src 0)) (second (aref src 1)))
         (cond ((and (= first #xFF) (= second #xFE)) 'little)
               ((and (= first #xFE) (= second #xFF)) 'big)))))

(defun emacs-cc-coding-5--decode-utf-16 (src attrs dos)
  "decode_coding_utf_16 over the units SRC.
ATTRS are the coding attributes; DOS says that lines end with CR LF.
Return a list of the list of characters."
  (let* ((n (length src)) (i 0) (done nil) (out nil) (surrogate nil)
         (little (eq (emacs-cc-coding-4--attr attrs 'utf-16-endian) 'little)))
    (when (and (eq (emacs-cc-coding-4--attr attrs 'utf-bom) t)
               ;; Only the first chunk of a stream starts with a mark.
               (not (and emacs-cc-coding-5--carry
                         (aref emacs-cc-coding-5--carry 2)))
               (> n 1)
               (= (aref src 0) (if little #xFF #xFE))
               (= (aref src 1) (if little #xFE #xFF)))
      (setq i 2))
    (while (not done)
      (let ((first (and (< i n) (aref src i)))
            (second (and (< (1+ i) n) (aref src (1+ i)))))
        (cond
         ((null first) (setq done t))
         ((< first 0) (push (- first) out) (setq i (1+ i)))
         ((null second) (setq done t))
         ((< second 0)
          (push (emacs-cc-coding-5--raw first) out)
          (push (- second) out)
          (setq i (+ i 2)))
         (t
          (let ((c (if little (logior (ash second 8) first)
                     (logior (ash first 8) second))))
            (cond
             (surrogate
              (if (<= #xDC00 c #xDFFF)
                  (progn
                    (push (+ #x10000 (ash (- surrogate #xD800) 10)
                             (- c #xDC00))
                          out)
                    (setq surrogate nil))
                ;; A lone one comes out as two characters.
                (push (if little (logand surrogate 255) (ash surrogate -8)) out)
                (push (if little (ash surrogate -8) (logand surrogate 255)) out)
                (if (<= #xD800 c #xDBFF)
                    (setq surrogate c)
                  (push c out))))
             ((<= #xD800 c #xDBFF) (setq surrogate c))
             ((and dos (= c ?\r) (<= n (+ i 3))) (setq done t))
             (t (push c out)))
            (unless done (setq i (+ i 2))))))))
    (when emacs-cc-coding-5--carry
      ;; A high surrogate waits for the other half.
      (when (and surrogate (>= i 2)) (setq i (- i 2)))
      (when (< i n)
        (emacs-cc-coding-5--tail src i)
        (setq i n)))
    (while (< i n)
      (push (emacs-cc-coding-5--raw (aref src i)) out)
      (setq i (1+ i)))
    (list (nreverse out))))

(defun emacs-cc-coding-5--decode-eol (chars eol)
  "Convert the line ends EOL of the list CHARS to LF.
Return (CHARS . REMOVED), the ascending indices of the CRs taken out."
  (cond
   ((eq eol 'mac) (list (mapcar (lambda (c) (if (= c ?\r) ?\n c)) chars)))
   ((eq eol 'dos)
    (let ((i 0) (out nil) (removed nil))
      (while chars
        (if (and (= (car chars) ?\r) (eq (cadr chars) ?\n))
            (push i removed)
          (push (car chars) out))
        (setq i (1+ i) chars (cdr chars)))
      (cons (nreverse out) (nreverse removed))))
   (t (list chars))))

(defun emacs-cc-coding-5--moved (position removed)
  "Return POSITION less the number of indices in REMOVED before it."
  (let ((shift 0))
    (while (and removed (< (car removed) position))
      (setq shift (1+ shift) removed (cdr removed)))
    (- position shift)))

(defun emacs-cc-coding-5--post-read (function text)
  "Run FUNCTION, a `:post-read-conversion', on the decoded TEXT."
  (with-temp-buffer
    (insert text)
    (goto-char (point-min))
    (let ((value (condition-case nil (funcall function (length text))
                   (error nil))))
      (unless (natnump value)
        (signal 'wrong-type-argument (list 'wholenump value))))
    (buffer-string)))

(defun emacs-cc-coding-5--text (chars)
  "Return a new multibyte string of the list CHARS."
  (let ((text (apply #'string chars)))
    (if (multibyte-string-p text) text (string-to-multibyte text))))

(defun emacs-cc-coding-5--decode (string coding attrs)
  "Decode STRING by CODING, whose attributes are ATTRS.
Return (TEXT . USED), the coding system with the line-end type found."
  (let* ((type (emacs-cc-coding-4--attr attrs 'type))
         (src (emacs-cc-coding-5--source string))
         (fixed (emacs-cc-coding-4--eol coding))
         (dos (eq fixed 'dos))
         ;; `utf-16' becomes the system its byte order mark says.
         (systems (and (eq type 'utf-16)
                       (emacs-cc-coding-4--attr attrs 'utf-bom)))
         (order (and (consp systems)
                     (emacs-cc-coding-5--utf-16-signature src)))
         (attrs (if (not order) attrs
                  (setq coding (emacs-cc-coding-4--eol-name
                                (if (eq order 'little)
                                    (car systems)
                                  (cdr systems))
                                fixed))
                  (aref (emacs-cc-coding--get-spec coding) 0)))
         (result (cond
                  ((eq type 'iso-2022)
                   (emacs-cc-coding-5--decode-iso
                    src (string-bytes string) attrs dos))
                  ((eq type 'utf-16)
                   (emacs-cc-coding-5--decode-utf-16 src attrs dos))
                  (t (emacs-cc-coding-5--decode-pairs
                      src (string-bytes string) attrs dos))))
         (chars (emacs-cc-coding-5--translate
                 (car result) (emacs-cc-coding-5--translation attrs nil)))
         (eol (or fixed (emacs-cc-coding-4--detect-eol chars)))
         (converted (emacs-cc-coding-5--decode-eol chars eol))
         (removed (cdr converted))
         (text (emacs-cc-coding-5--text (car converted)))
         (size (length text)))
    (dolist (run (nreverse (nth 1 result)))
      (let ((from (max 0 (emacs-cc-coding-5--moved (car run) removed)))
            (to (min size (emacs-cc-coding-5--moved (cadr run) removed))))
        (when (< from to)
          (put-text-property from to 'charset
                             (emacs-cc-charset--name
                              (emacs-cc-charset--from-id (cddr run)))
                             text))))
    (dolist (comp (nth 2 result))
      (let ((from (emacs-cc-coding-5--moved (car comp) removed))
            (to (min size (emacs-cc-coding-5--moved (cadr comp) removed))))
        (when (< from to)
          (put-text-property from to 'composition
                             (list (cons (- to from) (cddr comp)))
                             text))))
    (cons text (emacs-cc-coding-4--eol-name coding eol))))

;;;; --- encoding -----------------------------------------------------------

(defun emacs-cc-coding-5--encode-source (string coding attrs)
  "consume_chars: the characters of STRING as the encoder of CODING sees them.
Line ends are converted and the translation tables of ATTRS applied."
  (let* ((eol (emacs-cc-coding-4--eol coding))
         (chars (string-to-list
                 (if (multibyte-string-p string) string
                   (string-as-multibyte string))))
         (tables (emacs-cc-coding-5--translation attrs t)))
    (when (and (memq eol '(dos mac)) (string-search "\n" string))
      (let ((out nil))
        (dolist (char chars)
          (cond ((/= char ?\n) (push char out))
                ((eq eol 'mac) (push ?\r out))
                (t (push ?\r out) (push ?\n out))))
        (setq chars (nreverse out))))
    (if tables (emacs-cc-coding-5--translate chars tables) chars)))

(defun emacs-cc-coding-5--unibyte (bytes)
  "Return a unibyte string of the reversed list BYTES."
  (let* ((i (length bytes)) (string (make-string i 0)))
    (dolist (byte bytes)
      (setq i (1- i))
      (aset string i byte))
    (string-as-unibyte string)))

(defun emacs-cc-coding-5--default (attrs state)
  "Return the (INFO . CODE) that replaces an unencodable character.
ATTRS and STATE belong to the coding system."
  (if (and (eq (emacs-cc-coding-4--attr attrs 'type) 'iso-2022)
           (emacs-cc-coding-5--flag (emacs-cc-coding-4--attr attrs 'iso-flags)
                                    safe))
      (cons (emacs-cc-coding-5--info emacs-cc-charset--id-ascii) ??)
    (or (emacs-cc-coding-5--lookup
         (emacs-cc-coding-4--attr attrs 'default-char) state)
        (cons (emacs-cc-coding-5--info emacs-cc-charset--id-ascii) ?\s))))

(defun emacs-cc-coding-5--encode-pairs (string coding attrs)
  "encode_coding_sjis and encode_coding_big5: encode STRING by CODING.
ATTRS are its attributes."
  (let* ((big5 (eq (emacs-cc-coding-4--attr attrs 'type) 'big5))
         (state (emacs-cc-coding-5--state attrs))
         (ids (emacs-cc-coding-4--attr attrs 'charset-list))
         (kana (if big5 -1 (nth 1 ids)))
         (kanji (nth (if big5 1 2) ids))
         (kanji2 (or (and (not big5) (nth 3 ids)) -1))
         (ascii-compat (emacs-cc-coding-4--attr attrs 'ascii-compat))
         (default nil)
         (out nil))
    (dolist (char (emacs-cc-coding-5--encode-source string coding attrs))
      (cond
       ((and (< char #x80) ascii-compat) (push char out))
       ((>= char #x3FFF80) (push (- char #x3FFF00) out))
       (t
        (let* ((found (or (emacs-cc-coding-5--lookup char state)
                          default
                          (setq default
                                (emacs-cc-coding-5--default attrs state))))
               (id (aref (car found) 0)) (code (cdr found)))
          (cond
           ((or (= id kanji)
                (and (= id kanji2)
                     (memq (ash code -8)
                           '(#x21 #x23 #x24 #x25 #x28 #x2C #x2D #x2E #x2F
                             #x6E #x6F #x70 #x71 #x72 #x73 #x74 #x75 #x76
                             #x77 #x78 #x79 #x7A #x7B #x7C #x7D #x7E))))
            (setq code (cond (big5 code)
                             ((= id kanji) (emacs-cc-coding-5--jis-to-sjis code))
                             (t (emacs-cc-coding-5--jis-to-sjis2 code))))
            (push (logand (ash code -8) 255) out)
            (push (logand code 255) out))
           ((= id kana) (push (logior (logand code 255) #x80) out))
           (t (push (logand code #x7F) out)))))))
    (emacs-cc-coding-5--unibyte out)))

(defun emacs-cc-coding-5--designation (st info reg)
  "ENCODE_DESIGNATION: designate the charset INFO to register REG in ST.
Return the reversed escape sequence."
  (let ((flags (aref st 6)) (final (aref info 3)) (out nil))
    (when (and (emacs-cc-coding-5--flag flags revision) (>= (aref info 4) 0))
      (setq out (list (+ ?@ (aref info 4)) ?& 27)))
    (push 27 out)
    (if (= (aref info 1) 1)
        (push (aref (if (aref info 2) ",-./" "()*+") reg) out)
      (push ?$ out)
      (cond ((aref info 2) (push (aref ",-./" reg) out))
            ((or (emacs-cc-coding-5--flag flags long-form)
                 (/= reg 0) (< final ?@) (> final ?B))
             (push (aref "()*+" reg) out))))
    (push final out)
    (aset st reg (aref info 0))
    out))

(defun emacs-cc-coding-5--invoke (st info registers)
  "encode_invocation_designation: make the charset INFO usable in ST.
REGISTERS has the requested register of each charset.  Return the reversed
bytes."
  (let ((id (aref info 0)) (flags (aref st 6)) (reg 0) (out nil))
    (while (and (< reg 4) (/= id (aref st reg))) (setq reg (1+ reg)))
    (when (= reg 4)
      (setq reg (or (aref registers id) 0)
            out (emacs-cc-coding-5--designation st info reg)))
    (unless (or (= (aref st 4) reg) (= (aref st 5) reg))
      (cond
       ((= reg 0) (push 15 out) (aset st 4 0))
       ((= reg 1) (push 14 out) (aset st 4 1))
       ((emacs-cc-coding-5--flag flags single-shift)
        (if (emacs-cc-coding-5--flag flags seven-bits)
            (setq out (cons (if (= reg 2) ?N ?O) (cons 27 out)))
          (push (if (= reg 2) #x8E #x8F) out))
        (aset st 7 t))
       (t (setq out (cons ?n (cons 27 out))) (aset st 4 reg))))
    out))

(defun emacs-cc-coding-5--reset (st initial)
  "ENCODE_RESET_PLANE_AND_REGISTER: bring ST back to the INITIAL designations.
Return the reversed bytes."
  (let ((out nil) (reg 0))
    (unless (= (aref st 4) 0) (push 15 out) (aset st 4 0))
    (while (< reg 4)
      (let ((id (aref initial reg)))
        (when (and (>= id 0) (/= id (aref st reg)))
          (setq out (nconc (emacs-cc-coding-5--designation
                            st (emacs-cc-coding-5--info id) reg)
                           out))))
      (setq reg (1+ reg)))
    out))

(defun emacs-cc-coding-5--line-designations (st chars state request)
  "encode_designation_at_bol: designate what the line starting at CHARS needs.
ST is the encoder's state, STATE the coding system's and REQUEST its alist of
registers.  Return the reversed bytes."
  (let ((wanted (make-vector 4 nil)) (found 0) (out nil))
    (while (and chars (< found 4) (/= (car chars) ?\n))
      (let* ((info (car (emacs-cc-coding-5--lookup (car chars) state)))
             (reg (and info (cdr (assq (aref info 0) request)))))
        (when (and reg (null (aref wanted reg)))
          (aset wanted reg info)
          (setq found (1+ found))))
      (setq chars (cdr chars)))
    (dotimes (reg 4)
      (let ((info (aref wanted reg)))
        (when (and info (/= (aref info 0) (aref st reg)))
          (setq out (nconc (emacs-cc-coding-5--designation st info reg) out)))))
    out))

(defun emacs-cc-coding-5--preferred (string ids)
  "handle_charset_annotation: the `charset' property of each char of STRING.
Return a list with nil, or a charset ID in IDS, for each character, or nil if
STRING has no such property."
  (when (and (multibyte-string-p string)
             (or (get-text-property 0 'charset string)
                 (next-single-property-change 0 'charset string)))
    (let ((pos 0) (size (length string)) (out nil))
      (while (< pos size)
        (let* ((next (or (next-single-property-change pos 'charset string)
                         size))
               (name (get-text-property pos 'charset string))
               (id (and name (symbolp name) (charsetp name)
                        (charset-id-internal name))))
          (unless (memq id ids) (setq id nil))
          (while (< pos next)
            (push id out)
            (setq pos (1+ pos)))))
      (nreverse out))))

(defun emacs-cc-coding-5--encode-iso (string coding attrs)
  "encode_coding_iso_2022: encode STRING by CODING with attributes ATTRS."
  (let* ((initial (emacs-cc-coding-4--attr attrs 'iso-initial))
         (request (emacs-cc-coding-4--attr attrs 'iso-request))
         (flags (emacs-cc-coding-4--attr attrs 'iso-flags))
         (seven (emacs-cc-coding-5--flag flags seven-bits))
         (state (emacs-cc-coding-5--state attrs))
         (registers (aref state 2))
         (ascii emacs-cc-charset--id-ascii)
         (ascii-info (emacs-cc-coding-5--info ascii))
         ;; 0-3: designations; 4, 5: the registers invoked to the two planes;
         ;; 6: flags; 7: whether a single shift is in force.
         (st (vector (aref initial 0) (aref initial 1)
                     (aref initial 2) (aref initial 3)
                     0 (if seven -1 1) flags nil))
         (chars (emacs-cc-coding-5--encode-source string coding attrs))
         (mac (eq (emacs-cc-coding-4--eol coding) 'mac))
         (preferred (and (emacs-cc-coding-5--flag flags designation)
                         (emacs-cc-coding-5--preferred string (aref state 1))))
         (bol (emacs-cc-coding-5--flag flags designate-at-bol))
         (plain (and (emacs-cc-coding-4--attr attrs 'ascii-compat)
                     (not (emacs-cc-coding-5--flag flags designation))
                     (not (emacs-cc-coding-5--flag flags locking-shift))))
         (reset-at-cntl (emacs-cc-coding-5--flag flags reset-at-cntl))
         (default nil)
         (out nil))
    ;; A CR LF for one LF, or a translation, moves the characters.
    (when (and preferred (/= (length preferred) (length chars)))
      (let ((aligned nil) (tail chars))
        (dolist (id preferred)
          (when (and (eql (car tail) ?\r) (eql (cadr tail) ?\n))
            (push id aligned)
            (setq tail (cdr tail)))
          (push id aligned)
          (setq tail (cdr tail)))
        (setq preferred (nreverse aligned))))
    (while chars
      (when bol
        (setq bol nil
              out (nconc (emacs-cc-coding-5--line-designations
                          st chars state request)
                         out)))
      (let ((char (car chars)) (found nil))
        (cond
         ((or (< char #x20) (= char #x7F))
          (cond
           ((or (= char ?\n) (and mac (= char ?\r)))
            (when (emacs-cc-coding-5--flag flags reset-at-eol)
              (setq out (nconc (emacs-cc-coding-5--reset st initial) out)))
            (when (emacs-cc-coding-5--flag flags init-at-bol)
              (dotimes (reg 4) (aset st reg (aref initial reg))))
            (setq bol (emacs-cc-coding-5--flag flags designate-at-bol)))
           (reset-at-cntl
            (setq out (nconc (emacs-cc-coding-5--reset st initial) out))))
          (push char out))
         ((< char #x80)
          (if plain (push char out)
            (setq found (cons ascii-info char))))
         ((>= char #x3FFF80) (push (- char #x3FFF00) out))
         (t
          (setq found
                (or (and (car preferred)
                         (emacs-cc-coding-5--char-info
                          char (list (car preferred))))
                    (emacs-cc-coding-5--lookup char state)
                    default
                    (setq default
                          (emacs-cc-coding-5--default attrs state))))))
        ;; ENCODE_ISO_CHARACTER
        (when found
          (let* ((info (car found)) (code (cdr found))
                 (id (aref info 0)) (two (> (aref info 1) 1)) (todo t))
            (cond ((and (= id ascii) (emacs-cc-coding-5--flag flags use-roman))
                   (setq id emacs-cc-charset--id-jisx0201-roman
                         info (emacs-cc-coding-5--info id)))
                  ((and (= id emacs-cc-charset--id-jisx0208)
                        (emacs-cc-coding-5--flag flags use-oldjis))
                   (setq id emacs-cc-charset--id-jisx0208-1978
                         info (emacs-cc-coding-5--info id))))
            (while todo
              (cond
               ((or (aref st 7)
                    (= id (aref st (aref st 4)))
                    (and (not seven) (= id (aref st 1))))
                (let ((high (cond ((aref st 7) (not seven))
                                  ((= id (aref st (aref st 4))) nil)
                                  (t t))))
                  (aset st 7 nil)
                  (when two
                    (push (if high (logior (logand (ash code -8) 255) #x80)
                            (logand (ash code -8) #x7F))
                          out))
                  (push (if high (logior (logand code 255) #x80)
                          (logand code #x7F))
                        out)
                  (setq todo nil)))
               (t
                (setq out (nconc (emacs-cc-coding-5--invoke st info registers)
                                 out))))))))
      (setq chars (cdr chars) preferred (cdr preferred)))
    (when (and (emacs-cc-coding-5--flag flags reset-at-eol)
               (not emacs-cc-coding-5--more))
      (setq out (nconc (emacs-cc-coding-5--reset st initial) out)))
    (emacs-cc-coding-5--unibyte out)))

(defun emacs-cc-coding-5--encode-utf-16 (string coding attrs)
  "encode_coding_utf_16: encode STRING by CODING with attributes ATTRS."
  (let* ((little (eq (emacs-cc-coding-4--attr attrs 'utf-16-endian) 'little))
         (out (and (emacs-cc-coding-4--attr attrs 'utf-bom)
                   (if little (list #xFE #xFF) (list #xFF #xFE)))))
    (dolist (char (emacs-cc-coding-5--encode-source string coding attrs))
      (when (> char #x10FFFF)
        (setq char (emacs-cc-coding-4--attr attrs 'default-char)))
      (dolist (unit (if (< char #x10000) (list char)
                      (list (+ #xD7C0 (ash char -10))
                            (+ #xDC00 (logand char #x3FF)))))
        (push (if little (logand unit 255) (ash unit -8)) out)
        (push (if little (ash unit -8) (logand unit 255)) out)))
    (emacs-cc-coding-5--unibyte out)))

(defun emacs-cc-coding-5--pre-write (function string)
  "Run FUNCTION, a `:pre-write-conversion', on a copy of STRING.
Return the text it leaves in the buffer it makes current."
  (let ((work (generate-new-buffer " *code-conversion-work*" t)) (last nil))
    (unwind-protect
        (save-current-buffer
          (set-buffer work)
          (set-buffer-multibyte (multibyte-string-p string))
          (setq buffer-undo-list t)
          (insert string)
          (ignore-errors (funcall function (point-min) (point-max)))
          (setq last (current-buffer))
          (save-restriction (widen) (buffer-string)))
      (when (and (buffer-live-p last) (not (eq last work))) (kill-buffer last))
      (kill-buffer work))))

(defun emacs-cc-coding-5--encode (string coding attrs)
  "Encode STRING by CODING, whose attributes are ATTRS."
  (let ((type (emacs-cc-coding-4--attr attrs 'type)))
    (cond ((eq type 'iso-2022)
           (emacs-cc-coding-5--encode-iso string coding attrs))
          ((eq type 'utf-16)
           (emacs-cc-coding-5--encode-utf-16 string coding attrs))
          (t (emacs-cc-coding-5--encode-pairs string coding attrs)))))

;;;; --- regions --------------------------------------------------------------

(defun emacs-cc-coding-5--convert-region (start end coding destination encode)
  "code_convert_region: convert the text from START to END by CODING.
ENCODE says which way.  Replace the text if DESTINATION is nil, return the
result if it is t, and insert it into DESTINATION if that is a buffer."
  (if coding (check-coding-system coding) (setq coding 'no-conversion))
  (unless (or (memq destination '(nil t)) (bufferp destination))
    (signal 'wrong-type-argument (list 'bufferp destination)))
  (let* ((text (buffer-substring start end))
         (from (if (markerp start) (marker-position start) start))
         (to (if (markerp end) (marker-position end) end))
         (multibyte enable-multibyte-characters)
         (result
          (or (if encode
                  (emacs-cc-coding-4--encode-text text coding nil t)
                (emacs-cc-coding-4--decode-text
                 (substring-no-properties text) coding nil
                 (cond ((eq destination t) t)
                       ((bufferp destination) destination)
                       (t (current-buffer)))))
              (signal 'coding-system-error (list coding)))))
    (when (> from to) (setq from (prog1 to (setq to from))))
    (cond
     ((eq destination t) result)
     ((and destination (not (eq destination (current-buffer))))
      (with-current-buffer destination (save-excursion (insert result)))
      (length result))
     (t
      (let* ((point (point))
             (chars (length result))
             ;; A unibyte buffer gets the bytes of the decoded characters.
             (text (if (or multibyte (not (multibyte-string-p result))) result
                     (string-as-unibyte (substring-no-properties result))))
             (size (length text)))
        ;; A marker after the text stays there, one inside goes to its start.
        (goto-char to)
        (insert-before-markers text)
        (delete-region from to)
        ;; coding.c counts the annotations in characters there too.
        (unless (or (eq text result) (= chars 0))
          (let ((pos 0))
            (while (< pos chars)
              (let ((next (or (next-property-change pos result) chars)))
                (when (text-properties-at pos result)
                  (add-text-properties (+ from pos) (+ from next)
                                       (text-properties-at pos result)))
                (setq pos next)))))
        (goto-char (cond ((< point from) point)
                         ((< point to) from)
                         (t (+ point (- size (- to from))))))
        chars)))))

(when (fboundp 'nelisp--repr)
  (defalias 'decode-coding-region #'emacs-cc-coding-5--decode-region)
  (defalias 'encode-coding-region #'emacs-cc-coding-5--encode-region))

(defun emacs-cc-coding-5--decode-region (start end coding-system
                                               &optional destination)
  "Decode the current region from the specified coding system.
Interactively, prompt for the coding system to decode the region, and
replace the region with the decoded text.

START and END are the bounds of the text, CODING-SYSTEM is the coding
system.  The result replaces the text if optional argument DESTINATION is
nil, is inserted after point in DESTINATION if that is a buffer, and is
returned as a string if DESTINATION is t.

This function sets `last-coding-system-used' to the precise coding system
used.  It returns the length of the decoded text, or the text itself if
DESTINATION is t."
  (interactive "r\nzCoding system: ")
  (emacs-cc-coding-5--convert-region start end coding-system destination nil))

(defun emacs-cc-coding-5--encode-region (start end coding-system
                                               &optional destination)
  "Encode the current region by specified coding system.
Interactively, prompt for the coding system to encode the region, and
replace the region with the bytes that are the result of the encoding.

START, END, CODING-SYSTEM and DESTINATION are as for
`decode-coding-region'.

This function sets `last-coding-system-used' to the precise coding system
used.  It returns the length of the encoded text, or the text itself if
DESTINATION is t."
  (interactive "r\nzCoding system: ")
  (emacs-cc-coding-5--convert-region start end coding-system destination t))

;;;; --- single characters ---------------------------------------------------

(defun emacs-cc-coding-5--char-attrs (system)
  "Return the attributes of SYSTEM, the Shift-JIS or Big5 coding system."
  (aref (emacs-cc-coding--get-spec system) 0))

(defun decode-sjis-char (code)
  "Decode a Japanese character which has CODE in shift_jis encoding.
Return the corresponding character."
  (unless (natnump code) (signal 'wrong-type-argument (list 'wholenump code)))
  (let ((attrs (emacs-cc-coding-5--char-attrs emacs-cc-coding--sjis-system)))
    (if (and (< code #x80) (emacs-cc-coding-4--attr attrs 'ascii-compat))
        code
      (let* ((ids (emacs-cc-coding-4--attr attrs 'charset-list))
             (c1 (ash code -8)) (c2 (logand code 255))
             (char
              (cond
               ((<= code #x7F)
                (emacs-cc-coding-5--decode-char
                 (emacs-cc-coding-5--info (nth 0 ids)) code))
               ((and (>= code #xA0) (< code #xDF))
                (emacs-cc-coding-5--decode-char
                 (emacs-cc-coding-5--info (nth 1 ids)) (- code #x80)))
               ((or (< c1 #x81) (and (> c1 #x9F) (< c1 #xE0)) (> c1 #xEF)
                    (< c2 #x40) (= c2 #x7F) (> c2 #xFC))
                -1)
               (t (emacs-cc-coding-5--decode-char
                   (emacs-cc-coding-5--info (nth 2 ids))
                   (emacs-cc-coding-5--sjis-to-jis code))))))
        (when (< char 0) (error "Invalid code: %d" code))
        char))))

(defun encode-sjis-char (ch)
  "Encode a Japanese character CH to shift_jis encoding.
Return the corresponding code in SJIS."
  (unless (characterp ch) (signal 'wrong-type-argument (list 'characterp ch)))
  (let ((attrs (emacs-cc-coding-5--char-attrs emacs-cc-coding--sjis-system)))
    (if (and (< ch #x80) (emacs-cc-coding-4--attr attrs 'ascii-compat))
        ch
      (let ((found (emacs-cc-coding-5--lookup
                    ch (emacs-cc-coding-5--state attrs))))
        (unless found (error "Can't encode by shift_jis encoding: %c" ch))
        (emacs-cc-coding-5--jis-to-sjis (cdr found))))))

(defun decode-big5-char (code)
  "Decode a Big5 character which has CODE in BIG5 coding system.
Return the corresponding character."
  (unless (natnump code) (signal 'wrong-type-argument (list 'wholenump code)))
  (let ((attrs (emacs-cc-coding-5--char-attrs emacs-cc-coding--big5-system)))
    (if (and (< code #x80) (emacs-cc-coding-4--attr attrs 'ascii-compat))
        code
      ;; coding.c looks at the low seven bits of the second byte only.
      (let* ((ids (emacs-cc-coding-4--attr attrs 'charset-list))
             (b1 (ash code -8)) (b2 (logand code #x7F))
             (char
              (cond
               ((<= code #x7F)
                (emacs-cc-coding-5--decode-char
                 (emacs-cc-coding-5--info (nth 0 ids)) code))
               ((or (< b1 #xA1) (> b1 #xFE) (< b2 #x40) (> b2 #x7E)) -1)
               (t (emacs-cc-coding-5--decode-char
                   (emacs-cc-coding-5--info (nth 1 ids)) code)))))
        (when (< char 0) (error "Invalid code: %d" code))
        char))))

(defun encode-big5-char (ch)
  "Encode the Big5 character CH to BIG5 coding system.
Return the corresponding character code in Big5."
  (unless (characterp ch) (signal 'wrong-type-argument (list 'characterp ch)))
  (let ((attrs (emacs-cc-coding-5--char-attrs emacs-cc-coding--big5-system)))
    (if (and (< ch #x80) (emacs-cc-coding-4--attr attrs 'ascii-compat))
        ch
      (let ((found (emacs-cc-coding-5--lookup
                    ch (emacs-cc-coding-5--state attrs))))
        (unless found (error "Can't encode by Big5 encoding: %c" ch))
        (cdr found)))))

(provide 'emacs-cc-coding-5)
;;; emacs-cc-coding-5.el ends here
