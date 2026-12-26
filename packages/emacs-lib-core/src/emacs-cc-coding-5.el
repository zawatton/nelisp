;;; emacs-cc-coding-5.el --- coding.c ISO-2022, Big5, Shift-JIS and hooks -*- lexical-binding: t; -*-

;; Port of GNU Emacs 31.1 src/coding.c for the coding systems that the
;; earlier coding units do not convert: type `iso-2022'
;; (decode_coding_iso_2022 / encode_coding_iso_2022), types `big5' and
;; `shift-jis', the multibyte
;; `raw-text' system, and every system with a :post-read-conversion or
;; :pre-write-conversion (utf-7, chinese-hz, vietnamese-viqr, compound
;; text).  Composition annotations (ESC 0 .. ESC 4) are not decoded: such
;; sequences are kept as they are.

;;; Code:

(defvar emacs-cc-coding--hash)
(defvar emacs-cc-coding--attr-slots)
(defvar emacs-cc-charset--slots)
(defvar emacs-cc-charset--iso)
(defvar emacs-cc-charset--iso-2022-list)
(defvar emacs-cc-charset--id-ascii)
(defvar emacs-cc-charset--id-jisx0201-roman)
(defvar emacs-cc-charset--id-jisx0208-1978)
(defvar emacs-cc-charset--id-jisx0208)
(defvar inhibit-eol-conversion)
(defvar last-coding-system-used)
(declare-function emacs-cc-charset--from-id "emacs-cc-charset-1")
(declare-function emacs-cc-charset--name "emacs-cc-charset-1")
(declare-function emacs-cc-charset--iso-index "emacs-cc-charset-1")
(declare-function emacs-cc-charset--check-id "emacs-cc-charset-1")
(declare-function emacs-cc-charset--decode "emacs-cc-charset-2")
(declare-function emacs-cc-charset--encode "emacs-cc-charset-2")
(declare-function emacs-cc-charset--char-charset "emacs-cc-charset-3")
(declare-function emacs-cc-coding-4--eol "emacs-cc-coding-4")
(declare-function emacs-cc-coding-4--eol-name "emacs-cc-coding-4")
(declare-function emacs-cc-coding-4--detect-eol "emacs-cc-coding-4")
(declare-function emacs-cc-coding-4--identity "emacs-cc-coding-4")

(defun emacs-cc-coding-5--attr (attrs slot)
  (aref attrs (cdr (assq slot emacs-cc-coding--attr-slots))))

(defun emacs-cc-coding-5--cs (cs slot)
  (aref cs (cdr (assq slot emacs-cc-charset--slots))))

(defun emacs-cc-coding-5--flag (flags bit)
  (/= 0 (logand flags bit)))

(defun emacs-cc-coding-5--attrs (coding)
  "Return CODING's attributes if this file converts it, else nil."
  (let ((spec (and coding (symbolp coding) (boundp 'emacs-cc-coding--hash)
                   (gethash coding emacs-cc-coding--hash))))
    (when spec
      (let* ((attrs (aref spec 0))
             (type (emacs-cc-coding-5--attr attrs 'type)))
        (and (or (memq type '(iso-2022 big5 shift-jis))
                 (eq (emacs-cc-coding-5--attr attrs 'base-name)
                     'no-conversion-multibyte)
                 (and (memq type '(utf-8 raw-text))
                      (or (emacs-cc-coding-5--attr attrs 'post-read)
                          (emacs-cc-coding-5--attr attrs 'pre-write))))
             attrs)))))

(defun emacs-cc-coding-5--table (table)
  "Return the translation char-table TABLE names, or nil."
  (cond ((char-table-p table) table)
        ((and table (symbolp table)) (get table 'translation-table))))

(defun emacs-cc-coding-5--translate (chars table)
  "Translate the list CHARS through the translation TABLE (or tables)."
  (dolist (tbl (if (consp table) table (list table)) chars)
    (let ((ct (emacs-cc-coding-5--table tbl)))
      (when ct
        (setq chars (mapcar (lambda (c)
                              (let ((v (aref ct c))) (if (integerp v) v c)))
                            chars))))))

(defun emacs-cc-coding-5--full-list (attrs)
  "The charset id list of the ISO-2022 system ATTRS."
  (if (emacs-cc-coding-5--flag (emacs-cc-coding-5--attr attrs 'iso-flags)
                               #x100000)
      emacs-cc-charset--iso-2022-list
    (emacs-cc-coding-5--attr attrs 'charset-list)))

(defun emacs-cc-coding-5--safe-charsets (attrs)
  "coding.c setup_iso_safe_charsets: a table of charset id to register."
  (let ((table (make-hash-table :test 'eq))
        (request (emacs-cc-coding-5--attr attrs 'iso-request))
        (usage (emacs-cc-coding-5--attr attrs 'iso-usage)))
    (dolist (id (emacs-cc-coding-5--full-list attrs) table)
      ;; Fdefine_coding_system_internal records register 0 for every
      ;; charset of a listed set, and setup_iso_safe_charsets keeps that
      ;; record; it computes registers only for full-support systems.
      (let ((reg (if (emacs-cc-coding-5--flag
                      (emacs-cc-coding-5--attr attrs 'iso-flags) #x100000)
                     (cdr (assq id request))
                   0)))
        (unless reg
          (let ((r (if (= (emacs-cc-coding-5--cs (emacs-cc-charset--from-id id)
                                                 'chars-96)
                          1)
                       (cdr usage)
                     (car usage))))
            (when (< r 4) (setq reg r))))
        (when reg (puthash id reg table))))))

(defun emacs-cc-coding-5--bytes (string)
  "STRING as a list of bytes; a character that is no byte is negated."
  (if (multibyte-string-p string)
      (mapcar (lambda (c)
                (cond ((< c 128) c)
                      ((>= c #x3FFF80) (- c #x3FFF00))
                      (t (- c))))
              (string-to-list string))
    (string-to-list string)))

(defun emacs-cc-coding-5--byte8 (c)
  "The character of source byte C (a negated character stays itself)."
  (cond ((< c 0) (- c))
        ((< c 128) c)
        (t (+ c #x3FFF00))))

;;; ISO-2022 decoding.

(defun emacs-cc-coding-5--iso-decode (bytes attrs)
  "Decode the byte list BYTES; return (CHARS . RUNS) like the charset decoder."
  (let* ((flags (emacs-cc-coding-5--attr attrs 'iso-flags))
         (seven (emacs-cc-coding-5--flag flags #x8))
         (locking (emacs-cc-coding-5--flag flags #x10))
         (single (emacs-cc-coding-5--flag flags #x20))
         (designation (emacs-cc-coding-5--flag flags #x40))
         (direction (emacs-cc-coding-5--flag flags #x100))
         (level4 (emacs-cc-coding-5--flag flags #x20000))
         (safe (emacs-cc-coding-5--safe-charsets attrs))
         (initial (emacs-cc-coding-5--attr attrs 'iso-initial))
         (des (vector (aref initial 0) (aref initial 1)
                      (aref initial 2) (aref initial 3)))
         (inv0 0)
         (inv1 (if seven -1 1))
         (ascii emacs-cc-charset--id-ascii)
         (ext 0)
         (utf8 nil)
         (chars nil)
         (runs nil)
         (offset 0)
         (last-id emacs-cc-charset--id-ascii)
         (last-offset 0))
    (while bytes
      (let ((base bytes)
            (c1 (car bytes))
            (charset nil)
            (action nil))
        (setq bytes (cdr bytes))
        (cond
         ((< c1 0) (setq action 'invalid))
         ((> ext 0)
          (push (emacs-cc-coding-5--byte8 c1) chars)
          (setq offset (1+ offset) ext (1- ext) action 'done))
         (utf8
          (cond ((= c1 #x1B)
                 (if (null (cdr bytes))
                     ;; The source ends here: what is left is kept.
                     (progn (dolist (b base)
                              (push (emacs-cc-coding-5--byte8 b) chars)
                              (setq offset (1+ offset)))
                            (setq bytes nil))
                   (push c1 chars)
                   (setq offset (1+ offset))
                   (when (and (eq (car bytes) ?%) (eq (cadr bytes) ?@))
                     (setq bytes (cddr bytes) offset (+ offset 2) utf8 nil)
                     (push ?% chars)
                     (push ?@ chars))))
                (t (push (emacs-cc-coding-5--byte8 c1) chars)
                   (setq offset (1+ offset))))
          (setq action 'done))
         ((or (= c1 #x20) (= c1 #x7F))
          (let ((id (aref des inv0)))
            (setq charset
                  (if (or (< id 0)
                          (/= (emacs-cc-coding-5--cs (emacs-cc-charset--from-id id)
                                                     'chars-96)
                              1))
                      ascii
                    id))))
         ((or (= c1 #xA0) (= c1 #xFF))
          (let ((id (and (>= inv1 0) (aref des inv1))))
            (if (or (null id) (< id 0) seven
                    (/= (emacs-cc-coding-5--cs (emacs-cc-charset--from-id id)
                                               'chars-96)
                        1))
                (setq action 'invalid)
              (setq charset id))))
         ((= c1 #x0E)
          (if (or (not locking) (< (aref des 1) 0))
              (setq action 'invalid)
            (setq inv0 1 action 'done)))
         ((= c1 #x0F)
          (if (not locking)
              (setq action 'invalid)
            (setq inv0 0 action 'done)))
         ((and (= c1 #x19) seven single) (setq action 'escape c1 ?N))
         ((= c1 #x19) (setq action 'invalid))
         ((= c1 #x8E) (if single (setq action 'escape c1 ?N)
                        (setq action 'invalid)))
         ((= c1 #x8F) (if single (setq action 'escape c1 ?O)
                        (setq action 'invalid)))
         ((= c1 #x9B) (setq action 'escape c1 ?\[))
         ((= c1 #x1B)
          (if (null bytes)
              (setq action 'invalid)
            (setq action 'escape c1 (car bytes) bytes (cdr bytes))))
         ((< c1 #x20) (setq charset ascii))
         ((< c1 #x80)
          (let ((id (aref des inv0)))
            (setq charset (if (< id 0) ascii id))))
         ((< c1 #xA0) (setq action 'invalid))
         (t (let ((id (and (>= inv1 0) (aref des inv1))))
              (if (or (null id) (< id 0))
                  (setq action 'invalid)
                (setq charset id)))))
        (when (eq action 'escape)
          (setq action 'done)
          ;; `&' announces the revision of the set designated next.
          (while (eq c1 ?&)
            (if (and bytes (>= (car bytes) ?@) (<= (car bytes) ?~)
                     (eq (cadr bytes) #x1B) (cddr bytes))
                (setq c1 (car (cddr bytes)) bytes (cdr (cddr bytes)))
              (setq action 'invalid c1 nil)))
          (cond
           ((eq action 'invalid))
           ((memq c1 '(?n ?o))
            (let ((reg (if (eq c1 ?n) 2 3)))
              (if (or (not locking) (< (aref des reg) 0))
                  (setq action 'invalid)
                (setq inv0 reg))))
           ((memq c1 '(?N ?O))
            (let* ((reg (if (eq c1 ?N) 2 3))
                   (id (aref des reg))
                   (b (car bytes)))
              (if (or (not single) (< id -1) (= id -1) (null b)
                      (< b #x20) (and (>= b #x80) (< b #xA0))
                      (and (not seven)
                           (if level4 (>= b #x80) (< b #x80))))
                  (setq action 'invalid)
                (setq charset id c1 b bytes (cdr bytes) action nil))))
           ((memq c1 '(?0 ?1 ?2 ?3 ?4))
            ;; Composition: left in the text.
            (setq action 'invalid))
           ((eq c1 ?\[)
            (cond ((not direction) (setq action 'invalid))
                  ((eq (car bytes) ?\]) (setq bytes (cdr bytes)))
                  ((and (memq (car bytes) '(?0 ?1 ?2)) (eq (cadr bytes) ?\]))
                   (setq bytes (cddr bytes)))
                  (t (setq action 'invalid))))
           ((eq c1 ?%)
            (cond
             ((eq (car bytes) ?/)
              (let ((dim (nth 1 bytes)) (m (nth 2 bytes)) (l (nth 3 bytes)))
                (if (or (null l) (< dim ?0) (> dim ?4) (< m 128) (< l 128))
                    (setq action 'invalid)
                  (setq bytes (nthcdr 4 bytes))
                  (dolist (x (list #x1B ?% ?/ dim (+ m #x3FFF00) (+ l #x3FFF00)))
                    (push x chars))
                  (setq ext (+ (* (- m 128) 128) (- l 128))))))
             ((eq (car bytes) ?G)
              (setq bytes (cdr bytes) utf8 t)
              (push #x1B chars) (push ?% chars) (push ?G chars))
             (t (setq action 'invalid))))
           ((not designation) (setq action 'invalid))
           (t
            (let ((reg nil) (dim 1) (chars96 0) (final nil))
              (cond
               ((eq c1 ?$)
                (setq dim 2)
                (let ((b (car bytes)))
                  (cond
                   ((null b))
                   ((and (>= b ?@) (<= b ?B))
                    (setq reg 0 final b bytes (cdr bytes)))
                   ((and (>= b #x28) (<= b #x2F))
                    (setq reg (% (- b #x28) 4) chars96 (/ (- b #x28) 4)
                          final (cadr bytes) bytes (cddr bytes))))))
               ((and (>= c1 #x28) (<= c1 #x2F))
                (setq reg (% (- c1 #x28) 4) chars96 (/ (- c1 #x28) 4)
                      final (car bytes) bytes (cdr bytes))))
              (if (not (and reg final))
                  (setq action 'invalid)
                (let ((id (if (or (< final ?0) (>= final 128))
                              -1
                            (aref emacs-cc-charset--iso
                                  (emacs-cc-charset--iso-index dim chars96 final)))))
                  (if (or (< id 0) (not (gethash id safe)))
                      (progn (aset des reg -2) (setq action 'invalid))
                    (let ((prev (aref des reg)))
                      (cond ((and (= id emacs-cc-charset--id-jisx0201-roman)
                                  (emacs-cc-coding-5--flag flags #x8000))
                             (setq id ascii))
                            ((and (= id emacs-cc-charset--id-jisx0208-1978)
                                  (emacs-cc-coding-5--flag flags #x10000))
                             (setq id emacs-cc-charset--id-jisx0208)))
                      (aset des reg id)
                      (when (and (= prev -2) (= id ascii))
                        (setq action 'invalid))))))))))
        (cond
         ((eq action 'done))
         ((eq action 'invalid)
          (setq bytes (cdr base))
          (push (emacs-cc-coding-5--byte8 (car base)) chars)
          (setq offset (1+ offset))
          (setq inv0 0)
          (aset des 0 ascii))
         (charset
          ;; Position codes of CHARSET starting with C1.
          (let* ((cs (emacs-cc-charset--from-id charset))
                 (dim (emacs-cc-coding-5--cs cs 'dimension))
                 (code c1)
                 (n 1)
                 (ok t))
            (when (/= charset ascii)
              (unless (= last-id charset)
                (when (/= last-id ascii)
                  (push (cons last-offset (cons offset last-id)) runs))
                (setq last-id charset last-offset offset)))
            (while (and ok (< n dim))
              (let ((b (car bytes)))
                (if (or (null b) (< b #x20) (and (>= b #x80) (< b #xA0))
                        (/= (logand c1 #x80) (logand b #x80)))
                    (setq ok nil)
                  (setq code (logior (ash code 8) b) bytes (cdr bytes) n (1+ n)))))
            (if (not ok)
                (progn
                  (setq bytes (cdr base))
                  (push (emacs-cc-coding-5--byte8 (car base)) chars)
                  (setq offset (1+ offset) inv0 0)
                  (aset des 0 ascii))
              (let ((c (emacs-cc-charset--decode cs (logand code #x7F7F7F))))
                (if (< c 0)
                    (let ((p base))
                      (while (not (eq p bytes))
                        (push (emacs-cc-coding-5--byte8 (car p)) chars)
                        (setq offset (1+ offset) p (cdr p))))
                  (push c chars)
                  (setq offset (1+ offset))))))))))
    (when (/= last-id ascii)
      (push (cons last-offset (cons offset last-id)) runs))
    (cons (nreverse chars) (nreverse runs))))

;;; Big5 and Shift-JIS decoding.

(defun emacs-cc-coding-5--sjis-to-jis (code plane2)
  "coding.h SJIS_TO_JIS (or SJIS_TO_JIS2 when PLANE2) of CODE."
  (let ((s1 (ash code -8)) (s2 (logand code 255)) j1 j2)
    (cond
     ((not plane2)
      (if (>= s2 #x9F)
          (setq j1 (- (* s1 2) (if (>= s1 #xE0) #x160 #xE0)) j2 (- s2 #x7E))
        (setq j1 (- (* s1 2) (if (>= s1 #xE0) #x161 #xE1))
              j2 (- s2 (if (>= s2 #x7F) #x20 #x1F)))))
     ((>= s2 #x9F)
      (setq j1 (cond ((= s1 #xF0) #x28) ((= s1 #xF1) #x24) ((= s1 #xF2) #x2C)
                     ((= s1 #xF3) #x2E) (t (+ #x6E (* (- s1 #xF4) 2))))
            j2 (- s2 #x7E)))
     (t
      (setq j1 (cond ((<= s1 #xF2) (+ #x21 (* (- s1 #xF0) 2)))
                     ((<= s1 #xF4) (+ #x2D (* (- s1 #xF3) 2)))
                     (t (+ #x6F (* (- s1 #xF5) 2))))
            j2 (- s2 (if (>= s2 #x7F) #x20 #x1F)))))
    (logior (ash j1 8) j2)))

(defun emacs-cc-coding-5--jis-to-sjis (code plane2)
  "coding.h JIS_TO_SJIS (or JIS_TO_SJIS2 when PLANE2) of CODE."
  (let ((j1 (ash code -8)) (j2 (logand code 255)) s1 s2)
    (if (= (logand j1 1) 1)
        (setq s1 (if plane2
                     (cond ((<= j1 #x25) (+ #xF0 (/ (- j1 #x21) 2)))
                           ((<= j1 #x2F) (+ #xF3 (/ (- j1 #x2D) 2)))
                           (t (+ #xF5 (/ (- j1 #x6F) 2))))
                   (+ (/ j1 2) (if (< j1 #x5F) #x71 #xB1)))
              s2 (+ j2 (if (>= j2 #x60) #x20 #x1F)))
      (setq s1 (if plane2
                   (cond ((= j1 #x28) #xF0) ((= j1 #x24) #xF1) ((= j1 #x2C) #xF2)
                         ((= j1 #x2E) #xF3) (t (+ #xF4 (/ (- j1 #x6E) 2))))
                 (+ (/ j1 2) (if (< j1 #x5F) #x70 #xB0)))
            s2 (+ j2 #x7E)))
    (logior (ash s1 8) s2)))

(defun emacs-cc-coding-5--db-decode (bytes attrs)
  "Decode BYTES of the Big5 or four-charset Shift-JIS system ATTRS."
  (let* ((big5 (eq (emacs-cc-coding-5--attr attrs 'type) 'big5))
         (clist (emacs-cc-coding-5--attr attrs 'charset-list))
         (roman (nth 0 clist))
         (ascii emacs-cc-charset--id-ascii)
         (chars nil) (runs nil) (offset 0)
         (last-id emacs-cc-charset--id-ascii) (last-offset 0))
    (while bytes
      (let ((c (car bytes)) (next (cadr bytes)) (id nil) (code nil) (len 1))
        (cond
         ((< c 0))
         ((< c 128) (setq id roman code c))
         (big5
          (when (and (>= c #xA1) (<= c #xFE) next (>= next #x40) (<= next #xFE)
                     (not (and (> next #x7E) (< next #xA1))))
            (setq id (nth 1 clist) code (logior (ash c 8) next) len 2)))
         ((or (= c #x80) (= c #xA0)))
         ((and (>= c #xA1) (<= c #xDF)) (setq id (nth 1 clist) code (logand c 127)))
         ((and (<= c #xFC) next (>= next #x40) (/= next #x7F) (<= next #xFC))
          (let ((plane2 (> c #xEF)))
            (setq id (nth (if plane2 3 2) clist)
                  code (emacs-cc-coding-5--sjis-to-jis (logior (ash c 8) next) plane2)
                  len 2))))
        (if (not id)
            (progn (push (emacs-cc-coding-5--byte8 c) chars)
                   (setq offset (1+ offset) bytes (cdr bytes)))
          (when (and (/= id ascii) (/= id last-id))
            (when (/= last-id ascii)
              (push (cons last-offset (cons offset last-id)) runs))
            (setq last-id id last-offset offset))
          (let ((ch (emacs-cc-charset--decode (emacs-cc-charset--from-id id) code)))
            (if (< ch 0)
                (dotimes (i len)
                  (push (emacs-cc-coding-5--byte8 (nth i bytes)) chars)
                  (setq offset (1+ offset)))
              (push ch chars)
              (setq offset (1+ offset))))
          (setq bytes (nthcdr len bytes)))))
    (when (/= last-id ascii)
      (push (cons last-offset (cons offset last-id)) runs))
    (cons (nreverse chars) (nreverse runs))))

;;; Encoding.

(defun emacs-cc-coding-5--iso-encode (chars prefs attrs eol)
  "Encode the character list CHARS; PREFS holds their `charset' properties."
  (let* ((flags (emacs-cc-coding-5--attr attrs 'iso-flags))
         (long (emacs-cc-coding-5--flag flags #x1))
         (reset-eol (emacs-cc-coding-5--flag flags #x2))
         (reset-cntl (emacs-cc-coding-5--flag flags #x4))
         (seven (emacs-cc-coding-5--flag flags #x8))
         (single (emacs-cc-coding-5--flag flags #x20))
         (revision (emacs-cc-coding-5--flag flags #x80))
         (init-bol (emacs-cc-coding-5--flag flags #x200))
         (desig-bol (emacs-cc-coding-5--flag flags #x400))
         (safe-mode (emacs-cc-coding-5--flag flags #x800))
         (use-roman (emacs-cc-coding-5--flag flags #x8000))
         (use-oldjis (emacs-cc-coding-5--flag flags #x10000))
         (ascii-compatible (and (emacs-cc-coding-5--attr attrs 'ascii-compat)
                                (not (emacs-cc-coding-5--flag flags #x50))))
         (safe (emacs-cc-coding-5--safe-charsets attrs))
         (clist (emacs-cc-coding-5--full-list attrs))
         (default (emacs-cc-coding-5--attr attrs 'default-char))
         (initial (emacs-cc-coding-5--attr attrs 'iso-initial))
         (des (vector (aref initial 0) (aref initial 1)
                      (aref initial 2) (aref initial 3)))
         (inv0 0)
         (inv1 (if seven -1 1))
         (shifting nil)
         (bol desig-bol)
         (ascii emacs-cc-charset--id-ascii)
         (out nil))
    (let ((designate
           (lambda (id reg)
             (let* ((cs (emacs-cc-charset--from-id id))
                    (final (emacs-cc-coding-5--cs cs 'iso-final))
                    (rev (if revision (emacs-cc-coding-5--cs cs 'iso-rev) -1))
                    (c96 (= (emacs-cc-coding-5--cs cs 'chars-96) 1)))
               (when (and rev (>= rev 0))
                 (push #x1B out) (push ?& out) (push (+ ?@ rev) out))
               (push #x1B out)
               (if (= (emacs-cc-coding-5--cs cs 'dimension) 1)
                   (push (aref (if c96 ",-./" "()*+") reg) out)
                 (push ?$ out)
                 (cond (c96 (push (aref ",-./" reg) out))
                       ((or long (/= reg 0) (< final ?@) (> final ?B))
                        (push (aref "()*+" reg) out))))
               (push final out)
               (aset des reg id))))
          (invoked (lambda (plane)
                     (if (< plane 0) -4 (aref des plane)))))
      (let ((shift-in (lambda () (push #x0F out) (setq inv0 0))))
        (let* ((reset
                (lambda ()
                  (when (/= inv0 0) (funcall shift-in))
                  (dotimes (reg 4)
                    (when (and (>= (aref initial reg) 0)
                               (/= (aref des reg) (aref initial reg)))
                      (funcall designate (aref initial reg) reg)))))
               (encode-char
                (lambda (cs c)
                  (let* ((code (emacs-cc-charset--encode cs c))
                         (id (emacs-cc-coding-5--cs cs 'id))
                         (dim (emacs-cc-coding-5--cs cs 'dimension))
                         (c1 (if (= dim 1) code (ash code -8)))
                         (c2 (and (/= dim 1) (logand code 255)))
                         (done nil))
                    (cond ((and (= dim 1) use-roman (= id ascii))
                           (setq id emacs-cc-charset--id-jisx0201-roman))
                          ((and (/= dim 1) use-oldjis
                                (= id emacs-cc-charset--id-jisx0208))
                           (setq id emacs-cc-charset--id-jisx0208-1978)))
                    (while (not done)
                      (cond
                       (shifting
                        (dolist (b (if c2 (list c1 c2) (list c1)))
                          (push (if seven (logand b 127) (logior b 128)) out))
                        (setq shifting nil done t))
                       ((= id (funcall invoked inv0))
                        (push (logand c1 127) out)
                        (when c2 (push (logand c2 127) out))
                        (setq done t))
                       ((= id (funcall invoked inv1))
                        (push (logior c1 128) out)
                        (when c2 (push (logior c2 128) out))
                        (setq done t))
                       (t
                        ;; encode_invocation_designation
                        (let ((reg 0))
                          (while (and (< reg 4) (/= id (aref des reg)))
                            (setq reg (1+ reg)))
                          (when (>= reg 4)
                            (setq reg (or (gethash id safe) 0))
                            (funcall designate id reg))
                          (unless (or (= inv0 reg) (= inv1 reg))
                            (cond
                             ((= reg 0) (funcall shift-in))
                             ((= reg 1) (push #x0E out) (setq inv0 1))
                             (single
                              (if seven
                                  (progn (push #x1B out)
                                         (push (if (= reg 2) ?N ?O) out))
                                (push (if (= reg 2) #x8E #x8F) out))
                              (setq shifting t))
                             (t (push #x1B out) (push ?n out)
                                (setq inv0 reg))))))))))))
          (while chars
            (when bol
              ;; encode_designation_at_bol
              (let ((r (make-vector 4 nil)) (found 0) (p chars))
                (while (and p (< found 4) (/= (car p) ?\n))
                  (let* ((cs (emacs-cc-charset--char-charset (car p) clist))
                         (id (and cs (emacs-cc-coding-5--cs cs 'id)))
                         (reg (and id (gethash id safe))))
                    (when (and reg (not (aref r reg)))
                      (setq found (1+ found))
                      (aset r reg id)))
                  (setq p (cdr p)))
                (dotimes (reg 4)
                  (when (and (aref r reg) (/= (aref des reg) (aref r reg)))
                    (funcall designate (aref r reg) reg))))
              (setq bol nil))
            (let ((c (car chars)) (pref (car prefs)))
              (setq chars (cdr chars) prefs (cdr prefs))
              (cond
               ((or (< c #x20) (= c #x7F))
                (if (or (= c ?\n) (and (= c ?\r) (eq eol 'mac)))
                    (progn
                      (when reset-eol (funcall reset))
                      (when init-bol
                        (dotimes (i 4) (aset des i (aref initial i))))
                      (setq bol desig-bol))
                  (when reset-cntl (funcall reset)))
                (push c out))
               ((< c 128)
                (if ascii-compatible
                    (push c out)
                  (funcall encode-char (emacs-cc-charset--from-id ascii) c)))
               ((>= c #x3FFF80) (push (- c #x3FFF00) out))
               (t
                (let ((cs (and pref (memq pref clist)
                               (let ((s (emacs-cc-charset--from-id pref)))
                                 (and (/= (emacs-cc-charset--encode s c)
                                          (emacs-cc-coding-5--cs s 'invalid))
                                      s)))))
                  (unless cs (setq cs (emacs-cc-charset--char-charset c clist)))
                  (unless cs
                    (if safe-mode
                        (setq c ?? cs (emacs-cc-charset--from-id ascii))
                      (setq c default
                            cs (emacs-cc-charset--char-charset c clist))))
                  (when cs (funcall encode-char cs c)))))))
          (when reset-eol (funcall reset)))))
    (nreverse out)))

(defun emacs-cc-coding-5--db-encode (chars attrs)
  "Encode CHARS with the Big5 or four-charset Shift-JIS system ATTRS."
  (let* ((big5 (eq (emacs-cc-coding-5--attr attrs 'type) 'big5))
         (clist (emacs-cc-coding-5--attr attrs 'charset-list))
         (ascii-compatible (emacs-cc-coding-5--attr attrs 'ascii-compat))
         (default (emacs-cc-coding-5--attr attrs 'default-char))
         (out nil))
    (dolist (c chars)
      (cond
       ((and (< c 128) ascii-compatible) (push c out))
       ((>= c #x3FFF80) (push (- c #x3FFF00) out))
       (t
        (let ((cs (emacs-cc-charset--char-charset c clist)))
          (unless cs
            (setq c default
                  cs (emacs-cc-charset--char-charset c clist)))
          (when cs
            (let ((code (emacs-cc-charset--encode cs c))
                  (id (emacs-cc-coding-5--cs cs 'id)))
              (cond
               (big5
                (if (= id (nth 1 clist))
                    (progn (push (ash code -8) out) (push (logand code 255) out))
                  (push (logand code 127) out)))
               ((= id (nth 2 clist))
                (let ((s (emacs-cc-coding-5--jis-to-sjis code nil)))
                  (push (ash s -8) out) (push (logand s 255) out)))
               ((= id (nth 1 clist)) (push (logior code 128) out))
               ((and (eq id (nth 3 clist))
                     (let ((c1 (ash code -8)))
                       (or (= c1 #x21) (and (>= c1 #x23) (<= c1 #x25)) (= c1 #x28)
                           (and (>= c1 #x2C) (<= c1 #x2F)) (>= c1 #x6E))))
                (let ((s (emacs-cc-coding-5--jis-to-sjis code t)))
                  (push (ash s -8) out) (push (logand s 255) out)))
               (t (push (logand code 127) out)))))))))
    (nreverse out)))

;;; The two entry points.

(defun emacs-cc-coding-5--hook-decode (text function)
  "Run the :post-read-conversion FUNCTION over TEXT."
  (with-temp-buffer
    (insert text)
    (goto-char (point-min))
    (let ((n (funcall function (length text))))
      (buffer-substring (point-min) (+ (point-min) n)))))

(defun emacs-cc-coding-5--hook-encode (text function)
  "Run the :pre-write-conversion FUNCTION over TEXT."
  (let ((current (current-buffer)))
    (with-temp-buffer
      (insert text)
      (let ((temp (current-buffer)))
        (funcall function (point-min) (point-max))
        (prog1 (buffer-string)
          (unless (memq (current-buffer) (list temp current))
            (kill-buffer (current-buffer))))))))

(defun emacs-cc-coding-5--identity-p (string coding eol newline)
  "Non-nil when code_convert_string leaves STRING as it is.
CODING is ASCII-compatible, STRING is ASCII, and no line end needs
conversion; NEWLINE is the byte that would."
  (and (coding-system-get coding :ascii-compatible-p)
       (not (string-match-p "[^[:ascii:]]" string))
       (or (eq eol 'unix) (not (string-search newline string)))))

(defun emacs-cc-coding-5--decode (string coding attrs)
  "Decode STRING by CODING; return the text and set `last-coding-system-used'."
  (let* ((type (emacs-cc-coding-5--attr attrs 'type))
         (fixed (emacs-cc-coding-4--eol coding))
         (chars nil) (runs nil) (eol nil) (text nil))
    (if (memq type '(utf-8 raw-text))
        (let ((base (if (eq type 'raw-text) 'raw-text 'utf-8)))
          (setq eol (or fixed (emacs-cc-coding-4--detect-eol (string-to-list string)))
                text (emacs-cc-coding-5--next-decode
                      string (emacs-cc-coding-4--eol-name base (or eol 'unix))))
          (when (eq type 'raw-text) (setq text (string-to-multibyte text))))
      (let ((result (funcall (if (eq type 'iso-2022)
                                 #'emacs-cc-coding-5--iso-decode
                               #'emacs-cc-coding-5--db-decode)
                             (emacs-cc-coding-5--bytes string) attrs)))
        (setq chars (car result) runs (cdr result)
              eol (or fixed (emacs-cc-coding-4--detect-eol chars)))
        (setq chars (emacs-cc-coding-5--translate
                     chars (emacs-cc-coding-5--attr attrs 'decode-tbl)))
        (let ((removed nil))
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
                                   text)))))))
    (let ((function (emacs-cc-coding-5--attr attrs 'post-read)))
      (when (and function (> (length text) 0))
        (setq text (emacs-cc-coding-5--hook-decode text function))))
    (setq last-coding-system-used (emacs-cc-coding-4--eol-name coding eol))
    text))

(defun emacs-cc-coding-5--encode (string coding attrs)
  "Encode STRING by CODING; return a unibyte string."
  (let* ((type (emacs-cc-coding-5--attr attrs 'type))
         (eol (emacs-cc-coding-4--eol coding))
         (multibyte (multibyte-string-p string))
         (text string)
         (function (emacs-cc-coding-5--attr attrs 'pre-write)))
    (when function
      (setq text (emacs-cc-coding-5--hook-encode text function)
            multibyte (multibyte-string-p text)))
    (setq text (cond ((eq eol 'dos) (replace-regexp-in-string "\n" "\r\n" text t t))
                     ((eq eol 'mac) (replace-regexp-in-string "\n" "\r" text t t))
                     (t text)))
    (if (memq type '(utf-8 raw-text))
        (emacs-cc-coding-5--next-encode
         text (if (eq type 'raw-text) 'raw-text-unix 'utf-8-unix))
      (let ((chars (string-to-list text))
            (prefs nil))
        (unless multibyte
          (setq chars (mapcar (lambda (c) (if (< c 128) c (+ c #x3FFF00))) chars)))
        (setq chars (emacs-cc-coding-5--translate
                     chars (emacs-cc-coding-5--attr attrs 'encode-tbl)))
        (apply
         #'unibyte-string
         (cond
          ((eq type 'iso-2022)
           (when (emacs-cc-coding-5--flag
                  (emacs-cc-coding-5--attr attrs 'iso-flags) #x40)
             (dotimes (i (length text))
               (let ((name (get-text-property i 'charset text)))
                 (push (and name (emacs-cc-charset--check-id name)) prefs)))
             (setq prefs (nreverse prefs)))
           (emacs-cc-coding-5--iso-encode chars prefs attrs eol))
          (t (emacs-cc-coding-5--db-encode chars attrs))))))))

(when (and (fboundp 'nelisp--repr) (fboundp 'emacs-cc-coding-4--decode-coding-string))
  (unless (fboundp 'emacs-cc-coding-5--next-decode)
    (defalias 'emacs-cc-coding-5--next-decode (symbol-function 'decode-coding-string))
    (defalias 'emacs-cc-coding-5--next-encode (symbol-function 'encode-coding-string)))
  (defun emacs-cc-coding-5--finish (result buffer)
    (if (not buffer)
        result
      (with-current-buffer buffer (save-excursion (insert result)))
      (length result)))
  (defun emacs-cc-coding-5--decode-coding-string (string coding-system &rest rest)
    "`decode-coding-string' with the remaining systems of coding.c."
    (let ((attrs (and (stringp string) (emacs-cc-coding-5--attrs coding-system))))
      (if (not attrs)
          (apply #'emacs-cc-coding-5--next-decode string coding-system rest)
        (let ((text (if (and (not (nth 1 rest))
                             (emacs-cc-coding-5--identity-p
                              string coding-system
                              (emacs-cc-coding-4--eol coding-system) "\r"))
                        (progn (setq last-coding-system-used coding-system)
                               (if (car rest) string (string-to-multibyte string)))
                      (emacs-cc-coding-5--decode string coding-system attrs))))
          (when (and (boundp 'nelisp--tp-string-properties)
                     (gethash text nelisp--tp-string-properties))
            (nelisp--string-mark-intervals text t))
          (emacs-cc-coding-5--finish text (nth 1 rest))))))
  (defun emacs-cc-coding-5--encode-coding-string (string coding-system &rest rest)
    "`encode-coding-string' with the remaining systems of coding.c."
    (let ((attrs (and (stringp string) (emacs-cc-coding-5--attrs coding-system))))
      (if (not attrs)
          (apply #'emacs-cc-coding-5--next-encode string coding-system rest)
        (let ((bytes (if (and (not (nth 1 rest))
                              (emacs-cc-coding-5--identity-p
                               string coding-system
                               (emacs-cc-coding-4--eol coding-system) "\n"))
                         (if (car rest) string (string-as-unibyte (copy-sequence string)))
                       (emacs-cc-coding-5--encode string coding-system attrs))))
          (setq last-coding-system-used coding-system)
          (emacs-cc-coding-5--finish bytes (nth 1 rest))))))
  (defalias 'decode-coding-string 'emacs-cc-coding-5--decode-coding-string)
  (defalias 'encode-coding-string 'emacs-cc-coding-5--encode-coding-string))

(provide 'emacs-cc-coding-5)

;;; emacs-cc-coding-5.el ends here
