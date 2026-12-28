;;; emacs-coding-mule.el --- GNU emacs-mule converters -*- lexical-binding: t; -*-

;;; Code:

(defvar emacs-cc-charset--id-ascii)
(defvar emacs-cc-charset--id-eight-bit)
(defvar emacs-cc-charset--mule)
(defvar emacs-cc-charset--mule-list)
(defvar emacs-cc-charset--tick)
(defvar emacs-cc-coding--tick)

(require 'cl-lib)

(declare-function emacs-cc-charset--from-id "emacs-cc-charset-1")
(declare-function emacs-cc-charset--decode "emacs-cc-charset-1")
(declare-function emacs-cc-charset--encode "emacs-cc-charset-1")
(declare-function emacs-cc-charset--name "emacs-cc-charset-1")
(declare-function emacs-cc-coding-4--attr "emacs-cc-coding-4")
(declare-function emacs-cc-coding-4--cs "emacs-cc-coding-4")
(declare-function emacs-cc-coding-4--detect-eol "emacs-cc-coding-4")
(declare-function emacs-cc-coding-4--eol "emacs-cc-coding-4")
(declare-function emacs-cc-coding-4--eol-name "emacs-cc-coding-4")

(defvar inhibit-eol-conversion)
(defvar nelisp--tp-string-properties)
(defvar emacs-coding-mule--decode-cache nil)
(defvar emacs-coding-mule--decode-tick nil)
(defvar emacs-coding-mule--encode-cache nil)
(defvar emacs-coding-mule--encode-tick nil)
(defvar emacs-coding-mule--recent nil
  "Charset tick, coding tick, attributes, replacement and short-string cache.")
(defvar emacs-coding-mule--decoded nil
  "Last short byte string, ticks, EOL override, used coding, text and charset.")

(defun emacs-coding-mule--code (char)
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

(defun emacs-coding-mule--encode-bytes (string coding default)
  "Encode STRING using CODING and replacement character DEFAULT."
  (unless (eql emacs-coding-mule--encode-tick emacs-cc-charset--tick)
    (setq emacs-coding-mule--encode-cache (make-char-table nil)
          emacs-coding-mule--encode-tick emacs-cc-charset--tick))
  (let* ((text (if (multibyte-string-p string) string (string-as-multibyte string)))
         (size (length text))
         (bytes (make-string (* 4 size) 0))
         (start 0)
         (end 0)
         (eol (emacs-cc-coding-4--eol coding))
         (cache emacs-coding-mule--encode-cache))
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
                                             (emacs-coding-mule--code char)))))
                       (if (/= packed 0)
                           packed
                         (if (< default #x80) default
                           (emacs-coding-mule--code default))))))))
        ;; The ordinary two-dimensional sets emit three bytes.  Advance
        ;; the cursor just once, including when writing a single ASCII byte.
        (cond
         ((<= code #xFF)
          (aset bytes end code)
          (setq end (1+ end)))
         ((<= code #xFFFF)
          (aset bytes end (ash code -8))
          (aset bytes (1+ end) (logand code #xFF))
          (setq end (+ end 2)))
         (t
          (when (> code #xFFFFFF)
            (aset bytes end (ash code -24))
            (setq end (1+ end)))
          (aset bytes end (logand (ash code -16) #xFF))
          (aset bytes (1+ end) (logand (ash code -8) #xFF))
          (aset bytes (+ end 2) (logand code #xFF))
          (setq end (+ end 3))))
        (setq start (1+ start))))
    (substring bytes 0 end)))

;;;###autoload
(defun emacs-coding-mule--encode (string coding attrs nocopy buffer)
  "Encode STRING and retain private copies for short dictionary keys."
  (let* ((default (emacs-cc-coding-4--attr attrs 'default-char))
         (bytes (emacs-coding-mule--encode-bytes string coding default)))
    (when (and (eq coding 'emacs-mule) (not nocopy) (not buffer)
               (<= (length string) 32))
      (let ((old emacs-coding-mule--recent))
        (unless (and old (eq (aref old 0) emacs-cc-charset--tick)
                     (eq (aref old 1) emacs-cc-coding--tick)
                     (eq (aref old 2) attrs)
                     (eq (aref old 3) default))
          (setq old (vector emacs-cc-charset--tick emacs-cc-coding--tick
                            attrs default (make-hash-table :test 'equal))
                emacs-coding-mule--recent old))
        (let ((cache (aref old 4)))
          (when (>= (hash-table-count cache) 128) (clrhash cache))
          (puthash (substring-no-properties string) (substring bytes 0) cache))))
    bytes))

(defun emacs-coding-mule--decode-char (lead rest)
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

;;;; --- composition sequences ----------------------------------------
;; decode_coding_emacs_mule of coding.c with its composition states, for the
;; rare text that holds byte 0x80; the ordinary decoder below stays short.

(defun emacs-coding-mule--composed-char (bytes start old-state)
  "emacs_mule_char at index START of the vector BYTES.
OLD-STATE is the state of an old-style composition, or 0 outside one.  While it
reads a character (1), the leading byte may be raised by #x20; in another state
a byte from #xA0 is a component of its own, such as a composition rule.
Return (CHAR CHARSET-ID END COMPONENT), nil for invalid data, t for a short
tail, or `stop' for invalid data before which the decoder starts again."
  (let* ((n (length bytes))
         (lead (aref bytes start))
         (p (1+ start))
         (component nil))
    (when (and (>= lead #xA0) (= old-state 1))
      (cond ((/= lead #xA0) (setq lead (- lead #x20) component t))
            ((>= p n) (setq lead t))
            ;; #xA0 #x80 is the leading code 0, the emacs-mule id of ASCII:
            ;; the component is the next byte, without its eighth bit.
            ((= (aref bytes p) #x80)
             (setq component (cond ((>= (1+ p) n) t)
                                   ((< (aref bytes (1+ p)) #xA0) nil)
                                   (t (logand (aref bytes (1+ p)) #x7F)))
                   lead 0
                   p (+ p 2)))
            (t (setq lead (- (aref bytes p) #x80) p (1+ p) component t))))
    (cond
     ((eq lead t) t)
     ;; GNU returns the component negated, where -1 also says "invalid" and
     ;; -2 "stop here": neither component 1 nor 2 can be read.
     ((and component (eql lead 1)) nil)
     ((and component (eql lead 2)) 'stop)
     ;; Leading code 0: COMPONENT holds the character, nil when it is invalid.
     ((eql lead 0)
      (cond ((eq component t) t)
            (component (list component emacs-cc-charset--id-ascii p t))))
     ((and (>= lead #xA0) (> old-state 1))
      (list lead emacs-cc-charset--id-ascii p t))
     ((or (< lead 0) (and (>= lead #xA0) (not component))) nil)
     ((< lead #x80) (list lead emacs-cc-charset--id-ascii p component))
     ;; A code that starts no character is one raw byte; only a component
     ;; can be #x80 or above #x9F here.
     ((or (= lead #x80) (>= lead #xA0))
      (and component
           (list (+ lead #x3FFF00) emacs-cc-charset--id-eight-bit p t)))
     (t
      (let* ((rest (let ((tail nil) (i (min n (+ p 3))))
                     (while (> i p)
                       (setq i (1- i))
                       (push (aref bytes i) tail))
                     tail))
             (seq (emacs-coding-mule--decode-char lead rest)))
        (cond ((eq seq t) t)
              ((not seq) nil)
              (t (list (car seq) (cadr seq)
                       (+ p (- (length rest) (length (cddr seq))))
                       component))))))))

(defun emacs-coding-mule--decode-composed (bytes eol)
  "Decode the list BYTES, which holds composition sequences, for line ends EOL.
Return the decoded text with its `composition' and `charset' properties."
  (let* ((src (vconcat bytes))
         (n (length src))
         (cb (make-vector (+ (* 6 n) 16) 0))
         (i 0)
         ;; 0 none, 1 character, 2 rule, 3 component, 4 component rule.
         (state 0) (old nil) (method 0) (clen 0) (nchars 0) (ncomps 0)
         (offset 0) (last-offset 0)
         (last-id emacs-cc-charset--id-ascii)
         (p 0) (base 0) (done nil)
         ;; The work area of decode_coding holds one element per source byte
         ;; before the decoder must stop, produce what it has and start
         ;; again; an annotation takes several elements.
         (room (min n (- #x4000 16)))
         (chunk 0))
    (cl-labels
        ((store (value) (aset cb i value) (setq i (1+ i)))
         (raw (byte) (if (< byte #x80) byte (+ byte #x3FFF00)))
         (end ()
           (let ((h (- i clen)))
             (cond (old (aset cb (+ h 2) nchars))
                   ((> method 0) (aset cb h (- (aref cb (+ h 2)) clen))))
             (setq state 0)))
         (finish ()
           (when (/= state 0)
             (let ((h (- i clen)))
               (if (and old (> nchars 0))
                   (progn
                     (aset cb (+ h 2) nchars)
                     (when (and (= method 1) (= state 1))
                       ;; GNU's sum can pass the largest character, which
                       ;; then reads back from its multibyte form wrapped.
                       (aset cb (- i 2) (logand (+ (aref cb (- i 1)) #x3FFFA0)
                                                #x3FFFFF))
                       (aset cb (- i 1) -1)
                       (setq offset (1+ offset))))
                 (aset cb h (raw #x80))
                 (if (= method 1)
                     (progn (aset cb (+ h 1) (raw #xFF))
                            (aset cb (+ h 2) -3)
                            (aset cb (+ h 3) 0)
                            (setq offset (1+ offset)))
                   (let ((count (+ (aref cb (+ h 2)) #xA0))
                         (size (+ (aref cb (+ h 3)) #xA0)))
                     (aset cb (+ h 1) (raw (logand (+ #xF2 method) #xFF)))
                     (aset cb (+ h 2) (raw (logand size #xFF)))
                     (aset cb (+ h 3) (raw (logand count #xFF)))
                     (aset cb (+ h 4) -1)
                     (setq offset (+ offset 4)))))
               (setq state 0))))
         (flush ()
           (finish)
           (unless (eq last-id emacs-cc-charset--id-ascii)
             (store -4) (store 'charset) (store (- offset last-offset))
             (store last-id))
           (setq last-id emacs-cc-charset--id-ascii last-offset offset
                 chunk i))
         (annotate (count size kind)
           (store -5) (store 'composition) (store count) (store size)
           (store kind)
           (setq method kind clen 5))
         (start ()
           ;; P is after byte 0x80.  Return nil if invalid, `short' at the end.
           (catch 'result
             (when (>= p n) (throw 'result 'short))
             (let ((c (aref src p)))
               (setq p (1+ p))
               (cond
                ((< c 0) nil)
                ((<= #xF2 c #xF5)
                 (let ((kind (- c #xF2)) (size 0) (count 0))
                   (when (>= p n) (throw 'result 'short))
                   (setq size (- (aref src p) #xA0) p (1+ p))
                   (when (or (< (+ size #xA0) 0) (< size 3)
                             (and (= kind 0) (/= size 4)))
                     (throw 'result nil))
                   (when (>= p n) (throw 'result 'short))
                   (setq count (- (aref src p) #xA0) p (1+ p))
                   (when (or (<= count 0) (>= count 16)) (throw 'result nil))
                   (setq old nil state (if (= kind 0) 1 3)
                         nchars count ncomps (- size 4))
                   (annotate count size kind)
                   t))
                ((< c #xA0) nil)
                ((or (< c #xC0) (= c #xFF))
                 (unless (= c #xFF) (setq p (1- p)))
                 (setq old t state 1 nchars 0 ncomps 0)
                 (annotate 0 0 (if (= c #xFF) 1 0))
                 t))))))
      (while (not done)
        (when (>= (- i chunk) room) (flush))
        (setq base p)
        (if (>= p n)
            (setq done t)
          (let ((c (aref src p))
                (id nil) (invalid nil) (component nil) (skip nil))
            (setq p (1+ p))
            (cond
             ((or (< c 0) (= c #x80))
              (finish)
              (setq skip t)
              (if (< c 0)
                  (progn (store (- c)) (setq offset (1+ offset)))
                (let ((result (start)))
                  (cond ((eq result 'short) (setq done t))
                        ((not result) (setq invalid t skip nil))))))
             ((< c #x80)
              (when (= c ?\r)
                (cond ((eq eol 'mac) (setq c ?\n))
                      ((and (eq eol 'dos) (< p n) (eq (aref src p) ?\n))
                       ;; CR LF is joined after decoding, and fills two
                       ;; elements of the work area until then.
                       (setq chunk (1- chunk))
                       (setq c ?\n p (1+ p)))))
              (setq id emacs-cc-charset--id-ascii)
              (when (/= state 0)
                (cond (old (finish))
                      ((>= state 3) (setq ncomps (1- ncomps))))))
             (t
              (let ((read (emacs-coding-mule--composed-char
                           src base (if old state 0))))
                (cond ((eq read t) (setq done t skip t))
                      ((not read) (setq invalid t))
                      ((eq read 'stop) (flush) (setq invalid t base (1- p)))
                      (t (setq c (car read) id (cadr read) p (nth 2 read)
                               component (nth 3 read))
                         (when (>= state 3)
                           (setq ncomps (- ncomps (- p base)))))))))
            (unless (or skip invalid)
              (cond
               ((= state 0)
                (unless (eq last-id id)
                  (unless (eq last-id emacs-cc-charset--id-ascii)
                    (store -4) (store 'charset) (store (- offset last-offset))
                    (store last-id))
                  (setq last-id id last-offset offset))
                (store c)
                (setq offset (1+ offset)))
               ((= state 1)
                (cond
                 ((not old)
                  (store c)
                  (setq clen (1+ clen) nchars (1- nchars))
                  (when (= nchars 0) (end)))
                 ((not component)
                  (finish)
                  (store c)
                  (setq offset (1+ offset)))
                 (t (store c)
                    (setq nchars (1+ nchars) clen (1+ clen))
                    (cond ((= nchars 16) (end))
                          ((= method 1) (setq state 2))))))
               ((= state 2)
                (if (not component)
                    (progn (end) (store c) (setq offset (1+ offset)))
                  (let ((v (- c #xA0)))
                    (if (not (< -1 v 81))
                        (setq invalid t)
                      (let ((g (/ v 9)) (r (% v 9)))
                        (store -2)
                        (store (+ (* (if (= g 4) 10 g) 12) (if (= r 4) 10 r)))
                        (setq clen (+ clen 2) state 1))))))
               ((= state 3)
                (store c)
                (setq clen (1+ clen))
                (cond ((= ncomps 0) (setq state 1))
                      ((> ncomps 0) (when (= method 3) (setq state 4)))
                      (t (finish))))
               (t
                (let ((g (- c #x20))
                      (r (and (< p n) (- (aref src p) #x20))))
                  (if (not (and (< -1 g 81) r (< -1 r 81)))
                      (setq invalid t)
                    (setq p (1+ p))
                    (store -2)
                    (store (+ (* g 12) r))
                    (setq clen (+ clen 2) ncomps (1- ncomps))
                    (if (> ncomps 0) (setq state 3) (finish)))))))
            (when invalid
              (finish)
              (setq p (1+ base))
              (let ((byte (aref src base)))
                (store (if (< byte 0) (- byte) (raw byte))))
              (setq offset (1+ offset))))))
    (flush)
    ;; A sequence cut off at the end stays as its bytes.
    (let ((k (if (< base n) base n)))
      (let ((chars nil) (notes nil) (pos 0) (j 0))
        (while (< j i)
          (let ((v (aref cb j)))
            (if (>= v 0)
                (progn (push v chars) (setq pos (1+ pos) j (1+ j)))
              (let ((len (- v)))
                (when (and (> len 2)
                           (memq (aref cb (1+ j)) '(charset composition)))
                  (push (cons pos j) notes))
                (setq j (+ j len))))))
        (while (< k n)
          (let ((byte (aref src k)))
            (push (if (< byte 0) (- byte) (raw byte)) chars))
          (setq k (1+ k)))
        (let ((text (string-to-multibyte (apply #'string (nreverse chars)))))
          (dolist (note (nreverse notes))
            (let* ((at (car note))
                   (h (cdr note))
                   (count (aref cb (+ h 2))))
              (if (eq (aref cb (1+ h)) 'charset)
                  (put-text-property
                   (- at count) at 'charset
                   (emacs-cc-charset--name
                    (emacs-cc-charset--from-id (aref cb (+ h 3))))
                   text)
                (when (> count 0)
                  (let ((kind (aref cb (+ h 4)))
                        (limit (- (- (aref cb h)) 5))
                        (parts nil) (rules nil) (x 0))
                    (unless (= kind 0)
                      (when (= kind 1) (setq limit (- (* count 3) 2)))
                      (while (and (< x limit) (/= (aref cb (+ h 5 x)) -1))
                        (if (>= (aref cb (+ h 5 x)) 0)
                            (push (aref cb (+ h 5 x)) parts)
                          (setq x (1+ x) rules t)
                          (push (% (aref cb (+ h 5 x)) 256) parts))
                        (setq x (1+ x))))
                    (setq parts (nreverse parts))
                    (put-text-property
                     at (+ at count) 'composition
                     (list (cons count (and parts
                                            (apply (if rules #'vector #'string)
                                                   parts))))
                     text))))))
          text))))))

;;;###autoload
(defun emacs-coding-mule--decode (string coding nocopy buffer)
  "Decode STRING in GNU's old internal format."
  (unless (eq emacs-coding-mule--decode-tick emacs-cc-charset--tick)
    (setq emacs-coding-mule--decode-cache (make-hash-table :test 'eq)
          emacs-coding-mule--decode-tick emacs-cc-charset--tick))
  (let* ((cache emacs-coding-mule--decode-cache)
         (bytes (string-to-list string))
         (fixed-eol (emacs-cc-coding-4--eol coding))
         (eol (or fixed-eol (emacs-cc-coding-4--detect-eol bytes)))
         (ascii emacs-cc-charset--id-ascii)
         (id ascii)
         (offset 0)
         (run-start 0)
         (chars nil)
         (runs nil)
         (composed nil)
         ;; decode_coding's work area holds one element per source byte, a
         ;; `charset' run taking four; when it is full the run ends, and the
         ;; decoder starts again.
         (room (min (string-bytes string) (- #x4000 16)))
         (used 0))
    (when (multibyte-string-p string)
      ;; ONE_MORE_BYTE reads byte8 characters as bytes, but passes through
      ;; the other multibyte characters.
      (setq bytes (mapcar (lambda (char)
                            (cond ((>= char #x3FFF80) (- char #x3FFF00))
                                  ((>= char #x80) (- char))
                                  (t char)))
                          bytes)))
    (when (memq #x80 bytes)
      (setq last-coding-system-used (emacs-cc-coding-4--eol-name coding eol)
            composed (emacs-coding-mule--decode-composed bytes eol)
            bytes nil))
    (while bytes
      (when (>= used room)
        (unless (= id ascii)
          (push (list run-start offset id) runs))
        (setq id ascii run-start offset used 0))
      (let* ((lead (pop bytes))
             ;; Only cache complete, ordinary three-byte sequences.  A
             ;; cached pair contains no reference to this input's tail.
             (key (and (<= #x90 lead #x99) (cdr bytes)
                       (>= (car bytes) #xA0) (>= (cadr bytes) #xA0)
                       (+ (ash lead 16) (ash (car bytes) 8) (cadr bytes))))
             (known (and key (gethash key cache)))
             (seq (and (not known) (<= #x80 lead #x9F)
                       (emacs-coding-mule--decode-char lead bytes)))
             (next-id id)
             char)
        (cond
         ((< lead 0) (setq char (- lead)))
         ((< lead #x80)
          (setq next-id ascii char lead)
          (when (= lead ?\r)
            (cond ((eq eol 'mac) (setq char ?\n))
                  ((and (eq eol 'dos) (eq (car bytes) ?\n))
                   ;; CR LF fills two elements of the work area.
                   (setq used (1+ used))
                   (setq char (pop bytes))))))
         (known
          (setq char (car known) next-id (cdr known) bytes (cddr bytes)))
         ((consp seq)
          (when (and key (eq (cddr seq) (cddr bytes)))
            (puthash key (cons (car seq) (cadr seq)) cache))
          (setq char (car seq) next-id (cadr seq) bytes (cddr seq)))
         (t
          (setq char (+ lead #x3FFF00))
          ;; The bytes of an incomplete final sequence are copied after the
          ;; last charset run.
          (when (eq seq t)
            (setq next-id ascii
                  bytes (mapcar (lambda (byte) (if (< byte #x80) (- byte) (- (+ byte #x3FFF00))))
                                bytes)))))
        (unless (= next-id id)
          (unless (= id ascii)
            (push (list run-start offset id) runs)
            (setq used (+ used 4)))
          (setq id next-id run-start offset))
        (push char chars)
        (setq offset (1+ offset) used (1+ used))))
    (unless (= id ascii) (push (list run-start offset id) runs))
    (setq last-coding-system-used (emacs-cc-coding-4--eol-name coding eol))
    (cond
     (composed composed)
     ((and nocopy (not buffer) (not runs)
             (equal chars (reverse (string-to-list string))))
        string)
     (t
      (let ((text (string-to-multibyte (apply #'string (nreverse chars)))))
        ;; Store a plain private copy only for a single uniform run.  A hit
        ;; constructs its own interval and plist, without walking a tree.
        (when (and (eq coding 'emacs-mule) (not nocopy) (not buffer)
                   (not (multibyte-string-p string)) (<= (length string) 128)
                   (or (not runs) (and (not (cdr runs)) (= (caar runs) 0)
                                       (= (cadar runs) offset))))
          (setq emacs-coding-mule--decoded
                (vector (substring-no-properties string) emacs-cc-charset--tick
                        emacs-cc-coding--tick inhibit-eol-conversion last-coding-system-used
                        (substring text 0)
                        (and runs (emacs-cc-charset--name
                                   (emacs-cc-charset--from-id id))))))
        (dolist (run runs)
          (let ((name (emacs-cc-charset--name
                       (emacs-cc-charset--from-id (nth 2 run)))))
            (if (and (= (car run) 0) (= (cadr run) offset))
                (nelisp--tp-set-intervals text (nelisp--tp-node offset (list 'charset name)))
              (put-text-property (car run) (cadr run) 'charset name text))))
        text)))))

(defun emacs-coding-mule--encode-key (string coding-system &rest rest)
  "Reuse the private encoding of a recently seen short Mule string."
  (or (and (eq coding-system 'emacs-mule) (not rest)
           (let ((state emacs-coding-mule--recent))
             ;; Property writes can change the replacement without changing
             ;; the registry tick.  Read it from the live attribute vector.
             (when (and state (eq emacs-cc-charset--tick (aref state 0))
                        (eq emacs-cc-coding--tick (aref state 1))
                        (eq (emacs-cc-coding--attr (aref state 2) default-char)
                            (aref state 3)))
               (let ((hit (gethash string (aref state 4))))
                 (when hit
                   (setq last-coding-system-used coding-system)
                   (substring hit 0))))))
      (apply #'emacs-coding-mule--encode-next string coding-system rest)))

(defun emacs-coding-mule--decode-key (string coding-system &rest rest)
  "Copy a recent uniform Mule run with its own charset interval."
  (or (and (eq coding-system 'emacs-mule) (not rest)
           (let ((state emacs-coding-mule--decoded))
             (when (and state (equal string (aref state 0))
                        (eq emacs-cc-charset--tick (aref state 1))
                        (eq emacs-cc-coding--tick (aref state 2))
                        (eq inhibit-eol-conversion (aref state 3))
                        (not (multibyte-string-p string)))
               (let ((text (substring (aref state 5) 0)))
                 (setq last-coding-system-used (aref state 4))
                 (when (aref state 6)
                   (nelisp--tp-set-intervals
                    text (nelisp--tp-node (length text) (list 'charset (aref state 6)))))
                 text))))
      (let ((text (apply #'emacs-coding-mule--decode-next string coding-system rest)))
        ;; An FX result can be a temporary string view.  Keep the interval
        ;; marker on the returned string so substring also copies its charset.
        (when (and (eq coding-system 'emacs-mule) (stringp text)
                   (not (eq text string)))
          (let ((root (gethash text nelisp--tp-string-properties)))
            (when root
              (setq text (substring text 0))
              (nelisp--tp-set-intervals text root))))
        text)))

;; Install the probes on the private coding-4 converters only after
;; autoload.  Preserve their original definitions for misses and for every
;; other coding system.  The public aliases (and their advice) stay intact.
(when (fboundp 'nelisp--repr)
  (unless (fboundp 'emacs-coding-mule--encode-next)
    (defalias 'emacs-coding-mule--encode-next
      (symbol-function 'emacs-cc-coding-4--encode-coding-string))
    (defalias 'emacs-coding-mule--decode-next
      (symbol-function 'emacs-cc-coding-4--decode-coding-string)))
  (defalias 'emacs-cc-coding-4--encode-coding-string
    (byte-compile 'emacs-coding-mule--encode-key))
  (defalias 'emacs-cc-coding-4--decode-coding-string
    (byte-compile 'emacs-coding-mule--decode-key)))

(provide 'emacs-coding-mule)
;;; emacs-coding-mule.el ends here
