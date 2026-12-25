;;; emacs-coding-mule.el --- GNU emacs-mule converters -*- lexical-binding: t; -*-

;;; Code:

(defvar emacs-cc-charset--id-ascii)
(defvar emacs-cc-charset--id-eight-bit)
(defvar emacs-cc-charset--mule)
(defvar emacs-cc-charset--mule-list)
(defvar emacs-cc-charset--tick)
(defvar emacs-cc-coding--tick)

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
                   (setq char (pop bytes))))))
         (known
          (setq char (car known) next-id (cdr known) bytes (cddr bytes)))
         ((consp seq)
          (when (and key (eq (cddr seq) (cddr bytes)))
            (puthash key (cons (car seq) (cadr seq)) cache))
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
        text))))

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
