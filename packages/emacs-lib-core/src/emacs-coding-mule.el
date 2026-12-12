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

(defvar emacs-coding-mule--encode-cache nil)
(defvar emacs-coding-mule--encode-tick nil)
(defvar emacs-coding-mule--recent nil
  "Recent short emacs-mule encodings for repeated dictionary comparisons.")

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
  (let* ((text (string-as-multibyte string))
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

;;;###autoload
(defun emacs-coding-mule--encode (string coding attrs nocopy buffer)
  "Encode STRING, reusing private copies of recent short dictionary keys."
  (let* ((default (emacs-cc-coding-4--attr attrs 'default-char))
         (cacheable (and (eq coding 'emacs-mule) (not nocopy) (not buffer)))
         (state (and cacheable emacs-coding-mule--recent))
         (valid (and state (eq (aref state 0) emacs-cc-charset--tick)
                     (eq (aref state 1) emacs-cc-coding--tick)
                     (eq (aref state 2) default)))
         (hit (and valid
                   (cond ((equal string (car (aref state 3))) (cdr (aref state 3)))
                         ((equal string (car (aref state 4))) (cdr (aref state 4)))))))
    (if hit
        (substring hit 0)
      (let ((bytes (emacs-coding-mule--encode-bytes string coding default)))
        (when (and cacheable (<= (length string) 32))
          ;; The caller may mutate either the key or the returned byte string.
          (setq emacs-coding-mule--recent
                (vector emacs-cc-charset--tick emacs-cc-coding--tick default
                        (cons (substring-no-properties string) (substring bytes 0))
                        (and valid (aref state 3)))))
        bytes))))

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

(provide 'emacs-coding-mule)
;;; emacs-coding-mule.el ends here
