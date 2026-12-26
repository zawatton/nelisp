;;; nelisp-ar-write.el --- Static archives with a symbol index -*- lexical-binding: t; -*-

;;; Commentary:

;; Writes the System V / GNU `ar' format.  The members are opaque bytes
;; and the caller names the symbols of each one, so the writer serves ELF
;; objects and, for linkers that read GNU archives, COFF objects as well.
;; Dates, owners and modes are fixed as in `ar rcsD', so equal members
;; give equal archives.

;;; Code:

(require 'cl-lib)
(require 'nelisp-elf-write)

(defun nelisp-ar--be32 (n)
  "Return N as a 4-byte big-endian unibyte string."
  (unless (<= 0 n #xffffffff) (error "nelisp-ar: offset out of range: %S" n))
  (unibyte-string (logand (ash n -24) #xff) (logand (ash n -16) #xff)
                  (logand (ash n -8) #xff) (logand n #xff)))

(defun nelisp-ar--field (text width)
  "Return TEXT padded with spaces to WIDTH."
  (when (> (length text) width) (error "nelisp-ar: field too long: %S" text))
  (concat text (make-string (- width (length text)) ?\s)))

(defun nelisp-ar--header (name size mode)
  "Return the 60-byte member header for NAME, SIZE and the octal text MODE.
An empty MODE leaves the four attribute fields blank, as in the name table."
  (concat (nelisp-ar--field name 16)
          (nelisp-ar--field (if (equal mode "") "" "0") 12)
          (nelisp-ar--field (if (equal mode "") "" "0") 6)
          (nelisp-ar--field (if (equal mode "") "" "0") 6)
          (nelisp-ar--field mode 8)
          (nelisp-ar--field (number-to-string size) 10)
          "`\n"))

(defun nelisp-ar--even (bytes)
  "Return BYTES padded with a newline to an even length."
  (if (zerop (% (length bytes) 2)) bytes (concat bytes "\n")))

(defun nelisp-ar-bytes (members)
  "Return the archive of MEMBERS as a unibyte string.
Each member is (NAME BYTES SYMBOLS): an ASCII file name, unibyte contents
and the names of the global symbols that the member defines, also ASCII."
  ;; One multibyte string would turn the whole archive multibyte.
  (setq members (mapcar (lambda (member)
                          (when (multibyte-string-p (nth 1 member))
                            (error "nelisp-ar: multibyte contents of %s" (nth 0 member)))
                          (list (string-to-unibyte (nth 0 member)) (nth 1 member)
                                (mapcar #'string-to-unibyte (nth 2 member))))
                        members))
  (let ((names "") (cells nil) (symbols nil) (index-size 4) (position 8) (chunks nil))
    ;; Names that do not fit in the header go to the "//" member.
    (dolist (member members)
      (let ((name (nth 0 member)))
        (unless (string-match-p "\\`[!-.0-~]+\\'" name)
          (error "nelisp-ar: invalid member name: %S" name))
        (if (<= (length name) 15)
            (push (concat name "/") cells)
          (push (format "/%d" (length names)) cells)
          (setq names (concat names name "/\n"))))
      (dolist (symbol (nth 2 member))
        (setq index-size (+ index-size 4 (string-bytes symbol) 1))))
    (setq cells (nreverse cells)
          names (nelisp-ar--even names))
    (when (cl-some (lambda (member) (nth 2 member)) members)
      (setq index-size (+ index-size (% index-size 2))
            position (+ position 60 index-size)))
    (unless (equal names "") (setq position (+ position 60 (length names))))
    (cl-mapc
     (lambda (member cell)
       (let ((bytes (nth 1 member)))
         (dolist (symbol (nth 2 member)) (push (cons symbol position) symbols))
         (push (nelisp-ar--header cell (string-bytes bytes) "644") chunks)
         (push (nelisp-ar--even bytes) chunks)
         (setq position (+ position 60 (string-bytes bytes) (% (string-bytes bytes) 2)))))
     members cells)
    (setq symbols (nreverse symbols))
    (concat
     "!<arch>\n"
     (when symbols
       (let ((index (concat (nelisp-ar--be32 (length symbols))
                            (mapconcat (lambda (symbol) (nelisp-ar--be32 (cdr symbol))) symbols "")
                            (mapconcat (lambda (symbol)
                                         (concat (car symbol) (unibyte-string 0)))
                                       symbols ""))))
         (concat (nelisp-ar--header "/" index-size "0")
                 index (make-string (- index-size (string-bytes index)) 0))))
     (unless (equal names "")
       (concat (nelisp-ar--header "//" (length names) "") names))
     (apply #'concat (nreverse chunks)))))

(provide 'nelisp-ar-write)
;;; nelisp-ar-write.el ends here
