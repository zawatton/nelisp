;;; nelisp-ar-write.el --- Static archives with a symbol index -*- lexical-binding: t; -*-

;;; Commentary:

;; Writes the two `ar' formats: that of GNU for ELF objects and that of
;; Microsoft's PE/COFF specification for .lib files, which MSVC link,
;; lld-link and GNU ld read.  The members are opaque bytes and the caller
;; names the symbols of each one.  Dates, owners and modes are fixed as in
;; `ar rcsD', so equal members give equal archives.

;;; Code:

(require 'cl-lib)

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

(defun nelisp-ar--member (name bytes mode)
  "Return the member called NAME with BYTES and MODE, padded to an even length."
  (concat (nelisp-ar--header name (string-bytes bytes) mode) (nelisp-ar--even bytes)))

(defun nelisp-ar--check-members (members coff)
  "Return MEMBERS with unibyte names after checking them for COFF or ELF."
  (when (and coff (null members)) (error "A COFF archive needs a member"))
  (when (and coff (> (length members) #xffff)) (error "Too many COFF archive members"))
  (let ((owners (make-hash-table :test 'equal)))
    ;; One multibyte string would turn the whole archive multibyte.
    (mapcar (lambda (member)
              (let ((name (nth 0 member)))
                (when (multibyte-string-p (nth 1 member))
                  (error "nelisp-ar: multibyte contents of %s" name))
                (unless (string-match-p (if coff "\\`[ -.0-~]+\\'" "\\`[!-.0-~]+\\'") name)
                  (error "nelisp-ar: invalid member name: %S" name))
                (when coff
                  (dolist (symbol (nth 2 member))
                    (when (gethash symbol owners)
                      (error "Symbol %s is defined by two archive members" symbol))
                    (puthash symbol t owners)))
                (list (string-to-unibyte name) (nth 1 member)
                      (mapcar #'string-to-unibyte (nth 2 member)))))
            members)))

(defun nelisp-ar--names (members coff)
  "Return (CELLS . TABLE): the name fields of MEMBERS and the long name table.
GNU ends a long name with a slash and a newline, COFF with a NUL."
  (let ((table "") cells)
    (dolist (member members)
      (let ((name (nth 0 member)))
        (if (<= (length name) 15) (push (concat name "/") cells)
          (let ((offset (and coff (string-search (concat "\0" name "\0")
                                                 (concat "\0" table)))))
            (unless offset
              (setq offset (length table)
                    table (concat table name (if coff "\0" "/\n"))))
            (push (format "/%d" offset) cells)))))
    (cons (nreverse cells) (if coff table (nelisp-ar--even table)))))

(defun nelisp-ar--second-index (count offsets symbols)
  "Return the second linker member of COFF for SYMBOLS, pairs (NAME . INDEX).
OFFSETS are the positions of the COUNT members."
  (let ((le (lambda (value width)
              (apply #'unibyte-string
                     (cl-loop for index below width
                              collect (logand (ash value (* -8 index)) #xff)))))
        (sorted (sort (copy-sequence symbols) (lambda (a b) (string< (car a) (car b))))))
    (concat (funcall le count 4)
            (mapconcat (lambda (offset) (funcall le offset 4)) offsets "")
            (funcall le (length symbols) 4)
            (mapconcat (lambda (symbol) (funcall le (1+ (cdr symbol)) 2)) sorted "")
            (mapconcat (lambda (symbol) (concat (car symbol) "\0")) sorted ""))))

(defun nelisp-ar-bytes (members &optional coff)
  "Return the archive of MEMBERS as a unibyte string.
Each member is (NAME BYTES SYMBOLS): an ASCII file name, unibyte contents
and the names of the global symbols that the member defines, also ASCII.
With COFF non-nil write a Windows library.  It has a second, sorted symbol
index and always has both of them; each symbol has one owner."
  (setq members (nelisp-ar--check-members members coff))
  (let* ((names (nelisp-ar--names members coff))
         (table (cdr names))
         (symbols (cl-loop for member in members for index from 0
                           append (mapcar (lambda (symbol) (cons symbol index)) (nth 2 member))))
         (even (lambda (size) (+ size (% size 2))))
         (name-size (cl-loop for symbol in symbols sum (1+ (string-bytes (car symbol)))))
         (index-size (+ 4 (* 4 (length symbols)) name-size))
         ;; Every size is known before the first offset is.
         (position (+ 8
                      (if (or coff symbols) (+ 60 (funcall even index-size)) 0)
                      (if coff
                          (+ 60 (funcall even (+ 8 (* 4 (length members))
                                                 (* 2 (length symbols)) name-size)))
                        0)
                      (if (equal table "") 0 (+ 60 (funcall even (length table))))))
         (offsets (mapcar (lambda (member)
                            (prog1 position
                              (setq position
                                    (+ position 60 (funcall even (string-bytes (nth 1 member)))))))
                          members))
         (offset-table (vconcat offsets))
         (index (concat (nelisp-ar--be32 (length symbols))
                        (mapconcat (lambda (symbol)
                                     (nelisp-ar--be32 (aref offset-table (cdr symbol))))
                                   symbols "")
                        (mapconcat (lambda (symbol) (concat (car symbol) "\0")) symbols ""))))
    (when (> position #xffffffff) (error "The archive exceeds 4 GiB"))
    ;; GNU ar counts the zero that makes its index even as part of the index.
    (unless coff (setq index (concat index (make-string (% index-size 2) 0))))
    (concat
     "!<arch>\n"
     (and (or coff symbols) (nelisp-ar--member "/" index "0"))
     (and coff (nelisp-ar--member
                "/" (nelisp-ar--second-index (length members) offsets symbols) "0"))
     (unless (equal table "") (nelisp-ar--member "//" table (if coff "0" "")))
     (mapconcat (lambda (member)
                  (nelisp-ar--member (pop (car names)) (nth 1 member) (if coff "100644" "644")))
                members ""))))

(provide 'nelisp-ar-write)
;;; nelisp-ar-write.el ends here
