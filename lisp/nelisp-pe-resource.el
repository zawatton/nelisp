;;; nelisp-pe-resource.el --- Windows resources: icon, version, manifest -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Encode the .rsrc section of a PE image.  A resource is a list
;; (TYPE ID LANGUAGE BYTES) of three integers and a unibyte string.
;; The output holds no dates, so equal inputs give equal bytes.

;;; Code:

(require 'cl-lib)

(defun nelisp-pe-resource--le (width &rest values)
  "Return VALUES as concatenated little-endian integers of WIDTH bytes."
  (mapconcat (lambda (value)
               (let (bytes)
                 (dotimes (index width)
                   (push (logand (ash value (* -8 index)) 255) bytes))
                 (apply #'unibyte-string (nreverse bytes))))
             values ""))

(defun nelisp-pe-resource--pad (bytes alignment)
  "Return BYTES with zeros appended up to a multiple of ALIGNMENT."
  (concat bytes (make-string (mod (- (length bytes)) alignment) 0)))

(defun nelisp-pe-resource--read (bytes offset width)
  "Return the little-endian integer of WIDTH bytes at OFFSET in BYTES."
  (let ((value 0))
    (dotimes (index width)
      (setq value (logior value (ash (aref bytes (+ offset index)) (* 8 index)))))
    value))

(defun nelisp-pe-resource--utf16-z (string)
  "Return STRING as UTF-16LE with a terminating NUL."
  (when (string-search "\0" string) (error "NUL in a resource string: %S" string))
  (concat (mapconcat
           (lambda (char)
             (cond ((or (<= #xd800 char #xdfff) (> char #x10ffff))
                    (error "Resource string is not Unicode text: %S" string))
                   ((< char #x10000) (nelisp-pe-resource--le 2 char))
                   (t (let ((rest (- char #x10000)))
                        (nelisp-pe-resource--le 2 (+ #xd800 (ash rest -10))
                                                (+ #xdc00 (logand rest #x3ff)))))))
           string "")
          (unibyte-string 0 0)))

(defun nelisp-pe-resource--keys (plist allowed)
  "Signal an error unless PLIST has only ALLOWED keys."
  (unless (and (proper-list-p plist) (zerop (% (length plist) 2)))
    (error "Expected a property list: %S" plist))
  (cl-loop for key in plist by #'cddr
           unless (memq key allowed) do (error "Unknown resource property: %S" key)))

;; ---- icon ----

(defun nelisp-pe-resource-icon (ico)
  "Return the RT_ICON and RT_GROUP_ICON resources for the .ico bytes ICO."
  (let* ((count (and (>= (length ico) 6) (nelisp-pe-resource--read ico 4 2)))
         (end (and count (+ 6 (* 16 count))))
         (group (and count (substring ico 0 6)))
         icons)
    (unless (and count (> count 0) (<= end (length ico))
                 (equal (substring ico 0 4) (unibyte-string 0 0 1 0)))
      (error "Invalid ICO header"))
    (dotimes (index count)
      (let* ((entry (+ 6 (* 16 index)))
             (size (nelisp-pe-resource--read ico (+ entry 8) 4))
             (start (nelisp-pe-resource--read ico (+ entry 12) 4)))
        (unless (and (> size 0) (<= end start) (<= (+ start size) (length ico)))
          (error "Invalid ICO image range"))
        ;; The group replaces each file offset by the number of its RT_ICON.
        (setq group (concat group (substring ico entry (+ entry 12))
                            (nelisp-pe-resource--le 2 (1+ index))))
        (push (list 3 (1+ index) #x409 (substring ico start (+ start size))) icons)))
    (nreverse (cons (list 14 1 #x409 group) icons))))

;; ---- version ----

(defconst nelisp-pe-resource--version-strings
  '((:comments . "Comments") (:company . "CompanyName") (:description . "FileDescription")
    (:version . "FileVersion") (:internal-name . "InternalName")
    (:copyright . "LegalCopyright") (:trademarks . "LegalTrademarks")
    (:original-filename . "OriginalFilename") (:product . "ProductName")
    (:product-version . "ProductVersion")))

(defun nelisp-pe-resource--version-block (key value-length textp value children)
  "Return a version block named KEY with VALUE bytes and CHILDREN blocks.
VALUE-LENGTH counts words when TEXTP is non-nil and bytes otherwise."
  (let ((body (concat (nelisp-pe-resource--le 2 value-length (if textp 1 0))
                      (nelisp-pe-resource--utf16-z key))))
    ;; The two bytes of the length field come before BODY.
    (dolist (part (if (string-empty-p value) children (cons value children)))
      (setq body (concat body (make-string (mod (- (+ 2 (length body))) 4) 0) part)))
    (when (> (+ 2 (length body)) #xffff) (error "Version resource is too large"))
    (concat (nelisp-pe-resource--le 2 (+ 2 (length body))) body)))

(defun nelisp-pe-resource--version-numbers (version)
  "Return the four leading numbers of the string VERSION, zero when absent."
  (let ((numbers (and (string-match "\\`[0-9]+\\(?:\\.[0-9]+\\)\\{0,3\\}" version)
                      (mapcar #'string-to-number
                              (split-string (match-string 0 version) "\\.")))))
    (dolist (number numbers)
      (when (> number 65535) (error "Version component exceeds 65535: %s" version)))
    (append numbers (make-list (- 4 (length numbers)) 0))))

(defun nelisp-pe-resource-version (info &optional dll)
  "Return the RT_VERSION resource for the plist INFO.
The keys are :version, :product-version, :product, :description, :company,
:copyright, :trademarks, :comments, :internal-name and :original-filename,
all strings, and :language, an integer (default #x409, US English).
Non-nil DLL marks the file as a library."
  (nelisp-pe-resource--keys
   info (cons :language (mapcar #'car nelisp-pe-resource--version-strings)))
  (let* ((version (or (plist-get info :version) "0.0.0"))
         (language (or (plist-get info :language) #x409))
         (info (append (list :version version
                             :product-version (or (plist-get info :product-version) version))
                       info))
         (words (lambda (key)
                  (pcase-let ((`(,a ,b ,c ,d)
                               (nelisp-pe-resource--version-numbers (plist-get info key))))
                    (list (logior (ash a 16) b) (logior (ash c 16) d)))))
         (fixed (apply #'nelisp-pe-resource--le 4
                       `(#xfeef04bd #x10000 ,@(funcall words :version)
                         ,@(funcall words :product-version)
                         #x3f 0 #x40004 ,(if dll 2 1) 0 0 0)))
         (strings (cl-loop for (key . name) in nelisp-pe-resource--version-strings
                           for value = (plist-get info key)
                           when value
                           collect (let ((bytes (nelisp-pe-resource--utf16-z value)))
                                     (nelisp-pe-resource--version-block
                                      name (/ (length bytes) 2) t bytes nil)))))
    (list 16 1 language
          (nelisp-pe-resource--version-block
           "VS_VERSION_INFO" (length fixed) nil fixed
           (list (nelisp-pe-resource--version-block
                  "StringFileInfo" 0 t ""
                  (list (nelisp-pe-resource--version-block
                         (format "%04x04b0" language) 0 t "" strings)))
                 (nelisp-pe-resource--version-block
                  "VarFileInfo" 0 t ""
                  (list (nelisp-pe-resource--version-block
                         "Translation" 4 nil (nelisp-pe-resource--le 2 language 1200) nil))))))))

;; ---- manifest ----

(defun nelisp-pe-resource--xml (string)
  "Return STRING quoted for an XML attribute."
  (mapconcat (lambda (char)
               (pcase char
                 (?& "&amp;") (?< "&lt;") (?> "&gt;") (?\" "&quot;")
                 (_ (when (< char 32) (error "Control character in manifest: %S" string))
                    (string char))))
             string ""))

(defun nelisp-pe-resource-manifest-xml (options)
  "Return application manifest text for the plist OPTIONS.
:name and :version identify the program.  :level is `asInvoker' (default),
`highestAvailable' or `requireAdministrator'.  Non-nil :dpi-aware declares
per-monitor scaling and non-nil :common-controls selects version 6 of the
common controls.  Every manifest declares Windows 10, long paths and UTF-8
as the process code page."
  (nelisp-pe-resource--keys options '(:name :version :level :dpi-aware :common-controls))
  (let ((level (or (plist-get options :level) 'asInvoker))
        (numbers (nelisp-pe-resource--version-numbers (or (plist-get options :version) "0")))
        (settings "http://schemas.microsoft.com/SMI/20"))
    (unless (memq level '(asInvoker highestAvailable requireAdministrator))
      (error "Invalid manifest :level: %S" level))
    (concat
     "<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"?>\n"
     "<assembly xmlns=\"urn:schemas-microsoft-com:asm.v1\" manifestVersion=\"1.0\">\n"
     "  <assemblyIdentity type=\"win32\" name=\""
     (nelisp-pe-resource--xml (or (plist-get options :name) "NeLisp.Application"))
     "\" version=\"" (mapconcat #'number-to-string numbers ".")
     "\" processorArchitecture=\"amd64\"/>\n"
     (if (plist-get options :common-controls)
         (concat
          "  <dependency><dependentAssembly>\n"
          "    <assemblyIdentity type=\"win32\" name=\"Microsoft.Windows.Common-Controls\""
          " version=\"6.0.0.0\" processorArchitecture=\"amd64\""
          " publicKeyToken=\"6595b64144ccf1df\" language=\"*\"/>\n"
          "  </dependentAssembly></dependency>\n")
       "")
     "  <trustInfo xmlns=\"urn:schemas-microsoft-com:asm.v3\"><security><requestedPrivileges>\n"
     "    <requestedExecutionLevel level=\"" (symbol-name level) "\" uiAccess=\"false\"/>\n"
     "  </requestedPrivileges></security></trustInfo>\n"
     "  <compatibility xmlns=\"urn:schemas-microsoft-com:compatibility.v1\"><application>\n"
     "    <supportedOS Id=\"{8e0f7a12-bfb3-4fe8-b9a5-48fd50a15a9a}\"/>\n"
     "  </application></compatibility>\n"
     "  <application xmlns=\"urn:schemas-microsoft-com:asm.v3\"><windowsSettings>\n"
     (if (plist-get options :dpi-aware)
         (concat "    <dpiAware xmlns=\"" settings "05/WindowsSettings\">true/pm</dpiAware>\n"
                 "    <dpiAwareness xmlns=\"" settings
                 "16/WindowsSettings\">PerMonitorV2</dpiAwareness>\n")
       "")
     "    <longPathAware xmlns=\"" settings "16/WindowsSettings\">true</longPathAware>\n"
     "    <activeCodePage xmlns=\"" settings "19/WindowsSettings\">UTF-8</activeCodePage>\n"
     "  </windowsSettings></application>\n"
     "</assembly>\n")))

(defun nelisp-pe-resource-manifest (manifest &optional dll)
  "Return the RT_MANIFEST resource for MANIFEST.
MANIFEST is XML text, or a plist for `nelisp-pe-resource-manifest-xml'.
Non-nil DLL selects the resource number that Windows reads from a DLL."
  (list 24 (if dll 2 1) #x409
        (encode-coding-string (if (stringp manifest) manifest
                                (nelisp-pe-resource-manifest-xml manifest))
                              'utf-8)))

;; ---- section ----

(defun nelisp-pe-resource-section (resources rva)
  "Return the .rsrc bytes for RESOURCES in a section loaded at RVA."
  (let* ((resources (sort (copy-sequence resources)
                          (lambda (a b)
                            (or (< (nth 0 a) (nth 0 b))
                                (and (= (nth 0 a) (nth 0 b))
                                     (or (< (nth 1 a) (nth 1 b))
                                         (and (= (nth 1 a) (nth 1 b))
                                              (< (nth 2 a) (nth 2 b)))))))))
         (group (lambda (entries key)
                  (let (groups)
                    (dolist (entry entries (nreverse (mapcar #'nreverse groups)))
                      (if (and groups (= (nth key entry) (nth key (caar groups))))
                          (push entry (car groups))
                        (push (list entry) groups))))))
         (types (funcall group resources 0))
         (names (mapcar (lambda (type) (funcall group type 1)) types))
         (size (lambda (count) (+ 16 (* 8 count))))
         ;; Directories by level, then the data entries, then the data.
         (name-table (funcall size (length types)))
         (language-table (+ name-table (cl-loop for type in names
                                                sum (funcall size (length type)))))
         (entry-table (+ language-table
                         (cl-loop for type in names
                                  sum (cl-loop for name in type
                                               sum (funcall size (length name))))))
         (data (+ entry-table (* 16 (length resources))))
         (directory (lambda (entries)
                      (concat (nelisp-pe-resource--le 4 0 0 0)
                              (nelisp-pe-resource--le 2 0 (length entries))
                              (mapconcat (lambda (entry)
                                           (nelisp-pe-resource--le 4 (car entry) (cdr entry)))
                                         entries ""))))
         level-1 level-2 level-3 entries payload)
    (unless resources (error "A resource section needs a resource"))
    (dolist (resource resources)
      (pcase-let ((`(,type ,id ,language ,bytes) resource))
        (unless (and (cl-every (lambda (n) (and (integerp n) (<= 0 n #xffff)))
                               (list type id language))
                     (stringp bytes) (not (multibyte-string-p bytes)))
          (error "Invalid resource: type %S id %S language %S" type id language))))
    (dolist (type names)
      (push (cons (nth 0 (caar type)) (logior #x80000000 name-table)) level-1)
      (push (funcall directory
                     (mapcar (lambda (name)
                               (prog1 (cons (nth 1 (car name)) (logior #x80000000 language-table))
                                 (setq language-table
                                       (+ language-table (funcall size (length name))))))
                             type))
            level-2)
      (setq name-table (+ name-table (funcall size (length type))))
      (dolist (name type)
        (when (/= (length name) (length (delete-dups (mapcar #'caddr name))))
          (error "Duplicate resource: type %d id %d" (nth 0 (car name)) (nth 1 (car name))))
        (push (funcall directory
                       (mapcar (lambda (resource)
                                 (prog1 (cons (nth 2 resource) entry-table)
                                   (setq entry-table (+ entry-table 16))))
                               name))
              level-3)
        (dolist (resource name)
          (let ((bytes (nelisp-pe-resource--pad (nth 3 resource) 8)))
            (push (nelisp-pe-resource--le 4 (+ rva data) (length (nth 3 resource)) 0 0) entries)
            (push bytes payload)
            (setq data (+ data (length bytes)))))))
    (apply #'concat (funcall directory (nreverse level-1))
           (append (nreverse level-2) (nreverse level-3) (nreverse entries)
                   (nreverse payload)))))

(provide 'nelisp-pe-resource)
;;; nelisp-pe-resource.el ends here
