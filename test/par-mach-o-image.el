;;; par-mach-o-image.el --- Mach-O files are the same bytes on both hosts -*- lexical-binding: t; -*-

;; The Mach-O writers are Lisp and must not depend on the Lisp that runs
;; them: this prints the size and the SHA-256 of what they produce.

(let ((lisp (expand-file-name
             "../lisp/" (file-name-directory
                         (or load-file-name buffer-file-name)))))
  (dolist (file '("nelisp-static-linker" "nelisp-mach-o-write"
                  "nelisp-mach-o-codesign" "nelisp-mach-o-image"))
    (load (concat lisp file ".el") nil t t)))

(defun par-mach-o-image-print (name bytes)
  (prin1 (list name (multibyte-string-p bytes) (length bytes)
               (secure-hash 'sha256 bytes)))
  (terpri))

(defun par-mach-o-image-file (file)
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally file)
    (buffer-string)))

(let* ((ret (unibyte-string #xC0 #x03 #x5F #xD6))
       (text (concat (unibyte-string 0 0 0 #x94) ret ret))
       (symbols (list (nelisp-link-symbol "main" 0)
                      (nelisp-link-symbol "helper" 8)
                      (nelisp-link-symbol "table" 0 :section 'data
                                          :type 'object)))
       (relocs (list (nelisp-link-reloc 0 'b26-pc "puts")
                     '(:section data :offset 8 :type abs64 :symbol "helper")
                     '(:section data :offset 16400 :type abs64
                                :symbol "environ" :addend 3)
                     '(:section rodata :offset 0 :type abs64
                                :symbol "table" :addend 16)))
       (unit (lambda ()
               (nelisp-link-unit-make
                "u" (list (cons 'text text) (cons 'rodata (make-string 13 200))
                          (cons 'data (make-string 20000 7)) (cons 'bss 100))
                symbols relocs)))
       (imports '((:name "puts") (:name "environ" :data t :weak t)))
       (file (make-temp-file "par-macho")))
  (par-mach-o-image-print
   "object" (nelisp-mach-o--build-bytes
             (list :machine 'aarch64 :text text :rodata (make-string 16 200)
                   :data (make-string 24 7) :bss-size 5
                   :symbols (append symbols
                                    '((:name "puts" :section undef
                                             :bind global)))
                   :relocs '((:offset 0 :type b26-pc :symbol "puts"
                                      :addend -4)))))
  (let ((plain (nelisp-mach-o--build-executable
                (list :text text :data (make-string 9 250) :bss-size 3))))
    (par-mach-o-image-print "plain" plain)
    (par-mach-o-image-print "signed"
                            (nelisp-mach-o-codesign-bytes plain "plain é")))
  (nelisp-mach-o-image-link file (list (funcall unit)) :entry "main" :sign "par"
                      :exports '("main" "helper" "table") :imports imports)
  (par-mach-o-image-print "execute" (par-mach-o-image-file file))
  (nelisp-mach-o-image-link file (list (funcall unit)) :filetype 'dylib
                      :sign "par" :install-name "@rpath/libé.dylib"
                      :current-version "1.2.3" :exports '("main" "table")
                      :imports imports)
  (par-mach-o-image-print "dylib" (par-mach-o-image-file file))
  (delete-file file)
  (dolist (form '((nelisp-mach-o-codesign-bytes "x" "x")
                  (nelisp-mach-o--version "1.300")
                  (nelisp-mach-o-image-build '(:filetype core))
                  (nelisp-mach-o-image-exports-trie '(("a" . 1) ("a" . 2)))))
    (prin1 (condition-case problem (eval form t) (error problem)))
    (terpri)))

;;; par-mach-o-image.el ends here
