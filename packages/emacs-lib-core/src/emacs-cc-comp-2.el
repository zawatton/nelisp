;;; emacs-cc-comp-2.el --- GNU comp.c primitives in Lisp -*- lexical-binding: t; -*-

;;; Code:

(defvar nelisp-eln-registration-isolated-namespace)
(defvar nelisp-eln-metadata-expected-abi-hash)
(defvar nelisp--eln-abi-hash)

(defun nelisp--load-eln-registration (filename)
  "Admit FILENAME and return its exports in an isolated namespace."
  (require 'emacs-parity-core-vars)
  (nelisp--initialize-eln-abi)
  (require 'nelisp-eln-registration)
  (let ((load-file-name filename)
        (nelisp-eln-metadata-expected-abi-hash nelisp--eln-abi-hash)
        (nelisp-eln-registration-isolated-namespace
         (nelisp-eln-registration-make-isolated-namespace)))
    (nelisp-eln-registration-load filename)))

(unless (fboundp 'native-elisp-load)
  (defun native-elisp-load (filename &optional late-load)
    "Load native elisp code FILENAME.
LATE-LOAD has to be non-nil when loading for deferred compilation."
    (unless (stringp filename)
      (signal 'wrong-type-argument (list 'stringp filename)))
    (cond
     ((string-empty-p filename)
      (signal 'native-lisp-file-inconsistent (list filename)))
     ((not (file-exists-p filename))
      (signal 'native-lisp-load-failed
              (list "file does not exists" filename)))
     ((file-directory-p filename)
      (signal 'native-lisp-load-failed
              (list filename (concat filename ": cannot read file data: Is a directory"))))
     ((with-temp-buffer
        (set-buffer-multibyte nil)
        (insert-file-contents-literally filename nil 0 4)
        (equal (buffer-string) (unibyte-string 127 ?E ?L ?F)))
      ;; Admit the complete unit before changing any existing definition.
      (let* ((load-file-name filename)
             (registration (nelisp--load-eln-registration filename))
             (first (plist-get registration :callable))
             (second (plist-get registration :callable2)))
        (if late-load
            ;; The current emitter's top-level entry only constructs exports.
            ;; Admission ran it in isolation. Publish only deferred names, as
            ;; GNU's late_top_level_run does, with no normal load side effects.
            (progn
              (require 'emacs-cc-comp-1)
              (comp--late-register-subr (plist-get registration :name)
                                        nil nil nil nil nil registration)
              (when second
                (comp--late-register-subr (plist-get registration :name2)
                                          nil nil nil nil nil registration)))
          (defalias (plist-get registration :name) first)
          (when second
            (defalias (plist-get registration :name2) second))
          (or second first))))
     (t
      (signal 'native-lisp-load-failed
              (list filename (concat filename ": file too short")))))))

(provide 'emacs-cc-comp-2)

;;; emacs-cc-comp-2.el ends here
