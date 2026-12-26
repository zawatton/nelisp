;;; emacs-coding-systems.el --- Safe coding systems for non-ASCII text -*- lexical-binding: t; -*-

;;; Code:

(defvar emacs-cc-coding--hash)
(defvar coding-system-list)
(declare-function emacs-cc-coding-4--attr "emacs-cc-coding-4")
(declare-function emacs-cc-charset--char-charset "emacs-cc-charset-3")
(declare-function emacs-cc-charset--translate "emacs-cc-charset-3")

;;;###autoload
(defun emacs-coding-systems--encodable-p (char attrs)
  "coding.c char_encodable_p: whether the system of ATTRS can encode CHAR."
  (let ((table (emacs-cc-coding-4--attr attrs 'encode-tbl)))
    (when (symbolp table)
      (setq table (get table 'translation-table)))
    (and (emacs-cc-charset--char-charset
          (emacs-cc-charset--translate table char)
          (emacs-cc-coding-4--attr attrs 'charset-list))
         t)))

;;;###autoload
(defun emacs-coding-systems--find-for-text (text exclude)
  "Return coding systems for multibyte TEXT, skipping systems in EXCLUDE."
  (let ((seen (make-char-table nil))
        (chars nil)
        (safe nil))
    (dolist (char (string-to-list text))
      (when (and (>= char 128) (not (aref seen char)))
        (aset seen char t)
        (push char chars)))
    (dolist (coding coding-system-list)
      (unless (or (memq coding exclude) (memq coding safe)
                  (memq coding '(raw-text no-conversion)))
        (let* ((attrs (aref (gethash coding emacs-cc-coding--hash) 0))
               (base (emacs-cc-coding-4--attr attrs 'base-name))
               (ids (emacs-cc-coding-4--attr attrs 'charset-list))
               (table (emacs-cc-coding-4--attr attrs 'encode-tbl)))
          (when (symbolp table)
            (setq table (get table 'translation-table)))
          (when (and (eq coding base) ids
                     (catch 'unsafe
                       (dolist (char chars)
                         (unless (emacs-cc-charset--char-charset
                                  (emacs-cc-charset--translate table char) ids)
                           (throw 'unsafe nil)))
                       t))
            (push coding safe)))))
    ;; coding.c preserves the order of the registry before Lisp sorts
    ;; these systems by their suitability for the current language.
    (nconc (nreverse safe) (list 'raw-text 'no-conversion))))

(provide 'emacs-coding-systems)
;;; emacs-coding-systems.el ends here
