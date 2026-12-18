;;; nelisp-fxir-native-external.el --- Exact external bytecode providers -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

(defun nelisp-nc--external-same-p (left right)
  "Compare literal compiler data, allowing a bijection of uninterned symbols.
The same map covers the complete signature, including nested constants."
  (let (forward backward seen)
    (cl-labels
        ((same (a b)
           (cond
            ((eq a b) t)
            ((and (symbolp a) (symbolp b)
                  (string= (symbol-name a) (symbol-name b))
                  (not (eq a (intern-soft (symbol-name a))))
                  (not (eq b (intern-soft (symbol-name b)))))
             (let ((old (assq a forward)))
               (if old (eq (cdr old) b)
                 (unless (assq b backward)
                   (push (cons a b) forward) (push (cons b a) backward) t))))
            ((and (byte-code-function-p a) (byte-code-function-p b))
             (and (= (length a) (length b))
                  (or (memq b (cdr (assq a seen)))
                      (progn
                        (push (list a b) seen)
                        (let ((i 0) (ok t))
                          (while (and ok (< i (length a)))
                            (setq ok (same (aref a i) (aref b i)) i (1+ i)))
                          ok)))))
            ((and (stringp a) (stringp b))
             (and (eq (multibyte-string-p a) (multibyte-string-p b))
                  (equal-including-properties a b)))
            ((and (consp a) (consp b))
             (or (memq b (cdr (assq a seen)))
                 (progn (push (list a b) seen)
                        (and (same (car a) (car b)) (same (cdr a) (cdr b))))))
            ((and (vectorp a) (vectorp b) (= (length a) (length b)))
             (or (memq b (cdr (assq a seen)))
                 (progn
                   (push (list a b) seen)
                   (let ((i 0) (ok t))
               (while (and ok (< i (length a)))
                 (setq ok (same (aref a i) (aref b i)) i (1+ i)))
                     ok))))
            (t (equal a b)))))
      (same left right))))

(defun nelisp-nc--external-signature (function)
  "The executable fields of a materialized GNU bytecode FUNCTION."
  (when (byte-code-function-p function)
    (when (fboundp 'fetch-bytecode) (fetch-bytecode function))
    (list (aref function 0) (aref function 1)
          (aref function 2) (aref function 3))))

(defun nelisp-nc--external-publish (provider)
  "Adopt PROVIDER only after exact bytecode and ordinary native-row checks.
PROVIDER is (NAME SIGNATURE SOURCE-TEXT DYNAMIC). No interpreted replacement is
published when a signature, compilation, or native conversion check fails."
  (let* ((name (nth 0 provider))
         (original (and (fboundp name) (symbol-function name)))
         (signature (nelisp-nc--external-signature original)))
    (when (and signature (nelisp-nc--external-same-p signature (nth 1 provider)))
      (let* ((form (car (read-from-string (nth 2 provider))))
             (probe (make-symbol "external-native-provider"))
             (definition (cons 'defun (cons probe (cddr form))))
             (function nil) (record nil))
        (eval definition (not (nth 3 provider)))
        (setq function (symbol-function probe))
        (nelisp--fx-register-fn name function t)
        (setq record (gethash (nthcdr 3 (nelisp-nc--closure-list function)) nelisp--fx-table))
        (when (and (vectorp record)
                   (or (<= (aref record 1) -16)
                       (nelisp-nc--convert name function))
                   (eq original (symbol-function name))
                   (nelisp-nc--external-same-p
                    (nelisp-nc--external-signature original) (nth 1 provider)))
          (fset name function)
          (nelisp-nc--register-callees name)
          t)))))

(defun nelisp-nc--external-after-load (file)
  "Try the exact providers associated with loaded FILE's basename."
  (when (and (stringp file) (fboundp 'nelisp-nc--external-data)
             (not (get 'nelisp-nc--external-after-load 'busy)))
    (let ((table (or (get 'nelisp-nc--external-after-load 'table)
                     (let ((new (make-hash-table :test 'equal)))
                       (dolist (group (nelisp-nc--external-data))
                         (puthash (if (consp (car group)) (caar group) (car group))
                                  (cdr group) new))
                       (put 'nelisp-nc--external-after-load 'table new) new))))
      (when (gethash (file-name-nondirectory file) table)
        (unwind-protect
            (progn
              (put 'nelisp-nc--external-after-load 'busy t)
              (dolist (provider (gethash (file-name-nondirectory file) table))
                (condition-case error
                    (put (car provider) 'nelisp-native-external-admission
                         (if (nelisp-nc--external-publish provider) 'native 'rejected))
                  (error (put (car provider) 'nelisp-native-external-admission error)))))
          (put 'nelisp-nc--external-after-load 'busy nil))))))

(defun nelisp-nc--external-install (&optional file)
  "Install module callbacks after GNU's load machinery is available.
FILE is the ordinary after-load hook argument. A nil FILE explicitly
finishes registration after application-image preload."
  (when (and (fboundp 'nelisp-nc--external-data) (fboundp 'eval-after-load)
             (or (null file)
                 (and (stringp file)
                      (member (file-name-nondirectory file) '("subr.el" "subr.elc")))))
    (let ((definition (symbol-function 'eval-after-load)))
      (unless (eq definition (get 'nelisp-nc--external-install 'installed))
        (dolist (group (nelisp-nc--external-data))
          (let* ((module (car group))
                 (file (if (consp module) (car module) module))
                 (trigger (if (consp module) (cdr module) module)))
            (eval-after-load trigger (list 'nelisp-nc--external-after-load file))))
        (put 'nelisp-nc--external-install 'installed definition)))
    (remove-hook 'after-load-functions #'nelisp-nc--external-install)))
