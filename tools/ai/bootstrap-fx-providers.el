;;; bootstrap-fx-providers.el --- Catalogue source replay providers -*- lexical-binding: t; -*-

;; Run only in the source replay image. The .elc producer consumes the alist;
;; it does not carry unsupported source bodies into the shipped image.
(load (expand-file-name "bootstrap-fx-admission.el"
                        (file-name-directory load-file-name)) nil t t)

(let ((counts (make-hash-table :test 'eq)))
  (maphash (lambda (body state) (when (integerp state) (puthash body state counts)))
           nelisp--fx-table)
  ;; Match the tier gate's bounded normal buffer/file warm-up.
  (with-temp-buffer
    (dotimes (_ 4)
      (erase-buffer) (insert "one\ntwo\n")
      (buffer-line-statistics) (current-column))
    (file-truename default-directory)
    ;; Include ordinary printing: the earlier census warmed these providers
    ;; while emitting its rows, after observing the other function cells.
    (prin1 '(bootstrap-provider . t) t)
    (terpri t))
  (mapatoms
   (lambda (name)
     (when (fboundp name)
       (let* ((definition (symbol-function name))
              (macro (eq (car-safe definition) 'macro))
              (fn (nelisp--closure-cons (if macro (cdr definition) definition)))
              (body (and (eq (car-safe fn) 'closure) (nthcdr 3 fn)))
              (state (and body (gethash body nelisp--fx-table)))
              (owner (and body (gethash body nelisp--fx-pending)))
              (owner-fn (and owner (fboundp owner)
                             (nelisp--closure-cons (symbol-function owner))))
              (stale (and owner (not (eq body (nthcdr 3 owner-fn)))))
              (touched (and (integerp state) (< state (gethash body counts 1000000)))))
         ;; Complete warmed bodies, macro expanders used by source replay,
         ;; and held providers whose pending owner has been redefined.
         ;; Macro expansion can stop below the normal call countdown even
         ;; when the previous bake retained an FX expander.
         (when (and body (or touched stale (and macro (integerp state))))
           (when (and (vectorp state) (not (nemacs-runtime-dump--fx-shape-p state fn)))
             (setcdr (cdr fn) (cons (nth 2 fn) (copy-sequence body)))
             (setq body (nthcdr 3 fn) state nil))
           (when (or (null state) (integerp state) (eq state 'none))
             (remhash body nelisp--fx-table)
             (nelisp--fx-register-fn
              (unless (or macro (not (nelisp--fx-env-ok-p (nth 1 fn)))) name) fn t))))))))
;; The catalogue must not depend on how often a function happened to run during
;; the source replay.  Like the dump's own warm-up (`nelisp--fx-warm-for-dump'),
;; compile the profile names that are still pending (countdown or no state yet).
(when (boundp 'nelisp--fx-warm-names)
  (dolist (n (if (fboundp 'nelisp--fx-profile-names)
                 (nelisp--fx-profile-names)
               nelisp--fx-warm-names))
    (let* ((fn (and (symbolp n) (fboundp n)
                    (nelisp--closure-cons (symbol-function n))))
           (state (and (eq (car-safe fn) 'closure)
                       (gethash (nthcdr 3 fn) nelisp--fx-table))))
      (when (and (eq (car-safe fn) 'closure)
                 (or (null state) (integerp state)))
        (remhash (nthcdr 3 fn) nelisp--fx-table)
        (remhash (nthcdr 3 fn) nelisp--fx-pending)
        (condition-case nil (nelisp--fx-register n) (error nil))))))
(setq nelisp-fx-enabled nil)
(let ((providers nil) (owners nil) (sources (make-hash-table :test 'eq))
      (print-circle t) (print-gensym t)
      (print-length nil) (print-level nil) (rejections nil))
  (dolist (entry load-history)
    (when (stringp (car entry))
      (dolist (item (cdr entry))
        (when (and (consp item) (eq (car item) 'defun)
                   (not (gethash (cdr item) sources)))
          (puthash (cdr item) (car entry) sources)))))
  (mapatoms
   (lambda (name)
     (when (fboundp name)
       (let* ((fn (symbol-function name))
              (macro (eq (car-safe fn) 'macro))
              (closure (nelisp--closure-cons (if macro (cdr fn) fn)))
              (record (and (eq (car-safe closure) 'closure)
                           (gethash (nthcdr 3 closure) nelisp--fx-table))))
         (when (and (vectorp record) (nemacs-runtime-dump--fx-shape-p record closure))
           (let ((reason (nelisp-bootstrap-fx--admission closure)))
             (if reason
                 (push (cons name reason) rejections)
               (let ((owner (or (and (symbolp (aref record 4))
                                     (gethash (aref record 4) sources))
                                (gethash name sources))))
                 (push (cons name owner) owners)
                 ;; Recreate captured objects at their original installer.
                 (push (cons name
                             (if (or (null owner)
                                     (not (nelisp--fx-env-ok-p (nth 1 closure))))
                                 '(:replay t)
                               (if macro (cons 'macro closure) closure)))
                       providers)))))))))
  ;; The catalogue holds raw bytes, so name the coding system: GNU would ask for
  ;; one.  This also avoids `select-safe-coding-system' on a multi-megabyte string.
  (let ((coding-system-for-write 'utf-8-emacs-unix))
    (with-temp-file (getenv "NELISP_BOOTSTRAP_FX_OUT")
      (prin1 (list :version 1 :providers
                   (sort providers (lambda (a b) (string< (symbol-name (car a))
							  (symbol-name (car b)))))
                   :owners owners :rejections rejections)
             (current-buffer))
      (terpri (current-buffer)))))
(kill-emacs 0)
