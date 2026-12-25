;;; nelisp-gui-xcb-macros.el --- Compile-time native call expansion -*- lexical-binding: t; -*-

;;; Commentary:

;; Kept apart from nelisp-gui-xcb.el so that GUI startup does not load it.
;; Require it inside `eval-when-compile'.  nelisp-gui-xcb.el describes the
;; call sites and holds the functions that the expansion uses.

;;; Code:

(defun nelisp-gui-xcb--call-site-symbol (name signature)
  "Return the site symbol of NAME called with SIGNATURE.
`nelisp-gui-xcb--call-site-resolve' decodes the letters."
  (intern (concat name "/"
                  (mapcar (lambda (type)
                            (cdr (assq type '((:void . ?v) (:pointer . ?p) (:double . ?d)
                                              (:sint8 . ?b) (:sint16 . ?h) (:sint32 . ?i)
                                              (:sint64 . ?l) (:uint8 . ?B) (:uint16 . ?H)
                                              (:uint32 . ?I) (:uint64 . ?L)))))
                          signature))))

(defmacro nelisp-gui-xcb-fast-call (name signature &rest args)
  "Call scalar NAME with SIGNATURE and ARGS like `nelisp-gui-xcb-call'.
NAME must be a literal string and SIGNATURE a literal vector for the direct
path; other forms expand to `nelisp-gui-xcb-call'."
  (let* ((arity (and (vectorp signature) (1- (length signature))))
         (integer-types '(:pointer :uint8 :sint8 :uint16 :sint16
                          :uint32 :sint32 :uint64 :sint64))
         (eligible (and (stringp name) arity (<= 0 arity 6)
                        (= arity (length args))
                        (memq (aref signature 0) (cons :void integer-types))))
         (mask 0) (bindings nil) (checks nil) (values nil) (index 1))
    (when eligible
      (dolist (arg args)
        (let ((type (aref signature index))
              (var (make-symbol (format "a%d" index))))
          (cond ((and (eq type :double) (<= index 4))
                 (setq mask (logior mask (ash 1 (1- index))))
                 (push `(,var ,arg) bindings)
                 (push `(numberp ,var) checks)
                 (push `(float ,var) values))
                ((memq type integer-types)
                 (push `(,var ,arg) bindings)
                 (push `(integerp ,var) checks)
                 (push var values))
                (t (setq eligible nil))))
        (setq index (1+ index))))
    (if (not eligible)
        `(nelisp-gui-xcb-call ,name ,signature ,@args)
      (let* ((site (nelisp-gui-xcb--call-site-symbol name signature))
             (void (eq (aref signature 0) :void))
             (address (make-symbol "address"))
             (values (nreverse values))
             (padded (append values (make-list (- 6 arity) 0)))
             (call (if (= mask 0)
                       `(ptr-call ,address ,@padded)
                     `(ptr-call-typed ,address ,mask ,@padded)))
             (raw (mapcar #'car (reverse bindings))))
        (if-let* ((shared (cond ((and (= arity 1) (= mask 0))
                                 'nelisp-gui-xcb--call-1)
                                ((equal signature [:void :pointer :double :double])
                                 'nelisp-gui-xcb--call-point)))
                  (form `(,shared ',site ,@args)))
            (if void `(progn ,form nil) form)
          `(let* (,@(nreverse bindings)
                  (,address (gethash ',site nelisp-gui-xcb--call-sites)))
             (if (and ,address ,@(nreverse checks))
                 ,(if void `(progn ,call nil) call)
               (nelisp-gui-xcb--call-site-resolve ',site ,@raw))))))))

(provide 'nelisp-gui-xcb-macros)
;;; nelisp-gui-xcb-macros.el ends here
