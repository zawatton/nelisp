;;; image-owner-probe.el --- what the image holds for one name -*- lexical-binding: t -*-

;; Loaded by tools/ai/image-owner.el inside the built runtime, after
;; `nemacs-runtime-dump-reinit'.  Reads the name from the environment variable
;; IMAGE_OWNER_NAME and prints one readable plist per link of its wrapper
;; chain.  It changes no function cell.

(defun image-owner-probe--strip (body)
  "BODY without docstring, `declare' and `interactive' forms."
  (when (and (stringp (car body)) (cdr body))
    (setq body (cdr body)))
  (while (memq (car-safe (car body)) '(declare interactive))
    (setq body (cdr body)))
  body)

(defun image-owner-probe--mentions (tree name)
  "Symbols in TREE that keep NAME under a private prefix, such as P--native-NAME."
  (let ((regexp (concat "--\\(?:native-\\|original-\\|orig-\\|gnu-\\|base-\\)?"
                        (regexp-quote (symbol-name name)) "\\'"))
        (todo (list tree)) (seen (make-hash-table :test 'eq)) (found nil))
    (while todo
      (let ((x (pop todo)))
        (cond
         ((and (or (consp x) (vectorp x)) (gethash x seen)))
         ((consp x) (puthash x t seen) (push (car x) todo) (push (cdr x) todo))
         ((vectorp x) (puthash x t seen) (dotimes (i (length x)) (push (aref x i) todo)))
         ((and x (symbolp x) (not (eq x name)) (not (memq x found))
               (string-match-p regexp (symbol-name x)) (fboundp x))
          (push x found)))))
    (nreverse found)))

(defun image-owner-probe--link (name fn role)
  "Print the plist of FN, reached from NAME in ROLE; return the next names."
  (let* ((macro (eq (car-safe fn) 'macro))
         (fn (if macro (cdr fn) fn))
         (alias (and (symbolp fn) fn))
         (advised (and (not alias) (fboundp 'advice--p) (advice--p fn)))
         (cell (and (not alias) (ignore-errors (nelisp--closure-cons fn))))
         (cell (if (eq (car-safe cell) 'closure) cell
                 (and (eq (car-safe fn) 'closure) fn)))
         (rec (and cell (boundp 'nelisp--fx-table) (gethash (nthcdr 3 cell) nelisp--fx-table)))
         (selector (and (vectorp rec) (> (length rec) 1) (integerp (aref rec 1)) (aref rec 1)))
         (runs (cond (alias 'alias)
                     ((byte-code-function-p fn) 'bytecode)
                     ((and selector (<= selector -16)) 'native-fxir)
                     ((memq selector '(-2 -3)) 'native-leaf)
                     ((vectorp rec) 'word-vm)
                     (cell 'interpreted)
                     ((subrp fn) 'native-builtin)
                     (t (type-of fn))))
         (next (cond (alias (list (cons alias "alias of")))
                     (advised (list (cons (advice--car fn) "advice function on")
                                    (cons (advice--cdr fn) "advised original of")))
                     (t (mapcar (lambda (s) (cons s "original kept by"))
                                (image-owner-probe--mentions
                                 (if cell (nthcdr 3 cell)
                                   (and (byte-code-function-p fn) (aref fn 2)))
                                 name)))))
         (print-level nil) (print-length nil) (print-circle nil))
    (prin1 (list :name name :role role :macro macro :runs runs
                 :primitive (and (subrp fn) t)
                 :advised (and advised t)
                 :selector selector
                 :file (and (symbolp name) (symbol-file name 'defun))
                 :doc (let ((d (ignore-errors (documentation fn t))))
                        (and (stringp d) (car (split-string d "\n"))))
                 :source (and cell (prin1-to-string
                                    (cons (nth 2 cell) (image-owner-probe--strip (nthcdr 3 cell)))))))
    (terpri)
    next))

(defun image-owner-probe (name)
  "Print what the image holds for NAME and every wrapper below it."
  (let ((todo (list (cons name "the name asked for"))) (seen nil))
    (while todo
      (let* ((item (pop todo))
             (x (car item))
             (role (cdr item)))
        (unless (member x seen)
          (push x seen)
          (cond
           ((not (symbolp x))
            (image-owner-probe--link name x (format "%s %s" role name)))
           ((not (fboundp x))
            (prin1 (list :name x :role role :runs 'void))
            (terpri))
           (t
            (setq todo (append (image-owner-probe--link x (symbol-function x) role) todo))))))))
  (let ((row (and (boundp 'nelisp-nc--table) (assq name nelisp-nc--table))))
    (when row
      (prin1 (list :row (nth 1 row)
                   :converted (and (boundp 'nelisp-nc--converted) (memq name nelisp-nc--converted) t)))
      (terpri)))
  (princ "IMAGE-OWNER-END\n"))

(image-owner-probe (intern (getenv "IMAGE_OWNER_NAME")))

;;; image-owner-probe.el ends here
