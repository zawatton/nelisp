;;; nelisp-buffer-local.el --- Mirror-owned buffer-local cells -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Explicit local cells use the same mirror and dynamic frames as ordinary
;; variables. This does not qualify automatic-local creation or watcher hooks.
(eval-when-compile (require 'nelisp-runtime-prims-decl nil t))
;; Provided by the standalone prelude or the native loader at run time.
(declare-function nelisp-buffer-local--release "nelisp-runtime")
(declare-function nelisp-buffer-local--note "nelisp-runtime")
(declare-function nelisp-buffer-local--new-cell "nelisp-runtime")
(declare-function nelisp--record-set "nelisp-runtime")
(declare-function nelisp--make-record "nelisp-runtime")
(declare-function nelisp--fast-hash-put "nelisp-runtime")
(declare-function nelisp-env--make-symbol-entry "nelisp-runtime")
(declare-function nelisp--fast-hash-get "nelisp-runtime")
(declare-function nelisp--record-ref "nelisp-runtime")
(declare-function nelisp-native-load--symbol-addr "nelisp-runtime")

;; Owned by scripts/nelisp-stdlib-prelude.el.
(defvar nelisp-buffer-local--owned)

(defvar nelisp-buffer-local--mirror nil)
(defvar nelisp-buffer-local--serial 0)
(defvar nelisp-buffer-local--root-api-indices nil
  "Build-derived indexes of begin/reserve/slot/end in the existing root API.")
(defun nelisp-buffer-local--mirror ()
  "Borrow the evaluator's mirror through an authenticated existing root API."
  (or nelisp-buffer-local--mirror
      (progn
        (unless nelisp-buffer-local--root-api-indices (require 'nelisp-native-load))
        (let* ((env (nelisp--native-env))
               (apis (if nelisp-buffer-local--root-api-indices
                         (mapcar #'nelisp--native-symbol-addr nelisp-buffer-local--root-api-indices)
                       (mapcar #'nelisp-native-load--symbol-addr
                               '("nl_root_pin_begin_v2" "nl_root_pin_reserve_v2"
                                 "nl_root_pin_slot_v2" "nl_root_pin_end_v2"))))
               (begin (nth 0 apis)) (reserve (nth 1 apis))
               (slot-api (nth 2 apis)) (end (nth 3 apis))
               (ticket (ptr-call begin env 0 0 0 0 0)))
          (unwind-protect
              (let* ((slot (ptr-call reserve env ticket 0 0 0 0))
                     (marker (ptr-call slot-api env ticket 0 0 0 0)))
                (unless (> slot 0) (error "Buffer-local mirror root unavailable"))
                (dotimes (i 4) (ptr-write-u64 slot (* i 8) (ptr-read-u64 env (* i 8))))
                (setq nelisp-buffer-local--mirror
                      (nelisp--native-unbox-reference slot env marker)))
            (unless (= (ptr-call end env ticket 0 0 0 0) 1)
              (error "Buffer-local mirror root ownership lost")))))))
(defun nelisp-buffer-local--legacy-entry (variable &optional create)
  "Return VARIABLE's canonical mirror entry; CREATE adds redirect metadata."
  (unless (symbolp variable) (signal 'wrong-type-argument (list 'symbolp variable)))
  (let* ((mirror (nelisp-buffer-local--mirror))
         (table (nelisp--record-ref mirror 0))
         (name (if (and (boundp 'nelisp--native-variable-aliases)
                        nelisp--native-variable-aliases)
                   (indirect-variable variable) variable))
         (seen nil)
         (uninterned (not (eq (intern-soft (symbol-name name)) name)))
         (key (if uninterned name (symbol-name name)))
         (entry (nelisp--fast-hash-get table key nil uninterned)))
    (while (and entry (> (length entry) 5) (nelisp--record-ref entry 4))
      (when (memq name seen) (signal 'cyclic-variable-indirection (list variable)))
      (push name seen)
      (setq name (nelisp--record-ref entry 4)
            uninterned (not (eq (intern-soft (symbol-name name)) name))
            key (if uninterned name (symbol-name name))
            entry (nelisp--fast-hash-get table key nil uninterned)))
    (when create
      (when (or (memq name '(nil t)) (keywordp name)
                (and entry (nelisp--record-ref entry 3)))
        (signal 'setting-constant (list variable)))
      (unless entry
        (setq entry (nelisp-env--make-symbol-entry))
        (nelisp--fast-hash-put table key entry uninterned))

      (when (<= (length entry) 6)
        (setq entry (nelisp--make-record 'symbol-entry
                     (nelisp--record-ref entry 0) (nelisp--record-ref entry 1)
                     (nelisp--record-ref entry 2) (nelisp--record-ref entry 3)
                     (and (> (length entry) 5) (nelisp--record-ref entry 4)) nil))
        (nelisp--fast-hash-put table key entry uninterned))
      (unless (nelisp--record-ref entry 5)
        (nelisp--record-set entry 5 (vector 'nelisp--current-buffer nil))))
    entry))
(defun nelisp-buffer-local--redirect-vector (variable &optional create)
  "Return VARIABLE's redirect vector without bootstrapping a native compiler.
The vector is [CURRENT-BUFFER-SYMBOL ((BUFFER . CELL-SYMBOL) ...)].  CREATE
makes it, refusing constants.  Natively it is the symbol's LOCALIZED state
(Doc 226 D9), read and written as the entry's slot 5 by the globals
operations; the symbol object itself never reaches Lisp."
  (if (not (and (boundp 'nelisp--native-variable-aliases) nelisp--native-variable-aliases))
      (let ((entry (nelisp-buffer-local--legacy-entry variable create)))
        (and entry (> (length entry) 6) (nelisp--record-ref entry 5)))
    (unless (symbolp variable) (signal 'wrong-type-argument (list 'symbolp variable)))
    ;; Reading slot 5 through the globals operation already follows aliases.
    ;; Creation also needs the canonical name to validate and install the slot.
    (let ((name (if create (indirect-variable variable) variable)))
      (when (and create (or (memq name '(nil t)) (keywordp name)
                            (nelisp--env-globals-op 'variable-entry-slot name 3)))
        (signal 'setting-constant (list variable)))
      (let ((redirect (nelisp--env-globals-op
                       (if create 'variable-entry-slot-create 'variable-entry-slot) name 5)))
        (cond ((vectorp redirect) redirect)
              (create (nelisp--env-globals-op
                       'variable-entry-slot-set name
                       (cons 5 (vector 'nelisp--current-buffer nil))))
              (t nil))))))
(defvar nelisp-buffer-local--decline (make-symbol "decline")
  "Answer of `nelisp--var-probe' when the full path has to run.")
(defun nelisp-buffer-local--redirect (variable)
  ;; An explicit local can only have been made after the mirror was opened.
  ;; A read-only predicate must not bootstrap the compiler during a watcher.
  (if (and (boundp 'nelisp--native-variable-aliases)
           nelisp--native-variable-aliases)
      (let ((redirect (if (fboundp 'nelisp--var-probe)
                          (nelisp--var-probe 0 variable 0)
                        0)))
        (cond ((vectorp redirect) redirect)
              ((eq redirect 0) (nelisp-buffer-local--redirect-vector variable))))
    (and nelisp-buffer-local--mirror
         (nelisp-buffer-local--redirect-vector variable))))
(defun nelisp-buffer-local-make (variable)
  "Create VARIABLE's explicit local cell in the current buffer, preserving void."
  (let* ((redirect (nelisp-buffer-local--redirect-vector variable t))
         (buffer (current-buffer)))
    (unless (assq buffer (aref redirect 1))
      ;; Cells are recycled: a killed buffer or local returns its cell.
      (let ((cell (nelisp-buffer-local--new-cell buffer (indirect-variable variable))))
        ;; Populate the private cell before publishing its watcher identity:
        ;; make-local-variable itself must not notify public variable watchers.
        (when (boundp variable) (set cell (symbol-value variable)))
        (put cell 'nelisp--buffer-local-buffer buffer)
        (put cell 'nelisp--buffer-local-variable (indirect-variable variable))
        (aset redirect 1 (cons (cons buffer cell) (aref redirect 1)))
        (nelisp-buffer-local--note buffer (indirect-variable variable) cell)))
    variable))
(defun nelisp-buffer-local--initialize-multibyte-cell (buffer flag)
  "Initialize BUFFER's private enable-multibyte-characters cell to FLAG.
Return the private cell.  This is a constructor operation and does not
change the native multibyte table."
  (let* ((variable (indirect-variable 'enable-multibyte-characters))
         (owned (gethash buffer nelisp-buffer-local--owned))
         (entry (assq variable owned))
         (cell (cdr entry))
         redirect)
    (unless (buffer-live-p buffer)
      (signal 'wrong-type-argument (list 'buffer-live-p buffer)))
    (unless entry
      ;; This is the constructor-only path proven to localize the constant
      ;; metadata without changing its constant flag.
      (setq redirect (nelisp--env-globals-op
                      'variable-entry-slot-create variable 5))
      (unless (vectorp redirect)
        (setq redirect (nelisp--env-globals-op
                        'variable-entry-slot-set variable
                        (cons 5 (vector 'nelisp--current-buffer nil)))))
      (unless (and (vectorp redirect)
                   (eq (aref redirect 0) 'nelisp--current-buffer))
        (error "Invalid multibyte redirect metadata"))
      (let ((pair (assq buffer (aref redirect 1))))
        (if pair
            (setq cell (cdr pair))
          (setq cell (nelisp-buffer-local--new-cell buffer variable))
          (set cell (and flag t))
          (put cell 'nelisp--buffer-local-buffer buffer)
          (put cell 'nelisp--buffer-local-variable variable)
          (aset redirect 1 (cons (cons buffer cell) (aref redirect 1)))
          (nelisp-buffer-local--note buffer variable cell)))
      (unless (assq variable (gethash buffer nelisp-buffer-local--owned))
        (nelisp-buffer-local--note buffer variable cell)))
    (set cell (and flag t))
    cell))
(defun nelisp-buffer-local--clone (source target)
  "Clone SOURCE's owned local values into TARGET using distinct cells."
  (let ((snapshot
         (mapcar (lambda (entry)
                   (let ((cell (cdr entry)))
                     (list (indirect-variable (car entry))
                           (boundp cell)
                           (and (boundp cell) (symbol-value cell)))))
                 (copy-sequence (gethash source nelisp-buffer-local--owned)))))
    (dolist (item snapshot)
      (let* ((variable (car item))
             (bound (cadr item))
             (value (nth 2 item))
             (target-entry (assq variable
                                 (gethash target nelisp-buffer-local--owned)))
             (target-cell (cdr target-entry)))
        (unless target-entry
          (when (eq variable 'enable-multibyte-characters)
            (error "Target lacks its constructor-owned multibyte cell"))
          (with-current-buffer target
            (nelisp-buffer-local-make variable))
          (setq target-entry
                (assq variable (gethash target nelisp-buffer-local--owned)))
          (unless target-entry
            (error "Manager failed to publish cloned local %S" variable))
          (setq target-cell (cdr target-entry)))
        (if bound
            (set target-cell value)
          (makunbound target-cell))))
    target))
(defun nelisp-buffer-local-p (variable &optional buffer)
  "Return non-nil for an explicit local cell in BUFFER, including void cells."
  (or (and (memq (let ((name (if (fboundp 'nelisp--var-probe)
                    (nelisp--var-probe 1 variable 0) 0)))
          (if (eq name 0) (indirect-variable variable) name))
          ;; The built-ins which buffer.c keeps local in every buffer.
          (quote (enable-multibyte-characters buffer-auto-save-file-format
                  buffer-auto-save-file-name buffer-backed-up buffer-display-count
                  buffer-display-time buffer-file-format buffer-file-name
                  buffer-file-truename buffer-invisibility-spec buffer-read-only
                  buffer-saved-size buffer-undo-list default-directory
                  local-minor-modes major-mode mark-active mode-name
                  point-before-scroll)))
           t)
      (let ((redirect (nelisp-buffer-local--redirect variable)))
        (and redirect (and (assq (or buffer (current-buffer)) (aref redirect 1)) t)))))
(defun nelisp-buffer-local-default (operation variable &optional value)
  "Perform OPERATION on the default binding without selecting a local cell."
  (unless (symbolp variable) (signal 'wrong-type-argument (list 'symbolp variable)))
  (if (and (boundp 'nelisp--native-variable-aliases) nelisp--native-variable-aliases)
      (if (memq variable '(nil t))
          (if (eq operation 'set) (signal 'setting-constant (list variable))
            (if (eq operation 'boundp) t variable))
        (if (keywordp variable)
            (if (eq operation 'set)
                (if (eq variable value) value (signal 'setting-constant (list variable)))
              (if (eq operation 'boundp) t variable))
        (nelisp--env-globals-op
         (cond ((eq operation 'set) 'variable-set-default)
               ((eq operation 'boundp) 'variable-default-boundp)
               (t 'variable-default-value)) variable value)))
  (let* ((redirect (nelisp-buffer-local--redirect variable))
         (locals (and redirect (aref redirect 1))))
    (unwind-protect
        (progn (when redirect (aset redirect 1 nil))
               (if (eq operation 'set) (set variable value)
                 (funcall operation variable)))
      (when redirect (aset redirect 1 locals))))))
(defun nelisp-buffer-local-kill (variable)
  "Remove VARIABLE's current local redirect, revealing its default binding."
  ;; GNU keeps this always-local built-in, including when named by an alias.
  (unless (eq (let ((name (if (fboundp 'nelisp--var-probe)
                    (nelisp--var-probe 1 variable 0) 0)))
          (if (eq name 0) (indirect-variable variable) name)) 'enable-multibyte-characters)
    (let ((redirect (nelisp-buffer-local--redirect variable)))
      (when redirect
        ;; data.c Fkill_local_variable tells the watchers of a localized
        ;; variable before removing anything, local binding or not; a
        ;; DEFVAR_PER_BUFFER variable returns before that.  It returns the
        ;; base symbol of an alias.
        (setq variable (indirect-variable variable))
        (when (and (fboundp 'emacs-parity-misc--notify)
                   (not (get variable 'nelisp--per-buffer)))
          (emacs-parity-misc--notify variable nil 'makunbound (current-buffer)))
        ;; CREATE authenticates the mutation guard even when no resize is needed.
        (nelisp-buffer-local--redirect-vector variable t)
        (let ((pair (assq (current-buffer) (aref redirect 1))))
          (when pair
            (aset redirect 1 (delq pair (aref redirect 1)))
            (nelisp-buffer-local--release (car pair) variable
                                          (cdr pair)))))))
  variable)
(when (fboundp 'nelisp--native-env)
  ;; The provider reports this built-in as local even in a fresh buffer.
  ;; Its initial default must exist before insert consults that local flag.
  (defvar enable-multibyte-characters t)
  (fset 'make-local-variable #'nelisp-buffer-local-make)
  (fset 'local-variable-p #'nelisp-buffer-local-p)
  (fset 'default-value
        (lambda (variable)
          (if (and (symbolp variable)
                   (not (memq variable '(nil t)))
                   (not (keywordp variable))
                   (boundp 'nelisp--native-variable-aliases)
                   nelisp--native-variable-aliases)
              (let ((value (if (fboundp 'nelisp--var-probe)
                               (nelisp--var-probe
                                2 variable nelisp-buffer-local--decline)
                             nelisp-buffer-local--decline)))
                (if (eq value nelisp-buffer-local--decline)
                    (nelisp--env-globals-op 'variable-default-value variable)
                  value))
            (nelisp-buffer-local-default 'symbol-value variable))))
  (fset 'default-boundp (lambda (variable) (nelisp-buffer-local-default 'boundp variable)))
  (fset 'set-default (lambda (variable value) (nelisp-buffer-local-default 'set variable value)))
  (fset 'kill-local-variable #'nelisp-buffer-local-kill))
(provide 'nelisp-buffer-local)
