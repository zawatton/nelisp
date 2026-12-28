;;; par-varref1-buffer-cell.el --- Buffer variable cell parity -*- lexical-binding: t; -*-

(defvar vr1-value 'default)
(defvar vr1-alias)
(defvaralias 'vr1-alias 'vr1-value)
(defvar vr1-log nil)
(defvar vr1-permanent 'base)
(put 'vr1-permanent 'permanent-local t)

(defun vr1-read () vr1-value)
(defun vr1-symbol-read (symbol) (symbol-value symbol))
(defvar vr1-byte-reader (byte-compile '(lambda () vr1-value)))
(defun vr1-byte-read () (funcall vr1-byte-reader))
(defun vr1-watch (sym value op where)
  (push (list sym value op (and where (bufferp where) (buffer-name where))) vr1-log))
(add-variable-watcher 'vr1-value #'vr1-watch)

;; VARREF1_FAULT selects exactly one broken operation; each named mutation
;; changes its corresponding GNU golden row: kill-local, kill-all,
;; dynamic-cross-buffer, setq-default, watch-local, alias-redefine,
;; bytecode-varref, or set-buffer.

(defun vr1-row (label value)
  (prin1 (list label value))
  (terpri))

(let* ((a (generate-new-buffer " *vr1-a*" t))
       (b (generate-new-buffer " *vr1-b*" t))
       (fault (getenv "VARREF1_FAULT")))
  (unwind-protect
      (progn
        ;; The first buffer has a local, the second uses the default.  Repeated
        ;; calls exercise warmed source, symbol-value, and bytecode readers.
        (with-current-buffer a (setq-local vr1-value '(local-a)))
        (vr1-row 'warm
                 (list (with-current-buffer a (list (vr1-read) (vr1-read)
                                                    (vr1-symbol-read 'vr1-value) (vr1-byte-read)))
                       (with-current-buffer b (list (vr1-read) (vr1-read)
                                                    (vr1-symbol-read 'vr1-value) (vr1-byte-read)))))
        (vr1-row 'explicit-switch
                 (with-current-buffer a
                   (list (vr1-read)
                         (progn (unless (equal fault "set-buffer") (set-buffer b)) (vr1-read))
                         (progn (set-buffer a) (vr1-read)))))

        (with-current-buffer a
          (unless (equal fault "kill-local") (kill-local-variable 'vr1-value)))
        (vr1-row 'kill-local (with-current-buffer a (list vr1-value
                                                          (local-variable-p 'vr1-value))))

        (with-current-buffer a
          (setq-local vr1-value 'local-again)
          (setq-local vr1-permanent 'permanent-a)
          (unless (equal fault "kill-all") (kill-all-local-variables)))
        (vr1-row 'kill-all (with-current-buffer a (list vr1-value
                                                        (local-variable-p 'vr1-value)
                                                        vr1-permanent
                                                        (local-variable-p 'vr1-permanent))))

        ;; Dynamic binding in A remains visible while B is selected, then both
        ;; the dynamic and buffer selection unwind to their prior values.
        (with-current-buffer a
          (setq-local vr1-value 'after-kill-all)
          (let ((vr1-value '(dynamic-a)))
            (vr1-row 'dynamic-cross-buffer
                     (list (list (vr1-read) (vr1-symbol-read 'vr1-value) (vr1-byte-read))
                           (with-current-buffer b
                             (if (equal fault "dynamic-cross-buffer")
                                 (list (default-value 'vr1-value))
                               (list (vr1-read) (vr1-symbol-read 'vr1-value) (vr1-byte-read))))
                           (vr1-read))))
          (vr1-row 'after-dynamic (list (vr1-read) (local-variable-p 'vr1-value))))

        ;; setq-default must initialize/change the default without creating a
        ;; local cell in a buffer that did not have one.
        (unless (equal fault "setq-default") (setq-default vr1-value '(new-default)))
        (vr1-row 'default-no-local
                 (with-current-buffer b (list (vr1-read) (local-variable-p 'vr1-value)
                                              (default-value 'vr1-value))))

        ;; Local writes and default writes report watcher events with buffer
        ;; identity.  Keep results sorted by execution order.
        (setq vr1-log nil)
        (with-current-buffer a (set (make-local-variable 'vr1-value) '(watched-local)))
        (with-current-buffer a (setq vr1-value '(watched-setq)))
        (unless (equal fault "watch-local")
          (with-current-buffer b (set (make-local-variable 'vr1-value) '(watched-b))))
        (vr1-row 'watch-local (nreverse vr1-log))
        (setq vr1-log nil)
        (setq-default vr1-value '(watched-default))
        (vr1-row 'watch-default (nreverse vr1-log))

        ;; An alias follows the local cell through redefinition of the alias.
        (with-current-buffer a (setq-local vr1-value '(alias-local)))
        (let ((before (with-current-buffer a (list vr1-alias (symbol-value 'vr1-alias)))))
          (unless (equal fault "alias-redefine")
            (let ((warning-suppress-types '(defvaralias)))
              (defvaralias 'vr1-alias 'vr1-permanent)))
          (vr1-row 'alias-local-redefine
                   (list before (indirect-variable 'vr1-alias)
                         (with-current-buffer a (list vr1-alias (symbol-value 'vr1-alias)))
                         (with-current-buffer b (list vr1-alias (symbol-value 'vr1-alias)))))

        ;; Explicitly contrast direct source, public symbol-value, and a
        ;; compiled bytecode varref while another buffer is selected.
        (vr1-row 'read-routes
                 (with-current-buffer a
                   (list (vr1-read) (vr1-symbol-read 'vr1-value)
                         (if (equal fault "bytecode-varref")
                             (default-value 'vr1-value)
                           (vr1-byte-read))
                         (with-current-buffer b
                           (list (vr1-read) (vr1-symbol-read 'vr1-value) (vr1-byte-read))))))

        ;; Error/value coverage: non-fixnum value and a void local cell.
        (with-current-buffer a (setq-local vr1-value '(non-fixnum . payload)))
        (vr1-row 'symbol-value-redefinition
                 (with-current-buffer a
                   (let ((original (symbol-function 'symbol-value)))
                     (unwind-protect
                         (progn
                           (vr1-symbol-read 'vr1-value)
                           (fset 'symbol-value
                                 (lambda (symbol)
                                   (if (eq symbol 'vr1-value)
                                       'symbol-value-sentinel
                                     (funcall original symbol))))
                           (let ((observed (list (vr1-symbol-read 'vr1-value)
                                                 (vr1-byte-read) (vr1-read))))
                             (unless (equal observed
                                            '(symbol-value-sentinel
                                              (non-fixnum . payload)
                                              (non-fixnum . payload)))
                               (error "symbol-value replacement check failed: %S" observed))
                             observed))
                       (fset 'symbol-value original)))))
        (vr1-row 'non-fixnum (with-current-buffer a (list vr1-value (vr1-symbol-read 'vr1-value)
                                                          (vr1-byte-read))))
        (with-current-buffer b (set-default 'vr1-value '(native-default)))
        (vr1-row 'native-default-local
                 (with-current-buffer b (list vr1-value (default-value 'vr1-value)
                                              (local-variable-p 'vr1-value))))
        (with-current-buffer a (makunbound 'vr1-value))
        (vr1-row 'void-local
                 (with-current-buffer a
                   (list (condition-case err (vr1-read) (void-variable (car err)))
                         (condition-case err (vr1-symbol-read 'vr1-value) (void-variable (car err)))
                         (condition-case err (vr1-byte-read) (void-variable (car err)))
                         (boundp 'vr1-value) (default-value 'vr1-value))))))))

(defvar vr1-speed-global 'before)
(setq-default vr1-speed-global 'after)
(vr1-row 'default-plain
         (list (default-value 'vr1-speed-global) (symbol-value 'vr1-speed-global)))
(setq-default vr1-speed-unbound '(created))
(vr1-row 'default-unbound
         (list (boundp 'vr1-speed-unbound) (default-value 'vr1-speed-unbound)))
(vr1-row 'default-bad-symbol
         (condition-case err
             (progn (setq-default 5 1) 'no-error)
           (error (list (car err) (cadr err)))))
(vr1-row 'default-constant
         (condition-case err
             (progn (setq-default nil 1) 'no-error)
           (error (list (car err) (cadr err)))))

(defvar vr1-speed-native 'before)
(set-default 'vr1-speed-native 'after)
(vr1-row 'native-default
         (list (default-value 'vr1-speed-native) (symbol-value 'vr1-speed-native)))
(set-default 'vr1-speed-native-unbound '(created))
(vr1-row 'native-default-unbound
         (list (default-boundp 'vr1-speed-native-unbound)
               (default-value 'vr1-speed-native-unbound)))
(vr1-row 'native-default-bad-symbol
         (condition-case err
             (progn (set-default 5 1) 'no-error)
           (error (list (car err) (cadr err)))))
(vr1-row 'native-default-constant
         (condition-case err
             (progn (set-default nil 1) 'no-error)
           (error (list (car err) (cadr err)))))
