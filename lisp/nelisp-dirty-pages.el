;;; nelisp-dirty-pages.el --- Quiescent dirty-page provider protocol -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

(declare-function nelisp-write-tracker-register "nelisp-write-tracker" (start bytes))
(declare-function nelisp-write-tracker-status "nelisp-write-tracker" (tracker))
(declare-function nelisp-write-tracker-clear-reprotect "nelisp-write-tracker" (tracker))
(declare-function nelisp-write-tracker-find-next-set "nelisp-write-tracker" (tracker from))
(declare-function nelisp-write-tracker-mark-dirty "nelisp-write-tracker" (tracker start bytes))
(declare-function nelisp-write-tracker-close "nelisp-write-tracker" (tracker))

(defvar nelisp-dirty-pages-providers nil
  "Provider name to operation plist. Providers are trusted code.
Operations: :open (start bytes), :begin/:end/:close (handle),
:next (handle inclusive-page-index), :mark (handle address bytes).
Begin returns tracking or all-dirty; next returns a page index or nil.
All operations require quiescent writers on the owner thread.")

(defun nelisp-dirty-pages-register-provider (name operations)
  "Register NAME with a complete OPERATIONS vtable, without replacing a provider."
  (when (assq name nelisp-dirty-pages-providers) (error "Duplicate dirty-page provider: %S" name))
  (dolist (op '(:open :begin :end :next :mark :close))
    (unless (functionp (plist-get operations op)) (error "Missing dirty-page operation %S" op)))
  (push (cons name operations) nelisp-dirty-pages-providers))

(defun nelisp-dirty-pages--call (provider operation &rest args)
  (let ((table (cdr (assq (plist-get provider :provider) nelisp-dirty-pages-providers))))
    (unless table (error "Unknown dirty-page provider"))
    (apply (plist-get table operation) (plist-get provider :handle) args)))

;;;###autoload
(defun nelisp-dirty-pages-open (name start bytes)
  "Open NAME for caller-owned, page-aligned START/BYTES.
NAME auto probes pagemap-scan, then mprotect, then all-dirty.  Probe errors
are retained in :fallback-errors.  Invalid ranges are always errors.
Writers must be quiescent during every control/iteration operation."
  (unless (and (integerp start) (integerp bytes) (>= start 4096) (> bytes 0)
               (= (logand start 4095) 0) (= (logand bytes 4095) 0)
               (< (+ start bytes) (ash 1 47)))
    (error "Invalid dirty-page range"))
  (if (eq name 'auto)
      (let ((names '(pagemap-scan mprotect all-dirty)) (errors nil) (provider nil))
        (while (and names (not provider))
          (condition-case err
              (setq provider (nelisp-dirty-pages-open (car names) start bytes))
            (error (push (cons (car names) err) errors)))
          (setq names (cdr names)))
        (unless provider (error "No dirty-page provider available: %S" errors))
        (plist-put provider :fallback-errors (nreverse errors))
        provider)
    ;; Explicit registry access also works when this definition is reloaded
    ;; independently of its module's defvar declaration.
    (let ((table (cdr (assq name (symbol-value 'nelisp-dirty-pages-providers)))))
      (when (and (eq name 'pagemap-scan) (not table))
        (require 'nelisp-pagemap-scan)
        (setq table (cdr (assq name (symbol-value 'nelisp-dirty-pages-providers)))))
      (unless table (error "Unknown dirty-page provider: %S" name))
      (list :provider name :handle (funcall (plist-get table :open) start bytes) :epoch nil))))

(defun nelisp-dirty-pages-epoch-begin (provider)
  "Clear/reset for a new epoch. Return tracking or conservative all-dirty."
  (when (plist-get provider :epoch) (error "Dirty-page epoch already active"))
  (let ((mode (nelisp-dirty-pages--call provider :begin)))
    (plist-put provider :epoch t) mode))

(defun nelisp-dirty-pages-epoch-end (provider)
  "End an epoch with quiescent writers; retain dirty information for iteration."
  (unless (plist-get provider :epoch) (error "No active dirty-page epoch"))
  (prog1 (nelisp-dirty-pages--call provider :end) (plist-put provider :epoch nil)))

(defun nelisp-dirty-pages-find-next-set (provider from)
  "Return the next dirty page at or after FROM, or nil. Writers must be quiescent."
  (nelisp-dirty-pages--call provider :next from))

(defun nelisp-dirty-pages-mark-dirty (provider start bytes)
  "Explicitly mark the byte range START/BYTES dirty, preserving other bits."
  (nelisp-dirty-pages--call provider :mark start bytes))

(defun nelisp-dirty-pages-close (provider)
  "Close PROVIDER explicitly; never use a GC finalizer."
  (nelisp-dirty-pages--call provider :close)
  (plist-put provider :handle nil)
  (plist-put provider :epoch nil))

(defun nelisp-dirty-pages--mprotect-open (start bytes)
  (require 'nelisp-write-tracker)
  (nelisp-write-tracker-register start bytes))

(defun nelisp-dirty-pages--mprotect-mode (tracker)
  (nelisp-write-tracker-status tracker))

(defun nelisp-dirty-pages--mprotect-begin (tracker)
  (when (eq (nelisp-dirty-pages--mprotect-mode tracker) 'tracking)
    (nelisp-write-tracker-clear-reprotect tracker))
  (nelisp-dirty-pages--mprotect-mode tracker))

(defun nelisp-dirty-pages--mprotect-next (tracker from)
  (nelisp-write-tracker-find-next-set tracker from))
(defun nelisp-dirty-pages--mprotect-mark (tracker start bytes)
  (nelisp-write-tracker-mark-dirty tracker start bytes))
(defun nelisp-dirty-pages--mprotect-close (tracker)
  (nelisp-write-tracker-close tracker))

(nelisp-dirty-pages-register-provider
 'mprotect (list :open #'nelisp-dirty-pages--mprotect-open
                 :begin #'nelisp-dirty-pages--mprotect-begin
                 :end #'nelisp-dirty-pages--mprotect-mode
                 :next #'nelisp-dirty-pages--mprotect-next
                 :mark #'nelisp-dirty-pages--mprotect-mark
                 :close #'nelisp-dirty-pages--mprotect-close))

(defun nelisp-dirty-pages--all-open (start bytes)
  (list :start start :pages (/ bytes 4096)))
(defun nelisp-dirty-pages--all-mode (_handle) 'all-dirty)
(defun nelisp-dirty-pages--all-next (handle from)
  (unless (and (integerp from) (>= from 0)) (error "Invalid dirty-page index"))
  (when (< from (plist-get handle :pages)) from))
(defun nelisp-dirty-pages--all-mark (_handle _start _bytes) nil)
(defun nelisp-dirty-pages--all-close (_handle) nil)
(nelisp-dirty-pages-register-provider
 'all-dirty (list :open #'nelisp-dirty-pages--all-open
                 :begin #'nelisp-dirty-pages--all-mode :end #'nelisp-dirty-pages--all-mode
                 :next #'nelisp-dirty-pages--all-next :mark #'nelisp-dirty-pages--all-mark
                 :close #'nelisp-dirty-pages--all-close))

(provide 'nelisp-dirty-pages)
;;; nelisp-dirty-pages.el ends here
