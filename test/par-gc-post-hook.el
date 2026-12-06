;;; par-gc-post-hook.el --- Hooks for automatic and mid-form GC -*- lexical-binding: t; -*-

(defvar par-gc-post-hook-count 0)
(defun par-gc-post-hook-count ()
  (setq par-gc-post-hook-count (1+ par-gc-post-hook-count)))

(defvar par-gc-post-hook-old-threshold gc-cons-threshold)
(defvar par-gc-post-hook-old-percentage gc-cons-percentage)
(defvar par-gc-post-hook-before nil)

(garbage-collect)
(add-hook 'post-gc-hook #'par-gc-post-hook-count)
(when (fboundp 'nelisp--debug-switch)
  (nelisp--debug-switch 6))
(setq gc-cons-threshold 800000 gc-cons-percentage 0.0
      par-gc-post-hook-before gcs-done par-gc-post-hook-count 0)
;; Cross the debt threshold in a top-level form. NeLisp has mid-form
;; collection disabled here, so its next collection is a boundary collection.
(make-string (* 2 1024 1024) ?x)
(let ((collections (- gcs-done par-gc-post-hook-before)))
  (prin1 (list 'automatic (> collections 0)
               (= collections par-gc-post-hook-count)))
  (terpri))

(when (fboundp 'nelisp--debug-switch)
  (nelisp--debug-switch 5))
;; Observe the hook before the allocating form returns to the driver.
(let ((before gcs-done)
      (calls par-gc-post-hook-count)
      (i 0))
  (while (< i 4)
    (make-string (* 1024 1024) ?x)
    (setq i (1+ i)))
  (let ((collections (- gcs-done before)))
    (prin1 (list 'mid-form (> collections 0)
                 (= collections (- par-gc-post-hook-count calls))))
    (terpri)))
(setq gc-cons-threshold par-gc-post-hook-old-threshold
      gc-cons-percentage par-gc-post-hook-old-percentage)
(remove-hook 'post-gc-hook #'par-gc-post-hook-count)

;; An explicit call has an ordinary Lisp return boundary. A nonlocal exit
;; from the hook must reach the surrounding catch.
(let ((post-gc-hook (list (lambda () (throw 'par-gc-post-hook-exit 'escaped)))))
  (prin1 (list 'explicit-nonlocal
               (eq (catch 'par-gc-post-hook-exit
                     (garbage-collect)
                     'returned)
                   'escaped)))
  (terpri))
