;;; par-text-property-live-cache.el --- text-property live paths -*- lexical-binding: t; -*-

;; GNU 31.1 installs native-comp subr trampolines while fsetting C-backed
;; names.  This parity row runs in a disposable process, so keep those
;; implementation trampolines off while testing ordinary Lisp redefinition.
(when (boundp 'native-comp-enable-subr-trampolines)
  (setq native-comp-enable-subr-trampolines nil))

;; Face and full-plist results, including a negative control and an
;; explicit-buffer switch that would expose a stale last-interval cache.
(with-temp-buffer
  (insert "abcdefgh")
  (put-text-property 2 6 'face 'bold)
  (put-text-property 2 6 'sample 'left)
  (prin1 (list (mapcar (lambda (p) (text-properties-at p)) '(1 2 4 6 8))
               (mapcar (lambda (p) (get-text-property p 'face)) '(1 2 5 6))
               (text-property-any 1 8 'sample 'left)
               (text-property-not-all 1 8 'sample 'left)))
  (terpri))

;; Explicit nil, category inheritance and an aliased property all take the
;; same interval lookup path; uncovered ranges are the negative control.
(put 'par-tp-category 'sample 'inherited)
(with-temp-buffer
  (insert "abcd")
  (put-text-property 1 2 'sample nil)
  (put-text-property 2 3 'category 'par-tp-category)
  (put-text-property 3 4 'sample 'direct)
  (put-text-property 4 5 'other 'secondary)
  (let ((char-property-alias-alist '((alias sample))))
    (prin1 (list (text-properties-at 1)
                 (text-property-any 1 5 'sample nil)
                 (text-property-any 1 5 'sample 'inherited)
                 (text-property-any 1 5 'alias 'inherited)
                 (text-property-any 1 5 'alias 'direct)
                 (text-property-not-all 1 5 'sample nil)
                 (text-property-any 4 5 'sample 'inherited)
                 (text-property-not-all 1 2 'sample nil)
                 (let ((char-property-alias-alist '((alias other))))
                   (get-text-property 4 'alias))))
    (terpri)))

(let ((a (generate-new-buffer " *par-tp-a*"))
      (b (generate-new-buffer " *par-tp-b*")))
  (unwind-protect
      (progn
        (with-current-buffer a
          (insert "same")
          (put-text-property 1 5 'sample 'a))
        (with-current-buffer b
          (insert "same")
          (put-text-property 1 5 'sample 'b))
        (prin1 (list (get-text-property 3 'sample a)
                     (get-text-property 3 'sample b)
                     (text-properties-at 1 a)
                     (text-properties-at 1 b)
                     (text-properties-at 5 a)
                     (get-text-property 3 'absent a)))
        (terpri))
    (kill-buffer a)
    (kill-buffer b)))

;; Re-read the same positions after equal-length property replacement, then
;; after a character insertion before the old interval.  The indirect buffer
;; shares both text and properties with its base.
(let ((base (generate-new-buffer " *par-tp-base*")) indirect)
  (unwind-protect
      (progn
        (with-current-buffer base
          (insert "abcdef")
          (put-text-property 2 5 'sample 'old))
        (setq indirect (make-indirect-buffer base " *par-tp-indirect*" t))
        (let ((before (get-text-property 3 'sample indirect)))
          (put-text-property 2 5 'sample 'new base)
          (let ((replaced (get-text-property 3 'sample indirect)))
            (with-current-buffer base (goto-char 1) (insert "x"))
            (prin1 (list before replaced
                         (get-text-property 4 'sample indirect)
                         (text-properties-at 1 indirect)
                         (text-property-any 2 7 'sample 'new indirect)))
            (terpri))))
    (when (buffer-live-p indirect) (kill-buffer indirect))
    (when (buffer-live-p base) (kill-buffer base))))

;; Public fast paths must observe function-cell changes made after earlier
;; calls.  Invoke the names directly so GNU's native-comp trampoline policy
;; is not part of the golden.
(with-temp-buffer
  (insert "xx")
  (let ((p-at (symbol-function 'text-properties-at))
        (g-tp (symbol-function 'get-text-property))
        (change (symbol-function 'next-single-property-change))
        (any (symbol-function 'text-property-any))
        (not-all (symbol-function 'text-property-not-all))
        (live (symbol-function 'buffer-live-p)))
  (unwind-protect
      (progn
        (fset 'text-properties-at (lambda (&rest _) 'redefined-at))
        (fset 'get-text-property (lambda (&rest _) 'redefined-get))
        (fset 'next-single-property-change (lambda (&rest _) 'redefined-change))
        (fset 'text-property-any (lambda (&rest _) 'redefined-any))
        (fset 'text-property-not-all (lambda (&rest _) 'redefined-not-all))
        (fset 'buffer-live-p (lambda (&rest _) 'redefined-live))
        (prin1 (list (text-properties-at 1)
                     (get-text-property 1 'sample)
                     (next-single-property-change 1 'sample)
                     (text-property-any 1 2 'sample 'value)
                     (text-property-not-all 1 2 'sample 'value)
                     (buffer-live-p (current-buffer))))
        (terpri))
    (fset 'text-properties-at p-at)
    (fset 'get-text-property g-tp)
    (fset 'next-single-property-change change)
    (fset 'text-property-any any)
    (fset 'text-property-not-all not-all)
    (fset 'buffer-live-p live))))

;; Per-buffer property values and liveness remain independent; a dead buffer
;; is the negative control for the live-buffer predicate.
(let ((a (generate-new-buffer " *par-live-a*"))
      (b (generate-new-buffer " *par-live-b*")))
  (with-current-buffer a (setq-local par-tp-local-state 'a))
  (with-current-buffer b (setq-local par-tp-local-state 'b))
  (let ((local-a (buffer-local-value 'par-tp-local-state a))
        (local-b (buffer-local-value 'par-tp-local-state b)))
  (kill-buffer b)
  (prin1 (list (buffer-live-p a) (buffer-live-p b)
               local-a local-b
               (buffer-live-p nil)))
  (terpri)
    (kill-buffer a)))

;; The current and explicit-buffer bounds are independently narrowed.  The
;; marker and killed-buffer cases retain the wrapper's GNU error behavior.
(let ((a (generate-new-buffer " *par-narrow-a*"))
      (b (generate-new-buffer " *par-narrow-b*"))
      (dead (generate-new-buffer " *par-narrow-dead*"))
      marker)
  (unwind-protect
      (progn
        (with-current-buffer a
          (insert "abcd")
          (put-text-property 2 4 'sample 'inside)
          (setq marker (copy-marker 1))
          (narrow-to-region 2 4))
        (with-current-buffer b
          (insert "wxyz")
          (narrow-to-region 2 4))
        (with-current-buffer dead
          (insert "dead")
          (put-text-property 1 3 'sample 'dead-value))
        (kill-buffer dead)
        (prin1
         (list (with-current-buffer a (text-properties-at 2))
               (with-current-buffer a
                 (condition-case err (text-properties-at 1)
                   (error (car err))))
               (condition-case err (text-properties-at marker a)
                 (error (car err)))
               (condition-case err (text-properties-at 1 b)
                 (error (car err)))
               (text-properties-at 1 dead)))
        (terpri))
    (set-marker marker nil)
    (when (buffer-live-p a) (kill-buffer a))
    (when (buffer-live-p b) (kill-buffer b))
    (when (buffer-live-p dead) (kill-buffer dead))))

;; The before/after hooks run in registration order around the visible edits.
;; The inhibited edit changes the text but does not call either hook.
(with-temp-buffer
  (let ((events nil))
    (insert "a")
    (setq-local
     before-change-functions
     (list (lambda (&rest _) (setq events (append events '(before-1))))
           (lambda (&rest _) (setq events (append events '(before-2)))))
     after-change-functions
     (list (lambda (&rest _) (setq events (append events '(after-1))))
           (lambda (&rest _) (setq events (append events '(after-2))))))
    (insert "b")
    (let ((inhibit-modification-hooks t)) (insert "c"))
    (insert "d")
    (prin1 (list events (buffer-string)))
    (terpri)))

;; A no-hook edit followed by a buffer-local hook installation must notify,
;; and `combine-after-change-calls' must still deliver its pending aggregate.
(with-temp-buffer
  (let (events)
    (insert "a")
    (setq-local after-change-functions
                (list (lambda (beg end len)
                        (setq events (cons (list beg end len) events)))))
    (combine-after-change-calls
      (insert "bc")
      (insert "de"))
    (insert "f")
    (prin1 (list (nreverse events) (buffer-string)))
    (terpri)))

;; Buffer-local hook sets do not leak across a switch, and inhibition applies
;; only to the dynamically bound edit.
(let ((a (generate-new-buffer " *par-hooks-a*"))
      (b (generate-new-buffer " *par-hooks-b*"))
      (events-a nil)
      (events-b nil))
  (unwind-protect
      (progn
        (with-current-buffer a
          (setq-local before-change-functions
                      (list (lambda (&rest _) (setq events-a (cons 'a events-a)))))
          (insert "x"))
        (with-current-buffer b
          (setq-local before-change-functions
                      (list (lambda (&rest _) (setq events-b (cons 'b events-b)))))
          (let ((inhibit-modification-hooks t)) (insert "y")))
        (with-current-buffer a (insert "z"))
        (prin1 (list (nreverse events-a) (nreverse events-b)
                     (with-current-buffer a (buffer-string))
                     (with-current-buffer b (buffer-string))))
        (terpri))
    (kill-buffer a)
    (kill-buffer b)))

;; A real, bounded Emacs Lisp font-lock pass must retain the expected keyword,
;; string and comment faces; an unfontified location is the negative control.
(let ((string (copy-sequence "abcdef")))
  (put-text-property 1 3 'sample 'hit string)
  (put-text-property 4 5 'sample 'later string)
  (prin1 (list (text-property-any 0 6 'sample 'hit string)
               (text-property-not-all 1 3 'sample 'hit string)
               (text-property-any 3 6 'sample nil string)
               (text-property-not-all 0 6 'sample 'hit string)))
  (terpri))

(with-temp-buffer
  (insert "(defun par-face-sample (value)\n  ;; face check\n  (let ((text \"hello\")) text))\n")
  (emacs-lisp-mode)
  (font-lock-ensure)
  (goto-char (point-min))
  (search-forward "defun")
  (let ((keyword-face (get-text-property (- (point) 5) 'face)))
    (goto-char (point-min))
    (search-forward "face check")
    (let ((comment-face (get-text-property (- (point) 5) 'face)))
      (search-forward "hello")
      (let ((string-face (get-text-property (- (point) 5) 'face))
            (plain-face (get-text-property (point-max) 'face)))
        (prin1 (list keyword-face string-face comment-face plain-face))
        (terpri)))))
