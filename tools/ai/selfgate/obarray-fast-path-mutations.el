;;; obarray-fast-path-mutations.el --- Negative controls for the obarray row -*- lexical-binding: t; -*-

(require 'cl-lib)

(defun selfgate-obarray-fast-path-mutation (mutation fixture)
  "Run FIXTURE with deliberately broken completion behavior for MUTATION."
  (let* ((planner 'emacs-minibuffer-builtins--obarray-regexp-plan)
         (matcher 'nlre--nat-run-start)
         (symbols '(par-obarray-state-Jan par-obarray-state-jan))
         (names (mapcar #'symbol-name symbols))
         (entry (pcase mutation
                  ((or 'regexp 'live-regexp 'buffer-local) planner)
                  ('command 'commandp)
                  ('command-modes 'command-modes)
                  ('match-data matcher)
                  (_ (error "Unknown obarray mutation %S" mutation))))
         (original (symbol-function entry))
         (key nil)
         (cached nil)
         (replacement
          (pcase mutation
            ('regexp
             ;; A cache keyed by the pattern object misses an in-place edit.
             (lambda (&optional plan)
               (let ((pattern (car completion-regexp-list)))
                 (cond
                  (plan (funcall original plan))
                  ((and cached (eq key pattern) (not completion-ignore-case)) cached)
                  (t (setq key pattern cached (funcall original)))))))
            ('live-regexp
             ;; Reuse the active plan after arbitrary predicate code runs.
             (lambda (&optional plan)
               (if plan t (funcall original))))
            ('buffer-local
             ;; Keep the regexp contents in the key and omit the case setting.
             (lambda (&optional plan)
               (let ((pattern (car completion-regexp-list)))
                 (cond
                  (plan (equal pattern (aref plan 0)))
                  ((and cached (equal key pattern)) cached)
                  (t (setq key (copy-sequence pattern) cached (funcall original)))))))
            ((or 'command 'command-modes)
             ;; Retaining an answer for the symbol misses updated function or mode metadata.
             (lambda (symbol &rest arguments)
               (if (and (null arguments) (memq symbol symbols))
                   (let ((seen (assq symbol cached)))
                     (if seen (cdr seen)
                       (let ((answer (funcall original symbol)))
                         (push (cons symbol answer) cached)
                         answer)))
                 (apply original symbol arguments))))
            ('match-data
             ;; Simulate a prepared regexp matcher that publishes its captures.
             (lambda (program string start limit length)
               (prog1 (funcall original program string start limit length)
                 (when (member string names)
                   (set-match-data '(0 1 0 1)))))))))
    (cl-letf (((symbol-function entry) replacement))
      (load fixture nil t t t))))
