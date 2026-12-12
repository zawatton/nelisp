;;; obarray-fast-path-mutations.el --- Negative controls for the obarray row -*- lexical-binding: t; -*-

(require 'cl-lib)

(defun selfgate-obarray-fast-path-mutation (mutation fixture)
  "Run FIXTURE with deliberately broken completion behavior for MUTATION."
  (let* ((planner 'emacs-minibuffer-builtins--obarray-regexp-plan)
         (walker 'nelisp--intern-table-symbols)
         (symbols '(par-obarray-state-Jan par-obarray-state-jan))
         (entry (pcase mutation
                  ((or 'regexp 'live-regexp 'buffer-local) planner)
                  ('command 'commandp)
                  ('command-invalidation walker)
                  ('membership 'mapatoms)
                  ('command-modes 'command-modes)
                  ('match-data walker)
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
            ('command-invalidation
             ;; Keep the native result after the fixture redefines a command.
             (lambda (&rest arguments)
               (if (and (equal (car arguments) "par-obarray-invalidation-")
                        (eq (nth 1 arguments) t))
                   (if key (copy-sequence cached)
                     (setq key t cached (apply original arguments)))
                 (apply original arguments))))
            ('membership
             ;; Keep the first initial-obarray walk after unintern and intern.
             (lambda (function &optional collection)
               (if collection (funcall original function collection)
                 (unless cached (funcall original (lambda (symbol) (push symbol cached))))
                 (mapc function cached)
                 nil)))
            ('match-data
             ;; Simulate a prepared regexp matcher that publishes its captures.
             (lambda (&rest arguments)
               (prog1 (apply original arguments)
                 (when (and (eq (nth 1 arguments) 2) completion-regexp-list)
                   (set-match-data '(0 1 0 1)))))))))
    (cl-letf (((symbol-function entry) replacement))
      (load fixture nil t t t))))
