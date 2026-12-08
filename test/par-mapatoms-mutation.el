;;; par-mapatoms-mutation.el --- Removing a symbol from the active chain -*- lexical-binding: t; -*-

(dolist (remove-current '(nil t))
  (let* ((array (obarray-make 1))
         ;; These names share a GNU bucket. The second insertion heads the chain.
         (next (intern "par-grow-a" array))
         (head (intern "par-grow-b" array))
         (victim (if remove-current head next))
         seen removed)
    (mapatoms (lambda (symbol)
                (push (symbol-name symbol) seen)
                (when (eq symbol head)
                  (setq removed (unintern victim array))))
              array)
    (prin1 (list 'unintern remove-current removed (nreverse seen)
                 (intern-soft victim array)))
    (terpri)))
