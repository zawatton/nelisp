(defun nelisp--tp-add (root s e props &optional mode)
  "GNU add_text_properties_1 on the tree ROOT over [S, E), 0 <= S < E <= total.
An interval is split at S or E only when it lacks some of PROPS (GNU splits
no interval it does not change).  MODE `append' or `prepend' combines a differing
existing value as add-face-text-property does.  Return (NEW-ROOT . CHANGED)."
  (let ((changed nil) (first nil) (fs 0) (last nil) (ls 0) (e1 (1- e)) (le 0))
    (setq first (nelisp--tp-find root s nelisp--tp-fsbox) fs (aref nelisp--tp-fsbox 0))
    ;; The range usually ends inside the first interval: no second descent.
    (if (< e1 (+ fs (aref first 2)))
        (setq last first ls fs)
      (setq last (nelisp--tp-find root e1 nelisp--tp-fsbox) ls (aref nelisp--tp-fsbox 0)))
    (setq le (+ ls (aref last 2)))
    (let* ((first-lacks (not (nelisp--tp-has-all props (aref first 3))))
           (last-lacks (if (eq first last) first-lacks
                         (not (nelisp--tp-has-all props (aref last 3))))))
      (when (and first-lacks (< fs s)) (setq root (nelisp--tp-cut-found root s first fs)))
      (when (and last-lacks (> le e))
        ;; Cutting FIRST at S changes the node that contains E when FIRST is LAST.
        (setq root (if (and first-lacks (< fs s) (eq first last))
                       (nelisp--tp-cut root e)
                     (nelisp--tp-cut-found root e last ls)))))
    (setq changed (if (or mode root)
                      (nelisp--tp-span-reference root s e props mode)
                    (nelisp--tp-span root s e props)))
    (cons root changed)))
(defun emacs-buffer-builtins--add-text-properties-standalone (start end properties &optional object)
  (nelisp--tp-mutate 'add start end properties nil object))
(fset 'add-text-properties #'emacs-buffer-builtins--add-text-properties-standalone)
