;;; par-cxhelp1-menu.el --- Menu binding parity probe -*- lexical-binding: t; -*-

(require 'cl-lib)

(when (fboundp 'nelisp--write-stdout-bytes)
  (load-file (expand-file-name "../packages/emacs-lib-core/src/nemacs-loadup.el"
                               (file-name-directory load-file-name)))
  (nemacs-loadup--ensure-global-menu-items))

(let ((items 0) (missing nil) (seen (make-hash-table :test 'eq)))
  (cl-labels ((walk (x)
               (when (and (consp x) (not (gethash x seen)))
                 (puthash x t seen)
                 (if (eq (car x) 'menu-item)
                     (let ((cmd (nth 2 x)))
                       (setq items (1+ items))
                       (when (and (symbolp cmd)
                                  (if (and (boundp cmd) (keymapp (symbol-value cmd)))
                                      nil
                                    (not (fboundp cmd))))
                         (push cmd missing))
                       (walk (cdddr x)))
                   (walk (car x))
                   (walk (cdr x))))))
    (walk (lookup-key global-map [menu-bar])))
  (prin1 (list items (sort (delete-dups missing)
                           (lambda (a b) (string< (symbol-name a)
                                                  (symbol-name b))))))
  (terpri))
