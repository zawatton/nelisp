;;; par-cxsym1-ctlx4-map.el --- canonical ctl-x-4 bindings -*- lexical-binding: t; -*-
(load (expand-file-name "../tools/ai/symbol-census-load-current.el"
                        (file-name-directory load-file-name))
      nil t)
(dolist (symbol '(ctl-x-4-map ctl-x-5-map minibuffer-local-map))
  (let (bindings)
    (map-keymap (lambda (event binding)
                  (push (cons event binding) bindings))
                (default-value symbol))
    (prin1 (list symbol
                 (sort bindings
                       (lambda (a b)
                         (string< (prin1-to-string (car a))
                                  (prin1-to-string (car b)))))))
    (terpri)))
(terpri)
