;;; par-cxelisp1-text-property-search.el --- property search parity -*- lexical-binding: t; -*-
(require 'text-property-search)

(defun cxelisp-property-regions (search-fn property value predicate not-current)
  (with-temp-buffer
    (insert "plain" (propertize "bold1" 'face 'bold)
            " gap " (propertize "italic1" 'face 'italic)
            (propertize "bold2" 'face 'bold) " end")
    (goto-char (if (eq search-fn #'text-property-search-backward) (point-max) (point-min)))
    (let (regions match)
      (while (setq match (funcall search-fn property value predicate not-current))
        (push (list (buffer-substring-no-properties
                     (prop-match-beginning match) (prop-match-end match))
                    (prop-match-value match)) regions))
      (nreverse regions))))

(prin1 (list 'forward-bold
             (cxelisp-property-regions #'text-property-search-forward 'face 'bold t nil)))
(terpri)
(prin1 (list 'forward-not-bold
             (cxelisp-property-regions #'text-property-search-forward 'face 'bold nil nil)))
(terpri)
(prin1 (list 'forward-nil-value
             (cxelisp-property-regions #'text-property-search-forward 'face nil t nil)))
(terpri)
(prin1 (list 'forward-nil-predicate
             (cxelisp-property-regions #'text-property-search-forward 'face nil nil nil)))
(terpri)
(prin1 (list 'forward-not-current
             (cxelisp-property-regions #'text-property-search-forward 'face 'bold t t)))
(terpri)
(prin1 (list 'backward-bold
             (cxelisp-property-regions #'text-property-search-backward 'face 'bold t nil)))
(terpri)
(prin1 (list 'backward-not-bold
             (cxelisp-property-regions #'text-property-search-backward 'face 'bold nil nil)))
(terpri)
