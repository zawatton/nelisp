;;; par-char-width-no-table-fast.el --- char-width without display tables -*- lexical-binding: t; -*-
;; The nil-table fast path must still notice standard and buffer table changes.
(defun pcwn-row (name form)
  (princ (format "%-34s %S\n" name (condition-case e (funcall form) (error (list 'ERR e))))))
(defun pcwn-glyphs (n) (vconcat (make-list n ?x)))
(pcwn-row "nil / standard / buffer / cleared"
          (lambda ()
            (with-temp-buffer
              (let ((buffer-display-table nil)
                    (standard-display-table nil))
                (let ((plain (list (char-width ?a) (char-width ?漢))))
                  (setq standard-display-table (make-display-table))
                  (aset standard-display-table ?a (pcwn-glyphs 2))
                  (let ((standard (char-width ?a)))
                    (setq buffer-display-table (make-display-table))
                    (aset buffer-display-table ?a (pcwn-glyphs 3))
                    (let ((buffer (char-width ?a)))
                      (setq buffer-display-table nil)
                      (list plain standard buffer (char-width ?a)))))))))
