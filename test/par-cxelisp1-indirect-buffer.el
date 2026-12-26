(let* ((base (generate-new-buffer " *par-cxelisp1-base*"))
       (indirect (make-indirect-buffer base " *par-cxelisp1-indirect*")))
  (unwind-protect
      (progn
        (with-current-buffer base (insert "a"))
        (with-current-buffer indirect
          (goto-char (point-max))
          (insert "b"))
        (prin1 (list (eq (buffer-base-buffer indirect) base)
                     (with-current-buffer base (buffer-string))
                     (with-current-buffer indirect (buffer-string))))
        (terpri))
    (when (buffer-live-p indirect) (kill-buffer indirect))
    (when (buffer-live-p base) (kill-buffer base))))
