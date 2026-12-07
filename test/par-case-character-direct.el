;;; par-case-character-direct.el --- Direct character casing -*- lexical-binding: t; -*-

(defun par-case-character-direct-report (label value)
  (prin1 (list label value))
  (terpri))

(par-case-character-direct-report
 'case-conversion
 (list (upcase #xff41) (downcase #xff21)
       (upcase (logior #x4000000 #xff41))
       (upcase #x10000000) (upcase "ａｂß")))

(let ((other (generate-new-buffer " *charprop case control*")))
  (unwind-protect
      (with-temp-buffer
        (let* ((table (copy-sequence (current-case-table)))
               (upper (copy-sequence (char-table-extra-slot table 0))))
          (set-char-table-extra-slot table 0 upper)
          (set-case-table table)
          (aset upper #xff41 #xff3a)
          (par-case-character-direct-report
           'live-buffer-case
           (list (upcase #xff41)
                 (with-current-buffer other (upcase #xff41))
                 (progn (aset upper #xff41 #xff39) (upcase #xff41))
                 (char-uppercase-p #xff41)))))
    (kill-buffer other)))

(with-temp-buffer
  (let ((table (make-char-table 'case-table)))
    (aset table #xff21 #xff41)
    (aset table #xff41 #xff41)
    (set-case-table table)
    (set-buffer-multibyte nil)
    (par-case-character-direct-report
     'derived-case (list (upcase #xff41) (downcase #xff21) (upcase #xff42)))))
