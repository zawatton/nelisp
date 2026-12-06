;;; par-modeline-hot-paths.el --- Modeline hot-path parity -*- lexical-binding: t; -*-

(defun par-modeline-hot-paths--print (&rest values)
  (prin1 values)
  (terpri))

(let* ((face '(:foreground "cyan" :weight bold))
       (original (propertize "abc" 'face face))
       (copy (propertize original 'help-echo "source" 'face 'italic)))
  (put-text-property 1 2 'face 'underline copy)
  (par-modeline-hot-paths--print 'string-properties original copy)
  (par-modeline-hot-paths--print 'duplicate-face
                                (propertize "abc" 'face face 'face 'italic)))

(let ((fresh (copy-sequence "abc")))
  (put-text-property 0 3 'face 'bold fresh)
  (put-text-property 1 2 'help-echo "middle" fresh)
  (par-modeline-hot-paths--print 'fresh-write fresh (get-char-property 1 'face fresh)))

(let ((zone "EST5EDT,M3.2.0,M11.1.0"))
  (par-modeline-hot-paths--print
   'clock (mapcar (lambda (stamp)
                    (list (format-time-string "%H:%M" stamp zone)
                          (format-time-string "%R" stamp zone)))
                  '(-1 1710053999 1710054000 1730613599 1730613600)))
  (let ((result (format-time-string "%H:%M" -1 t)))
    (aset result 0 ?x)
    (par-modeline-hot-paths--print 'clock-copy result
                                  (format-time-string "%H:%M" -1 t))))

(let ((zone "EST5EDT,M3.2.0,M11.1.0"))
  (par-modeline-hot-paths--print
   'zone-name (mapcar (lambda (stamp) (format-time-string "%Z" stamp zone))
                      '(-1000000000001 1710053999 1710054000 1000000000001)))
  (let ((name (format-time-string "%Z" 0 zone)))
    (aset name 0 ?x)
    (par-modeline-hot-paths--print 'zone-name-copy name
                                  (format-time-string "%Z" 0 zone))))

(with-temp-buffer
  (let ((buffer-display-table (make-display-table))
        (tab-width 4))
    (par-modeline-hot-paths--print
     'width (string-width "abc") (string-width "a\tb")
     (string-width (propertize "abc" 'display "longer"))
     (string-width "日本xy" -2))
    (aset buffer-display-table ?b [?B ?B])
    (par-modeline-hot-paths--print
     'width-with-display-table (string-width "abc") (string-width "abc" 1 2))))

(par-modeline-hot-paths--print
 'truncate
 (truncate-string-to-width "abcdef" 4)
 (truncate-string-to-width "abcdef" 4 1)
 (truncate-string-to-width "abc" 5 nil ?.)
 (truncate-string-to-width "abcdef" 4 nil nil "…")
 (truncate-string-to-width "abcdef" 4 nil nil "…" t)
 (truncate-string-to-width "a日本b" 4 2 ?.)
 (truncate-string-to-width (propertize "abcdef" 'face 'bold) 4))
