;;; par-modeline-prims.el --- Environment, time and string primitives -*- lexical-binding: t; -*-

(defun par-modeline-row (name value)
  (prin1 (list name value))
  (terpri))

(let ((process-environment
       '("MODEL_LONG=wrong" "MODEL=first" "MODEL=second"
         "MULTI=日本語" "EMPTY=" "MASKED" "MASKED=wrong" "DISPLAY=:19")))
  (par-modeline-row
   'environment
   (mapcar (lambda (name) (list (getenv name) (getenv-internal name)))
           '("MODEL" "MISSING" "MULTI" "EMPTY" "MASKED" "DISPLAY")))
  (par-modeline-row
   'explicit-environment
   (mapcar (lambda (name)
             (getenv-internal name '("MODEL=explicit" "MASKED" "MASKED=wrong")))
           '("MODEL" "MISSING" "MASKED" "DISPLAY")))
  (par-modeline-row 'bad-environment-name
                    (condition-case err (getenv-internal 42)
                      (wrong-type-argument err))))

(let ((initial-environment '("DISPLAY=:27"))
      (process-environment nil))
  (par-modeline-row 'display-fallback
                    (list (getenv "DISPLAY") (getenv-internal "DISPLAY")))
  (let ((process-environment '("DISPLAY")))
    (par-modeline-row 'display-masked (getenv "DISPLAY"))))

(let ((process-environment (copy-sequence process-environment)))
  (unwind-protect
      (progn
        (setenv "TZ" "JST-9")
        (par-modeline-row 'setenv (format-time-string "%z" 0))
        (let ((process-environment '("TZ=UTC0")))
          (par-modeline-row 'bound-environment
                            (list (getenv "TZ") (format-time-string "%z" 0))))
        (set-time-zone-rule "JST-9")
        (let ((process-environment '("TZ=UTC0")))
          (par-modeline-row 'bound-after-zone-rule (format-time-string "%z" 0)))
        (let ((wall (format-time-string "%z" 0 'wall)))
          (dolist (zone '(nil t wall "JST-9" 19800))
            (par-modeline-row
             'set-time-zone-rule
             (list zone (set-time-zone-rule zone)
                   (if (memq zone '(nil wall))
                       (equal (format-time-string "%z" 0) wall)
                     (format-time-string "%z" 0))
                   (getenv "TZ"))))))
    (set-time-zone-rule nil)))

(let* ((source (copy-sequence "abc"))
       (styled (propertize source 'face 'bold))
       (decorated (propertize styled 'help-echo "x"))
       (modified (copy-sequence "abc"))
       (whole (copy-sequence "abc")))
  (put-text-property 1 3 'face 'italic modified)
  (put-text-property 0 3 'face 'underline whole)
  (par-modeline-row 'string-properties (list source styled decorated modified whole))
  (put-text-property 2 2 'face 'ignored modified)
  (par-modeline-row 'empty-string-range modified)
  (par-modeline-row 'odd-properties
                    (condition-case err (propertize "abc" 'face)
                      (wrong-number-of-arguments (car err)))))

(defun par-modeline-widths ()
  (let ((text "a日́\t\C-a"))
    (list (mapcar #'char-width (append text nil))
          (string-width text)
          (string-width text 1 3))))

(with-temp-buffer
  (par-modeline-row 'width-default (par-modeline-widths))
  (let ((table (copy-sequence char-width-table)))
    (set-char-table-range table ?日 3)
    (setq-local char-width-table table)
    (setq-local tab-width 4)
    (setq-local ctl-arrow nil)
    (par-modeline-row 'width-buffer-local (par-modeline-widths))
    (set-char-table-range table ?日 5)
    (par-modeline-row 'width-table-mutated
                      (list (char-width ?日) (string-width "日本語")))))
(par-modeline-row 'width-restored (par-modeline-widths))

(let ((buffer-display-table (make-display-table)))
  (let ((before (list (char-width ?日) (string-width "日"))))
    (aset buffer-display-table ?日 [?x ?y ?z])
    (let ((mapped (list (char-width ?日) (string-width "日"))))
      (aset buffer-display-table ?日 nil)
      (par-modeline-row 'display-table-mutated
                        (list before mapped (list (char-width ?日) (string-width "日")))))))
