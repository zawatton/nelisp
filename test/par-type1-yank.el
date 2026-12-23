;;; par-type1-yank.el --- kill and yank customization parity -*- lexical-binding: t; -*-

(defvar par-type1-yank-log nil)

(defun par-type1-yank-transform (text)
  (push 'transform par-type1-yank-log)
  (upcase text))

(defun par-type1-yank-handler (value start end)
  (push (list 'handler value start end) par-type1-yank-log))

(defun par-type1-yank-advise-kill (original text &rest args)
  (push 'kill-new-advice par-type1-yank-log)
  (apply original (upcase text) args))

(defun par-type1-yank-filter (beg end delete)
  (push (list 'filter beg end delete) par-type1-yank-log)
  (upcase (if delete (delete-and-extract-region beg end)
            (buffer-substring beg end))))

(defun par-type1-yank-case (name body)
  (with-temp-buffer
    (let ((interprogram-cut-function nil)
          (interprogram-paste-function nil)
          (kill-ring nil)
          (kill-ring-yank-pointer nil)
          (yank-handled-properties nil)
          (yank-excluded-properties nil)
          (par-type1-yank-log nil))
      (insert "alpha beta\n")
      (goto-char 1)
      (string-match "\\(x\\)" "ax")
      (let ((result (funcall body))
            (matches (match-data)))
        (prin1 (list name result
                     (buffer-substring-no-properties (point-min) (point-max))
                     (point)
                     (mapcar #'substring-no-properties kill-ring)
                     matches (nreverse par-type1-yank-log)))
        (terpri)))))

(par-type1-yank-case 'kill-and-yank (lambda () (kill-line) (yank) nil))
(par-type1-yank-case 'filter (lambda ()
                               (setq-local filter-buffer-substring-function
                                           #'par-type1-yank-filter)
                               (kill-line) (yank) nil))
(par-type1-yank-case 'reverse
                     (lambda () (filter-buffer-substring 6 1 t)))
(par-type1-yank-case 'marker
                     (lambda () (delete-and-extract-region (copy-marker 6) (copy-marker 1))))
(par-type1-yank-case 'read-only
                     (lambda ()
                       (let ((buffer-read-only t))
                         (condition-case e (delete-and-extract-region 1 6)
                           (error (car e))))))
(par-type1-yank-case 'properties
                     (lambda ()
                       (setq yank-handled-properties '((probe . par-type1-yank-handler))
                             yank-excluded-properties '(probe))
                       (insert-for-yank (propertize "WORD" 'probe 7 'face 'bold))
                       (list (get-text-property 1 'probe)
                             (get-text-property 1 'face)
                             (get-text-property 4 'rear-nonsticky))))
(par-type1-yank-case 'exclude-all
                     (lambda ()
                       (setq yank-excluded-properties t)
                       (insert-for-yank (propertize "WORD" 'face 'bold))
                       (text-properties-at 1)))
(par-type1-yank-case 'transform
                     (lambda ()
                       (let ((kill-transform-function #'par-type1-yank-transform))
                         (kill-new "alpha"))
                       (yank)
                       nil))
(par-type1-yank-case 'drop
                     (lambda ()
                       (let ((kill-transform-function #'ignore))
                         (kill-new "alpha"))
                       nil))
(par-type1-yank-case 'yank-transform
                     (lambda ()
                       (let ((yank-transform-functions '(par-type1-yank-transform)))
                         (insert-for-yank "word"))
                       nil))
(par-type1-yank-case 'kill-new-advice
                     (lambda ()
                       (advice-add 'kill-new :around #'par-type1-yank-advise-kill)
                       (unwind-protect (kill-line)
                         (advice-remove 'kill-new #'par-type1-yank-advise-kill))
                       (yank)
                       nil))
(par-type1-yank-case 'insert-for-yank-redefinition
                     (lambda ()
                       (let ((original (symbol-function 'insert-for-yank)))
                         (unwind-protect
                             (progn
                               (fset 'insert-for-yank (lambda (text) (insert (upcase text))))
                               (kill-new "word")
                               (yank))
                           (fset 'insert-for-yank original)))
                       nil))
