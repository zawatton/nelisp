;;; par-occur-properties.el --- Occur text and clickable property runs -*- lexical-binding: t; -*-

(setq print-escape-newlines t)

(require 'replace)
(let ((input (generate-new-buffer "occur-input")))
  (unwind-protect
      (progn
        (with-current-buffer input
          (insert "zero\nmatch first match\nelse\nmatch last\n")
          (put-text-property 7 12 'face 'bold)
          (occur "match" 0))
        (with-current-buffer "*Occur*"
          (prin1 (list (buffer-substring-no-properties (point-min) (point-max))))
          (terpri)
          (let ((pos (point-min)))
            (while (< pos (point-max))
              (let ((target (get-text-property pos 'occur-target))
                    (next (or (next-property-change pos) (point-max))))
                (prin1
                 (append
                  (list pos next)
                  (mapcar (lambda (prop) (get-text-property pos prop))
                          '(occur-prefix occur-match face font-lock-face
                            mouse-face follow-link front-sticky rear-nonsticky read-only))
                  (list (and (consp target)
                             (mapcar (lambda (pair)
                                       (cons (marker-position (car pair))
                                             (marker-position (cdr pair))))
                                     target)))))
                (terpri)
                (setq pos next))))))
    (when (get-buffer "*Occur*") (kill-buffer "*Occur*"))
    (kill-buffer input)))

(let* ((source (propertize "xy" 'example 1 'other t))
       (copy (propertize source 'example 2 'extra nil 'example 3)))
  (with-temp-buffer
    (insert "[]")
    (goto-char 2)
    (insert copy)
    (goto-char (point-max))
    (insert copy)
    (put-text-property 2 3 'example 4)
    (prin1 (list (get-text-property 0 'example source)
                 (get-text-property 0 'example copy)
                 (get-text-property 2 'example)
                 (get-text-property 3 'example)
                 (get-text-property 5 'example)
                 (get-text-property 5 'other)))
    (terpri)))

(with-temp-buffer
  (insert "visible\nhidden\n")
  (put-text-property 9 16 'invisible t)
  (let ((buffer-invisibility-spec t))
    (prin1 (list (count-lines (point-min) (point-max))
                 (count-lines (point-min) (point-max) t))))
  (terpri))

(with-temp-buffer
  (insert "ab")
  (let ((events nil))
    (put-text-property 1 2 'insert-behind-hooks
                       (list (lambda (beg end) (push (list 'behind beg end) events))))
    (put-text-property 2 3 'insert-in-front-hooks
                       (list (lambda (beg end) (push (list 'front beg end) events))))
    (goto-char 2)
    (let ((inhibit-read-only t))
      (insert (propertize "xy" 'example t)))
    (prin1 (list (buffer-substring-no-properties (point-min) (point-max))
                 (nreverse events) (get-text-property 2 'example)))
    (terpri)
    (setq events nil)
    (goto-char (point-max))
    (put-text-property (1- (point)) (point) 'insert-behind-hooks
                       (list (lambda (beg end) (push (list 'end beg end) events))))
    (let ((inhibit-read-only t))
      (insert (propertize "z" 'example t)))
    (prin1 (list (buffer-substring-no-properties (point-min) (point-max))
                 events (get-text-property (1- (point)) 'example)))
    (terpri)))
