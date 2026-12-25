;;; par-text-property-mutation.el --- text property transitions -*- lexical-binding: t; -*-

(defvar par-tp-events nil)

(defun par-tp-record (kind &rest args)
  (push (cons kind args) par-tp-events))

(defun par-tp-before (&rest args) (apply #'par-tp-record 'before args))
(defun par-tp-after (&rest args) (apply #'par-tp-record 'after args))
(defun par-tp-first () (par-tp-record 'first))
(defun par-tp-modify (&rest args) (apply #'par-tp-record 'modify args))
(defun par-tp-front (&rest args) (apply #'par-tp-record 'front args))
(defun par-tp-behind (&rest args) (apply #'par-tp-record 'behind args))

(defun par-tp-report (operation)
  (let ((tick (buffer-modified-tick))
        (chars (buffer-chars-modified-tick))
        (par-tp-events nil))
    (prin1
     (list (condition-case err (funcall operation) (error (car err)))
           (nreverse par-tp-events)
           (- (buffer-modified-tick) tick)
           (- (buffer-chars-modified-tick) chars)
           (buffer-modified-p) buffer-undo-list
           (let ((pos (point-min)) runs)
             (while (< pos (point-max))
               (push (cons pos (text-properties-at pos)) runs)
               (setq pos (next-property-change pos nil (point-max))))
             (nreverse runs))))
    (terpri)))

(with-temp-buffer
  (insert "abc")
  (buffer-enable-undo)
  (set-buffer-modified-p nil)
  (par-tp-report (lambda () (put-text-property 2 3 'face 'bold)))
  (par-tp-report (lambda () (put-text-property 2 3 'face 'bold))))

(with-temp-buffer
  (insert "abcdefghij")
  (put-text-property 2 5 'face 'bold)
  (put-text-property 5 8 'face 'italic)
  (add-text-properties 3 7 '(modification-hooks (par-tp-modify)))
  (put-text-property 2 3 'insert-behind-hooks '(par-tp-behind))
  (put-text-property 3 4 'insert-in-front-hooks '(par-tp-front))
  (put-text-property 9 10 'read-only 'protected)
  (buffer-enable-undo)
  (set-buffer-modified-p nil)
  (let ((before-change-functions '(par-tp-before))
        (after-change-functions '(par-tp-after))
        (first-change-hook '(par-tp-first)))
    (par-tp-report (lambda () (add-text-properties 2 3 '(face bold))))
    (par-tp-report (lambda () (put-text-property 2 7 'face 'bold)))
    (par-tp-report (lambda () (remove-text-properties 4 8 '(face nil))))
    (par-tp-report (lambda () (set-text-properties 5 8 '(face bold))))
    (par-tp-report (lambda () (put-text-property 9 10 'face 'bold)))
    (par-tp-report (lambda () (let ((inhibit-read-only '(protected)))
                               (put-text-property 9 10 'face 'bold))))
    (par-tp-report (lambda () (let ((inhibit-modification-hooks t))
                               (remove-list-of-text-properties 5 8 '(face)))))
    (par-tp-report (lambda () (goto-char 3) (insert "界")))))

;; Ignore the runtime's history of hook-bearing strings and buffers.  Each
;; graft must be sufficient to make a later change run the imported hook.
(defvar emacs-buffer-builtins--modification-hooks-seen)

(dolist (constructor
         (list (lambda ()
                 (let ((string (copy-sequence "abc")))
                   (put-text-property 0 2 'modification-hooks '(par-tp-modify) string)
                   string))
               (lambda () (propertize "abc" 'modification-hooks '(par-tp-modify)))
               (lambda () (concat (propertize "ab" 'modification-hooks '(par-tp-modify))
                                  "c"))))
  (let ((emacs-buffer-builtins--modification-hooks-seen nil))
    (with-temp-buffer
      (insert (funcall constructor))
      (par-tp-report (lambda () (put-text-property 1 2 'face 'bold))))))

(with-temp-buffer
  (insert "abcdef")
  (put-text-property 2 6 'face 'text)
  (let ((outer (make-overlay 1 6))
        (inner (make-overlay 3 5)))
    (overlay-put outer 'face 'outer)
    (overlay-put inner 'face 'inner)
    (overlay-put outer 'priority '(nil . 4))
    (overlay-put inner 'priority '(nil . 2))
    (dolist (priority '((nil . 4) (1 . 4)))
      (overlay-put outer 'priority priority)
      (let ((string (propertize "abcdef" 'face 'text)))
        (dotimes (i 6)
          (prin1 (list i priority
                       (next-single-char-property-change (1+ i) 'face)
                       (next-single-char-property-change (1+ i) 'face nil 5)
                       (previous-single-char-property-change (1+ i) 'face)
                       (previous-single-char-property-change (1+ i) 'face nil 2)
                       (next-single-char-property-change i 'face string)
                       (previous-single-char-property-change i 'face string 1)))
          (terpri))))))
